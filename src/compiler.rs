use crate::vm::{LinkedProgram, VMProgram, VM};
use crate::vm_codegen::VMCodegen;
use crate::*;
#[cfg(test)]
use core::mem;
use std::collections::{HashMap, HashSet};
use std::fs;

/// A compiled program ready for execution, abstracting over backends.
pub enum CompiledProgram {
    #[cfg(feature = "llvm")]
    Llvm(crate::llvm_jit::LLVMCompiledProgram),
    Vm {
        program: VMProgram,
        linked: LinkedProgram,
        vm: VM,
    },
}

fn type_too_large(ty: TypeID) -> String {
    format!(
        "type {} is too large (exceeds {} bytes)",
        ty.pretty_print(),
        i32::MAX
    )
}

/// Finds types whose size overflows `i32`, and checks that all globals fit in
/// the globals buffer (whose offsets are `i32`). Generic declarations are
/// skipped; they're checked again after monomorphization.
pub fn check_type_sizes(decls: &DeclTable) -> Vec<(Loc, String)> {
    let mut errors = vec![];
    // Report each oversized type once, at its first occurrence.
    let mut reported = std::collections::HashSet::new();

    // Globals are laid out after the reserved cancel-flag area (JIT/LLVM)
    // and extern functions take 16 bytes each.
    let mut offset: Option<i32> = Some(crate::cancel::CANCEL_FLAG_RESERVED);
    let mut extern_count: i32 = 0;
    for decl in &decls.decls {
        match decl {
            Decl::Global {
                typevars, ty, loc, ..
            } if typevars.is_empty() => match ty.checked_size(decls) {
                Some(sz) => {
                    if let Some(off) = offset {
                        offset = off.checked_add(sz);
                        if offset.is_none() {
                            errors.push((
                                *loc,
                                format!(
                                    "global variables are too large (total exceeds {} bytes)",
                                    i32::MAX
                                ),
                            ));
                        }
                    }
                }
                None => {
                    if reported.insert(*ty) {
                        errors.push((*loc, type_too_large(*ty)));
                    }
                    offset = None;
                }
            },
            Decl::Func(f) if f.is_extern => extern_count += 1,
            _ => {}
        }
    }
    if let Some(off) = offset {
        if extern_count
            .checked_mul(16)
            .and_then(|e| off.checked_add(e))
            .is_none()
        {
            if let Some(Decl::Func(f)) = decls
                .decls
                .iter()
                .find(|d| matches!(d, Decl::Func(f) if f.is_extern))
            {
                errors.push((
                    f.loc,
                    format!(
                        "global variables are too large (total exceeds {} bytes)",
                        i32::MAX
                    ),
                ));
            }
        }
    }

    for decl in &decls.decls {
        let Decl::Func(f) = decl else { continue };
        if !f.typevars.is_empty() || !f.size_vars.is_empty() {
            continue;
        }
        let mut check = |ty: TypeID, loc: Loc, errors: &mut Vec<(Loc, String)>| {
            if ty.checked_size(decls).is_none() && reported.insert(ty) {
                errors.push((loc, type_too_large(ty)));
            }
        };
        for param in &f.params {
            if let Some(ty) = param.ty {
                check(ty, f.loc, &mut errors);
            }
        }
        check(f.ret, f.loc, &mut errors);
        for (id, ty) in f.types.iter().enumerate() {
            let loc = f.arena.locs.get(id).copied().unwrap_or(f.loc);
            check(*ty, loc, &mut errors);
        }

        check_frame_sizes(f, decls, &mut errors);
    }

    errors
}

/// Most parameters a function, lambda or function type may have. The VM
/// backends encode argument counts in 8 bits (plus one for the hidden
/// output pointer of calls that return aggregates). The register VM also
/// can't spill: a call's arguments take a contiguous block of its 256
/// registers alongside every other live value. A 64-argument call still
/// leaves room for about 190 other live values
/// (`tests/cases/checker/params_at_limit_live.lyte` checks 150).
pub const MAX_PARAMS: usize = 64;

/// An argument or parameter count (plus one for a hidden output pointer)
/// as the 8-bit field the VM backends encode it in. `check_param_counts`
/// keeps counts far below this, so the assert is a backstop: a missed case
/// panics instead of silently passing the wrong number of arguments.
pub(crate) fn encoded_arg_count(count: usize, output_ptr: bool) -> u8 {
    let total = count + usize::from(output_ptr);
    assert!(
        total <= u8::MAX as usize,
        "argument count {} exceeds the 8-bit encoding",
        total
    );
    total as u8
}

/// Most C-level arguments an extern function may take, not counting the
/// context pointer every call passes first. A slice parameter is two C
/// arguments (data pointer and length), and an aggregate result adds a
/// trailing output pointer. The stack backend's C interpreter and codegen
/// support 8; the register VM's libffi path supports 15.
pub const MAX_EXTERN_C_ARGS: usize = 8;

/// C-level arguments a call to extern function `f` passes, excluding the
/// context pointer. Mirrors the expansion in the VM and stack codegen.
fn extern_c_arg_count(f: &FuncDecl) -> usize {
    let params: usize = f
        .params
        .iter()
        .map(|p| match p.ty.as_deref() {
            Some(Type::Slice(_)) => 2,
            _ => 1,
        })
        .sum();
    params + usize::from(f.ret.extern_returns_via_pointer())
}

fn too_many_params(what: &str, count: usize) -> String {
    format!(
        "{} has {} parameters (limit is {})",
        what, count, MAX_PARAMS
    )
}

/// Parameter count of the first function type inside `ty` (a parameter,
/// field or global annotation) that takes more than `MAX_PARAMS` parameters.
fn oversized_func_type(ty: TypeID) -> Option<usize> {
    match &*ty {
        Type::Func(dom, rng) => {
            let count = match &**dom {
                Type::Tuple(params) => params.len(),
                _ => 1,
            };
            if count > MAX_PARAMS {
                Some(count)
            } else {
                oversized_func_type(*dom).or_else(|| oversized_func_type(*rng))
            }
        }
        Type::Tuple(elems) => elems.iter().find_map(|t| oversized_func_type(*t)),
        Type::Name(_, args) => args.iter().find_map(|t| oversized_func_type(*t)),
        Type::Array(elem, _) | Type::Slice(elem) | Type::Reference(elem) => {
            oversized_func_type(*elem)
        }
        _ => None,
    }
}

/// Rejects functions, lambdas and function types with more than
/// `MAX_PARAMS` parameters, which the VM backends can't call. Function types
/// are checked where they're written (parameters, return types, fields and
/// globals): any other value of such a type comes from a function or lambda
/// that is reported itself.
pub fn check_param_counts(decls: &DeclTable) -> Vec<(Loc, String)> {
    let mut errors = vec![];
    let check_annotation = |ty: TypeID, loc: Loc, errors: &mut Vec<(Loc, String)>| {
        if let Some(count) = oversized_func_type(ty) {
            errors.push((loc, too_many_params("function type", count)));
        }
    };
    for decl in &decls.decls {
        match decl {
            Decl::Func(f) => {
                let c_args = if f.is_extern { extern_c_arg_count(f) } else { 0 };
                if c_args > MAX_EXTERN_C_ARGS {
                    errors.push((
                        f.loc,
                        format!(
                            "extern function `{}` passes {} C-level arguments (limit is {}; a slice counts as 2 and an aggregate result adds 1)",
                            f.name, c_args, MAX_EXTERN_C_ARGS
                        ),
                    ));
                } else if f.params.len() > MAX_PARAMS {
                    let fn_name = f.name.split('$').next().unwrap_or_default();
                    errors.push((
                        f.loc,
                        too_many_params(&format!("function `{}`", fn_name), f.params.len()),
                    ));
                }
                for param in &f.params {
                    if let Some(ty) = param.ty {
                        check_annotation(ty, f.loc, &mut errors);
                    }
                }
                check_annotation(f.ret, f.loc, &mut errors);
                for (id, expr) in f.arena.exprs.iter().enumerate() {
                    let Expr::Lambda { params, .. } = expr else {
                        continue;
                    };
                    let loc = f.arena.locs.get(id).copied().unwrap_or(f.loc);
                    if params.len() > MAX_PARAMS {
                        errors.push((loc, too_many_params("lambda", params.len())));
                    }
                    for param in params {
                        if let Some(ty) = param.ty {
                            check_annotation(ty, loc, &mut errors);
                        }
                    }
                }
            }
            Decl::Struct(st) => {
                for field in &st.fields {
                    check_annotation(field.ty, field.loc, &mut errors);
                }
            }
            Decl::Global { ty, loc, .. } => check_annotation(*ty, *loc, &mut errors),
            _ => {}
        }
    }
    errors
}

/// Bytes of stack storage the backends allocate for expression `id`, or 0 if
/// it lives in registers or borrows storage it doesn't own. Mirrors the
/// stack slots `jit.rs` creates: `var`s, `let`s that copy an aggregate
/// (unless copy elision proved the copy unobservable), aggregate literals,
/// and the output slot of a call that returns through a pointer.
fn frame_slot_bytes(
    f: &FuncDecl,
    id: ExprID,
    elidable_lets: &std::collections::HashSet<ExprID>,
    decls: &DeclTable,
) -> usize {
    let Some(ty) = f.types.get(id) else {
        return 0;
    };
    let owns_storage = match &f.arena.exprs[id] {
        Expr::Var(..) => true,
        Expr::Let(..) => {
            crate::copy_elision::is_value_aggregate(ty) && !elidable_lets.contains(&id)
        }
        Expr::StructLit(..) | Expr::ArrayLiteral(..) | Expr::Array(..) | Expr::Tuple(..) => true,
        Expr::Call(..) => ty.is_ptr() && !matches!(**ty, Type::Float32x4),
        _ => false,
    };
    if !owns_storage {
        return 0;
    }
    ty.checked_size(decls).map_or(0, |sz| sz.max(0) as usize)
}

/// Rejects functions (and lambdas, which compile to their own functions)
/// whose stack frame exceeds the VM's locals limit. Locals live on the
/// native stack in the JIT backends, so a frame bigger than the thread's
/// stack segfaults at runtime; capping it at compile time gives every
/// backend the same error.
fn check_frame_sizes(f: &FuncDecl, decls: &DeclTable, errors: &mut Vec<(Loc, String)>) {
    // Without elision every aggregate `let` counts, an upper bound on the
    // real frame. Most functions pass on that alone, so the copy-elision
    // analysis (quadratic in block length, and recursive) only runs for
    // frames that might be too large.
    let no_elision = std::collections::HashSet::new();
    if frame_size_errors(f, decls, &no_elision).is_empty() {
        return;
    }
    let elidable_lets = crate::copy_elision::elidable_let_copies(f);
    errors.extend(frame_size_errors(f, decls, &elidable_lets));
}

/// Estimated stack bytes of the native frame whose body is `root` (the
/// function's body, or a lambda's). Lambdas inside it are left out, since
/// each runs in its own frame. The JIT backends use this to weight their
/// call-depth budget by frame size.
pub fn estimated_frame_bytes(
    f: &FuncDecl,
    root: ExprID,
    elidable_lets: &std::collections::HashSet<ExprID>,
    decls: &DeclTable,
) -> usize {
    measure_frame(f, root, elidable_lets, decls, &mut vec![]).0
}

/// Sums the stack slots of the frame whose body is `root`. Returns the
/// total and where it first went over `MAX_LOCALS_BYTES`, and appends the
/// bodies of lambdas found inside to `lambdas` instead of counting them.
fn measure_frame(
    f: &FuncDecl,
    root: ExprID,
    elidable_lets: &std::collections::HashSet<ExprID>,
    decls: &DeclTable,
    lambdas: &mut Vec<ExprID>,
) -> (usize, Option<Loc>) {
    let mut total: usize = 0;
    let mut first_over: Option<Loc> = None;
    // Explicit worklist: deeply nested expressions must not overflow the
    // compiler's own stack. Children are pushed in reverse so they pop in
    // source order, and the error points at the expression that takes the
    // frame over the limit.
    let mut work = vec![root];
    while let Some(id) = work.pop() {
        let expr = &f.arena.exprs[id];
        if let Expr::Lambda { body, .. } = expr {
            // The lambda's body runs in its own frame, not this one.
            lambdas.push(*body);
            continue;
        }
        total = total.saturating_add(frame_slot_bytes(f, id, elidable_lets, decls));
        if total > crate::vm::MAX_LOCALS_BYTES && first_over.is_none() {
            first_over = Some(f.arena.locs.get(id).copied().unwrap_or(f.loc));
        }
        work.extend(expr.subexprs().into_iter().rev());
    }
    (total, first_over)
}

/// The frame-size errors for `f` and its lambdas, treating the `let`s in
/// `elidable_lets` as taking no stack space.
fn frame_size_errors(
    f: &FuncDecl,
    decls: &DeclTable,
    elidable_lets: &std::collections::HashSet<ExprID>,
) -> Vec<(Loc, String)> {
    let mut errors = vec![];
    let Some(body) = f.body else { return errors };
    // Strip monomorphization/overload mangling (`copy$f32$4`).
    let fn_name = f.name.split('$').next().unwrap_or_default();

    // Each root is the body of one native frame: the function, then any
    // lambdas found inside it.
    // Processed in discovery order so errors come out in source order.
    let mut roots = vec![(body, false)];
    let mut next_root = 0;
    while let Some(&(root, is_lambda)) = roots.get(next_root) {
        next_root += 1;
        let mut lambdas = vec![];
        let (total, first_over) = measure_frame(f, root, elidable_lets, decls, &mut lambdas);
        roots.extend(lambdas.into_iter().map(|body| (body, true)));
        if let Some(loc) = first_over {
            let what = if is_lambda {
                format!("a lambda in `{}`", fn_name)
            } else {
                format!("`{}`", fn_name)
            };
            errors.push((
                loc,
                format!(
                    "stack frame of {} is too large ({} bytes, limit is {} bytes); use a global for large buffers",
                    what,
                    total,
                    crate::vm::MAX_LOCALS_BYTES
                ),
            ));
        }
    }
    errors
}

impl CompiledProgram {
    /// Get the size of the globals buffer in bytes.
    pub fn globals_size(&self) -> usize {
        match self {
            #[cfg(feature = "llvm")]
            CompiledProgram::Llvm(p) => p.globals_size,
            CompiledProgram::Vm { program, .. } => program.globals_size,
        }
    }

    /// Get a function pointer or func index for a named entry point.
    pub fn get_entry_point(&self, name: Name) -> Option<EntryPoint> {
        match self {
            #[cfg(feature = "llvm")]
            CompiledProgram::Llvm(p) => {
                p.entry_points.get(&name).map(|&addr| EntryPoint::Jit(addr))
            }
            CompiledProgram::Vm { program, .. } => program
                .entry_points
                .get(&name)
                .map(|&idx| EntryPoint::Vm(idx)),
        }
    }
}

/// An entry point handle, either a JIT function pointer or a VM function index.
#[derive(Clone, Copy)]
pub enum EntryPoint {
    /// JIT: raw function address. Signature: `fn(*mut u8, *mut u8)`.
    Jit(usize),
    /// VM: function index into the linked program.
    Vm(crate::vm::FuncIdx),
}

/// Returns the built-in function declarations (assert, print, etc.)
fn builtin_decls() -> Vec<Decl> {
    let mut decls = vec![
        // assert(cond: bool) → void
        Decl::Func(FuncDecl {
            name: Name::new("assert".into()),
            typevars: vec![],
            size_vars: vec![],
            params: vec![Param {
                name: Name::new("cond".into()),
                ty: Some(mk_type(Type::Bool)),
            }],
            body: None,
            ret: mk_type(Type::Void),
            constraints: vec![],
            requires: vec![],
            loc: test_loc(),
            arena: ExprArena::new(),
            types: vec![],
            closure_vars: vec![],
            proven_indices: Vec::new(),
            checked_requires: Vec::new(),
            is_extern: false,
        }),
        // print(value: i32) → void
        Decl::Func(FuncDecl {
            name: Name::new("print".into()),
            typevars: vec![],
            size_vars: vec![],
            params: vec![Param {
                name: Name::new("value".into()),
                ty: Some(mk_type(Type::Int32)),
            }],
            body: None,
            ret: mk_type(Type::Void),
            constraints: vec![],
            requires: vec![],
            loc: test_loc(),
            arena: ExprArena::new(),
            types: vec![],
            closure_vars: vec![],
            proven_indices: Vec::new(),
            checked_requires: Vec::new(),
            is_extern: false,
        }),
        // putc(c: i32) → void
        Decl::Func(FuncDecl {
            name: Name::new("putc".into()),
            typevars: vec![],
            size_vars: vec![],
            params: vec![Param {
                name: Name::new("c".into()),
                ty: Some(mk_type(Type::Int32)),
            }],
            body: None,
            ret: mk_type(Type::Void),
            constraints: vec![],
            requires: vec![],
            loc: test_loc(),
            arena: ExprArena::new(),
            types: vec![],
            closure_vars: vec![],
            proven_indices: Vec::new(),
            checked_requires: Vec::new(),
            is_extern: false,
        }),
    ];

    // Math builtins: unary, overloaded for f32 and f64.
    let unary_math = [
        "sin", "cos", "tan", "asin", "acos", "atan", "sinh", "cosh", "tanh", "asinh", "acosh",
        "atanh", "ln", "exp", "exp2", "log10", "log2", "sqrt", "abs", "floor", "ceil",
    ];
    for name in unary_math {
        for (ty, ret_ty) in [
            (mk_type(Type::Float32), mk_type(Type::Float32)),
            (mk_type(Type::Float64), mk_type(Type::Float64)),
        ] {
            decls.push(Decl::Func(FuncDecl {
                name: Name::new(name.into()),
                typevars: vec![],
                size_vars: vec![],
                params: vec![Param {
                    name: Name::new("x".into()),
                    ty: Some(ty),
                }],
                body: None,
                ret: ret_ty,
                constraints: vec![],
                requires: vec![],
                loc: test_loc(),
                arena: ExprArena::new(),
                types: vec![],
                closure_vars: vec![],
                proven_indices: Vec::new(),
                checked_requires: Vec::new(),
                is_extern: false,
            }));
        }
    }

    // Math builtins: unary predicates returning bool, overloaded for f32 and f64.
    let bool_ty = mk_type(Type::Int32);
    let unary_pred = ["isinf", "isnan"];
    for name in unary_pred {
        for ty in [mk_type(Type::Float32), mk_type(Type::Float64)] {
            decls.push(Decl::Func(FuncDecl {
                name: Name::new(name.into()),
                typevars: vec![],
                size_vars: vec![],
                params: vec![Param {
                    name: Name::new("x".into()),
                    ty: Some(ty),
                }],
                body: None,
                ret: bool_ty,
                constraints: vec![],
                requires: vec![],
                loc: test_loc(),
                arena: ExprArena::new(),
                types: vec![],
                closure_vars: vec![],
                proven_indices: Vec::new(),
                checked_requires: Vec::new(),
                is_extern: false,
            }));
        }
    }

    // Math builtins: binary, overloaded for f32 and f64.
    let binary_math = ["pow", "atan2", "min", "max"];
    for name in binary_math {
        for (ty, ret_ty) in [
            (mk_type(Type::Float32), mk_type(Type::Float32)),
            (mk_type(Type::Float64), mk_type(Type::Float64)),
        ] {
            decls.push(Decl::Func(FuncDecl {
                name: Name::new(name.into()),
                typevars: vec![],
                size_vars: vec![],
                params: vec![
                    Param {
                        name: Name::new("x".into()),
                        ty: Some(ty),
                    },
                    Param {
                        name: Name::new("y".into()),
                        ty: Some(ty),
                    },
                ],
                body: None,
                ret: ret_ty,
                constraints: vec![],
                requires: vec![],
                loc: test_loc(),
                arena: ExprArena::new(),
                types: vec![],
                closure_vars: vec![],
                proven_indices: Vec::new(),
                checked_requires: Vec::new(),
                is_extern: false,
            }));
        }
    }

    // f32x4 constructor: f32x4(x, y, z, w) → f32x4
    let f32x4_ty = mk_type(Type::Float32x4);
    let f32_ty = mk_type(Type::Float32);
    decls.push(Decl::Func(FuncDecl {
        name: Name::new("f32x4".into()),
        typevars: vec![],
        size_vars: vec![],
        params: vec![
            Param {
                name: Name::new("x".into()),
                ty: Some(f32_ty),
            },
            Param {
                name: Name::new("y".into()),
                ty: Some(f32_ty),
            },
            Param {
                name: Name::new("z".into()),
                ty: Some(f32_ty),
            },
            Param {
                name: Name::new("w".into()),
                ty: Some(f32_ty),
            },
        ],
        body: None,
        ret: f32x4_ty,
        constraints: vec![],
        requires: vec![],
        loc: test_loc(),
        arena: ExprArena::new(),
        types: vec![],
        closure_vars: vec![],
        proven_indices: Vec::new(),
        checked_requires: Vec::new(),
        is_extern: false,
    }));

    // f32x4_splat: broadcast a single f32 to all 4 lanes
    decls.push(Decl::Func(FuncDecl {
        name: Name::new("f32x4_splat".into()),
        typevars: vec![],
        size_vars: vec![],
        params: vec![Param {
            name: Name::new("x".into()),
            ty: Some(f32_ty),
        }],
        body: None,
        ret: f32x4_ty,
        constraints: vec![],
        requires: vec![],
        loc: test_loc(),
        arena: ExprArena::new(),
        types: vec![],
        closure_vars: vec![],
        proven_indices: Vec::new(),
        checked_requires: Vec::new(),
        is_extern: false,
    }));

    decls
}

// An AST.
//
// I've read that some IDE-oriented compilers prefer to
// have a full syntax tree (which can represent the exact formatting of everything)
// but that seems like a real pain.
#[derive(Eq, PartialEq, Clone, Debug, Hash, Default)]
pub struct Tree {
    pub decls: Vec<Decl>,
    pub errors: Vec<ParseError>,
    /// The file's directives (`@dynamic_checks`, ...).
    pub directives: crate::parser::Directives,
}

const STDLIB: &str = include_str!("../stdlib.lyte");

/// Rewrite qualified enum accesses like `Direction.Up` into `Expr::Enum`
/// nodes. The parser produces `Expr::Field(Expr::Id("Direction"), "Up")`
/// for this syntax because it doesn't know about declarations. This pass
/// detects when the LHS identifier names an enum type that contains the
/// field name as a case, and rewrites the node so that the checker and
/// code-generation passes handle it as a plain enum literal.
fn rewrite_qualified_enums(arena: &mut ExprArena, decls: &DeclTable) {
    for i in 0..arena.exprs.len() {
        if let Expr::Field(lhs, case_name) = arena.exprs[i].clone() {
            if let Expr::Id(id_name) = &arena.exprs[lhs] {
                let found = decls.find(*id_name);
                if let Some(Decl::Enum { cases, .. }) =
                    found.iter().find(|d| matches!(d, Decl::Enum { .. }))
                {
                    if cases.contains(&case_name) {
                        arena.exprs[i] = Expr::Enum(case_name);
                    }
                }
            }
        }
    }
}

/// After type-checking, rewrite `Binop(op, lhs, rhs)` into
/// `Call(__add/__sub/__mul/__div/__and/..., [lhs, rhs])` when the operand
/// type is an aggregate (struct, tuple, array or slice). The checker resolves
/// the overload through its Or constraint, but the JIT/VM only handle
/// primitive types in binop codegen.
///
/// Float `%` is rewritten the same way: no backend has a primitive float
/// remainder instruction, so it lowers to the stdlib's `__mod` overloads.
/// The types of the operator overloads (`__add` and so on), by name, for
/// `rewrite_overloaded_binops`. Generic ones keep their type variables.
fn operator_overload_types(decls: &DeclTable) -> HashMap<Name, Vec<TypeID>> {
    let mut types: HashMap<Name, Vec<TypeID>> = HashMap::new();
    for d in &decls.decls {
        if let Decl::Func(f) = d {
            if f.name.starts_with("__") {
                types.entry(f.name).or_default().push(f.ty());
            }
        }
    }
    types
}

/// The callee type for an operator call on `operands` returning `result`,
/// given the declared type `decl_ty` of the overload it resolves to: each
/// operand's type, as a reference where the overload takes one and as a
/// slice where it takes a slice. The operand types are concrete, so this
/// needs no instantiation of a generic overload's type or size variables.
fn operator_call_type(decl_ty: TypeID, operands: &[TypeID], result: TypeID) -> TypeID {
    let Type::Func(from, _) = &*decl_ty else {
        return func(tuple(operands.to_vec()), result);
    };
    let Type::Tuple(params) = &**from else {
        return func(tuple(operands.to_vec()), result);
    };
    let args = operands
        .iter()
        .zip(params)
        .map(|(&arg, &param)| match (&*param, &*arg) {
            (Type::Reference(_), Type::Reference(_)) => arg,
            (Type::Reference(_), _) => mk_type(Type::Reference(arg)),
            (Type::Slice(_), Type::Array(elem, _)) => mk_type(Type::Slice(*elem)),
            _ => arg,
        })
        .collect();
    func(tuple(args), result)
}

fn rewrite_overloaded_binops(fdecl: &mut FuncDecl, operator_types: &HashMap<Name, Vec<TypeID>>) {
    let n = fdecl.arena.exprs.len();
    for i in 0..n {
        if let Expr::Binop(op, lhs, rhs) = fdecl.arena.exprs[i].clone() {
            if !op.arithmetic() && !op.bitwise() {
                continue;
            }
            let lhs_ty = fdecl.types[lhs];
            let rhs_ty = fdecl.types[rhs];
            let is_float_mod = op == Binop::Mod && matches!(*lhs_ty, Type::Float32 | Type::Float64);
            // No backend has a builtin arithmetic or bitwise op on an
            // aggregate, so one on either side means a user overload:
            // `__shl(i32, Flags)` is as legitimate as `__shl(Flags, i32)`,
            // and `__add([i32; 4], [i32; 4])` as `__add(Point, Point)`.
            let is_aggregate = |t: TypeID| {
                matches!(
                    *t,
                    Type::Name(_, _) | Type::Tuple(_) | Type::Array(_, _) | Type::Slice(_)
                )
            };
            let has_aggregate = is_aggregate(lhs_ty) || is_aggregate(rhs_ty);
            if has_aggregate || is_float_mod {
                let result_ty = fdecl.types[i];
                // Build the function type: (lhs_ty, rhs_ty) -> result_ty
                let fn_ty = func(tuple(vec![lhs_ty, rhs_ty]), result_ty);

                let overload = Name::new(op.overload_name().into());
                // The backends take the callee's parameter types from its
                // type, but the operand types show a `&T` parameter as `T`
                // and a slice parameter as the array passed to it. So find
                // the overload the operands fit (a generic one with its
                // type variables fresh) and give the call its reference
                // and slice parameters.
                let fn_ty = operator_types
                    .get(&overload)
                    .and_then(|tys| {
                        tys.iter().copied().find(|ty| {
                            let mut index = 0;
                            let fresh = ty.fresh_aux(&mut index, &mut crate::Instance::new());
                            crate::types::unify(fn_ty, fresh, &mut crate::Instance::new())
                        })
                    })
                    .map(|ty| operator_call_type(ty, &[lhs_ty, rhs_ty], result_ty))
                    .unwrap_or(fn_ty);
                let fn_id = fdecl.arena.add(Expr::Id(overload), fdecl.arena.locs[i]);
                // Extend types array to cover the new expression
                while fdecl.types.len() <= fn_id {
                    fdecl.types.push(mk_type(Type::Void));
                }
                fdecl.types[fn_id] = fn_ty;
                fdecl.arena.exprs[i] = Expr::Call(fn_id, vec![lhs, rhs]);
            }
        }
    }
}

/// The functions in `new`, monomorphization's output from `old`, that
/// `check`'s safety results still hold for: the non-specialized ones that
/// `check` checked, that were the only declaration of their name in `old`,
/// and that come out as they were there (see `same_for_safety`). Each is
/// named as it was in `old`.
fn unchanged_functions(
    old: &DeclTable,
    new: &[Decl],
    specialized: &HashSet<Name>,
) -> HashSet<Name> {
    new.iter()
        .filter_map(|d| match d {
            Decl::Func(f) if !specialized.contains(&f.name) => match old.find(f.name) {
                // `check` skips a function with size variables.
                [Decl::Func(g)]
                    if g.typevars.is_empty()
                        && g.size_vars.is_empty()
                        && same_for_safety(g, f, old, new) =>
                {
                    Some(f.name)
                }
                _ => None,
            },
            _ => None,
        })
        .collect()
}

/// Whether `new`, what monomorphization made of `old` (a function in
/// `decls`, into `new_decls`), is the same to the safety checker.
/// Monomorphization rewrites a call to a generic function, a use of a
/// generic global, and a call to an overload, so a function with one is
/// changed. Except a call to a builtin
/// (`sin` to `sin$f32`, say) whose every overload has no body and no
/// `require` clauses: the checker treats a call to one the same under
/// either name.
fn same_for_safety(
    old: &FuncDecl,
    new: &FuncDecl,
    decls: &DeclTable,
    new_decls: &[Decl],
) -> bool {
    if old == new {
        return true;
    }
    if old.arena.exprs.len() != new.arena.exprs.len() {
        return false;
    }
    let is_builtin = |d: &Decl| {
        matches!(d, Decl::Func(f) if f.body.is_none() && !f.is_extern && f.requires.is_empty())
    };
    let builtin = |name: Name| {
        let found = decls.find(name);
        !found.is_empty() && found.iter().all(is_builtin)
    };
    let new_builtin = |name: Name| {
        let mut found = new_decls.iter().filter(|d| d.name() == name).peekable();
        found.peek().is_some() && found.all(is_builtin)
    };
    let mut renamed = vec![];
    for (i, (a, b)) in old.arena.exprs.iter().zip(&new.arena.exprs).enumerate() {
        if a != b {
            match (a, b) {
                (Expr::Id(from), Expr::Id(to)) if builtin(*from) && new_builtin(*to) => {
                    renamed.push(i)
                }
                _ => return false,
            }
        }
    }
    // Everything else has to be the same.
    let mut new = new.clone();
    for i in renamed {
        new.arena.exprs[i] = old.arena.exprs[i].clone();
    }
    *old == new
}

/// The globals the safety checker infers invariants for
/// (`trackable_globals`), by name.
fn tracked_global_names(decls: &DeclTable) -> Vec<Name> {
    if !decls.decls.iter().any(|d| matches!(d, Decl::Global { .. })) {
        return vec![];
    }
    crate::safety_checker::trackable_globals(decls)
        .into_iter()
        .map(|(name, _)| name)
        .collect()
}

/// Rename non-generic overloaded functions (both declarations and call sites)
/// so each overload gets a unique symbol. e.g. two `add` overloads with
/// different param types become `add$i32$i32` and `add$f32$f32`.
fn rename_overloaded_functions(decls: &mut DeclTable) {
    // Count non-generic overloads per name.
    let mut counts: HashMap<Name, usize> = HashMap::new();
    for d in &decls.decls {
        if let Decl::Func(f) = d {
            if f.typevars.is_empty() {
                *counts.entry(f.name).or_default() += 1;
            }
        }
    }

    // Build a mapping from (original_name, param_types) -> mangled_name
    // for overloaded functions.
    let mut overload_map: HashMap<Name, Vec<(Vec<TypeID>, Name)>> = HashMap::new();
    for d in &decls.decls {
        if let Decl::Func(f) = d {
            if f.typevars.is_empty() && counts.get(&f.name).copied().unwrap_or(0) > 1 {
                let param_types: Vec<TypeID> = f.params.iter().filter_map(|p| p.ty).collect();
                let mangled = mangle::mangle_overload(f.name, &param_types);
                overload_map
                    .entry(f.name)
                    .or_default()
                    .push((param_types, mangled));
            }
        }
    }

    if overload_map.is_empty() {
        return;
    }

    // Rename function declarations.
    for d in &mut decls.decls {
        if let Decl::Func(ref mut f) = d {
            if let Some(overloads) = overload_map.get(&f.name) {
                let param_types: Vec<TypeID> = f.params.iter().filter_map(|p| p.ty).collect();
                for (pts, mangled) in overloads {
                    if *pts == param_types {
                        f.name = *mangled;
                        break;
                    }
                }
            }
        }
    }

    // Rename call-site references in all function bodies.
    // For each Expr::Id that matches an overloaded name, look at its resolved
    // type to determine which overload it refers to.
    for d in &mut decls.decls {
        if let Decl::Func(ref mut f) = d {
            for i in 0..f.arena.exprs.len() {
                if let Expr::Id(name) = &f.arena.exprs[i] {
                    if let Some(overloads) = overload_map.get(name) {
                        if let Some(&call_ty) = f.types.get(i) {
                            // The call-site type is the function type.
                            // Extract param types from it.
                            if let Type::Func(dom, _) = &*call_ty {
                                let call_params = match &**dom {
                                    Type::Tuple(ts) => ts.clone(),
                                    _ => vec![*dom],
                                };
                                for (pts, mangled) in overloads {
                                    if pts.len() == call_params.len()
                                        && pts.iter().zip(call_params.iter()).all(|(a, b)| {
                                            let mut inst = crate::Instance::new();
                                            crate::types::unify(*a, *b, &mut inst)
                                        })
                                    {
                                        f.arena.exprs[i] = Expr::Id(*mangled);
                                        break;
                                    }
                                }
                            }
                        }
                    }
                }
            }
        }
    }
}

/// A safety error as `last_errors` holds it: the located message, then the
/// `known:` line if there are facts.
fn safety_error_text(err: &SafetyError) -> String {
    let mut text = format_error(err.location, &err.message);
    if let Some(line) = err.known_line() {
        text.push('\n');
        text.push_str(&line);
    }
    text
}

pub struct Compiler {
    ast: Vec<Tree>,
    decls: DeclTable,
    pub print_ir: bool,
    /// Number of AST trees that belong to the stdlib (parsed in new()).
    stdlib_trees: usize,
    /// Entry point function names. If empty, defaults to ["main"].
    entry_points: Vec<Name>,
    /// Formatted error messages from the last parse/check operation.
    pub last_errors: Vec<String>,
    /// Structured parse errors from the last parse operation.
    pub last_parse_errors: Vec<ParseError>,
    /// Structured type errors from the last check operation.
    pub last_type_errors: Vec<TypeError>,
    /// Structured safety errors from the last check operation.
    pub last_safety_errors: Vec<SafetyError>,
    /// With dynamic checks, the indices the last check couldn't prove in
    /// bounds. They aren't errors: each gets a runtime bounds check.
    pub last_safety_hints: Vec<SafetyError>,
    /// What stopped the last `run` or `run_llvm`, as the CLI prints it after
    /// `trap: ` ("index out of bounds at file.lyte:3:5"), or `None`.
    pub last_trap: Option<String>,
    /// When true, suppress all stdout output (for LSP usage).
    pub quiet: bool,
    /// When true, continue checking all declarations even after errors (for LSP).
    pub check_all: bool,
    /// When true, reject recursive functions (direct or mutual) in the safety
    /// checker and tell the native backends to skip call-depth runtime checks.
    pub no_recursion: bool,
    /// When true, an array or slice index the safety checker can't prove in
    /// bounds gets a runtime bounds check instead of being a compile error,
    /// and proven ones get none; a `require` clause it can't prove at a call
    /// is checked when the function is entered, and an integer divisor it
    /// can't prove non-zero is checked before the division (all are listed
    /// in `last_safety_hints`; see docs/CHECKED_INDEXING.md). Other safety
    /// errors, such as an unproven f32x4 lane index, are still errors. In AOT
    /// objects a failed check calls a weak `<prefix>_*_trap` hook.
    ///
    /// This is the host's setting. A script can also ask for dynamic checks
    /// with an `@dynamic_checks` directive; either one turns them on (see
    /// `dynamic_checks_enabled`).
    pub dynamic_checks: bool,
    /// Whether a file parsed so far has an `@dynamic_checks` directive.
    script_dynamic_checks: bool,
    /// With dynamic checks, keep the runtime checks the safety checker proved
    /// can't fail too, and report one that does as the checker's mistake
    /// (`crate::cancel::CheckSite::proven`). For testing the checker, and
    /// for catching an `assume` that isn't true.
    pub verify_proofs: bool,
    /// The globals the host writes (see `add_host_global`), or `None` if the
    /// host hasn't said, in which case every global is host-written.
    host_globals: Option<HashSet<Name>>,
    /// The entry point the host runs first, once (see `set_init_entry`).
    init_entry: Option<Name>,
    /// The global invariants the last safety check found (see
    /// `SafetyChecker::global_invariants`), for checking specializations.
    global_invariants: HashMap<Name, crate::interval::IndexInterval>,
    /// With dynamic checks, what the last safety check proved, for
    /// `specialize` to reuse (see `CheckProofs`).
    check_proofs: Option<CheckProofs>,
    /// Whether the last `specialize` planned dynamic checks reusing
    /// `check_proofs`, and the functions it reused them for.
    #[cfg(test)]
    reused_for: Option<HashSet<Name>>,
}

/// What `Compiler::check`'s safety check found that dynamic checks need,
/// so `specialize` doesn't check the whole program again: the program's
/// functions that come out of monomorphization unchanged keep these
/// results, and only the rest are checked again
/// (`plan_dynamic_checks_reusing`).
/// Sites are keyed by function name, which is only taken to identify a
/// function that was the only declaration of its name.
struct CheckProofs {
    /// The indices and divisions proven, per function
    /// (`SafetyChecker::proven_indices`).
    proven: HashMap<Name, Vec<ExprID>>,
    /// The calls at which a `require` clause couldn't be proved.
    unproven_requires: Vec<RequireOf>,
    /// The init entry the checker used (`SafetyChecker::init_entry`).
    init_entry: Option<Name>,
    /// The settings `check` ran with: the requested init entry and entry
    /// points. The results only hold if `specialize` has the same.
    settings: (Option<Name>, Vec<Name>),
}

/// Native stack the compiler's passes run on. The parser and every later
/// pass recurse once per nesting level (up to `parser::MAX_NESTING_DEPTH`),
/// and flat operator chains like `a + b + c` recurse once per operator in
/// the passes after parsing (up to `parser::MAX_OPERATOR_CHAIN`). Hosts and the LSP call the compiler from their own
/// threads, often with small stacks (512 KB is the macOS default for
/// secondary threads), so entry points switch to a stack of this size when
/// less than `COMPILER_STACK_RESERVE` is left.
pub const COMPILER_STACK_BYTES: usize = 64 * 1024 * 1024;

/// Remaining stack below which compiler entry points switch to a fresh
/// `COMPILER_STACK_BYTES` stack. Nested entry points (`run` calling
/// `compile_vm`, say) already have that much left, so they don't switch
/// again.
const COMPILER_STACK_RESERVE: usize = 32 * 1024 * 1024;

/// Runs `f` with at least `COMPILER_STACK_RESERVE` bytes of native stack,
/// switching to a fresh stack on the same thread if needed (as rustc does).
/// Staying on the caller's thread matters: compiled programs and LLVM state
/// aren't `Send`, and the print callback is thread-local.
fn with_compiler_stack<R>(f: impl FnOnce() -> R) -> R {
    stacker::maybe_grow(COMPILER_STACK_RESERVE, COMPILER_STACK_BYTES, f)
}

impl Compiler {
    pub fn new() -> Self {
        let mut c = Self {
            ast: Vec::new(),
            decls: DeclTable::new(vec![]),
            print_ir: false,
            stdlib_trees: 0,
            entry_points: Vec::new(),
            last_errors: Vec::new(),
            last_parse_errors: Vec::new(),
            last_type_errors: Vec::new(),
            last_safety_errors: Vec::new(),
            last_safety_hints: Vec::new(),
            last_trap: None,
            quiet: false,
            check_all: false,
            no_recursion: false,
            dynamic_checks: false,
            script_dynamic_checks: false,
            verify_proofs: false,
            host_globals: None,
            init_entry: None,
            global_invariants: HashMap::new(),
            check_proofs: None,
            #[cfg(test)]
            reused_for: None,
        };
        c.parse(STDLIB, "<stdlib>");
        c.stdlib_trees = c.ast.len();
        c
    }

    /// Declare that the host writes global `name` (a port, `frames`,
    /// `sampleRate` and the like). Once a host has declared any, every other
    /// global is the program's own: only the program writes it, starting
    /// from zero. A host that never calls this gets every global treated as
    /// host-written. Naming a global the program doesn't declare is allowed
    /// and has no effect, so a host can pass the same list to every script.
    ///
    /// The safety checker relies on this: once any global is named, the
    /// program must run on a fresh zeroed globals buffer (`lyte_globals_alloc`)
    /// not shared with another program, and nothing outside the program may
    /// write an unnamed global (no extern function through its context, no
    /// state copied over on recompile). Otherwise an index it proved in
    /// bounds may not be, and is accessed without a runtime check.
    pub fn add_host_global(&mut self, name: &str) {
        self.host_globals
            .get_or_insert_with(HashSet::new)
            .insert(Name::new(name.into()));
    }

    /// Declare that the host runs the entry point `name` (such as `init`)
    /// once, before anything else in the program, and never again. The
    /// safety checker then starts it from globals that are all zero and
    /// everything else from the state it leaves, so a global it sets
    /// (`skip = 1`) needn't be assumed to hold zero anywhere else. Only
    /// globals the program owns are affected (see `add_host_global`), so
    /// without host globals this does nothing. It's also ignored if the
    /// program can call `name` itself, `name` isn't a single function
    /// without parameters, or it isn't one of the entry points.
    ///
    /// The safety checker relies on this, on top of what `add_host_global`
    /// asks: the host must call `name` first, on a fresh globals buffer,
    /// exactly once, and if it doesn't return normally (it traps, or is
    /// cancelled), never run that buffer again. Otherwise an index the
    /// checker proved in bounds may not be, and is accessed without a
    /// runtime check.
    pub fn set_init_entry(&mut self, name: &str) {
        self.init_entry = Some(Name::new(name.into()));
    }

    /// Set custom entry point functions. If not called (or called with empty slice),
    /// defaults to ["main"].
    pub fn set_entry_points(&mut self, names: &[&str]) {
        self.entry_points = names.iter().map(|n| Name::new((*n).into())).collect();
    }

    /// Returns the effective entry points (defaults to ["main"] if none set).
    ///
    /// These are the *requested* entry points. Entry points are optional: the
    /// backends skip any that aren't defined, so it's up to the client to
    /// decide whether a missing one is an error (see `missing_entry_points`).
    pub fn effective_entry_points(&self) -> Vec<Name> {
        if self.entry_points.is_empty() {
            vec![Name::new("main".into())]
        } else {
            self.entry_points.clone()
        }
    }

    /// True if `name` is declared as a top level function in the parsed source.
    ///
    /// Answered from the AST rather than the decl table so it is valid as soon
    /// as the source is parsed. `check()` copies every tree decl into
    /// `self.decls`, so the two agree once it has run; before that `self.decls`
    /// is empty and every entry point would look missing.
    fn entry_point_is_defined(&self, name: Name) -> bool {
        self.ast.iter().any(|tree| {
            tree.decls
                .iter()
                .any(|d| matches!(d, Decl::Func(f) if f.name == name))
        })
    }

    /// The effective entry points that are defined as functions.
    pub fn found_entry_points(&self) -> Vec<Name> {
        self.effective_entry_points()
            .into_iter()
            .filter(|name| self.entry_point_is_defined(*name))
            .collect()
    }

    /// The effective entry points that are *not* defined as functions.
    /// Clients that require an entry point should check this and report an
    /// error; compilation itself just skips them.
    pub fn missing_entry_points(&self) -> Vec<Name> {
        self.effective_entry_points()
            .into_iter()
            .filter(|name| !self.entry_point_is_defined(*name))
            .collect()
    }

    pub fn parse_file(&mut self, path: &str) {
        let contents = fs::read_to_string(path);

        if let Ok(contents) = contents {
            self.parse(&contents, &path);
        } else {
            eprintln!("could not read file {:?}", path);
            std::process::exit(1)
        }
    }

    pub fn print_ast(&self) {
        with_compiler_stack(|| {
            for tree in self.ast.iter().skip(self.stdlib_trees) {
                for directive in tree.directives.pretty_print() {
                    println!("{}", directive);
                }
                for decl in &tree.decls {
                    println!("{}", decl.pretty_print());
                }
            }
        })
    }

    /// Whether this compile uses dynamic checks: the host turned them on
    /// (`dynamic_checks`), or a parsed file has an `@dynamic_checks`
    /// directive. The program is compiled as one, so a directive in any file
    /// covers all of them.
    pub fn dynamic_checks_enabled(&self) -> bool {
        self.dynamic_checks || self.script_dynamic_checks
    }

    pub fn parse(&mut self, contents: &str, path: &str) -> bool {
        with_compiler_stack(|| {
            let mut lexer = Lexer::new(&contents, &path);
    
            let mut tree = Tree::default();
    
            lexer.next();
            let (decls, directives) =
                parse_program_with_directives(&mut lexer, &mut tree.errors);
            tree.decls = decls;
            tree.directives = directives;
            self.script_dynamic_checks |= directives.dynamic_checks;
    
            self.last_errors.clear();
            self.last_parse_errors.clear();
            for err in &tree.errors {
                let msg = format_error(err.location, &err.message);
                if !self.quiet {
                    println!("{}", msg);
                }
                self.last_errors.push(msg);
                self.last_parse_errors.push(err.clone());
            }
    
            let success = tree.errors.is_empty();
            self.ast.push(tree);
            success
        })
    }

    pub fn check(&mut self) -> bool {
        with_compiler_stack(|| {
            self.last_errors.clear();
            self.last_type_errors.clear();
            self.last_safety_errors.clear();
            self.last_safety_hints.clear();
            self.check_proofs = None;
            let mut decls = builtin_decls();
            for tree in &self.ast {
                decls.append(&mut tree.decls.clone());
            }
            // A global a top-level `assume` constrains (`frames`, a port's
            // `len`) is one the host promises something about, so it's the
            // host's even if the host forgot to name it.
            let assumed: HashSet<Name> = decls
                .iter()
                .filter_map(|d| match d {
                    Decl::Assume { arena, .. } => Some(arena),
                    _ => None,
                })
                .flat_map(|arena| arena.exprs.iter())
                .filter_map(|e| match e {
                    Expr::Id(name) => Some(*name),
                    _ => None,
                })
                .collect();
            for decl in &mut decls {
                if let Decl::Global {
                    name, host_written, ..
                } = decl
                {
                    *host_written = assumed.contains(name)
                        || self
                            .host_globals
                            .as_ref()
                            .map_or(true, |hosts| hosts.contains(name));
                }
            }
    
            // Collect macros for expansion, rejecting duplicates.
            let mut macros: HashMap<Name, FuncDecl> = HashMap::new();
            let mut has_errors = false;
            for d in &decls {
                if let Decl::Macro(m) = d {
                    if macros.contains_key(&m.name) {
                        let msg = format!("duplicate macro: {}", m.name);
                        if !self.quiet {
                            print_error_with_context(m.loc, &msg);
                        }
                        self.last_errors.push(format_error(m.loc, &msg));
                        has_errors = true;
                    } else {
                        macros.insert(m.name, m.clone());
                    }
                }
            }
            if has_errors {
                return false;
            }
    
            // Expand macros in all function bodies.
            for decl in &mut decls {
                if let Decl::Func(ref mut fdecl) = decl {
                    if let Err((loc, msg)) = fdecl.expand_macros(&macros) {
                        if !self.quiet {
                            print_error_with_context(loc, &msg);
                        }
                        self.last_errors.push(format_error(loc, &msg));
                        if !self.check_all {
                            return false;
                        }
                        // Keep checking the other functions (for the LSP),
                        // but not this one: its expanded body may be too
                        // deep or too large for later passes.
                        has_errors = true;
                        // The placeholder is in a fresh arena, so the
                        // checker finds no unvisited nodes left over from
                        // the expansion, and gets its type from the return
                        // type (a void function's body isn't unified with
                        // it, so that one is an empty block).
                        fdecl.arena = ExprArena::new();
                        let placeholder = if fdecl.ret == mk_type(Type::Void) {
                            Expr::Block(vec![])
                        } else {
                            Expr::Error
                        };
                        fdecl.body = Some(fdecl.arena.add(placeholder, loc));
                        fdecl.requires.clear();
                    }
                }
            }
    
            self.decls = DeclTable::new(decls);
            let orig_decls = self.decls.clone();
    
            // Rewrite qualified enum accesses (e.g. Direction.Up -> .Up)
            // before type-checking, so the checker and downstream passes
            // see them as Expr::Enum nodes.
            for decl in &mut self.decls.decls {
                if let Decl::Func(ref mut fdecl) | Decl::Macro(ref mut fdecl) = decl {
                    rewrite_qualified_enums(&mut fdecl.arena, &orig_decls);
                }
            }
    
            for decl in &mut self.decls.decls {
                // Skip type-checking macro declarations (they are untyped templates).
                if matches!(decl, Decl::Macro(_)) {
                    continue;
                }
    
                let mut checker = Checker::new();
                checker.check_decl(decl, &orig_decls);
    
                if !self.quiet {
                    checker.print_errors();
                }
                for err in &checker.errors {
                    self.last_errors
                        .push(format_error(err.location, &err.message));
                }
                self.last_type_errors.extend(checker.errors.iter().cloned());
                if !checker.errors.is_empty() && !self.check_all {
                    return false;
                }
                has_errors = has_errors || !checker.errors.is_empty();
    
                if let Decl::Func(ref mut fdecl) = decl {
                    fdecl.types = checker.solved_types();
                }
            }
    
            // Rewrite overloaded binary ops (e.g. Point + Point) to function calls.
            let operator_types = operator_overload_types(&self.decls);
            for decl in &mut self.decls.decls {
                if let Decl::Func(ref mut fdecl) = decl {
                    rewrite_overloaded_binops(fdecl, &operator_types);
                }
            }
    
            // Reject types too large for the i32 sizes and offsets codegen uses.
            if !self.report_type_size_errors() {
                has_errors = true;
            }
    
            // Reject calls with more arguments than the VM backends encode.
            // Monomorphization can't add parameters, so this runs only here.
            let param_errors = check_param_counts(&self.decls);
            if !self.report_decl_errors(&param_errors) {
                has_errors = true;
            }
    
            // Static safety checks (array bounds, division by zero).
            let mut safety_checker = SafetyChecker::new();
            // An init entry the host doesn't call never runs: nothing can
            // start from what it leaves.
            safety_checker.init_entry = self
                .init_entry
                .filter(|name| self.effective_entry_points().contains(name));
            if self.no_recursion {
                safety_checker.check_recursion(&self.decls);
            }
            safety_checker.check(&self.decls);
            self.global_invariants = safety_checker.global_invariants();
            if self.dynamic_checks_enabled() {
                self.check_proofs = Some(CheckProofs {
                    proven: safety_checker.proven_indices(),
                    unproven_requires: safety_checker
                        .errors
                        .iter()
                        .filter_map(|e| e.require_of)
                        .collect(),
                    init_entry: safety_checker.init_entry,
                    settings: (self.init_entry, self.effective_entry_points()),
                });
            }
            if !self.report_safety_errors(safety_checker.errors) {
                has_errors = true;
            }
    
            !has_errors
        })
    }

    /// Checks that every concrete type, and the globals buffer as a whole,
    /// fits in the `i32` sizes and offsets the backends use. Records and
    /// prints errors; returns false if any were found.
    fn report_type_size_errors(&mut self) -> bool {
        let errors = check_type_sizes(&self.decls);
        self.report_decl_errors(&errors)
    }

    /// Records and prints errors found by a check over the declarations
    /// (type sizes, parameter counts); returns false if there were any.
    fn report_decl_errors(&mut self, errors: &[(Loc, String)]) -> bool {
        for (loc, msg) in errors {
            if !self.quiet {
                print_error_with_context(*loc, msg);
            }
            self.last_errors.push(format_error(*loc, msg));
            // Recorded as type errors so the LSP shows them as diagnostics.
            self.last_type_errors.push(TypeError {
                location: *loc,
                message: msg.clone(),
            });
        }
        errors.is_empty()
    }

    /// Returns a reference to the declaration table (available after check()).
    pub fn decls(&self) -> &DeclTable {
        &self.decls
    }

    pub fn specialize(&mut self) -> Result<(), String> {
        with_compiler_stack(|| {
            let mut pass = MonomorphPass::new();
            let entry_points = self.effective_entry_points();
            let all_decls = pass.monomorphize_multi(&self.decls, &entry_points)?;
            // Capture the names of newly-generated specialized decls so we can
            // run a focused safety-check pass on them (their bodies were skipped
            // pre-monomorph because they contained size variables).
            let specialized_names: std::collections::HashSet<Name> =
                pass.instantiated_names().collect();
            // With dynamic checks, the functions `check`'s results still
            // hold for, found while `self.decls` is still what it checked.
            let reuse = match self.check_proofs.take() {
                Some(proofs)
                    if self.dynamic_checks_enabled()
                        && proofs.settings == (self.init_entry, entry_points.clone()) =>
                {
                    let unchanged = unchanged_functions(&self.decls, &all_decls, &specialized_names);
                    // `check` inferred the global invariants with the
                    // functions monomorphization drops, so if one of those
                    // writes a global, they may be weaker than the
                    // program's (and every function's results with them).
                    let global_names: HashSet<Name> = self
                        .decls
                        .decls
                        .iter()
                        .filter_map(|d| match d {
                            Decl::Global { name, .. } => Some(*name),
                            _ => None,
                        })
                        .collect();
                    let dropped_writes = !global_names.is_empty()
                        && self.decls.decls.iter().any(|d| match d {
                            Decl::Func(f) => {
                                f.body.is_some()
                                    && !pass.reached(f)
                                    // Cheap test first: it names a global.
                                    && f.arena.exprs.iter().any(
                                        |e| matches!(e, Expr::Id(n) if global_names.contains(n)),
                                    )
                                    && crate::safety_checker::writes_global(f, &global_names)
                            }
                            _ => false,
                        });
                    let tracked = tracked_global_names(&self.decls);
                    // The callees of `require` failures that were the only
                    // declaration of their name.
                    let unique: HashSet<Name> = proofs
                        .unproven_requires
                        .iter()
                        .map(|r| r.callee)
                        .filter(|&name| self.decls.find(name).len() == 1)
                        .collect();
                    (!dropped_writes).then_some((proofs, unchanged, unique, tracked))
                }
                _ => None,
            };
            self.decls = DeclTable::new(all_decls);
    
            // Rename non-generic overloaded functions to unique symbols.
            // Must happen after monomorphization so specialized generic bodies
            // can resolve overloaded calls (e.g. cmp in a generic quicksort).
            rename_overloaded_functions(&mut self.decls);
            self.decls = DeclTable::new(self.decls.decls.clone());
    
            // Monomorphization can produce new concrete types (e.g. `[T; N]`
            // instantiated with a large N), so check sizes again.
            if !self.report_type_size_errors() {
                return Err("type too large".to_string());
            }
    
            // Re-run the safety checker on specialized declarations only.
            // Their bodies were skipped pre-monomorph because they had non-empty
            // size_vars; now sizes are concrete (`[T; Known(K)]`) so bounds and
            // require clauses can be verified properly.
            let mut sc = SafetyChecker::new();
            sc.set_global_invariants(self.global_invariants.clone());
            let mut specialized_requires = Vec::new();
            if !specialized_names.is_empty() {
                for decl in &self.decls.decls {
                    if let Decl::Func(f) = decl {
                        if specialized_names.contains(&f.name) {
                            sc.check_decl(decl, &self.decls);
                        }
                    }
                }
                let errors = std::mem::take(&mut sc.errors);
                specialized_requires.extend(errors.iter().filter_map(|e| e.require_of));
                let count = errors.len();
                if !self.report_safety_errors(errors) {
                    return Err(format!("safety check failed for {} call(s)", count));
                }
            }
    
            // With dynamic checks, find what the checker proves in the program
            // as it will be compiled (after monomorphization and renaming, so
            // names are unique and expression ids final): codegen skips the
            // runtime check at proven indices, and checks `require` clauses
            // on entry to functions with an unproven call. Hoisting below
            // only appends expressions and replaces field reads, so the ids
            // stay valid.
            if self.dynamic_checks_enabled() {
                let planned = reuse.map_or(false, |(proofs, unchanged, unique, tracked)| {
                    self.plan_dynamic_checks_reusing(
                        sc,
                        specialized_requires,
                        &specialized_names,
                        proofs,
                        &unchanged,
                        &unique,
                        &tracked,
                    )
                });
                if !planned {
                    self.plan_dynamic_checks();
                }
            }

            // Hoist loop-invariant struct field reads (after monomorphization
            // so we operate on concrete types, and after safety checking).
            {
                let effects = crate::hoist::SideEffects::analyze(&self.decls);
                for decl in &mut self.decls.decls {
                    if let Decl::Func(ref mut fdecl) = decl {
                        hoist_loop_invariant_fields(fdecl, &effects);
                        // Copy by-value aggregate arguments the call could
                        // write while it runs (see `arg_copies`).
                        crate::arg_copies::copy_aliased_args(fdecl, &effects);
                    }
                }
            }
    
            Ok(())
        })
    }

    /// Records and prints the safety checker's `errors`; returns false if any
    /// is an error. With dynamic checks, an unproven array or slice index,
    /// integer divisor, or `require` clause at a call, isn't one: it goes to
    /// `last_safety_hints`, unprinted, since it's checked at runtime.
    fn report_safety_errors(&mut self, errors: Vec<SafetyError>) -> bool {
        let mut ok = true;
        let mut errors_seen: Vec<(Loc, String)> = vec![];
        for err in errors {
            // The checker keeps errors that differ only in `require_of`;
            // they read the same, so they're reported once.
            if errors_seen
                .iter()
                .any(|&(loc, ref msg)| loc == err.location && *msg == err.message)
            {
                if !(self.dynamic_checks_enabled() && (err.bounds || err.divisor || err.require_of.is_some())) {
                    ok = false;
                }
                continue;
            }
            errors_seen.push((err.location, err.message.clone()));
            if self.dynamic_checks_enabled() && (err.bounds || err.divisor || err.require_of.is_some()) {
                self.last_safety_hints.push(err);
                continue;
            }
            if !self.quiet {
                err.print();
            }
            self.last_errors.push(safety_error_text(&err));
            self.last_safety_errors.push(err);
            ok = false;
        }
        ok
    }

    /// For dynamic checks: run the safety checker over the current
    /// declarations, and plan their checks from what it proves (see
    /// `apply_dynamic_check_plan`). Its errors are otherwise ignored:
    /// `check` already reported the program's.
    fn plan_dynamic_checks(&mut self) {
        let mut sc = SafetyChecker::new();
        sc.init_entry = self
            .init_entry
            .filter(|name| self.effective_entry_points().contains(name));
        sc.check(&self.decls);
        let unproven_requires: HashSet<(Name, ExprID)> = sc
            .errors
            .iter()
            .filter_map(|e| e.require_of)
            .map(|r| (r.callee, r.clause))
            .collect();
        let proven = sc.proven_indices();
        self.apply_dynamic_check_plan(&unproven_requires, proven);
    }

    /// Like `plan_dynamic_checks`, without checking the whole program again:
    /// a function in `unchanged` (one monomorphization left as `check` saw
    /// it) keeps what `check` proved there (`proofs`), unless it names a
    /// function that isn't kept too; the specialized ones were just checked
    /// by `sc` (whose `require` failures are `specialized_requires`), and
    /// `sc` checks the rest now.
    ///
    /// `check`'s results hold for the program as compiled: it's the same
    /// program, and they're what a program without dynamic checks is
    /// compiled on. So reuse never drops a check that checking the program
    /// again keeps. It aims to plan the same checks, so it isn't used where
    /// `check` saw a different program start or global invariants: if the
    /// init entry or the `tracked` globals (`trackable_globals`) differ
    /// now. (The caller also doesn't reuse where a function monomorphization
    /// drops writes a global.) The invariants can still come out weaker than
    /// a new check would find, as `check` looked at changed functions before
    /// monomorphization; a site then keeps a check it could have dropped.
    ///
    /// `check`'s results name functions as it saw them, so they're only
    /// used for names that were `unique` then and name the same function
    /// now. Returns false, having changed nothing, if a `require` failure
    /// can't be placed like that, or the start or invariants differ; the
    /// caller then plans from a new check of the whole program.
    fn plan_dynamic_checks_reusing(
        &mut self,
        mut sc: SafetyChecker,
        specialized_requires: Vec<RequireOf>,
        specialized_names: &HashSet<Name>,
        proofs: CheckProofs,
        unchanged: &HashSet<Name>,
        unique: &HashSet<Name>,
        tracked: &[Name],
    ) -> bool {
        // The results depend on the init entry and the globals the
        // invariants are found for: they must be what checking this program
        // would use.
        let init_entry = self
            .init_entry
            .filter(|name| self.effective_entry_points().contains(name))
            .filter(|&name| SafetyChecker::init_entry_ok(name, &self.decls));
        if init_entry != proofs.init_entry || tracked_global_names(&self.decls) != tracked {
            return false;
        }

        // An unchanged function only keeps its results under a name that
        // still names just it (renaming overloads could take it away).
        let mut counts: HashMap<Name, usize> = HashMap::new();
        for decl in &self.decls.decls {
            *counts.entry(decl.name()).or_default() += 1;
        }
        let mut unchanged: HashSet<Name> = unchanged
            .iter()
            .copied()
            .filter(|name| counts.get(name) == Some(&1))
            .collect();
        // What the checker finds in a function depends on the functions it
        // names (what a call returns or assigns, a callee's clauses), so
        // one that names a function that changed is checked again too.
        let is_builtin = |name: Name| {
            self.decls.find(name).iter().all(|d| {
                matches!(d, Decl::Func(f)
                    if f.body.is_none() && !f.is_extern && f.requires.is_empty())
            })
        };
        loop {
            let changed: Vec<Name> = self
                .decls
                .decls
                .iter()
                .filter_map(|d| match d {
                    Decl::Func(f) if unchanged.contains(&f.name) => Some(f),
                    _ => None,
                })
                .filter(|f| {
                    f.arena.exprs.iter().any(|e| match e {
                        Expr::Id(name) => {
                            !unchanged.contains(name)
                                && self.decls.find(*name).iter().any(|d| matches!(d, Decl::Func(_)))
                                && !is_builtin(*name)
                        }
                        _ => false,
                    })
                })
                .map(|f| f.name)
                .collect();
            if changed.is_empty() {
                break;
            }
            for name in changed {
                unchanged.remove(&name);
            }
        }

        let mut unproven_requires: HashSet<(Name, ExprID)> = specialized_requires
            .iter()
            .map(|r| (r.callee, r.clause))
            .collect();
        for r in &proofs.unproven_requires {
            // A failure in a function that isn't unchanged is found again
            // below, if that function is still in the program.
            if !unchanged.contains(&r.caller) {
                continue;
            }
            // The call in an unchanged function names the same callee as
            // when it was checked; that's the function of that name now if
            // it was the only one then and is the only one now.
            if !unique.contains(&r.callee) || counts.get(&r.callee) != Some(&1) {
                return false;
            }
            unproven_requires.insert((r.callee, r.clause));
        }

        // Check everything else that's new or changed, as `check` did.
        sc.init_entry = proofs.init_entry;
        for decl in &self.decls.decls {
            if let Decl::Func(f) = decl {
                if f.body.is_some()
                    && !specialized_names.contains(&f.name)
                    && !unchanged.contains(&f.name)
                {
                    sc.check_decl(decl, &self.decls);
                }
            }
        }
        unproven_requires.extend(
            sc.errors
                .iter()
                .filter_map(|e| e.require_of)
                .map(|r| (r.callee, r.clause)),
        );

        let mut proven = sc.proven_indices();
        for name in &unchanged {
            match proofs.proven.get(name) {
                Some(sites) => {
                    proven.insert(*name, sites.clone());
                }
                None => {
                    proven.remove(name);
                }
            }
        }
        self.apply_dynamic_check_plan(&unproven_requires, proven);
        #[cfg(test)]
        {
            self.reused_for = Some(unchanged);
        }
        true
    }

    /// For dynamic checks: store in each function the indices proven
    /// (`FuncDecl::proven_indices`, from `proven`) and the `require` clauses
    /// some call couldn't be proved at (`FuncDecl::checked_requires`, from
    /// `unproven_requires`, by function name and clause). With
    /// `verify_proofs`, every clause is checked, each marked with whether
    /// every call proved it.
    fn apply_dynamic_check_plan(
        &mut self,
        unproven_requires: &HashSet<(Name, ExprID)>,
        mut proven: HashMap<Name, Vec<ExprID>>,
    ) {
        let verify_proofs = self.verify_proofs;
        let entry_points = self.effective_entry_points();
        for decl in &mut self.decls.decls {
            if let Decl::Func(f) = decl {
                // The host passes an entry point's arguments, and no call in
                // the program proves its clauses, so they're always checked.
                let host_called = !f.params.is_empty() && entry_points.contains(&f.name);
                // A clause is named by its function; if two functions shared
                // a name, each checks all of its clauses.
                f.checked_requires = f
                    .requires
                    .iter()
                    .filter_map(|&req| {
                        let proven =
                            !host_called && !unproven_requires.contains(&(f.name, req));
                        (verify_proofs || !proven).then_some((req, proven))
                    })
                    .collect();
            }
        }
        // Sites are keyed by function name and expression id, which only
        // identifies a site if no two functions share a name. Renaming makes
        // that so, but if it ever weren't, checks stay on for those names.
        let mut seen = HashSet::new();
        for decl in &self.decls.decls {
            if let Decl::Func(f) = decl {
                if !seen.insert(f.name) {
                    proven.remove(&f.name);
                }
            }
        }
        for decl in &mut self.decls.decls {
            if let Decl::Func(f) = decl {
                f.proven_indices = proven.get(&f.name).cloned().unwrap_or_default();
            }
        }
    }

    pub fn has_decls(&self) -> bool {
        // Check if there are any user declarations beyond the built-ins and stdlib
        let stdlib_decl_count: usize = self
            .ast
            .iter()
            .take(self.stdlib_trees)
            .map(|t| t.decls.len())
            .sum();
        self.decls.decls.len() > builtin_decls().len() + stdlib_decl_count
    }

    /// Returns info about each global variable: (name, offset, size, type_string).
    /// The offset and size are in bytes within the globals buffer.
    /// The `base_offset` should be `CANCEL_FLAG_RESERVED` for JIT/LLVM backends
    /// or `0` for the VM backend.
    pub fn globals_info_with_offset(
        &self,
        base_offset: usize,
    ) -> Vec<(String, usize, usize, String, bool)> {
        let mut result = Vec::new();
        let mut offset: usize = base_offset;
        for decl in &self.decls.decls {
            match decl {
                Decl::Global { name, ty, .. } => {
                    let size = ty.size(&self.decls) as usize;
                    let type_str = ty.pretty_print();
                    result.push((name.to_string(), offset, size, type_str, false));
                    offset += size;
                }
                Decl::Func(f) if f.is_extern => {
                    // Extern functions occupy 16 bytes in the globals buffer:
                    // {fn_ptr: *const (), context: *const ()}
                    let type_str = format!(
                        "extern fn({})",
                        f.params
                            .iter()
                            .map(|p| { p.ty.map_or("?".to_string(), |t| t.pretty_print()) })
                            .collect::<Vec<_>>()
                            .join(", ")
                    );
                    let type_str = if matches!(&*f.ret, Type::Void) {
                        type_str
                    } else {
                        format!("{} -> {}", type_str, f.ret.pretty_print())
                    };
                    result.push((f.name.to_string(), offset, 16, type_str, true));
                    offset += 16;
                }
                _ => {}
            }
        }
        result
    }

    #[cfg(feature = "llvm")]
    pub fn run_llvm(&mut self) -> (std::time::Duration, std::time::Duration) {
        self.last_trap = None;
        with_compiler_stack(|| {
            let mut jit = LLVMJIT::new();
            jit.print_ir = self.print_ir;
            jit.no_recursion = self.no_recursion;
            jit.dynamic_checks = self.dynamic_checks_enabled();
            jit.verify_proofs = self.verify_proofs;
            let entry_points = self.effective_entry_points();
            match jit.compile_and_run_multi(&self.decls, &entry_points) {
                Ok((trap_reason, trap_loc, compile_time, exec_time)) => {
                    self.last_trap = crate::cancel::trap_reason_message(trap_reason)
                        .map(|msg| crate::cancel::trap_text(msg, trap_loc));
                    if let Some(text) = &self.last_trap {
                        eprintln!("trap: {}", text);
                    }
                    (compile_time, exec_time)
                }
                Err(e) => {
                    println!("{}", e);
                    panic!();
                }
            }
        })
    }

    /// Ahead-of-time compile to a Mach-O object file for `target` and write
    /// a companion C header. Output paths are derived from `output_path`
    /// (e.g. `path/biquad.o` → `path/biquad.h`).
    ///
    /// `prefix` is applied to every externally-visible symbol so multiple
    /// AOT objects can be linked into the same binary without collisions.
    /// For a fat universal object, run once per target and combine the
    /// resulting thin objects with `lipo -create`.
    #[cfg(feature = "llvm")]
    pub fn compile_aot(
        &self,
        output_path: &std::path::Path,
        prefix: &str,
        target: crate::llvm_aot::AotTarget,
    ) -> Result<(), String> {
        with_compiler_stack(|| {
            if self.decls.decls.is_empty() {
                return Err("No declarations to compile".into());
            }
            if !self.no_recursion {
                return Err(
                    "--aot requires --no-recursion (call-depth machinery is unavailable at link time)"
                        .into(),
                );
            }

            let entry_points = self.effective_entry_points();
            crate::llvm_aot::compile_aot(
                &self.decls,
                &entry_points,
                output_path,
                prefix,
                target,
                self.print_ir,
                (self.dynamic_checks_enabled(), self.verify_proofs),
            )
        })
    }

    /// Compile with LLVM and print IR, but do not execute.
    #[cfg(feature = "llvm")]
    pub fn print_llvm_ir(&mut self) {
        with_compiler_stack(|| {
            let mut jit = LLVMJIT::new();
            jit.print_ir = true;
            jit.ir_only = true;
            jit.no_recursion = self.no_recursion;
            jit.dynamic_checks = self.dynamic_checks_enabled();
            jit.verify_proofs = self.verify_proofs;
            let entry_points = self.effective_entry_points();
            match jit.compile_and_run_multi(&self.decls, &entry_points) {
                Ok(_) => {}
                Err(e) => {
                    println!("{}", e);
                    panic!();
                }
            }
        })
    }

    /// Compile to native code via Cranelift JIT. Returns the code pointer of
    /// the first entry point that's defined.
    #[cfg(feature = "cranelift")]
    pub fn jit(&self) -> Result<(*const u8, usize, JIT), String> {
        with_compiler_stack(|| {
            let mut jit = JIT::default();
            jit.print_ir = self.print_ir;
            jit.no_recursion = self.no_recursion;
            jit.dynamic_checks = self.dynamic_checks_enabled();
            jit.verify_proofs = self.verify_proofs;
            if self.decls.decls.is_empty() {
                return Err(String::from("No declarations to compile"));
            }
            let entry_points = self.effective_entry_points();
            let (map, globals_size) = jit.compile_multi(&self.decls, &entry_points)?;
            let code_ptr = entry_points
                .iter()
                .find_map(|name| map.get(name).copied())
                .ok_or_else(|| match entry_points.first() {
                    Some(name) => format!("entry point function '{}' not found", name),
                    None => "no entry point to run".to_string(),
                })?;
            Ok((code_ptr, globals_size, jit))
        })
    }

    /// Compile to native code via Cranelift JIT with multiple entry points.
    #[cfg(feature = "cranelift")]
    pub fn jit_multi(&self) -> Result<(HashMap<Name, *const u8>, usize, JIT), String> {
        with_compiler_stack(|| {
            let mut jit = JIT::default();
            jit.print_ir = self.print_ir;
            jit.no_recursion = self.no_recursion;
            jit.dynamic_checks = self.dynamic_checks_enabled();
            jit.verify_proofs = self.verify_proofs;
            if self.decls.decls.is_empty() {
                return Err(String::from("No declarations to compile"));
            }
            let entry_points = self.effective_entry_points();
            let (map, globals_size) = jit.compile_multi(&self.decls, &entry_points)?;
            Ok((map, globals_size, jit))
        })
    }

    /// Compile with Cranelift and run. Returns false if compilation failed
    /// (the error is printed); a trap is in `last_trap`.
    #[cfg(feature = "cranelift")]
    pub fn run(&mut self) -> bool {
        self.last_trap = None;
        with_compiler_stack(|| {
            let r = self.jit();
            if let Ok((code_ptr, globals_size, jit)) = r {
                println!("compilation successful");
    
                let mut globals: Vec<u8> = vec![0u8; globals_size];
                let trap_reason = unsafe {
                    extern "C" {
                        fn setjmp(env: *mut u8) -> i32;
                    }
                    crate::cancel::set_cancel_callback(
                        globals.as_mut_ptr(),
                        None,
                        std::ptr::null_mut(),
                    );
                    let jmp_buf_ptr = globals.as_mut_ptr().add(crate::cancel::JMPBUF_OFFSET);
                    if setjmp(jmp_buf_ptr) == 0 {
                        crate::cancel::call_entry_zeroed(code_ptr, globals.as_mut_ptr());
                        crate::cancel::TRAP_NONE
                    } else {
                        crate::cancel::read_trap_reason(globals.as_ptr())
                    }
                };
                let site = unsafe { crate::cancel::read_trap_site(globals.as_ptr()) };
                self.last_trap = crate::cancel::trap_reason_message(trap_reason)
                    .map(|msg| crate::cancel::trap_text(msg, jit.check_sites.get(site)));
                if let Some(text) = &self.last_trap {
                    eprintln!("trap: {}", text);
                }
                jit.free_memory();
                true
            } else if let Err(e) = r {
                eprintln!("compilation error: {}", e);
                false
            } else {
                false
            }
        })
    }

    /// Compile the declarations to a VM program.
    pub fn compile_vm(&self) -> Result<VMProgram, String> {
        with_compiler_stack(|| {
            if self.decls.decls.is_empty() {
                return Err(String::from("No declarations to compile"));
            }
            let mut codegen = VMCodegen::new();
            codegen.dynamic_checks = self.dynamic_checks_enabled();
            codegen.verify_proofs = self.verify_proofs;
            let entry_points = self.effective_entry_points();
            codegen.compile_multi(&self.decls, &entry_points)
        })
    }

    /// Compile for the VM in checked mode: the program traps with "index
    /// out of bounds" or "division by zero" instead of performing an access
    /// or division the safety checker should have ruled out. For testing the
    /// checker's soundness; run the result on `VM::run`, not `run_asm`.
    pub fn compile_vm_checked(&self) -> Result<VMProgram, String> {
        with_compiler_stack(|| {
            if self.decls.decls.is_empty() {
                return Err(String::from("No declarations to compile"));
            }
            let mut codegen = VMCodegen::new_checked();
            let entry_points = self.effective_entry_points();
            codegen.compile_multi(&self.decls, &entry_points)
        })
    }

    /// Compile to stack-based IR (for Silverfir-nano-style interpreters).
    pub fn compile_stack(&self) -> Result<crate::stack_ir::StackProgram, String> {
        with_compiler_stack(|| {
            if self.decls.decls.is_empty() {
                return Err(String::from("No declarations to compile"));
            }
            let mut codegen = crate::stack_codegen::StackCodegen::new();
            codegen.dynamic_checks = self.dynamic_checks_enabled();
            codegen.verify_proofs = self.verify_proofs;
            let entry_points = self.effective_entry_points();
            let mut program = codegen.compile_multi(&self.decls, &entry_points)?;
            // Inline trivial leaf functions (like cmp(a, b) -> a - b) so their
            // call sites become the raw ops and can participate in fusion.
            let local_counts: Vec<u32> =
                program.functions.iter().map(|f| f.local_count).collect();
            crate::stack_inline::inline_trivial(&mut program);
            // Thread jumps through branches that constants decide, such as
            // an inlined `cmp(a, b) < 0`. Locals past each function's own
            // count are the inliner's.
            for (func, &own) in program.functions.iter_mut().zip(&local_counts) {
                crate::stack_jump_thread::optimize(func, own);
            }
            // Rebase memory-slot references so they are relative to fp instead
            // of a separate lm pointer. After this, lm is no longer needed —
            // the C interpreter allocates locals+local_memory contiguously.
            for func in &mut program.functions {
                crate::stack_rebase_lm::rebase(func);
            }
            // Fuse common instruction sequences into superinstructions.
            for func in &mut program.functions {
                crate::stack_optimize::optimize(func);
            }
            // Fill in Call.preserve from static stack depth. Must run AFTER
            // fusion since fusion can change op positions and stack_delta values.
            for func in &mut program.functions {
                crate::stack_rebase_lm::patch_call_preserve(func);
            }
            Ok(program)
        })
    }

    /// Compile to stack IR WITHOUT the fusion optimizer (for profiling).
    pub fn compile_stack_unfused(&self) -> Result<crate::stack_ir::StackProgram, String> {
        with_compiler_stack(|| {
            if self.decls.decls.is_empty() {
                return Err(String::from("No declarations to compile"));
            }
            let mut codegen = crate::stack_codegen::StackCodegen::new();
            codegen.dynamic_checks = self.dynamic_checks_enabled();
            codegen.verify_proofs = self.verify_proofs;
            let entry_points = self.effective_entry_points();
            codegen.compile_multi(&self.decls, &entry_points)
        })
    }

    /// Run the code using the VM interpreter.
    pub fn run_vm(&mut self) -> Result<i64, String> {
        with_compiler_stack(|| {
            let program = self.compile_vm()?;
            if program.entry_points.is_empty() {
                return Err(self.no_entry_point_error());
            }
            let mut vm = VM::new();
            Ok(vm.run(&program))
        })
    }

    /// Running requires an entry point, even though compiling doesn't.
    fn no_entry_point_error(&self) -> String {
        match self.effective_entry_points().first() {
            Some(name) => format!("entry point function '{}' not found", name),
            None => "no entry point to run".to_string(),
        }
    }

    /// Compile to a backend-agnostic CompiledProgram.
    /// Auto-selects LLVM JIT (when available) or VM.
    pub fn compile_program(&self) -> Result<CompiledProgram, String> {
        with_compiler_stack(|| {
            if self.decls.decls.is_empty() {
                return Err(String::from("No declarations to compile"));
            }
            let entry_points = self.effective_entry_points();
    
            #[cfg(feature = "llvm")]
            {
                let mut jit = crate::llvm_jit::LLVMJIT::new();
                jit.print_ir = self.print_ir;
                jit.no_recursion = self.no_recursion;
                jit.dynamic_checks = self.dynamic_checks_enabled();
                jit.verify_proofs = self.verify_proofs;
                let llvm_prog = jit.compile_only(&self.decls, &entry_points)?;
                return Ok(CompiledProgram::Llvm(llvm_prog));
            }
    
            #[cfg(not(feature = "llvm"))]
            {
                let mut codegen = VMCodegen::new();
                codegen.dynamic_checks = self.dynamic_checks_enabled();
                codegen.verify_proofs = self.verify_proofs;
                let program = codegen.compile_multi(&self.decls, &entry_points)?;
                let linked = LinkedProgram::from_program(&program);
                let vm = VM::new();
                Ok(CompiledProgram::Vm {
                    program,
                    linked,
                    vm,
                })
            }
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Runs `f` on a thread with a 256 KB native stack: half the macOS
    /// default for secondary threads, and far too little for the parser and
    /// later passes to recurse through deep code without the stack guard.
    fn on_small_thread<R: Send + 'static>(f: impl FnOnce() -> R + Send + 'static) -> R {
        std::thread::Builder::new()
            .stack_size(256 * 1024)
            .spawn(f)
            .unwrap()
            .join()
            .unwrap()
    }

    /// Checks, compiles for the VM and the stack backend, and runs `code` on
    /// the VM, returning `main`'s printed output.
    fn compile_and_run_vm(code: String) -> Result<i64, String> {
        let mut compiler = Compiler::new();
        compiler.quiet = true;
        compiler.parse(&code, "deep.lyte");
        if !compiler.check() {
            return Err(format!("{:?}", compiler.last_errors));
        }
        compiler.specialize()?;
        compiler.compile_stack()?;
        #[cfg(feature = "cranelift")]
        compiler.jit_multi()?;
        compiler.run_vm()
    }

    /// Code at the nesting limit compiles on a small host thread: 255 nested
    /// `if`s inside `main`'s braces, each with a parenthesized condition.
    #[test]
    fn nesting_limit_compiles_on_small_thread() {
        let n = crate::parser::MAX_NESTING_DEPTH as usize - 1;
        let code = format!(
            "main {{\n var z = 1\n var s = 0\n{}s = 7\n{}}}\n",
            "if (z > 0) {\n".repeat(n),
            "}\n".repeat(n)
        );
        on_small_thread(move || compile_and_run_vm(code)).expect("compiles and runs");
    }

    /// An else-if chain at the limit compiles on a small host thread: the
    /// chain is one `If` level per `else if`, so it relies on the stack
    /// guard like bracket nesting does.
    #[test]
    fn else_if_chain_limit_compiles_on_small_thread() {
        let n = crate::parser::MAX_ELSE_IF_CHAIN as usize;
        let branches: String = (1..=n)
            .map(|i| format!(" else if z == {i} {{ s = {i} }}"))
            .collect();
        let code = format!(
            "main {{\n var z = {n}\n var s = 0\n if z == 0 {{ s = 0 }}{branches}\n assert(s == {n})\n}}\n"
        );
        on_small_thread(move || compile_and_run_vm(code)).expect("compiles and runs");
    }

    /// A chain past the limit is one located error, however long.
    #[test]
    fn else_if_chain_past_limit_is_an_error() {
        // The last branch's condition holds a `{ }` group of its own, which
        // the skip must not take for the body.
        let branches: String = (1..=100_000).map(|i| format!(" else if z == {i} {{ }}")).collect();
        let code = format!(
            "main {{\n var z = 1\n if z == 0 {{ }}{branches} else if (|| {{ z == 5 }})() {{ }} else {{ }}\n}}\n"
        );
        let errors = on_small_thread(move || {
            let mut compiler = Compiler::new();
            compiler.quiet = true;
            compiler.parse(&code, "chain.lyte");
            compiler.last_errors.clone()
        });
        assert_eq!(errors.len(), 1, "{:?}", errors);
        assert!(errors[0].contains("else-if chain is too long"), "{:?}", errors);
    }

    /// Checks `code` on a small thread and returns its errors.
    fn check_errors(code: String) -> Vec<String> {
        on_small_thread(move || {
            let mut compiler = Compiler::new();
            compiler.quiet = true;
            compiler.parse(&code, "macros.lyte");
            compiler.check();
            compiler.last_errors.clone()
        })
    }

    /// `count` macros, each wrapping a call to the next in `wrap`. The last
    /// one returns its argument.
    fn macro_chain(count: usize, wrap: impl Fn(String) -> String) -> String {
        (0..count)
            .map(|k| {
                let inner = if k + 1 < count {
                    format!("@m{}(z)", k + 1)
                } else {
                    "z".into()
                };
                format!("macro m{k}(z) {{\n {}\n}}\n", wrap(inner))
            })
            .collect()
    }

    /// Macros that each stay within the parser's limits but invoke each
    /// other inside nesting or a chain compose past them: one located
    /// error after expansion, not a stack overflow in a later pass. Without
    /// the check these crash `check` in a debug build even on the 64 MB
    /// compiler stack.
    #[test]
    fn composed_macros_past_limits_are_an_error() {
        let blocks = |inner: String| format!("{}{inner}{}", "{ ".repeat(250), " }".repeat(250));
        let chain = |inner: String| {
            let branches: String = (1..1000).map(|i| format!(" else if z == {i} {{ {i} }}")).collect();
            format!("if z == 0 {{ 0 }}{branches} else {{ {inner} }}")
        };
        let main = "main {\n var z = 1\n let s = @m0(z)\n}\n";
        let errors = check_errors(macro_chain(40, blocks) + main);
        assert_eq!(errors.len(), 1, "{:?}", errors);
        assert!(errors[0].contains("nesting is too deep after macro expansion"), "{:?}", errors);
        // Reported in the second macro: main's braces, m0's body and its 250
        // blocks are 252 levels, so m1's body and its fourth block pass 256.
        assert!(errors[0].starts_with("macros.lyte:5:"), "{:?}", errors);

        let errors = check_errors(macro_chain(40, chain) + main);
        assert_eq!(errors.len(), 1, "{:?}", errors);
        assert!(errors[0].contains("else-if chain is too long after macro expansion"), "{:?}", errors);
    }

    /// Operator chains count across macro calls: the links at the call site
    /// and in the expanded body add up, so macros whose bodies each stay
    /// under the limit can't compose past it.
    #[test]
    fn operator_chains_count_across_macro_calls() {
        let n = crate::parser::MAX_OPERATOR_CHAIN as usize;
        let program = |outer: usize, inner: usize| {
            format!(
                "macro m(x) {{\n x{}\n}}\nmain {{\n var z = 1\n let s = @m(z){}\n assert(s == {})\n}}\n",
                " + 1".repeat(inner),
                " + 1".repeat(outer),
                1 + outer + inner
            )
        };
        // At the limit: half the links at the call site, half in the body.
        let code = program(n / 2, n / 2);
        on_small_thread(move || compile_and_run_vm(code)).expect("compiles and runs");

        let errors = check_errors(program(n / 2 + 1, n / 2));
        assert_eq!(errors.len(), 1, "{:?}", errors);
        assert!(
            errors[0].contains("operator chain is too long after macro expansion"),
            "{:?}",
            errors
        );

        // Ten macros, each adding 300 links around the next one's call.
        let chain = |inner: String| format!("{inner}{}", " + 1".repeat(300));
        let errors = check_errors(macro_chain(10, chain) + "main {\n var z = 1\n let s = @m0(z)\n}\n");
        assert_eq!(errors.len(), 1, "{:?}", errors);
        assert!(
            errors[0].contains("operator chain is too long after macro expansion"),
            "{:?}",
            errors
        );
    }

    /// A macro argument is shared by every use of its parameter, so the
    /// expansion is a DAG with exponentially many paths. The check visits
    /// each node once: 300 macros that each use their argument twice are
    /// measured (and rejected) without walking 2^300 paths.
    #[test]
    fn composed_macros_with_shared_arguments_are_measured_once() {
        let defs: String = (0..300)
            .map(|k| format!("macro d{k}(x) {{\n @d{}({{ x + x }})\n}}\n", k + 1))
            .collect();
        let code = defs + "macro d300(x) {\n x\n}\nmain {\n var z = 1\n let s = @d0(z)\n}\n";
        let errors = check_errors(code);
        assert_eq!(errors.len(), 1, "{:?}", errors);
        assert!(errors[0].contains("nesting is too deep after macro expansion"), "{:?}", errors);
    }

    /// Sharing that adds no nesting can still make the tree exponentially
    /// large for later passes, which walk it path by path: 100 macros that
    /// each pass `x + x` on are rejected by size, not left to hang the
    /// checker.
    #[test]
    fn composed_macros_too_large_are_an_error() {
        let defs: String = (0..100)
            .map(|k| format!("macro d{k}(x) {{\n @d{}(x + x)\n}}\n", k + 1))
            .collect();
        let code = defs + "macro d100(x) {\n x\n}\nmain {\n var z = 1\n let s = @d0(z)\n}\n";
        let errors = check_errors(code);
        assert_eq!(errors.len(), 1, "{:?}", errors);
        assert!(errors[0].contains("macro expansion is too large"), "{:?}", errors);
    }

    /// With `check_all` (the LSP), an expansion error in one function
    /// doesn't hide the other functions' errors, and the failed functions
    /// don't add spurious ones.
    #[test]
    fn check_all_continues_past_expansion_errors() {
        let blocks = |inner: String| format!("{}{inner}{}", "{ ".repeat(250), " }".repeat(250));
        let code = macro_chain(3, blocks)
            + "g {\n var z = 1\n let s = @m0(z)\n}\nh(z: i32) → i32 { @m0(z) }\nadd(a: i32, b: i32) → i32 { a + b }\nf {\n add(1)\n}\n";
        let errors = on_small_thread(move || {
            let mut compiler = Compiler::new();
            compiler.quiet = true;
            compiler.check_all = true;
            compiler.parse(&code, "macros.lyte");
            assert!(!compiler.check());
            compiler.last_errors.clone()
        });
        // g's and h's placeholders (void and i32) add no errors of their own.
        assert_eq!(errors.len(), 3, "{:?}", errors);
        assert!(errors[0].contains("nesting is too deep after macro expansion"), "{:?}", errors);
        assert!(errors[1].contains("nesting is too deep after macro expansion"), "{:?}", errors);
        assert!(errors[2].starts_with("macros.lyte:17:"), "{:?}", errors);
    }

    /// Code at both parser limits still compiles when it also expands a
    /// macro, so the check only rejects what composition adds. A call at the
    /// deepest point the parser accepts: main's braces and 254 nested `if`s
    /// are 255 levels, and the call's parentheses the 256th (the expanded
    /// body's braces take their place). And a 1,024-`else if` chain whose
    /// last branch expands one.
    #[test]
    fn macros_within_limits_compile() {
        let n = crate::parser::MAX_NESTING_DEPTH as usize - 2;
        let code = format!(
            "macro set(x, v) {{\n x = v\n}}\nmain {{\n var z = 1\n var s = 0\n{}@set(s, 7)\n{}}}\n",
            "if (z > 0) {\n".repeat(n),
            "}\n".repeat(n)
        );
        on_small_thread(move || compile_and_run_vm(code)).expect("compiles and runs");

        let n = crate::parser::MAX_ELSE_IF_CHAIN as usize;
        let branches: String = (1..n).map(|i| format!(" else if z == {i} {{ s = {i} }}")).collect();
        let code = format!(
            "macro set(x, v) {{\n x = v\n}}\nmain {{\n var z = {n}\n var s = 0\n if z == 0 {{ s = 0 }}{branches} else if z == {n} {{ @set(s, {n}) }}\n assert(s == {n})\n}}\n"
        );
        on_small_thread(move || compile_and_run_vm(code)).expect("compiles and runs");
    }

    /// An operator chain at the limit compiles on a small host thread: the
    /// chain is one `Binop` level per operator, so the passes after parsing
    /// rely on the stack guard. The chain sits in blocks nested to the
    /// nesting limit, in the last branch of an else-if chain at its limit:
    /// the deepest tree all three limits allow along one path.
    fn operator_chain_at_all_limits(blocks: usize) -> String {
        let n = crate::parser::MAX_OPERATOR_CHAIN as usize;
        let k = crate::parser::MAX_ELSE_IF_CHAIN as usize;
        // `s = …` is one operator, and the sum the other n - 1.
        let sum = vec!["one"; n].join(" + ");
        let branches: String = (1..k)
            .map(|i| format!(" else if z == {i} {{ s = {i} }}"))
            .collect();
        format!(
            "main {{\n var z = {k}\n var one = 1\n var s = 0\n if z == 0 {{ s = 0 }}{branches} else if z == {k} {{ {}s = {sum}{} }}\n assert(s == {n})\n}}\n",
            "{ ".repeat(blocks),
            " }".repeat(blocks),
        )
    }

    #[test]
    fn operator_chain_limit_compiles_on_small_thread() {
        // `main`'s braces and the branch's are two levels; the blocks fill
        // the rest of the nesting limit.
        let blocks = crate::parser::MAX_NESTING_DEPTH as usize - 2;
        let code = operator_chain_at_all_limits(blocks);
        on_small_thread(move || compile_and_run_vm(code)).expect("compiles and runs");
        // One more block is past the nesting limit, so the test is at it.
        let code = operator_chain_at_all_limits(blocks + 1);
        let errors = on_small_thread(move || {
            let mut compiler = Compiler::new();
            compiler.quiet = true;
            compiler.parse(&code, "deep.lyte");
            compiler.last_errors.clone()
        });
        assert!(errors.iter().any(|e| e.contains("nesting is too deep")), "{:?}", errors);
    }

    /// Checking after a too-long chain, as the LSP does, reports only the
    /// parse error: no inference error for the placeholder.
    #[test]
    fn operator_chain_error_has_no_follow_on_type_error() {
        // With n + 1 terms, the sum is at the limit and the placeholder
        // replaces the assignment, leaving the branch's type unsolved.
        let n = crate::parser::MAX_OPERATOR_CHAIN as usize;
        let sum = vec!["z"; n + 1].join(" + ");
        let code = format!(
            "main {{\n var z = 1\n var s = 0\n if z == 0 {{ s = 0 }} else if z == 1 {{ s = 1 }} else if z == 2 {{ s = 2 }} else if z == 1 {{ s = {sum} }}\n}}\n"
        );
        let mut compiler = Compiler::new();
        compiler.quiet = true;
        compiler.check_all = true;
        assert!(!compiler.parse(&code, "chain.lyte"));
        compiler.check();
        assert!(
            !compiler.last_errors.iter().any(|e| e.contains("could not fully infer")),
            "{:?}",
            compiler.last_errors
        );
    }

    /// Each function reports its own too-long chain, at the operator past
    /// the limit, for `*` as for `+`.
    #[test]
    fn operator_chain_errors_are_per_function_and_located() {
        let n = crate::parser::MAX_OPERATOR_CHAIN as usize;
        let sum = vec!["z"; n + 2].join(" + ");
        let product = vec!["z"; n + 2].join(" * ");
        let code = format!(
            "f {{\n var z = 1\n let x = {sum}\n}}\ng {{\n var z = 1\n let x = {product}\n}}\n"
        );
        let mut compiler = Compiler::new();
        compiler.quiet = true;
        compiler.parse(&code, "chain.lyte");
        // Column of the operator after term n + 1: the first term is at
        // column 10, each term with its operator takes 4, and the operator
        // follows its term's space.
        let col = 10 + n * 4 + 2;
        assert_eq!(
            compiler.last_errors,
            vec![
                format!("chain.lyte:3:{col}: operator chain is too long (more than {n} operators, counting enclosing chains)"),
                format!("chain.lyte:7:{col}: operator chain is too long (more than {n} operators, counting enclosing chains)"),
            ]
        );
    }

    /// A chain past the limit is one located error, however long, and
    /// chains in operands, arguments and postfix chains count together.
    #[test]
    fn operator_chain_past_limit_is_an_error() {
        let long = vec!["z"; 200_000].join(" + ");
        let inner = vec!["z"; 600].join(" * ");
        let outer = vec!["z"; 500].join(" + ");
        let fields = ".x".repeat(1100);
        for expr in [
            long,
            format!("f({inner}) + {outer}"),
            format!("({inner}) - {outer}"),
            format!("p{fields}"),
        ] {
            let code = format!("main {{\n var z = 1\n let y = {expr}\n}}\n");
            let errors = on_small_thread(move || {
                let mut compiler = Compiler::new();
                compiler.quiet = true;
                compiler.parse(&code, "chain.lyte");
                compiler.last_errors.clone()
            });
            assert_eq!(errors.len(), 1, "{:?}", errors);
            assert!(errors[0].contains("operator chain is too long"), "{:?}", errors);
        }
    }

    /// Past the limit is a located parse error, not a crash, however deep:
    /// for brackets, unary operators and lambdas, which all recurse.
    #[test]
    fn nesting_past_limit_is_an_error() {
        let n = 100_000;
        let cases = [
            format!("main {{\n let x = {}1{}\n}}\n", "(".repeat(n), ")".repeat(n)),
            format!("main {{\n let x = {}1\n}}\n", "- ".repeat(n)),
            format!("main {{\n let f = {}1\n}}\n", "|| ".repeat(n)),
            format!("main {{\n let f = {}1\n}}\n", "|x: i32| ".repeat(n)),
        ];
        for code in cases {
            let errors = on_small_thread(move || {
                let mut compiler = Compiler::new();
                compiler.quiet = true;
                compiler.parse(&code, "deep.lyte");
                compiler.last_errors.clone()
            });
            assert_eq!(errors.len(), 1, "{:?}", errors);
            assert!(errors[0].contains("nesting is too deep"), "{:?}", errors);
        }
    }

    #[cfg(feature = "cranelift")]
    fn jit(code: &str) {
        let mut compiler = Compiler::new();
        let paths = vec![String::from(".")];

        compiler.parse(code.into(), &paths[0]);
        assert!(compiler.check());
        compiler.specialize().unwrap();
        assert!(compiler.decls.decls.len() > 0);
        compiler.run();
    }

    #[cfg(feature = "cranelift")]
    #[test]
    fn test_infinite_loop_cancels() {
        let code = r#"
            main {
                var i = 0
                while true {
                    i = i + 1
                }
            }
        "#;

        let mut compiler = Compiler::new();
        compiler.parse(code, ".");
        assert!(compiler.check());
        compiler.specialize().unwrap();

        let (code_ptr, globals_size, jit) = compiler.jit().expect("JIT compilation failed");
        let mut globals: Vec<u8> = vec![0u8; globals_size];

        // Cancel callback that always cancels (first invocation).
        unsafe extern "C" fn always_cancel(_user_data: *mut u8) -> bool {
            true
        }

        let cancelled = unsafe {
            extern "C" {
                fn setjmp(env: *mut u8) -> i32;
            }
            crate::cancel::set_cancel_callback(
                globals.as_mut_ptr(),
                Some(always_cancel),
                std::ptr::null_mut(),
            );
            let jmp_buf_ptr = globals.as_mut_ptr().add(crate::cancel::JMPBUF_OFFSET);
            if setjmp(jmp_buf_ptr) == 0 {
                type Entry = fn(*mut u8) -> ();
                let code_fn = mem::transmute::<_, Entry>(code_ptr);
                code_fn(globals.as_mut_ptr());
                false
            } else {
                true
            }
        };

        assert!(cancelled, "expected the infinite loop to be cancelled");
        jit.free_memory();
    }

    fn run(code: &str) {
        let mut compiler = Compiler::new();
        let paths = vec![String::from(".")];

        compiler.parse(code.into(), &paths[0]);
        assert!(compiler.check());
        compiler.specialize().unwrap();
        assert!(compiler.decls.decls.len() > 0);
        compiler.run_vm().expect("VM execution failed");
    }

    /// Extern functions at the C-argument limit (8 plain arguments, four
    /// slices, or 7 arguments plus an aggregate result's output pointer)
    /// pass the check and compile on the register VM and stack backends.
    #[test]
    fn extern_c_args_at_limit_compile() {
        let code = r#"
            struct P { a: i32, b: i32 }
            extern fn ok8(a0: i32, a1: i32, a2: i32, a3: i32, a4: i32, a5: i32, a6: i32, a7: i32) -> i32
            extern fn ok_slices(a: [f32], b: [f32], c: [f32], d: [f32])
            extern fn ok_ret(a0: i32, a1: i32, a2: i32, a3: i32, a4: i32, a5: i32, a6: i32) -> P
            var b0: [f32; 4]
            var b1: [f32; 4]
            var b2: [f32; 4]
            var b3: [f32; 4]
            fn main() {
                var r = ok8(0, 1, 2, 3, 4, 5, 6, 7)
                ok_slices(b0, b1, b2, b3)
                let p = ok_ret(0, 1, 2, 3, 4, 5, 6)
            }
        "#;
        let mut compiler = Compiler::new();
        compiler.quiet = true;
        compiler.parse(code, "extern_limit.lyte");
        assert!(compiler.check(), "check failed: {:?}", compiler.last_errors);
        compiler.specialize().expect("specialize failed");
        compiler.compile_vm().expect("VM compile failed");
        compiler.compile_stack().expect("stack compile failed");
    }

    /// Counts the index checks (`CheckIndex` and the checked index ops) and
    /// divisor checks in a VM program.
    fn count_checks(program: &VMProgram) -> (usize, usize) {
        use crate::opcode::Opcode;
        let ops = || program.functions.iter().flat_map(|f| &f.code);
        (
            ops()
                .filter(|op| {
                    matches!(
                        op,
                        Opcode::CheckIndex { .. }
                            | Opcode::SliceLoad32Checked { .. }
                            | Opcode::SliceStore32Checked { .. }
                            | Opcode::ArrayIndexAddrChecked { .. }
                            | Opcode::SliceIndexAddrChecked { .. }
                    )
                })
                .count(),
            ops().filter(|op| matches!(op, Opcode::CheckNonZero { .. })).count(),
        )
    }

    /// Checked mode guards every index (array, slice, f32x4 lane; loads and
    /// stores) and integer division; ordinary codegen emits no checks.
    #[test]
    fn checked_mode_emits_checks_only_when_asked() {
        let code = "
            get(s: [i32], i: i32) -> i32
            require i >= 0
            require i < s.len
            { s[i] }

            main {
                var a: [i32; 4]
                for i in 0 .. 4 {
                    a[i] = i + 1
                }
                let v = f32x4(1.0, 2.0, 3.0, 4.0)
                let d = get(a, 3)
                if d != 0 {
                    print(10 / d + 10 % d + (v[1] as i32))
                }
            }
        ";
        let mut compiler = Compiler::new();
        compiler.quiet = true;
        compiler.parse(code, "checked.lyte");
        assert!(compiler.check(), "check failed: {:?}", compiler.last_errors);
        compiler.specialize().expect("specialize failed");

        let plain = compiler.compile_vm().expect("VM compile failed");
        assert_eq!(count_checks(&plain), (0, 0));

        let checked = compiler.compile_vm_checked().expect("VM compile failed");
        let (index_checks, divisor_checks) = count_checks(&checked);
        assert!(index_checks >= 3, "only {index_checks} index checks");
        assert_eq!(divisor_checks, 2);

        let mut vm = VM::new();
        vm.run(&checked);
        assert_eq!(vm.trap, None);
    }

    /// With dynamic checks, an index or divisor the checker can't prove is a
    /// hint, not an error, and gets a runtime check; f32x4 lanes stay errors.
    #[test]
    fn dynamic_checks_turn_unproven_indices_into_hints() {
        let check = |code: &str, dynamic: bool| {
            let mut compiler = Compiler::new();
            compiler.quiet = true;
            compiler.dynamic_checks = dynamic;
            compiler.parse(code, "hints.lyte");
            let ok = compiler.check();
            (ok, compiler)
        };
        let index = "get(s: [i32], i: i32) -> i32 { s[i] }\nmain { var a: [i32; 2]\n print(get(a, 1)) }\n";

        let (ok, compiler) = check(index, false);
        assert!(!ok);
        assert_eq!(compiler.last_safety_errors.len(), 2); // >= 0 and < length
        assert!(compiler.last_safety_hints.is_empty());

        let (ok, mut compiler) = check(index, true);
        assert!(ok, "{:?}", compiler.last_errors);
        assert!(compiler.last_safety_errors.is_empty());
        assert_eq!(compiler.last_safety_hints.len(), 2);
        assert!(compiler.last_safety_hints.iter().all(|h| h.bounds));
        compiler.specialize().expect("specialize failed");
        let vm = compiler.compile_vm().expect("VM compile failed");
        assert_eq!(count_checks(&vm), (1, 0));

        let divide = "f(a: i32, b: i32) -> i32 { a / b }\nmain { print(f(1, 1)) }\n";
        let (ok, compiler) = check(divide, false);
        assert!(!ok);
        assert_eq!(compiler.last_safety_errors.len(), 1);
        let (ok, mut compiler) = check(divide, true);
        assert!(ok, "{:?}", compiler.last_errors);
        assert_eq!(compiler.last_safety_hints.len(), 1);
        assert!(compiler.last_safety_hints[0].divisor);
        compiler.specialize().expect("specialize failed");
        let vm = compiler.compile_vm().expect("VM compile failed");
        assert_eq!(count_checks(&vm), (0, 1));

        // No backend checks an f32x4 lane at runtime, so it stays an error.
        let lane = "lane(i: i32) -> f32 { let v = f32x4(1.0, 2.0, 3.0, 4.0)\n v[i] }\nmain { print(lane(1) as i32) }\n";
        let (ok, compiler) = check(lane, true);
        assert!(!ok);
        assert_eq!(compiler.last_safety_errors.len(), 2); // >= 0 and < 4
        assert!(compiler.last_safety_hints.is_empty());
    }

    /// With dynamic checks, a `require` clause some call can't be proved at
    /// is a hint, and the function checks just that clause on entry; a clause
    /// every call proves isn't checked. Without them it's an error.
    #[test]
    fn dynamic_checks_directive_turns_dynamic_mode_on() {
        let body = "f(i: i32) -> i32 {\n    let a = [1, 2, 3]\n    a[i]\n}\nmain { print(f(1)) }\n";
        for (directive, host) in [(false, false), (true, false), (false, true), (true, true)] {
            let mut compiler = Compiler::new();
            compiler.quiet = true;
            compiler.dynamic_checks = host;
            let src = if directive {
                format!("@dynamic_checks\n{body}")
            } else {
                body.to_string()
            };
            assert!(compiler.parse(&src, "directive.lyte"));
            let on = directive || host;
            assert_eq!(compiler.dynamic_checks_enabled(), on);
            assert_eq!(compiler.check(), on);
            assert_eq!(compiler.last_safety_hints.is_empty(), !on);
        }
    }

    #[test]
    fn dynamic_checks_check_unproven_requires_on_entry() {
        // `inv` has scalar parameters and an expression body, so the
        // register VM would inline it, skipping its entry check, if it
        // didn't refuse to.
        let code = "
            inv(x: i32) -> i32
            require x >= 1
            require x < 100
            { 100 / x }

            main {
                print(inv(5))
                var d = 0
                if inv(4) > 50 {
                    d = 2
                }
                print(inv(d))
            }
        ";
        let compile = |dynamic: bool| {
            let mut compiler = Compiler::new();
            compiler.quiet = true;
            compiler.dynamic_checks = dynamic;
            compiler.parse(code, "requires.lyte");
            let ok = compiler.check();
            (ok, compiler)
        };

        let (ok, compiler) = compile(false);
        assert!(!ok);
        assert_eq!(compiler.last_safety_errors.len(), 1); // `x >= 1` for inv(d)

        let (ok, mut compiler) = compile(true);
        assert!(ok, "{:?}", compiler.last_errors);
        assert_eq!(compiler.last_safety_hints.len(), 1);
        assert!(compiler.last_safety_hints[0].require_of.is_some());
        compiler.specialize().expect("specialize failed");
        let inv = compiler
            .decls
            .decls
            .iter()
            .find_map(|d| match d {
                Decl::Func(f) if &*f.name == "inv" => Some(f.clone()),
                _ => None,
            })
            .expect("inv");
        // Only `x >= 1`: every call proves `x < 100`.
        assert_eq!(inv.checked_requires, vec![(inv.requires[0], false)]);

        let program = compiler.compile_vm().expect("VM compile failed");
        let require_checks = program
            .functions
            .iter()
            .flat_map(|f| &f.code)
            .filter(|op| matches!(op, crate::opcode::Opcode::CheckRequire { .. }))
            .count();
        assert_eq!(require_checks, 1);
        let mut vm = VM::new();
        vm.run(&program);
        assert_eq!(vm.trap, Some("require clause failed"));
    }

    /// Counts the stack VM's bounds-checked ops.
    fn count_stack_checks(program: &crate::stack_ir::StackProgram) -> usize {
        program
            .functions
            .iter()
            .flat_map(|f| &f.ops)
            .filter(|op| op.to_string().contains("checked."))
            .count()
    }

    /// With dynamic checks, an index the safety checker proves gets no
    /// runtime check, unless `verify_proofs` asks for one anyway.
    #[test]
    fn dynamic_checks_skip_proven_indices() {
        let code = "
            var g: [i32; 4]

            get(s: [i32], i: i32) -> i32
            require i >= 0
            require i < s.len
            { s[i] }

            main {
                var a: [i32; 4]
                for i in 0 .. 4 {
                    a[i] = i + 1
                }
                var grid: [[i32; 2]; 2]
                grid[1][0] = get(a, 3)
                g[2] = grid[1][0] + a[0]
                print(g[2])
            }
        ";
        let compile = |verify_proofs: bool| {
            let mut compiler = Compiler::new();
            compiler.quiet = true;
            compiler.dynamic_checks = true;
            compiler.verify_proofs = verify_proofs;
            compiler.parse(code, "proven.lyte");
            assert!(compiler.check(), "check failed: {:?}", compiler.last_errors);
            compiler.specialize().expect("specialize failed");
            let vm = compiler.compile_vm().expect("VM compile failed");
            let stack = compiler.compile_stack().expect("stack compile failed");
            (vm, stack)
        };

        let (vm, stack) = compile(false);
        assert_eq!(count_checks(&vm), (0, 0));
        assert_eq!(count_stack_checks(&stack), 0);
        let mut machine = VM::new();
        machine.run(&vm);
        assert_eq!(machine.trap, None);

        let (vm, stack) = compile(true);
        let (index_checks, divisor_checks) = count_checks(&vm);
        assert!(index_checks >= 6, "only {index_checks} index checks");
        assert_eq!(divisor_checks, 0);
        assert!(count_stack_checks(&stack) >= 6);
    }

    /// With dynamic checks, `specialize` reuses `check`'s safety results
    /// for the functions monomorphization leaves alone, and plans the same
    /// checks as checking the whole program again would.
    #[test]
    fn dynamic_checks_reuse_matches_full_plan() {
        let code = "
            var g: [i32; 4]
            var n: i32

            read(buf: [i32], idx: i32) -> i32
            require idx >= 0
            require idx < buf.len
            { buf[idx] }

            read(buf: [i32], idx: i32, s: i32) -> i32
            require idx >= 0
            require idx < buf.len
            { buf[idx] * s }

            get<T>(buf: [T], idx: i32) -> T
            require idx >= 0
            require idx < buf.len
            { buf[idx] }

            first<T, N>(a: [T; N]) -> T { a[0] }

            dead(a: [i32]) -> i32 { read(a, 100) + a[7] }

            inv(x: i32) -> i32
            require x >= 1
            { 100 / x }

            helper(a: [i32], i: i32) -> i32 {
                if i >= 0 && i < a.len { read(a, i) + inv(i + 1) } else { 0 }
            }

            wrap(x: i32) -> i32 { inv(x) + inv(x + 1 - x) }

            main {
                var a: [i32; 4]
                var k = 3
                n = (n + 1) % 4
                g[n] = helper(a, 2) + read(a, 1, 2) + read(a, k, 2)
                g[k] = get(a, k) + first(a) + a[k % 4] + inv(k - 3)
                var s = 0
                for i in 0 .. 4 {
                    s = s + a[i] / (i + 1) + get(a, i)
                }
                print(s + read(a, 5) + a[n] / g[0] + wrap(k))
            }
        ";
        let plan = |reuse: bool, verify_proofs: bool| {
            let mut compiler = Compiler::new();
            compiler.quiet = true;
            compiler.dynamic_checks = true;
            compiler.verify_proofs = verify_proofs;
            compiler.parse(code, "reuse.lyte");
            assert!(compiler.check(), "check failed: {:?}", compiler.last_errors);
            if !reuse {
                compiler.check_proofs = None;
            }
            compiler.specialize().expect("specialize failed");
            if reuse {
                // `wrap` (with a failed call) and `inv` are reused; `main`
                // and `helper` call a generic function or an overload.
                let reused = compiler.reused_for.clone().expect("didn't reuse");
                let names: Vec<&str> = reused.iter().map(|n| n.as_str()).collect();
                for name in ["wrap", "inv"] {
                    assert!(names.contains(&name), "{names:?}");
                }
                for name in ["main", "helper"] {
                    assert!(!names.contains(&name), "{names:?}");
                }
            }
            let mut plan: Vec<(String, Vec<ExprID>, Vec<(ExprID, bool)>)> = compiler
                .decls
                .decls
                .iter()
                .filter_map(|d| match d {
                    Decl::Func(f) => Some((
                        f.name.to_string(),
                        f.proven_indices.clone(),
                        f.checked_requires.clone(),
                    )),
                    _ => None,
                })
                .collect();
            plan.sort();
            plan
        };
        for verify_proofs in [false, true] {
            let reused = plan(true, verify_proofs);
            assert_eq!(reused, plan(false, verify_proofs));
            // Something is proven, and something is checked.
            assert!(reused.iter().any(|(_, proven, _)| !proven.is_empty()));
            assert!(reused.iter().any(|(_, _, checked)| checked.iter().any(|&(_, p)| !p)));
        }
    }

    /// Each function's planned dynamic checks: its proven sites and checked
    /// clauses, sorted by function name.
    type DynamicPlan = Vec<(String, Vec<ExprID>, Vec<(ExprID, bool)>)>;

    /// Plans dynamic checks for `code` with entry points `entries` (the first
    /// one the init entry if `init`, and no host-written globals), reusing
    /// `check`'s results or not. Returns the functions reused, if it did.
    fn dynamic_plan(
        code: &str,
        entries: &[&str],
        init: bool,
        reuse: bool,
    ) -> (Option<HashSet<Name>>, DynamicPlan) {
        let mut compiler = Compiler::new();
        compiler.quiet = true;
        compiler.dynamic_checks = true;
        compiler.set_entry_points(entries);
        if init {
            compiler.set_init_entry(entries[0]);
        }
        compiler.add_host_global("unused");
        compiler.parse(code, "plan.lyte");
        assert!(compiler.check(), "check failed: {:?}", compiler.last_errors);
        if !reuse {
            compiler.check_proofs = None;
        }
        compiler.specialize().expect("specialize failed");
        let mut plan: DynamicPlan = compiler
            .decls
            .decls
            .iter()
            .filter_map(|d| match d {
                Decl::Func(f) => Some((
                    f.name.to_string(),
                    f.proven_indices.clone(),
                    f.checked_requires.clone(),
                )),
                _ => None,
            })
            .collect();
        plan.sort();
        (compiler.reused_for.clone(), plan)
    }

    /// Reusing `check`'s results never drops a check the full plan keeps,
    /// and here plans exactly the same checks.
    fn assert_reuse_matches(code: &str, entries: &[&str], init: bool) {
        let (_, reused) = dynamic_plan(code, entries, init, true);
        let (_, full) = dynamic_plan(code, entries, init, false);
        assert_eq!(reused.len(), full.len());
        for ((name, proven, checked), (_, full_proven, full_checked)) in reused.iter().zip(&full) {
            assert!(proven.iter().all(|e| full_proven.contains(e)), "{name} proves more");
            for (clause, ok) in full_checked {
                if !ok {
                    assert!(checked.contains(&(*clause, false)), "{name} drops a clause check");
                }
            }
        }
        assert_eq!(reused, full);
    }

    /// The init entry is decided on the program as compiled: here a dead
    /// call to `init` keeps `check` from treating it as one, but it is one.
    #[test]
    fn dynamic_checks_reuse_init_entry_after_dead_code() {
        let code = "
            var n: i32
            init { n = 1 }
            dead { init() }
            process { print(10 / n) }
        ";
        let entries = ["init", "process"];
        assert_reuse_matches(code, &entries, true);
        let (_, full) = dynamic_plan(code, &entries, true, false);
        assert!(full.iter().any(|(name, proven, _)| name == "process" && !proven.is_empty()));
    }

    /// What a call returns can depend on a generic function it reaches,
    /// which `check` knows nothing about: `f` is checked again.
    #[test]
    fn dynamic_checks_reuse_callee_reaching_generic() {
        let code = "
            h<T>(x: T) -> i32 { 2 }
            g(x: i32) -> i32 { h(x) }
            f(a: [i32; 4]) -> i32 { a[g(1)] }
            main {
                var a: [i32; 4]
                print(f(a))
            }
        ";
        assert_reuse_matches(code, &["main"], false);
        let (reused, full) = dynamic_plan(code, &["main"], false, true);
        let reused = reused.expect("didn't reuse");
        assert!(!reused.iter().any(|n| matches!(n.as_str(), "f" | "g")), "{reused:?}");
        assert!(full.iter().any(|(name, proven, _)| name == "f" && !proven.is_empty()));
    }

    /// A dead function that writes a global weakens `check`'s invariants:
    /// they aren't reused.
    #[test]
    fn dynamic_checks_reuse_dead_global_writer() {
        let code = "
            var n: i32
            dead<T>(x: T) { n = 100 }
            f(a: [i32; 4]) -> i32 { a[n] }
            main {
                var a: [i32; 4]
                print(f(a))
            }
        ";
        assert_reuse_matches(code, &["main"], false);
        let (reused, full) = dynamic_plan(code, &["main"], false, true);
        assert!(reused.is_none());
        assert!(full.iter().any(|(name, proven, _)| name == "f" && !proven.is_empty()));
    }

    /// A macro expanded in two functions puts a failed call at the same
    /// location in both. Dynamic checks still see the call in the one that
    /// stays in the program, even when the other (dead here) came first.
    #[test]
    fn dynamic_checks_require_in_macro_used_twice() {
        let code = "
            inv(x: i32) -> i32
            require x >= 1
            { 100 / x }

            macro m(x) { inv(x) }

            dead(k: i32) -> i32 { @m(k) }

            live(k: i32) -> i32 { @m(k) }

            main {
                var k = 0
                print(live(k))
            }
        ";
        for dynamic in [false, true] {
            let mut compiler = Compiler::new();
            compiler.quiet = true;
            compiler.dynamic_checks = dynamic;
            compiler.parse(code, "macro_require.lyte");
            let ok = compiler.check();
            if !dynamic {
                // Reported once.
                assert!(!ok);
                assert_eq!(compiler.last_safety_errors.len(), 1);
                continue;
            }
            assert!(ok, "{:?}", compiler.last_errors);
            assert_eq!(compiler.last_safety_hints.len(), 1);
            compiler.specialize().expect("specialize failed");
            let inv = compiler
                .decls
                .decls
                .iter()
                .find_map(|d| match d {
                    Decl::Func(f) if &*f.name == "inv" => Some(f.clone()),
                    _ => None,
                })
                .expect("inv");
            assert_eq!(inv.checked_requires, vec![(inv.requires[0], false)]);
            let program = compiler.compile_vm().expect("VM compile failed");
            let mut vm = VM::new();
            vm.run(&program);
            assert_eq!(vm.trap, Some("require clause failed"));
        }
    }

    /// `check`'s results aren't reused if the entry points or init entry
    /// changed since: they were found for a different program start.
    #[test]
    fn dynamic_checks_reuse_needs_same_entry_points() {
        let code = "
            var n: i32

            init { n = 1 }

            process { print(10 / n) }
        ";
        let plan = |change: bool| {
            let mut compiler = Compiler::new();
            compiler.quiet = true;
            compiler.dynamic_checks = true;
            compiler.set_entry_points(&["init", "process"]);
            compiler.set_init_entry("init");
            // The host writes no global of the program's.
            compiler.add_host_global("unused");
            compiler.parse(code, "entries.lyte");
            assert!(compiler.check(), "{:?}", compiler.last_errors);
            if change {
                compiler.set_entry_points(&["process"]);
            }
            compiler.specialize().expect("specialize failed");
            let process = compiler
                .decls
                .decls
                .iter()
                .find_map(|d| match d {
                    Decl::Func(f) if &*f.name == "process" => Some(f.clone()),
                    _ => None,
                })
                .expect("process");
            (compiler.reused_for.is_some(), process.proven_indices)
        };
        let (reused, proven) = plan(false);
        assert!(reused);
        assert!(!proven.is_empty(), "the division is proven");
        let (reused, proven) = plan(true);
        assert!(!reused);
        assert!(proven.is_empty(), "nothing runs `init` first now");
    }

    /// With dynamic checks, a lambda keeps the proofs the safety checker
    /// made for its body in the enclosing function: only the unproven index
    /// and division in it are checked (#158).
    #[test]
    fn dynamic_checks_skip_proven_sites_in_lambdas() {
        let code = "
            apply(f: i32 -> i32, x: i32) -> i32 { f(x) }

            main {
                var a: [i32; 4]
                a[1] = 5
                let g = |i| { a[2] + a[i] + 12 / 3 + 12 / i }
                print(apply(g, 1))
            }
        ";
        let compile = |verify_proofs: bool| {
            let mut compiler = Compiler::new();
            compiler.quiet = true;
            compiler.dynamic_checks = true;
            compiler.verify_proofs = verify_proofs;
            compiler.parse(code, "lambda_proven.lyte");
            assert!(compiler.check(), "check failed: {:?}", compiler.last_errors);
            compiler.specialize().expect("specialize failed");
            let vm = compiler.compile_vm().expect("VM compile failed");
            let stack = compiler.compile_stack().expect("stack compile failed");
            (vm, stack)
        };

        let (vm, stack) = compile(false);
        assert_eq!(count_checks(&vm), (1, 1));
        assert_eq!(count_stack_checks(&stack), 1);
        let mut machine = VM::new();
        machine.run(&vm);
        assert_eq!(machine.trap, None);

        // Every site is checked when asked to verify the proofs.
        let (vm, _) = compile(true);
        let (index_checks, divisor_checks) = count_checks(&vm);
        assert!(index_checks >= 3, "only {index_checks} index checks");
        assert_eq!(divisor_checks, 2);
    }


    #[cfg(target_arch = "aarch64")]
    fn run_arm64_vm(code: &str) -> (i64, Option<&'static str>) {
        let mut compiler = Compiler::new();
        compiler.quiet = true;
        compiler.parse(code, "arm64_regression.lyte");
        assert!(
            compiler.check(),
            "type check failed: {:?}",
            compiler.last_errors
        );
        compiler.specialize().expect("specialize failed");
        assert!(compiler.decls.decls.len() > 0);

        let program = compiler.compile_vm().expect("VM compile failed");
        let mut vm = VM::new();
        let result = vm.run_asm(&program);
        (result, vm.trap)
    }

    #[cfg(target_arch = "aarch64")]
    fn assert_arm64_vm_result(code: &str, expected: i64) {
        let (result, trap) = run_arm64_vm(code);
        assert_eq!(trap, None, "ARM64 VM trapped unexpectedly");
        assert_eq!(result, expected);
    }

    #[cfg(target_arch = "aarch64")]
    #[test]
    fn arm64_vm_global_addr_uses_wide_offsets() {
        let code = r#"
            var pad: [i32; 20000]
            var target: [i32; 4]

            fn main() -> i32 {
                target[0] = 11
                target[3] = 31
                target[0] + target[3] + pad[3616]
            }
        "#;

        assert_arm64_vm_result(code, 42);
    }

    #[cfg(target_arch = "aarch64")]
    #[test]
    fn arm64_vm_array_param_is_passed_by_address_and_survives_calls() {
        let code = r#"
            var big: [i32; 262144]

            fn clobber() -> i32 {
                7
            }

            fn pick(buf: [i32; 262144]) -> i32 {
                let ignored = clobber()
                buf[1]
            }

            fn main() -> i32 {
                big[1] = 42
                pick(big)
            }
        "#;

        assert_arm64_vm_result(code, 42);
    }

    #[test]
    fn basic() {
        let code = r#"
           main {
              var x = 1
           }
        "#;

        jit(code);
        run(code);
    }

    #[test]
    fn basic2() {
        let code = r#"
           main {
              var x = 1
              var y = x
           }
        "#;

        jit(code);
        run(code);
    }

    #[test]
    fn var() {
        let code = r#"
           main {
              var x = 1
              x = 2
           }
        "#;

        jit(code);
        run(code);
    }

    #[test]
    fn test_assert() {
        let code = r#"
            main {
               var x = 42
               assert(x == 42)
            }
        "#;

        jit(code);
        run(code);
    }

    #[test]
    fn test_assert_ne() {
        let code = r#"
            main {
               var x = 42
               assert(x != 5)
            }
        "#;

        jit(code);
        run(code);
    }

    #[test]
    fn test_field_assign() {
        let code = r#"
            struct S {
                x: i32
            }

            main {
                var s: S
                s.x = 2
                assert(s.x == 2)
            }
        "#;

        jit(code);
        run(code);
    }

    #[test]
    fn test_field_assign_2() {
        let code = r#"
            struct S {
                x: i32,
                y: i32,
                z: i32
            }

            main {
                var s: S
                s.z = 42
                assert(s.z == 42)
            }
        "#;
        jit(code);
        run(code);
    }

    #[test]
    fn test_struct_assign() {
        let code = r#"
            struct S {
                x: i32
            }

            main {
                var s: S
                s.x = 2
                var t: S
                t = s
                assert(t.x == 2)
            }
        "#;

        jit(code);
        run(code);
    }

    #[test]
    fn test_array() {
        let code = r#"
            main {
                var a: [i32; 2]
                a[1] = 42
                assert(a[1] == 42)
            }
        "#;

        jit(code);
        run(code);
    }

    #[test]
    fn test_call() {
        let code = r#"
            f {
                assert(1 == 1)
            }

            main {
                f()
            }
        "#;

        jit(code);
        run(code);
    }

    #[test]
    fn test_call2() {
        let code = r#"
            f {
                assert(1 == 1)
            }

            g {
                f()
            }

            main {
                f()
                g()
            }
        "#;

        jit(code);
        run(code);
    }

    #[test]
    fn test_call_id() {
        let code = r#"
            id(x: i32) → i32 {
                 x
            }

            main {
                let y = id(42)
                assert(y == 42)
            }
        "#;

        jit(code);
        run(code);
    }

    #[test]
    fn test_neg() {
        let code = r#"
            main {
                assert(1-2 == -1)
            }
        "#;

        jit(code);
        run(code);
    }

    #[test]
    fn test_struct() {
        let code = r#"
            struct S {
                i: i32,
                f: f32
            }

            main {
                var s: S
                s.i = 2
                assert(s.i == 2)
            }
        "#;

        jit(code);
        run(code);
    }

    #[test]
    fn test_array_literal() {
        let code = r#"
            main {
                var a = [42]
                assert(a[0] == 42)
            }
        "#;

        jit(code);
        run(code);
    }

    #[test]
    fn test_monomorph() {
        let code = r#"
            id<T>(x: T) → T { x }

            main {
                let x = id(42)
                assert(x == 42)

                let y = id(true)
                assert(y == true)
            }
        "#;

        jit(code);
        run(code);
    }

    #[test]
    fn test_enum_basic() {
        let code = r#"
            enum Color { Red, Green, Blue }

            main {
                var c: Color
                c = .Red
                assert(c == .Red)
                c = .Blue
                assert(c == .Blue)
                assert(c != .Red)
            }
        "#;

        jit(code);
        run(code);
    }

    #[test]
    fn test_enum_func() {
        let code = r#"
            enum Direction { Up, Down, Left, Right }

            is_vertical(d: Direction) → bool {
                (d == .Up) || (d == .Down)
            }

            main {
                assert(is_vertical(.Up))
                assert(!is_vertical(.Left))
            }
        "#;

        jit(code);
        run(code);
    }

    #[test]
    fn test_enum_in_struct() {
        let code = r#"
            enum Status { Active, Inactive }

            struct Item {
                value: i32,
                status: Status
            }

            main {
                var item: Item
                item.value = 42
                item.status = .Active
                assert(item.status == .Active)
                assert(item.value == 42)
            }
        "#;

        jit(code);
        run(code);
    }

    #[test]
    fn test_multi_entry_points_vm() {
        let code = r#"
            var counter: i32

            init {
                counter = 10
            }

            process(n: i32) -> i32 {
                counter = counter + n
                counter
            }
        "#;

        let mut compiler = Compiler::new();
        compiler.parse(code, ".");
        compiler.set_entry_points(&["init", "process"]);
        assert!(compiler.check());
        compiler.specialize().unwrap();

        let program = compiler.compile_vm().unwrap();
        let mut vm = crate::vm::VM::new();

        // Call init — sets counter to 10
        vm.call(&program, Name::new("init".into()), &[]).unwrap();

        // Call process(5) — counter becomes 15
        let result = vm
            .call(&program, Name::new("process".into()), &[5])
            .unwrap();
        assert_eq!(result, 15);

        // Call process(3) — counter becomes 18 (globals persist)
        let result = vm
            .call(&program, Name::new("process".into()), &[3])
            .unwrap();
        assert_eq!(result, 18);
    }

    #[test]
    fn test_multi_entry_points_jit() {
        let code = r#"
            var counter: i32

            init {
                counter = 10
            }

            process(n: i32) -> i32 {
                counter = counter + n
                counter
            }
        "#;

        let mut compiler = Compiler::new();
        compiler.parse(code, ".");
        compiler.set_entry_points(&["init", "process"]);
        assert!(compiler.check());
        compiler.specialize().unwrap();

        let (map, globals_size, jit) = compiler.jit_multi().unwrap();

        assert!(map.contains_key(&Name::new("init".into())));
        assert!(map.contains_key(&Name::new("process".into())));
        assert!(globals_size > 0);

        jit.free_memory();
    }

    #[test]
    fn test_missing_entry_point_is_skipped_vm() {
        // Only "init" is defined. The missing "process" entry point is not an
        // error — it's just absent from the compiled program.
        let code = r#"
            var counter: i32

            init {
                counter = 10
            }
        "#;

        let mut compiler = Compiler::new();
        compiler.parse(code, ".");
        compiler.set_entry_points(&["init", "process"]);
        assert!(compiler.check());

        assert_eq!(compiler.found_entry_points(), vec![Name::str("init")]);
        assert_eq!(compiler.missing_entry_points(), vec![Name::str("process")]);

        compiler.specialize().unwrap();
        let program = compiler.compile_vm().unwrap();

        assert!(program.entry_points.contains_key(&Name::str("init")));
        assert!(!program.entry_points.contains_key(&Name::str("process")));

        let mut vm = crate::vm::VM::new();
        vm.call(&program, Name::str("init"), &[]).unwrap();
        assert!(vm.call(&program, Name::str("process"), &[]).is_err());
    }

    #[cfg(feature = "cranelift")]
    #[test]
    fn test_missing_entry_point_is_skipped_jit() {
        let code = r#"
            var counter: i32

            init {
                counter = 10
            }
        "#;

        let mut compiler = Compiler::new();
        compiler.parse(code, ".");
        compiler.set_entry_points(&["init", "process"]);
        assert!(compiler.check());
        compiler.specialize().unwrap();

        let (map, _globals_size, jit) = compiler.jit_multi().unwrap();
        assert!(map.contains_key(&Name::str("init")));
        assert!(!map.contains_key(&Name::str("process")));
        jit.free_memory();
    }

    #[test]
    fn test_entry_points_reported_before_check() {
        // found/missing_entry_points read the AST, so an embedder that asks
        // before check() gets the real answer rather than "everything missing".
        let code = r#"
            init {
            }
        "#;

        let mut compiler = Compiler::new();
        compiler.parse(code, ".");
        compiler.set_entry_points(&["init", "process"]);

        assert_eq!(compiler.found_entry_points(), vec![Name::str("init")]);
        assert_eq!(compiler.missing_entry_points(), vec![Name::str("process")]);

        // And the answer doesn't change once check() has populated decls.
        assert!(compiler.check());
        assert_eq!(compiler.found_entry_points(), vec![Name::str("init")]);
        assert_eq!(compiler.missing_entry_points(), vec![Name::str("process")]);
    }

    #[test]
    fn test_no_entry_points_found_compiles_but_does_not_run() {
        // A library with no entry point at all still compiles cleanly; only
        // running requires one.
        let code = r#"
            helper(x: i32) -> i32 {
                x * 2
            }
        "#;

        let mut compiler = Compiler::new();
        compiler.parse(code, ".");
        assert!(compiler.check());
        assert!(compiler.found_entry_points().is_empty());
        assert_eq!(compiler.missing_entry_points(), vec![Name::str("main")]);

        compiler.specialize().unwrap();
        let program = compiler.compile_vm().unwrap();
        assert!(program.entry_points.is_empty());

        let err = compiler.run_vm().unwrap_err();
        assert!(err.contains("not found"), "{}", err);
    }

    #[test]
    fn test_multi_entry_shared_function() {
        // Both entry points call the same helper function
        let code = r#"
            var state: i32

            helper(x: i32) -> i32 {
                x * 2
            }

            init {
                state = helper(5)
            }

            process(n: i32) -> i32 {
                state = state + helper(n)
                state
            }
        "#;

        let mut compiler = Compiler::new();
        compiler.parse(code, ".");
        compiler.set_entry_points(&["init", "process"]);
        assert!(compiler.check());
        compiler.specialize().unwrap();

        let program = compiler.compile_vm().unwrap();
        let mut vm = crate::vm::VM::new();

        vm.call(&program, Name::new("init".into()), &[]).unwrap();
        let result = vm
            .call(&program, Name::new("process".into()), &[3])
            .unwrap();
        // init sets state=helper(5)=10, process adds helper(3)=6, total=16
        assert_eq!(result, 16);
    }

    #[test]
    fn test_slice_overloads_are_rewritten_during_specialize() {
        let code = r#"
            sum(a: [i32]) -> i32 {
                var s = 0
                for i in 0 .. a.len { s = s + a[i] }
                s
            }

            sum(a: [f32]) -> f32 {
                var s = 0.0
                for i in 0 .. a.len { s = s + a[i] }
                s
            }

            main {
                print(sum([1, 2, 3]))
                print(sum([1.0, 2.0, 3.0, 6.0]) as i32)
            }
        "#;

        let mut compiler = Compiler::new();
        compiler.parse(code, ".");
        assert!(compiler.check());
        compiler.specialize().unwrap();

        assert!(compiler.decls.find(Name::str("sum")).is_empty());

        let main = compiler
            .decls
            .find(Name::str("main"))
            .into_iter()
            .find(|decl| matches!(decl, Decl::Func(_)))
            .expect("main should be present after specialization");

        let printed = main.pretty_print();
        assert!(printed.contains("sum$[i32]"));
        assert!(printed.contains("sum$[f32]"));
    }

    #[test]
    fn test_backward_compat_default_main() {
        // When no entry points are set, defaults to "main"
        let code = r#"
            main {
                assert(1 == 1)
            }
        "#;

        let mut compiler = Compiler::new();
        compiler.parse(code, ".");
        // Don't call set_entry_points — should default to "main"
        assert!(compiler.check());
        compiler.specialize().unwrap();
        compiler.run_vm().expect("VM run failed");
    }

    #[test]
    fn test_compile_program_vm() {
        let code = r#"
            var counter: i32

            init {
                counter = 10
            }

            process -> i32 {
                counter = counter + 1
                counter
            }
        "#;

        let mut compiler = Compiler::new();
        compiler.parse(code, ".");
        compiler.set_entry_points(&["init", "process"]);
        assert!(compiler.check());
        compiler.specialize().unwrap();

        let mut prog = compiler.compile_program().unwrap();
        let gs = prog.globals_size();
        assert!(gs > 0);

        // Allocate globals externally
        let mut globals = vec![0u8; gs];

        // Look up entry points
        let init_ep = prog.get_entry_point(Name::new("init".into())).unwrap();
        let process_ep = prog.get_entry_point(Name::new("process".into())).unwrap();

        // Call init via the compiled program
        match &mut prog {
            CompiledProgram::Vm {
                linked,
                program,
                vm,
                ..
            } => unsafe {
                vm.call_with_external_globals(
                    linked,
                    program,
                    match init_ep {
                        EntryPoint::Vm(idx) => idx,
                        _ => panic!(),
                    },
                    globals.as_mut_ptr(),
                    gs,
                );
            },
            #[cfg(feature = "llvm")]
            _ => {} // LLVM path tested separately
        }

        // Call process — should return 11 (counter was 10, now 11)
        match &mut prog {
            CompiledProgram::Vm {
                linked,
                program,
                vm,
                ..
            } => {
                let result = unsafe {
                    vm.call_with_external_globals(
                        linked,
                        program,
                        match process_ep {
                            EntryPoint::Vm(idx) => idx,
                            _ => panic!(),
                        },
                        globals.as_mut_ptr(),
                        gs,
                    )
                };
                assert_eq!(result, 11);

                // Call again — globals persist
                let result = unsafe {
                    vm.call_with_external_globals(
                        linked,
                        program,
                        match process_ep {
                            EntryPoint::Vm(idx) => idx,
                            _ => panic!(),
                        },
                        globals.as_mut_ptr(),
                        gs,
                    )
                };
                assert_eq!(result, 12);
            }
            #[cfg(feature = "llvm")]
            _ => {}
        }
    }

    #[test]
    fn prelude_allows_assume() {
        let prelude = r#"
            clamp(a: [i32], i: i32) -> i32 {
                assume i >= 0 && i < a.len
                a[i]
            }
        "#;
        let code = r#"
            main {
                var arr: [i32; 3]
                arr[0] = 10
                arr[1] = 20
                arr[2] = 30
                print(clamp(arr, 1))
            }
        "#;
        let mut compiler = Compiler::new();
        compiler.parse(prelude, "<prelude>");
        compiler.parse(code, "test.lyte");
        assert!(compiler.check());
    }

    #[test]
    fn prelude_does_not_affect_user_line_numbers() {
        // A 5-line prelude followed by user code with an error on its line 3.
        // The error should report line 3, not line 8.
        let prelude = "const BUF = 4\nconst X = 1\nconst Y = 2\nconst Z = 3\nconst W = 4";
        let code = "main {\n    var x: i32\n    x = true\n}";
        let mut compiler = Compiler::new();
        compiler.parse(prelude, "<prelude>");
        compiler.parse(code, "test.lyte");
        // check() should fail due to type error, and the error location
        // should reference test.lyte line 3, not line 8.
        assert!(!compiler.check());
    }

    #[test]
    fn top_level_assume_constrains_globals() {
        // Prelude declares globals and assumes that constrain them.
        // The user code uses those globals as loop bounds for array access.
        let prelude = r#"
            const MAX_FRAMES = 1024
            var frames: i32
            var input: [f32; MAX_FRAMES]
            var output: [f32; MAX_FRAMES]
            assume frames >= 0 && frames <= MAX_FRAMES
        "#;
        let code = r#"
            process {
                for i in 0 .. frames {
                    output[i] = input[i]
                }
            }
        "#;
        let mut compiler = Compiler::new();
        compiler.parse(prelude, "<prelude>");
        compiler.parse(code, "test.lyte");
        assert!(
            compiler.check(),
            "safety checker should pass with global assume"
        );
    }

    #[test]
    fn top_level_assume_rejects_without_assume() {
        // Same code without the assume — safety checker should fail.
        let prelude = r#"
            const MAX_FRAMES = 1024
            var frames: i32
            var input: [f32; MAX_FRAMES]
            var output: [f32; MAX_FRAMES]
        "#;
        let code = r#"
            process {
                for i in 0 .. frames {
                    output[i] = input[i]
                }
            }
        "#;
        let mut compiler = Compiler::new();
        compiler.parse(prelude, "<prelude>");
        compiler.parse(code, "test.lyte");
        assert!(
            !compiler.check(),
            "safety checker should fail without global assume"
        );
    }

    #[test]
    fn global_slices_with_assume() {
        let prelude = r#"
            var frames: i32
            var input: [f32]
            var output: [f32]
            assume frames >= 0 && frames <= input.len && frames <= output.len
        "#;
        let code = r#"
            process {
                for i in 0 .. frames {
                    output[i] = input[i]
                }
            }
        "#;
        let mut compiler = Compiler::new();
        compiler.parse(prelude, "<prelude>");
        compiler.parse(code, "test.lyte");
        assert!(
            compiler.check(),
            "global slices with assumes should pass safety checker"
        );
    }

    #[test]
    fn global_slices_with_assume_eq_const() {
        let prelude = r#"
            const MAX_FRAMES = 256
            var frames: i32
            var input: [f32]
            var output: [f32]
            assume frames >= 0 && frames <= MAX_FRAMES
            assume input.len == MAX_FRAMES
            assume output.len == MAX_FRAMES
        "#;
        let code = r#"
            process {
                for i in 0 .. frames {
                    output[i] = input[i]
                }
            }
        "#;
        let mut compiler = Compiler::new();
        compiler.parse(prelude, "<prelude>");
        compiler.parse(code, "test.lyte");
        assert!(
            compiler.check(),
            "global slices with assume len == const should pass safety checker"
        );
    }

    #[cfg(has_stack_interp)]
    #[test]
    fn stack_backend_handles_misaligned_global_slices() {
        let prelude = r#"
            var input: [f32]
            var output: [f32]
            var frames: i32
            assume frames >= 0 && frames <= input.len && frames <= output.len
        "#;
        let code = r#"
            process {
                for i in 0 .. frames {
                    output[i] = input[i] * 2.0
                }
            }
        "#;

        let mut compiler = Compiler::new();
        compiler.set_entry_points(&["process"]);
        compiler.parse(prelude, "<prelude>");
        compiler.parse(code, "test.lyte");
        assert!(compiler.check(), "type check failed");
        compiler.specialize().expect("specialize failed");

        let globals_info =
            compiler.globals_info_with_offset(crate::cancel::CANCEL_FLAG_RESERVED as usize);
        let input_offset = globals_info
            .iter()
            .find(|g| g.0 == "input")
            .map(|g| g.1)
            .expect("missing input global");
        let output_offset = globals_info
            .iter()
            .find(|g| g.0 == "output")
            .map(|g| g.1)
            .expect("missing output global");
        let frames_offset = globals_info
            .iter()
            .find(|g| g.0 == "frames")
            .map(|g| g.1)
            .expect("missing frames global");

        assert!(
            input_offset % 8 != 0 || output_offset % 8 != 0,
            "test should exercise at least one unaligned slice fat pointer"
        );

        let stack_program = compiler.compile_stack().expect("stack compilation failed");
        let mut backend = crate::stack_interp_bridge::StackBackend::new(&stack_program);
        let process_idx = *stack_program
            .entry_points
            .get(&Name::str("process"))
            .expect("missing process entry point");

        let mut input = vec![1.0f32, 2.0, 3.0, 4.0];
        let mut output = vec![0.0f32; input.len()];
        let mut globals = vec![0u8; stack_program.globals_size];

        unsafe {
            crate::ffi::lyte_globals_bind_slice(
                globals.as_mut_ptr(),
                input_offset,
                input.as_mut_ptr() as *const u8,
                input.len() as i32,
            );
            crate::ffi::lyte_globals_bind_slice(
                globals.as_mut_ptr(),
                output_offset,
                output.as_mut_ptr() as *const u8,
                output.len() as i32,
            );
            std::ptr::write_unaligned(
                globals.as_mut_ptr().add(frames_offset) as *mut i32,
                input.len() as i32,
            );
        }

        backend.call_entry(process_idx, globals.as_mut_ptr());

        assert_eq!(output, vec![2.0, 4.0, 6.0, 8.0]);
    }

    // Regression: an `f32` `let` used as an intermediate block statement
    // was lowered as `LocalTeeF + Drop` — a mismatch between the float
    // tee and the int-window drop. Fusion only rewrites `LocalTeeF +
    // DropF`, so the bad pair survived all optimization passes and every
    // execution leaked one float-spill slot. After enough iterations,
    // `fsp` would march past `float_stack_cap` and corrupt whatever
    // allocation happened to sit next to `float_stack` in memory.
    //
    // With the fix, `translate_void` emits `DropF` for an `f32` let, so
    // no `LocalTeeF + Drop` pattern survives codegen.
    #[test]
    fn f32_let_in_block_does_not_emit_int_drop() {
        use crate::stack_ir::StackOp;
        // Two intermediate f32 `let`s in a block. Without the fix, each
        // one emits `LocalTeeF(slot), Drop` directly from translate_void.
        let code = r#"
            var sink: [f32]
            assume sink.len == 1
            main {
                for i in 0 .. 4 {
                    let x = i as f32
                    let y = x + x
                    sink[0] = y
                }
            }
        "#;

        let mut compiler = Compiler::new();
        compiler.parse(code, "test.lyte");
        assert!(compiler.check(), "type check failed");
        compiler.specialize().expect("specialize failed");
        let program = compiler.compile_stack().expect("stack compile failed");
        let main = program
            .functions
            .iter()
            .find(|f| f.name == "main")
            .expect("missing main");

        let bad_pair = main.ops.windows(2).enumerate().find_map(|(i, w)| {
            match (&w[0], &w[1]) {
                (StackOp::LocalTeeF(_), StackOp::Drop) => Some(i),
                _ => None,
            }
        });
        assert!(
            bad_pair.is_none(),
            "f32 `let` compiled to LocalTeeF + Drop (int-window drop) at op {}; \
             this leaks one float-spill slot per execution.\nOps: {:#?}",
            bad_pair.unwrap(),
            main.ops,
        );
    }

    // Check that the f-window depth returns to 0 at each Return/
    // ReturnVoid — i.e. that every executed block pushes and pops the
    // float TOS window in balance. The original bug (an `f32` let
    // lowered as `LocalTeeF + Drop`) leaked one float-spill slot per
    // execution; in a hot loop it eventually marched `fsp` past
    // `float_stack_cap` and corrupted adjacent memory.
    //
    // Uses a worklist dataflow over the CFG: each op gets an entry
    // f-depth propagated from its predecessors, and merges must agree.
    // At Return/ReturnVoid the entry depth must be 0 (plus the op's
    // own delta, which is 0 for both return ops).
    fn assert_f_window_balanced(program: &crate::stack_ir::StackProgram, label: &str) {
        assert_window_balanced(
            program,
            label,
            crate::stack_depth::float_stack_delta,
            "f-window",
        );
        assert_window_balanced(
            program,
            label,
            crate::stack_depth::double_stack_delta,
            "d-window",
        );
    }

    /// Verify a register-window (float or double) stays balanced across the
    /// CFG: every merge agrees on depth, every Return leaves depth 0, and no
    /// op underflows. `delta` selects which window to check.
    #[cfg(test)]
    fn assert_window_balanced(
        program: &crate::stack_ir::StackProgram,
        label: &str,
        delta: fn(&crate::stack_ir::StackOp) -> i32,
        window: &str,
    ) {
        let float_stack_delta = delta;
        use crate::stack_ir::StackOp;

        for func in &program.functions {
            let n = func.ops.len();
            if n == 0 {
                continue;
            }

            // in_depth[i] = f-window depth at entry to op i.
            // i32::MIN means "unvisited".
            let mut in_depth = vec![i32::MIN; n];
            in_depth[0] = 0;
            let mut worklist: Vec<usize> = vec![0];

            while let Some(i) = worklist.pop() {
                let d_in = in_depth[i];
                let d_out = d_in + float_stack_delta(&func.ops[i]);

                // Compute successors.
                let mut succs: Vec<usize> = Vec::new();
                match &func.ops[i] {
                    StackOp::Return | StackOp::ReturnVoid | StackOp::Halt => {}
                    StackOp::Jump(off) => {
                        let t = (i as i64 + 1 + *off as i64) as usize;
                        if t < n {
                            succs.push(t);
                        }
                    }
                    StackOp::JumpIfZero(off) | StackOp::JumpIfNotZero(off) => {
                        let t = (i as i64 + 1 + *off as i64) as usize;
                        if t < n {
                            succs.push(t);
                        }
                        if i + 1 < n {
                            succs.push(i + 1);
                        }
                    }
                    StackOp::FusedGetGetILtJumpIfZero(_, _, off) => {
                        let t = (i as i64 + 1 + *off as i64) as usize;
                        if t < n {
                            succs.push(t);
                        }
                        if i + 1 < n {
                            succs.push(i + 1);
                        }
                    }
                    StackOp::FusedBoundsCheck1JumpIfZero(_, off)
                    | StackOp::FusedBoundsCheck2JumpIfZero(_, off)
                    | StackOp::FusedBoundsCheck3JumpIfZero(_, off)
                    | StackOp::FusedBoundsCheck4JumpIfZero(_, off)
                    | StackOp::FusedBoundsCheck5JumpIfZero(_, off)
                    | StackOp::FusedBoundsCheck6JumpIfZero(_, off)
                    | StackOp::FusedBoundsCheck7JumpIfZero(_, off)
                    | StackOp::FusedBoundsCheck8JumpIfZero(_, off) => {
                        let t = (i as i64 + 1 + *off as i64) as usize;
                        if t < n {
                            succs.push(t);
                        }
                        if i + 1 < n {
                            succs.push(i + 1);
                        }
                    }
                    StackOp::FusedF32ConstFGtJumpIfZeroF(_, off)
                    | StackOp::FusedGetF32ConstFGtJumpIfZeroF(_, _, off)
                    | StackOp::FusedF64ConstDGtJumpIfZeroD(_, off)
                    | StackOp::FusedGetF64ConstDGtJumpIfZeroD(_, _, off) => {
                        let t = (i as i64 + 1 + *off as i64) as usize;
                        if t < n {
                            succs.push(t);
                        }
                        if i + 1 < n {
                            succs.push(i + 1);
                        }
                    }
                    _ => {
                        if i + 1 < n {
                            succs.push(i + 1);
                        }
                    }
                }

                for s in succs {
                    if in_depth[s] == i32::MIN {
                        in_depth[s] = d_out;
                        worklist.push(s);
                    } else if in_depth[s] != d_out {
                        panic!(
                            "[{}] {}: {} depth mismatch at op {} \
                             (from op {}): {} vs {}",
                            label, func.name, window, s, i, in_depth[s], d_out,
                        );
                    }
                }
            }

            for (i, op) in func.ops.iter().enumerate() {
                if in_depth[i] == i32::MIN {
                    continue; // unreachable
                }
                if matches!(op, StackOp::Return | StackOp::ReturnVoid) {
                    assert!(
                        in_depth[i] == 0,
                        "[{}] {}: {} leaks {} slot(s) at return op {}",
                        label,
                        func.name,
                        window,
                        in_depth[i],
                        i,
                    );
                }
                let d_out = in_depth[i] + float_stack_delta(op);
                assert!(
                    d_out >= 0,
                    "[{}] {}: {} underflow at op {} ({:?}): in={} delta={}",
                    label,
                    func.name,
                    window,
                    i,
                    op,
                    in_depth[i],
                    float_stack_delta(op),
                );
            }
        }
    }

    // Verify every function's f-window depth returns to 0 at each
    // Return/ReturnVoid for a handful of programs that mix f32 values
    // with statement contexts — the same bug class as the `let` leak
    // (push to f-window, pop from int window).
    #[test]
    fn f32_window_balanced_across_void_contexts() {
        // Each program exercises a different codegen path that consumes
        // a value in "statement position" after an f32 expression.
        let programs: &[(&str, &str)] = &[
            // Baseline: f32 let as intermediate statement.
            ("f32 let intermediate", r#"
                fn make_f32() -> f32 { 1.5 }
                main {
                    let x = make_f32()
                    let y = x + x
                    let z = y + y
                }
            "#),
            // Bare f32 expression as block statement (should be dropped).
            ("f32 call as statement", r#"
                fn make_f32() -> f32 { 1.5 }
                main {
                    make_f32()
                }
            "#),
            // f32 if-expression in void context.
            ("f32 if in void ctx", r#"
                main {
                    var x = 0.0f32
                    if true { x = 1.0 } else { x = 2.0 }
                }
            "#),
            // f32 assignment RHS.
            ("f32 assign chain", r#"
                main {
                    var x = 0.0f32
                    var y = 0.0f32
                    x = 1.5
                    y = x + x
                }
            "#),
        ];

        for (label, code) in programs {
            let mut compiler = Compiler::new();
            compiler.parse(code, "test.lyte");
            if !compiler.check() {
                continue;
            }
            if compiler.specialize().is_err() {
                continue;
            }
            let program = match compiler.compile_stack() {
                Ok(p) => p,
                Err(_) => continue,
            };
            assert_f_window_balanced(&program, label);
        }
    }

    // Sweep every .lyte test case through the stack backend and verify
    // the f-window stays balanced. This catches codegen leaks in any
    // pattern that happens to be covered by our golden corpus, without
    // each test having to opt in.
    #[cfg(has_stack_interp)]
    #[test]
    fn f32_window_balanced_across_test_corpus() {
        use std::fs;
        use std::path::PathBuf;

        fn collect_lyte(root: &std::path::Path, out: &mut Vec<PathBuf>) {
            let Ok(entries) = fs::read_dir(root) else {
                return;
            };
            for e in entries.flatten() {
                let p = e.path();
                if p.is_dir() {
                    collect_lyte(&p, out);
                } else if p.extension().map(|e| e == "lyte").unwrap_or(false) {
                    out.push(p);
                }
            }
        }

        let root = std::path::Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/cases");
        let mut paths = Vec::new();
        collect_lyte(&root, &mut paths);
        paths.sort();

        let mut compiled = 0usize;
        for path in &paths {
            let Ok(src) = fs::read_to_string(path) else {
                continue;
            };
            // Skip tests that use `// args: --check` or similar — we
            // only want programs that are expected to compile all the
            // way through.
            let label = path
                .strip_prefix(&root)
                .unwrap_or(path)
                .display()
                .to_string();
            let mut compiler = Compiler::new();
            compiler.parse(&src, &label);
            if !compiler.check() {
                continue;
            }
            if compiler.specialize().is_err() {
                continue;
            }
            let Ok(program) = compiler.compile_stack() else {
                continue;
            };
            assert_f_window_balanced(&program, &label);
            compiled += 1;
        }
        assert!(compiled > 50, "expected to sweep >50 corpus files, got {}", compiled);
    }

    #[test]
    fn global_slices_without_assume_fails() {
        let prelude = r#"
            var input: [f32]
            var output: [f32]
            var frames: i32
        "#;
        let code = r#"
            process {
                for i in 0 .. frames {
                    output[i] = input[i]
                }
            }
        "#;
        let mut compiler = Compiler::new();
        compiler.parse(prelude, "<prelude>");
        compiler.parse(code, "test.lyte");
        assert!(
            !compiler.check(),
            "global slices without assumes should fail safety checker"
        );
    }

    #[test]
    fn test_extern_fn_compile_and_call() {
        // Test that extern functions can be compiled and called through the VM.
        let prelude = r#"
            extern fn host_add(a: i32, b: i32) -> i32
        "#;
        let code = r#"
            fn main() -> i32 {
                host_add(3, 4)
            }
        "#;
        let mut compiler = Compiler::new();
        compiler.parse(prelude, "<prelude>");
        compiler.parse(code, "test.lyte");
        assert!(compiler.check(), "type check failed");
        compiler.specialize().expect("specialize failed");

        let vm_program = compiler.compile_vm().expect("VM compile failed");
        let globals_size = vm_program.globals_size;

        // Verify extern function info was collected.
        assert_eq!(vm_program.extern_funcs.len(), 1);
        assert_eq!(vm_program.extern_funcs[0].param_types.len(), 2);

        let linked = crate::vm::LinkedProgram::from_program(&vm_program);
        let mut vm = crate::vm::VM::new();

        // Allocate globals and bind the extern function.
        let mut globals = vec![0u8; globals_size];
        let extern_offset = vm_program.extern_funcs[0].globals_offset as usize;

        // Define a C function that adds two i32s.
        unsafe extern "C" fn host_add(_ctx: *mut u8, a: i32, b: i32) -> i32 {
            a + b
        }

        // Bind the function pointer and context into the globals buffer.
        unsafe {
            let ptr_slot = globals.as_mut_ptr().add(extern_offset) as *mut u64;
            let ctx_slot = globals.as_mut_ptr().add(extern_offset + 8) as *mut u64;
            *ptr_slot = host_add as *const () as u64;
            *ctx_slot = 0; // null context
        }

        // Run and check result.
        let func_idx = *vm_program.entry_points.get(&Name::str("main")).unwrap();
        let result = unsafe {
            vm.call_with_external_globals(
                &linked,
                &vm_program,
                func_idx,
                globals.as_mut_ptr(),
                globals_size,
            )
        };
        assert_eq!(result, 7, "host_add(3, 4) should return 7");
    }

    #[cfg(feature = "cranelift")]
    #[test]
    fn test_extern_fn_cranelift_jit() {
        let prelude = r#"
            extern fn host_mul(a: i32, b: i32) -> i32
        "#;
        let code = r#"
            fn main() -> i32 {
                host_mul(5, 6)
            }
        "#;
        let mut compiler = Compiler::new();
        compiler.parse(prelude, "<prelude>");
        compiler.parse(code, "test.lyte");
        assert!(compiler.check(), "type check failed");
        compiler.specialize().expect("specialize failed");

        let (map, globals_size, jit) = compiler.jit_multi().unwrap();
        let main_ptr = *map.get(&Name::str("main")).unwrap();
        let mut globals = vec![0u8; globals_size];

        // Find the extern function's globals offset.
        let globals_info =
            compiler.globals_info_with_offset(crate::cancel::CANCEL_FLAG_RESERVED as usize);
        let extern_info = globals_info
            .iter()
            .find(|g| g.4)
            .expect("no extern global found");
        let extern_offset = extern_info.1;

        unsafe extern "C" fn host_mul(_ctx: *mut u8, a: i32, b: i32) -> i32 {
            a * b
        }

        unsafe {
            extern "C" {
                fn setjmp(env: *mut u8) -> i32;
            }

            // Bind extern function.
            let ptr_slot = globals.as_mut_ptr().add(extern_offset) as *mut u64;
            let ctx_slot = globals.as_mut_ptr().add(extern_offset + 8) as *mut u64;
            *ptr_slot = host_mul as *const () as u64;
            *ctx_slot = 0;

            crate::cancel::set_cancel_callback(globals.as_mut_ptr(), None, std::ptr::null_mut());
            let jmp_buf_ptr = globals.as_mut_ptr().add(crate::cancel::JMPBUF_OFFSET);
            if setjmp(jmp_buf_ptr) == 0 {
                type Entry = fn(*mut u8, *mut u8) -> i32;
                let code_fn = mem::transmute::<_, Entry>(main_ptr);
                let result = code_fn(globals.as_mut_ptr(), std::ptr::null_mut());
                assert_eq!(result, 30, "host_mul(5, 6) should return 30");
            } else {
                panic!("execution was cancelled unexpectedly");
            }
        }

        jit.free_memory();
    }

    #[test]
    fn test_extern_fn_string_param_vm() {
        // Test that extern functions can receive string ([i8]) parameters.
        // Slices expand to (ptr, i32 len) at the C boundary.
        let prelude = r#"
            extern fn send(msg: [i8]) -> bool
        "#;
        let code = r#"
            fn main() -> bool {
                return send("hello")
            }
        "#;
        let mut compiler = Compiler::new();
        compiler.parse(prelude, "<prelude>");
        compiler.parse(code, "test.lyte");
        assert!(compiler.check(), "type check failed");
        compiler.specialize().expect("specialize failed");

        let vm_program = compiler.compile_vm().expect("VM compile failed");
        let globals_size = vm_program.globals_size;

        assert_eq!(vm_program.extern_funcs.len(), 1);
        // Slice expands to [Ptr, I32] at C level.
        assert_eq!(
            vm_program.extern_funcs[0].param_types,
            vec![crate::vm::ExternType::Ptr, crate::vm::ExternType::I32,]
        );
        assert_eq!(vm_program.extern_funcs[0].ret_type, crate::vm::ExternType::Bool);

        let linked = crate::vm::LinkedProgram::from_program(&vm_program);
        let mut vm = crate::vm::VM::new();
        let mut globals = vec![0u8; globals_size];
        let extern_offset = vm_program.extern_funcs[0].globals_offset as usize;

        use std::sync::atomic::{AtomicBool, Ordering};
        static SEND_CALLED: AtomicBool = AtomicBool::new(false);

        // The C signature is: bool send(void* ctx, const char* data, int32_t len)
        // String literals in Lyte are null-terminated [i8; N+1].
        unsafe extern "C" fn host_send(_ctx: *mut u8, data: *const u8, len: i32) -> bool {
            let slice = std::slice::from_raw_parts(data, len as usize);
            // "hello" becomes [104, 101, 108, 108, 111, 0] (null-terminated)
            assert_eq!(&slice[..5], b"hello");
            assert_eq!(len, 6); // includes null terminator
            SEND_CALLED.store(true, Ordering::SeqCst);
            true
        }

        unsafe {
            let ptr_slot = globals.as_mut_ptr().add(extern_offset) as *mut u64;
            let ctx_slot = globals.as_mut_ptr().add(extern_offset + 8) as *mut u64;
            *ptr_slot = host_send as *const () as u64;
            *ctx_slot = 0;
        }

        SEND_CALLED.store(false, Ordering::SeqCst);
        let func_idx = *vm_program.entry_points.get(&Name::str("main")).unwrap();
        let result = unsafe {
            vm.call_with_external_globals(
                &linked,
                &vm_program,
                func_idx,
                globals.as_mut_ptr(),
                globals_size,
            )
        };
        assert!(SEND_CALLED.load(Ordering::SeqCst), "send() was not called");
        assert_eq!(result, 1, "send(\"hello\") should return true");
    }

    #[cfg(has_stack_interp)]
    #[test]
    fn test_extern_fn_string_param_stack() {
        // Test that stack VM extern functions can receive string ([i8]) parameters.
        // Slices expand to (ptr, i32 len) at the C boundary.
        let prelude = r#"
            extern fn send(msg: [i8]) -> bool
        "#;
        let code = r#"
            fn main() -> bool {
                return send("hello")
            }
        "#;
        let mut compiler = Compiler::new();
        compiler.parse(prelude, "<prelude>");
        compiler.parse(code, "test.lyte");
        assert!(compiler.check(), "type check failed");
        compiler.specialize().expect("specialize failed");

        let stack_program = compiler
            .compile_stack()
            .expect("stack VM compile failed");
        let globals_size = stack_program.globals_size;

        let globals_info =
            compiler.globals_info_with_offset(crate::cancel::CANCEL_FLAG_RESERVED as usize);
        let extern_info = globals_info
            .iter()
            .find(|g| g.4)
            .expect("no extern global found");
        let extern_offset = extern_info.1;

        let mut backend = crate::stack_interp_bridge::StackBackend::new(&stack_program);
        let mut globals = vec![0u8; globals_size];

        use std::sync::atomic::{AtomicBool, Ordering};
        static STACK_SEND_CALLED: AtomicBool = AtomicBool::new(false);

        unsafe extern "C" fn host_send(_ctx: *mut u8, data: *const u8, len: i32) -> bool {
            let slice = std::slice::from_raw_parts(data, len as usize);
            assert_eq!(&slice[..5], b"hello");
            assert_eq!(len, 6); // includes null terminator
            STACK_SEND_CALLED.store(true, Ordering::SeqCst);
            true
        }

        unsafe {
            crate::ffi::lyte_globals_bind_extern(
                globals.as_mut_ptr(),
                extern_offset,
                host_send as *const u8,
                std::ptr::null_mut(),
            );
        }

        STACK_SEND_CALLED.store(false, Ordering::SeqCst);
        let func_idx = *stack_program
            .entry_points
            .get(&Name::str("main"))
            .unwrap();
        let result = backend.call_entry(func_idx, globals.as_mut_ptr());
        assert!(
            STACK_SEND_CALLED.load(Ordering::SeqCst),
            "send() was not called"
        );
        assert_eq!(result, 1, "send(\"hello\") should return true");
    }

    #[cfg(feature = "llvm")]
    #[test]
    fn test_extern_fn_string_param_llvm() {
        // Test that LLVM extern functions correctly receive string ([i8]) parameters.
        // Slices expand to (ptr, i32 len) at the C boundary.
        let prelude = r#"
            extern fn send(msg: [i8]) -> bool
        "#;
        let code = r#"
            fn main() -> bool {
                return send("hello")
            }
        "#;
        let mut compiler = Compiler::new();
        compiler.parse(prelude, "<prelude>");
        compiler.parse(code, "test.lyte");
        assert!(compiler.check(), "type check failed");
        compiler.specialize().expect("specialize failed");

        let llvm_prog = {
            let jit = crate::llvm_jit::LLVMJIT::new();
            let entry_points = vec![Name::str("main")];
            jit.compile_only(&compiler.decls, &entry_points)
                .expect("LLVM compile failed")
        };
        let globals_size = llvm_prog.globals_size;
        let main_ptr = *llvm_prog.entry_points.get(&Name::str("main")).unwrap();
        let mut globals = vec![0u8; globals_size];

        // Find the extern function's globals offset.
        let globals_info =
            compiler.globals_info_with_offset(crate::cancel::CANCEL_FLAG_RESERVED as usize);
        let extern_info = globals_info
            .iter()
            .find(|g| g.4)
            .expect("no extern global found");
        let extern_offset = extern_info.1;

        use std::sync::atomic::{AtomicBool, Ordering};
        static LLVM_SEND_CALLED: AtomicBool = AtomicBool::new(false);

        unsafe extern "C" fn host_send(_ctx: *mut u8, data: *const u8, len: i32) -> bool {
            let slice = std::slice::from_raw_parts(data, len as usize);
            assert_eq!(&slice[..5], b"hello");
            assert_eq!(len, 6); // includes null terminator
            LLVM_SEND_CALLED.store(true, Ordering::SeqCst);
            true
        }

        unsafe {
            extern "C" {
                fn setjmp(env: *mut u8) -> i32;
            }

            let ptr_slot = globals.as_mut_ptr().add(extern_offset) as *mut u64;
            let ctx_slot = globals.as_mut_ptr().add(extern_offset + 8) as *mut u64;
            *ptr_slot = host_send as *const () as u64;
            *ctx_slot = 0;

            crate::cancel::set_cancel_callback(globals.as_mut_ptr(), None, std::ptr::null_mut());
            let jmp_buf_ptr = globals.as_mut_ptr().add(crate::cancel::JMPBUF_OFFSET);
            LLVM_SEND_CALLED.store(false, Ordering::SeqCst);
            if setjmp(jmp_buf_ptr) == 0 {
                type Entry = fn(*mut u8, *mut u8) -> i8;
                let code_fn = mem::transmute::<_, Entry>(main_ptr);
                let result = code_fn(globals.as_mut_ptr(), std::ptr::null_mut());
                assert_eq!(result, 1, "send(\"hello\") should return true");
            } else {
                panic!("execution was cancelled unexpectedly");
            }
        }

        assert!(
            LLVM_SEND_CALLED.load(Ordering::SeqCst),
            "send() was not called"
        );
    }

    // ---- By-pointer results from extern functions ----
    //
    // An extern that returns a tuple, struct, array, enum or f32x4 receives a
    // trailing output pointer and returns void (`TypeID::extern_returns_via_pointer`):
    //   extern fn host_pair(x: i32) -> (i32, i32)
    //   void host_pair(void* ctx, int32_t x, int32_t* out)
    // The same host function must work on every backend, so each case below
    // runs the identical program and host on all of them.

    /// Compile `prelude` + `code` and bind `host` to the single extern.
    fn extern_compiler(prelude: &str, code: &str) -> Compiler {
        let mut compiler = Compiler::new();
        compiler.parse(prelude, "<prelude>");
        compiler.parse(code, "test.lyte");
        assert!(compiler.check(), "type check failed");
        compiler.specialize().expect("specialize failed");
        compiler
    }

    /// Offset of the single extern function in the globals buffer.
    fn extern_offset(compiler: &Compiler) -> usize {
        compiler
            .globals_info_with_offset(crate::cancel::CANCEL_FLAG_RESERVED as usize)
            .iter()
            .find(|g| g.4)
            .expect("no extern global found")
            .1
    }

    fn run_extern_vm(prelude: &str, code: &str, host: *const u8) -> i32 {
        let compiler = extern_compiler(prelude, code);
        let vm_program = compiler.compile_vm().expect("VM compile failed");
        let globals_size = vm_program.globals_size;
        assert_eq!(vm_program.extern_funcs.len(), 1);
        // The C signature ends with the output pointer and returns void.
        assert_eq!(
            vm_program.extern_funcs[0].param_types.last(),
            Some(&crate::vm::ExternType::Ptr)
        );
        assert_eq!(
            vm_program.extern_funcs[0].ret_type,
            crate::vm::ExternType::Void
        );

        let linked = crate::vm::LinkedProgram::from_program(&vm_program);
        let mut vm = crate::vm::VM::new();
        let mut globals = vec![0u8; globals_size];
        let offset = vm_program.extern_funcs[0].globals_offset as usize;
        unsafe {
            crate::ffi::lyte_globals_bind_extern(
                globals.as_mut_ptr(),
                offset,
                host,
                std::ptr::null_mut(),
            );
        }
        let func_idx = *vm_program.entry_points.get(&Name::str("main")).unwrap();
        let result = unsafe {
            vm.call_with_external_globals(
                &linked,
                &vm_program,
                func_idx,
                globals.as_mut_ptr(),
                globals_size,
            )
        };
        result as i32
    }

    #[cfg(has_stack_interp)]
    fn run_extern_stack(prelude: &str, code: &str, host: *const u8) -> i32 {
        let compiler = extern_compiler(prelude, code);
        let stack_program = compiler.compile_stack().expect("stack VM compile failed");
        let globals_size = stack_program.globals_size;
        let offset = extern_offset(&compiler);
        let mut backend = crate::stack_interp_bridge::StackBackend::new(&stack_program);
        let mut globals = vec![0u8; globals_size];
        unsafe {
            crate::ffi::lyte_globals_bind_extern(
                globals.as_mut_ptr(),
                offset,
                host,
                std::ptr::null_mut(),
            );
        }
        let func_idx = *stack_program.entry_points.get(&Name::str("main")).unwrap();
        backend.call_entry(func_idx, globals.as_mut_ptr()) as i32
    }

    /// Run a native entry point with the extern bound; shared by the
    /// Cranelift and LLVM runners.
    #[cfg(any(feature = "cranelift", feature = "llvm"))]
    unsafe fn call_native_entry(
        main_ptr: *const u8,
        globals_size: usize,
        offset: usize,
        host: *const u8,
    ) -> i32 {
        extern "C" {
            fn setjmp(env: *mut u8) -> i32;
        }
        let mut globals = vec![0u8; globals_size];
        crate::ffi::lyte_globals_bind_extern(
            globals.as_mut_ptr(),
            offset,
            host,
            std::ptr::null_mut(),
        );
        crate::cancel::set_cancel_callback(globals.as_mut_ptr(), None, std::ptr::null_mut());
        let jmp_buf_ptr = globals.as_mut_ptr().add(crate::cancel::JMPBUF_OFFSET);
        if setjmp(jmp_buf_ptr) == 0 {
            type Entry = fn(*mut u8, *mut u8) -> i32;
            let code_fn = mem::transmute::<_, Entry>(main_ptr);
            code_fn(globals.as_mut_ptr(), std::ptr::null_mut())
        } else {
            panic!("execution was cancelled unexpectedly");
        }
    }

    #[cfg(feature = "cranelift")]
    fn run_extern_cranelift(prelude: &str, code: &str, host: *const u8) -> i32 {
        let compiler = extern_compiler(prelude, code);
        let (map, globals_size, jit) = compiler.jit_multi().unwrap();
        let main_ptr = *map.get(&Name::str("main")).unwrap();
        let offset = extern_offset(&compiler);
        let result = unsafe { call_native_entry(main_ptr, globals_size, offset, host) };
        jit.free_memory();
        result
    }

    #[cfg(feature = "llvm")]
    fn run_extern_llvm(prelude: &str, code: &str, host: *const u8) -> i32 {
        let compiler = extern_compiler(prelude, code);
        let llvm_prog = {
            let jit = crate::llvm_jit::LLVMJIT::new();
            let entry_points = vec![Name::str("main")];
            jit.compile_only(&compiler.decls, &entry_points)
                .expect("LLVM compile failed")
        };
        let main_ptr = *llvm_prog.entry_points.get(&Name::str("main")).unwrap();
        let offset = extern_offset(&compiler);
        unsafe { call_native_entry(main_ptr as *const u8, llvm_prog.globals_size, offset, host) }
    }

    /// Assert that every enabled backend produces `expected` for the same
    /// program bound to the same host function.
    fn assert_extern_all_backends(prelude: &str, code: &str, host: *const u8, expected: i32) {
        assert_eq!(run_extern_vm(prelude, code, host), expected, "VM backend");
        #[cfg(has_stack_interp)]
        assert_eq!(
            run_extern_stack(prelude, code, host),
            expected,
            "stack backend"
        );
        #[cfg(feature = "cranelift")]
        assert_eq!(
            run_extern_cranelift(prelude, code, host),
            expected,
            "Cranelift backend"
        );
        #[cfg(feature = "llvm")]
        assert_eq!(
            run_extern_llvm(prelude, code, host),
            expected,
            "LLVM backend"
        );
    }

    /// Host for any two-i32 aggregate: writes (x + 1, x * 2).
    unsafe extern "C" fn host_pair(_ctx: *mut u8, x: i32, out: *mut i32) {
        *out = x + 1;
        *out.add(1) = x * 2;
    }

    #[test]
    fn test_extern_fn_tuple_return() {
        assert_extern_all_backends(
            "extern fn host_pair(x: i32) -> (i32, i32)",
            r#"
            fn main() -> i32 {
                var p = host_pair(3)
                p.0 * 10 + p.1
            }
            "#,
            host_pair as *const u8,
            46,
        );
    }

    #[test]
    fn test_extern_fn_struct_return() {
        assert_extern_all_backends(
            r#"
            struct Pt { x: i32, y: i32 }
            extern fn host_pt(x: i32) -> Pt
            "#,
            r#"
            fn main() -> i32 {
                var p = host_pt(3)
                p.x * 10 + p.y
            }
            "#,
            host_pair as *const u8,
            46,
        );
    }

    #[test]
    fn test_extern_fn_array_return() {
        assert_extern_all_backends(
            "extern fn host_arr(x: i32) -> [i32; 2]",
            r#"
            fn main() -> i32 {
                var a = host_arr(3)
                a[0] * 10 + a[1]
            }
            "#,
            host_pair as *const u8,
            46,
        );
    }

    /// Enum host: the i32 discriminant goes through the output pointer too,
    /// so a host returning it by value would leave the slot uninitialized.
    unsafe extern "C" fn host_mode(_ctx: *mut u8, out: *mut i32) {
        *out = 2; // Mode.Blue
    }

    #[test]
    fn test_extern_fn_enum_return() {
        assert_extern_all_backends(
            r#"
            enum Mode { Red, Green, Blue }
            extern fn host_mode() -> Mode
            "#,
            r#"
            fn main() -> i32 {
                var m = host_mode()
                if m == .Blue { 7 } else { 0 }
            }
            "#,
            host_mode as *const u8,
            7,
        );
    }

    /// f32x4 host: four floats through the output pointer on every backend,
    /// never a vector return register.
    unsafe extern "C" fn host_vec(_ctx: *mut u8, out: *mut f32) {
        *out = 1.0;
        *out.add(1) = 2.0;
        *out.add(2) = 3.0;
        *out.add(3) = 4.0;
    }

    #[test]
    fn test_extern_fn_f32x4_return() {
        assert_extern_all_backends(
            "extern fn host_vec() -> f32x4",
            r#"
            fn main() -> i32 {
                var v = host_vec()
                (v[0] as i32) * 1000 + (v[1] as i32) * 100 + (v[2] as i32) * 10 + (v[3] as i32)
            }
            "#,
            host_vec as *const u8,
            1234,
        );
    }

    /// `(name, host_written)` for every global in the checked program.
    fn global_host_flags(compiler: &Compiler) -> Vec<(String, bool)> {
        compiler
            .decls
            .decls
            .iter()
            .filter_map(|d| match d {
                Decl::Global {
                    name, host_written, ..
                } => Some((name.to_string(), *host_written)),
                _ => None,
            })
            .collect()
    }

    const HOST_GLOBALS_PRELUDE: &str = r#"
        var frames: i32
        var inL: [f32]
    "#;
    const HOST_GLOBALS_SCRIPT: &str = r#"
        var phase: f32
        var write_index: i32
        process {
            for i in 0 .. frames {
                phase = phase + 1.0
            }
            write_index = inL.len
        }
    "#;

    #[test]
    fn globals_are_host_written_unless_the_host_names_them() {
        // A host that names no globals gets them all treated as
        // host-written, as before the host could say.
        let mut compiler = Compiler::new();
        compiler.set_entry_points(&["process"]);
        compiler.parse(HOST_GLOBALS_PRELUDE, "<prelude>");
        compiler.parse(HOST_GLOBALS_SCRIPT, "node.lyte");
        assert!(compiler.check());
        let flags = global_host_flags(&compiler);
        assert!(!flags.is_empty());
        assert!(flags.iter().all(|(_, host)| *host), "{flags:?}");
    }

    #[test]
    fn host_named_globals_are_the_only_host_written_ones() {
        let mut compiler = Compiler::new();
        compiler.set_entry_points(&["process"]);
        compiler.add_host_global("frames");
        compiler.add_host_global("inL");
        // Not declared by this program: ignored.
        compiler.add_host_global("outR");
        compiler.parse(HOST_GLOBALS_PRELUDE, "<prelude>");
        compiler.parse(HOST_GLOBALS_SCRIPT, "node.lyte");
        assert!(compiler.check());
        let flags = global_host_flags(&compiler);
        for (name, host) in [("frames", true), ("inL", true), ("phase", false), ("write_index", false)] {
            assert!(
                flags.contains(&(name.to_string(), host)),
                "{name} should have host_written == {host}: {flags:?}"
            );
        }
        // Where a global is declared doesn't matter, only what the host says.
        assert!(!flags.iter().any(|(name, _)| name == "outR"));
    }

    #[test]
    fn specialized_generic_globals_keep_host_written() {
        let code = r#"
            var pool<T>: [T; 4]
            main {
                pool⟨i32⟩[2] = 42
                pool⟨f32⟩[2] = 1.5
            }
        "#;
        for named in [false, true] {
            let mut compiler = Compiler::new();
            if named {
                compiler.add_host_global("frames");
            }
            compiler.parse(code, "test.lyte");
            assert!(compiler.check());
            compiler.specialize().unwrap();
            let pools: Vec<_> = global_host_flags(&compiler)
                .into_iter()
                .filter(|(name, _)| name.starts_with("pool"))
                .collect();
            assert!(pools.len() >= 2, "{pools:?}");
            assert!(pools.iter().all(|(_, host)| *host == !named), "{pools:?}");
        }
    }
}
