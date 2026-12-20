//! Stack-based code generator.
//!
//! This module translates a DeclTable into a StackProgram that can be
//! executed by a stack-based virtual machine. It mirrors the register-based
//! VM codegen but emits stack IR instructions instead.

use crate::decl::*;
use crate::defs::*;
use crate::expr::*;
use crate::stack_ir::*;
use crate::types::*;
use crate::DeclTable;
use std::collections::{HashMap, HashSet};

/// Loop context for break/continue support.
struct LoopContext {
    /// Code position to jump to for continue. For while loops, this is set
    /// before the body. For for loops, this is set after the body (the increment).
    continue_target: usize,
    /// Continue jumps that need patching (for For loops where target isn't known yet).
    continue_patches: Vec<usize>,
    /// Break jumps that need patching to point past the loop.
    break_patches: Vec<usize>,
}

/// A call that needs to be patched with the correct function index.
#[derive(Clone, Debug)]
struct PendingCall {
    /// Index of the function containing this call.
    func_idx: u32,
    /// Index of the instruction within that function.
    instr_idx: usize,
    /// Name of the function being called.
    callee: Name,
}

/// A snapshot of a translator's name-keyed binding state. See
/// `FunctionTranslator::save_bindings`.
struct SavedBindings {
    variables: HashMap<Name, LocalKind>,
    variable_types: HashMap<Name, TypeID>,
    captured_vars: HashSet<Name>,
    captured_slots: HashMap<Name, u32>,
}

/// How a local variable is stored.
#[derive(Clone, Copy, Debug)]
enum LocalKind {
    /// Scalar value in a numbered local slot.
    Scalar(u32),
    /// Memory-backed local; LocalAddr(slot) gives its address.
    Memory(u32),
    /// Thin reference stored as an address in a scalar local slot.
    Reference(u32),
}

/// Code generator for the stack-based VM.
pub struct StackCodegen {
    /// The program being built.
    program: StackProgram,

    /// Map from function names to their indices in the program.
    func_indices: HashMap<Name, u32>,

    /// Functions that have been compiled.
    compiled_functions: HashSet<Name>,

    /// Functions that need to be compiled.
    pending_functions: Vec<Name>,

    /// Calls that need to be patched after all functions are compiled.
    pending_calls: Vec<PendingCall>,

    /// I64Const instructions for function references that need patching.
    pending_func_loads: Vec<PendingCall>,

    /// Global variable offsets.
    globals: HashMap<Name, i32>,

    /// Counter for generating unique lambda names.
    lambda_counter: usize,

    /// Emit a runtime bounds check at every array and slice index
    /// (`Compiler::dynamic_checks`).
    pub dynamic_checks: bool,

    /// With dynamic checks, check proven indices and `require` clauses too
    /// (`Compiler::verify_proofs`).
    pub verify_proofs: bool,
}

/// The length of a fixed-size array type, for a checked local-array op.
fn array_len(ty: &Type) -> u32 {
    match ty {
        Type::Array(_, size) => size.known() as u32,
        _ => unreachable!("array_len: not an array: {:?}", ty),
    }
}

impl Default for StackCodegen {
    fn default() -> Self {
        Self::new()
    }
}

impl StackCodegen {
    pub fn new() -> Self {
        Self {
            program: StackProgram::new(),
            func_indices: HashMap::new(),
            compiled_functions: HashSet::new(),
            pending_functions: Vec::new(),
            pending_calls: Vec::new(),
            pending_func_loads: Vec::new(),
            globals: HashMap::new(),
            lambda_counter: 0,
            dynamic_checks: false,
            verify_proofs: false,
        }
    }

    /// Collect global variables and compute their offsets.
    ///
    /// Reserves `CANCEL_FLAG_RESERVED` bytes at the start of the globals
    /// buffer for the cancel/trap header (cancel counter, callback,
    /// trap_reason, jmp_buf). The header layout matches the one used by
    /// the JIT/LLVM backends, which lets the FFI layer write the stack
    /// interp's structural trap reason to `TRAP_REASON_OFFSET` so hosts
    /// can call `read_trap_reason(globals)` uniformly across backends.
    fn declare_globals(&mut self, decls: &DeclTable) {
        let mut offset: i32 = crate::cancel::CANCEL_FLAG_RESERVED;
        for decl in &decls.decls {
            match decl {
                Decl::Global {
                    name, typevars, ty, ..
                } => {
                    if typevars.is_empty() {
                        self.globals.insert(*name, offset);
                        offset += ty.size(decls) as i32;
                    }
                }
                Decl::Func(f) if f.is_extern => {
                    // Extern functions get 16 bytes: {fn_ptr, context}
                    self.globals.insert(f.name, offset);
                    offset += 16;
                }
                _ => {}
            }
        }
        self.program.globals_size = offset as usize;
    }

    /// Compile a DeclTable into a StackProgram.
    pub fn compile(&mut self, decls: &DeclTable) -> Result<StackProgram, String> {
        let main_name = Name::str("main");
        self.compile_multi(decls, &[main_name])
    }

    /// Compile multiple entry points into a StackProgram.
    ///
    /// Entry points that aren't defined are skipped: only the ones that were
    /// found show up in `program.entry_points`.
    pub fn compile_multi(
        &mut self,
        decls: &DeclTable,
        entry_points: &[Name],
    ) -> Result<StackProgram, String> {
        self.declare_globals(decls);

        for &ep_name in entry_points {
            if self.compiled_functions.contains(&ep_name) {
                continue;
            }
            let Some(ep_decl) = decls.find_entry_point(ep_name) else {
                continue;
            };
            self.compile_function(ep_decl, decls)?;

            while let Some(name) = self.pending_functions.pop() {
                if self.compiled_functions.contains(&name) {
                    continue;
                }
                let func_decls = decls.find(name);
                if func_decls.is_empty() {
                    continue;
                }
                if let Decl::Func(func_decl) = &func_decls[0] {
                    self.compile_function(func_decl, decls)?;
                }
            }
        }

        // Populate entry_points map, and set program.entry to the first entry
        // point that was actually found. If none were found, program.entry
        // stays at its default and the map is empty.
        let mut entry_set = false;
        for &ep_name in entry_points {
            if let Some(&idx) = self.func_indices.get(&ep_name) {
                self.program.entry_points.insert(ep_name, idx);
                if !entry_set {
                    self.program.entry = idx;
                    entry_set = true;
                }
            }
        }

        // Patch pending calls.
        for pending in &self.pending_calls {
            if let Some(&callee_idx) = self.func_indices.get(&pending.callee) {
                let func = &mut self.program.functions[pending.func_idx as usize];
                if let StackOp::Call {
                    func: ref mut f, ..
                } = func.ops[pending.instr_idx]
                {
                    *f = callee_idx;
                }
            }
        }

        // Patch pending function reference loads.
        for pending in &self.pending_func_loads {
            if let Some(&callee_idx) = self.func_indices.get(&pending.callee) {
                let func = &mut self.program.functions[pending.func_idx as usize];
                if let StackOp::I64Const(ref mut value) = func.ops[pending.instr_idx] {
                    *value = callee_idx as i64;
                }
            }
        }

        Ok(std::mem::replace(&mut self.program, StackProgram::new()))
    }

    /// Compile a single function.
    fn compile_function(&mut self, decl: &FuncDecl, decls: &DeclTable) -> Result<u32, String> {
        let mut func = StackFunction::new(&*decl.name);
        func.param_count = crate::compiler::encoded_arg_count(decl.params.len(), false);

        let mut translator = FunctionTranslator::new(
            decl,
            decls,
            &mut self.pending_functions,
            &mut self.lambda_counter,
            &self.globals,
        );
        translator.dynamic_checks = self.dynamic_checks;
        translator.verify_proofs = self.verify_proofs;
        translator.site_base = self.program.check_sites.0.len() as u32;
        translator.translate(&mut func);
        let sites = std::mem::take(&mut translator.check_sites);
        self.program.check_sites.0.extend(sites);

        let idx = self.program.add_function(func);
        self.func_indices.insert(decl.name, idx);
        self.compiled_functions.insert(decl.name);

        // Collect pending calls.
        let calls_to_patch = std::mem::take(&mut translator.calls_to_patch);
        let func_load_patches = std::mem::take(&mut translator.func_load_patches);
        let pending_lambdas = std::mem::take(&mut translator.pending_lambdas);
        let lambda_patches = std::mem::take(&mut translator.lambda_patches);
        drop(translator);

        for call in calls_to_patch {
            self.pending_calls.push(PendingCall {
                func_idx: idx,
                instr_idx: call.instr_idx,
                callee: call.callee,
            });
        }

        for patch in func_load_patches {
            self.pending_func_loads.push(PendingCall {
                func_idx: idx,
                instr_idx: patch.instr_idx,
                callee: patch.callee,
            });
        }

        // Compile lambda functions and patch their indices.
        for lambda_decl in pending_lambdas {
            let lambda_name = lambda_decl.name;
            let lambda_idx = self.compile_function(&lambda_decl, decls)?;
            for &(instr_idx, patch_name) in &lambda_patches {
                if patch_name == lambda_name {
                    if let StackOp::I64Const(ref mut value) =
                        self.program.functions[idx as usize].ops[instr_idx]
                    {
                        *value = lambda_idx as i64;
                    }
                }
            }
        }

        Ok(idx)
    }
}

/// A call instruction that needs patching.
struct CallToPatch {
    instr_idx: usize,
    callee: Name,
}

/// Check if a type should be returned via output pointer (sret).
fn returns_via_pointer(ty: TypeID) -> bool {
    matches!(
        &*ty,
        Type::Array(_, _) | Type::Slice(_) | Type::Name(_, _) | Type::Tuple(_) | Type::Float32x4
    )
}

fn stack_extern_ret_type(ty: TypeID) -> StackExternRet {
    match &*ty {
        Type::Void => StackExternRet::Void,
        Type::Bool => StackExternRet::Bool,
        Type::Int32 => StackExternRet::I32,
        Type::Float32 => StackExternRet::F32,
        Type::Float64 => StackExternRet::F64,
        Type::Reference(_) => StackExternRet::Ptr,
        _ => panic!(
            "unsupported stack extern return type: {}",
            ty.pretty_print()
        ),
    }
}

/// Translator for a single function body.
struct FunctionTranslator<'a> {
    /// The function declaration being translated.
    decl: &'a FuncDecl,

    /// Emit a runtime bounds check at every array and slice index, by using
    /// the `Checked*` variants of the index ops.
    dynamic_checks: bool,

    /// Check proven indices too (see `StackCodegen::verify_proofs`).
    verify_proofs: bool,

    /// The locations of the checks this function adds, which get the sites
    /// `site_base`, `site_base + 1`, ...; appended to the program's
    /// `check_sites`.
    check_sites: Vec<crate::cancel::CheckSite>,
    site_base: u32,

    /// Declaration table for looking up types and functions.
    decls: &'a DeclTable,

    /// Map from variable names to their local storage kind.
    variables: HashMap<Name, LocalKind>,

    /// Declared representation type for local bindings.
    variable_types: HashMap<Name, TypeID>,

    /// Next available scalar local slot.
    next_scalar: u32,

    /// Next available memory slot (in 8-byte units).
    next_memory_slot: u32,

    /// Functions that are called and need to be compiled.
    pending_functions: &'a mut Vec<Name>,

    /// Counter for generating unique lambda names.
    lambda_counter: &'a mut usize,

    /// Calls that need patching.
    calls_to_patch: Vec<CallToPatch>,

    /// Lambda FuncDecls extracted from this function body, to be compiled afterward.
    pending_lambdas: Vec<FuncDecl>,

    /// I64Const instructions that need to be patched with lambda function indices.
    lambda_patches: Vec<(usize, Name)>,

    /// I64Const instructions for function references that need patching.
    func_load_patches: Vec<CallToPatch>,

    /// Global variable offsets.
    globals: &'a HashMap<Name, i32>,

    /// Memory slot for the sret output pointer (if returning ptr type).
    output_ptr_slot: Option<u32>,

    /// Whether a return has been emitted.
    has_returned: bool,

    /// Stack of loop contexts for nested loops.
    loop_stack: Vec<LoopContext>,

    /// Variables captured from an enclosing scope (double indirection).
    captured_vars: HashSet<Name>,

    /// Names a lambda in this function mentions. Shared with the closure by
    /// address, so they must be memory-backed from the start.
    lambda_referenced: HashSet<Name>,

    /// Memory slot indices for captured variables (stores pointer-to-storage).
    captured_slots: HashMap<Name, u32>,

    /// True when the current expression's result will be discarded.
    void_ctx: bool,

    /// `Expr::Let` ids whose value-copy is unobservable, so the binding can
    /// alias the initializer's storage instead. See `crate::copy_elision`.
    elidable_lets: HashSet<ExprID>,
}

impl<'a> FunctionTranslator<'a> {
    fn new(
        decl: &'a FuncDecl,
        decls: &'a DeclTable,
        pending_functions: &'a mut Vec<Name>,
        lambda_counter: &'a mut usize,
        globals: &'a HashMap<Name, i32>,
    ) -> Self {
        Self {
            decl,
            dynamic_checks: false,
            verify_proofs: false,
            check_sites: Vec::new(),
            site_base: 0,
            decls,
            variables: HashMap::new(),
            variable_types: HashMap::new(),
            next_scalar: 0,
            next_memory_slot: 0,
            pending_functions,
            lambda_counter,
            calls_to_patch: Vec::new(),
            pending_lambdas: Vec::new(),
            lambda_patches: Vec::new(),
            func_load_patches: Vec::new(),
            globals,
            output_ptr_slot: None,
            has_returned: false,
            loop_stack: Vec::new(),
            captured_vars: HashSet::new(),
            lambda_referenced: decl.names_referenced_in_lambdas(),
            captured_slots: HashMap::new(),
            void_ctx: false,
            elidable_lets: crate::copy_elision::elidable_let_copies(decl),
        }
    }

    /// Allocate a scalar local slot.
    fn alloc_scalar(&mut self) -> u32 {
        let slot = self.next_scalar;
        self.next_scalar += 1;
        slot
    }

    /// Allocate a memory-backed local slot. Returns the memory slot index.
    /// size is in bytes; we round up to 8-byte units.
    fn alloc_memory(&mut self, size: u32) -> u32 {
        let slot = self.next_memory_slot;
        let slots_needed = ((size + 7) / 8) as u32;
        self.next_memory_slot += slots_needed;
        slot
    }

    /// Get the type of an expression.
    fn expr_type(&self, expr: ExprID) -> TypeID {
        self.decl.types[expr]
    }

    /// Get the type that determines how an expression is represented at runtime.
    ///
    /// A call site can solve an array expression as a slice, while codegen still
    /// has an array address and must explicitly build the slice fat pointer.
    fn representation_type(&self, expr: ExprID) -> TypeID {
        match &self.decl.arena.exprs[expr] {
            Expr::Id(name) => self
                .variable_types
                .get(name)
                .copied()
                .or_else(|| {
                    self.decls.find(*name).iter().find_map(|decl| {
                        if let Decl::Global { ty, .. } = decl {
                            Some(*ty)
                        } else {
                            None
                        }
                    })
                })
                .unwrap_or_else(|| self.expr_type(expr)),
            Expr::ArrayIndex(arr_id, _) => match &*self.representation_type(*arr_id) {
                Type::Array(elem, _) | Type::Slice(elem) | Type::Reference(elem) => *elem,
                _ => self.expr_type(expr),
            },
            _ => self.expr_type(expr),
        }
    }

    /// Check if a type is represented as a pointer.
    fn is_ptr_type(&self, ty: &TypeID) -> bool {
        matches!(
            &**ty,
            Type::Name(_, _)
                | Type::Tuple(_)
                | Type::Array(_, _)
                | Type::Slice(_)
                | Type::Reference(_)
                | Type::Func(_, _)
                | Type::Float32x4
        )
    }

    /// Size of a type in the VM. Function types use 16-byte fat pointers.
    fn vm_type_size(&self, ty: &TypeID) -> u32 {
        if matches!(&**ty, Type::Func(_, _)) {
            16
        } else {
            ty.size(self.decls) as u32
        }
    }

    /// Translate the function body.
    fn translate(&mut self, func: &mut StackFunction) {
        // If return type is a pointer type, first parameter is output pointer.
        let has_sret = returns_via_pointer(self.decl.ret);
        if has_sret {
            let sret_slot = self.alloc_scalar();
            self.output_ptr_slot = Some(sret_slot);
            func.param_count += 1;
            // The sret pointer arrives as param 0; store it in its scalar slot.
            // (It's already in local 0 by calling convention.)
        }

        // Reserve scalar locals for parameters.
        let param_offset = if has_sret { 1u32 } else { 0u32 };
        for (i, param) in self.decl.params.iter().enumerate() {
            let param_slot = param_offset + i as u32;
            let ty = param.ty.expect("parameter must have type");

            if let Type::Reference(inner) = &*ty {
                while self.next_scalar <= param_slot {
                    self.alloc_scalar();
                }
                self.variables
                    .insert(param.name, LocalKind::Reference(param_slot));
                self.variable_types.insert(param.name, *inner);
            } else if !self.is_ptr_type(&ty) {
                // Scalar parameter: already in local slot param_slot by calling convention.
                // Just make sure our allocator accounts for it.
                while self.next_scalar <= param_slot {
                    self.alloc_scalar();
                }
                self.variables
                    .insert(param.name, LocalKind::Scalar(param_slot));
                self.variable_types.insert(param.name, ty);
            } else {
                // Pointer-represented parameters are passed as addresses.
                // Keep the address value directly, matching the JIT/LLVM ABI.
                while self.next_scalar <= param_slot {
                    self.alloc_scalar();
                }
                self.variables
                    .insert(param.name, LocalKind::Scalar(param_slot));
                self.variable_types.insert(param.name, ty);
            }
        }

        // Set up captured closure variables.
        if !self.decl.closure_vars.is_empty() {
            // Get the closure pointer (set by CallClosure before entering this function).
            let closure_local = self.alloc_scalar();
            func.emit(StackOp::GetClosurePtr);
            func.emit(StackOp::LocalSet(closure_local));

            for (i, cv) in self.decl.closure_vars.iter().enumerate() {
                // Load address of captured variable from closure_struct[i].
                let _mem_slot = self.alloc_memory(8);
                // Push closure_local, load the address at offset i*8.
                func.emit(StackOp::LocalGet(closure_local));
                func.emit(StackOp::I64Const((i * 8) as i64));
                func.emit(StackOp::PtrAdd);
                func.emit(StackOp::Load64);
                // Store the captured variable address in a scalar local.
                let addr_local = self.alloc_scalar();
                func.emit(StackOp::LocalSet(addr_local));
                // Save for later access.
                self.captured_vars.insert(cv.name);
                self.captured_slots.insert(cv.name, addr_local);
                // Also register in variables so nested closures can find this capture.
                self.variables
                    .insert(cv.name, LocalKind::Scalar(addr_local));
                self.variable_types.insert(cv.name, cv.ty);
            }
        }

        // Translate body. For void-returning functions, translate in
        // void context so the body's final expression is consumed by
        // the appropriate window-aware drop (Let → DropF/Drop, Var →
        // nothing, etc.) rather than dropped blindly here. For
        // value-returning functions, translate in non-void context so
        // the last expression's value is left on the stack for Return.
        let returns_void_no_sret = !has_sret && matches!(&*self.decl.ret, Type::Void);
        // Check the `require` clauses on entry (see `FuncDecl::checked_requires`).
        if self.decl.body.is_some() {
            for &(req, proven) in &self.decl.checked_requires {
                self.translate_expr(req, func);
                let loc = self.decl.arena.locs[req];
                let site = self.add_check_site(crate::cancel::CheckSite { loc, proven });
                func.emit(StackOp::CheckRequire(site));
            }
        }
        if let Some(body) = self.decl.body {
            // A body that is itself an f32x4 computation — a lambda's
            // expression body, say — writes into the sret buffer directly,
            // with no result temp and no 16-byte copy.
            let sret_vector_body = match self.output_ptr_slot {
                Some(slot) => self.f32x4_store_op(body).map(|op| (slot, op)),
                None => None,
            };
            if let Some((sret_slot, store_op)) = sret_vector_body {
                self.emit_f32x4_operands(body, func);
                func.emit(StackOp::LocalGet(sret_slot));
                func.emit(store_op);
                func.emit(StackOp::ReturnVoid);
                self.has_returned = true;
            } else if returns_void_no_sret {
                self.translate_void(body, func);
            } else {
                self.translate_expr(body, func);
            }

            if !self.has_returned {
                if has_sret {
                    // Copy result to output pointer.
                    let size = self.decl.ret.size(self.decls) as u32;
                    let sret_slot = self.output_ptr_slot.unwrap();
                    // Stack: [result_addr]
                    // Need: dst=sret_ptr, src=result_addr
                    let tmp = self.alloc_scalar();
                    func.emit(StackOp::LocalSet(tmp)); // save result addr
                    func.emit(StackOp::LocalGet(sret_slot)); // push sret ptr (dst)
                    func.emit(StackOp::LocalGet(tmp)); // push result addr (src)
                    func.emit(StackOp::MemCopy(size));
                    func.emit(StackOp::ReturnVoid);
                } else if matches!(&*self.decl.ret, Type::Void) {
                    // translate_void has already consumed the body's
                    // value (if any) through the window-aware drop
                    // path. Just emit the return.
                    func.emit(StackOp::ReturnVoid);
                } else {
                    // Fall-through return: bridge f32/f64 results back to t0.
                    if matches!(&*self.decl.ret, Type::Float32) {
                        func.emit(StackOp::FToBitsF);
                    } else if matches!(&*self.decl.ret, Type::Float64) {
                        func.emit(StackOp::DToBitsD);
                    }
                    func.emit(StackOp::Return);
                }
            }
        } else {
            func.emit(StackOp::ReturnVoid);
        }

        func.local_count = self.next_scalar;
        func.local_memory = self.next_memory_slot as u32 * 8;
        func.has_return_value = !matches!(&*self.decl.ret, Type::Void) && !has_sret;
    }

    /// Translate an expression. Pushes exactly one value onto the stack
    /// (or an address for pointer types).
    /// Translate an expression in void context (result will be discarded).
    /// Only optimizes specific expression types known to be safe.
    fn translate_void(&mut self, expr: ExprID, func: &mut StackFunction) {
        match &self.decl.arena.exprs[expr].clone() {
            // Var: the fusion pass already eliminates the i64.const 0 + drop pattern.
            // Just translate normally and let the caller drop.
            Expr::Var(..) => {
                self.translate_expr(expr, func);
                func.emit(StackOp::Drop);
            }
            // Let: translate then drop the result. The let expression's
            // type is the initializer type, so f32 lets leave the value
            // on the f-window and need DropF — an int Drop here leaks the
            // f-window value and eventually overflows the float spill.
            Expr::Let(..) => {
                self.translate_expr(expr, func);
                let ty = self.expr_type(expr);
                if matches!(&*ty, Type::Float32) {
                    func.emit(StackOp::DropF);
                } else if matches!(&*ty, Type::Float64) {
                    func.emit(StackOp::DropD);
                } else {
                    func.emit(StackOp::Drop);
                }
            }
            // An f32x4 assignment in statement position: void context is
            // what lets translate_assign send the vector ops straight at
            // the destination instead of computing into a temp and copying
            // 16 bytes over. Nothing is left on the stack to drop.
            Expr::Binop(Binop::Assign, lhs_id, _)
                if matches!(&*self.expr_type(*lhs_id), Type::Float32x4) =>
            {
                self.translate_expr_inner(expr, func, true);
            }
            // Block: recurse with void context for every expression,
            // including the last. Using translate_void for the last
            // expression lets value-producing constructs (If, For, While,
            // calls to void functions) avoid emitting their placeholder
            // result + matching drop — important for the FFT inner loop
            // where an if-without-else previously cost 4 wasted ops per
            // iteration.
            Expr::Block(exprs) => {
                let exprs = exprs.clone();
                if !exprs.is_empty() {
                    let saved_vars = self.variables.clone();
                    let saved_types = self.variable_types.clone();
                    for &expr_id in exprs.iter() {
                        self.translate_void(expr_id, func);
                    }
                    self.variables = saved_vars;
                    self.variable_types = saved_types;
                }
            }
            // If in void context: no need to produce a value on both branches.
            Expr::If(cond_id, then_id, else_id) => {
                let cond_id = *cond_id;
                let then_id = *then_id;
                let else_id = *else_id;
                let saved_has_returned = self.has_returned;
                self.translate_expr(cond_id, func);
                let jump_to_else = func.pos();
                func.emit(StackOp::JumpIfZero(0));
                self.translate_void(then_id, func);
                let then_returned = self.has_returned;
                if let Some(else_expr_id) = else_id {
                    let jump_to_end = func.pos();
                    func.emit(StackOp::Jump(0));
                    func.patch_jump(jump_to_else);
                    self.has_returned = saved_has_returned;
                    self.translate_void(else_expr_id, func);
                    let else_returned = self.has_returned;
                    func.patch_jump(jump_to_end);
                    // Only mark as returned if BOTH branches returned.
                    self.has_returned = then_returned && else_returned;
                } else {
                    // No else: just patch the jump. No dead value needed.
                    func.patch_jump(jump_to_else);
                    // Single-branch if can't guarantee a return.
                    self.has_returned = saved_has_returned;
                }
            }
            // While/For: the body result is always discarded.
            Expr::While(..) | Expr::For { .. } => {
                self.translate_expr_inner(expr, func, true);
            }
            // Everything else: translate normally then drop.
            _ => {
                self.translate_expr(expr, func);
                let ty = self.expr_type(expr);
                if matches!(&*ty, Type::Float32) {
                    func.emit(StackOp::DropF);
                } else if matches!(&*ty, Type::Float64) {
                    func.emit(StackOp::DropD);
                } else {
                    func.emit(StackOp::Drop);
                }
            }
        }
    }

    fn translate_expr(&mut self, expr: ExprID, func: &mut StackFunction) {
        self.translate_expr_inner(expr, func, false);
    }

    fn translate_expr_inner(&mut self, expr: ExprID, func: &mut StackFunction, void_ctx: bool) {
        // Save/restore void_ctx so it reflects the current caller's
        // context at each translate_expr_inner entry. Without the restore,
        // a nested translate_expr call would clobber the flag and the
        // outer While/For handler would wrongly believe its result was
        // needed, emitting a spurious I64Const(0). That used to be
        // harmless because op_return_void did FILL_ALL and forcibly
        // restored the caller's TOS window from memory, but with the
        // no-spill op_call/op_return design any trailing value leaves
        // the callee's final depth unbalanced and leaks into the caller.
        let old_void_ctx = self.void_ctx;
        self.void_ctx = void_ctx;
        self.translate_expr_inner_body(expr, func);
        self.void_ctx = old_void_ctx;
    }

    fn translate_expr_inner_body(&mut self, expr: ExprID, func: &mut StackFunction) {
        match &self.decl.arena.exprs[expr].clone() {
            Expr::Int(n, _) => {
                func.emit(StackOp::I64Const(*n));
            }

            Expr::Real(s, _) => {
                let ty = self.expr_type(expr);
                match &*ty {
                    Type::Float32 => {
                        let value: f32 = s.parse().unwrap_or(0.0);
                        func.emit(StackOp::F32ConstF(value));
                    }
                    Type::Float64 => {
                        let value: f64 = s.parse().unwrap_or(0.0);
                        func.emit(StackOp::F64ConstD(value));
                    }
                    _ => {
                        let value: f32 = s.parse().unwrap_or(0.0);
                        func.emit(StackOp::F32ConstF(value));
                    }
                }
            }

            Expr::True => {
                func.emit(StackOp::I64Const(1));
            }

            Expr::False => {
                func.emit(StackOp::I64Const(0));
            }

            Expr::Char(c) => {
                func.emit(StackOp::I64Const(*c as i64));
            }

            Expr::String(s) => {
                let bytes = s.as_bytes();
                let total_size = bytes.len() as u32 + 1;
                let mem_slot = self.alloc_memory(total_size);
                // Store each byte.
                for (i, &b) in bytes.iter().enumerate() {
                    func.emit(StackOp::LocalAddr(mem_slot));
                    func.emit(StackOp::I64Const(b as i64));
                    func.emit(StackOp::Store8Off(i as i32));
                }
                // Null terminator.
                func.emit(StackOp::LocalAddr(mem_slot));
                func.emit(StackOp::I64Const(0));
                func.emit(StackOp::Store8Off(bytes.len() as i32));
                // Push address as result.
                func.emit(StackOp::LocalAddr(mem_slot));
            }

            Expr::Id(name) => {
                self.translate_id(*name, expr, func);
            }

            Expr::Enum(case_name) => {
                let case_name = *case_name;
                let index = if let Type::Name(enum_name, _) = &*self.decl.types[expr] {
                    let enum_decls = self.decls.find(*enum_name);
                    if let Some(Decl::Enum { cases, .. }) =
                        enum_decls.iter().find(|d| matches!(d, Decl::Enum { .. }))
                    {
                        cases.iter().position(|c| *c == case_name).unwrap_or(0) as i64
                    } else {
                        0
                    }
                } else {
                    0
                };
                // Enums are pointer types (Type::Name). Allocate memory for the discriminant.
                let mem_slot = self.alloc_memory(4);
                func.emit(StackOp::LocalAddr(mem_slot));
                func.emit(StackOp::I64Const(index));
                func.emit(StackOp::Store32);
                func.emit(StackOp::LocalAddr(mem_slot));
            }

            Expr::Binop(op, lhs_id, rhs_id) => {
                self.translate_binop(*op, *lhs_id, *rhs_id, expr, func);
            }

            Expr::Unop(op, arg_id) => {
                self.translate_unop(*op, *arg_id, func);
            }

            Expr::Call(fn_id, arg_ids) => {
                let arg_ids = arg_ids.clone();
                self.translate_call(*fn_id, &arg_ids, expr, func);
            }

            Expr::Let(name, init, _) => {
                let name = *name;
                let init = *init;
                let ty = self.expr_type(expr);

                if !self.is_ptr_type(&ty) && self.lambda_referenced.contains(&name) {
                    // Captured by a lambda: memory-backed from the start.
                    self.translate_expr(init, func);
                    let tmp = self.alloc_scalar();
                    self.emit_local_set(&ty, tmp, func);
                    let mem_slot = self.alloc_memory(self.vm_type_size(&ty));
                    func.emit(StackOp::LocalAddr(mem_slot));
                    self.emit_local_get(&ty, tmp, func);
                    self.emit_store_op(&ty, func);
                    self.shadow_outer_binding(&name);
                    self.variables.insert(name, LocalKind::Memory(mem_slot));
                    self.variable_types.insert(name, ty);
                    if !self.void_ctx {
                        self.emit_local_get(&ty, tmp, func);
                    }
                } else if !self.is_ptr_type(&ty) {
                    // Scalar: translate init, store in local.
                    self.translate_expr(init, func);
                    let local = self.alloc_scalar();
                    if self.void_ctx {
                        self.emit_local_set(&ty, local, func);
                    } else {
                        self.emit_local_tee(&ty, local, func);
                    }
                    self.shadow_outer_binding(&name);
                    self.variables.insert(name, LocalKind::Scalar(local));
                    self.variable_types.insert(name, ty);
                } else if crate::copy_elision::is_value_aggregate(&ty)
                    && !self.elidable_lets.contains(&expr)
                {
                    // `let` binds aggregates by value, so the initializer's
                    // storage has to be copied — otherwise a slice coerced from
                    // the binding writes back into the source. Same shape as
                    // `var`, which has always copied.
                    self.translate_expr(init, func);
                    self.emit_wrap_for_expected_slice(ty, init, func);
                    let size = self.vm_type_size(&ty);
                    let mem_slot = self.alloc_memory(size);
                    let tmp = self.alloc_scalar();
                    func.emit(StackOp::LocalSet(tmp));
                    func.emit(StackOp::LocalAddr(mem_slot));
                    func.emit(StackOp::LocalGet(tmp));
                    func.emit(StackOp::MemCopy(size));
                    self.shadow_outer_binding(&name);
                    self.variables.insert(name, LocalKind::Memory(mem_slot));
                    self.variable_types.insert(name, ty);
                    if !self.void_ctx {
                        func.emit(StackOp::LocalAddr(mem_slot));
                    }
                } else {
                    // Pointer-represented let bindings carry the address value.
                    self.translate_expr(init, func);
                    self.emit_wrap_for_expected_slice(ty, init, func);
                    let local = self.alloc_scalar();
                    if self.void_ctx {
                        func.emit(StackOp::LocalSet(local));
                    } else {
                        func.emit(StackOp::LocalTee(local));
                    }
                    self.shadow_outer_binding(&name);
                    self.variables.insert(name, LocalKind::Scalar(local));
                    self.variable_types.insert(name, ty);
                }
            }

            Expr::Var(name, init, _) => {
                let name = *name;
                let init = *init;
                let ty = self.expr_type(expr);

                if !self.is_ptr_type(&ty) && self.lambda_referenced.contains(&name) {
                    // Captured by a lambda: memory-backed from the start.
                    let size = self.vm_type_size(&ty);
                    let mem_slot = self.alloc_memory(size);
                    if let Some(init_id) = init {
                        self.translate_expr(init_id, func);
                        let tmp = self.alloc_scalar();
                        self.emit_local_set(&ty, tmp, func);
                        func.emit(StackOp::LocalAddr(mem_slot));
                        self.emit_local_get(&ty, tmp, func);
                        self.emit_store_op(&ty, func);
                    } else {
                        func.emit(StackOp::LocalAddr(mem_slot));
                        func.emit(StackOp::MemZero(size));
                    }
                    self.shadow_outer_binding(&name);
                    self.variables.insert(name, LocalKind::Memory(mem_slot));
                    self.variable_types.insert(name, ty);
                } else if !self.is_ptr_type(&ty) {
                    let local = self.alloc_scalar();
                    if let Some(init_id) = init {
                        if !self.try_emit_binop_set(local, init_id, func) {
                            self.translate_expr(init_id, func);
                            self.emit_local_set(&ty, local, func);
                        }
                    } else {
                        // Uninitialized local — zero the slot via the int window.
                        // (Float zero has the same bit pattern, so this works
                        // for f32 locals too even when use_fp_window is on.)
                        func.emit(StackOp::I64Const(0));
                        func.emit(StackOp::LocalSet(local));
                    }
                    self.shadow_outer_binding(&name);
                    self.variables.insert(name, LocalKind::Scalar(local));
                    self.variable_types.insert(name, ty);
                } else {
                    let size = self.vm_type_size(&ty);
                    let mem_slot = self.alloc_memory(size);
                    if let Some(init_id) = init {
                        // An f32x4 initializer computes into the variable's
                        // own storage — no temp, no 16-byte copy.
                        if matches!(&*ty, Type::Float32x4) && self.f32x4_slot_form(init_id) {
                            self.emit_f32x4_into_slot(init_id, mem_slot, func);
                            self.shadow_outer_binding(&name);
                            self.variables.insert(name, LocalKind::Memory(mem_slot));
                            self.variable_types.insert(name, ty);
                            if !self.void_ctx {
                                func.emit(StackOp::I64Const(0));
                            }
                            return;
                        }
                        if let Some(store_op) = self.f32x4_store_op(init_id) {
                            self.emit_f32x4_operands(init_id, func);
                            func.emit(StackOp::LocalAddr(mem_slot));
                            func.emit(store_op);
                            self.shadow_outer_binding(&name);
                            self.variables.insert(name, LocalKind::Memory(mem_slot));
                            self.variable_types.insert(name, ty);
                            if !self.void_ctx {
                                func.emit(StackOp::I64Const(0));
                            }
                            return;
                        }
                        self.translate_expr(init_id, func);
                        self.emit_wrap_for_expected_slice(ty, init_id, func);
                        let tmp = self.alloc_scalar();
                        func.emit(StackOp::LocalSet(tmp));
                        func.emit(StackOp::LocalAddr(mem_slot));
                        func.emit(StackOp::LocalGet(tmp));
                        func.emit(StackOp::MemCopy(size));
                    } else {
                        func.emit(StackOp::LocalAddr(mem_slot));
                        func.emit(StackOp::MemZero(size));
                    }
                    self.shadow_outer_binding(&name);
                    self.variables.insert(name, LocalKind::Memory(mem_slot));
                    self.variable_types.insert(name, ty);
                }
                // Var expressions produce void; push 0 only if result is needed.
                if !self.void_ctx {
                    func.emit(StackOp::I64Const(0));
                }
            }

            Expr::Block(exprs) => {
                let exprs = exprs.clone();
                if exprs.is_empty() {
                    if !self.void_ctx {
                        func.emit(StackOp::I64Const(0));
                    }
                } else {
                    let saved = self.save_bindings();
                    for (i, &expr_id) in exprs.iter().enumerate() {
                        if i < exprs.len() - 1 {
                            // Intermediate expressions: void context.
                            self.translate_void(expr_id, func);
                        } else if self.void_ctx {
                            // Last expression in void block: also void.
                            self.translate_void(expr_id, func);
                        } else {
                            // Last expression: result needed.
                            self.translate_expr(expr_id, func);
                        }
                    }
                    self.restore_bindings(saved);
                }
            }

            Expr::If(cond_id, then_id, else_id) => {
                self.translate_if(*cond_id, *then_id, *else_id, func);
            }

            Expr::While(cond_id, body_id) => {
                self.translate_while(*cond_id, *body_id, func);
                // translate_while no longer pushes a result; push 0 if needed.
                if !self.void_ctx {
                    func.emit(StackOp::I64Const(0));
                }
            }

            Expr::For {
                var,
                start,
                end,
                body,
            } => {
                self.translate_for(*var, *start, *end, *body, func);
                if !self.void_ctx {
                    func.emit(StackOp::I64Const(0));
                }
            }

            Expr::Return(expr_id) => {
                let expr_id = *expr_id;
                let ret_ty = self.expr_type(expr_id);

                // An f32x4 result computes straight into the sret buffer.
                if let Some(sret_slot) = self.output_ptr_slot {
                    if let Some(store_op) = self.f32x4_store_op(expr_id) {
                        self.emit_f32x4_operands(expr_id, func);
                        func.emit(StackOp::LocalGet(sret_slot));
                        func.emit(store_op);
                        func.emit(StackOp::ReturnVoid);
                        self.has_returned = true;
                        return;
                    }
                }

                self.translate_expr(expr_id, func);

                if returns_via_pointer(ret_ty) {
                    let size = ret_ty.size(self.decls) as u32;
                    let sret_slot = self.output_ptr_slot.unwrap();
                    let tmp = self.alloc_scalar();
                    func.emit(StackOp::LocalSet(tmp));
                    func.emit(StackOp::LocalGet(sret_slot));
                    func.emit(StackOp::LocalGet(tmp));
                    func.emit(StackOp::MemCopy(size));
                    func.emit(StackOp::ReturnVoid);
                } else {
                    // f32/f64 return values travel through t0 (int window).
                    // If the preceding expression left the value in a FP
                    // window, bridge it back to the int window first.
                    if matches!(&*ret_ty, Type::Float32) {
                        func.emit(StackOp::FToBitsF);
                    } else if matches!(&*ret_ty, Type::Float64) {
                        func.emit(StackOp::DToBitsD);
                    }
                    func.emit(StackOp::Return);
                }
                self.has_returned = true;
            }

            Expr::Break => {
                let break_jump = func.pos();
                func.emit(StackOp::Jump(0)); // placeholder
                self.loop_stack
                    .last_mut()
                    .expect("break outside loop")
                    .break_patches
                    .push(break_jump);
                func.emit(StackOp::I64Const(0)); // unreachable but keeps stack balanced
            }

            Expr::Continue => {
                let ctx = self.loop_stack.last().expect("continue outside loop");
                let continue_target = ctx.continue_target;
                if continue_target == 0 {
                    let jump_pos = func.pos();
                    func.emit(StackOp::Jump(0));
                    self.loop_stack
                        .last_mut()
                        .unwrap()
                        .continue_patches
                        .push(jump_pos);
                } else {
                    let pos = func.pos();
                    func.emit(StackOp::Jump((continue_target as i32) - (pos as i32) - 1));
                }
                func.emit(StackOp::I64Const(0)); // stack balance
            }

            Expr::Field(lhs_id, name) => {
                self.translate_field(*lhs_id, *name, func);
            }

            Expr::ArrayIndex(arr_id, idx_id) => {
                self.translate_array_index(expr, *arr_id, *idx_id, func);
            }

            Expr::ArrayLiteral(elements) => {
                let elements = elements.clone();
                self.translate_array_literal(&elements, expr, func);
            }

            Expr::Array(value_expr, _size_expr) => {
                let value_expr = *value_expr;
                let ty = self.expr_type(expr);
                let size = ty.size(self.decls) as u32;
                let mem_slot = self.alloc_memory(size);

                if let Type::Array(elem_ty, sz) = &*ty {
                    let count = sz.known();
                    let elem_size = elem_ty.size(self.decls);
                    let elem_ty = *elem_ty;
                    // Translate fill value once.
                    self.translate_expr(value_expr, func);
                    self.emit_wrap_for_expected_slice(elem_ty, value_expr, func);
                    let val_local = self.alloc_scalar();
                    func.emit(StackOp::LocalSet(val_local));
                    for i in 0..count {
                        let offset = i * elem_size;
                        self.emit_dest_addr(mem_slot, &elem_ty, offset, func);
                        func.emit(StackOp::LocalGet(val_local));
                        self.emit_store_offset(&elem_ty, offset, func);
                    }
                }

                func.emit(StackOp::LocalAddr(mem_slot));
            }

            Expr::StructLit(struct_name, fields) => {
                let struct_name = *struct_name;
                let fields = fields.clone();
                self.translate_struct_lit(struct_name, &fields, expr, func);
            }

            Expr::Tuple(elements) => {
                let elements = elements.clone();
                self.translate_tuple(&elements, expr, func);
            }

            Expr::AsTy(expr_id, target_ty) => {
                self.translate_cast(*expr_id, *target_ty, func);
            }

            Expr::Lambda { params, body } => {
                let params = params.clone();
                let body = *body;
                self.translate_lambda(&params, body, expr, func);
            }

            Expr::Assume(_) => {
                // No-op: assume is only used by the safety checker.
                func.emit(StackOp::I64Const(0));
            }

            Expr::Arena(inner) => {
                self.translate_expr(*inner, func);
            }

            Expr::TypeApp(_, _) | Expr::Macro(_, _) | Expr::Error => {
                func.emit(StackOp::I64Const(0));
            }
        }
    }

    /// Forget everything known about an outer binding of `name`, so a new
    /// binding that shadows it is a clean rebinding. Reads consult
    /// `captured_vars` before `variables`, so a leftover entry sends them
    /// through the enclosing scope's indirection instead of to this binding.
    /// Block scope saves and restores these, so the outer binding's state
    /// comes back at block exit.
    fn shadow_outer_binding(&mut self, name: &Name) {
        self.captured_vars.remove(name);
        self.captured_slots.remove(name);
    }

    /// Snapshot every name-keyed binding fact, to be restored when the scope
    /// that shadowed it ends. Blocks and `for` loops both need this: a binding
    /// made inside one must stop being visible when it ends, and an outer
    /// binding of the same name must come back.
    fn save_bindings(&self) -> SavedBindings {
        SavedBindings {
            variables: self.variables.clone(),
            variable_types: self.variable_types.clone(),
            captured_vars: self.captured_vars.clone(),
            captured_slots: self.captured_slots.clone(),
        }
    }

    fn restore_bindings(&mut self, saved: SavedBindings) {
        self.variables = saved.variables;
        self.variable_types = saved.variable_types;
        self.captured_vars = saved.captured_vars;
        self.captured_slots = saved.captured_slots;
    }

    /// Translate an identifier reference.
    fn translate_id(&mut self, name: Name, expr: ExprID, func: &mut StackFunction) {
        let ty = self.expr_type(expr);

        // Captured closure variable (double indirection).
        if self.captured_vars.contains(&name) {
            let addr_local = *self.captured_slots.get(&name).unwrap();
            // Load the pointer to the captured variable's storage.
            func.emit(StackOp::LocalGet(addr_local));
            // Aggregates and slices are represented by their address, and the
            // captured pointer already is that address — dereferencing it would
            // yield the first word of the value.
            if !self.is_ptr_type(&ty) {
                // Load the value through the pointer.
                self.emit_load(&ty, func);
            }
            return;
        }

        // Local variable.
        if let Some(&kind) = self.variables.get(&name) {
            match kind {
                LocalKind::Scalar(slot) => {
                    self.emit_local_get(&ty, slot, func);
                }
                LocalKind::Reference(slot) => {
                    func.emit(StackOp::LocalGet(slot));
                    if !self.is_ptr_type(&ty) {
                        self.emit_load(&ty, func);
                    }
                }
                LocalKind::Memory(slot) => {
                    if self.is_ptr_type(&ty) {
                        // Pointer types: push address.
                        func.emit(StackOp::LocalAddr(slot));
                    } else {
                        // Scalar in memory slot: load value.
                        func.emit(StackOp::LocalAddr(slot));
                        self.emit_load(&ty, func);
                    }
                }
            }
            return;
        }

        // Global variable.
        if let Some(&offset) = self.globals.get(&name) {
            func.emit(StackOp::GlobalAddr(offset));
            if !self.is_ptr_type(&ty) {
                self.emit_load(&ty, func);
            }
            return;
        }

        // Function reference — build fat pointer {func_idx, 0}.
        if let Type::Func(_, _) = &*ty {
            let mem_slot = self.alloc_memory(16);
            // Store func_idx at offset 0.
            func.emit(StackOp::LocalAddr(mem_slot));
            let instr_idx = func.pos();
            func.emit(StackOp::I64Const(0)); // placeholder
            self.pending_functions.push(name);
            self.func_load_patches.push(CallToPatch {
                instr_idx,
                callee: name,
            });
            func.emit(StackOp::Store64);
            // Store closure_ptr = 0 at offset 8.
            func.emit(StackOp::LocalAddr(mem_slot));
            func.emit(StackOp::I64Const(0));
            func.emit(StackOp::Store64Off(8));
            // Push fat pointer address.
            func.emit(StackOp::LocalAddr(mem_slot));
            return;
        }

        // Unknown: push 0.
        func.emit(StackOp::I64Const(0));
    }

    /// The store-form vector op for an f32x4-producing expression, or
    /// `None` if this isn't an expression the f32x4 ops can compute
    /// straight into a caller-supplied destination.
    ///
    /// Callers pair this with [`Self::emit_f32x4_operands`]: emit the
    /// operands, push the destination address, then emit this op. That
    /// writes the result into the destination directly, skipping the
    /// temporary frame slot and the 16-byte copy the generic
    /// pointer-represented path would otherwise need.
    fn f32x4_store_op(&self, expr: ExprID) -> Option<StackOp> {
        if !matches!(&*self.expr_type(expr), Type::Float32x4) {
            return None;
        }
        match &self.decl.arena.exprs[expr] {
            Expr::Binop(op, lhs_id, _) => {
                if !matches!(&*self.expr_type(*lhs_id), Type::Float32x4) {
                    return None;
                }
                match op {
                    Binop::Plus => Some(StackOp::F32x4AddStore),
                    Binop::Minus => Some(StackOp::F32x4SubStore),
                    Binop::Mult => Some(StackOp::F32x4MulStore),
                    Binop::Div => Some(StackOp::F32x4DivStore),
                    _ => None,
                }
            }
            Expr::Unop(Unop::Neg, arg_id) => {
                if matches!(&*self.expr_type(*arg_id), Type::Float32x4) {
                    Some(StackOp::F32x4NegStore)
                } else {
                    None
                }
            }
            Expr::Call(fn_id, arg_ids) => {
                if self.holds_fat_pointer(*fn_id) {
                    return None;
                }
                let Expr::Id(name) = &self.decl.arena.exprs[*fn_id] else {
                    return None;
                };
                match (name.as_str(), arg_ids.len()) {
                    ("f32x4", 4) => Some(StackOp::F32x4BuildStore),
                    ("f32x4_splat", 1) => Some(StackOp::F32x4SplatStore),
                    _ => None,
                }
            }
            _ => None,
        }
    }

    /// True if `expr` is an f32x4 computation the three-address vector ops
    /// can evaluate entirely between frame slots: a memory-backed local, or
    /// an arithmetic node whose operands are themselves in that shape.
    ///
    /// Everything admitted here is a pure read of a frame slot, so the
    /// operands can be evaluated in any order and a destination that
    /// aliases an operand is safe — the final op is the only write.
    fn f32x4_slot_form(&self, expr: ExprID) -> bool {
        if !matches!(&*self.expr_type(expr), Type::Float32x4) {
            return false;
        }
        if self.get_memory_slot(expr).is_some() {
            return true;
        }
        match &self.decl.arena.exprs[expr] {
            Expr::Binop(op, lhs_id, rhs_id) => {
                matches!(op, Binop::Plus | Binop::Minus | Binop::Mult | Binop::Div)
                    && self.f32x4_slot_form(*lhs_id)
                    && self.f32x4_slot_form(*rhs_id)
            }
            Expr::Unop(Unop::Neg, arg_id) => self.f32x4_slot_form(*arg_id),
            _ => false,
        }
    }

    /// The operands of `expr` if it is an f32x4 multiplication.
    fn f32x4_mul_operands(&self, expr: ExprID) -> Option<(ExprID, ExprID)> {
        match &self.decl.arena.exprs[expr] {
            Expr::Binop(Binop::Mult, lhs_id, rhs_id)
                if matches!(&*self.expr_type(expr), Type::Float32x4) =>
            {
                Some((*lhs_id, *rhs_id))
            }
            _ => None,
        }
    }

    /// The frame slot holding `expr`, computing it into a fresh temp slot
    /// first when it isn't already a memory-backed local. Only valid when
    /// [`Self::f32x4_slot_form`] holds.
    fn f32x4_operand_slot(&mut self, expr: ExprID, func: &mut StackFunction) -> u32 {
        if let Some(slot) = self.get_memory_slot(expr) {
            return slot;
        }
        let tmp = self.alloc_memory(16);
        self.emit_f32x4_into_slot(expr, tmp, func);
        tmp
    }

    /// Emit `expr` computed into 16-byte frame slot `dst` using the
    /// three-address vector ops. Only valid when [`Self::f32x4_slot_form`]
    /// holds for `expr`.
    fn emit_f32x4_into_slot(&mut self, expr: ExprID, dst: u32, func: &mut StackFunction) {
        // A bare local: the caller wanted the value in `dst`, so copy it.
        if let Some(src) = self.get_memory_slot(expr) {
            if src != dst {
                func.emit(StackOp::LocalAddr(dst));
                func.emit(StackOp::LocalAddr(src));
                func.emit(StackOp::MemCopy(16));
            }
            return;
        }
        match &self.decl.arena.exprs[expr] {
            Expr::Binop(op, lhs_id, rhs_id) => {
                let (op, lhs_id, rhs_id) = (*op, *lhs_id, *rhs_id);
                // `a * b + c`, `c + a * b` and `a * b - c` each collapse to
                // one multiply-accumulate.
                let mul_add = match op {
                    Binop::Plus => self
                        .f32x4_mul_operands(lhs_id)
                        .map(|(a, b)| (a, b, rhs_id, false))
                        .or_else(|| {
                            self.f32x4_mul_operands(rhs_id)
                                .map(|(a, b)| (a, b, lhs_id, false))
                        }),
                    Binop::Minus => self
                        .f32x4_mul_operands(lhs_id)
                        .map(|(a, b)| (a, b, rhs_id, true)),
                    _ => None,
                };
                if let Some((a_id, b_id, c_id, is_sub)) = mul_add {
                    let a = self.f32x4_operand_slot(a_id, func);
                    let b = self.f32x4_operand_slot(b_id, func);
                    let c = self.f32x4_operand_slot(c_id, func);
                    func.emit(if is_sub {
                        StackOp::F32x4MulSubSet(a, b, c, dst)
                    } else {
                        StackOp::F32x4MulAddSet(a, b, c, dst)
                    });
                    return;
                }
                let a = self.f32x4_operand_slot(lhs_id, func);
                let b = self.f32x4_operand_slot(rhs_id, func);
                func.emit(match op {
                    Binop::Plus => StackOp::F32x4Add3(a, b, dst),
                    Binop::Minus => StackOp::F32x4Sub3(a, b, dst),
                    Binop::Mult => StackOp::F32x4Mul3(a, b, dst),
                    Binop::Div => StackOp::F32x4Div3(a, b, dst),
                    _ => unreachable!("f32x4_slot_form admitted a non-arithmetic binop"),
                });
            }
            Expr::Unop(Unop::Neg, arg_id) => {
                let arg_id = *arg_id;
                let a = self.f32x4_operand_slot(arg_id, func);
                func.emit(StackOp::F32x4Neg2(a, dst));
            }
            _ => unreachable!("emit_f32x4_into_slot on a non-slot-form expression"),
        }
    }

    /// Push the operands of an expression [`Self::f32x4_store_op`]
    /// accepted, leaving the destination address to the caller.
    fn emit_f32x4_operands(&mut self, expr: ExprID, func: &mut StackFunction) {
        match &self.decl.arena.exprs[expr] {
            Expr::Binop(_, lhs_id, rhs_id) => {
                let (lhs_id, rhs_id) = (*lhs_id, *rhs_id);
                self.translate_expr(lhs_id, func);
                self.translate_expr(rhs_id, func);
            }
            Expr::Unop(_, arg_id) => {
                let arg_id = *arg_id;
                self.translate_expr(arg_id, func);
            }
            Expr::Call(_, arg_ids) => {
                for arg_id in arg_ids.clone() {
                    self.translate_expr(arg_id, func);
                }
            }
            _ => unreachable!("emit_f32x4_operands on a non-vector expression"),
        }
    }

    /// Translate a binary operation.
    fn translate_binop(
        &mut self,
        op: Binop,
        lhs_id: ExprID,
        rhs_id: ExprID,
        expr: ExprID,
        func: &mut StackFunction,
    ) {
        // Handle assignment specially.
        if op == Binop::Assign {
            self.translate_assign(lhs_id, rhs_id, func);
            return;
        }

        // `a && b` evaluates `b` only if `a` is true, and `a || b` only if
        // `a` is false; the safety checker relies on it. Both paths push
        // one value:
        //   a && b:  a, JumpIfZero(f), b, Jump(end), f: 0, end:
        //   a || b:  a, JumpIfZero(r), 1, Jump(end), r: b, end:
        // A `b` that can't trap or have effects is evaluated eagerly
        // instead, which is cheaper and lets compare chains fuse.
        if (op == Binop::And || op == Binop::Or)
            && !self.decl.arena.is_speculatable(&self.decl.types, rhs_id)
        {
            self.translate_expr(lhs_id, func);
            let jump_if_false = func.pos();
            func.emit(StackOp::JumpIfZero(0));
            let saved_has_returned = self.has_returned;
            if op == Binop::And {
                self.translate_expr(rhs_id, func);
            } else {
                func.emit(StackOp::I64Const(1));
            }
            let jump_to_end = func.pos();
            func.emit(StackOp::Jump(0));
            func.patch_jump(jump_if_false);
            if op == Binop::And {
                func.emit(StackOp::I64Const(0));
            } else {
                self.translate_expr(rhs_id, func);
            }
            func.patch_jump(jump_to_end);
            // A return in `b` may not run.
            self.has_returned = saved_has_returned;
            return;
        }

        let ty = self.expr_type(lhs_id);

        // f32x4 SIMD ops — one vector instruction, result in a fresh
        // 16-byte frame slot whose address is left on the stack.
        if matches!(&*ty, Type::Float32x4) {
            self.translate_expr(lhs_id, func);
            self.translate_expr(rhs_id, func);
            let mem_slot = self.alloc_memory(16);
            func.emit(match op {
                Binop::Plus => StackOp::F32x4Add(mem_slot),
                Binop::Minus => StackOp::F32x4Sub(mem_slot),
                Binop::Mult => StackOp::F32x4Mul(mem_slot),
                Binop::Div => StackOp::F32x4Div(mem_slot),
                _ => panic!("unsupported f32x4 binop: {:?}", op),
            });
            return;
        }

        // Normal binary operation: post-order traversal.
        self.translate_expr(lhs_id, func);
        self.translate_expr(rhs_id, func);

        match op {
            Binop::Plus => match &*ty {
                Type::Float32 => func.emit(StackOp::FAddF),
                Type::Float64 => func.emit(StackOp::DAddD),
                _ => func.emit(StackOp::IAdd),
            },
            Binop::Minus => match &*ty {
                Type::Float32 => func.emit(StackOp::FSubF),
                Type::Float64 => func.emit(StackOp::DSubD),
                _ => func.emit(StackOp::ISub),
            },
            Binop::Mult => match &*ty {
                Type::Float32 => func.emit(StackOp::FMulF),
                Type::Float64 => func.emit(StackOp::DMulD),
                _ => func.emit(StackOp::IMul),
            },
            Binop::Div => match &*ty {
                Type::Float32 => func.emit(StackOp::FDivF),
                Type::Float64 => func.emit(StackOp::DDivD),
                Type::UInt32 | Type::UInt8 => {
                    self.emit_divisor_check(expr, rhs_id, func);
                    func.emit(StackOp::UDiv)
                }
                _ => {
                    self.emit_divisor_check(expr, rhs_id, func);
                    func.emit(StackOp::IDiv)
                }
            },
            // Float `%` is lowered to a call to the stdlib's `__mod` before
            // codegen, so only integer operands reach here.
            Binop::Mod => match &*ty {
                Type::Float32 | Type::Float64 | Type::Float32x4 => {
                    unreachable!("type {:?} not supported for modulo", ty)
                }
                _ => {
                    self.emit_divisor_check(expr, rhs_id, func);
                    func.emit(StackOp::IRem)
                }
            },
            // Stack slots hold i32 values sign-extended and u32 values
            // zero-extended to 64 bits; and/or/xor preserve either form.
            Binop::BitAnd => func.emit(StackOp::And),
            Binop::BitOr => func.emit(StackOp::Or),
            Binop::BitXor => func.emit(StackOp::Xor),
            Binop::Shl | Binop::Shr => {
                // Shift amounts are taken modulo 32 on every backend. The
                // stack VM shifts 64-bit values, so mask the amount unless
                // it's a literal already in range.
                let in_range = matches!(
                    &self.decl.arena.exprs[rhs_id],
                    Expr::Int(n, _) if (0..32).contains(n)
                );
                if !in_range {
                    func.emit(StackOp::I64Const(31));
                    func.emit(StackOp::And);
                }
                match (op, &*ty) {
                    (Binop::Shl, Type::UInt32) => {
                        func.emit(StackOp::Shl);
                        func.emit(StackOp::I64ToU32);
                    }
                    (Binop::Shl, _) => {
                        func.emit(StackOp::Shl);
                        // The 64-bit shift carries into the high word.
                        func.emit(StackOp::I64ToI32);
                    }
                    (_, Type::UInt32) => func.emit(StackOp::UShr),
                    _ => func.emit(StackOp::Shr),
                }
            }
            Binop::Pow => match &*ty {
                Type::Float32 => func.emit(StackOp::FPowF),
                Type::Float64 => func.emit(StackOp::DPowD),
                _ => func.emit(StackOp::IPow),
            },
            Binop::Equal => match &*ty {
                Type::Float32 => func.emit(StackOp::FEqF),
                Type::Float64 => func.emit(StackOp::DEqD),
                Type::Name(_, _) | Type::Tuple(_) | Type::Array(_, _) => {
                    let size = ty.size(self.decls) as u32;
                    func.emit(StackOp::MemEq(size));
                }
                Type::Slice(elem) => {
                    let elem_size = elem.size(self.decls) as u32;
                    func.emit(StackOp::SliceEq(elem_size));
                }
                _ => func.emit(StackOp::IEq),
            },
            Binop::NotEqual => match &*ty {
                Type::Float32 => func.emit(StackOp::FNeF),
                Type::Float64 => func.emit(StackOp::DNeD),
                Type::Name(_, _) | Type::Tuple(_) | Type::Array(_, _) => {
                    let size = ty.size(self.decls) as u32;
                    func.emit(StackOp::MemNe(size));
                }
                Type::Slice(elem) => {
                    let elem_size = elem.size(self.decls) as u32;
                    func.emit(StackOp::SliceNe(elem_size));
                }
                _ => func.emit(StackOp::INe),
            },
            Binop::Less => match &*ty {
                Type::Float32 => func.emit(StackOp::FLtF),
                Type::Float64 => func.emit(StackOp::DLtD),
                Type::UInt32 | Type::UInt8 => func.emit(StackOp::ULt),
                _ => func.emit(StackOp::ILt),
            },
            Binop::Greater => {
                match &*ty {
                    Type::Float32 => func.emit(StackOp::FGtF),
                    Type::Float64 => func.emit(StackOp::DGtD),
                    Type::UInt32 | Type::UInt8 => func.emit(StackOp::UGt),
                    _ => func.emit(StackOp::IGt),
                }
            }
            // A u32 is zero-extended, so signed 64-bit compares order it
            // correctly. A u8 is kept sign-extended (see translate_cast),
            // so it needs an unsigned compare: a <= b ≡ !(a > b).
            Binop::Leq => match &*ty {
                Type::Float32 => func.emit(StackOp::FLeF),
                Type::Float64 => func.emit(StackOp::DLeD),
                Type::UInt8 => {
                    func.emit(StackOp::UGt);
                    func.emit(StackOp::I64Const(1));
                    func.emit(StackOp::Xor);
                }
                _ => func.emit(StackOp::ILe),
            },
            Binop::Geq => match &*ty {
                Type::Float32 => func.emit(StackOp::FGeF),
                Type::Float64 => func.emit(StackOp::DGeD),
                Type::UInt8 => {
                    func.emit(StackOp::ULt);
                    func.emit(StackOp::I64Const(1));
                    func.emit(StackOp::Xor);
                }
                _ => func.emit(StackOp::IGe),
            },
            // Only a speculatable right operand reaches here.
            Binop::And => func.emit(StackOp::And),
            Binop::Or => func.emit(StackOp::Or),
            Binop::Assign => unreachable!(),
        }

        // The integer arithmetic ops wrap to 32 bits and sign-extend; a u32
        // result must stay zero-extended.
        if matches!(&*ty, Type::UInt32)
            && matches!(op, Binop::Plus | Binop::Minus | Binop::Mult | Binop::Pow)
        {
            func.emit(StackOp::I64ToU32);
        }
    }

    /// Translate an assignment expression.
    fn translate_assign(&mut self, lhs_id: ExprID, rhs_id: ExprID, func: &mut StackFunction) {
        let lhs_ty = self.representation_type(lhs_id);

        // Check for captured variable assignment (double indirection).
        if let Expr::Id(name) = &self.decl.arena.exprs[lhs_id] {
            let name = *name;
            if self.captured_vars.contains(&name) {
                self.translate_expr(rhs_id, func);
                let val_local = self.alloc_scalar();
                let addr_local = *self.captured_slots.get(&name).unwrap();
                if self.void_ctx {
                    self.emit_local_set(&lhs_ty, val_local, func);
                } else {
                    self.emit_local_tee(&lhs_ty, val_local, func);
                }
                // Stack: [value]. Need to store through captured pointer.
                // Push addr, then value, then store.
                func.emit(StackOp::LocalGet(addr_local)); // push captured addr
                self.emit_local_get(&lhs_ty, val_local, func); // push value
                self.emit_store_op(&lhs_ty, func);
                if !self.void_ctx {
                    self.emit_local_get(&lhs_ty, val_local, func); // result value
                }
                return;
            }
        }

        // Direct scalar local assignment.
        if let Expr::Id(name) = &self.decl.arena.exprs[lhs_id] {
            let name = *name;
            if let Some(&LocalKind::Scalar(slot)) = self.variables.get(&name) {
                // Try to emit a register-form `locals[slot] = a OP b` op
                // directly. Skips the stack trip through LocalGet+LocalGet+
                // <op>+LocalTee for common arithmetic patterns.
                if self.void_ctx && self.try_emit_binop_set(slot, rhs_id, func) {
                    return;
                }
                self.translate_expr(rhs_id, func);
                if self.void_ctx {
                    self.emit_local_set(&lhs_ty, slot, func);
                } else {
                    self.emit_local_tee(&lhs_ty, slot, func);
                }
                return;
            }
        }

        // Slice store: a[i] = rhs where a is a slice of 32-bit elements.
        if let Expr::ArrayIndex(arr_id, idx_id) = &self.decl.arena.exprs[lhs_id] {
            let arr_id = *arr_id;
            let idx_id = *idx_id;
            let arr_ty = self.representation_type(arr_id);
            let (elem_ty, is_slice) = match &*arr_ty {
                Type::Slice(elem) => (Some(*elem), true),
                Type::Array(elem, _) => (Some(*elem), false),
                _ => (None, false),
            };
            if let Some(elem_ty) = elem_ty {
                let elem_size = elem_ty.size(self.decls);
                let elem_is_f32 = matches!(&*elem_ty, Type::Float32);
                if !self.is_ptr_type(&elem_ty) && elem_size == 4 {
                    // Try fused version if arr and idx are simple locals.
                    if let (Some(arr_slot), Some(idx_local)) =
                        (self.get_memory_slot(arr_id), self.get_scalar_local(idx_id))
                    {
                        // Fused store: value is on TOS from translate_expr(rhs).
                        let site = self.index_check_site(lhs_id);
                        let store_op_int =
                            Self::fused_store32_op(site, &arr_ty, false, arr_slot, idx_local);
                        let store_op_float =
                            Self::fused_store32_op(site, &arr_ty, true, arr_slot, idx_local);
                        self.translate_expr(rhs_id, func);
                        if !self.void_ctx {
                            let val_local = self.alloc_scalar();
                            if elem_is_f32 {
                                func.emit(StackOp::LocalTeeF(val_local));
                                func.emit(store_op_float);
                                func.emit(StackOp::LocalGetF(val_local));
                            } else {
                                func.emit(StackOp::LocalTee(val_local));
                                func.emit(store_op_int);
                                func.emit(StackOp::LocalGet(val_local));
                            }
                        } else if elem_is_f32 {
                            func.emit(store_op_float);
                        } else {
                            func.emit(store_op_int);
                        }
                        return;
                    }
                    if is_slice {
                        // Fallback: generic slice store.
                        self.translate_expr(rhs_id, func);
                        let val_local = self.alloc_scalar();
                        if elem_is_f32 {
                            func.emit(StackOp::LocalSetF(val_local));
                        } else {
                            func.emit(StackOp::LocalSet(val_local));
                        }
                        self.translate_expr(arr_id, func); // push fat_ptr
                        self.translate_expr(idx_id, func); // push index
                        let site = self.index_check_site(lhs_id);
                        if elem_is_f32 {
                            func.emit(StackOp::LocalGetF(val_local));
                            func.emit(match site {
                                Some(site) => StackOp::CheckedSliceStore32F(site),
                                None => StackOp::SliceStore32F,
                            });
                        } else {
                            func.emit(StackOp::LocalGet(val_local));
                            func.emit(match site {
                                Some(site) => StackOp::CheckedSliceStore32(site),
                                None => StackOp::SliceStore32,
                            });
                        }
                        if !self.void_ctx {
                            if elem_is_f32 {
                                func.emit(StackOp::LocalGetF(val_local));
                            } else {
                                func.emit(StackOp::LocalGet(val_local));
                            }
                        }
                        return;
                    }
                }
            }
        }

        // f32x4 assignment: compute the vector straight into the
        // destination, skipping the temp slot and the 16-byte copy the
        // generic path below would emit.
        if self.void_ctx {
            // Destination and operands all in frame slots: the three-address
            // ops compute between slots with nothing on the operand stack.
            if let Some(dst) = self.get_memory_slot(lhs_id) {
                if self.f32x4_slot_form(rhs_id) {
                    self.emit_f32x4_into_slot(rhs_id, dst, func);
                    return;
                }
            }
            if let Some(store_op) = self.f32x4_store_op(rhs_id) {
                self.emit_f32x4_operands(rhs_id, func);
                self.translate_lvalue(lhs_id, func);
                func.emit(store_op);
                return;
            }
        }

        // General assignment: compute rhs, compute lvalue address, store.
        // Optimization: if RHS is a simple local variable, reuse it directly
        // instead of creating a temp (avoids get_set + get pattern).
        let needs_slice_wrap = self.needs_slice_wrap(lhs_ty, rhs_id);
        let val_local = if !needs_slice_wrap {
            if let Some(rhs_local) = self.get_scalar_local(rhs_id) {
                rhs_local
            } else {
                self.translate_expr(rhs_id, func);
                self.emit_wrap_for_expected_slice(lhs_ty, rhs_id, func);
                let tmp = self.alloc_scalar();
                self.emit_local_set(&lhs_ty, tmp, func);
                tmp
            }
        } else {
            self.translate_expr(rhs_id, func);
            self.emit_wrap_for_expected_slice(lhs_ty, rhs_id, func);
            let tmp = self.alloc_scalar();
            self.emit_local_set(&lhs_ty, tmp, func);
            tmp
        };

        self.translate_lvalue(lhs_id, func); // pushes address
        self.emit_local_get(&lhs_ty, val_local, func);

        // For Func type field assignment, only copy func_idx (8 bytes).
        if matches!(&*lhs_ty, Type::Func(_, _)) {
            // Tuple elements hold the full fat pointer, so only struct fields
            // take this path.
            let struct_field = match &self.decl.arena.exprs[lhs_id] {
                Expr::Field(base, _) => matches!(&*self.expr_type(*base), Type::Name(_, _)),
                _ => false,
            };
            if struct_field {
                // rhs is a fat pointer address; load func_idx and store.
                func.emit(StackOp::Load64); // load func_idx from value (which is fat ptr addr)
                func.emit(StackOp::Store64);
                if !self.void_ctx {
                    func.emit(StackOp::LocalGet(val_local));
                }
                return;
            }
        }

        self.emit_store_op(&lhs_ty, func);
        if !self.void_ctx {
            self.emit_local_get(&lhs_ty, val_local, func);
        }
    }

    /// If this expr is an Id that resolves to a memory-backed local, return the slot index.
    fn get_memory_slot(&self, expr: ExprID) -> Option<u32> {
        if let Expr::Id(name) = &self.decl.arena.exprs[expr] {
            if let Some(LocalKind::Memory(slot)) = self.variables.get(name) {
                return Some(*slot);
            }
        }
        None
    }

    /// If this expr is an Id that resolves to a scalar local, return the local index.
    fn get_scalar_local(&self, expr: ExprID) -> Option<u32> {
        if let Expr::Id(name) = &self.decl.arena.exprs[expr] {
            if let Some(LocalKind::Scalar(local)) = self.variables.get(name) {
                return Some(*local);
            }
        }
        None
    }

    /// Try to emit `locals[dst_slot] = <binop>` as a single register-form
    /// op when the binop's operands are both simple scalar locals. Covers
    /// Plus/Minus/Mult/Div for f32 and Plus/Minus/Mult for i32. Returns
    /// true on success; the caller is responsible for emitting the naive
    /// `translate_expr(rhs_id) + LocalSet(dst_slot)` sequence otherwise.
    fn try_emit_binop_set(
        &mut self,
        dst_slot: u32,
        rhs_id: ExprID,
        func: &mut StackFunction,
    ) -> bool {
        let (op, lhs, rhs) = match &self.decl.arena.exprs[rhs_id] {
            Expr::Binop(op, lhs, rhs) => (*op, *lhs, *rhs),
            _ => return false,
        };
        let Some(a_slot) = self.get_scalar_local(lhs) else {
            return false;
        };
        let Some(b_slot) = self.get_scalar_local(rhs) else {
            return false;
        };
        let ty = self.expr_type(rhs_id);
        let fused = match (op, &*ty) {
            (Binop::Plus, Type::Float32) => StackOp::FusedGetGetFAddSet(a_slot, b_slot, dst_slot),
            (Binop::Minus, Type::Float32) => StackOp::FusedGetGetFSubSet(a_slot, b_slot, dst_slot),
            (Binop::Mult, Type::Float32) => StackOp::FusedGetGetFMulSet(a_slot, b_slot, dst_slot),
            (Binop::Div, Type::Float32) => StackOp::FusedGetGetFDivSet(a_slot, b_slot, dst_slot),
            // The fused integer forms are i32 ops (wrap and sign-extend), so
            // u32 takes the unfused path, which re-zero-extends the result.
            (Binop::Plus, Type::Int32) => StackOp::FusedGetGetIAddSet(a_slot, b_slot, dst_slot),
            (Binop::Minus, Type::Int32) => StackOp::FusedGetGetISubSet(a_slot, b_slot, dst_slot),
            (Binop::Mult, Type::Int32) => StackOp::FusedGetGetIMulSet(a_slot, b_slot, dst_slot),
            _ => return false,
        };
        func.emit(fused);
        true
    }

    /// Translate an lvalue expression. Pushes the address onto the stack.
    fn translate_lvalue(&mut self, expr: ExprID, func: &mut StackFunction) {
        match &self.decl.arena.exprs[expr].clone() {
            Expr::Id(name) => {
                let name = *name;
                if let Some(&kind) = self.variables.get(&name) {
                    match kind {
                        LocalKind::Scalar(slot) => {
                            let ty = self.expr_type(expr);
                            if self.is_ptr_type(&ty) {
                                func.emit(StackOp::LocalGet(slot));
                            } else {
                                self.emit_var_address(&name, func);
                            }
                        }
                        LocalKind::Reference(slot) => {
                            func.emit(StackOp::LocalGet(slot));
                        }
                        LocalKind::Memory(slot) => {
                            func.emit(StackOp::LocalAddr(slot));
                        }
                    }
                } else if let Some(&offset) = self.globals.get(&name) {
                    func.emit(StackOp::GlobalAddr(offset));
                } else {
                    func.emit(StackOp::I64Const(0));
                }
            }

            Expr::Field(lhs_id, name) => {
                let lhs_id = *lhs_id;
                let name = *name;
                self.translate_lvalue(lhs_id, func);
                let lhs_ty = self.expr_type(lhs_id);

                if matches!(&*lhs_ty, Type::Float32x4) {
                    let s: &str = &name;
                    let offset: i32 = match s {
                        "x" | "r" => 0,
                        "y" | "g" => 4,
                        "z" | "b" => 8,
                        "w" | "a" => 12,
                        _ => panic!("invalid f32x4 field: {}", name),
                    };
                    func.emit(StackOp::PtrAddImm(offset));
                    return;
                }

                if let Type::Name(struct_name, type_args) = &*lhs_ty {
                    let struct_decl = self.decls.find(*struct_name);
                    if let Decl::Struct(s) = &struct_decl[0] {
                        let inst: crate::Instance = s
                            .typevars
                            .iter()
                            .zip(type_args.iter())
                            .map(|(tv, ty)| (mk_type(Type::Var(*tv)), *ty))
                            .collect();
                        let offset = s.field_offset(&name, self.decls, &inst);
                        func.emit(StackOp::PtrAddImm(offset));
                    }
                } else if let Type::Tuple(elem_types) = &*lhs_ty {
                    let (_, offset) =
                        crate::types::tuple_field_offset(elem_types, &name, self.decls);
                    func.emit(StackOp::PtrAddImm(offset));
                }
            }

            Expr::ArrayIndex(arr_id, idx_id) => {
                let arr_id = *arr_id;
                let idx_id = *idx_id;
                self.translate_lvalue(arr_id, func);
                let arr_ty = self.representation_type(arr_id);

                // f32x4 lane store: the lane address is base + idx * 4.
                // The lane index is in 0..4: the safety checker proves it.
                if matches!(&*arr_ty, Type::Float32x4) {
                    self.translate_expr(idx_id, func);
                    func.emit(StackOp::I64Const(4));
                    func.emit(StackOp::PtrMul);
                    func.emit(StackOp::PtrAdd);
                    return;
                }

                let elem_ty = match &*arr_ty {
                    Type::Array(elem_ty, _) | Type::Slice(elem_ty) => *elem_ty,
                    _ => return,
                };

                // Element address: base + idx * elem_size (through the
                // data pointer, for a slice).
                let elem_size = elem_ty.size(self.decls);
                let site = self.index_check_site(expr);
                self.emit_element_addr(site, &arr_ty, elem_size, idx_id, func);
            }

            _ => {
                // For other expressions, translate normally (result should be an address).
                self.translate_expr(expr, func);
            }
        }
    }

    /// Translate a unary operation.
    fn translate_unop(&mut self, op: Unop, arg_id: ExprID, func: &mut StackFunction) {
        let ty = self.expr_type(arg_id);

        // f32x4 negation — one vector instruction.
        if op == Unop::Neg && matches!(&*ty, Type::Float32x4) {
            self.translate_expr(arg_id, func);
            let mem_slot = self.alloc_memory(16);
            func.emit(StackOp::F32x4Neg(mem_slot));
            return;
        }

        self.translate_expr(arg_id, func);

        match op {
            Unop::Neg => match &*ty {
                Type::Float32 => func.emit(StackOp::FNegF),
                Type::Float64 => func.emit(StackOp::DNegD),
                _ => {
                    func.emit(StackOp::INeg);
                    if matches!(&*ty, Type::UInt32) {
                        // INeg sign-extends; keep the u32 zero-extended.
                        func.emit(StackOp::I64ToU32);
                    }
                }
            },
            Unop::Not => {
                func.emit(StackOp::Not);
                // Mask to 1 bit for boolean.
                func.emit(StackOp::I64Const(1));
                func.emit(StackOp::And);
            }
            Unop::BitNot => {
                func.emit(StackOp::Not);
                if matches!(&*ty, Type::UInt32) {
                    // Keep the u32 zero-extended.
                    func.emit(StackOp::I64ToU32);
                }
            }
        }
    }

    /// Translate a function call.
    fn translate_call(
        &mut self,
        fn_id: ExprID,
        arg_ids: &[ExprID],
        call_expr: ExprID,
        func: &mut StackFunction,
    ) {
        if self.holds_fat_pointer(fn_id) {
            self.translate_closure_call(fn_id, arg_ids, call_expr, func);
            return;
        }

        // Check for builtin functions.
        if let Expr::Id(name) = &self.decl.arena.exprs[fn_id] {
            let name = *name;

            if *name == "print" {
                if let Some(&arg_id) = arg_ids.first() {
                    self.translate_expr(arg_id, func);
                    let ty = self.expr_type(arg_id);
                    match &*ty {
                        Type::Float32 => func.emit(StackOp::PrintF32F),
                        Type::Float64 => func.emit(StackOp::PrintF64D),
                        _ => func.emit(StackOp::PrintI32),
                    }
                }
                func.emit(StackOp::I64Const(0));
                return;
            }

            if *name == "assert" {
                if let Some(&arg_id) = arg_ids.first() {
                    self.translate_expr(arg_id, func);
                    func.emit(StackOp::Assert);
                }
                func.emit(StackOp::I64Const(0));
                return;
            }

            if *name == "putc" {
                if let Some(&arg_id) = arg_ids.first() {
                    self.translate_expr(arg_id, func);
                    func.emit(StackOp::Putc);
                }
                func.emit(StackOp::I64Const(0));
                return;
            }

            // f32x4 constructor. The four lanes are pushed onto the float
            // window in order, and one op packs them into a frame slot.
            if *name == "f32x4" && arg_ids.len() == 4 {
                for arg_id in arg_ids.iter() {
                    self.translate_expr(*arg_id, func);
                }
                let mem_slot = self.alloc_memory(16);
                func.emit(StackOp::F32x4Build(mem_slot));
                return;
            }

            // f32x4_splat. Arg is an f32 in the float window.
            if *name == "f32x4_splat" && arg_ids.len() == 1 {
                self.translate_expr(arg_ids[0], func);
                let mem_slot = self.alloc_memory(16);
                func.emit(StackOp::F32x4Splat(mem_slot));
                return;
            }

            // Unary math builtins (f32) — F-window ops only.
            let unary_math_f32: &[(&str, StackOp)] = &[
                ("sin$f32", StackOp::SinF32F),
                ("cos$f32", StackOp::CosF32F),
                ("tan$f32", StackOp::TanF32F),
                ("asin$f32", StackOp::AsinF32F),
                ("acos$f32", StackOp::AcosF32F),
                ("atan$f32", StackOp::AtanF32F),
                ("sinh$f32", StackOp::SinhF32F),
                ("cosh$f32", StackOp::CoshF32F),
                ("tanh$f32", StackOp::TanhF32F),
                ("asinh$f32", StackOp::AsinhF32F),
                ("acosh$f32", StackOp::AcoshF32F),
                ("atanh$f32", StackOp::AtanhF32F),
                ("ln$f32", StackOp::LnF32F),
                ("exp$f32", StackOp::ExpF32F),
                ("exp2$f32", StackOp::Exp2F32F),
                ("log10$f32", StackOp::Log10F32F),
                ("log2$f32", StackOp::Log2F32F),
                ("sqrt$f32", StackOp::SqrtF32F),
                ("abs$f32", StackOp::AbsF32F),
                ("floor$f32", StackOp::FloorF32F),
                ("ceil$f32", StackOp::CeilF32F),
                ("isnan$f32", StackOp::IsnanF32F),
                ("isinf$f32", StackOp::IsinfF32F),
            ];
            let unary_math_f64: &[(&str, StackOp)] = &[
                ("sin$f64", StackOp::SinF64D),
                ("cos$f64", StackOp::CosF64D),
                ("tan$f64", StackOp::TanF64D),
                ("asin$f64", StackOp::AsinF64D),
                ("acos$f64", StackOp::AcosF64D),
                ("atan$f64", StackOp::AtanF64D),
                ("sinh$f64", StackOp::SinhF64D),
                ("cosh$f64", StackOp::CoshF64D),
                ("tanh$f64", StackOp::TanhF64D),
                ("asinh$f64", StackOp::AsinhF64D),
                ("acosh$f64", StackOp::AcoshF64D),
                ("atanh$f64", StackOp::AtanhF64D),
                ("ln$f64", StackOp::LnF64D),
                ("exp$f64", StackOp::ExpF64D),
                ("exp2$f64", StackOp::Exp2F64D),
                ("log10$f64", StackOp::Log10F64D),
                ("log2$f64", StackOp::Log2F64D),
                ("sqrt$f64", StackOp::SqrtF64D),
                ("abs$f64", StackOp::AbsF64D),
                ("floor$f64", StackOp::FloorF64D),
                ("ceil$f64", StackOp::CeilF64D),
                ("isnan$f64", StackOp::IsnanF64D),
                ("isinf$f64", StackOp::IsinfF64D),
            ];
            for (n, op) in unary_math_f32.iter() {
                if *name == *n {
                    self.translate_expr(arg_ids[0], func);
                    func.emit(op.clone());
                    return;
                }
            }
            for (n, op) in unary_math_f64.iter() {
                if *name == *n {
                    self.translate_expr(arg_ids[0], func);
                    func.emit(op.clone());
                    return;
                }
            }

            // Binary math builtins.
            if *name == "atan2$f32$f32" {
                self.translate_expr(arg_ids[0], func);
                self.translate_expr(arg_ids[1], func);
                func.emit(StackOp::Atan2F32F);
                return;
            }
            if *name == "atan2$f64$f64" {
                self.translate_expr(arg_ids[0], func);
                self.translate_expr(arg_ids[1], func);
                func.emit(StackOp::Atan2F64D);
                return;
            }

            // pow builtins: map to FPow/DPow.
            if *name == "pow$f32$f32" {
                self.translate_expr(arg_ids[0], func);
                self.translate_expr(arg_ids[1], func);
                func.emit(StackOp::FPowF);
                return;
            }
            if *name == "pow$f64$f64" {
                self.translate_expr(arg_ids[0], func);
                self.translate_expr(arg_ids[1], func);
                func.emit(StackOp::DPowD);
                return;
            }

            // min/max builtins: emit comparison + select.
            if *name == "min$f32$f32"
                || *name == "max$f32$f32"
                || *name == "min$f64$f64"
                || *name == "max$f64$f64"
            {
                let is_f64 = name.contains("f64");
                let is_min = name.contains("min");
                // Local set/get for the a/b temps: f32 goes through the
                // f32 lives in the float window (LocalSetF/LocalGetF),
                // f64 in the double window (LocalSetD/LocalGetD).
                let local_set = |slot: u32| {
                    if is_f64 {
                        StackOp::LocalSetD(slot)
                    } else {
                        StackOp::LocalSetF(slot)
                    }
                };
                let local_get = |slot: u32| {
                    if is_f64 {
                        StackOp::LocalGetD(slot)
                    } else {
                        StackOp::LocalGetF(slot)
                    }
                };
                let cmp_lt = if is_f64 { StackOp::DLtD } else { StackOp::FLtF };
                self.translate_expr(arg_ids[0], func);
                let a_local = self.alloc_scalar();
                func.emit(local_set(a_local));
                self.translate_expr(arg_ids[1], func);
                let b_local = self.alloc_scalar();
                func.emit(local_set(b_local));
                // Emit: if a < b then a else b (for min), if a > b then a else b (for max).
                // For max we flip the operand order on the comparison:
                // push (a, b) for min and (b, a) for max.
                let (first, second) = if is_min {
                    (a_local, b_local)
                } else {
                    (b_local, a_local)
                };
                func.emit(local_get(first));
                func.emit(local_get(second));
                func.emit(cmp_lt);
                let jump_if_false = func.pos();
                func.emit(StackOp::JumpIfZero(0));
                func.emit(local_get(a_local));
                let jump_end = func.pos();
                func.emit(StackOp::Jump(0));
                func.patch_jump(jump_if_false);
                func.emit(local_get(b_local));
                func.patch_jump(jump_end);
                return;
            }

            // Extern function calls.
            if let Expr::Id(callee_name) = &self.decl.arena.exprs[fn_id] {
                let callee_name = *callee_name;
                let callee_decls = self.decls.find(callee_name);
                if let Some(Decl::Func(f)) = callee_decls.first() {
                    if f.is_extern {
                        let globals_offset = *self
                            .globals
                            .get(&callee_name)
                            .expect("extern function not in globals");

                        // Aggregate results (tuples, structs, arrays) come back
                        // through a trailing output pointer and the C function
                        // returns void.
                        let ret_ty = self.expr_type(call_expr);
                        let output_slot = if ret_ty.extern_returns_via_pointer() {
                            let size = ret_ty.size(self.decls) as u32;
                            Some(self.alloc_memory(size))
                        } else {
                            None
                        };

                        // For extern calls, push C-level args. Slices expand
                        // to (data_ptr, i32 len) at the host boundary.
                        let mut c_arg_count: u8 = 0;
                        for (i, arg_id) in arg_ids.iter().enumerate() {
                            let arg = *arg_id;
                            let param_ty = f.params[i].ty.unwrap();
                            if matches!(&*param_ty, Type::Slice(_)) {
                                self.translate_expr(arg, func);
                                match &*self.representation_type(arg) {
                                    Type::Slice(_) => {
                                        let slice_local = self.alloc_scalar();
                                        func.emit(StackOp::LocalSet(slice_local));
                                        func.emit(StackOp::LocalGet(slice_local));
                                        func.emit(StackOp::Load64);
                                        func.emit(StackOp::LocalGet(slice_local));
                                        func.emit(StackOp::Load32Off(8));
                                    }
                                    Type::Array(_, sz) => {
                                        func.emit(StackOp::I64Const(sz.known() as i64));
                                    }
                                    actual_ty => panic!(
                                        "stack extern call: expected slice or array, got {:?}",
                                        actual_ty
                                    ),
                                }
                                c_arg_count += 2;
                            } else {
                                if matches!(&*param_ty, Type::Reference(_)) {
                                    self.translate_lvalue(arg, func);
                                } else {
                                    self.translate_expr(arg, func);
                                }
                                let arg_ty = self.expr_type(arg);
                                if matches!(&*arg_ty, Type::Float32) {
                                    func.emit(StackOp::FToBitsF);
                                } else if matches!(&*arg_ty, Type::Float64) {
                                    func.emit(StackOp::DToBitsD);
                                }
                                c_arg_count += 1;
                            }
                        }
                        if let Some(slot) = output_slot {
                            func.emit(StackOp::LocalAddr(slot));
                            c_arg_count += 1;
                        }
                        assert!(
                            c_arg_count <= 8,
                            "stack extern call has too many C-level arguments"
                        );
                        func.emit(StackOp::CallExtern {
                            globals_offset,
                            args: c_arg_count,
                            ret: if output_slot.is_some() {
                                StackExternRet::Void
                            } else {
                                stack_extern_ret_type(ret_ty)
                            },
                        });
                        // Bridge the return value back to the window the
                        // surrounding codegen expects. The extern handler
                        // pushes a zero placeholder for void returns so
                        // translate_call's +1 invariant still holds.
                        if let Some(slot) = output_slot {
                            // Replace the placeholder with the result address.
                            func.emit(StackOp::Drop);
                            func.emit(StackOp::LocalAddr(slot));
                        } else if matches!(&*ret_ty, Type::Float32) {
                            func.emit(StackOp::BitsToFF);
                        } else if matches!(&*ret_ty, Type::Float64) {
                            func.emit(StackOp::BitsToDD);
                        }
                        return;
                    }
                }
            }

            // Regular function call.
            let ret_ty = self.expr_type(call_expr);
            let returns_ptr = returns_via_pointer(ret_ty);
            let returns_void = matches!(&*ret_ty, Type::Void);

            // If returning a pointer type, allocate output storage.
            let output_slot = if returns_ptr {
                let size = ret_ty.size(self.decls) as u32;
                Some(self.alloc_memory(size))
            } else {
                None
            };

            // Get callee param types for slice coercion.
            let param_types: Vec<TypeID> = {
                let callee_decls = self.decls.find(name);
                if let Some(Decl::Func(f)) = callee_decls.first() {
                    f.param_types()
                } else {
                    vec![]
                }
            };

            // Push output pointer as first arg if sret.
            if let Some(slot) = output_slot {
                func.emit(StackOp::LocalAddr(slot));
            }

            // Push arguments. op_call copies args from the int TOS window
            // into the callee's locals, so f32 args that rode through the
            // float window have to be bridged back to their bit pattern.
            for (i, arg_id) in arg_ids.iter().enumerate() {
                let param_ty = param_types.get(i).copied();
                if param_ty.is_some_and(|t| matches!(&*t, Type::Reference(_))) {
                    self.translate_lvalue(*arg_id, func);
                } else {
                    self.translate_expr(*arg_id, func);
                    let arg_ty = self.expr_type(*arg_id);
                    if matches!(&*arg_ty, Type::Float32) {
                        func.emit(StackOp::FToBitsF);
                    } else if matches!(&*arg_ty, Type::Float64) {
                        func.emit(StackOp::DToBitsD);
                    }
                }
                if param_ty.is_some_and(|t| matches!(&*t, Type::Slice(_))) {
                    let actual_ty = self.representation_type(*arg_id);
                    self.emit_wrap_as_slice(actual_ty, func);
                }
            }

            // Emit call.
            let arg_count =
                crate::compiler::encoded_arg_count(arg_ids.len(), output_slot.is_some());

            self.pending_functions.push(name);
            let instr_idx = func.pos();
            func.emit(StackOp::Call {
                func: 0,
                args: arg_count,
                preserve: 0, // patched post-codegen from static depth
            });
            self.calls_to_patch.push(CallToPatch {
                instr_idx,
                callee: name,
            });

            // If sret, push the output address as the result.
            if let Some(slot) = output_slot {
                func.emit(StackOp::LocalAddr(slot));
            } else if returns_void {
                // Void calls leave no return value on the operand stack,
                // but translate_call must push exactly one value (Block and
                // other wrappers expect it). Push a placeholder zero; void
                // contexts drop it via translate_void's normal Drop path.
                func.emit(StackOp::I64Const(0));
            } else if matches!(&*ret_ty, Type::Float32) {
                // f32 return values come back through t0 (int window).
                // Bridge into the float window so the surrounding codegen
                // can consume them as f32 directly.
                func.emit(StackOp::BitsToFF);
            } else if matches!(&*ret_ty, Type::Float64) {
                // Same for f64: bridge t0 bits into the double window.
                func.emit(StackOp::BitsToDD);
            }
            // Otherwise the call already pushed its return value.

            return;
        }

        // Indirect call via expression.
        self.translate_closure_call(fn_id, arg_ids, call_expr, func);
    }

    /// Translate a call through a fat pointer (lambda, closure or function
    /// pointer). Mirrors the direct-call ABI: an sret output pointer is passed
    /// as the first argument, `Reference` params are passed by address, and
    /// sized arrays are wrapped as slices where the callee expects one.
    fn translate_closure_call(
        &mut self,
        fn_id: ExprID,
        arg_ids: &[ExprID],
        call_expr: ExprID,
        func: &mut StackFunction,
    ) {
        let ret_ty = self.expr_type(call_expr);
        let output_slot = if returns_via_pointer(ret_ty) {
            let size = ret_ty.size(self.decls) as u32;
            Some(self.alloc_memory(size))
        } else {
            None
        };

        // Push the output pointer as the first argument if sret.
        if let Some(slot) = output_slot {
            func.emit(StackOp::LocalAddr(slot));
        }

        // Push arguments, then the fat pointer address.
        self.push_closure_args(fn_id, arg_ids, func);
        self.translate_expr(fn_id, func); // pushes fat_ptr_addr

        let args = crate::compiler::encoded_arg_count(arg_ids.len(), output_slot.is_some());
        func.emit(StackOp::CallClosure { args });

        if let Some(slot) = output_slot {
            // sret callees return void; the result is the output storage.
            func.emit(StackOp::LocalAddr(slot));
        } else {
            self.bridge_call_result(call_expr, func);
        }
    }

    /// True when the callee expression names storage holding a fat pointer
    /// {func_idx, closure_ptr} — a local variable or a function-typed global —
    /// rather than naming a function declaration. Such calls go through
    /// `translate_closure_call` instead of the direct-call path.
    fn holds_fat_pointer(&self, fn_id: ExprID) -> bool {
        let Expr::Id(name) = &self.decl.arena.exprs[fn_id] else {
            return false;
        };
        if self.variables.contains_key(name) {
            return true;
        }
        // Extern functions live in globals memory too, but they are called
        // through the direct-call path.
        self.globals.contains_key(name)
            && matches!(&*self.expr_type(fn_id), Type::Func(_, _))
            && !self
                .decls
                .find(*name)
                .iter()
                .any(|d| matches!(d, Decl::Func(f) if f.is_extern))
    }

    /// Parameter types of a callee reached through a fat pointer, taken from
    /// the function expression's solved type.
    fn closure_param_types(&self, fn_id: ExprID) -> Vec<TypeID> {
        if let Type::Func(from, _) = &*self.expr_type(fn_id) {
            if let Type::Tuple(param_types) = &**from {
                return param_types.clone();
            }
        }
        vec![]
    }

    /// Push the arguments for a `CallClosure`. Like `op_call`, `op_call_closure`
    /// copies args out of the int TOS window, so f32/f64 args that rode through
    /// the float window have to be bridged back to their bit pattern.
    fn push_closure_args(&mut self, fn_id: ExprID, arg_ids: &[ExprID], func: &mut StackFunction) {
        let param_types = self.closure_param_types(fn_id);
        for (i, arg_id) in arg_ids.iter().enumerate() {
            let param_ty = param_types.get(i).copied();
            if param_ty.is_some_and(|t| matches!(&*t, Type::Reference(_))) {
                self.translate_lvalue(*arg_id, func);
            } else {
                self.translate_expr(*arg_id, func);
                match &*self.expr_type(*arg_id) {
                    Type::Float32 => func.emit(StackOp::FToBitsF),
                    Type::Float64 => func.emit(StackOp::DToBitsD),
                    _ => {}
                }
            }
            if param_ty.is_some_and(|t| matches!(&*t, Type::Slice(_))) {
                let actual_ty = self.representation_type(*arg_id);
                self.emit_wrap_as_slice(actual_ty, func);
            }
        }
    }

    /// Fix up the result of a `CallClosure`. Void calls leave nothing on the
    /// operand stack, so push a placeholder to keep translate_call's +1
    /// invariant. Float returns come back through t0 (the int window) and must
    /// be bridged into the float/double window.
    fn bridge_call_result(&mut self, call_expr: ExprID, func: &mut StackFunction) {
        match &*self.expr_type(call_expr) {
            Type::Void => func.emit(StackOp::I64Const(0)),
            Type::Float32 => func.emit(StackOp::BitsToFF),
            Type::Float64 => func.emit(StackOp::BitsToDD),
            _ => {}
        }
    }

    /// Translate an if expression.
    fn translate_if(
        &mut self,
        cond_id: ExprID,
        then_id: ExprID,
        else_id: Option<ExprID>,
        func: &mut StackFunction,
    ) {
        self.translate_expr(cond_id, func);

        let saved_has_returned = self.has_returned;

        let jump_to_else = func.pos();
        func.emit(StackOp::JumpIfZero(0));

        // Then branch.
        self.translate_expr(then_id, func);
        let then_returned = self.has_returned;

        if let Some(else_expr_id) = else_id {
            let jump_to_end = func.pos();
            func.emit(StackOp::Jump(0));

            func.patch_jump(jump_to_else);

            // Else branch.
            self.has_returned = saved_has_returned;
            self.translate_expr(else_expr_id, func);
            let else_returned = self.has_returned;

            func.patch_jump(jump_to_end);

            self.has_returned = then_returned && else_returned;
        } else {
            func.patch_jump(jump_to_else);
            // No else: push 0 as default value when condition is false,
            // but then branch already pushed a value. We need the same
            // stack effect. The "then" value stays if taken; we need a
            // value if not taken. Use a jump-over pattern.
            // Actually, let's redo: we need to ensure both paths push one value.
            // Restructure:
            //   translate cond -> JumpIfZero(else_label)
            //   translate then -> Jump(end_label)
            //   else_label: push 0
            //   end_label:
            // Let me fix this properly:

            // We already emitted: cond, JumpIfZero, then_body
            // We need: if cond was false, skip then_body and push 0.
            // But we already patched jump_to_else to here. So at this point
            // we've already jumped past the then-body. Let's insert a
            // jump-over for the else default.

            // Actually simpler: re-emit with jump-over.
            // Let's just emit a zero after the then-body, and use
            // a different structure:
            //   cond, JumpIfZero(else), then, Jump(end), else: I64Const(0), end:
            let last_ops_len = func.ops.len();
            // We need to undo the patch and add the else path.
            // Since we already patched, let's add a Jump and else block.

            // Current state:
            //   ... cond JumpIfZero(here) then_body [we are here]
            // We need:
            //   ... cond JumpIfZero(else) then_body Jump(end) else: I64Const(0) end:

            // Re-patch: the JumpIfZero should point past the Jump we're about to emit.
            // But we already patched it to point here. Let's add a Jump(end) and I64Const(0).
            let jump_to_end2 = func.pos();
            func.emit(StackOp::Jump(0));
            // Re-patch the JumpIfZero to point here (after the Jump).
            func.patch_jump(jump_to_else);
            func.emit(StackOp::I64Const(0));
            func.patch_jump(jump_to_end2);

            self.has_returned = saved_has_returned;
            let _ = last_ops_len;
        }
    }

    /// Translate a while loop.
    fn translate_while(&mut self, cond_id: ExprID, body_id: ExprID, func: &mut StackFunction) {
        let loop_start = func.pos();

        self.loop_stack.push(LoopContext {
            continue_target: loop_start,
            continue_patches: Vec::new(),
            break_patches: Vec::new(),
        });

        // Evaluate condition.
        self.translate_expr(cond_id, func);

        let jump_to_end = func.pos();
        func.emit(StackOp::JumpIfZero(0));

        // Execute body in void context.
        self.translate_void(body_id, func);

        // Jump back to loop start.
        let pos = func.pos();
        func.emit(StackOp::Jump((loop_start as i32) - (pos as i32) - 1));

        // Patch jump to end and break jumps.
        func.patch_jump(jump_to_end);
        let ctx = self.loop_stack.pop().unwrap();
        for bp in ctx.break_patches {
            func.patch_jump(bp);
        }

        // Caller handles result push if needed.
    }

    /// Translate a for loop.
    fn translate_for(
        &mut self,
        var: Name,
        start_id: ExprID,
        end_id: ExprID,
        body_id: ExprID,
        func: &mut StackFunction,
    ) {
        // Initialize loop variable.
        self.translate_expr(start_id, func);
        let loop_var = self.alloc_scalar();
        func.emit(StackOp::LocalSet(loop_var));

        // Translate end expression and save it. Both bounds are outside the
        // loop variable's scope, so they still see any outer binding of the
        // same name.
        self.translate_expr(end_id, func);
        let end_local = self.alloc_scalar();
        func.emit(StackOp::LocalSet(end_local));

        // The counter is a scalar bound to `var` for the duration of the loop.
        // Shadowing an outer binding has to forget the outer binding's
        // name-keyed state, and the snapshot brings it back at loop exit, where
        // the loop variable is out of scope again.
        let saved = self.save_bindings();
        let int_ty = mk_type(Type::Int32);
        self.shadow_outer_binding(&var);
        let counter_mem = if self.lambda_referenced.contains(&var) {
            // A lambda shares the counter by address, so it needs memory of
            // its own, allocated up front the way `let` and `var` do it.
            // Letting `emit_var_address` spill it lazily instead would put the
            // store at the capture site, which can sit on a conditionally-
            // executed path — iterations that don't reach it would then read
            // unwritten memory.
            let mem_slot = self.alloc_memory(self.vm_type_size(&int_ty));
            self.variables.insert(var, LocalKind::Memory(mem_slot));
            Some(mem_slot)
        } else {
            self.variables.insert(var, LocalKind::Scalar(loop_var));
            None
        };
        self.variable_types.insert(var, int_ty);

        let loop_start = func.pos();

        // Check loop_var < end.
        func.emit(StackOp::LocalGet(loop_var));
        func.emit(StackOp::LocalGet(end_local));
        func.emit(StackOp::ILt);

        let jump_to_end = func.pos();
        func.emit(StackOp::JumpIfZero(0));

        // Push loop stack with placeholder continue target.
        self.loop_stack.push(LoopContext {
            continue_target: 0,
            continue_patches: Vec::new(),
            break_patches: Vec::new(),
        });

        // A counter that lives in memory is refreshed from the scalar local at
        // the top of every iteration. The loop variable is immutable, so
        // nothing ever writes back the other way.
        if let Some(mem_slot) = counter_mem {
            func.emit(StackOp::LocalAddr(mem_slot));
            self.emit_local_get(&int_ty, loop_var, func);
            self.emit_store_op(&int_ty, func);
        }

        // Execute body in void context.
        self.translate_void(body_id, func);
        self.restore_bindings(saved);

        // Increment position (continue target).
        let increment_pos = func.pos();

        // Increment loop variable.
        func.emit(StackOp::LocalGet(loop_var));
        func.emit(StackOp::IAddImm(1));
        func.emit(StackOp::LocalSet(loop_var));

        // Jump back to loop start.
        let pos = func.pos();
        func.emit(StackOp::Jump((loop_start as i32) - (pos as i32) - 1));

        // Patch jumps.
        func.patch_jump(jump_to_end);
        let ctx = self.loop_stack.pop().unwrap();
        for bp in ctx.break_patches {
            func.patch_jump(bp);
        }
        for cp in ctx.continue_patches {
            let jump_offset = (increment_pos as i32) - (cp as i32) - 1;
            if let StackOp::Jump(offset) = &mut func.ops[cp] {
                *offset = jump_offset;
            }
        }

        // Caller handles result push if needed.
    }

    /// Translate a field access.
    fn translate_field(&mut self, lhs_id: ExprID, name: Name, func: &mut StackFunction) {
        let lhs_ty = self.expr_type(lhs_id);

        // Handle array.len / slice.len.
        if *name == "len" {
            match &*lhs_ty {
                Type::Slice(_) => {
                    self.translate_expr(lhs_id, func);
                    func.emit(StackOp::Load32Off(8));
                    return;
                }
                Type::Array(_, len) => {
                    func.emit(StackOp::I64Const(len.known() as i64));
                    return;
                }
                _ => {}
            }
        }

        // f32x4 swizzle fields. Result is an f32 pushed to the float window.
        if matches!(&*lhs_ty, Type::Float32x4) {
            let s: &str = &name;
            let lane: i32 = match s {
                "x" | "r" => 0,
                "y" | "g" => 1,
                "z" | "b" => 2,
                "w" | "a" => 3,
                _ => panic!("invalid f32x4 field: {}", name),
            };
            self.translate_expr(lhs_id, func);
            func.emit(StackOp::LoadF32OffF(lane * 4));
            return;
        }

        self.translate_expr(lhs_id, func);

        if let Type::Name(struct_name, type_args) = &*lhs_ty {
            let struct_decl = self.decls.find(*struct_name);
            if let Decl::Struct(s) = &struct_decl[0] {
                let inst: crate::Instance = s
                    .typevars
                    .iter()
                    .zip(type_args.iter())
                    .map(|(tv, ty)| (mk_type(Type::Var(*tv)), *ty))
                    .collect();
                let offset = s.field_offset(&name, self.decls, &inst);

                if let Some(field) = s.find_field(&name) {
                    let field_ty = field.ty.subst(&inst);

                    // Func fields: build a fat pointer.
                    if matches!(&*field_ty, Type::Func(_, _)) {
                        let base_local = self.alloc_scalar();
                        func.emit(StackOp::LocalTee(base_local));
                        // Load func_idx from struct field.
                        func.emit(StackOp::Load64Off(offset));
                        let func_idx_local = self.alloc_scalar();
                        func.emit(StackOp::LocalSet(func_idx_local));
                        // Build fat pointer.
                        let mem_slot = self.alloc_memory(16);
                        func.emit(StackOp::LocalAddr(mem_slot));
                        func.emit(StackOp::LocalGet(func_idx_local));
                        func.emit(StackOp::Store64);
                        func.emit(StackOp::LocalAddr(mem_slot));
                        func.emit(StackOp::I64Const(0));
                        func.emit(StackOp::Store64Off(8));
                        func.emit(StackOp::LocalAddr(mem_slot));
                        return;
                    }

                    // Pointer types: return address of field.
                    if self.is_ptr_type(&field_ty) {
                        func.emit(StackOp::PtrAddImm(offset));
                        return;
                    }

                    // Scalar field: load from offset.
                    self.emit_load_offset(&field_ty, offset, func);
                    return;
                }
            }
        } else if let Type::Tuple(elem_types) = &*lhs_ty {
            // Tuple field access: x.0, x.1, etc.
            let (index, offset) = crate::types::tuple_field_offset(elem_types, &name, self.decls);
            let elem_ty = &elem_types[index];
            if self.is_ptr_type(elem_ty) {
                func.emit(StackOp::PtrAddImm(offset));
            } else {
                self.emit_load_offset(elem_ty, offset, func);
            }
            return;
        }

        // Fallback: the lhs is already on the stack.
    }

    /// If the index expression `site` needs a runtime bounds check (dynamic
    /// checks are on and the safety checker didn't prove it), the check's
    /// site, at the index inside the brackets.
    fn index_check_site(&mut self, site: ExprID) -> Option<u32> {
        let proven = self.decl.index_proven(site);
        if !self.dynamic_checks || (proven && !self.verify_proofs) {
            return None;
        }
        let loc = match &self.decl.arena.exprs[site] {
            Expr::ArrayIndex(_, index) => self.decl.arena.locs[*index],
            _ => self.decl.arena.locs[site],
        };
        Some(self.add_check_site(crate::cancel::CheckSite { loc, proven }))
    }

    /// With the integer divisor `divisor_id` of the division `site` on TOS:
    /// with dynamic checks, trap if it's zero, unless the safety checker
    /// proved it isn't (and `verify_proofs` is off).
    fn emit_divisor_check(&mut self, site: ExprID, divisor_id: ExprID, func: &mut StackFunction) {
        let proven = self.decl.index_proven(site);
        if !self.dynamic_checks || (proven && !self.verify_proofs) {
            return;
        }
        let loc = self.decl.arena.locs[divisor_id];
        let site = self.add_check_site(crate::cancel::CheckSite { loc, proven });
        func.emit(StackOp::CheckDivisor(site));
    }

    /// Record a runtime check and return its site: its index in the
    /// program's `check_sites`, which a failed check reports.
    fn add_check_site(&mut self, check: crate::cancel::CheckSite) -> u32 {
        self.check_sites.push(check);
        self.site_base + self.check_sites.len() as u32 - 1
    }

    /// With the array's base address (or the slice's fat pointer) on TOS,
    /// push index `idx_id` and turn the pair into the element's address.
    /// With a check `site` that is one checked op; otherwise the data
    /// pointer load (for a slice) and base + idx * elem_size.
    fn emit_element_addr(
        &mut self,
        site: Option<u32>,
        arr_ty: &Type,
        elem_size: i32,
        idx_id: ExprID,
        func: &mut StackFunction,
    ) {
        let checked_op = match (arr_ty, site) {
            (Type::Slice(_), Some(site)) => {
                Some(StackOp::CheckedSliceIndexAddr(elem_size as u32, site))
            }
            (Type::Array(_, size), Some(site)) => Some(StackOp::CheckedArrayIndexAddr(
                size.known() as u32,
                elem_size as u32,
                site,
            )),
            _ => None,
        };
        if let Some(op) = checked_op {
            self.translate_expr(idx_id, func);
            func.emit(op);
            return;
        }
        if matches!(arr_ty, Type::Slice(_)) {
            func.emit(StackOp::Load64); // data_ptr
        }
        self.translate_expr(idx_id, func);
        func.emit(StackOp::I64Const(elem_size as i64));
        func.emit(StackOp::PtrMul);
        func.emit(StackOp::PtrAdd); // base + offset
    }

    /// The fused 32-bit load of element `idx_local` of the slice or local
    /// array in memory slot `slot`, checked if there's a check `site`.
    fn fused_load32_op(
        site: Option<u32>,
        arr_ty: &Type,
        f32: bool,
        slot: u32,
        idx_local: u32,
    ) -> StackOp {
        let slice = matches!(arr_ty, Type::Slice(_));
        match (site, slice, f32) {
            (None, true, false) => StackOp::FusedAddrGetSliceLoad32(slot, idx_local),
            (None, true, true) => StackOp::FusedAddrGetSliceLoad32F(slot, idx_local),
            (None, false, false) => StackOp::FusedLocalArrayLoad32(slot, idx_local),
            (None, false, true) => StackOp::FusedLocalArrayLoad32F(slot, idx_local),
            (Some(site), true, false) => StackOp::CheckedFusedAddrGetSliceLoad32(slot, idx_local, site),
            (Some(site), true, true) => StackOp::CheckedFusedAddrGetSliceLoad32F(slot, idx_local, site),
            (Some(site), false, false) => {
                StackOp::CheckedFusedLocalArrayLoad32(slot, idx_local, array_len(arr_ty), site)
            }
            (Some(site), false, true) => {
                StackOp::CheckedFusedLocalArrayLoad32F(slot, idx_local, array_len(arr_ty), site)
            }
        }
    }

    /// The fused 32-bit store to element `idx_local` of the slice or local
    /// array in memory slot `slot`, checked if there's a check `site`.
    fn fused_store32_op(
        site: Option<u32>,
        arr_ty: &Type,
        f32: bool,
        slot: u32,
        idx_local: u32,
    ) -> StackOp {
        let slice = matches!(arr_ty, Type::Slice(_));
        match (site, slice, f32) {
            (None, true, false) => StackOp::FusedAddrGetSliceStore32(slot, idx_local),
            (None, true, true) => StackOp::FusedAddrGetSliceStore32F(slot, idx_local),
            (None, false, false) => StackOp::FusedLocalArrayStore32(slot, idx_local),
            (None, false, true) => StackOp::FusedLocalArrayStore32F(slot, idx_local),
            (Some(site), true, false) => StackOp::CheckedFusedAddrGetSliceStore32(slot, idx_local, site),
            (Some(site), true, true) => StackOp::CheckedFusedAddrGetSliceStore32F(slot, idx_local, site),
            (Some(site), false, false) => {
                StackOp::CheckedFusedLocalArrayStore32(slot, idx_local, array_len(arr_ty), site)
            }
            (Some(site), false, true) => {
                StackOp::CheckedFusedLocalArrayStore32F(slot, idx_local, array_len(arr_ty), site)
            }
        }
    }

    /// Translate the index expression `expr`, `arr_id[idx_id]`.
    fn translate_array_index(
        &mut self,
        expr: ExprID,
        arr_id: ExprID,
        idx_id: ExprID,
        func: &mut StackFunction,
    ) {
        let site = self.index_check_site(expr);
        let arr_ty = self.representation_type(arr_id);

        // f32x4 element extraction. Result is an f32 pushed to the float window.
        if matches!(&*arr_ty, Type::Float32x4) {
            self.translate_expr(arr_id, func);
            self.translate_expr(idx_id, func);
            func.emit(StackOp::I64Const(4));
            func.emit(StackOp::PtrMul);
            func.emit(StackOp::PtrAdd);
            func.emit(StackOp::LoadF32F);
            return;
        }

        let (elem_ty, is_slice) = match &*arr_ty {
            Type::Array(elem_ty, _) => (*elem_ty, false),
            Type::Slice(elem_ty) => (*elem_ty, true),
            _ => {
                self.translate_expr(arr_id, func);
                return;
            }
        };

        // Fused 32-bit scalar load for slices and inline local arrays.
        let elem_size = elem_ty.size(self.decls);
        let elem_is_f32 = matches!(&*elem_ty, Type::Float32);
        // The 32-bit loads sign-extend; a u32 must stay zero-extended.
        let elem_is_u32 = matches!(&*elem_ty, Type::UInt32);
        if !self.is_ptr_type(&elem_ty) && elem_size == 4 {
            if let (Some(arr_slot), Some(idx_local)) =
                (self.get_memory_slot(arr_id), self.get_scalar_local(idx_id))
            {
                func.emit(Self::fused_load32_op(site, &arr_ty, elem_is_f32, arr_slot, idx_local));
                if elem_is_u32 {
                    func.emit(StackOp::I64ToU32);
                }
                return;
            }
            if is_slice {
                // Fallback: generic slice load.
                self.translate_expr(arr_id, func);
                self.translate_expr(idx_id, func);
                func.emit(match (site, elem_is_f32) {
                    (None, false) => StackOp::SliceLoad32,
                    (None, true) => StackOp::SliceLoad32F,
                    (Some(site), false) => StackOp::CheckedSliceLoad32(site),
                    (Some(site), true) => StackOp::CheckedSliceLoad32F(site),
                });
                if elem_is_u32 {
                    func.emit(StackOp::I64ToU32);
                }
                return;
            }
        }

        // Element address: base + idx * elem_size (through the data
        // pointer, for a slice).
        self.translate_expr(arr_id, func);
        self.emit_element_addr(site, &arr_ty, elem_size, idx_id, func);

        if self.is_ptr_type(&elem_ty) {
            // Return address.
        } else {
            self.emit_load(&elem_ty, func);
        }
    }

    /// Translate an array literal.
    fn translate_array_literal(
        &mut self,
        elements: &[ExprID],
        expr: ExprID,
        func: &mut StackFunction,
    ) {
        let ty = self.expr_type(expr);
        let size = ty.size(self.decls) as u32;
        let mem_slot = self.alloc_memory(size);

        if let Type::Array(elem_ty, _) = &*ty {
            let elem_size = elem_ty.size(self.decls);
            let elem_ty = *elem_ty;
            for (i, &elem_id) in elements.iter().enumerate() {
                let offset = (i as i32) * elem_size;
                self.emit_dest_addr(mem_slot, &elem_ty, offset, func);
                self.translate_expr(elem_id, func);
                self.emit_wrap_for_expected_slice(elem_ty, elem_id, func);
                self.emit_store_offset(&elem_ty, offset, func);
            }
        }

        func.emit(StackOp::LocalAddr(mem_slot));
    }

    /// Translate a struct literal.
    fn translate_struct_lit(
        &mut self,
        struct_name: Name,
        fields: &[(Name, ExprID)],
        expr: ExprID,
        func: &mut StackFunction,
    ) {
        let ty = self.expr_type(expr);
        let size = self.vm_type_size(&ty);
        let mem_slot = self.alloc_memory(size);

        // Zero-init.
        func.emit(StackOp::LocalAddr(mem_slot));
        func.emit(StackOp::MemZero(size));

        if let Type::Name(_, type_args) = &*ty {
            let struct_decl = self.decls.find(struct_name);
            if let Decl::Struct(s) = &struct_decl[0] {
                let inst: crate::Instance = s
                    .typevars
                    .iter()
                    .map(|tv| mk_type(Type::Var(*tv)))
                    .zip(type_args.iter().copied())
                    .collect();
                for (fname, fval) in fields {
                    let offset = s.field_offset(fname, self.decls, &inst);
                    let field_ty = self.expr_type(*fval);
                    self.emit_dest_addr(mem_slot, &field_ty, offset, func);
                    self.translate_expr(*fval, func);
                    self.emit_store_offset(&field_ty, offset, func);
                }
            }
        }

        func.emit(StackOp::LocalAddr(mem_slot));
    }

    /// Translate a tuple literal.
    fn translate_tuple(&mut self, elements: &[ExprID], expr: ExprID, func: &mut StackFunction) {
        let ty = self.expr_type(expr);
        let size = ty.size(self.decls) as u32;
        let mem_slot = self.alloc_memory(size);

        if let Type::Tuple(elem_types) = &*ty {
            let mut offset = 0;
            for (i, &elem_id) in elements.iter().enumerate() {
                let elem_ty = &elem_types[i];
                self.emit_dest_addr(mem_slot, elem_ty, offset, func);
                self.translate_expr(elem_id, func);
                self.emit_store_offset(elem_ty, offset, func);
                offset += elem_ty.size(self.decls);
            }
        }

        func.emit(StackOp::LocalAddr(mem_slot));
    }

    /// Translate a type cast.
    fn translate_cast(&mut self, expr_id: ExprID, target_ty: TypeID, func: &mut StackFunction) {
        self.translate_expr(expr_id, func);
        let src_ty = self.expr_type(expr_id);

        match (&*src_ty, &*target_ty) {
            (Type::Int32, Type::Float32) => func.emit(StackOp::I32ToF32F),
            (Type::Float32, Type::Int32) => func.emit(StackOp::F32ToI32F),
            (Type::Int32, Type::Float64) => func.emit(StackOp::I32ToF64D),
            (Type::Float64, Type::Int32) => func.emit(StackOp::F64ToI32D),
            (Type::Float32, Type::Float64) => func.emit(StackOp::F32ToF64D),
            (Type::Float64, Type::Float32) => func.emit(StackOp::F64ToF32D),
            (Type::Int32, Type::Int8) | (Type::UInt32, Type::Int8) => func.emit(StackOp::I32ToI8),
            (Type::Int8, Type::Int32) => func.emit(StackOp::I8ToI32),
            (Type::Int8, Type::UInt32) => {
                func.emit(StackOp::I8ToI32);
                func.emit(StackOp::I64ToU32);
            }
            (Type::Int8, Type::UInt8) | (Type::UInt8, Type::Int8) => {
                // Same sign-extended byte form on this backend.
            }
            // This backend's Load8 sign-extends, so a u8 is kept in its
            // sign-extended byte form like i8 (that keeps `==` consistent
            // between loaded and cast values) and masked when widened.
            (Type::Int32 | Type::UInt32, Type::UInt8) => func.emit(StackOp::I32ToI8),
            (Type::UInt8, Type::Int32 | Type::UInt32) => {
                func.emit(StackOp::I64Const(0xFF));
                func.emit(StackOp::And);
            }
            (Type::Int32, Type::UInt32) => func.emit(StackOp::I64ToU32),
            // Same size, just reinterpret — keep the i32 sign-extended.
            (Type::UInt32, Type::Int32) => func.emit(StackOp::I64ToI32),
            _ => {
                // No conversion needed.
            }
        }
    }

    /// Translate a lambda expression.
    fn translate_lambda(
        &mut self,
        params: &[Param],
        body: ExprID,
        expr: ExprID,
        func: &mut StackFunction,
    ) {
        let lambda_ty = self.expr_type(expr);
        if let Type::Func(dom, rng) = &*lambda_ty {
            if let Type::Tuple(param_types) = &**dom {
                let id = *self.lambda_counter;
                *self.lambda_counter += 1;
                let lambda_name = Name::new(format!("__lambda_{}", id));

                let lambda_params: Vec<Param> = params
                    .iter()
                    .zip(param_types.iter())
                    .map(|(p, ty)| Param {
                        name: p.name,
                        ty: Some(*ty),
                    })
                    .collect();

                // Compute free variables captured from the enclosing scope.
                let param_names: HashSet<String> =
                    params.iter().map(|p| p.name.to_string()).collect();
                let free_vars = collect_free_var_names(
                    body,
                    &self.decl.arena,
                    &param_names,
                    &self.variables,
                    &self.decl.types,
                );

                // Build closure struct if there are captures.
                let has_captures = !free_vars.is_empty();
                let closure_mem_slot = if has_captures {
                    let n = free_vars.len();
                    let slot = self.alloc_memory((n * 8) as u32);
                    for (i, (name, _ty)) in free_vars.iter().enumerate() {
                        let var_name = Name::new(name.clone());
                        func.emit(StackOp::LocalAddr(slot));
                        self.emit_var_address(&var_name, func);
                        func.emit(StackOp::Store64Off((i * 8) as i32));
                    }
                    Some(slot)
                } else {
                    None
                };

                let closure_vars: Vec<ClosureVar> = free_vars
                    .iter()
                    .map(|(name, ty)| ClosureVar {
                        name: Name::new(name.clone()),
                        ty: *ty,
                    })
                    .collect();

                let lambda_decl = FuncDecl {
                    name: lambda_name,
                    typevars: vec![],
                    size_vars: vec![],
                    params: lambda_params,
                    body: Some(body),
                    ret: *rng,
                    constraints: vec![],
                    requires: vec![],
                    loc: self.decl.loc,
                    arena: self.decl.arena.clone(),
                    types: self.decl.types.clone(),
                    closure_vars,
                    proven_indices: Vec::new(),
                    checked_requires: Vec::new(),
                    is_extern: false,
                };

                self.pending_lambdas.push(lambda_decl);

                // Build fat pointer {func_idx, closure_ptr}.
                let fat_slot = self.alloc_memory(16);
                // Store func_idx.
                func.emit(StackOp::LocalAddr(fat_slot));
                let instr_idx = func.pos();
                func.emit(StackOp::I64Const(0)); // placeholder
                self.lambda_patches.push((instr_idx, lambda_name));
                func.emit(StackOp::Store64);
                // Store closure_ptr.
                func.emit(StackOp::LocalAddr(fat_slot));
                if let Some(closure_slot) = closure_mem_slot {
                    func.emit(StackOp::LocalAddr(closure_slot));
                } else {
                    func.emit(StackOp::I64Const(0));
                }
                func.emit(StackOp::Store64Off(8));
                // Push fat pointer address.
                func.emit(StackOp::LocalAddr(fat_slot));
            } else {
                panic!(
                    "stack codegen lambda: expected tuple domain type, got {:?}",
                    dom
                );
            }
        } else {
            panic!(
                "stack codegen lambda: expected function type, got {:?}",
                lambda_ty
            );
        }
    }

    /// Get the address of a variable for closure capture.
    fn emit_var_address(&mut self, name: &Name, func: &mut StackFunction) {
        if self.captured_vars.contains(name) {
            // Already captured from an enclosing scope: follow indirection.
            let addr_local = *self.captured_slots.get(name).unwrap();
            func.emit(StackOp::LocalGet(addr_local));
        } else if let Some(&kind) = self.variables.get(name) {
            match kind {
                LocalKind::Scalar(slot) => {
                    // Scalar: need to spill to memory so we have a stable address.
                    let mem_slot = self.alloc_memory(8);
                    func.emit(StackOp::LocalAddr(mem_slot));
                    func.emit(StackOp::LocalGet(slot));
                    func.emit(StackOp::Store64);
                    // Update variable to memory-backed.
                    self.variables.insert(*name, LocalKind::Memory(mem_slot));
                    func.emit(StackOp::LocalAddr(mem_slot));
                }
                LocalKind::Memory(slot) => {
                    func.emit(StackOp::LocalAddr(slot));
                }
                LocalKind::Reference(slot) => {
                    func.emit(StackOp::LocalGet(slot));
                }
            }
        } else {
            func.emit(StackOp::I64Const(0));
        }
    }

    /// Emit the window-appropriate `local.get` for a scalar of `ty`:
    /// f32 → float window, f64 → double window, everything else → int.
    fn emit_local_get(&self, ty: &TypeID, slot: u32, func: &mut StackFunction) {
        match &**ty {
            Type::Float32 => func.emit(StackOp::LocalGetF(slot)),
            Type::Float64 => func.emit(StackOp::LocalGetD(slot)),
            _ => func.emit(StackOp::LocalGet(slot)),
        }
    }

    /// Window-appropriate `local.set` (see `emit_local_get`).
    fn emit_local_set(&self, ty: &TypeID, slot: u32, func: &mut StackFunction) {
        match &**ty {
            Type::Float32 => func.emit(StackOp::LocalSetF(slot)),
            Type::Float64 => func.emit(StackOp::LocalSetD(slot)),
            _ => func.emit(StackOp::LocalSet(slot)),
        }
    }

    /// Window-appropriate `local.tee` (see `emit_local_get`).
    fn emit_local_tee(&self, ty: &TypeID, slot: u32, func: &mut StackFunction) {
        match &**ty {
            Type::Float32 => func.emit(StackOp::LocalTeeF(slot)),
            Type::Float64 => func.emit(StackOp::LocalTeeD(slot)),
            _ => func.emit(StackOp::LocalTee(slot)),
        }
    }

    /// Emit a load instruction based on type. Pops address, pushes value.
    fn emit_load(&self, ty: &TypeID, func: &mut StackFunction) {
        match &**ty {
            Type::Bool | Type::Int8 | Type::UInt8 => func.emit(StackOp::Load8),
            Type::Float32 => func.emit(StackOp::LoadF32F),
            Type::Int32 => func.emit(StackOp::Load32),
            Type::UInt32 => {
                // Load32 sign-extends; u32 lives in a slot zero-extended.
                func.emit(StackOp::Load32);
                func.emit(StackOp::I64ToU32);
            }
            Type::Float64 => func.emit(StackOp::LoadF64D),
            _ => func.emit(StackOp::Load64),
        }
    }

    /// Emit a load with offset. Stack: [base] -> [value].
    fn emit_load_offset(&self, ty: &TypeID, offset: i32, func: &mut StackFunction) {
        match &**ty {
            Type::Bool | Type::Int8 | Type::UInt8 => {
                func.emit(StackOp::PtrAddImm(offset));
                func.emit(StackOp::Load8);
            }
            Type::Float32 => {
                func.emit(StackOp::LoadF32OffF(offset));
            }
            Type::Int32 => {
                func.emit(StackOp::Load32Off(offset));
            }
            Type::UInt32 => {
                // Load32Off sign-extends; u32 lives in a slot zero-extended.
                func.emit(StackOp::Load32Off(offset));
                func.emit(StackOp::I64ToU32);
            }
            Type::Float64 => {
                func.emit(StackOp::LoadF64OffD(offset));
            }
            _ => {
                func.emit(StackOp::Load64Off(offset));
            }
        }
    }

    /// Emit a store instruction. Stack: [addr, value] -> [].
    fn emit_store_op(&self, ty: &TypeID, func: &mut StackFunction) {
        if self.is_ptr_type(ty) {
            let size = self.vm_type_size(ty);
            func.emit(StackOp::MemCopy(size));
        } else {
            match &**ty {
                Type::Bool | Type::Int8 | Type::UInt8 => func.emit(StackOp::Store8),
                Type::Float32 => func.emit(StackOp::StoreF32F),
                Type::Int32 | Type::UInt32 => func.emit(StackOp::Store32),
                Type::Float64 => func.emit(StackOp::StoreF64D),
                _ => func.emit(StackOp::Store64),
            }
        }
    }

    /// Push the destination address for storing a value of type `ty` at
    /// `offset` within `slot`, ready for a following `emit_store_offset`.
    /// Composite types are stored with MemCopy, which has no offset operand,
    /// so the offset is folded into the address here.
    fn emit_dest_addr(&self, slot: u32, ty: &TypeID, offset: i32, func: &mut StackFunction) {
        func.emit(StackOp::LocalAddr(slot));
        if self.is_ptr_type(ty) && offset != 0 {
            func.emit(StackOp::PtrAddImm(offset));
        }
    }

    /// Emit a store with offset. Stack: [base, value] -> [].
    /// For composite types the base must already include the offset — see
    /// `emit_dest_addr`, which the aggregate-literal callers use.
    fn emit_store_offset(&self, ty: &TypeID, offset: i32, func: &mut StackFunction) {
        if self.is_ptr_type(ty) {
            // Composite values are represented by the address of their storage,
            // so copy the bytes into place. Stack is [dst_addr, src_addr] and
            // MemCopy takes no offset operand, hence the emit_dest_addr contract.
            func.emit(StackOp::MemCopy(self.vm_type_size(ty)));
        } else {
            match &**ty {
                Type::Bool | Type::Int8 | Type::UInt8 => {
                    func.emit(StackOp::Store8Off(offset));
                }
                Type::Float32 => {
                    func.emit(StackOp::StoreF32OffF(offset));
                }
                Type::Int32 | Type::UInt32 => {
                    func.emit(StackOp::Store32Off(offset));
                }
                Type::Float64 => {
                    func.emit(StackOp::StoreF64OffD(offset));
                }
                _ => {
                    func.emit(StackOp::Store32Off(offset));
                }
            }
        }
    }

    /// Wrap a sized array as a slice fat pointer if needed.
    /// Stack: [value] -> [fat_ptr_addr]
    fn emit_wrap_as_slice(&mut self, actual_ty: TypeID, func: &mut StackFunction) {
        match &*actual_ty {
            Type::Slice(_) => {
                // Already a slice, nothing to do.
            }
            Type::Array(_, sz) => {
                let val_local = self.alloc_scalar();
                func.emit(StackOp::LocalSet(val_local));
                let fat_slot = self.alloc_memory(12);
                // Store data_ptr at offset 0.
                func.emit(StackOp::LocalAddr(fat_slot));
                func.emit(StackOp::LocalGet(val_local));
                func.emit(StackOp::Store64);
                // Store len at offset 8.
                func.emit(StackOp::LocalAddr(fat_slot));
                func.emit(StackOp::I64Const(sz.known() as i64));
                func.emit(StackOp::Store32Off(8));
                // Push fat pointer address.
                func.emit(StackOp::LocalAddr(fat_slot));
            }
            _ => {
                // Not an array type; leave as-is.
            }
        }
    }

    fn needs_slice_wrap(&self, expected_ty: TypeID, actual_expr: ExprID) -> bool {
        matches!(&*expected_ty, Type::Slice(_))
            && matches!(&*self.representation_type(actual_expr), Type::Array(_, _))
    }

    fn emit_wrap_for_expected_slice(
        &mut self,
        expected_ty: TypeID,
        actual_expr: ExprID,
        func: &mut StackFunction,
    ) {
        if matches!(&*expected_ty, Type::Slice(_)) {
            let actual_ty = self.representation_type(actual_expr);
            self.emit_wrap_as_slice(actual_ty, func);
        }
    }
}

/// Collect free variable names referenced in a lambda body that come from the enclosing scope.
fn collect_free_var_names(
    body: ExprID,
    arena: &ExprArena,
    exclude: &HashSet<String>,
    local_vars: &HashMap<Name, LocalKind>,
    types: &[TypeID],
) -> Vec<(String, TypeID)> {
    let mut result = Vec::new();
    let mut seen = HashSet::new();
    collect_free_vars_rec(
        body,
        arena,
        exclude,
        local_vars,
        types,
        &mut result,
        &mut seen,
    );
    result
}

fn collect_free_vars_rec(
    expr: ExprID,
    arena: &ExprArena,
    exclude: &HashSet<String>,
    local_vars: &HashMap<Name, LocalKind>,
    types: &[TypeID],
    result: &mut Vec<(String, TypeID)>,
    seen: &mut HashSet<String>,
) {
    match &arena[expr] {
        Expr::TypeApp(_, _) => {}
        Expr::Id(name) => {
            let s = name.to_string();
            if local_vars.contains_key(name) && !exclude.contains(&s) && !seen.contains(&s) {
                result.push((s.clone(), types[expr]));
                seen.insert(s);
            }
        }
        Expr::Call(fn_id, args) => {
            collect_free_vars_rec(*fn_id, arena, exclude, local_vars, types, result, seen);
            for a in args {
                collect_free_vars_rec(*a, arena, exclude, local_vars, types, result, seen);
            }
        }
        Expr::Binop(_, lhs, rhs) => {
            collect_free_vars_rec(*lhs, arena, exclude, local_vars, types, result, seen);
            collect_free_vars_rec(*rhs, arena, exclude, local_vars, types, result, seen);
        }
        Expr::Unop(_, arg) => {
            collect_free_vars_rec(*arg, arena, exclude, local_vars, types, result, seen);
        }
        Expr::Let(_, init, _) => {
            collect_free_vars_rec(*init, arena, exclude, local_vars, types, result, seen);
        }
        Expr::Var(_, init, _) => {
            if let Some(init_id) = init {
                collect_free_vars_rec(*init_id, arena, exclude, local_vars, types, result, seen);
            }
        }
        Expr::If(cond, then, else_) => {
            collect_free_vars_rec(*cond, arena, exclude, local_vars, types, result, seen);
            collect_free_vars_rec(*then, arena, exclude, local_vars, types, result, seen);
            if let Some(e) = else_ {
                collect_free_vars_rec(*e, arena, exclude, local_vars, types, result, seen);
            }
        }
        Expr::While(cond, body) => {
            collect_free_vars_rec(*cond, arena, exclude, local_vars, types, result, seen);
            collect_free_vars_rec(*body, arena, exclude, local_vars, types, result, seen);
        }
        Expr::For {
            start, end, body, ..
        } => {
            collect_free_vars_rec(*start, arena, exclude, local_vars, types, result, seen);
            collect_free_vars_rec(*end, arena, exclude, local_vars, types, result, seen);
            collect_free_vars_rec(*body, arena, exclude, local_vars, types, result, seen);
        }
        Expr::Block(exprs) => {
            for e in exprs {
                collect_free_vars_rec(*e, arena, exclude, local_vars, types, result, seen);
            }
        }
        Expr::Return(e) | Expr::Assume(e) => {
            collect_free_vars_rec(*e, arena, exclude, local_vars, types, result, seen);
        }
        Expr::Field(e, _) => {
            collect_free_vars_rec(*e, arena, exclude, local_vars, types, result, seen);
        }
        Expr::ArrayIndex(arr, idx) => {
            collect_free_vars_rec(*arr, arena, exclude, local_vars, types, result, seen);
            collect_free_vars_rec(*idx, arena, exclude, local_vars, types, result, seen);
        }
        Expr::ArrayLiteral(elems) | Expr::Tuple(elems) => {
            for e in elems {
                collect_free_vars_rec(*e, arena, exclude, local_vars, types, result, seen);
            }
        }
        Expr::AsTy(e, _) | Expr::Arena(e) => {
            collect_free_vars_rec(*e, arena, exclude, local_vars, types, result, seen);
        }
        Expr::Array(ty_expr, size_expr) => {
            collect_free_vars_rec(*ty_expr, arena, exclude, local_vars, types, result, seen);
            collect_free_vars_rec(*size_expr, arena, exclude, local_vars, types, result, seen);
        }
        Expr::Lambda { params, body } => {
            let mut inner_exclude = exclude.clone();
            for p in params {
                inner_exclude.insert(p.name.to_string());
            }
            collect_free_vars_rec(
                *body,
                arena,
                &inner_exclude,
                local_vars,
                types,
                result,
                seen,
            );
        }
        Expr::Macro(_, args) => {
            for a in args {
                collect_free_vars_rec(*a, arena, exclude, local_vars, types, result, seen);
            }
        }
        Expr::StructLit(_, fields) => {
            for (_, fval) in fields {
                collect_free_vars_rec(*fval, arena, exclude, local_vars, types, result, seen);
            }
        }
        Expr::Int(_, _)
        | Expr::Real(_, _)
        | Expr::String(_)
        | Expr::Char(_)
        | Expr::True
        | Expr::False
        | Expr::Enum(_)
        | Expr::Break
        | Expr::Continue
        | Expr::Error => {}
    }
}
