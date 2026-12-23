use crate::*;
use internment::Intern;
use std::collections::HashMap;
use std::fmt;
use std::ops::Deref;

/// The size of an array: either a known integer or a generic size parameter.
#[derive(Clone, Hash, Eq, PartialEq)]
pub enum ArraySize {
    /// Concrete size. The checker also gives 0 to a repeat expression whose
    /// size isn't a literal or a size variable (`[x; n]`).
    Known(i32),
    /// Size variable from a generic parameter (e.g. `N` in `f<N>`). Inside
    /// the declaring function it is rigid: it only matches itself.
    Var(Name),
    /// Anonymous size unknown, made when a generic signature is instantiated
    /// (`fresh_aux`) and bound by `unify`, like `Type::Anon` for types.
    Anon(usize),
}

impl ArraySize {
    /// Returns the concrete size, panicking if this is a size variable.
    pub fn known(&self) -> i32 {
        match self {
            ArraySize::Known(n) => *n,
            ArraySize::Var(name) => panic!("size variable {} is not concrete", name),
            ArraySize::Anon(i) => panic!("size unknown ?{} is not concrete", i),
        }
    }

    /// The type that stands for this size in an `Instance`.
    ///
    /// Size unknowns are bound in the same `Instance` as type unknowns, so
    /// that `unify_succeeds` undoes them and the solver carries them along
    /// for free: the size `s` is keyed as the type `[void; s]`, and is bound
    /// to `[void; s']`.
    fn key(&self) -> TypeID {
        mk_type(Type::Array(mk_type(Type::Void), self.clone()))
    }

    /// Follows the bindings of a size unknown as far as possible.
    pub fn find(&self, inst: &Instance) -> ArraySize {
        match self {
            ArraySize::Anon(_) => Self::from_key(find(self.key(), inst)),
            _ => self.clone(),
        }
    }

    /// Like `find`, but compresses the bindings followed (see `find_compress`).
    fn find_compress(&self, inst: &mut Instance, log: &UnifyLog) -> ArraySize {
        match self {
            ArraySize::Anon(_) => Self::from_key(find_compress(self.key(), inst, log)),
            _ => self.clone(),
        }
    }

    /// The size that a type made by `key` stands for.
    fn from_key(key: TypeID) -> ArraySize {
        match &*key {
            Type::Array(_, sz) => sz.clone(),
            _ => unreachable!("size bound to a non-size"),
        }
    }
}

impl std::fmt::Display for ArraySize {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ArraySize::Known(n) => write!(f, "{}", n),
            ArraySize::Var(name) => write!(f, "{}", name),
            ArraySize::Anon(i) => write!(f, "?{}", i),
        }
    }
}

impl std::fmt::Debug for ArraySize {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ArraySize::Known(n) => write!(f, "{}", n),
            ArraySize::Var(name) => write!(f, "{}", name),
            ArraySize::Anon(i) => write!(f, "?{}", i),
        }
    }
}

/// The kind of type. Usually we're passing
/// around TypeIDs.
#[derive(Clone, Hash, Eq, PartialEq, Debug)]
pub enum Type {
    Void,
    Bool,
    Int8,
    UInt8,
    Int32,
    UInt32,
    Float32,
    Float64,
    Float32x4,
    Tuple(Vec<TypeID>),

    /// Named type variable.
    Var(Name),

    /// Anonymous type variable.
    Anon(usize),

    /// Function (dom, rng)
    Func(TypeID, TypeID),

    /// Array of fixed size.
    Array(TypeID, ArraySize),

    /// Slice: a reference to an array, represented as a fat pointer {data_ptr, len}.
    /// Only valid as a function parameter type.
    Slice(TypeID),

    /// Reference: a thin pointer to a value. Only valid as a function parameter type.
    Reference(TypeID),

    /// A named type which may include type parameters.
    Name(Name, Vec<TypeID>),
}

impl Type {
    /// Is this type represented as a pointer in codegen (struct, tuple, array, slice)?
    pub fn is_ptr(&self) -> bool {
        matches!(
            self,
            Type::Name(_, _)
                | Type::Tuple(_)
                | Type::Array(_, _)
                | Type::Slice(_)
                | Type::Reference(_)
                | Type::Func(_, _)
                | Type::Float32x4
        )
    }
}

/// An interned type.
///
/// Newtyped so we can implement more traits.
#[derive(Clone, Copy, Hash, Eq, PartialEq)]
pub struct TypeID(Intern<Type>);

impl TypeID {
    pub fn new(ty: Type) -> Self {
        Self(Intern::new(ty))
    }

    /// Whether an extern function result crosses the C boundary through a
    /// trailing output pointer instead of a return register.
    ///
    /// This is the single definition of the host ABI rule: every backend
    /// consults it, so a host function written against `lyte.h` works the
    /// same on the JIT, LLVM, VM and stack backends. Tuples, structs, arrays
    /// and enums are written through the pointer in Lyte layout. `f32x4`
    /// also goes through the pointer (four floats) because vector return
    /// registers are not portable across platforms or libffi.
    pub fn extern_returns_via_pointer(self) -> bool {
        matches!(
            &*self,
            Type::Tuple(_) | Type::Array(_, _) | Type::Name(_, _) | Type::Float32x4
        )
    }

    /// Whether a type can be the result of an extern function on every
    /// backend. The scalar set is what libffi marshals in the VM; anything
    /// in `extern_returns_via_pointer` is handed back through memory.
    pub fn is_supported_extern_return(self) -> bool {
        matches!(
            &*self,
            Type::Void | Type::Bool | Type::Int32 | Type::Float32 | Type::Float64
        ) || self.extern_returns_via_pointer()
    }

    /// Whether a type can be an extern function parameter on every backend.
    /// Scalars are passed by value, a slice expands to (data pointer, i32
    /// length) and a reference is a thin pointer. This is the set libffi
    /// marshals in the VM; the other backends accept at least this much.
    pub fn is_supported_extern_param(self) -> bool {
        matches!(
            &*self,
            Type::Bool
                | Type::Int32
                | Type::Float32
                | Type::Float64
                | Type::Slice(_)
                | Type::Reference(_)
        )
    }

    /// Returns true if this type contains any unresolved type variable (Anon or Var).
    pub fn contains_var(self) -> bool {
        match &*self {
            Type::Anon(_) | Type::Var(_) => true,
            Type::Tuple(v) => v.iter().any(|t| t.contains_var()),
            Type::Array(_, ArraySize::Anon(_)) => true,
            Type::Array(t, _) | Type::Slice(t) | Type::Reference(t) => t.contains_var(),
            Type::Func(a, b) => a.contains_var() || b.contains_var(),
            Type::Name(_, args) => args.iter().any(|t| t.contains_var()),
            _ => false,
        }
    }

    /// Returns true if this type contains any anonymous type variable (Anon).
    pub fn contains_anon(self) -> bool {
        match &*self {
            Type::Anon(_) => true,
            Type::Var(_) => false,
            Type::Tuple(v) => v.iter().any(|t| t.contains_anon()),
            Type::Array(_, ArraySize::Anon(_)) => true,
            Type::Array(t, _) | Type::Slice(t) | Type::Reference(t) => t.contains_anon(),
            Type::Func(a, b) => a.contains_anon() || b.contains_anon(),
            Type::Name(_, args) => args.iter().any(|t| t.contains_anon()),
            _ => false,
        }
    }

    /// Replaces named type variables with anonymous type variables, using instance for substitutions.
    pub fn fresh_aux(self, index: &mut usize, inst: &mut Instance) -> TypeID {
        match &*self {
            Type::Tuple(v) => {
                let vv = v.iter().map(|t| t.fresh_aux(index, inst)).collect();
                mk_type(Type::Tuple(vv))
            }
            Type::Array(a, sz) => {
                let elem = a.fresh_aux(index, inst);
                let sz = match sz {
                    ArraySize::Var(_) => {
                        let fresh = *inst.entry(sz.key()).or_insert_with(|| {
                            let t = ArraySize::Anon(*index).key();
                            *index += 1;
                            t
                        });
                        match &*fresh {
                            Type::Array(_, sz) => sz.clone(),
                            _ => unreachable!("size bound to a non-size"),
                        }
                    }
                    _ => sz.clone(),
                };
                mk_type(Type::Array(elem, sz))
            }
            Type::Slice(a) => mk_type(Type::Slice(a.fresh_aux(index, inst))),
            Type::Reference(a) => mk_type(Type::Reference(a.fresh_aux(index, inst))),
            Type::Var(_) => *inst.entry(self).or_insert_with(|| {
                let t = mk_type(Type::Anon(*index));
                *index += 1;
                t
            }),
            Type::Func(dom, rng) => mk_type(Type::Func(
                dom.fresh_aux(index, inst),
                rng.fresh_aux(index, inst),
            )),
            Type::Name(name, params) => {
                let fresh_params = params
                    .iter()
                    .map(|param| param.fresh_aux(index, inst))
                    .collect();
                mk_type(Type::Name(*name, fresh_params))
            }
            _ => self,
        }
    }

    /// Replaces named type variables with anonymous type variables.
    pub fn fresh(self, index: &mut usize) -> TypeID {
        let mut inst = Instance::new();
        self.fresh_aux(index, &mut inst)
    }

    /// Apply type variable substitutions to a type.
    pub fn subst(self, inst: &Instance) -> TypeID {
        //println!("subst {:?}", t);
        let t = find(self, inst);
        //println!("maps to {:?}", t);

        match &*t {
            Type::Tuple(v) => mk_type(Type::Tuple(v.iter().map(|t| t.subst(inst)).collect())),
            Type::Func(a, b) => mk_type(Type::Func(a.subst(inst), b.subst(inst))),
            Type::Array(a, n) => mk_type(Type::Array(a.subst(inst), n.find(inst))),
            Type::Slice(a) => mk_type(Type::Slice(a.subst(inst))),
            Type::Reference(a) => mk_type(Type::Reference(a.subst(inst))),
            Type::Anon(_) => find(t, inst),
            Type::Name(name, vars) => mk_type(Type::Name(
                *name,
                vars.iter().map(|t| t.subst(inst)).collect(),
            )),
            _ => t,
        }
    }

    /// Does the type contain any anonymous type variables?
    pub fn solved(self) -> bool {
        match &*self {
            Type::Tuple(v) => v.iter().all(|t| t.solved()),
            Type::Func(a, b) => a.solved() && b.solved(),
            Type::Array(a, _) | Type::Slice(a) | Type::Reference(a) => a.solved(),
            Type::Var(_) => true,
            Type::Anon(_) => false,
            _ => true,
        }
    }

    /// Is the type solved when substitutions are applied from an instance?
    pub fn solved_inst(self, inst: &Instance) -> bool {
        let tt = find(self, inst);
        match &*tt {
            Type::Tuple(v) => v.iter().all(|t| t.solved_inst(inst)),
            Type::Func(a, b) => a.solved_inst(inst) && b.solved_inst(inst),
            Type::Array(a, _) | Type::Slice(a) | Type::Reference(a) => a.solved_inst(inst),
            Type::Var(_) => true,
            Type::Anon(_) => false,
            _ => true,
        }
    }

    /// Calls a function for each type variable in the type.
    pub fn typevars(self, f: &mut impl FnMut(Name)) {
        match &*self {
            Type::Tuple(v) => {
                v.iter().for_each(|t| t.typevars(f));
            }
            Type::Array(a, _sz) => a.typevars(f),
            Type::Slice(a) => a.typevars(f),
            Type::Reference(a) => a.typevars(f),
            Type::Func(dom, rng) => {
                dom.typevars(f);
                rng.typevars(f);
            }
            Type::Var(name) => (*f)(*name),
            _ => (),
        }
    }

    /// Returns the size of a type in bytes.
    ///
    /// Panics if the size doesn't fit in an `i32`. The compiler rejects such
    /// types with a "too large" error before code generation (see
    /// `Compiler::check_type_sizes`), so this should never fire.
    pub fn size(self, decls: &DeclTable) -> i32 {
        match self.size_impl(decls, true) {
            Some(sz) => sz,
            None => panic!(
                "internal error: size of type {} overflows i32",
                self.pretty_print()
            ),
        }
    }

    /// Returns the size of a type in bytes, or `None` if it doesn't fit in an
    /// `i32`. Unlike `size`, this doesn't report internal errors for
    /// unresolved types (they count as 0 bytes).
    pub fn checked_size(self, decls: &DeclTable) -> Option<i32> {
        self.size_impl(decls, false)
    }

    fn size_impl(self, decls: &DeclTable, report: bool) -> Option<i32> {
        Some(match &*self {
            Type::Void => 0,
            Type::Bool => 1,
            Type::Int8 => 1,
            Type::UInt8 => 1,
            Type::Int32 => 4,
            Type::UInt32 => 4,
            Type::Float32 => 4,
            Type::Float64 => 8,
            Type::Float32x4 => 16,
            Type::Tuple(v) => {
                let mut total: i32 = 0;
                for t in v {
                    total = total.checked_add(t.size_impl(decls, report)?)?;
                }
                total
            }
            Type::Name(name, vars) => {
                let decl = decls.find(*name);
                if decl.len() != 1 {
                    // Unknown or ambiguous type — should have been caught by the checker.
                    if report {
                        eprintln!(
                            "internal error: no unique decl for type '{}' (found {})",
                            name,
                            decl.len()
                        );
                    }
                    return Some(0);
                }
                match &decl[0] {
                    Decl::Struct(sdecl) => {
                        let inst: Instance = sdecl
                            .typevars
                            .iter()
                            .zip(vars.iter())
                            .map(|(tv, ty)| (mk_type(Type::Var(*tv)), *ty))
                            .collect();
                        let mut total: i32 = 0;
                        for field in &sdecl.fields {
                            total = total
                                .checked_add(field.ty.subst(&inst).size_impl(decls, report)?)?;
                        }
                        total
                    }
                    Decl::Enum { .. } => 4, // i32 discriminant
                    _ => {
                        if report {
                            eprintln!(
                                "internal error: expected struct or enum for type '{}', got {:?}",
                                name, decl[0]
                            );
                        }
                        0
                    }
                }
            }
            Type::Array(ty, sz) => match sz {
                ArraySize::Known(n) => ty.size_impl(decls, report)?.checked_mul(*n)?,
                ArraySize::Var(_) | ArraySize::Anon(_) => {
                    if report {
                        panic!("size {} is not concrete", sz);
                    }
                    0
                }
            },
            Type::Slice(_) => 12, // fat pointer: data_ptr (8) + len (4)
            Type::Reference(_) => 8,
            Type::Func(_, _) => 16,
            Type::Anon(i) => {
                if report {
                    eprintln!(
                        "internal error: asked for size of anonymous type variable {}",
                        i
                    );
                }
                0
            }
            Type::Var(name) => {
                if report {
                    eprintln!("internal error: asked for size of type variable {}", name);
                }
                0
            }
        })
    }

    /// Pretty-print a type in lyte syntax.
    ///
    /// This method formats a type as it would appear in lyte source code.
    ///
    /// # Examples
    ///
    /// ```ignore
    /// let ty = mk_type(Type::Int32);
    /// assert_eq!(ty.pretty_print(), "i32");
    ///
    /// let arr_ty = mk_type(Type::Array(mk_type(Type::Float32), 10));
    /// assert_eq!(arr_ty.pretty_print(), "[f32; 10]");
    /// ```
    pub fn pretty_print(self) -> String {
        match &*self {
            Type::Void => "void".to_string(),
            Type::Bool => "bool".to_string(),
            Type::Int8 => "i8".to_string(),
            Type::UInt8 => "u8".to_string(),
            Type::Int32 => "i32".to_string(),
            Type::UInt32 => "u32".to_string(),
            Type::Float32 => "f32".to_string(),
            Type::Float64 => "f64".to_string(),
            Type::Float32x4 => "f32x4".to_string(),
            Type::Tuple(types) => {
                format!(
                    "({})",
                    types
                        .iter()
                        .map(|t| t.pretty_print())
                        .collect::<Vec<_>>()
                        .join(", ")
                )
            }
            Type::Var(name) => name.to_string(),
            Type::Anon(id) => format!("?{}", id),
            Type::Func(dom, rng) => {
                format!("{} → {}", dom.pretty_print(), rng.pretty_print())
            }
            Type::Slice(elem) => format!("[{}]", elem.pretty_print()),
            Type::Reference(elem) => format!("&{}", elem.pretty_print()),
            Type::Array(elem, size) => format!("[{}; {}]", elem.pretty_print(), size),
            Type::Name(name, params) => {
                if params.is_empty() {
                    name.to_string()
                } else {
                    format!(
                        "{}<{}>",
                        name,
                        params
                            .iter()
                            .map(|t| t.pretty_print())
                            .collect::<Vec<_>>()
                            .join(", ")
                    )
                }
            }
        }
    }
}

impl Deref for TypeID {
    type Target = Type;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl fmt::Display for TypeID {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.pretty_print())
    }
}

impl fmt::Debug for TypeID {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{:?}", *self.0)
    }
}

/// A substitution from type variables to
/// other types.
///
/// "Substitution" might be better terminology.
pub type Instance = HashMap<TypeID, TypeID>;

pub fn print_instance(inst: &Instance) {
    for (k, v) in inst {
        println!("  {:?} ➡️ {:?}", k, v);
    }
}

/// Convenience to create new TypeIDs from types.
///
/// Kinda questionable wrapper over TypeID::new.
pub fn mk_type(proto: Type) -> TypeID {
    TypeID::new(proto)
}

/// Create a new named type variable.
pub fn typevar(name: &str) -> TypeID {
    mk_type(Type::Var(Name::new(String::from(name))))
}

/// Create a new anonymous type variable with an index.
///
/// Should we also include a location?
pub fn anon(index: usize) -> TypeID {
    mk_type(Type::Anon(index))
}

/// Convenience to create a function type.
pub fn func(dom: TypeID, range: TypeID) -> TypeID {
    mk_type(Type::Func(dom, range))
}

/// Convenience to create a tuple type.
pub fn tuple(types: Vec<TypeID>) -> TypeID {
    mk_type(Type::Tuple(types))
}

/// Parses a tuple field name (`0`, `1`, ...) as an index into a tuple with
/// `len` elements. Returns `None` if the name isn't a decimal index or is out
/// of range.
pub fn tuple_index(field: &str, len: usize) -> Option<usize> {
    if field.is_empty() || !field.bytes().all(|b| b.is_ascii_digit()) {
        return None;
    }
    field.parse::<usize>().ok().filter(|&i| i < len)
}

/// Returns the element index and byte offset of tuple field `field`.
///
/// The type checker rejects out-of-range and non-numeric tuple fields, so
/// code generation can rely on this succeeding.
pub fn tuple_field_offset(elems: &[TypeID], field: &str, decls: &DeclTable) -> (usize, i32) {
    let index = tuple_index(field, elems.len()).unwrap_or_else(|| {
        panic!(
            "internal error: tuple field {} not checked against tuple of {} elements",
            field,
            elems.len()
        )
    });
    let offset = elems[..index]
        .iter()
        .try_fold(0i32, |acc, t| acc.checked_add(t.size(decls)))
        .expect("internal error: tuple field offset overflows i32");
    (index, offset)
}

/// Convenience to create a tuple type from parameters.
fn params_ty(params: &[Param]) -> TypeID {
    tuple(params.iter().map(|p| p.ty.unwrap()).collect())
}

/// Look up a type in an instance, following as far as possible.
///
/// There better not be cycles! `unify` never creates one (see `occurs`).
pub fn find(id: TypeID, inst: &Instance) -> TypeID {
    let mut id = id;
    while let Some(t) = inst.get(&id) {
        if *t == id {
            break; // Avoid infinite loop on identity mapping.
        }
        id = *t;
        #[cfg(test)]
        FIND_STEPS.with(|n| n.set(n.get() + 1));
    }
    id
}

/// Counts the bindings `find` has followed on this thread, so tests can check
/// how lookup work grows without depending on timing.
#[cfg(test)]
thread_local! {
    pub static FIND_STEPS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// Find a substitution which makes two types equal.
///
/// Returns false if such a substituion doesn't exist.
/// I think this is pretty much textbook Hindley-Milner.
/// It's more or less what's in the dragon book.
pub fn unify(lhs: TypeID, rhs: TypeID, inst: &mut Instance) -> bool {
    unify_signatures(lhs, rhs, inst, &mut None)
}

/// Like `unify`, for two types that must describe the same value, rather than
/// a callee and the arguments it is called with. A function value that takes
/// a reference isn't interchangeable with one that takes a value.
pub fn unify_values(lhs: TypeID, rhs: TypeID, inst: &mut Instance) -> bool {
    unify_logged(lhs, rhs, inst, &mut None)
}

/// Would `unify` succeed? Leaves `inst` unchanged either way.
///
/// The solver asks this for every alternative of every overload constraint
/// on every iteration, so it must not cost time proportional to the size of
/// `inst` (cloning it made checking quadratic in a function's length).
/// Instead, unify in place, record each binding, then undo them.
pub fn unify_succeeds(lhs: TypeID, rhs: TypeID, inst: &mut Instance) -> bool {
    let mut log = Some(Vec::new());
    let ok = unify_signatures(lhs, rhs, inst, &mut log);
    for (key, old) in log.unwrap().into_iter().rev() {
        match old {
            Some(old) => inst.insert(key, old),
            None => inst.remove(&key),
        };
    }
    ok
}

/// Undo log for `unify_logged`: each key bound, with its previous value.
type UnifyLog = Option<Vec<(TypeID, Option<TypeID>)>>;

fn bind(key: TypeID, value: TypeID, inst: &mut Instance, log: &mut UnifyLog) {
    let old = inst.insert(key, value);
    if let Some(log) = log {
        log.push((key, old));
    }
}

/// Find a binding of size unknowns that makes two sizes equal. A size
/// variable (`N` in the function declaring it) is rigid: it only matches
/// itself or an unknown.
fn unify_sizes(a: &ArraySize, b: &ArraySize, inst: &mut Instance, log: &mut UnifyLog) -> bool {
    let a = a.find_compress(inst, log);
    let b = b.find_compress(inst, log);
    match (&a, &b) {
        _ if a == b => true,
        (ArraySize::Anon(_), _) => {
            bind(a.key(), b.key(), inst, log);
            true
        }
        (_, ArraySize::Anon(_)) => {
            bind(b.key(), a.key(), inst, log);
            true
        }
        _ => false,
    }
}

/// Like `find`, but also points every type visited directly at the result, so
/// that long chains of variables bound to variables are only walked once.
///
/// Without this, each lookup can cost time proportional to the length of the
/// chain, which made checking a chain of lambdas quadratic (issue #222).
///
/// Doesn't compress during a trial unification (when there's an undo log):
/// the rewritten links would all have to be logged and then undone.
fn find_compress(id: TypeID, inst: &mut Instance, log: &UnifyLog) -> TypeID {
    let root = find(id, inst);
    if log.is_none() {
        let mut id = id;
        while id != root {
            match inst.insert(id, root) {
                Some(next) => id = next,
                None => break,
            }
        }
    }
    root
}

/// Does the type unknown `var` appear anywhere in `ty`, once the bindings in
/// `inst` are applied? `var` must be unbound.
///
/// Binding an unknown to a type that contains it would describe an infinite
/// type, and anything that expands the type (`subst`, `solved_inst`) would
/// never finish. Check this before every binding.
pub(crate) fn occurs(var: TypeID, ty: TypeID, inst: &Instance) -> bool {
    let ty = find(ty, inst);
    if ty == var {
        return true;
    }
    match &*ty {
        Type::Tuple(v) | Type::Name(_, v) => v.iter().any(|t| occurs(var, *t, inst)),
        Type::Func(a, b) => occurs(var, *a, inst) || occurs(var, *b, inst),
        Type::Array(a, _) | Type::Slice(a) | Type::Reference(a) => occurs(var, *a, inst),
        _ => false,
    }
}

/// Bind the unbound unknown `var` to `ty`, a different type. Returns false if
/// that would make `var` contain itself.
fn unify_unknown(var: TypeID, ty: TypeID, inst: &mut Instance, log: &mut UnifyLog) -> bool {
    if occurs(var, ty, inst) {
        return false;
    }
    bind(var, ty, inst, log);
    true
}

/// Unify two whole types. When both are functions, one is usually a callee
/// and the other is made of a call's argument types, so match the parameters
/// as arguments (see `unify_arg`).
///
/// Functions nested deeper, such as a lambda passed as an argument, are left
/// to `unify_logged`: an untyped lambda used as a `(&T) -> U` callback does
/// take a reference, so its parameter must be inferred as one.
fn unify_signatures(lhs: TypeID, rhs: TypeID, inst: &mut Instance, log: &mut UnifyLog) -> bool {
    let lhs = find_compress(lhs, inst, log);
    let rhs = find_compress(rhs, inst, log);

    if let (Type::Func(a, b), Type::Func(c, d)) = (&*lhs, &*rhs) {
        let a = find_compress(*a, inst, log);
        let c = find_compress(*c, inst, log);
        if let (Type::Tuple(v0), Type::Tuple(v1)) = (&*a, &*c) {
            return v0.len() == v1.len()
                && v0.iter().zip(v1).all(|(x, y)| unify_arg(*x, *y, inst, log))
                && unify_logged(*b, *d, inst, log);
        }
    }

    unify_found(lhs, rhs, inst, log)
}

/// Unify a parameter with the argument passed for it, in either order.
///
/// Passing a variable by reference says what the variable holds, not that it
/// is itself a reference. So an unknown matched with `&T` is a `T`.
fn unify_arg(a: TypeID, b: TypeID, inst: &mut Instance, log: &mut UnifyLog) -> bool {
    let mut a = find_compress(a, inst, log);
    let mut b = find_compress(b, inst, log);
    if matches!(&*a, Type::Anon(_)) {
        b = strip_references(b, inst);
    } else if matches!(&*b, Type::Anon(_)) {
        a = strip_references(a, inst);
    }
    unify_found(a, b, inst, log)
}

/// Unify a parameter of one function value with the same parameter of another.
///
/// The caller passes an address for a `&T` parameter and a value for a `T`
/// one, so the two don't match, though `unify_found` relates `&T` and `T`.
fn unify_param(a: TypeID, b: TypeID, inst: &mut Instance, log: &mut UnifyLog) -> bool {
    let a = find_compress(a, inst, log);
    let b = find_compress(b, inst, log);
    let known = |t: TypeID| !matches!(&*t, Type::Anon(_));
    let by_ref = |t: TypeID| matches!(&*t, Type::Reference(_));
    if known(a) && known(b) && by_ref(a) != by_ref(b) {
        return false;
    }
    unify_found(a, b, inst, log)
}

/// The type that `ty` refers to, or `ty` itself if it isn't a reference. `ty`
/// must already be looked up with `find`.
pub(crate) fn strip_references(mut ty: TypeID, inst: &Instance) -> TypeID {
    while let Type::Reference(target) = &*ty {
        ty = find(*target, inst);
    }
    ty
}

fn unify_logged(lhs: TypeID, rhs: TypeID, inst: &mut Instance, log: &mut UnifyLog) -> bool {
    let lhs = find_compress(lhs, inst, log);
    let rhs = find_compress(rhs, inst, log);
    unify_found(lhs, rhs, inst, log)
}

/// `unify_logged` for types already looked up with `find`.
fn unify_found(lhs: TypeID, rhs: TypeID, inst: &mut Instance, log: &mut UnifyLog) -> bool {
    if lhs == rhs {
        true
    } else {
        match (&*lhs, &*rhs) {
            (Type::Anon(_), _) => unify_unknown(lhs, rhs, inst, log),
            (_, Type::Anon(_)) => unify_unknown(rhs, lhs, inst, log),
            (Type::Tuple(v0), Type::Tuple(v1)) => {
                if v0.len() == v1.len() {
                    for i in 0..v0.len() {
                        if !unify_logged(v0[i], v1[i], inst, log) {
                            return false;
                        }
                    }
                    true
                } else {
                    false
                }
            }
            (Type::Name(a, a_params), Type::Name(b, b_params)) => {
                if a == b && a_params.len() == b_params.len() {
                    for i in 0..a_params.len() {
                        if !unify_logged(a_params[i], b_params[i], inst, log) {
                            return false;
                        }
                    }
                    true
                } else {
                    false
                }
            }
            (Type::Array(a, sa), Type::Array(b, sb)) => {
                unify_sizes(sa, sb, inst, log) && unify_logged(*a, *b, inst, log)
            }
            (Type::Slice(a), Type::Slice(b)) => unify_logged(*a, *b, inst, log),
            (Type::Slice(a), Type::Array(b, _)) | (Type::Array(b, _), Type::Slice(a)) => {
                unify_logged(*a, *b, inst, log)
            }
            (Type::Reference(a), Type::Reference(b)) => unify_logged(*a, *b, inst, log),
            (Type::Reference(a), b) | (b, Type::Reference(a)) => {
                unify_logged(*a, mk_type(b.clone()), inst, log)
            }
            (Type::Func(a, b), Type::Func(c, d)) => {
                let a = find_compress(*a, inst, log);
                let c = find_compress(*c, inst, log);
                let params_ok = match (&*a, &*c) {
                    (Type::Tuple(v0), Type::Tuple(v1)) => {
                        v0.len() == v1.len()
                            && v0.iter().zip(v1).all(|(x, y)| unify_param(*x, *y, inst, log))
                    }
                    _ => unify_found(a, c, inst, log),
                };
                params_ok && unify_logged(*b, *d, inst, log)
            }
            _ => false,
        }
    }
}

/// Like `unify`, but also treats `Type::Var` as bindable (like `Type::Anon`).
/// Used by the monomorphizer to infer type arguments for generic globals.
pub fn unify_with_vars(lhs: TypeID, rhs: TypeID, inst: &mut Instance) -> bool {
    let lhs = find(lhs, inst);
    let rhs = find(rhs, inst);

    if lhs == rhs {
        true
    } else {
        match (&*lhs, &*rhs) {
            (Type::Anon(_), _) | (Type::Var(_), _) => unify_unknown(lhs, rhs, inst, &mut None),
            (_, Type::Anon(_)) | (_, Type::Var(_)) => unify_unknown(rhs, lhs, inst, &mut None),
            (Type::Tuple(v0), Type::Tuple(v1)) if v0.len() == v1.len() => v0
                .iter()
                .zip(v1.iter())
                .all(|(a, b)| unify_with_vars(*a, *b, inst)),
            (Type::Array(a, sa), Type::Array(b, sb)) => {
                // Sizes aren't inferred here; only known sizes must agree.
                let sizes_ok = match (sa, sb) {
                    (ArraySize::Known(a), ArraySize::Known(b)) => *a == *b,
                    _ => true,
                };
                sizes_ok && unify_with_vars(*a, *b, inst)
            }
            (Type::Slice(a), Type::Slice(b)) => unify_with_vars(*a, *b, inst),
            (Type::Reference(a), Type::Reference(b)) => unify_with_vars(*a, *b, inst),
            (Type::Reference(a), b) | (b, Type::Reference(a)) => {
                unify_with_vars(*a, mk_type(b.clone()), inst)
            }
            (Type::Func(a, b), Type::Func(c, d)) => {
                unify_with_vars(*a, *c, inst) && unify_with_vars(*b, *d, inst)
            }
            (Type::Name(a, ap), Type::Name(b, bp)) if a == b && ap.len() == bp.len() => ap
                .iter()
                .zip(bp.iter())
                .all(|(a, b)| unify_with_vars(*a, *b, inst)),
            _ => false,
        }
    }
}

impl Decl {
    pub fn ty(&self) -> TypeID {
        match self {
            Decl::Interface { .. } => mk_type(Type::Void),
            Decl::Func(FuncDecl { params, ret, .. }) => func(params_ty(params), *ret),
            Decl::Macro(FuncDecl { params, ret, .. }) => func(params_ty(params), *ret),
            Decl::Struct(StructDecl { name, .. }) => mk_type(Type::Name(*name, vec![])),
            Decl::Enum { name, .. } => mk_type(Type::Name(*name, vec![])),
            Decl::Global { ty, .. } => *ty,
            Decl::Const { .. } => mk_type(Type::Void),
            Decl::Assume { .. } => mk_type(Type::Void),
        }
    }
}

impl FuncDecl {
    /// Returns the type for this function declaration.
    pub fn ty(&self) -> TypeID {
        func(params_ty(&self.params), self.ret)
    }
}

impl Interface {
    /// Is an interface satisfied?
    pub fn satisfied(
        &self,
        types: &[TypeID],
        decls: &DeclTable,
        errors: &mut Vec<TypeError>,
        loc: Loc,
    ) -> bool {
        let mut inst = Instance::new();
        for (v, t) in self.typevars.iter().zip(types) {
            inst.insert(typevar(v), *t);
        }

        // If any type parameter is still unresolved (type variable or anonymous),
        // defer the check — it will be verified when the generic function is
        // instantiated with concrete types.
        if types
            .iter()
            .any(|t| matches!(&**t, Type::Var(_) | Type::Anon(_)))
        {
            return true;
        }

        let mut satisfied = true;

        // Find functions among decls that have the same type.
        for func in &self.funcs {
            let d = decls.find(func.name);

            // Do we want to unify instead?
            let found = d.iter().any(|d| d.ty() == func.ty().subst(&inst));

            if !found {
                satisfied = false;
                errors.push(TypeError {
                    location: loc,
                    message: format!(
                        "function {} for interface {} is required",
                        func.name, self.name
                    ),
                });
            }
        }

        satisfied
    }

    /// Replaces any named types with type variables.
    pub fn subst_typevars(&mut self) {
        let mut inst = Instance::new();

        for tv in &self.typevars {
            inst.insert(mk_type(Type::Name(*tv, vec![])), mk_type(Type::Var(*tv)));
        }

        for func in &mut self.funcs {
            for param in &mut func.params {
                if let Some(ty) = &mut param.ty {
                    *ty = ty.subst(&inst)
                }
            }

            func.ret = func.ret.subst(&inst);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_mk_type() {
        let v0 = mk_type(Type::Void);
        let v1 = mk_type(Type::Void);
        assert_eq!(v0, v1);

        let i0 = mk_type(Type::Int8);
        assert_ne!(v0, i0);
    }

    /// a0 -> a1 -> a2 -> a3 -> i8
    fn chain() -> Instance {
        let mut inst = Instance::new();
        for i in 0..3 {
            inst.insert(anon(i), anon(i + 1));
        }
        inst.insert(anon(3), mk_type(Type::Int8));
        inst
    }

    #[test]
    fn test_unify_compresses_paths() {
        let int8 = mk_type(Type::Int8);
        let mut inst = chain();
        assert!(unify(anon(0), int8, &mut inst));
        for i in 0..4 {
            assert_eq!(inst[&anon(i)], int8);
        }
    }

    #[test]
    fn test_unify_succeeds_does_not_compress() {
        let mut inst = chain();
        assert!(unify_succeeds(anon(0), mk_type(Type::Int8), &mut inst));
        assert!(!unify_succeeds(anon(0), mk_type(Type::Void), &mut inst));
        assert!(unify_succeeds(anon(0), anon(9), &mut inst));
        assert_eq!(inst, chain());
    }

    #[test]
    fn test_unify() {
        let vd = mk_type(Type::Void);
        let int8 = mk_type(Type::Int8);
        let mut inst = Instance::new();
        assert!(unify(vd, vd, &mut inst));
        assert!(!unify(vd, int8, &mut inst));
        assert!(vd.solved());

        let var = anon(0);
        assert!(unify(var, int8, &mut inst));
        assert!(!var.solved());

        let var2 = anon(1);
        assert!(unify(var, var2, &mut inst));

        {
            let mut inst = Instance::new();
            assert!(unify(
                mk_type(Type::Slice(var)),
                mk_type(Type::Slice(var2)),
                &mut inst
            ));
        }

        {
            let mut inst = Instance::new();
            let b = mk_type(Type::Bool);
            let tup = mk_type(Type::Tuple(vec![b]));
            assert!(unify(var, func(tup, vd), &mut inst));
        }
    }

    #[test]
    fn test_unify_succeeds_leaves_instance_unchanged() {
        let int8 = mk_type(Type::Int8);
        let b = mk_type(Type::Bool);
        let (a0, a1, a2) = (anon(0), anon(1), anon(2));

        let mut inst = Instance::new();
        assert!(unify(a0, int8, &mut inst));
        // An identity mapping, which a trial binding overwrites.
        inst.insert(a2, a2);
        let before = inst.clone();

        // Succeeds, binding a1 and a2 along the way.
        let lhs = tuple(vec![a0, a1, a2]);
        assert!(unify_succeeds(lhs, tuple(vec![int8, b, b]), &mut inst));
        assert_eq!(inst, before);

        // Fails after binding a1.
        assert!(!unify_succeeds(lhs, tuple(vec![a1, b, b]), &mut inst));
        assert!(!unify_succeeds(tuple(vec![a1, a0]), tuple(vec![b, b]), &mut inst));
        assert_eq!(inst, before);
    }

    #[test]
    fn test_unify_occurs_check() {
        let vd = mk_type(Type::Void);
        let (a, b) = (anon(0), anon(1));
        let slice = |t| mk_type(Type::Slice(t));

        for ty in [
            func(tuple(vec![a]), vd),
            func(vd, a),
            tuple(vec![vd, a]),
            slice(a),
            mk_type(Type::Array(a, ArraySize::Known(2))),
            mk_type(Type::Name(Name::new("S".into()), vec![a])),
            mk_type(Type::Reference(slice(a))),
        ] {
            let mut inst = Instance::new();
            assert!(!unify(a, ty, &mut inst));
            assert!(!unify(ty, a, &mut inst));
            assert!(!unify_with_vars(a, ty, &mut inst));
            assert!(!unify_succeeds(a, ty, &mut inst));
            assert!(inst.is_empty());
        }

        // Through an existing binding.
        let mut inst = Instance::new();
        assert!(unify(b, slice(a), &mut inst));
        assert!(!unify(a, slice(b), &mut inst));
        assert_eq!(b.subst(&inst), slice(a));

        let mut inst = Instance::new();
        assert!(!unify(a, mk_type(Type::Reference(a)), &mut inst));
    }

    #[test]
    fn test_unify_strips_references_from_arguments() {
        let vd = mk_type(Type::Void);
        let i32_ty = mk_type(Type::Int32);
        let (a, t) = (anon(0), anon(1));
        let reference = |t| mk_type(Type::Reference(t));
        let fun = |params| func(tuple(params), vd);

        // An unknown passed by reference is not itself a reference.
        for (x, y) in [(reference(i32_ty), a), (a, reference(i32_ty))] {
            let mut inst = Instance::new();
            assert!(unify(fun(vec![x]), fun(vec![y]), &mut inst));
            assert_eq!(a.subst(&inst), i32_ty);
        }

        // `f(x, x)` for `f<T>(a: &T, b: T)`.
        let mut inst = Instance::new();
        let callee = fun(vec![reference(t), t]);
        assert!(unify(callee, fun(vec![a, a]), &mut inst));
        assert_eq!(a.subst(&inst), t.subst(&inst));

        // An untyped lambda passed as a `(&i32) -> void` callback takes a
        // reference.
        let mut inst = Instance::new();
        let callee = fun(vec![fun(vec![reference(i32_ty)])]);
        assert!(unify(callee, fun(vec![fun(vec![a])]), &mut inst));
        assert_eq!(a.subst(&inst), reference(i32_ty));

        // A by-value function isn't a `(&i32) -> void` callback, nor the other
        // way around, but a value can be passed to either.
        let (by_ref, by_value) = (fun(vec![reference(i32_ty)]), fun(vec![i32_ty]));
        let mut inst = Instance::new();
        assert!(!unify(fun(vec![by_ref]), fun(vec![by_value]), &mut inst));
        assert!(!unify(fun(vec![by_value]), fun(vec![by_ref]), &mut inst));
        assert!(!unify_values(by_ref, by_value, &mut inst));
        assert!(unify(by_ref, by_value, &mut inst));
    }

    #[test]
    fn test_typevars() {
        let vd = mk_type(Type::Void);
        vd.typevars(&mut |_name| ());

        let v = typevar("T");
        v.typevars(&mut |name| assert_eq!(name, Name::new("T".into())));
    }

    #[test]
    fn test_fresh() {
        let t = mk_type(Type::Name(Name::new("MyType".into()), vec![typevar("T")]));

        let mut i = 0usize;
        let tt = t.fresh(&mut i);

        if let Type::Name(name, params) = &*tt {
            assert_eq!(*name, Name::new("MyType".into()));
            assert_eq!(params[0], anon(0));
        } else {
            assert!(false);
        }
    }

    #[test]
    fn test_subst_typevar() {
        let t = mk_type(Type::Name(Name::new("TestType".into()), vec![]));

        let tt = typevar("TestType");

        let mut inst = Instance::new();
        inst.insert(t, tt);

        let tt2 = t.subst(&inst);

        assert_eq!(tt, tt2);
    }

    #[test]
    fn test_pretty_print_primitives() {
        assert_eq!(mk_type(Type::Void).pretty_print(), "void");
        assert_eq!(mk_type(Type::Bool).pretty_print(), "bool");
        assert_eq!(mk_type(Type::Int8).pretty_print(), "i8");
        assert_eq!(mk_type(Type::UInt8).pretty_print(), "u8");
        assert_eq!(mk_type(Type::Int32).pretty_print(), "i32");
        assert_eq!(mk_type(Type::UInt32).pretty_print(), "u32");
        assert_eq!(mk_type(Type::Float32).pretty_print(), "f32");
        assert_eq!(mk_type(Type::Float64).pretty_print(), "f64");
    }

    #[test]
    fn test_pretty_print_array() {
        let arr_ty = mk_type(Type::Array(mk_type(Type::Int32), ArraySize::Known(10)));
        assert_eq!(arr_ty.pretty_print(), "[i32; 10]");

        let nested = mk_type(Type::Array(
            mk_type(Type::Array(mk_type(Type::Float32), ArraySize::Known(5))),
            ArraySize::Known(3),
        ));
        assert_eq!(nested.pretty_print(), "[[f32; 5]; 3]");
    }

    #[test]
    fn test_pretty_print_func() {
        let func_ty = mk_type(Type::Func(mk_type(Type::Int32), mk_type(Type::Bool)));
        assert_eq!(func_ty.pretty_print(), "i32 → bool");

        let higher_order = mk_type(Type::Func(func_ty, mk_type(Type::Float32)));
        assert_eq!(higher_order.pretty_print(), "i32 → bool → f32");
    }

    #[test]
    fn test_pretty_print_tuple() {
        let tuple_ty = mk_type(Type::Tuple(vec![
            mk_type(Type::Int32),
            mk_type(Type::Float32),
            mk_type(Type::Bool),
        ]));
        assert_eq!(tuple_ty.pretty_print(), "(i32, f32, bool)");

        let empty_tuple = mk_type(Type::Tuple(vec![]));
        assert_eq!(empty_tuple.pretty_print(), "()");
    }

    #[test]
    fn test_pretty_print_named_type() {
        let named_ty = mk_type(Type::Name(Name::str("Point"), vec![]));
        assert_eq!(named_ty.pretty_print(), "Point");

        let generic_ty = mk_type(Type::Name(Name::str("Vec"), vec![mk_type(Type::Int32)]));
        assert_eq!(generic_ty.pretty_print(), "Vec<i32>");

        let multi_param = mk_type(Type::Name(
            Name::str("Map"),
            vec![mk_type(Type::Int32), mk_type(Type::Float32)],
        ));
        assert_eq!(multi_param.pretty_print(), "Map<i32, f32>");
    }

    #[test]
    fn test_pretty_print_type_var() {
        let var_ty = mk_type(Type::Var(Name::str("T")));
        assert_eq!(var_ty.pretty_print(), "T");

        let anon_ty = mk_type(Type::Anon(42));
        assert_eq!(anon_ty.pretty_print(), "?42");
    }

    #[test]
    fn size_vars_are_instantiated_per_use() {
        let i32_ty = mk_type(Type::Int32);
        let n = ArraySize::Var(Name::str("N"));
        let arr_n = mk_type(Type::Array(i32_ty, n.clone()));
        let arr = |k| mk_type(Type::Array(i32_ty, ArraySize::Known(k)));

        // f<N>(a: [i32; N], b: [i32; N]) -> [i32; N]
        let sig = func(tuple(vec![arr_n, arr_n]), arr_n);
        let mut index = 0;
        let fresh = sig.fresh(&mut index);
        let Type::Func(dom, rng) = &*fresh else { panic!() };
        // One unknown for N, shared by every use of it.
        assert!(matches!(&**rng, Type::Array(_, ArraySize::Anon(_))));
        assert_eq!(*dom, tuple(vec![*rng, *rng]));

        // Two different sizes can't both be N.
        let mut inst = Instance::new();
        assert!(!unify_succeeds(*dom, tuple(vec![arr(2), arr(3)]), &mut inst));
        assert!(inst.is_empty(), "unify_succeeds must undo size bindings");

        // Matching sizes bind N, and the result takes that size.
        assert!(unify(*dom, tuple(vec![arr(2), arr(2)]), &mut inst));
        assert_eq!(rng.subst(&inst), arr(2));

        // In its own function, N is rigid: it only matches itself.
        let mut inst = Instance::new();
        assert!(unify(arr_n, arr_n, &mut inst));
        assert!(!unify(arr_n, arr(2), &mut inst));
        let m = mk_type(Type::Array(i32_ty, ArraySize::Var(Name::str("M"))));
        assert!(!unify(arr_n, m, &mut inst));
    }
}
