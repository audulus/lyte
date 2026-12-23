use crate::interval::{enclose, IndexInterval};
use std::collections::{BTreeSet, HashMap, HashSet};
use crate::*;

/// Lanes in an `f32x4`. A lane index has to be provably in `0..4` for the same
/// reason an array index has to be in range: no backend checks it at runtime.
const F32X4_LANES: i64 = 4;

/// Walk a parameter type and the corresponding caller-argument type in
/// parallel, recording bindings of `ArraySize::Var(name)` to the concrete
/// `Known(k)` value found in the argument.
///
/// This lets the call-site prover evaluate require clauses that reference
/// size variables (e.g., `idx < N`) or `[T; N].len`, since N is determined
/// by the actual array size passed in.
fn collect_size_subst(param_ty: TypeID, arg_ty: TypeID, out: &mut Vec<(Name, i64)>) {
    match (&*param_ty, &*arg_ty) {
        (Type::Array(p_elem, ArraySize::Var(n)), Type::Array(a_elem, ArraySize::Known(k))) => {
            if !out.iter().any(|(name, _)| name == n) {
                out.push((*n, *k as i64));
            }
            collect_size_subst(*p_elem, *a_elem, out);
        }
        (Type::Array(p_elem, _), Type::Array(a_elem, _)) => {
            collect_size_subst(*p_elem, *a_elem, out);
        }
        (Type::Tuple(ps), Type::Tuple(as_)) if ps.len() == as_.len() => {
            for (p, a) in ps.iter().zip(as_) {
                collect_size_subst(*p, *a, out);
            }
        }
        _ => {}
    }
}

/// The arguments of the call `callee(args)` that may be passed by reference,
/// and so assigned by the callee. A `&T` parameter takes its argument by
/// reference without any marker at the call site, so unless the callee's
/// type shows a parameter isn't a reference, assume it is.
fn ref_args(callee: ExprID, args: &[ExprID], decl: &FuncDecl) -> Vec<ExprID> {
    let param_tys = match decl.types.get(callee).map(|t| &**t) {
        Some(Type::Func(dom, _)) => match &**dom {
            Type::Tuple(tys) => Some(tys.clone()),
            _ => Some(vec![*dom]),
        },
        _ => None,
    };
    args.iter()
        .enumerate()
        .filter(|(i, _)| {
            let by_value = param_tys
                .as_ref()
                .and_then(|tys| tys.get(*i))
                .is_some_and(|ty| ty.solved() && !matches!(**ty, Type::Reference(_)));
            !by_value
        })
        .map(|(_, arg)| *arg)
        .collect()
}

/// Whether evaluating `expr` always ends in a `break`, `continue` or
/// `return`, so control never reaches the code after it.
fn diverges(expr: ExprID, arena: &ExprArena) -> bool {
    match &arena[expr] {
        Expr::Break | Expr::Continue | Expr::Return(_) => true,
        Expr::Block(exprs) => exprs.iter().any(|e| diverges(*e, arena)),
        Expr::If(_, t, Some(e)) => diverges(*t, arena) && diverges(*e, arena),
        _ => false,
    }
}

/// The variable at the root of a `a.b.c` place expression.
fn root_name(id: ExprID, arena: &ExprArena) -> Option<Name> {
    match &arena[id] {
        Expr::Id(name) => Some(*name),
        Expr::Field(base, _) => root_name(*base, arena),
        _ => None,
    }
}

/// The values an integer type can hold, or `None` for any other type.
fn int_type_bounds(ty: &Type) -> Option<(i64, i64)> {
    match ty {
        Type::Int8 => Some((i8::MIN.into(), i8::MAX.into())),
        Type::UInt8 => Some((u8::MIN.into(), u8::MAX.into())),
        Type::Int32 => Some((i32::MIN.into(), i32::MAX.into())),
        Type::UInt32 => Some((u32::MIN.into(), u32::MAX.into())),
        _ => None,
    }
}

/// The globals `SafetyChecker::infer_global_invariants` finds invariants
/// for, with the range of each one's type: the integer globals the host
/// doesn't write (see `Decl::Global::host_written`).
///
/// Leaves out a global that's ever passed to a reference parameter, since
/// the callee writes it under another name, and one assigned in a function
/// with size variables, which is only checked once monomorphization has
/// specialized it.
pub(crate) fn trackable_globals(decls: &DeclTable) -> Vec<(Name, (i64, i64))> {
    let mut excluded: HashSet<Name> = HashSet::new();
    for d in &decls.decls {
        let (Decl::Func(f) | Decl::Macro(f)) = d else { continue };
        for e in &f.arena.exprs {
            match e {
                Expr::Call(callee, args) => {
                    for place in ref_args(*callee, args, f) {
                        excluded.extend(root_name(place, &f.arena));
                    }
                }
                Expr::Binop(Binop::Assign, lhs, _) if !f.size_vars.is_empty() => {
                    excluded.extend(root_name(*lhs, &f.arena));
                }
                _ => {}
            }
        }
    }
    let mut tracked: Vec<(Name, (i64, i64))> = decls
        .decls
        .iter()
        .filter_map(|d| match d {
            Decl::Global {
                name,
                typevars,
                ty,
                host_written: false,
                ..
            } if typevars.is_empty() && !excluded.contains(name) => {
                Some((*name, int_type_bounds(ty)?))
            }
            _ => None,
        })
        .collect();
    tracked.sort();
    tracked.dedup_by_key(|(name, _)| *name);
    tracked
}

/// Whether `f`'s body assigns one of `globals` itself (a local that
/// shadows it doesn't count), directly or through a reference argument.
pub(crate) fn writes_global(f: &FuncDecl, globals: &HashSet<Name>) -> bool {
    let Some(body) = f.body else { return false };
    let no_function = |_: &Name| false;
    let mut walk = SummaryWalk {
        arena: &f.arena,
        func: f,
        scope: f.params.iter().map(|p| p.name).collect(),
        global_names: globals,
        is_function: &no_function,
        assigned: BTreeSet::new(),
        mentioned: BTreeSet::new(),
        calls: BTreeSet::new(),
        unbounded: false,
    };
    walk.walk(body);
    !walk.assigned.is_empty()
}

/// What a call to each function can assign: for every function name, the
/// globals some function of that name (any overload) can assign, directly,
/// through a reference argument, or by calling other functions by name.
/// `None` when that can't be bounded: the function is extern, or somewhere it
/// calls through a function value (a parameter, local, global or field) or a
/// function that is itself unbounded. A call to such a function is assumed
/// to assign every global some function assigns.
///
/// A name with no entry is a builtin and assigns nothing but its reference
/// arguments.
///
/// Also returns the globals some function in the program can assign, the
/// fallback for a call that can't be bounded.
///
/// And, in the same form, the globals a call to each function can name, read
/// or assigned (see `CallSummaries::mentions`).
fn call_summaries(decls: &DeclTable) -> CallSummaries {
    let global_names: HashSet<Name> = decls
        .decls
        .iter()
        .filter_map(|d| match d {
            Decl::Global { name, .. } => Some(*name),
            _ => None,
        })
        .collect();
    let mut all_assigned: BTreeSet<Name> = BTreeSet::new();
    let is_function = |n: &Name| {
        decls.find(*n).iter().any(|d| {
            matches!(d, Decl::Func(f) | Decl::Macro(f) if f.body.is_some() || f.is_extern)
        })
    };

    // Each name's direct assignments and mentions, and the functions it calls
    // by name.
    let mut direct: HashMap<Name, Option<BTreeSet<Name>>> = HashMap::new();
    let mut direct_mentions: HashMap<Name, Option<BTreeSet<Name>>> = HashMap::new();
    let mut callees: HashMap<Name, BTreeSet<Name>> = HashMap::new();
    for d in &decls.decls {
        let (Decl::Func(f) | Decl::Macro(f)) = d else { continue };
        if f.body.is_none() && !f.is_extern {
            continue;
        }
        let entry = direct.entry(f.name).or_insert_with(|| Some(BTreeSet::new()));
        let mentions = direct_mentions.entry(f.name).or_insert_with(|| Some(BTreeSet::new()));
        // An extern is C code: assume the worst.
        if f.is_extern {
            *entry = None;
            *mentions = None;
            continue;
        }

        let mut walk = SummaryWalk {
            arena: &f.arena,
            func: f,
            scope: f.params.iter().map(|p| p.name).collect(),
            global_names: &global_names,
            is_function: &is_function,
            assigned: BTreeSet::new(),
            mentioned: BTreeSet::new(),
            calls: BTreeSet::new(),
            unbounded: false,
        };
        if let Some(body) = f.body {
            walk.walk(body);
        }
        let (assigned, mentioned, unbounded) = (walk.assigned, walk.mentioned, walk.unbounded);
        all_assigned.extend(assigned.iter().copied());
        callees.entry(f.name).or_default().extend(walk.calls);
        match entry {
            Some(set) if !unbounded => set.extend(assigned),
            _ => *entry = None,
        }
        let mentions = direct_mentions.get_mut(&f.name).unwrap();
        match mentions {
            Some(set) if !unbounded => set.extend(mentioned),
            _ => *mentions = None,
        }
    }

    CallSummaries {
        globals: all_assigned.into_iter().collect(),
        assigns: close_over_calls(direct, &callees),
        mentions: close_over_calls(direct_mentions, &callees),
    }
}

/// The functions that, counting everything they call, name no global and
/// make no call that can't be bounded (extern, macro, or through a function
/// value). Only such a function's reference and slice parameters can be
/// marked `noalias` by a backend: the checker keeps two borrowed arguments of
/// one call apart, but a borrowed argument can be a global, or a variable a
/// called closure captures, that the callee then reaches some other way
/// (#177).
///
/// Lambdas aren't declarations, so they never appear: their bodies reach
/// captured variables through the closure.
pub(crate) fn global_free_functions(decls: &DeclTable) -> HashSet<Name> {
    call_summaries(decls)
        .mentions
        .into_iter()
        .filter_map(|(name, set)| set.filter(|s| s.is_empty()).map(|_| name))
        .collect()
}

/// What `call_summaries` finds.
struct CallSummaries {
    /// The globals some function in the program can assign.
    globals: Vec<Name>,
    /// What a call to each function can assign.
    assigns: HashMap<Name, Option<BTreeSet<Name>>>,
    /// The globals a call to each function can name, read or assigned,
    /// directly or in what it calls. `None` where that can't be bounded.
    mentions: HashMap<Name, Option<BTreeSet<Name>>>,
}

/// Each function's set in `direct` (what its body does itself), plus those of
/// every function it calls by name (`callees`), transitively. `None` stays
/// `None` and spreads to callers.
fn close_over_calls(
    direct: HashMap<Name, Option<BTreeSet<Name>>>,
    callees: &HashMap<Name, BTreeSet<Name>>,
) -> HashMap<Name, Option<BTreeSet<Name>>> {
    // Add what the callees can assign, with a worklist over the reverse call
    // edges: a function is revisited only when a callee's summary grew. Sets
    // only grow, and only up to `None`, so this terminates (recursion
    // included), and a call chain is walked once rather than once per link.
    let mut summaries = direct;
    let mut callers: HashMap<Name, Vec<Name>> = HashMap::new();
    for (caller, calls) in callees {
        for c in calls {
            callers.entry(*c).or_default().push(*caller);
        }
    }
    let mut queue: Vec<Name> = summaries.keys().copied().collect();
    let mut queued: HashSet<Name> = queue.iter().copied().collect();
    while let Some(name) = queue.pop() {
        queued.remove(&name);
        let Some(calls) = callees.get(&name) else { continue };
        let mut extra = BTreeSet::new();
        let mut unbounded = false;
        for c in calls {
            match summaries.get(c) {
                Some(Some(set)) => extra.extend(set.iter().copied()),
                Some(None) => unbounded = true,
                None => {}
            }
        }
        let entry = summaries.get_mut(&name).unwrap();
        let Some(set) = entry else { continue };
        let changed = if unbounded {
            *entry = None;
            true
        } else {
            let before = set.len();
            set.extend(extra);
            set.len() != before
        };
        if changed {
            for caller in callers.get(&name).into_iter().flatten() {
                if queued.insert(*caller) {
                    queue.push(*caller);
                }
            }
        }
    }
    summaries
}

/// Walks one function body for `call_summaries`, tracking which names are
/// bound locally at each point so an assignment to a local that shadows a
/// global isn't counted, and a call through a local is known to go through
/// a function value.
struct SummaryWalk<'a, F: Fn(&Name) -> bool> {
    arena: &'a ExprArena,
    func: &'a FuncDecl,
    /// Names bound at this point: parameters, then `let`/`var`s of enclosing
    /// blocks, `for` variables and lambda parameters.
    scope: Vec<Name>,
    global_names: &'a HashSet<Name>,
    is_function: &'a F,
    assigned: BTreeSet<Name>,
    /// Every global the body names, read or assigned.
    mentioned: BTreeSet<Name>,
    calls: BTreeSet<Name>,
    unbounded: bool,
}

impl<F: Fn(&Name) -> bool> SummaryWalk<'_, F> {
    fn record_place(&mut self, place: ExprID) {
        if let Some(name) = root_name(place, self.arena) {
            if !self.scope.contains(&name) && self.global_names.contains(&name) {
                self.assigned.insert(name);
            }
        }
    }

    fn walk(&mut self, expr: ExprID) {
        let arena = self.arena;
        match &arena[expr] {
            Expr::Block(exprs) => {
                let n = self.scope.len();
                for e in exprs {
                    self.walk(*e);
                    // A binding is visible to the statements after it.
                    if let Expr::Let(name, _, _) | Expr::Var(name, _, _) = &arena[*e] {
                        self.scope.push(*name);
                    }
                }
                self.scope.truncate(n);
                return;
            }
            Expr::For { var, start, end, body } => {
                self.walk(*start);
                self.walk(*end);
                self.scope.push(*var);
                self.walk(*body);
                self.scope.pop();
                return;
            }
            Expr::Lambda { params, body } => {
                let n = self.scope.len();
                self.scope.extend(params.iter().map(|p| p.name));
                self.walk(*body);
                self.scope.truncate(n);
                return;
            }
            Expr::Id(n) if !self.scope.contains(n) && self.global_names.contains(n) => {
                self.mentioned.insert(*n);
            }
            Expr::Binop(Binop::Assign, lhs, _) => self.record_place(*lhs),
            Expr::Call(callee, args) => {
                match &arena[*callee] {
                    Expr::Id(n) if !self.scope.contains(n) && !self.global_names.contains(n) => {
                        // Otherwise a builtin, which assigns only its
                        // reference arguments.
                        if (self.is_function)(n) {
                            self.calls.insert(*n);
                        }
                    }
                    // A lambda literal called in place: its body is walked
                    // here, so its assignments are already counted.
                    Expr::Lambda { .. } => {}
                    // A call through a function value can run anything.
                    _ => self.unbounded = true,
                }
                for place in ref_args(*callee, args, self.func) {
                    self.record_place(place);
                }
            }
            Expr::Macro(..) => self.unbounded = true,
            _ => {}
        }
        for child in arena[expr].subexprs() {
            self.walk(child);
        }
    }
}

/// The range of the integer type of arithmetic expression `expr` with
/// operand `operand` (whose type the backends use to pick the instruction).
/// `None` unless both have the same integer type: floats, generics and
/// overloaded operators get no interval.
fn arith_bounds(expr: ExprID, operand: ExprID, decl: &FuncDecl) -> Option<(i64, i64)> {
    let result_ty = decl.types.get(expr)?;
    let operand_ty = decl.types.get(operand)?;
    if **result_ty != **operand_ty {
        return None;
    }
    int_type_bounds(result_ty)
}

/// Extract a trackable name from an expression for constraint tracking.
/// Returns the variable name for `Expr::Id(name)`, or a synthetic compound
/// name for `Expr::Field(base, field)` (e.g., `h.index` becomes a single
/// interned name). This lets the safety checker track bounds on struct fields.
fn expr_constraint_name(id: ExprID, arena: &ExprArena) -> Option<Name> {
    match &arena[id] {
        Expr::Id(name) => Some(*name),
        Expr::Field(base, field) => {
            let base_name = expr_constraint_name(*base, arena)?;
            // Intern a compound name "base.field" so it works as a constraint key.
            Some(Name::new(format!("{}.{}", *base_name, **field).into()))
        }
        _ => None,
    }
}

/// The variable at the root of a place expression, through fields and
/// indexing: `a` for `a[i].x`.
fn place_root(id: ExprID, arena: &ExprArena) -> Option<Name> {
    match &arena[id] {
        Expr::Id(name) => Some(*name),
        Expr::Field(base, _) | Expr::ArrayIndex(base, _) => place_root(*base, arena),
        _ => None,
    }
}

/// The fixed-size array type of an expression, ignoring any coercion applied
/// to it as a call argument.
///
/// The checker records one type per expression, and passing a `[T; N]` to a
/// `[T]` parameter can leave that recorded type as a slice — `unify` relates
/// the two by element type alone, so the length is not part of the match.
/// The base of an index or field expression is never itself the argument, so
/// walking down from it recovers the array type the coercion hid.
fn array_type(expr: ExprID, decl: &FuncDecl, decls: &DeclTable) -> Option<TypeID> {
    if expr < decl.types.len() {
        let ty = decl.types[expr];
        if let Type::Array(_, ArraySize::Known(_)) = *ty {
            return Some(ty);
        }
    }
    match &decl.arena[expr] {
        // An element of `[[T; N]; M]` is a `[T; N]`; anything else has no
        // length to recover.
        Expr::ArrayIndex(base, _) => match &*array_type(*base, decl, decls)? {
            Type::Array(elem, _) if matches!(**elem, Type::Array(_, ArraySize::Known(_))) => {
                Some(*elem)
            }
            _ => None,
        },
        Expr::Field(base, field) => {
            let base_ty = if *base < decl.types.len() {
                decl.types[*base]
            } else {
                return None;
            };
            let Type::Name(struct_name, _) = &*base_ty else {
                return None;
            };
            for d in decls.find(*struct_name) {
                if let Decl::Struct(sd) = d {
                    if let Some(f) = sd.find_field(field) {
                        return Some(f.ty);
                    }
                }
            }
            None
        }
        _ => None,
    }
}

/// Static length of an array-typed expression, when it has one.
fn static_len(expr: ExprID, decl: &FuncDecl, decls: &DeclTable) -> Option<i64> {
    match &*array_type(expr, decl, decls)? {
        Type::Array(_, ArraySize::Known(n)) => Some(*n as i64),
        _ => None,
    }
}

#[derive(Clone)]
pub struct SafetyError {
    pub location: Loc,
    pub message: String,
    /// What the checker knew at the error about the values involved, such
    /// as `i ∈ [0, 100]` or `a.len = 5`, for the `known:` line under it.
    pub known: Vec<String>,
    /// An array or slice index that wasn't proven in bounds. With dynamic
    /// checks (`Compiler::dynamic_checks`) that's a hint, not an error: the
    /// index gets a runtime check instead.
    pub bounds: bool,
    /// An integer divisor that wasn't proven non-zero. With dynamic checks
    /// that's a hint, not an error: the division gets a runtime check.
    pub divisor: bool,
    /// For a `require` clause that couldn't be proved at a call, the call
    /// (see `RequireOf`). With dynamic checks that's a hint, not an error:
    /// the function checks the clause when it's entered instead.
    pub require_of: Option<RequireOf>,
}

/// A call at which a `require` clause couldn't be proved.
#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub struct RequireOf {
    /// The function called.
    pub callee: Name,
    /// The clause: an expression in the callee's arena.
    pub clause: ExprID,
    /// The function the call is in (for a call in a lambda, the function
    /// the lambda is in).
    pub caller: Name,
}

impl SafetyError {
    /// Print the error with its source line, and the `known:` line.
    pub fn print(&self) {
        print_error_with_context(self.location, &self.message);
        if let Some(line) = self.known_line() {
            println!("{line}");
        }
    }

    /// The `known:` line printed under the error, if there are any facts.
    pub fn known_line(&self) -> Option<String> {
        (!self.known.is_empty()).then(|| format!("   known: {}", self.known.join("; ")))
    }
}

/// `label` lying in `iv`, with an unbounded side as `-∞` or `∞`. `ty` is
/// the value's type: a bound at or past the range of an integer type is as
/// good as none.
fn interval_fact(label: &str, iv: IndexInterval, ty: Option<TypeID>) -> String {
    let (lo, hi) = ty
        .and_then(|ty| int_type_bounds(&ty))
        .unwrap_or((i64::MIN, i64::MAX));
    let lo_open = iv.min <= lo;
    let hi_open = iv.max >= hi;
    let bound = |b: i64| {
        if b <= lo {
            "-∞".to_string()
        } else if b >= hi {
            "∞".to_string()
        } else {
            b.to_string()
        }
    };
    if lo_open && hi_open {
        format!("{label}: no bounds known")
    } else if iv.min == iv.max {
        format!("{label} = {}", iv.min)
    } else {
        format!("{label} ∈ [{}, {}]", bound(iv.min), bound(iv.max))
    }
}

/// The names (`x`, `x.field`) of the values an expression reads, in order,
/// leaving out the arrays it indexes and the functions it calls, and without
/// looking into lambdas.
fn collect_names(id: ExprID, arena: &ExprArena, out: &mut Vec<(Name, ExprID)>) {
    if let Some(name) = expr_constraint_name(id, arena) {
        if !out.iter().any(|(n, _)| *n == name) {
            out.push((name, id));
        }
        return;
    }
    match &arena[id] {
        Expr::Lambda { .. } => (),
        Expr::ArrayIndex(_, index) => collect_names(*index, arena, out),
        Expr::Call(_, args) => {
            for arg in args {
                collect_names(*arg, arena, out);
            }
        }
        e => {
            for sub in e.subexprs() {
                collect_names(sub, arena, out);
            }
        }
    }
}

/// What the constraints recorded for one name say together: the greatest
/// lower bound, the least upper bound, and whether any of them says the
/// value is non-zero.
#[derive(Clone, Copy, Debug)]
struct NameFacts {
    min: Option<i64>,
    max: Option<i64>,
    non_zero: bool,
    /// The upper bound of the first constraint recorded for the name, before
    /// any later ones narrowed it. `i < n` reads only this one (see
    /// `Constraints::first_max`).
    first_max: Option<i64>,
}

impl NameFacts {
    fn contradictory(&self) -> bool {
        self.min.unwrap_or(i64::MIN) > self.max.unwrap_or(i64::MAX)
    }
}

/// The constraints on variable values, indexed by name so that looking up or
/// dropping one variable's facts doesn't scan every other variable's.
///
/// Every reader combines all the constraints recorded for a name (except
/// `first_max`), so one combined entry per name is all that needs keeping.
/// Nothing iterates over `by_name`, so its order can't show in the output.
#[derive(Clone, Debug, Default)]
struct Constraints {
    by_name: std::collections::HashMap<Name, NameFacts>,
    /// For each name with fields in `by_name`, the compound names of those
    /// fields, at any depth: `h.index` and `h.index.x` for `h`, and
    /// `h.index.x` for `h.index`. Shared, since the whole set is cloned at
    /// every branch and only a few of these change in between.
    fields: std::collections::HashMap<Name, std::sync::Arc<Vec<Name>>>,
    /// How many entries of `by_name` are contradictory.
    contradictory: usize,
}

impl Constraints {
    /// Replace the entry for `name` with `f` of it, keeping `contradictory`
    /// up to date.
    fn update(&mut self, name: Name, f: impl FnOnce(Option<NameFacts>) -> Option<NameFacts>) {
        let old = self.by_name.get(&name).copied();
        let new = f(old);
        self.contradictory -= old.map_or(0, |c| c.contradictory() as usize);
        self.contradictory += new.map_or(0, |c| c.contradictory() as usize);
        match new {
            Some(c) => {
                if self.by_name.insert(name, c).is_none() {
                    for base in Self::bases(name) {
                        std::sync::Arc::make_mut(self.fields.entry(base).or_default()).push(name);
                    }
                }
            }
            None => {
                if self.by_name.remove(&name).is_some() {
                    for base in Self::bases(name) {
                        let fields = self.fields.get_mut(&base).unwrap();
                        if fields.len() == 1 {
                            self.fields.remove(&base);
                        } else {
                            std::sync::Arc::make_mut(fields).retain(|f| *f != name);
                        }
                    }
                }
            }
        }
    }

    /// Record that `name` lies within `min ..= max`.
    fn add(&mut self, name: Name, min: Option<i64>, max: Option<i64>) {
        self.update(name, |old| {
            Some(match old {
                None => NameFacts {
                    min,
                    max,
                    non_zero: false,
                    first_max: max,
                },
                Some(c) => NameFacts {
                    min: match (c.min, min) {
                        (Some(a), Some(b)) => Some(a.max(b)),
                        (a, b) => a.or(b),
                    },
                    max: match (c.max, max) {
                        (Some(a), Some(b)) => Some(a.min(b)),
                        (a, b) => a.or(b),
                    },
                    ..c
                },
            })
        });
    }

    /// Record that `name` is non-zero.
    fn add_non_zero(&mut self, name: Name) {
        self.update(name, |old| {
            Some(match old {
                None => NameFacts {
                    min: None,
                    max: None,
                    non_zero: true,
                    first_max: None,
                },
                Some(c) => NameFacts { non_zero: true, ..c },
            })
        });
    }

    /// Drop the facts about `name`.
    fn remove(&mut self, name: Name) {
        if self.by_name.contains_key(&name) {
            self.update(name, |_| None);
        }
    }

    /// The names that `name` is a field of: `h` and `h.index` for
    /// `h.index.x`.
    fn bases(name: Name) -> impl Iterator<Item = Name> {
        name.match_indices('.')
            .map(move |(i, _)| Name::str(&name[..i]))
            .collect::<Vec<_>>()
            .into_iter()
    }

    /// Drop the facts about `name` and about its fields, at any depth
    /// (`h.index` for `h`).
    fn remove_with_fields(&mut self, name: Name) {
        self.remove(name);
        if let Some(fields) = self.fields.get(&name).cloned() {
            for k in fields.iter() {
                self.remove(*k);
            }
        }
    }

    fn get(&self, name: Name) -> Option<&NameFacts> {
        self.by_name.get(&name)
    }

    /// What the constraints say about `name`.
    fn interval_of(&self, name: Name) -> IndexInterval {
        let mut r = IndexInterval::default();
        if let Some(c) = self.get(name) {
            r.min = c.min.unwrap_or(i64::MIN);
            r.max = c.max.unwrap_or(i64::MAX);
            r.non_zero = c.non_zero;
        }
        r
    }

    /// The upper bound of the first constraint recorded for `name`, if it
    /// had one.
    fn first_max(&self, name: Name) -> Option<i64> {
        self.get(name).and_then(|c| c.first_max)
    }

    /// Whether the facts about some name contradict each other.
    fn any_contradictory(&self) -> bool {
        self.contradictory > 0
    }

    /// Whether the facts about some name for which `live` holds contradict
    /// each other. Only the answer depends on `by_name`, not its order.
    fn any_contradictory_where(&self, live: impl Fn(Name) -> bool) -> bool {
        self.any_contradictory()
            && self
                .by_name
                .iter()
                .any(|(name, facts)| facts.contradictory() && live(*name))
    }

    fn clear(&mut self) {
        self.by_name.clear();
        self.fields.clear();
        self.contradictory = 0;
    }
}

/// Whether `k` is one of `sorted` (sorted in `Name` order, which is string
/// order) or a field of one at any depth: `h.index` for `h`.
fn covered_by(sorted: &[Name], k: Name) -> bool {
    let s = k.as_str();
    s.match_indices('.')
        .map(|(i, _)| i)
        .chain(std::iter::once(s.len()))
        .any(|i| sorted.binary_search_by(|n| n.as_str().cmp(&s[..i])).is_ok())
}

/// Records that variable `index` has been proven < `array.len`.
#[derive(Clone, Debug)]
struct LenBound {
    pub index: Name,
    pub array: Name,
}

/// Records that `array.len >= min_len` (the array has at least `min_len` elements).
#[derive(Clone, Debug)]
struct MinLenBound {
    pub array: Name,
    pub min_len: i64,
}

/// Records that variable `lo` is proven < variable `hi`.
#[derive(Clone, Debug)]
struct VarBound {
    pub lo: Name,
    pub hi: Name,
}

/// Local variable declaration.
#[derive(Copy, Clone, Debug)]
struct Var {
    name: Name,
    ty: TypeID,
}

/// See `SafetyChecker::narrowing_state`.
struct NarrowingState {
    constraints: Constraints,
    len_bounds: Vec<LenBound>,
    leq_len_bounds: Vec<LenBound>,
    min_len_bounds: Vec<MinLenBound>,
    var_bounds: Vec<VarBound>,
}

/// Static safety checker using abstract interpretation.
///
/// `SafetyChecker` performs compile-time verification that operations which could
/// trap or cause undefined behavior at runtime are provably safe. Currently checks:
/// - **Array bounds**: array indices are within `[0, length)`
/// - **Division by zero**: integer divisors are provably non-zero
///
/// It uses interval arithmetic to track the possible range of integer values and propagates
/// constraints from conditionals (e.g., `if i < n`, `if b != 0`) to prove safety.
///
/// # How It Works
///
/// The checker maintains a set of constraints on variable values as it traverses the AST.
/// Constraints are derived from:
/// - **Conditionals**: `if i < 100` adds `i.max = 99`; `if b != 0` marks `b` as non-zero
/// - **Type information**: `u32` variables are known to be `>= 0`
/// - **Assignments**: `i = 5` updates the interval to `[5, 5]`
/// - **Arithmetic**: intervals are propagated through `+`, `-`, `*`, `/`, `%`
///   and negation. Integer arithmetic wraps to the type's width, so a result
///   that can leave the type's range widens to the whole range. `/` and `%`
///   truncate toward zero.
///
/// # Limitations
///
/// - Constraints from while loop conditions don't persist after mutation
/// - Complex expressions may result in unconstrained intervals
/// - A lambda body is checked with its parameters unconstrained, the same way
///   a function body is, unless the lambda is called directly (`(|i| ..)(5)`),
///   in which case the argument intervals are used. A lambda stored in a
///   variable and called later must therefore guard its own parameters.
/// - Captured variables keep their definition-site constraints only if the
///   enclosing function never assigns to them, since the call happens at an
///   unknown later time. A captured variable that is assigned anywhere in the
///   function — including inside the lambda itself — is unconstrained in the
///   body, so the body has to guard it too. A directly-called lambda is
///   exempt: its definition site is its call site.
/// - A loop body is checked against a loop invariant for the variables the
///   loop can assign: intervals found by iterating to a fixpoint, widening
///   any bound that moves to infinity. Relational facts about those
///   variables (`i < a.len`, `i < n`) come only from the loop condition or
///   `for` range, so e.g. `j = i + 1` doesn't give `i < j` on later
///   iterations.
/// - A call by name to a function is assumed to assign the globals that
///   function or anything it calls by name can assign (`call_summaries`);
///   any other call, the globals some function assigns. Either way also
///   anything a lambda in the function assigns, and every variable passed
///   to a reference parameter.
/// - A loop without a `break` leaves the variables it assigns in its loop
///   invariant.
/// - An integer global the host doesn't write (`Decl::Global::host_written`)
///   gets an interval it holds wherever code can start running, inferred
///   over the whole program (`infer_global_invariants`).
/// - Nothing is reported where the facts contradict each other: that code
///   can't run.
pub struct SafetyChecker {
    /// Currently declared vars, as we're checking.
    vars: Vec<Var>,

    /// Constraints we know about each var.
    constraints: Constraints,

    /// Symbolic length bounds: records that `index < array.len`.
    len_bounds: Vec<LenBound>,

    /// Symbolic length bounds (non-strict): records that `index <= array.len`.
    leq_len_bounds: Vec<LenBound>,

    /// Minimum length bounds: records that `array.len >= N`.
    min_len_bounds: Vec<MinLenBound>,

    /// Variable-to-variable less-than bounds: records that `lo < hi`.
    var_bounds: Vec<VarBound>,

    /// Every variable assigned anywhere in the function currently being
    /// checked. A lambda body can run at any point after its definition, so
    /// anything in here is unconstrained inside a lambda that isn't called
    /// immediately.
    fn_assigned: Vec<Name>,

    /// The globals some function in the program can assign, which a call
    /// that `call_summaries` can't bound may change. Computed on first use.
    globals: Option<Vec<Name>>,

    /// What a call to each function can assign (see `call_summaries`).
    /// Computed with `globals`.
    call_summaries: HashMap<Name, Option<BTreeSet<Name>>>,

    /// The globals a call to each function can name (see `call_summaries`).
    /// Computed with `globals`.
    call_mentions: HashMap<Name, Option<BTreeSet<Name>>>,

    /// The entry point the host runs once, first, on a fresh zeroed globals
    /// buffer, and never again (see `Compiler::set_init_entry`), if the host
    /// said so and nothing in the program can call it (`init_entry_ok`).
    pub init_entry: Option<Name>,

    /// Set while checking the init entry's own code (not a lambda in it that
    /// can run later): the host never stops it and then runs anything else,
    /// so it has no stop points, and a callee sees only the globals it can
    /// name.
    in_init: bool,

    /// While checking the init entry, the globals a call there can see
    /// besides those its callee names: all of them if a lambda defined in
    /// the init entry might be reached.
    init_lambda_mentions: Vec<Name>,

    /// The interval each script-owned integer global is assumed to hold
    /// wherever code can start running: on entry to a function or lambda,
    /// and after a call returns. See `infer_global_invariants`, which checks
    /// the assumption by recording what the globals hold wherever code can
    /// stop running (`observed`).
    global_invariants: HashMap<Name, IndexInterval>,

    /// `global_invariants`' names, in a fixed order.
    invariant_names: Vec<Name>,

    /// What each global in `global_invariants` held at the points where
    /// another function can see it, or the host can stop the program: before
    /// a call, at a loop head, and on return.
    observed: HashMap<Name, IndexInterval>,

    /// The parameters of the function being checked. An unannotated one
    /// isn't in `vars`, but it still shadows a global of the same name.
    fn_params: Vec<Name>,

    /// The parameters of the function (or lambda) being checked that may be
    /// passed by reference: a `&T` one, or one without a type annotation.
    /// One can alias a global or another of them, so a write to any of
    /// those may change it, and a write through it may change them (see
    /// `push_aliases`).
    ref_params: Vec<Name>,

    /// The globals the program declares, which are in scope everywhere.
    /// Computed when the first function is checked.
    global_names: HashSet<Name>,

    /// The functions (with a body, or extern) and globals the program
    /// declares, so a call to any other name is a builtin. Computed with
    /// `globals`.
    declared: Vec<Name>,

    /// Every variable a lambda in the current function assigns. A call can
    /// reach the lambda (through an argument, or a captured function value),
    /// so any call can assign these too.
    lambda_assigned: Vec<Name>,

    /// Set while looking for a loop invariant: the loop body is checked
    /// with errors discarded, and nested loops are skipped (see
    /// `check_loop_body`).
    dry_run: bool,

    /// One frame per loop body being checked, innermost last: the variables
    /// the loop assigns, and their intervals at each `continue`.
    loop_frames: Vec<(Vec<Name>, Vec<Vec<IndexInterval>>)>,

    /// While finding what a call returns (see `call_result`), the intervals
    /// of the values the callee's `return`s return.
    returns: Option<Vec<IndexInterval>>,

    /// While checking a call's `require` clauses: each argument, its interval
    /// when it was evaluated, and whether a later argument may have assigned
    /// it since (see `arg_interval`).
    call_args: Vec<(ExprID, IndexInterval, bool)>,

    /// The functions whose bodies are being checked to find what a call
    /// returns, outermost first, so a recursive call isn't followed.
    active_calls: Vec<*const FuncDecl>,

    /// What a call to a function returns, by its argument intervals (see
    /// `call_result`).
    call_results: HashMap<(*const FuncDecl, Vec<IndexInterval>), IndexInterval>,

    pub errors: Vec<SafetyError>,

    /// Every array or slice index and integer division the checker visited
    /// for real: the function, the `ArrayIndex` or division expression, and
    /// whether it was proven in bounds, or the divisor non-zero, there. Kept in step with `errors` (dry runs and `eval_pure`
    /// truncate both), so a site is proven if every visit that counts proved
    /// it. See `proven_indices`.
    index_sites: Vec<(Name, ExprID, bool)>,
}

impl SafetyChecker {
    pub fn new() -> Self {
        Self {
            vars: vec![],
            constraints: Constraints::default(),
            len_bounds: vec![],
            leq_len_bounds: vec![],
            min_len_bounds: vec![],
            var_bounds: vec![],
            fn_assigned: vec![],
            globals: None,
            call_summaries: HashMap::new(),
            call_mentions: HashMap::new(),
            init_entry: None,
            in_init: false,
            init_lambda_mentions: vec![],
            global_invariants: HashMap::new(),
            invariant_names: vec![],
            observed: HashMap::new(),
            fn_params: vec![],
            ref_params: vec![],
            global_names: HashSet::new(),
            declared: vec![],
            lambda_assigned: vec![],
            dry_run: false,
            loop_frames: vec![],
            returns: None,
            call_args: vec![],
            active_calls: vec![],
            call_results: HashMap::new(),
            errors: vec![],
            index_sites: vec![],
        }
    }

    /// Record a safety error, dropping exact duplicates. `match_expr` visits
    /// some subexpressions more than once (e.g. the `Greater` arm looks at its
    /// rhs both as a general expression and as an `array.len > N` pattern), and
    /// since `check_expr` descends into lambda bodies that would otherwise
    /// surface as the same diagnostic reported twice at one location.
    fn push_error(&mut self, err: SafetyError) {
        // The facts contradict each other, so this code can't run, and
        // can't go wrong. (Arithmetic on a contradictory interval gives the
        // type's full range, which would otherwise be reported.)
        if self.contradictory() {
            return;
        }
        // Two calls can share a location and message (a macro expanded in
        // two functions): each is kept, since dynamic checks need every
        // call's `require_of`. `Compiler` reports them once.
        if self.errors.iter().any(|e| {
            e.location == err.location && e.message == err.message && e.require_of == err.require_of
        }) {
            return;
        }
        self.errors.push(err);
    }

    /// `push_error` for an error at an index site, also noting in `failed`
    /// that the site wasn't proven. Where the facts contradict each other the
    /// code can't run, so the site counts as proven. `checkable`: the site is
    /// an array or slice index, which can get a runtime check, so the error
    /// is a bounds error (`SafetyError::bounds`).
    fn push_index_error(&mut self, failed: &mut bool, checkable: bool, err: SafetyError) {
        if !self.contradictory() {
            *failed = true;
        }
        self.push_error(SafetyError { bounds: checkable, ..err });
    }

    fn add(&mut self, name: Name, min: Option<i64>, max: Option<i64>) {
        self.constraints.add(name, min, max)
    }

    fn replace(&mut self, name: Name, min: Option<i64>, max: Option<i64>) {
        self.constraints.remove(name);
        self.add(name, min, max);
    }

    fn add_non_zero(&mut self, name: Name) {
        self.constraints.add_non_zero(name);
    }

    /// Record that `array` has at least `min_len` elements. A bound of zero
    /// or less says nothing, so it is dropped; this also drops the bound an
    /// unconstrained value gives, whose minimum is `i64::MIN` or the minimum
    /// of a signed type.
    fn add_min_len(&mut self, array: Name, min_len: i64) {
        if min_len > 0 {
            self.min_len_bounds.push(MinLenBound { array, min_len });
        }
    }

    /// Drop everything we know about `name`. Used when a lambda parameter
    /// shadows a captured variable of the same name.
    fn forget(&mut self, name: Name) {
        self.constraints.remove(name);
        self.len_bounds
            .retain(|b| b.index != name && b.array != name);
        self.leq_len_bounds
            .retain(|b| b.index != name && b.array != name);
        self.min_len_bounds.retain(|b| b.array != name);
        self.var_bounds.retain(|b| b.lo != name && b.hi != name);
    }

    /// Drop everything we know about each of `names` and about their
    /// fields (`h.index` for `h`), whose facts are keyed by compound names.
    fn forget_all(&mut self, names: &[Name]) {
        if names.is_empty() {
            return;
        }
        let mut sorted = names.to_vec();
        sorted.sort();
        sorted.dedup();
        for name in &sorted {
            self.constraints.remove_with_fields(*name);
        }
        let covered = |k: Name| covered_by(&sorted, k);
        self.len_bounds
            .retain(|b| !covered(b.index) && !covered(b.array));
        self.leq_len_bounds
            .retain(|b| !covered(b.index) && !covered(b.array));
        self.min_len_bounds.retain(|b| !covered(b.array));
        self.var_bounds.retain(|b| !covered(b.lo) && !covered(b.hi));
    }

    /// Given expr evaluates to true, add constraints accordingly.
    fn match_expr(&mut self, expr: ExprID, decl: &FuncDecl, decls: &DeclTable) {
        // Track bounds from comparisons. Handles both simple variables (Expr::Id)
        // and struct field access (Expr::Field) via expr_constraint_name.
        if let Expr::Binop(Binop::Less, lhs, rhs) = &decl.arena[expr] {
            if let Some(name) = expr_constraint_name(*lhs, &decl.arena) {
                let ival = self.check_expr(*rhs, decl, decls);
                if ival.max != i64::MAX {
                    self.add(name, None, Some(ival.max.saturating_sub(1)));
                }
            }
        }

        if let Expr::Binop(Binop::Leq, lhs, rhs) = &decl.arena[expr] {
            if let Some(name) = expr_constraint_name(*lhs, &decl.arena) {
                let ival = self.check_expr(*rhs, decl, decls);
                if ival.max != i64::MAX {
                    self.add(name, None, Some(ival.max));
                }
            }
        }

        if let Expr::Binop(Binop::Geq, lhs, rhs) = &decl.arena[expr] {
            if let Some(name) = expr_constraint_name(*lhs, &decl.arena) {
                let ival = self.check_expr(*rhs, decl, decls);
                if ival.min != i64::MIN {
                    self.add(name, Some(ival.min), None);
                }
            }
        }

        // match `array.len >= N` — record min length bound
        if let Expr::Binop(Binop::Geq, lhs, rhs) = &decl.arena[expr] {
            if let Expr::Field(arr_expr, field_name) = &decl.arena[*lhs] {
                if field_name.as_str() == "len" {
                    if let Expr::Id(array_name) = &decl.arena[*arr_expr] {
                        let ival = self.check_expr(*rhs, decl, decls);
                        self.add_min_len(*array_name, ival.min);
                    }
                }
            }
        }

        // match `n <= array.len` — record leq length bound and min length bound
        if let Expr::Binop(Binop::Leq, lhs, rhs) = &decl.arena[expr] {
            if let Expr::Field(arr_expr, field_name) = &decl.arena[*rhs] {
                if field_name.as_str() == "len" {
                    if let Expr::Id(array_name) = &decl.arena[*arr_expr] {
                        // Record n <= array.len for transitive propagation
                        if let Expr::Id(name) = &decl.arena[*lhs] {
                            self.leq_len_bounds.push(LenBound {
                                index: *name,
                                array: *array_name,
                            });
                        }
                        let ival = self.check_expr(*lhs, decl, decls);
                        self.add_min_len(*array_name, ival.min);
                    }
                }
            }
        }

        // match `array.len >= n` — record leq length bound (same as n <= array.len)
        if let Expr::Binop(Binop::Geq, lhs, rhs) = &decl.arena[expr] {
            if let Expr::Field(arr_expr, field_name) = &decl.arena[*lhs] {
                if field_name.as_str() == "len" {
                    if let Expr::Id(array_name) = &decl.arena[*arr_expr] {
                        if let Expr::Id(name) = &decl.arena[*rhs] {
                            self.leq_len_bounds.push(LenBound {
                                index: *name,
                                array: *array_name,
                            });
                        }
                    }
                }
            }
        }

        // match expressions of the form i < id, where id is another variable
        // with a constraint
        if let Expr::Binop(Binop::Less, lhs, rhs) = &decl.arena[expr] {
            if let Expr::Id(name) = &decl.arena[*lhs] {
                if let Expr::Id(max_name) = &decl.arena[*rhs] {
                    if let Some(max) = self.constraints.first_max(*max_name) {
                        self.add(*name, None, Some(max.saturating_sub(1)));
                    }
                    // Record the variable-to-variable relationship for
                    // later transitive propagation.
                    self.var_bounds.push(VarBound {
                        lo: *name,
                        hi: *max_name,
                    });
                }
                // match i < array.len — record symbolic length bound
                if let Expr::Field(arr_expr, field_name) = &decl.arena[*rhs] {
                    if field_name.as_str() == "len" {
                        if let Expr::Id(array_name) = &decl.arena[*arr_expr] {
                            self.len_bounds.push(LenBound {
                                index: *name,
                                array: *array_name,
                            });
                        }
                    }
                }
            }
        }

        // match `x != 0` — mark x as non-zero
        if let Expr::Binop(Binop::NotEqual, lhs, rhs) = &decl.arena[expr] {
            if let Some(name) = expr_constraint_name(*lhs, &decl.arena) {
                if let Expr::Int(0, _) = &decl.arena[*rhs] {
                    self.add_non_zero(name);
                }
            }
            if let Some(name) = expr_constraint_name(*rhs, &decl.arena) {
                if let Expr::Int(0, _) = &decl.arena[*lhs] {
                    self.add_non_zero(name);
                }
            }
        }

        // match `x > n` — x.min = n + 1
        if let Expr::Binop(Binop::Greater, lhs, rhs) = &decl.arena[expr] {
            if let Some(name) = expr_constraint_name(*lhs, &decl.arena) {
                let ival = self.check_expr(*rhs, decl, decls);
                if ival.min != i64::MIN {
                    self.add(name, Some(ival.min.saturating_add(1)), None);
                }
            }
            // reversed: `n > i` means i < n
            if let Some(name) = expr_constraint_name(*rhs, &decl.arena) {
                let ival = self.check_expr(*lhs, decl, decls);
                if ival.max != i64::MAX {
                    self.add(name, None, Some(ival.max.saturating_sub(1)));
                }
            }
            // match `array.len > N` — record min length bound
            if let Expr::Field(arr_expr, field_name) = &decl.arena[*lhs] {
                if field_name.as_str() == "len" {
                    if let Expr::Id(array_name) = &decl.arena[*arr_expr] {
                        let ival = self.check_expr(*rhs, decl, decls);
                        self.add_min_len(*array_name, ival.min.saturating_add(1));
                    }
                }
            }
        }

        // match `N < array.len` — record min length bound
        if let Expr::Binop(Binop::Less, lhs, rhs) = &decl.arena[expr] {
            if let Expr::Field(arr_expr, field_name) = &decl.arena[*rhs] {
                if field_name.as_str() == "len" {
                    if let Expr::Id(array_name) = &decl.arena[*arr_expr] {
                        let ival = self.check_expr(*lhs, decl, decls);
                        self.add_min_len(*array_name, ival.min.saturating_add(1));
                    }
                }
            }
        }

        // reversed: `n < i` means i > n
        if let Expr::Binop(Binop::Less, lhs, rhs) = &decl.arena[expr] {
            if let Some(name) = expr_constraint_name(*rhs, &decl.arena) {
                let ival = self.check_expr(*lhs, decl, decls);
                if ival.min != i64::MIN {
                    self.add(name, Some(ival.min.saturating_add(1)), None);
                }
            }
        }

        // reversed: `n >= i` means i <= n
        if let Expr::Binop(Binop::Geq, lhs, rhs) = &decl.arena[expr] {
            if let Some(name) = expr_constraint_name(*rhs, &decl.arena) {
                let ival = self.check_expr(*lhs, decl, decls);
                if ival.max != i64::MAX {
                    self.add(name, None, Some(ival.max));
                }
            }
        }

        // reversed: `n <= i` means i >= n
        if let Expr::Binop(Binop::Leq, lhs, rhs) = &decl.arena[expr] {
            if let Some(name) = expr_constraint_name(*rhs, &decl.arena) {
                let ival = self.check_expr(*lhs, decl, decls);
                if ival.min != i64::MIN {
                    self.add(name, Some(ival.min), None);
                }
            }
        }

        // match `a == b` — treat as both `a <= b` and `a >= b`
        if let Expr::Binop(Binop::Equal, lhs, rhs) = &decl.arena[expr] {
            // Constrain lhs from rhs value
            if let Some(name) = expr_constraint_name(*lhs, &decl.arena) {
                let ival = self.check_expr(*rhs, decl, decls);
                self.add_interval(name, ival);
            }
            // Constrain rhs from lhs value
            if let Some(name) = expr_constraint_name(*rhs, &decl.arena) {
                let ival = self.check_expr(*lhs, decl, decls);
                self.add_interval(name, ival);
            }
            // array.len == N → min_len_bound
            if let Expr::Field(arr_expr, field_name) = &decl.arena[*lhs] {
                if field_name.as_str() == "len" {
                    if let Expr::Id(array_name) = &decl.arena[*arr_expr] {
                        let ival = self.check_expr(*rhs, decl, decls);
                        self.add_min_len(*array_name, ival.min);
                        // Also record leq bound: n <= array.len
                        if let Expr::Id(name) = &decl.arena[*rhs] {
                            self.leq_len_bounds.push(LenBound {
                                index: *name,
                                array: *array_name,
                            });
                        }
                    }
                }
            }
            // N == array.len → min_len_bound
            if let Expr::Field(arr_expr, field_name) = &decl.arena[*rhs] {
                if field_name.as_str() == "len" {
                    if let Expr::Id(array_name) = &decl.arena[*arr_expr] {
                        let ival = self.check_expr(*lhs, decl, decls);
                        self.add_min_len(*array_name, ival.min);
                        // Also record leq bound: n <= array.len
                        if let Expr::Id(name) = &decl.arena[*lhs] {
                            self.leq_len_bounds.push(LenBound {
                                index: *name,
                                array: *array_name,
                            });
                        }
                    }
                }
            }
        }

        if let Expr::Binop(Binop::And, lhs, rhs) = &decl.arena[expr] {
            self.match_expr(*lhs, decl, decls);
            // `rhs` runs after `lhs` was tested: what it assigns may no
            // longer satisfy `lhs`.
            let mut rhs_assigned = Vec::new();
            self.collect_may_assign(*rhs, decl, &mut rhs_assigned);
            self.forget_all(&rhs_assigned);
            self.match_expr(*rhs, decl, decls);
            self.propagate_len_bounds();
        }
    }

    /// Given `expr` evaluates to false, add constraints accordingly. Handles
    /// comparisons against a variable or field, and `a || b`; anything else
    /// adds nothing.
    fn match_negated(&mut self, expr: ExprID, decl: &FuncDecl, decls: &DeclTable) {
        let Expr::Binop(op, lhs, rhs) = &decl.arena[expr] else {
            return;
        };
        let (op, lhs, rhs) = (*op, *lhs, *rhs);
        if op == Binop::Or {
            self.match_negated(lhs, decl, decls);
            let mut rhs_assigned = Vec::new();
            self.collect_may_assign(rhs, decl, &mut rhs_assigned);
            self.forget_all(&rhs_assigned);
            self.match_negated(rhs, decl, decls);
            self.propagate_len_bounds();
            return;
        }
        // !(l < r) is l >= r, and so on: as `lo <= hi + strict`, with lo, hi
        // the operands in that order.
        let (lo, hi, strict) = match op {
            Binop::Less => (rhs, lhs, 0),
            Binop::Leq => (rhs, lhs, 1),
            Binop::Greater => (lhs, rhs, 0),
            Binop::Geq => (lhs, rhs, 1),
            _ => return,
        };
        // lo <= hi - strict.
        let lo_r = self.check_expr(lo, decl, decls);
        let hi_r = self.check_expr(hi, decl, decls);
        if let Some(name) = expr_constraint_name(lo, &decl.arena) {
            if hi_r.max != i64::MAX {
                self.add(name, None, Some(hi_r.max - strict));
            }
        }
        if let Some(name) = expr_constraint_name(hi, &decl.arena) {
            if lo_r.min != i64::MIN {
                self.add(name, Some(lo_r.min + strict), None);
            }
        }
        // !(i >= a.len) and !(a.len <= i) are i < a.len.
        if strict == 1 {
            if let (Expr::Id(index), Expr::Field(arr, field)) = (&decl.arena[lo], &decl.arena[hi]) {
                if field.as_str() == "len" {
                    if let Expr::Id(array) = &decl.arena[*arr] {
                        self.len_bounds.push(LenBound {
                            index: *index,
                            array: *array,
                        });
                    }
                }
            }
        }
    }

    /// Propagate LenBounds through VarBounds transitively.
    ///
    /// If we know `lo < hi` (VarBound) and `hi < a.len` (LenBound),
    /// then `lo < a.len`.
    ///
    /// Also: if `lo < hi` (VarBound) and `hi <= a.len` (LeqLenBound),
    /// then `lo < a.len` (since `lo < hi <= a.len` implies `lo < a.len`).
    ///
    /// This is done as a fixpoint so that chains of any length are handled.
    fn propagate_len_bounds(&mut self) {
        loop {
            let mut added = false;
            for vb in 0..self.var_bounds.len() {
                let lo = self.var_bounds[vb].lo;
                let hi = self.var_bounds[vb].hi;
                // lo < hi < array.len → lo < array.len
                for lb in 0..self.len_bounds.len() {
                    let array = self.len_bounds[lb].array;
                    if self.len_bounds[lb].index == hi {
                        if !self
                            .len_bounds
                            .iter()
                            .any(|b| b.index == lo && b.array == array)
                        {
                            self.len_bounds.push(LenBound { index: lo, array });
                            added = true;
                        }
                    }
                }
                // lo < hi <= array.len → lo < array.len
                for lb in 0..self.leq_len_bounds.len() {
                    let array = self.leq_len_bounds[lb].array;
                    if self.leq_len_bounds[lb].index == hi {
                        if !self
                            .len_bounds
                            .iter()
                            .any(|b| b.index == lo && b.array == array)
                        {
                            self.len_bounds.push(LenBound { index: lo, array });
                            added = true;
                        }
                    }
                }
            }
            if !added {
                break;
            }
        }
    }

    fn check_expr(&mut self, expr: ExprID, decl: &FuncDecl, decls: &DeclTable) -> IndexInterval {
        match &decl.arena[expr] {
            Expr::Int(x, _) => IndexInterval {
                min: *x,
                max: *x,
                non_zero: *x != 0,
            },
            Expr::Block(exprs) => {
                let n = self.vars.len();
                // A block's value is its last expression's. That's an
                // interval of numbers, so it outlives the block's variables.
                let mut r = IndexInterval::default();
                for e in exprs {
                    r = self.check_expr(*e, decl, decls);
                }
                // The block's own variables go out of scope. Facts about them
                // mustn't stick to a variable of the same name outside, and
                // what was known about one they shadowed is gone too.
                let declared: Vec<Name> = self.vars[n..].iter().map(|v| v.name).collect();
                self.forget_all(&declared);
                while self.vars.len() > n {
                    self.vars.pop();
                }
                // A global they hid holds what it held when it was hidden
                // (observed then) or what a call left (observed in the callee).
                self.assume_global_invariants(&declared);
                r
            }
            Expr::Let(name, init, _) => {
                let init_r = self.check_expr(*init, decl, decls);
                let ty = decl.types[expr];
                // The global this hides keeps its value until the block ends,
                // and calls in between see it.
                self.observe_global(*name);
                // A new variable: nothing known about an old one of the same
                // name carries over.
                self.forget_all(&[*name]);
                self.vars.push(Var { name: *name, ty });

                // Track the interval from the initializer.
                let mut min = if init_r.min != i64::MIN {
                    Some(init_r.min)
                } else {
                    None
                };
                let max = if init_r.max != i64::MAX {
                    Some(init_r.max)
                } else {
                    None
                };
                if ty == mk_type(Type::UInt32) {
                    min = Some(min.unwrap_or(0).max(0));
                }
                self.add(*name, min, max);
                if init_r.non_zero {
                    self.add_non_zero(*name);
                }

                // Propagate LenBounds: let x = y inherits y's LenBounds.
                if let Expr::Id(src_name) = &decl.arena[*init] {
                    let inherited: Vec<_> = self
                        .len_bounds
                        .iter()
                        .filter(|b| b.index == *src_name)
                        .map(|b| b.array)
                        .collect();
                    for array in inherited {
                        self.len_bounds.push(LenBound {
                            index: *name,
                            array,
                        });
                    }
                }

                IndexInterval::default()
            }
            Expr::Var(name, init, _) => {
                let init_r = if let Some(init) = init {
                    self.check_expr(*init, decl, decls)
                } else {
                    IndexInterval::default()
                };
                let ty = decl.types[expr];
                self.observe_global(*name);
                self.forget_all(&[*name]);
                self.vars.push(Var { name: *name, ty });

                let mut min = if init_r.min != i64::MIN {
                    Some(init_r.min)
                } else {
                    None
                };
                let max = if init_r.max != i64::MAX {
                    Some(init_r.max)
                } else {
                    None
                };
                if ty == mk_type(Type::UInt32) {
                    min = Some(min.unwrap_or(0).max(0));
                }
                self.add(*name, min, max);
                if init_r.non_zero {
                    self.add_non_zero(*name);
                }

                // Propagate LenBounds: var x = y inherits y's LenBounds.
                if let Some(init) = init {
                    if let Expr::Id(src_name) = &decl.arena[*init] {
                        let inherited: Vec<_> = self
                            .len_bounds
                            .iter()
                            .filter(|b| b.index == *src_name)
                            .map(|b| b.array)
                            .collect();
                        for array in inherited {
                            self.len_bounds.push(LenBound {
                                index: *name,
                                array,
                            });
                        }
                    }
                }

                IndexInterval::default()
            }
            Expr::Id(name) => self.interval_of(*name),
            Expr::If(cond, then_expr, else_expr) => {
                // An assignment inside the condition happens on both paths;
                // just forget what it assigns.
                let mut cond_assigned = Vec::new();
                self.collect_may_assign(*cond, decl, &mut cond_assigned);
                // Every index in the condition runs, whatever the branch: not
                // only those `match_expr` looks at to narrow the branches.
                self.check_expr(*cond, decl, decls);
                self.forget_all(&cond_assigned);

                let saved_constraints = self.constraints.clone();
                let saved_len_bounds = self.len_bounds.clone();
                let saved_leq_len_bounds = self.leq_len_bounds.clone();
                let saved_min_len_bounds = self.min_len_bounds.clone();
                let saved_var_bounds = self.var_bounds.clone();
                let restore = |s: &mut Self| {
                    s.constraints = saved_constraints.clone();
                    s.len_bounds = saved_len_bounds.clone();
                    s.leq_len_bounds = saved_leq_len_bounds.clone();
                    s.min_len_bounds = saved_min_len_bounds.clone();
                    s.var_bounds = saved_var_bounds.clone();
                };
                let mut assigned = Vec::new();
                self.collect_may_assign(*then_expr, decl, &mut assigned);
                if let Some(else_expr) = else_expr {
                    self.collect_may_assign(*else_expr, decl, &mut assigned);
                }
                // A branch that always jumps away, or that the facts show
                // can't run, doesn't reach the code after the `if`. (A dead
                // branch is skipped while looking for a loop invariant: its
                // contradictory facts would only blur it.)
                let mut then_exits = diverges(*then_expr, &decl.arena);
                let mut else_exits = else_expr.is_some_and(|e| diverges(e, &decl.arena));

                self.match_expr(*cond, decl, decls);
                self.propagate_len_bounds();

                let then_dead = self.contradictory();
                then_exits |= then_dead;
                let then_r = if then_dead && self.dry_run {
                    IndexInterval::default()
                } else {
                    self.check_expr(*then_expr, decl, decls)
                };
                let then_ivals: Vec<_> = assigned.iter().map(|n| self.interval_of(*n)).collect();
                let then_state = (!then_exits).then(|| {
                    (
                        self.constraints.clone(),
                        self.len_bounds.clone(),
                        self.leq_len_bounds.clone(),
                        self.min_len_bounds.clone(),
                        self.var_bounds.clone(),
                    )
                });

                // Go back to the state before the condition for the else
                // branch: it runs when the condition is false, and none of
                // the then branch's assignments happened.
                restore(self);
                self.match_negated(*cond, decl, decls);
                let else_dead = self.contradictory();
                else_exits |= else_dead;

                let mut r = then_r;
                if let Some(else_expr) = else_expr {
                    let else_r = if else_dead && self.dry_run {
                        IndexInterval::default()
                    } else {
                        self.check_expr(*else_expr, decl, decls)
                    };
                    // The value comes from a branch that gets past the `if`.
                    r = match (then_exits, else_exits) {
                        (true, false) => else_r,
                        (false, true) => then_r,
                        _ => enclose(then_r, else_r),
                    };
                }

                if then_exits && !else_exits {
                    // Only the else path gets past the `if`: keep its state.
                } else if let Some((c, lb, llb, mlb, vb)) = then_state.filter(|_| else_exits) {
                    // Only the then path does.
                    self.constraints = c;
                    self.len_bounds = lb;
                    self.leq_len_bounds = llb;
                    self.min_len_bounds = mlb;
                    self.var_bounds = vb;
                } else {
                    // A variable either branch assigns holds a value from one
                    // of them: keep only the join of its intervals.
                    let else_ivals: Vec<_> =
                        assigned.iter().map(|n| self.interval_of(*n)).collect();
                    restore(self);
                    self.forget_all(&assigned);
                    for (name, (t, e)) in assigned.iter().zip(then_ivals.into_iter().zip(else_ivals)) {
                        self.add_interval(*name, enclose(t, e));
                    }
                }

                r
            }
            Expr::ArrayIndex(array_expr, index_expr) => {
                if *array_expr >= decl.types.len() {
                    print_error_with_context(
                        decl.arena.locs[expr],
                        "internal compiler error: no type found for array index expression",
                    );
                    return IndexInterval::default();
                }

                self.check_expr(*array_expr, decl, decls);
                let lhs_ty = decl.types[*array_expr];
                let rhs_r = self.check_expr(*index_expr, decl, decls);
                // Set by a kept error at this site (see `push_index_error`).
                let mut failed = false;
                // Only array and slice indices can get a runtime check, so
                // only their errors are bounds errors (`SafetyError::bounds`).
                let checkable = matches!(*lhs_ty, Type::Array(..) | Type::Slice(_));
                // Built only for an error that will be kept.
                let index_facts = |s: &mut Self| s.expr_facts(*index_expr, rhs_r, decl, decls);
                let len_known = |s: &mut Self| {
                    let mut facts = s.expr_facts(*index_expr, rhs_r, decl, decls);
                    facts.extend(s.len_facts(*array_expr, decl, decls));
                    facts
                };

                if rhs_r.min < 0 {
                    let known = index_facts(self);
                    self.push_index_error(&mut failed, checkable, SafetyError {
                        location: decl.arena.locs[expr],
                        bounds: false,
                        divisor: false,
                        require_of: None,
                        message: format!("couldn't prove index is >= 0"),
                        known,
                    });
                }

                if let Type::Array(_, ref n) = *lhs_ty {
                    if let ArraySize::Known(n) = n {
                        let interval_ok = *n > 0 && rhs_r.max < (*n).into();
                        // Also accept a `len_bound { idx, arr }` from a require
                        // clause or `for`/`while` loop condition: this proves
                        // `idx < arr.len`, and arr.len == n for a Known array.
                        let array_name = if let Expr::Id(name) = &decl.arena[*array_expr] {
                            Some(*name)
                        } else {
                            None
                        };
                        let index_name = if let Expr::Id(name) = &decl.arena[*index_expr] {
                            Some(*name)
                        } else {
                            None
                        };
                        let len_bound_ok = match (index_name, array_name) {
                            (Some(idx), Some(arr)) => self
                                .len_bounds
                                .iter()
                                .any(|b| b.index == idx && b.array == arr),
                            _ => false,
                        };
                        if !interval_ok && !len_bound_ok {
                            let known = len_known(self);
                            self.push_index_error(&mut failed, checkable, SafetyError {
                                location: decl.arena.locs[expr],
                                bounds: false,
                                divisor: false,
                                require_of: None,
                                message: format!("couldn't prove index is less than array length"),
                                known,
                            });
                        }
                    } else if let ArraySize::Var(size_name) = n {
                        // Symbolic size: prove `idx < size_name` via either
                        //   (a) a `len_bound` recorded by `for i in 0 .. arr.len`
                        //       or a require clause `idx < arr.len`, or
                        //   (b) a `var_bound` from `for i in 0 .. N` or a
                        //       require clause `idx < N`.
                        let array_name = if let Expr::Id(name) = &decl.arena[*array_expr] {
                            Some(*name)
                        } else {
                            None
                        };
                        let index_name = if let Expr::Id(name) = &decl.arena[*index_expr] {
                            Some(*name)
                        } else {
                            None
                        };
                        let has_len_bound = match (index_name, array_name) {
                            (Some(idx), Some(arr)) => self
                                .len_bounds
                                .iter()
                                .any(|b| b.index == idx && b.array == arr),
                            _ => false,
                        };
                        let has_var_bound = if let Some(idx) = index_name {
                            self.var_bounds
                                .iter()
                                .any(|b| b.lo == idx && b.hi == *size_name)
                        } else {
                            false
                        };
                        if !has_len_bound && !has_var_bound {
                            let known = len_known(self);
                            self.push_index_error(&mut failed, checkable, SafetyError {
                                location: decl.arena.locs[expr],
                                bounds: false,
                                divisor: false,
                                require_of: None,
                                message: format!("couldn't prove index is less than array length"),
                                known,
                            });
                        }
                    }
                } else if let Type::Slice(_) = *lhs_ty {
                    // For slices, check if the index has been proven < slice.len.
                    let array_name = if let Expr::Id(name) = &decl.arena[*array_expr] {
                        Some(*name)
                    } else {
                        None
                    };
                    let index_name = if let Expr::Id(name) = &decl.arena[*index_expr] {
                        Some(*name)
                    } else {
                        None
                    };
                    let has_len_bound = match (index_name, array_name) {
                        (Some(idx), Some(arr)) => self
                            .len_bounds
                            .iter()
                            .any(|b| b.index == idx && b.array == arr),
                        _ => false,
                    };
                    // Also check if the index is a constant within a proven min length.
                    let has_min_len_bound = if let Some(arr) = array_name {
                        rhs_r.max != i64::MAX
                            && self
                                .min_len_bounds
                                .iter()
                                .any(|b| b.array == arr && rhs_r.max < b.min_len)
                    } else {
                        false
                    };
                    if !has_len_bound && !has_min_len_bound {
                        let known = len_known(self);
                        self.push_index_error(&mut failed, checkable, SafetyError {
                            location: decl.arena.locs[expr],
                            bounds: false,
                            divisor: false,
                            require_of: None,
                            message: format!("couldn't prove index is less than slice length"),
                            known,
                        });
                    }
                } else if let Type::Float32x4 = *lhs_ty {
                    // An f32x4 is four lanes wide and has no `.len` to bound an
                    // index against, so the interval has to prove it on its own.
                    if rhs_r.max >= F32X4_LANES {
                        let known = index_facts(self);
                        // Not a bounds error (`SafetyError::bounds`): no
                        // backend checks a lane at runtime, so it stays an
                        // error even with dynamic checks.
                        self.push_error(SafetyError {
                            location: decl.arena.locs[expr],
                            bounds: false,
                            divisor: false,
                            require_of: None,
                            message: format!("couldn't prove index is less than 4"),
                            known,
                        });
                    }
                }

                if matches!(*lhs_ty, Type::Array(..) | Type::Slice(_)) {
                    self.index_sites.push((decl.name, expr, !failed));
                }

                IndexInterval::default()
            }
            Expr::While(cond, body) => {
                let saved_constraints = self.constraints.clone();
                let saved_len_bounds = self.len_bounds.clone();
                let saved_leq_len_bounds = self.leq_len_bounds.clone();
                let saved_min_len_bounds = self.min_len_bounds.clone();
                let saved_var_bounds = self.var_bounds.clone();

                // The body runs with whatever values earlier iterations left
                // in the variables the loop assigns, not just the pre-loop
                // ones: check it against a loop invariant for them.
                let mut assigned = Vec::new();
                self.collect_may_assign(*cond, decl, &mut assigned);
                self.collect_may_assign(*body, decl, &mut assigned);
                let cond = *cond;
                let mut cond_assigned = Vec::new();
                self.collect_may_assign(cond, decl, &mut cond_assigned);
                let inv = self.check_loop_body(
                    &assigned,
                    &|s: &mut Self| {
                        // Each iteration evaluates the condition first, and
                        // a call in it can change what the body sees.
                        s.check_expr(cond, decl, decls);
                        s.match_expr(cond, decl, decls);
                    },
                    *body,
                    decl,
                    decls,
                );
                self.constraints = saved_constraints;
                self.len_bounds = saved_len_bounds;
                self.leq_len_bounds = saved_leq_len_bounds;
                self.min_len_bounds = saved_min_len_bounds;
                self.var_bounds = saved_var_bounds;

                // The restore gives us pre-loop state, but mutations in the body
                // mean those constraints may not hold at loop exit.
                let entry: Vec<_> = assigned.iter().map(|n| self.interval_of(*n)).collect();
                self.forget_all(&assigned);
                self.keep_globals_only_calls_assign(&assigned, &entry, &[cond, *body], &decl.arena);
                // Without a `break`, the loop exits from its head, where the
                // invariant holds: except for what evaluating the condition
                // one last time changes.
                if let Some(inv) = inv.filter(|_| !Self::breaks_out(*body, &decl.arena)) {
                    for (name, ival) in assigned.iter().zip(inv) {
                        if !cond_assigned.contains(name) {
                            self.add_interval(*name, ival);
                        }
                    }
                }

                IndexInterval::default()
            }
            Expr::Binop(op, lhs, rhs) => {
                if matches!(op, Binop::Plus | Binop::Minus | Binop::Mult) {
                    let lhs_range = self.check_expr(*lhs, decl, decls);
                    let rhs_range = self.check_expr(*rhs, decl, decls);
                    let Some((lo, hi)) = arith_bounds(expr, *lhs, decl) else {
                        return IndexInterval::default();
                    };
                    let (l, r) = (lhs_range.clamp_to(lo, hi), rhs_range.clamp_to(lo, hi));
                    let exact = match op {
                        Binop::Plus => l + r,
                        Binop::Minus => l - r,
                        _ => l * r,
                    };
                    return exact.wrap_to(lo, hi);
                }

                if *op == Binop::Div || *op == Binop::Mod {
                    let lhs_range = self.check_expr(*lhs, decl, decls);
                    let rhs_range = self.check_expr(*rhs, decl, decls);

                    // Only check integer division — float div-by-zero produces Inf/NaN per IEEE 754.
                    if *rhs < decl.types.len() {
                        let ty = decl.types[*rhs];
                        let is_int =
                            matches!(*ty, Type::Int32 | Type::UInt32 | Type::Int8 | Type::UInt8);
                        let unproven = is_int && !rhs_range.excludes_zero();
                        if is_int {
                            // Like an index site (see `index_sites`): with
                            // dynamic checks an unproven division is checked.
                            let proven = !unproven || self.contradictory();
                            self.index_sites.push((decl.name, expr, proven));
                        }
                        if unproven {
                            let mut known = self.expr_facts(*rhs, rhs_range, decl, decls);
                            if !known.is_empty() {
                                let label = decl.arena[*rhs].pretty_print(&decl.arena, 0);
                                known.push(format!("{label} not known to be non-zero"));
                            }
                            self.push_error(SafetyError {
                                location: decl.arena.locs[expr],
                                bounds: false,
                                divisor: true,
                                require_of: None,
                                message: format!("couldn't prove divisor is non-zero"),
                                known,
                            });
                        }
                    }

                    let Some((lo, hi)) = arith_bounds(expr, *lhs, decl) else {
                        return IndexInterval::default();
                    };
                    let (l, r) = (lhs_range.clamp_to(lo, hi), rhs_range.clamp_to(lo, hi));
                    if !r.excludes_zero() {
                        // The divisor may be zero (already an error above):
                        // nothing is known about the result.
                        return IndexInterval::new(lo, hi);
                    }
                    // `MIN / -1` overflows the type; `wrap_to` widens it.
                    let exact = if *op == Binop::Div {
                        l.div(r)
                    } else {
                        l.rem(r)
                    };
                    return exact.wrap_to(lo, hi);
                }

                if *op == Binop::BitAnd {
                    let lhs_range = self.check_expr(*lhs, decl, decls);
                    let rhs_range = self.check_expr(*rhs, decl, decls);
                    // `x & m` with m >= 0 lies in [0, m] whatever x is, since
                    // it can only clear bits of m. So `buf[i & 1023]` is in
                    // bounds for a 1024-element buffer. With both operands
                    // non-negative the tighter bound applies.
                    let mut max: Option<i64> = None;
                    if lhs_range.min >= 0 {
                        max = Some(lhs_range.max);
                    }
                    if rhs_range.min >= 0 {
                        max = Some(max.map_or(rhs_range.max, |m| m.min(rhs_range.max)));
                    }
                    if let Some(max) = max {
                        return IndexInterval {
                            min: 0,
                            max,
                            non_zero: false,
                        };
                    }
                    return IndexInterval::default();
                }

                if *op == Binop::Shr {
                    let lhs_range = self.check_expr(*lhs, decl, decls);
                    self.check_expr(*rhs, decl, decls);
                    // Shifting a non-negative value right can neither grow it
                    // nor make it negative.
                    if lhs_range.min >= 0 {
                        return IndexInterval {
                            min: 0,
                            max: lhs_range.max,
                            non_zero: false,
                        };
                    }
                    return IndexInterval::default();
                }

                if *op == Binop::Assign {
                    // Backends don't agree on whether the target's index
                    // (`a[i] = ...`) is evaluated before or after the right
                    // side, and the right side can change `i` (through a
                    // call, say). So check the target at both points: with
                    // the facts from before the right side, and with those
                    // after it (which include the invariants of globals its
                    // calls assign). `push_error` keeps one error per spot.
                    // Then go on from the state after both.
                    let before = self.narrowing_state();
                    let rhs_range = self.check_expr(*rhs, decl, decls);
                    let after_rhs = self.narrowing_state();
                    self.set_narrowing_state(before);
                    self.check_expr(*lhs, decl, decls);
                    self.set_narrowing_state(after_rhs);
                    self.check_expr(*lhs, decl, decls);

                    if let Some(name) = expr_constraint_name(*lhs, &decl.arena) {
                        // The old value's facts, including relational ones
                        // like `i < a.len` and its fields', no longer hold.
                        // Nor do those of anything it may alias.
                        let mut aliases = Vec::new();
                        self.push_aliases(name, &mut aliases);
                        aliases.retain(|n| *n != name);
                        self.forget_all(&aliases);
                        self.forget_all(&[name]);
                        if rhs_range != IndexInterval::default() {
                            self.replace(name, Some(rhs_range.min), Some(rhs_range.max));
                        } else {
                            self.replace(name, None, None);
                        }
                    } else {
                        let mut aliases = Vec::new();
                        self.push_element_aliases(*lhs, decl, &mut aliases);
                        self.forget_all(&aliases);
                    }

                    return IndexInterval::default();
                }

                // `a && b` evaluates `b` only once `a` is true, and `a || b`
                // only once `a` is false: so `j > 1 && px[j - 1] < x` is
                // safe. Check `b` with what `a` says, then go back to the
                // state before, minus anything `b` can assign.
                if *op == Binop::And || *op == Binop::Or {
                    self.check_expr(*lhs, decl, decls);
                    let saved_constraints = self.constraints.clone();
                    let saved_len_bounds = self.len_bounds.clone();
                    let saved_leq_len_bounds = self.leq_len_bounds.clone();
                    let saved_min_len_bounds = self.min_len_bounds.clone();
                    let saved_var_bounds = self.var_bounds.clone();
                    if *op == Binop::And {
                        self.match_expr(*lhs, decl, decls);
                    } else {
                        self.match_negated(*lhs, decl, decls);
                    }
                    self.propagate_len_bounds();
                    self.check_expr(*rhs, decl, decls);
                    self.constraints = saved_constraints;
                    self.len_bounds = saved_len_bounds;
                    self.leq_len_bounds = saved_leq_len_bounds;
                    self.min_len_bounds = saved_min_len_bounds;
                    self.var_bounds = saved_var_bounds;
                    let mut rhs_assigned = Vec::new();
                    self.collect_may_assign(*rhs, decl, &mut rhs_assigned);
                    self.forget_all(&rhs_assigned);
                    return IndexInterval::default();
                }

                // For other binops (==, !=, <, >, etc.), still recurse
                // into sub-expressions to check array accesses.
                self.check_expr(*lhs, decl, decls);
                self.check_expr(*rhs, decl, decls);
                IndexInterval::default()
            }
            Expr::Call(callee_expr, args) => {
                let arg_ivals: Vec<_> = args
                    .iter()
                    .map(|arg| self.check_expr(*arg, decl, decls))
                    .collect();
                // The callee sees the globals as they are now, and the program
                // can be stopped inside it.
                self.observe_call(*callee_expr, decl);
                // An immediately-invoked lambda has known arguments, so check
                // its body against them rather than unconstrained.
                if let Expr::Lambda { params, body } = &decl.arena[*callee_expr] {
                    let (params, body) = (params.clone(), *body);
                    self.check_lambda_body(
                        *callee_expr,
                        &params,
                        body,
                        Some((args, &arg_ivals)),
                        decl,
                        decls,
                    );
                }
                self.check_call_requires(*callee_expr, args, &arg_ivals, expr, decl, decls);
                // The callee may have assigned globals, captured variables
                // (through a lambda) and its reference arguments.
                let mut clobbered = Vec::new();
                self.collect_call_assigned_here(expr, decl, &mut clobbered);
                self.forget_all(&clobbered);
                // Whatever the callee left in a global it can assign, it left
                // on returning, where it was observed.
                self.assume_global_invariants(&clobbered);
                self.call_result(*callee_expr, args, &arg_ivals, expr, decl, decls)
            }
            Expr::Unop(op, operand) => {
                let r = self.check_expr(*operand, decl, decls);
                match op {
                    Unop::Neg => {
                        let Some((lo, hi)) = arith_bounds(expr, *operand, decl) else {
                            return IndexInterval::default();
                        };
                        // -[a, b] = [-b, -a]. Negating `i32::MIN` wraps back
                        // to `i32::MIN`; `wrap_to` widens that case.
                        let r = r.clamp_to(lo, hi);
                        IndexInterval {
                            min: -r.max,
                            max: -r.min,
                            non_zero: r.non_zero,
                        }
                        .wrap_to(lo, hi)
                    }
                    _ => IndexInterval::default(),
                }
            }
            Expr::Return(expr) => {
                let r = self.check_expr(*expr, decl, decls);
                if let Some(returns) = &mut self.returns {
                    returns.push(r);
                }
                self.observe_globals();
                IndexInterval::default()
            }
            Expr::Assume(cond) => {
                // Inject constraints from the condition without scoping —
                // they persist for the rest of the function.
                self.match_expr(*cond, decl, decls);
                self.propagate_len_bounds();
                IndexInterval::default()
            }
            Expr::Field(base, field) => {
                // `[T; N].len` is the constant N. A fixed-size array knows its
                // length statically, so a guard like `i < buf.len` carries the
                // same information as `i < N`. This holds for any expression
                // of sized-array type, including an element of a nested array
                // such as `buffers[outer]`.
                if field.as_str() == "len" {
                    if let Some(n) = static_len(*base, decl, decls) {
                        return IndexInterval {
                            min: n,
                            max: n,
                            non_zero: n != 0,
                        };
                    }
                }

                // Look up constraints using the compound name (e.g., "h.index").
                let r = if let Some(name) = expr_constraint_name(expr, &decl.arena) {
                    self.interval_of(name)
                } else {
                    IndexInterval::default()
                };
                // A length is never negative and fits its integer type, so
                // `i < s.len` keeps `i + 1` from wrapping.
                let len_range = (field.as_str() == "len")
                    .then(|| decl.types.get(expr).and_then(|ty| int_type_bounds(ty)))
                    .flatten();
                match len_range {
                    Some((_, hi)) => r.clamp_to(0, hi),
                    None => r,
                }
            }
            Expr::For {
                var,
                start,
                end,
                body,
            } => {
                let start_r = self.check_expr(*start, decl, decls);
                let end_r = self.check_expr(*end, decl, decls);

                // Everything below binds the loop variable, which is scoped to
                // the loop: snapshot first, so the restore after the body drops
                // the loop variable's interval and bounds instead of keeping
                // them alive — and brings back those of an outer variable of
                // the same name, which the binding shadows. Without this,
                // `var i = 100; for i in 0 .. 3 {}; a[i]` proved `i < 3` for
                // the *outer* i and accepted an out-of-bounds write.
                let saved_constraints = self.constraints.clone();
                let saved_len_bounds = self.len_bounds.clone();
                let saved_leq_len_bounds = self.leq_len_bounds.clone();
                let saved_min_len_bounds = self.min_len_bounds.clone();
                let saved_var_bounds = self.var_bounds.clone();
                let saved_var_count = self.vars.len();

                // As for `while`: the body sees the values earlier iterations
                // left in the variables it assigns, so check it against a loop
                // invariant for them.
                let mut assigned = Vec::new();
                self.collect_may_assign(*body, decl, &mut assigned);

                // A variable that holds the loop start on entry and steps by
                // `+ 1` at most once per iteration stays at or below the loop
                // variable, so it's below `hi` at the start of every iteration
                // (e.g. `i` in a Lomuto partition, `var i = lo` then
                // `for j in lo .. hi { ... i = i + 1 }`). That also means the
                // increment can't wrap.
                let mut trailing = Vec::new();
                if let (Expr::Id(start_name), Expr::Id(end_name)) =
                    (&decl.arena[*start], &decl.arena[*end])
                {
                    let mut call_assigned = Vec::new();
                    self.collect_call_assigned(*body, decl, &mut call_assigned);
                    self.collect_alias_assigned(*body, decl, &mut call_assigned);
                    let mut incremented = Vec::new();
                    Self::collect_assigned_vars(*body, &decl.arena, &mut incremented);
                    for name in incremented {
                        if !assigned.contains(end_name)
                            && !call_assigned.contains(&name)
                            && !trailing.contains(&name)
                            && Self::is_monotonic_increment(name, *body, &decl.arena)
                            && Self::assignments_per_run(name, *body, &decl.arena) == Some(1)
                            && Self::holds_start_on_entry(name, *start_name, expr, &decl.arena)
                        {
                            trailing.push(name);
                        }
                    }
                }

                let (var, end) = (*var, *end);
                let bind_loop_var = |s: &mut Self| {
                    s.vars.push(Var {
                        name: var,
                        ty: mk_type(Type::Int32),
                    });
                    s.add(var, Some(start_r.min), Some(end_r.max.saturating_sub(1)));
                    // for i in 0 .. arr.len — record that i < arr.len
                    if let Expr::Field(arr_expr, field_name) = &decl.arena[end] {
                        if field_name.as_str() == "len" {
                            if let Expr::Id(array_name) = &decl.arena[*arr_expr] {
                                // `end` is evaluated once, so the bound is on
                                // the length the array had then.
                                if !assigned.contains(array_name) {
                                    s.len_bounds.push(LenBound {
                                        index: var,
                                        array: *array_name,
                                    });
                                }
                            }
                        }
                    }
                    // for i in lo .. hi where hi has a LenBound — transitive
                    // bound (only if the body leaves `hi` alone: the loop
                    // variable is below the value `hi` had at loop entry).
                    if let Expr::Id(end_name) = &decl.arena[end] {
                        if !assigned.contains(end_name) {
                            s.var_bounds.push(VarBound {
                                lo: var,
                                hi: *end_name,
                            });
                            for name in &trailing {
                                s.var_bounds.push(VarBound {
                                    lo: *name,
                                    hi: *end_name,
                                });
                                // At most the loop variable, which is below
                                // `end`: so `name + 1` can't wrap.
                                let end_max = end_r.max.min(i32::MAX as i64);
                                s.add(*name, None, Some(end_max - 1));
                            }
                            s.propagate_len_bounds();
                        }
                    }
                };
                // Restoring the snapshot after the body also undoes mutations
                // inside the loop (e.g. `i = i + 1`), so they don't clobber the
                // constraints of outer variables after the loop exits.
                let inv = self.check_loop_body(&assigned, &bind_loop_var, *body, decl, decls);
                self.constraints = saved_constraints.clone();
                self.len_bounds = saved_len_bounds.clone();
                self.leq_len_bounds = saved_leq_len_bounds;
                self.min_len_bounds = saved_min_len_bounds;
                self.var_bounds = saved_var_bounds;
                self.vars.truncate(saved_var_count);

                // Invalidate constraints for variables assigned inside the loop.
                let entry: Vec<_> = assigned.iter().map(|n| self.interval_of(*n)).collect();
                self.forget_all(&assigned);
                self.keep_globals_only_calls_assign(&assigned, &entry, &[*body], &decl.arena);
                // Without a `break`, the loop exits from its head, where the
                // invariant holds. The loop variable is gone by then.
                if let Some(inv) = inv.filter(|_| !Self::breaks_out(*body, &decl.arena)) {
                    for (name, ival) in assigned.iter().zip(inv) {
                        if *name != var {
                            self.add_interval(*name, ival);
                        }
                    }
                }

                // Recover bounds for monotonically incrementing variables.
                // If a variable is only modified by `var = var + 1`, at most
                // once per iteration, then:
                //   - Its max after the loop is: initial + (end - start).
                //     If initial <= start, this simplifies to end.
                //     If end has a LenBound on an array, so does the variable.
                //   - Its min bound is preserved, as long as the increments
                //     can't wrap past the type's max (which a max of `end`,
                //     or a small enough initial value, rules out).
                //
                // To verify initial == start, check that the loop directly
                // follows the var's declaration from the loop start
                // (e.g., `var i = lo` then `for j in lo .. hi`).
                let start_name = if let Expr::Id(n) = &decl.arena[*start] {
                    Some(*n)
                } else {
                    None
                };
                // At most this many iterations run. The bounds are i32s, so
                // an unknown end is at most i32::MAX.
                let (i32_lo, i32_hi) = (i32::MIN as i64, i32::MAX as i64);
                let max_iterations = (end_r.clamp_to(i32_lo, i32_hi).max as i128
                    - start_r.clamp_to(i32_lo, i32_hi).min as i128)
                    .max(0);
                // A call, or a write to something it may alias, can change a
                // variable in ways the increment check can't see.
                let mut call_assigned = Vec::new();
                self.collect_call_assigned(*body, decl, &mut call_assigned);
                self.collect_alias_assigned(*body, decl, &mut call_assigned);
                let mut incremented = Vec::new();
                Self::collect_assigned_vars(*body, &decl.arena, &mut incremented);
                for name in incremented {
                    if !Self::is_monotonic_increment(name, *body, &decl.arena)
                        || call_assigned.contains(&name)
                    {
                        continue;
                    }
                    // A second increment site, or one in a nested loop or
                    // lambda, can add more than 1 per iteration.
                    if Self::assignments_per_run(name, *body, &decl.arena) != Some(1) {
                        continue;
                    }
                    // Check if the variable holds the loop start on entry.
                    let initialized_from_start = start_name
                        .is_some_and(|sn| Self::holds_start_on_entry(name, sn, expr, &decl.arena));
                    // Restore the pre-loop min bound (monotonic increase
                    // preserves it unless it wraps).
                    let (pre_min, pre_max) = saved_constraints
                        .get(name)
                        .map_or((None, None), |c| (c.min, c.max));
                    let type_max = Self::assigned_type(name, *body, decl)
                        .and_then(|ty| int_type_bounds(&ty))
                        .map(|(_, hi)| hi);
                    let no_wrap = initialized_from_start
                        || match (pre_max, type_max) {
                            (Some(m), Some(hi)) => m as i128 + max_iterations <= hi as i128,
                            _ => false,
                        };
                    if no_wrap {
                        if let Some(min) = pre_min {
                            self.add(name, Some(min), None);
                        }
                    }
                    // The variable ends at `end` only if the loop runs at
                    // all; otherwise it is still `start`, so `start < end`
                    // has to be known too.
                    if initialized_from_start {
                        if let Expr::Id(end_name) = &decl.arena[end] {
                            let start_below_end = self
                                .var_bounds
                                .iter()
                                .any(|b| Some(b.lo) == start_name && b.hi == *end_name);
                            for b in saved_len_bounds.iter().filter(|_| start_below_end) {
                                if b.index == *end_name && !assigned.contains(&b.array) {
                                    self.len_bounds.push(LenBound {
                                        index: name,
                                        array: b.array,
                                    });
                                }
                            }
                        }
                    }
                }

                IndexInterval::default()
            }
            Expr::ArrayLiteral(exprs) => {
                for e in exprs {
                    self.check_expr(*e, decl, decls);
                }
                IndexInterval::default()
            }
            Expr::Lambda { params, body } => {
                // Nothing is known about the arguments at the definition site,
                // so the body is checked with its parameters unconstrained.
                // (A directly-called lambda is handled by the `Call` arm, which
                // knows the arguments.)
                self.check_lambda_body(expr, &params.clone(), *body, None, decl, decls);
                IndexInterval::default()
            }
            Expr::Tuple(exprs) => {
                for e in exprs {
                    self.check_expr(*e, decl, decls);
                }
                IndexInterval::default()
            }
            Expr::StructLit(_, fields) => {
                for (_, e) in fields {
                    self.check_expr(*e, decl, decls);
                }
                IndexInterval::default()
            }
            Expr::Continue => {
                // The next iteration starts from here, so the loop invariant
                // has to cover these values too.
                if let Some((names, _)) = self.loop_frames.last() {
                    let state = names.iter().map(|n| self.interval_of(*n)).collect();
                    self.loop_frames.last_mut().unwrap().1.push(state);
                }
                IndexInterval::default()
            }
            Expr::AsTy(e, _) => {
                let range = self.check_expr(*e, decl, decls);
                // An integer-to-integer cast keeps the value modulo the
                // target's width: unchanged if it fits, otherwise wrapped.
                let src = decl.types.get(*e).and_then(|t| int_type_bounds(t));
                let dst = decl.types.get(expr).and_then(|t| int_type_bounds(t));
                match (src, dst) {
                    (Some((slo, shi)), Some((dlo, dhi))) => {
                        range.clamp_to(slo, shi).wrap_to(dlo, dhi)
                    }
                    _ => IndexInterval::default(),
                }
            }
            Expr::Arena(e) => {
                self.check_expr(*e, decl, decls);
                IndexInterval::default()
            }
            _ => IndexInterval::default(),
        }
    }

    /// What the constraints say about `name`, as an `Expr::Id` lookup sees it.
    fn interval_of(&self, name: Name) -> IndexInterval {
        self.constraints.interval_of(name)
    }

    /// The facts behind a failed check on `expr`, whose interval is `iv`:
    /// that interval, and for a name the symbolic bounds recorded for it, or
    /// for a compound expression the interval of each name it reads.
    ///
    /// Empty during a dry run, whose errors are thrown away.
    fn expr_facts(
        &mut self,
        expr: ExprID,
        iv: IndexInterval,
        decl: &FuncDecl,
        decls: &DeclTable,
    ) -> Vec<String> {
        if self.dry_run {
            return vec![];
        }
        let arena = &decl.arena;
        let ty_of = |e: ExprID| decl.types.get(e).copied();
        let mut facts = vec![];
        let mut names = vec![];
        collect_names(expr, arena, &mut names);
        // A constant's value is right there in the source.
        if !(names.is_empty() && iv.min == iv.max) {
            facts.push(interval_fact(&arena[expr].pretty_print(arena, 0), iv, ty_of(expr)));
        }
        if let Some(name) = expr_constraint_name(expr, arena) {
            for b in self.len_bounds.iter().filter(|b| b.index == name) {
                facts.push(format!("{} < {}.len", name, b.array));
            }
            for b in self.var_bounds.iter().filter(|b| b.lo == name) {
                facts.push(format!("{} < {}", name, b.hi));
            }
        } else {
            for (name, e) in names {
                // As the check saw it: `a.len` of a sized array is its length.
                let iv = self.eval_pure(e, decl, decls);
                facts.push(interval_fact(&name, iv, ty_of(e)));
            }
        }
        facts
    }

    /// The interval of `expr`, leaving the checker's state as it was: an
    /// assignment or call in it isn't applied a second time.
    fn eval_pure(&mut self, expr: ExprID, decl: &FuncDecl, decls: &DeclTable) -> IndexInterval {
        let constraints = self.constraints.clone();
        let len_bounds = self.len_bounds.clone();
        let leq_len_bounds = self.leq_len_bounds.clone();
        let min_len_bounds = self.min_len_bounds.clone();
        let var_bounds = self.var_bounds.clone();
        let observed = self.observed.clone();
        let (vars, errors) = (self.vars.len(), self.errors.len());
        let index_sites = self.index_sites.len();
        let r = self.check_expr(expr, decl, decls);
        self.constraints = constraints;
        self.len_bounds = len_bounds;
        self.leq_len_bounds = leq_len_bounds;
        self.min_len_bounds = min_len_bounds;
        self.var_bounds = var_bounds;
        self.observed = observed;
        self.vars.truncate(vars);
        self.errors.truncate(errors);
        self.index_sites.truncate(index_sites);
        r
    }

    /// What is known about the length of the array or slice `array_expr`.
    fn len_facts(&self, array_expr: ExprID, decl: &FuncDecl, decls: &DeclTable) -> Vec<String> {
        if self.dry_run {
            return vec![];
        }
        let label = decl.arena[array_expr].pretty_print(&decl.arena, 0);
        if let Some(n) = static_len(array_expr, decl, decls) {
            return vec![format!("{label}.len = {n}")];
        }
        let ty = (array_expr < decl.types.len()).then(|| decl.types[array_expr]);
        match ty.as_deref() {
            Some(Type::Array(_, ArraySize::Var(size))) => {
                vec![
                    format!("{label}.len = {size}"),
                    interval_fact(&size, self.interval_of(*size), Some(mk_type(Type::Int32))),
                ]
            }
            Some(Type::Slice(_)) => {
                let name = expr_constraint_name(array_expr, &decl.arena);
                let min_len = self
                    .min_len_bounds
                    .iter()
                    .filter(|b| Some(b.array) == name)
                    .map(|b| b.min_len)
                    .max();
                match min_len {
                    Some(k) => vec![format!("{label}.len >= {k}")],
                    None => vec![format!("{label}.len: no bounds known")],
                }
            }
            _ => vec![],
        }
    }

    /// Whether the facts contradict each other for some variable in scope (a
    /// local, a parameter or a global, or a field of one), so the code being
    /// checked can't run. Facts left about a name that's out of scope say
    /// nothing about whether this code runs.
    fn contradictory(&self) -> bool {
        self.constraints.any_contradictory_where(|name| {
            let root = match name.split_once('.') {
                Some((root, _)) => Name::str(root),
                None => name,
            };
            self.vars.iter().any(|v| v.name == root)
                || self.fn_params.contains(&root)
                || self.global_names.contains(&root)
        })
    }

    /// Record that `name` lies in `ival`.
    fn add_interval(&mut self, name: Name, ival: IndexInterval) {
        let min = (ival.min != i64::MIN).then_some(ival.min);
        let max = (ival.max != i64::MAX).then_some(ival.max);
        if min.is_some() || max.is_some() {
            self.add(name, min, max);
        }
        if ival.non_zero {
            self.add_non_zero(name);
        }
    }

    /// Whether a local or parameter named `name` hides the global of that name.
    fn shadowed(&self, name: Name) -> bool {
        self.vars.iter().any(|v| v.name == name) || self.fn_params.contains(&name)
    }

    /// Record what the global `name` holds here, if it has an invariant
    /// being inferred (see `infer_global_invariants`).
    fn observe_global(&mut self, name: Name) {
        if self.dry_run
            || !self.global_invariants.contains_key(&name)
            || self.shadowed(name)
            || self.contradictory()
        {
            return;
        }
        let ival = self.interval_of(name);
        self.observed
            .entry(name)
            .and_modify(|o| *o = enclose(*o, ival))
            .or_insert(ival);
    }

    /// Record what every global with an invariant holds here: a point where
    /// another function can see them, or the program can be stopped.
    fn observe_globals(&mut self) {
        if self.dry_run {
            return;
        }
        for i in 0..self.invariant_names.len() {
            self.observe_global(self.invariant_names[i]);
        }
    }

    /// Record what the globals hold before the call to `callee`. Outside the
    /// init entry that's every global: the callee sees them, and the program
    /// can be stopped inside it. In the init entry the program is never
    /// stopped and then run again, so only the callee's entry matters, and
    /// it assumes the invariants only of the globals it can name (or a
    /// lambda in the init entry can, which the call might reach).
    fn observe_call(&mut self, callee: ExprID, decl: &FuncDecl) {
        if !self.in_init {
            return self.observe_globals();
        }
        let local = |s: &Self, n: &Name| s.vars.iter().any(|v| v.name == *n) || s.fn_params.contains(n);
        let names: Option<Vec<Name>> = match &decl.arena[callee] {
            // A builtin sees only its arguments.
            Expr::Id(n) if !local(self, n) && !self.declared.contains(n) => Some(vec![]),
            Expr::Id(n) if !local(self, n) && !self.global_names.contains(n) => self
                .call_mentions
                .get(n)
                .and_then(|m| m.as_ref())
                .map(|m| m.iter().copied().collect()),
            // Its body is checked here, as part of the init entry.
            Expr::Lambda { .. } => Some(vec![]),
            _ => None,
        };
        match names {
            Some(names) => {
                for name in names.into_iter().chain(self.init_lambda_mentions.clone()) {
                    self.observe_global(name);
                }
            }
            None => self.observe_globals(),
        }
    }

    /// Assume the invariants of those of `names` that have one, at a point
    /// where they hold: on entry, or after a call that can assign them.
    fn assume_global_invariants(&mut self, names: &[Name]) {
        for name in names {
            if let Some(ival) = self.global_invariants.get(name).copied() {
                if !self.shadowed(*name) {
                    self.add_interval(*name, ival);
                }
            }
        }
    }

    /// After a loop that may assign `assigned` (which held `entry` before
    /// it), bring back what's still known about each global with an
    /// invariant that only calls in `code` can assign: it holds what it held
    /// before the loop, or what a call left, which is its invariant. This
    /// matters when the loop isn't checked to find its own invariant, as
    /// for a loop nested in one whose invariant is being found.
    fn keep_globals_only_calls_assign(
        &mut self,
        assigned: &[Name],
        entry: &[IndexInterval],
        code: &[ExprID],
        arena: &ExprArena,
    ) {
        let mut direct = Vec::new();
        for e in code {
            Self::collect_assigned_vars(*e, arena, &mut direct);
        }
        for (name, before) in assigned.iter().zip(entry) {
            let Some(inv) = self.global_invariants.get(name).copied() else { continue };
            if !direct.contains(name) && !self.shadowed(*name) {
                self.add_interval(*name, enclose(*before, inv));
            }
        }
    }

    /// Whether `body` can `break` out of the loop it is the body of: a
    /// `break` that isn't inside a nested loop or a lambda.
    fn breaks_out(body: ExprID, arena: &ExprArena) -> bool {
        match &arena[body] {
            Expr::Break => true,
            Expr::While(..) | Expr::For { .. } | Expr::Lambda { .. } => false,
            e => e.subexprs().into_iter().any(|c| Self::breaks_out(c, arena)),
        }
    }

    /// Check the body of a loop that assigns `assigned`. `enter` adds what
    /// holds at the start of every iteration: the loop condition, or the
    /// loop variable's range.
    ///
    /// The body can see values that earlier iterations left in `assigned`, so
    /// it's checked against a loop invariant for their intervals, found by
    /// iterating to a fixpoint from the pre-loop intervals: each pass checks
    /// the body (with errors discarded), joins the intervals at its end and at
    /// each `continue` into the invariant, and widens any bound that grew to
    /// infinity so that it converges. Relational facts (`i < a.len`, `i < n`)
    /// about `assigned` are dropped; `enter` can bring them back.
    ///
    /// The state afterwards is the state before. The caller still has to
    /// forget `assigned` for the code after the loop: a `break` can leave
    /// them outside the invariant.
    fn check_loop_body(
        &mut self,
        assigned: &[Name],
        enter: &dyn Fn(&mut Self),
        body: ExprID,
        decl: &FuncDecl,
        decls: &DeclTable,
    ) -> Option<Vec<IndexInterval>> {
        // A pass looking for an outer loop's invariant only needs the state
        // after this loop, which is the state before it minus `assigned` —
        // what the caller leaves. Skipping the body keeps nested loops from
        // multiplying the passes.
        if self.dry_run {
            return None;
        }

        let saved_vars = self.vars.len();
        let saved_constraints = self.constraints.clone();
        let saved_len_bounds = self.len_bounds.clone();
        let saved_leq_len_bounds = self.leq_len_bounds.clone();
        let saved_min_len_bounds = self.min_len_bounds.clone();
        let saved_var_bounds = self.var_bounds.clone();
        let restore = |s: &mut Self| {
            s.vars.truncate(saved_vars);
            s.constraints = saved_constraints.clone();
            s.len_bounds = saved_len_bounds.clone();
            s.leq_len_bounds = saved_leq_len_bounds.clone();
            s.min_len_bounds = saved_min_len_bounds.clone();
            s.var_bounds = saved_var_bounds.clone();
        };
        let start = |s: &mut Self, inv: &[IndexInterval]| {
            s.forget_all(assigned);
            for (name, ival) in assigned.iter().zip(inv) {
                s.add_interval(*name, *ival);
            }
            // The program can be stopped at a loop's back edge, and the
            // head's state covers every back edge. Not in the init entry,
            // after which a stopped program never runs again.
            if !s.in_init {
                s.observe_globals();
            }
            enter(s);
        };
        let run_body = |s: &mut Self| -> Vec<Vec<IndexInterval>> {
            s.loop_frames.push((assigned.to_vec(), vec![]));
            s.check_expr(body, decl, decls);
            let (_, mut states) = s.loop_frames.pop().unwrap();
            states.push(assigned.iter().map(|n| s.interval_of(*n)).collect());
            states
        };

        // Every pass but the last grows a bound for the first time (only in
        // the first half), widens one to infinity or drops a non-zero fact, so
        // 5 * assigned.len() + 1 passes always reach the fixpoint. Most loops take two or three; cap
        // it to keep big loop bodies cheap. Past the cap, nothing is known.
        let max_passes = (5 * assigned.len() + 1).min(12);
        let entry: Vec<IndexInterval> = assigned.iter().map(|n| self.interval_of(*n)).collect();
        let mut inv = entry.clone();
        // The intervals the loop head can see starting from `inv`: what it
        // holds on entry, joined with what one pass of the body leaves at its
        // end and at each `continue`.
        let head = |s: &mut Self, inv: &[IndexInterval]| -> Vec<IndexInterval> {
            restore(s);
            start(s, inv);
            let mut next = entry.clone();
            for state in run_body(s) {
                for (n, st) in next.iter_mut().zip(state) {
                    *n = enclose(*n, st);
                }
            }
            next
        };
        let errors = self.errors.len();
        let index_sites = self.index_sites.len();
        self.dry_run = true;
        let mut converged = false;
        let mut reached = Vec::new();
        let mut grew = vec![(false, false); assigned.len()];
        for pass in 0..max_passes {
            reached = head(self, &inv);
            let next: Vec<IndexInterval> =
                inv.iter().zip(&reached).map(|(i, r)| enclose(*i, *r)).collect();
            if next == inv {
                converged = true;
                break;
            }
            // Widen: a bound that moved again keeps moving, as far as we
            // know. The first time it moves, take the new bound: a variable
            // the body sets from something bounded (`o = s` for a loop
            // variable `s`) gets there in one step, and widening it would
            // lose a bound narrowing can't get back when some path through
            // the body leaves it alone. Past half the passes, widen at once,
            // so a loop that needs many passes still settles within them.
            let delay = pass < max_passes / 2;
            for ((i, n), (min_grew, max_grew)) in inv.iter_mut().zip(next).zip(&mut grew) {
                *min_grew |= !delay;
                *max_grew |= !delay;
                if n.min < i.min {
                    i.min = if *min_grew { i64::MIN } else { n.min };
                    *min_grew = true;
                }
                if n.max > i.max {
                    i.max = if *max_grew { i64::MAX } else { n.max };
                    *max_grew = true;
                }
                i.non_zero &= n.non_zero;
            }
        }
        // Widening overshoots: `o = 3` in a loop from `o = 0` grows `o`'s max
        // once and is widened to infinity, though the head only ever sees
        // [0, 3]. Narrow it back: `reached` is what the head can see from
        // `inv`, which is no wider. It's an invariant too if one more pass
        // from it stays inside it; take it only then, so this is sound even
        // where the checker isn't monotone.
        if converged {
            for _ in 0..3 {
                let candidate = std::mem::take(&mut reached);
                if candidate == inv {
                    break;
                }
                reached = head(self, &candidate);
                let inductive = reached.iter().zip(&candidate).all(|(r, c)| {
                    c.min <= r.min && r.max <= c.max && (r.non_zero || !c.non_zero)
                });
                if !inductive {
                    break;
                }
                inv = candidate;
            }
        }
        self.dry_run = false;
        self.errors.truncate(errors);
        self.index_sites.truncate(index_sites);
        if !converged {
            inv = vec![IndexInterval::default(); assigned.len()];
        }

        restore(self);
        start(self, &inv);
        run_body(self);
        restore(self);
        converged.then_some(inv)
    }

    /// Check a lambda body. Parameters shadow any captured variable of the
    /// same name; `call_args` supplies the argument intervals (and the
    /// argument expressions, for symbolic length bounds) when the lambda is
    /// called directly at a known call site, and is `None` at the definition
    /// site, where the arguments are unknown.
    fn check_lambda_body(
        &mut self,
        lambda_expr: ExprID,
        params: &[Param],
        body: ExprID,
        call_args: Option<(&[ExprID], &[IndexInterval])>,
        decl: &FuncDecl,
        decls: &DeclTable,
    ) {
        let saved_vars = self.vars.clone();
        let saved_constraints = self.constraints.clone();
        let saved_len_bounds = self.len_bounds.clone();
        let saved_leq_len_bounds = self.leq_len_bounds.clone();
        let saved_min_len_bounds = self.min_len_bounds.clone();
        let saved_var_bounds = self.var_bounds.clone();

        // Lambda params are usually unannotated, so recover their types from
        // the solved function type of the lambda expression.
        let solved_param_tys = if lambda_expr < decl.types.len() {
            match &*decl.types[lambda_expr] {
                Type::Func(dom, _) => match &**dom {
                    Type::Tuple(tys) => tys.clone(),
                    _ => vec![*dom],
                },
                _ => vec![],
            }
        } else {
            vec![]
        };

        // A lambda that isn't invoked right here runs at some unknown later
        // point, so any capture the enclosing function assigns to — before or
        // after the definition, including from inside this body — may hold a
        // different value by then. Drop what we know about those. An
        // immediately-invoked lambda is exempt: the definition site *is* the
        // call site, so the current state is exact.
        // A lambda that isn't called here can run later, outside the init
        // entry.
        let saved_in_init = self.in_init;
        if call_args.is_none() {
            self.in_init = false;
        }
        if call_args.is_none() {
            // With their fields: a whole reference parameter is in there
            // when a global it may alias is assigned.
            let fn_assigned = self.fn_assigned.clone();
            self.forget_all(&fn_assigned);
            // It runs from a call, where the globals hold their invariants.
            let names = self.invariant_names.clone();
            self.assume_global_invariants(&names);
        }

        let saved_ref_params = self.ref_params.clone();
        for (i, param) in params.iter().enumerate() {
            let ty = param.ty.or_else(|| solved_param_tys.get(i).copied());
            let is_u32 = ty == Some(mk_type(Type::UInt32));
            if ty.map_or(true, |ty| matches!(*ty, Type::Reference(_))) {
                self.ref_params.push(param.name);
            }

            // The param shadows any captured variable of the same name.
            self.forget(param.name);
            self.vars.push(Var {
                name: param.name,
                ty: ty.unwrap_or_else(|| mk_type(Type::Void)),
            });

            let arg = call_args.and_then(|(exprs, ivals)| Some((exprs.get(i)?, ivals.get(i)?)));
            match arg {
                Some((arg_expr, ival)) => {
                    let mut min = (ival.min != i64::MIN).then_some(ival.min);
                    let max = (ival.max != i64::MAX).then_some(ival.max);
                    if is_u32 {
                        min = Some(min.unwrap_or(0).max(0));
                    }
                    self.add(param.name, min, max);
                    if ival.non_zero {
                        self.add_non_zero(param.name);
                    }
                    // The param inherits the argument's symbolic length bounds.
                    // Read these from the live state, not the entry snapshot:
                    // `forget` above has already stripped bounds naming an
                    // array that this param shadows, and bounds pushed for an
                    // earlier param should propagate.
                    if let Expr::Id(arg_name) = &decl.arena[*arg_expr] {
                        let inherited: Vec<_> = self
                            .len_bounds
                            .iter()
                            .filter(|b| b.index == *arg_name)
                            .map(|b| b.array)
                            .collect();
                        for array in inherited {
                            self.len_bounds.push(LenBound {
                                index: param.name,
                                array,
                            });
                        }
                    }
                }
                None if is_u32 => self.add(param.name, Some(0), None),
                None => self.add(param.name, None, None),
            }
        }

        // A `return` in the body returns from the lambda.
        let saved_returns = self.returns.take();
        self.check_expr(body, decl, decls);
        self.returns = saved_returns;
        // Its caller assumes the invariants of what it assigns once it
        // returns. (Called in place in the init entry, it returns to code
        // that keeps knowing what it left.)
        if !self.in_init {
            self.observe_globals();
        }
        self.in_init = saved_in_init;
        self.ref_params = saved_ref_params;

        self.vars = saved_vars;
        self.constraints = saved_constraints;
        self.len_bounds = saved_len_bounds;
        self.leq_len_bounds = saved_leq_len_bounds;
        self.min_len_bounds = saved_min_len_bounds;
        self.var_bounds = saved_var_bounds;

        // Assignments in the body take effect whenever the lambda is called,
        // which we can't pin down, so conservatively drop what we knew about
        // the variables it writes to.
        self.invalidate_assigned(body, decl);
    }

    /// Check if every assignment to `var_name` in the expression tree is of the
    /// form `var_name = var_name + 1` (monotonic increment by 1). Returns false
    /// if the variable is assigned in any other way.
    ///
    /// Walks the whole tree, like `collect_assigned_vars`: the two have to
    /// agree about where an assignment can hide, or the loop-exit min bound
    /// gets handed back on the strength of an increment that isn't the only
    /// write.
    fn is_monotonic_increment(var_name: Name, expr: ExprID, arena: &ExprArena) -> bool {
        if let Expr::Binop(Binop::Assign, lhs, rhs) = &arena[expr] {
            if let Expr::Id(name) = &arena[*lhs] {
                if *name == var_name {
                    // Check rhs is `var_name + 1`
                    if let Expr::Binop(Binop::Plus, plus_lhs, plus_rhs) = &arena[*rhs] {
                        let lhs_is_var = matches!(&arena[*plus_lhs], Expr::Id(n) if *n == var_name);
                        let rhs_is_one = matches!(&arena[*plus_rhs], Expr::Int(1, _));
                        return lhs_is_var && rhs_is_one;
                    }
                    return false; // Some other assignment to var_name
                }
            }
        }
        arena[expr]
            .subexprs()
            .iter()
            .all(|child| Self::is_monotonic_increment(var_name, *child, arena))
    }

    /// Whether `var_name` holds the value of `start_name` when the `for`
    /// loop `for_expr` starts: the statement right before the loop in its
    /// block is `var var_name = start_name`. Nothing runs in between, and
    /// the declaration runs again before every run of the loop.
    fn holds_start_on_entry(
        var_name: Name,
        start_name: Name,
        for_expr: ExprID,
        arena: &ExprArena,
    ) -> bool {
        arena.exprs.iter().any(|e| {
            let Expr::Block(stmts) = e else {
                return false;
            };
            stmts.windows(2).any(|w| {
                w[1] == for_expr
                    && matches!(&arena[w[0]], Expr::Var(n, Some(init), _)
                        if *n == var_name
                            && matches!(&arena[*init], Expr::Id(s) if *s == start_name))
            })
        })
    }

    /// The type of `var_name` at an assignment to it inside `expr`.
    fn assigned_type(var_name: Name, expr: ExprID, decl: &FuncDecl) -> Option<TypeID> {
        if let Expr::Binop(Binop::Assign, lhs, _) = &decl.arena[expr] {
            if matches!(&decl.arena[*lhs], Expr::Id(n) if *n == var_name) {
                return decl.types.get(*lhs).copied();
            }
        }
        decl.arena[expr]
            .subexprs()
            .into_iter()
            .find_map(|child| Self::assigned_type(var_name, child, decl))
    }

    /// How many times `var_name` can be assigned in one evaluation of `expr`:
    /// the number of assignments to it, or `None` if one is inside a loop or
    /// lambda, which can run it any number of times.
    fn assignments_per_run(var_name: Name, expr: ExprID, arena: &ExprArena) -> Option<usize> {
        let repeats = matches!(
            &arena[expr],
            Expr::While(..) | Expr::For { .. } | Expr::Lambda { .. }
        );
        let mut count = 0;
        if let Expr::Binop(Binop::Assign, lhs, _) = &arena[expr] {
            if matches!(&arena[*lhs], Expr::Id(n) if *n == var_name) {
                count += 1;
            }
        }
        for child in arena[expr].subexprs() {
            let n = Self::assignments_per_run(var_name, child, arena)?;
            if repeats && n > 0 {
                return None;
            }
            count += n;
        }
        Some(count)
    }

    /// Collect all variable names that are assigned (via `=`) inside an
    /// expression tree.
    ///
    /// Walks every subexpression, including lambda bodies, initializers and
    /// call arguments — an assignment nested in any of those still happens, and
    /// missing one would leave a stale constraint in place.
    fn collect_assigned_vars(expr: ExprID, arena: &ExprArena, out: &mut Vec<Name>) {
        if let Expr::Binop(Binop::Assign, lhs, _) = &arena[expr] {
            if let Expr::Id(name) = &arena[*lhs] {
                out.push(*name);
            }
        }
        for child in arena[expr].subexprs() {
            Self::collect_assigned_vars(child, arena, out);
        }
    }

    /// The facts that narrowing adds and assignment removes, to set aside
    /// and restore around an expression checked under other facts.
    fn narrowing_state(&self) -> NarrowingState {
        NarrowingState {
            constraints: self.constraints.clone(),
            len_bounds: self.len_bounds.clone(),
            leq_len_bounds: self.leq_len_bounds.clone(),
            min_len_bounds: self.min_len_bounds.clone(),
            var_bounds: self.var_bounds.clone(),
        }
    }

    fn set_narrowing_state(&mut self, state: NarrowingState) {
        self.constraints = state.constraints;
        self.len_bounds = state.len_bounds;
        self.leq_len_bounds = state.leq_len_bounds;
        self.min_len_bounds = state.min_len_bounds;
        self.var_bounds = state.var_bounds;
    }

    /// Every variable (or struct field, as a compound `h.index` name) whose
    /// value can change while `expr` is evaluated: the targets of `=`
    /// anywhere in the tree, plus whatever its calls can assign — see
    /// `collect_call_assigned`.
    fn collect_may_assign(&self, expr: ExprID, decl: &FuncDecl, out: &mut Vec<Name>) {
        if let Expr::Binop(Binop::Assign, lhs, _) = &decl.arena[expr] {
            if let Some(name) = expr_constraint_name(*lhs, &decl.arena) {
                out.push(name);
                self.push_aliases(name, out);
            } else {
                self.push_element_aliases(*lhs, decl, out);
            }
        }
        for child in decl.arena[expr].subexprs() {
            self.collect_may_assign(child, decl, out);
        }
        self.collect_call_assigned_here(expr, decl, out);
    }

    /// The variables the calls in `expr` can assign: for a call by name to a
    /// function, the globals in its `call_summaries` entry; for any other
    /// call, every global some function assigns. In both cases only globals
    /// not shadowed by a local, plus `lambda_assigned` and every variable
    /// passed to a reference parameter.
    fn collect_call_assigned(&self, expr: ExprID, decl: &FuncDecl, out: &mut Vec<Name>) {
        for child in decl.arena[expr].subexprs() {
            self.collect_call_assigned(child, decl, out);
        }
        self.collect_call_assigned_here(expr, decl, out);
    }

    fn collect_call_assigned_here(&self, expr: ExprID, decl: &FuncDecl, out: &mut Vec<Name>) {
        let Expr::Call(callee, args) = &decl.arena[expr] else {
            return;
        };
        // A builtin (named directly, with no declaration of that name) only
        // touches its reference arguments.
        let builtin = matches!(&decl.arena[*callee], Expr::Id(n)
            if !self.vars.iter().any(|v| v.name == *n) && !self.declared.contains(n));
        // A call by name to a declared function assigns what its summary
        // says; any other call, every global some function assigns.
        let summary = match &decl.arena[*callee] {
            Expr::Id(n) if !self.vars.iter().any(|v| v.name == *n) => {
                self.call_summaries.get(n).and_then(|s| s.as_ref())
            }
            _ => None,
        };
        let candidates: Box<dyn Iterator<Item = &Name>> = match summary {
            Some(set) => Box::new(set.iter()),
            None => Box::new(self.globals.iter().flatten()),
        };
        let mut candidates = candidates.peekable();
        // A global a local hides here can still be assigned, and a
        // reference parameter may alias it.
        let assigns_global = !builtin && candidates.peek().is_some();
        let globals = candidates.filter(|g| !self.vars.iter().any(|v| v.name == **g));
        let mut assigned: Vec<Name> =
            globals.chain(&self.lambda_assigned).filter(|_| !builtin).copied().collect();
        for arg in ref_args(*callee, args, decl) {
            if let Some(name) = expr_constraint_name(arg, &decl.arena) {
                assigned.push(name);
            } else {
                self.push_element_aliases(arg, decl, out);
            }
        }
        if assigns_global {
            assigned.extend(self.ref_params.iter().copied());
        }
        for name in assigned {
            if !out.contains(&name) {
                out.push(name);
            }
            self.push_aliases(name, out);
        }
    }

    /// What the assignments in `expr` may change besides their targets,
    /// through aliasing (see `push_aliases` and `push_element_aliases`).
    fn collect_alias_assigned(&self, expr: ExprID, decl: &FuncDecl, out: &mut Vec<Name>) {
        if let Expr::Binop(Binop::Assign, lhs, _) = &decl.arena[expr] {
            match expr_constraint_name(*lhs, &decl.arena) {
                Some(name) => self.push_aliases(name, out),
                None => self.push_element_aliases(*lhs, decl, out),
            }
        }
        for child in decl.arena[expr].subexprs() {
            self.collect_alias_assigned(child, decl, out);
        }
    }

    /// Push onto `out` what else a write to `name` (a variable, or a field
    /// as a compound `h.index` name) may change. A reference parameter can
    /// alias a global or another reference parameter, so a write to a
    /// global or through a reference parameter may change every reference
    /// parameter, and a write through one may change every global. Except a
    /// global with an invariant: `trackable_globals` leaves out any global
    /// passed to a reference parameter, so none can alias one.
    fn push_aliases(&self, name: Name, out: &mut Vec<Name>) {
        let root = Name::str(name.split('.').next().unwrap_or(&name));
        let via_ref = self.ref_params.contains(&root);
        let global = !via_ref && self.global_names.contains(&root) && !self.shadowed(root);
        if !via_ref && !global {
            return;
        }
        let mut push = |n: Name| {
            if !out.contains(&n) {
                out.push(n);
            }
        };
        // A write to a field leaves the other fields of its root alone.
        for &p in self.ref_params.iter().filter(|p| **p != root) {
            push(p);
        }
        if via_ref {
            for &g in &self.global_names {
                if g != root && !self.shadowed(g) && !self.global_invariants.contains_key(&g) {
                    push(g);
                }
            }
        }
    }

    /// Push onto `out` what else a write to `place`, a place with no
    /// constraint name (an element, like `a[i]` or `a[i].x`), may change: a
    /// reference parameter can alias an element of a global array, or of an
    /// array a parameter refers to (a slice or a reference), so a write to
    /// one may change every reference parameter. (Element values aren't
    /// tracked, so a write through a reference parameter changes nothing
    /// known about an element.)
    fn push_element_aliases(&self, place: ExprID, decl: &FuncDecl, out: &mut Vec<Name>) {
        let Some(root) = place_root(place, &decl.arena) else { return };
        let global = self.global_names.contains(&root) && !self.shadowed(root);
        // A local whose type holds no slice or reference holds its own
        // elements. Anything else (a struct, say) might refer to others.
        fn owns_elements(ty: TypeID) -> bool {
            match &*ty {
                Type::Array(elem, _) => owns_elements(*elem),
                Type::Tuple(tys) => tys.iter().all(|t| owns_elements(*t)),
                t => int_type_bounds(t).is_some()
                    || matches!(t, Type::Bool | Type::Float32 | Type::Float64 | Type::Float32x4),
            }
        }
        let param = decl.params.iter().any(|p| p.name == root) || self.ref_params.contains(&root);
        let local = self.vars.iter().rev().find(|v| v.name == root);
        let own = !param && local.is_some_and(|v| owns_elements(v.ty));
        if own || (!global && !param && local.is_none()) {
            return;
        }
        for &p in self.ref_params.iter().filter(|p| **p != root) {
            if !out.contains(&p) {
                out.push(p);
            }
        }
    }

    /// Forget what we know about every variable `expr` can assign. Before a
    /// loop body, this leaves only facts that hold on every iteration; after
    /// a loop or a lambda, it drops facts the body may have falsified.
    fn invalidate_assigned(&mut self, expr: ExprID, decl: &FuncDecl) -> Vec<Name> {
        let mut assigned = Vec::new();
        self.collect_may_assign(expr, decl, &mut assigned);
        self.forget_all(&assigned);
        assigned
    }

    /// Inject constraints from top-level `assume` declarations.
    /// Uses a temporary FuncDecl so `match_expr` can access the assume's arena.
    fn inject_global_assumes(&mut self, decls: &DeclTable) {
        // Every top-level assume is named `__assume`, so `find` gives them all
        // without scanning every decl, which would be quadratic in the number
        // of functions.
        for decl in decls.find(Name::str("__assume")) {
            if let Decl::Assume { arena, cond } = decl {
                let tmp = FuncDecl {
                    name: Name::str("__assume"),
                    typevars: vec![],
                    size_vars: vec![],
                    params: vec![],
                    body: None,
                    ret: mk_type(Type::Void),
                    constraints: vec![],
                    requires: vec![],
                    loc: test_loc(),
                    arena: arena.clone(),
                    types: vec![],
                    closure_vars: vec![],
                    proven_indices: Vec::new(),
                    checked_requires: Vec::new(),
                    is_extern: false,
                };
                self.match_expr(*cond, &tmp, decls);
                self.propagate_len_bounds();
            }
        }
    }

    /// The function a call by name to `callee_expr` with `nargs` arguments
    /// calls, found as the type checker found it: the one declaration of
    /// that name and arity whose type, with fresh type variables, unifies
    /// with the function type recorded for the callee expression. That
    /// allows for generic instantiation and for an array passed where the
    /// parameter is a slice, which the recorded type shows as the array.
    ///
    /// If no single declaration fits, `Err` holds every function of that
    /// name and arity (possibly none): any of them may be the callee.
    fn resolve_callee<'a>(
        callee_expr: ExprID,
        nargs: usize,
        caller: &FuncDecl,
        decls: &'a DeclTable,
    ) -> Result<&'a FuncDecl, Vec<&'a FuncDecl>> {
        let Expr::Id(callee_name) = &caller.arena[callee_expr] else {
            return Err(vec![]);
        };
        let candidates: Vec<&FuncDecl> = decls
            .find(*callee_name)
            .into_iter()
            .filter_map(|d| match d {
                Decl::Func(f) if f.params.len() == nargs => Some(f),
                _ => None,
            })
            .collect();
        let fits: Vec<&FuncDecl> = match caller.types.get(callee_expr).copied() {
            Some(cty) => candidates
                .iter()
                .copied()
                .filter(|f| {
                    // Fresh variables numbered far from any the checker made,
                    // so they can't collide with one left in `cty`.
                    let mut next_anon = usize::MAX / 2;
                    let fty = f.ty().fresh(&mut next_anon);
                    unify_succeeds(cty, fty, &mut Instance::new())
                })
                .collect(),
            None => candidates.clone(),
        };
        match fits[..] {
            [f] => Ok(f),
            _ => Err(candidates),
        }
    }

    /// The interval of what the call `call_expr` returns, given its
    /// arguments' intervals `arg_ivals`, for a call by name to a function
    /// returning an integer: the callee's body is checked with its parameters
    /// holding the arguments' intervals (errors discarded), and the result is
    /// the join of what it can return. Unknown for anything else, a call
    /// that would recurse, or one nested too deeply in other such calls.
    ///
    /// The callee starts from what any function starts from, the globals'
    /// invariants, and those hold at the call (they're observed there).
    fn call_result(
        &mut self,
        callee_expr: ExprID,
        args: &[ExprID],
        arg_ivals: &[IndexInterval],
        call_expr: ExprID,
        caller: &FuncDecl,
        decls: &DeclTable,
    ) -> IndexInterval {
        const MAX_DEPTH: usize = 4;
        let Expr::Id(name) = &caller.arena[callee_expr] else {
            return IndexInterval::default();
        };
        // A local, a parameter or a global holding a function value isn't
        // the declared function.
        if self.shadowed(*name) || self.global_names.contains(name) {
            return IndexInterval::default();
        }
        let Some(ret_bounds) = caller.types.get(call_expr).and_then(|t| int_type_bounds(t)) else {
            return IndexInterval::default();
        };
        let Ok(callee) = Self::resolve_callee(callee_expr, args.len(), caller, decls) else {
            return IndexInterval::default();
        };
        let ptr = callee as *const FuncDecl;
        if callee.body.is_none()
            || !callee.size_vars.is_empty()
            || !callee.typevars.is_empty()
            || self.active_calls.len() >= MAX_DEPTH
            || self.active_calls.contains(&ptr)
        {
            return IndexInterval::default();
        }
        let key = (ptr, arg_ivals.to_vec());
        if let Some(r) = self.call_results.get(&key) {
            return *r;
        }

        let mut sub = SafetyChecker::new();
        sub.global_names = self.global_names.clone();
        sub.globals = self.globals.clone();
        sub.call_summaries = self.call_summaries.clone();
        sub.declared = self.declared.clone();
        sub.global_invariants = self.global_invariants.clone();
        sub.invariant_names = self.invariant_names.clone();
        sub.active_calls = self.active_calls.clone();
        sub.active_calls.push(ptr);
        sub.call_results = std::mem::take(&mut self.call_results);
        let r = sub.check_fn_body(callee, decls, Some(arg_ivals)).clamp_to(ret_bounds.0, ret_bounds.1);
        self.call_results = std::mem::take(&mut sub.call_results);
        self.call_results.insert(key, r);
        r
    }

    /// Check that all `require` clauses on the callee hold at this call site.
    /// Reports a SafetyError for any clause that cannot be proved.
    ///
    /// Resolves the callee as `resolve_callee` does. If it can't tell which
    /// function is called, the clauses of every function of that name and
    /// arity must hold. A call of a local or global holding a function value
    /// isn't a call of a declared function, so it has none to check; nor does
    /// an unresolved call in a generic function, which is checked again in
    /// each of its instantiations (`Compiler::specialize`), where its types
    /// are concrete.
    fn check_call_requires(
        &mut self,
        callee_expr: ExprID,
        args: &[ExprID],
        arg_ivals: &[IndexInterval],
        call_expr: ExprID,
        caller: &FuncDecl,
        decls: &DeclTable,
    ) {
        if let Expr::Id(name) = &caller.arena[callee_expr] {
            if self.shadowed(*name) || self.global_names.contains(name) {
                return;
            }
        }
        match Self::resolve_callee(callee_expr, args.len(), caller, decls) {
            Ok(callee) => self.check_requires_of(callee, args, arg_ivals, call_expr, caller, decls),
            Err(_) if !caller.typevars.is_empty() => (),
            Err(candidates) => {
                for callee in candidates {
                    self.check_requires_of(callee, args, arg_ivals, call_expr, caller, decls);
                }
            }
        }
    }

    /// Check that the `require` clauses of `callee` hold at the call
    /// `call_expr`, with arguments `args` (see `check_call_requires`).
    fn check_requires_of(
        &mut self,
        callee: &FuncDecl,
        args: &[ExprID],
        arg_ivals: &[IndexInterval],
        call_expr: ExprID,
        caller: &FuncDecl,
        decls: &DeclTable,
    ) {
        if callee.requires.is_empty() {
            return;
        }

        // Build name -> caller-arg-ExprID substitution.
        let subst: Vec<(Name, ExprID)> = callee
            .params
            .iter()
            .zip(args)
            .map(|(p, &a)| (p.name, a))
            .collect();

        // Build size-var -> concrete-i64 substitution by matching declared
        // param types (which may contain `[T; N]` with a size variable N)
        // against the caller's resolved types for each arg.
        let mut size_subst: Vec<(Name, i64)> = vec![];
        for (param, &arg) in callee.params.iter().zip(args) {
            if let Some(pty) = param.ty {
                if arg < caller.types.len() {
                    let aty = caller.types[arg];
                    collect_size_subst(pty, aty, &mut size_subst);
                }
            }
        }

        // The clauses are about the values passed, but the state is the one
        // after every argument has run: note which a later one may change.
        let mut assigned: Vec<Name> = vec![];
        let mut call_args = vec![];
        for (&arg, &ival) in args.iter().zip(arg_ivals).rev() {
            let stale = expr_constraint_name(arg, &caller.arena)
                .is_some_and(|name| covered_by(&assigned, name));
            call_args.push((arg, ival, stale));
            self.collect_may_assign(arg, caller, &mut assigned);
            assigned.sort();
        }
        let saved_call_args = std::mem::replace(&mut self.call_args, call_args);

        for &req in &callee.requires {
            if !self.prove_at_call(req, callee, caller, &subst, &size_subst, decls) {
                let msg = format!(
                    "couldn't prove require clause `{}` for call to `{}`",
                    callee.arena.exprs[req].pretty_print(&callee.arena, 0),
                    *callee.name
                );
                let known = self.require_facts(req, callee, caller, &subst, &size_subst, decls);
                self.push_error(SafetyError {
                    location: caller.arena.locs[call_expr],
                    bounds: false,
                    divisor: false,
                    require_of: Some(RequireOf {
                        callee: callee.name,
                        clause: req,
                        caller: caller.name,
                    }),
                    message: msg,
                    known,
                });
            }
        }
        self.call_args = saved_call_args;
    }

    /// The interval of `arg`, an argument of the call whose `require` clauses
    /// are being checked. It covers both the value `arg` had when it was
    /// evaluated and the one it has once every argument has run, which is
    /// what a reference parameter sees.
    fn arg_interval(&mut self, arg: ExprID, caller: &FuncDecl, decls: &DeclTable) -> IndexInterval {
        let now = self.eval_pure(arg, caller, decls);
        match self.call_args.iter().find(|(a, ..)| *a == arg) {
            Some((_, then, _)) => enclose(*then, now),
            None => now,
        }
    }

    /// The facts behind a `require` clause that couldn't be proved at a call:
    /// the clause with the caller's arguments in place of the parameters,
    /// then what is known about each argument it mentions.
    fn require_facts(
        &mut self,
        req: ExprID,
        callee: &FuncDecl,
        caller: &FuncDecl,
        subst: &[(Name, ExprID)],
        size_subst: &[(Name, i64)],
        decls: &DeclTable,
    ) -> Vec<String> {
        if self.dry_run {
            return vec![];
        }
        let mut names = vec![];
        collect_names(req, &callee.arena, &mut names);
        let mut params: Vec<Name> = vec![];
        let mut sizes: Vec<String> = vec![];
        for (name, _) in names {
            if let Some((_, n)) = size_subst.iter().find(|(s, _)| *s == name) {
                sizes.push(format!("{name} = {n}"));
                continue;
            }
            let root = match name.split_once('.') {
                Some((root, _)) => Name::str(root),
                None => name,
            };
            if subst.iter().any(|(p, _)| *p == root) && !params.contains(&root) {
                params.push(root);
            }
        }
        if params.is_empty() && sizes.is_empty() {
            return vec![];
        }

        // Print the clause from a copy of the callee's arena in which each
        // parameter is renamed to the source of its argument.
        let mut arena = callee.arena.clone();
        for e in arena.exprs.iter_mut() {
            if let Expr::Id(name) = e {
                if let Some((_, arg)) = subst.iter().find(|(p, _)| p == name) {
                    let arg_expr = &caller.arena[*arg];
                    let text = arg_expr.pretty_print(&caller.arena, 0);
                    let atomic = matches!(
                        arg_expr,
                        Expr::Id(_)
                            | Expr::Int(..)
                            | Expr::Field(..)
                            | Expr::Call(..)
                            | Expr::ArrayIndex(..)
                    );
                    let text = if atomic { text } else { format!("({text})") };
                    *e = Expr::Id(Name::new(text.into()));
                }
            }
        }
        let mut facts = vec![format!("clause `{}`", arena[req].pretty_print(&arena, 0))];
        facts.extend(sizes);

        for param in params {
            let Some((_, arg)) = subst.iter().find(|(p, _)| *p == param) else {
                continue;
            };
            let arg = *arg;
            let ty = (arg < caller.types.len()).then(|| caller.types[arg]);
            match ty.as_deref() {
                Some(Type::Array(..) | Type::Slice(_)) => {
                    facts.extend(self.len_facts(arg, caller, decls));
                }
                Some(Type::Int32 | Type::UInt32 | Type::Int8 | Type::UInt8) => {
                    let iv = self.arg_interval(arg, caller, decls);
                    facts.extend(self.expr_facts(arg, iv, caller, decls));
                }
                _ => (),
            }
        }
        facts
    }

    /// Try to prove that the require expression `req` (in callee's arena)
    /// holds in the caller's current bound state, after substituting params
    /// for the corresponding caller argument expressions.
    ///
    /// Handles a small grammar of forms structurally:
    ///   - `x < y`, `x <= y`, `x < arr.len`, `x <= arr.len` (and swapped)
    ///       where the names are params or globals: consult the symbolic
    ///       facts, as an index check does (see `symbolic_fact_at_call`).
    ///   - `idx < arr.len`  where arr is a `[T; N]` param: compare idx's
    ///       interval against the concrete N derived from the caller's arg.
    ///   - `idx < N` where N is a size variable: same, via size_subst.
    ///   - `lhs < rhs`, `lhs > rhs`, `lhs <= rhs`, `lhs >= rhs`, `lhs != rhs`:
    ///       interval check, where a side that is a param takes its caller
    ///       argument's interval and any other side is evaluated in the callee.
    ///   - `lhs && rhs`: prove both.
    ///   - `true`: trivially provable.
    /// Anything else is conservatively unprovable.
    fn prove_at_call(
        &mut self,
        req: ExprID,
        callee: &FuncDecl,
        caller: &FuncDecl,
        subst: &[(Name, ExprID)],
        size_subst: &[(Name, i64)],
        decls: &DeclTable,
    ) -> bool {
        match &callee.arena[req] {
            Expr::True => true,
            Expr::Binop(Binop::And, lhs, rhs) => {
                self.prove_at_call(*lhs, callee, caller, subst, size_subst, decls)
                    && self.prove_at_call(*rhs, callee, caller, subst, size_subst, decls)
            }
            Expr::Binop(Binop::Less, lhs, rhs) => {
                self.prove_less_at_call(*lhs, *rhs, callee, caller, subst, size_subst, decls)
            }
            Expr::Binop(Binop::Greater, lhs, rhs) => {
                self.prove_less_at_call(*rhs, *lhs, callee, caller, subst, size_subst, decls)
            }
            Expr::Binop(Binop::Leq, lhs, rhs) => {
                let (li, ri) = self.side_intervals(*lhs, *rhs, callee, caller, subst, size_subst, decls);
                (li.max != i64::MAX && ri.min != i64::MIN && li.max <= ri.min)
                    || self.symbolic_fact_at_call(
                        *lhs, *rhs, false, callee, caller, subst, size_subst, decls,
                    )
            }
            Expr::Binop(Binop::Geq, lhs, rhs) => {
                let (li, ri) = self.side_intervals(*lhs, *rhs, callee, caller, subst, size_subst, decls);
                (li.min != i64::MIN && ri.max != i64::MAX && li.min >= ri.max)
                    || self.symbolic_fact_at_call(
                        *rhs, *lhs, false, callee, caller, subst, size_subst, decls,
                    )
            }
            Expr::Binop(Binop::NotEqual, lhs, rhs) => {
                // The two sides can't be equal if their intervals are disjoint.
                let (li, ri) = self.side_intervals(*lhs, *rhs, callee, caller, subst, size_subst, decls);
                (li.max != i64::MAX && ri.min != i64::MIN && li.max < ri.min)
                    || (ri.max != i64::MAX && li.min != i64::MIN && ri.max < li.min)
            }
            _ => false,
        }
    }

    /// The caller's name for the variable `e` (in the callee's arena) in a
    /// `require` clause: a parameter's argument, if that's a plain variable,
    /// or a global the caller doesn't shadow. None for an argument a later
    /// argument may have assigned: the caller's facts are about its new value.
    fn caller_name(
        &self,
        e: ExprID,
        callee: &FuncDecl,
        caller: &FuncDecl,
        subst: &[(Name, ExprID)],
        size_subst: &[(Name, i64)],
    ) -> Option<Name> {
        let Expr::Id(name) = &callee.arena[e] else {
            return None;
        };
        if let Some((_, arg)) = subst.iter().find(|(p, _)| p == name) {
            return match &caller.arena[*arg] {
                Expr::Id(arg_name)
                    if !self.call_args.iter().any(|(a, _, stale)| a == arg && *stale) =>
                {
                    Some(*arg_name)
                }
                _ => None,
            };
        }
        let global = self.global_names.contains(name)
            && !size_subst.iter().any(|(s, _)| s == name)
            && !self.shadowed(*name);
        global.then_some(*name)
    }

    /// Whether the caller's symbolic facts include `lhs < rhs`, or
    /// `lhs <= rhs` if not `strict` (both sides in the callee's arena), at a
    /// call. These are the facts that don't need either side to have a
    /// numeric range: `i < a.len`, `n <= a.len`, `i < n` and `a.len >= k`.
    #[allow(clippy::too_many_arguments)]
    fn symbolic_fact_at_call(
        &mut self,
        lhs: ExprID,
        rhs: ExprID,
        strict: bool,
        callee: &FuncDecl,
        caller: &FuncDecl,
        subst: &[(Name, ExprID)],
        size_subst: &[(Name, i64)],
        decls: &DeclTable,
    ) -> bool {
        let lo = self.caller_name(lhs, callee, caller, subst, size_subst);
        let Expr::Field(arr, field) = &callee.arena[rhs] else {
            let hi = self.caller_name(rhs, callee, caller, subst, size_subst);
            return match (lo, hi) {
                (Some(lo), Some(hi)) => self.var_bounds.iter().any(|b| b.lo == lo && b.hi == hi),
                _ => false,
            };
        };
        // A struct's own `len` field can be assigned, which doesn't drop the
        // length facts recorded for the struct's name.
        let is_array = matches!(
            callee.types.get(*arr).map(|t| &**t),
            Some(Type::Array(..) | Type::Slice(_))
        );
        if field.as_str() != "len" || !is_array {
            return false;
        }
        let Some(array) = self.caller_name(*arr, callee, caller, subst, size_subst) else {
            return false;
        };
        if let Some(lo) = lo {
            let known = |b: &LenBound| b.index == lo && b.array == array;
            if self.len_bounds.iter().any(known)
                || (!strict && self.leq_len_bounds.iter().any(known))
            {
                return true;
            }
        }
        let min_len = self
            .min_len_bounds
            .iter()
            .filter(|b| b.array == array)
            .map(|b| b.min_len)
            .max();
        let Some(min_len) = min_len else {
            return false;
        };
        let max = self.side_interval(lhs, callee, caller, subst, size_subst, decls).max;
        max < min_len || (!strict && max == min_len)
    }

    /// Prove `lhs < rhs` (both in the callee's arena) at a call. Shared by
    /// `<` and `>` (with its sides swapped).
    #[allow(clippy::too_many_arguments)]
    fn prove_less_at_call(
        &mut self,
        lhs: ExprID,
        rhs: ExprID,
        callee: &FuncDecl,
        caller: &FuncDecl,
        subst: &[(Name, ExprID)],
        size_subst: &[(Name, i64)],
        decls: &DeclTable,
    ) -> bool {
        let lookup =
            |n: &Name| -> Option<ExprID> { subst.iter().find(|(p, _)| p == n).map(|(_, a)| *a) };
        let size_lookup =
            |n: &Name| -> Option<i64> { size_subst.iter().find(|(s, _)| s == n).map(|(_, v)| *v) };

        if self.symbolic_fact_at_call(lhs, rhs, true, callee, caller, subst, size_subst, decls) {
            return true;
        }

        // Pattern: <param_idx> < <param_arr>.len
        if let (Expr::Id(idx_param), Expr::Field(arr_e, fld)) =
            (&callee.arena[lhs], &callee.arena[rhs])
        {
            if fld.as_str() == "len" {
                if let Expr::Id(arr_param) = &callee.arena[*arr_e] {
                    if let (Some(idx_arg), Some(arr_arg)) =
                        (lookup(idx_param), lookup(arr_param))
                    {
                        // Sized-array path: if the caller's arg is a
                        // fixed-size array, prove via interval check.
                        if let Some(k) = static_len(arr_arg, caller, decls) {
                            let li = self.arg_interval(idx_arg, caller, decls);
                            if li.max != i64::MAX && li.max < k {
                                return true;
                            }
                        }
                    }
                }
            }
        }
        // Pattern: <param> < <size_var>
        if let (Expr::Id(lhs_param), Expr::Id(rhs_id)) =
            (&callee.arena[lhs], &callee.arena[rhs])
        {
            if let (Some(la), Some(n_val)) = (lookup(lhs_param), size_lookup(rhs_id)) {
                let li = self.arg_interval(la, caller, decls);
                if li.max != i64::MAX && li.max < n_val {
                    return true;
                }
            }
        }
        // Fallback: interval comparison `lhs.max < rhs.min`.
        let (li, ri) = self.side_intervals(lhs, rhs, callee, caller, subst, size_subst, decls);
        li.max != i64::MAX && ri.min != i64::MIN && li.max < ri.min
    }

    /// The intervals of the two sides of a comparison in a `require` clause,
    /// at a call (see `side_interval`).
    #[allow(clippy::too_many_arguments)]
    fn side_intervals(
        &mut self,
        lhs: ExprID,
        rhs: ExprID,
        callee: &FuncDecl,
        caller: &FuncDecl,
        subst: &[(Name, ExprID)],
        size_subst: &[(Name, i64)],
        decls: &DeclTable,
    ) -> (IndexInterval, IndexInterval) {
        let li = self.side_interval(lhs, callee, caller, subst, size_subst, decls);
        let ri = self.side_interval(rhs, callee, caller, subst, size_subst, decls);
        (li, ri)
    }

    /// The interval of one side of a comparison in a `require` clause, at a
    /// call. A side that is a parameter takes its caller argument's interval.
    /// Any other side (a constant, arithmetic) is evaluated in the callee's
    /// arena, in a scratch copy of the caller's state in which each parameter
    /// it mentions holds its argument's interval, each size variable its
    /// value, and every other name (a caller local of the same name, say)
    /// is unknown, except a global the caller doesn't shadow. Nothing the
    /// evaluation records, errors included, outlives it.
    fn side_interval(
        &mut self,
        e: ExprID,
        callee: &FuncDecl,
        caller: &FuncDecl,
        subst: &[(Name, ExprID)],
        size_subst: &[(Name, i64)],
        decls: &DeclTable,
    ) -> IndexInterval {
        let arg_of = |n: Name| subst.iter().find(|(p, _)| *p == n).map(|(_, a)| *a);
        if let Expr::Id(name) = &callee.arena[e] {
            if let Some(arg) = arg_of(*name) {
                return self.arg_interval(arg, caller, decls);
            }
        }

        let mut names = vec![];
        collect_names(e, &callee.arena, &mut names);
        let mut roots: Vec<Name> = vec![];
        for (name, _) in names {
            let root = match name.split_once('.') {
                Some((root, _)) => Name::str(root),
                None => name,
            };
            if !roots.contains(&root) {
                roots.push(root);
            }
        }
        // The parameters' intervals, from the caller's state as it is.
        let bound: Vec<(Name, IndexInterval)> = roots
            .iter()
            .filter_map(|&r| arg_of(r).map(|a| (r, self.arg_interval(a, caller, decls))))
            .collect();

        let constraints = self.constraints.clone();
        let len_bounds = self.len_bounds.clone();
        let leq_len_bounds = self.leq_len_bounds.clone();
        let min_len_bounds = self.min_len_bounds.clone();
        let var_bounds = self.var_bounds.clone();
        let observed = self.observed.clone();
        let (vars, errors) = (self.vars.len(), self.errors.len());
        // An index in the side is visited here with this call's facts, which
        // say nothing about the clause in general: it mustn't count toward
        // `proven_indices`.
        let index_sites = self.index_sites.len();

        let unknown: Vec<Name> = roots
            .iter()
            .copied()
            .filter(|&r| {
                arg_of(r).is_some()
                    || size_subst.iter().any(|(s, _)| *s == r)
                    || !self.global_names.contains(&r)
                    || self.shadowed(r)
            })
            .collect();
        self.forget_all(&unknown);
        for (name, ival) in bound {
            self.add_interval(name, ival);
        }
        for &(name, n) in size_subst {
            if roots.contains(&name) {
                self.add(name, Some(n), Some(n));
            }
        }
        let r = self.check_expr(e, callee, decls);

        self.constraints = constraints;
        self.len_bounds = len_bounds;
        self.leq_len_bounds = leq_len_bounds;
        self.min_len_bounds = min_len_bounds;
        self.var_bounds = var_bounds;
        self.observed = observed;
        self.vars.truncate(vars);
        self.errors.truncate(errors);
        self.index_sites.truncate(index_sites);
        r
    }

    fn check_fn_decl(&mut self, func_decl: &FuncDecl, decls: &DeclTable) {
        self.check_fn_body(func_decl, decls, None);
    }

    /// Check `func_decl`'s body and return the interval of what it can
    /// return. `args` are the intervals of its parameters' values, if known
    /// (see `call_result`).
    fn check_fn_body(
        &mut self,
        func_decl: &FuncDecl,
        decls: &DeclTable,
        args: Option<&[IndexInterval]>,
    ) -> IndexInterval {
        let mut result = IndexInterval::default();
        if let Some(body) = func_decl.body {
            if self.global_names.is_empty() {
                self.global_names = decls
                    .decls
                    .iter()
                    .filter_map(|d| match d {
                        Decl::Global { name, .. } => Some(*name),
                        _ => None,
                    })
                    .collect();
            }
            // Inject top-level assume constraints before checking the function.
            self.inject_global_assumes(decls);

            for (i, param) in func_decl.params.iter().enumerate() {
                if let Some(ty) = param.ty {
                    self.vars.push(Var {
                        name: param.name,
                        ty,
                    });
                    if ty == mk_type(Type::UInt32) {
                        self.add(param.name, Some(0), None);
                    } else {
                        self.add(param.name, None, None);
                    }
                    if let Some(ival) = args.and_then(|a| a.get(i)) {
                        if int_type_bounds(&ty).is_some() {
                            self.add_interval(param.name, *ival);
                        }
                    }
                }
            }

            self.ref_params = func_decl
                .params
                .iter()
                .filter(|p| p.ty.map_or(true, |ty| matches!(*ty, Type::Reference(_))))
                .map(|p| p.name)
                .collect();

            // Size variables are i32-valued symbolic constants in the body.
            // Treat them as non-negative (array sizes are always >= 1) so the
            // checker can reason about `for i in 0 .. N` and `arr[idx]` for
            // `[T; N]` parameters. The body still has to prove `idx < N` via
            // a for-loop, require clause, or local check.
            for &sv in &func_decl.size_vars {
                self.vars.push(Var {
                    name: sv,
                    ty: mk_type(Type::Int32),
                });
                self.add(sv, Some(1), None);
            }

            // Inject require clauses as assumptions inside the function body.
            // The clauses live in func_decl.arena and reference parameter names.
            for &req in &func_decl.requires {
                self.match_expr(req, func_decl, decls);
            }
            if !func_decl.requires.is_empty() {
                self.propagate_len_bounds();
            }

            // Lambda bodies are checked against this to decide which captures
            // are still trustworthy, so it has to cover the whole function.
            // A call by name to a function can assign the globals in its
            // summary; any other call, every global some function assigns.
            // Either way also anything a lambda in this function assigns.
            if self.globals.is_none() {
                let summaries = call_summaries(decls);
                self.call_summaries = summaries.assigns;
                self.call_mentions = summaries.mentions;
                self.globals = Some(summaries.globals);
                self.declared = decls
                    .decls
                    .iter()
                    .filter_map(|d| match d {
                        // Builtins are bodiless, non-extern declarations.
                        Decl::Func(f) | Decl::Macro(f) if f.body.is_some() || f.is_extern => {
                            Some(f.name)
                        }
                        Decl::Global { name, .. } => Some(*name),
                        _ => None,
                    })
                    .collect();
            }
            let mut lambda_assigned = Vec::new();
            for e in &func_decl.arena.exprs {
                if let Expr::Lambda { body, .. } = e {
                    self.collect_may_assign(*body, func_decl, &mut lambda_assigned);
                }
            }
            lambda_assigned.sort();
            lambda_assigned.dedup();
            self.lambda_assigned = lambda_assigned;

            self.fn_assigned.clear();
            let mut fn_assigned = Vec::new();
            self.collect_may_assign(body, func_decl, &mut fn_assigned);
            self.fn_assigned = fn_assigned;

            // The host calls entry points, and functions are called, only
            // where every global holds its invariant. Except the init entry,
            // which runs first, on globals that are all zero.
            self.fn_params = func_decl.params.iter().map(|p| p.name).collect();
            let names = self.invariant_names.clone();
            let is_init = args.is_none() && self.init_entry == Some(func_decl.name);
            if is_init {
                for name in names {
                    if !self.shadowed(name) {
                        self.add(name, Some(0), Some(0));
                    }
                }
                // A call might reach a lambda defined here, and that can name
                // any global through what it calls.
                if func_decl.arena.exprs.iter().any(|e| matches!(e, Expr::Lambda { .. })) {
                    self.init_lambda_mentions = self.invariant_names.clone();
                }
                self.in_init = true;
            } else {
                self.assume_global_invariants(&names);
            }

            let saved_returns = self.returns.replace(vec![]);
            let tail = self.check_expr(body, &func_decl, decls);
            let returns = std::mem::replace(&mut self.returns, saved_returns).unwrap_or_default();
            // Everything else starts from what the init entry leaves.
            self.in_init = false;
            self.init_lambda_mentions.clear();
            self.observe_globals();
            // What it returns: what each `return` returns, and the body's
            // value if the body can finish.
            let tail = (!diverges(body, &func_decl.arena)).then_some(tail);
            result = returns
                .into_iter()
                .chain(tail)
                .reduce(enclose)
                .unwrap_or_default();

            self.fn_params.clear();
            self.ref_params.clear();
            self.vars.clear();
            self.constraints.clear();
            self.len_bounds.clear();
            self.leq_len_bounds.clear();
            self.min_len_bounds.clear();
            self.var_bounds.clear();
            self.fn_assigned.clear();
            self.lambda_assigned.clear();
        }
        result
    }

    pub fn check_decl(&mut self, decl: &Decl, decls: &DeclTable) {
        match decl {
            Decl::Func(func_decl) => {
                // Skip generic functions with size variables — they'll be
                // checked after monomorphization when sizes are concrete.
                if func_decl.size_vars.is_empty() {
                    self.check_fn_decl(func_decl, decls);
                }
            }
            // Macros are untyped templates; skip them.
            Decl::Macro(_) => (),
            _ => (),
        }
    }

    pub fn check(&mut self, decls: &DeclTable) {
        self.init_entry = self.init_entry.filter(|name| Self::init_entry_ok(*name, decls));
        let tracked = trackable_globals(decls);
        if !tracked.is_empty() {
            if let Some(checker) = Self::infer_global_invariants(&tracked, decls, self.init_entry) {
                self.global_invariants = checker.global_invariants;
                self.invariant_names = checker.invariant_names;
                self.errors.extend(checker.errors);
                self.index_sites.extend(checker.index_sites);
                return;
            }
        }
        for decl in &decls.decls {
            self.check_decl(decl, decls);
        }
    }

    /// Whether the function `name` can be checked as the init entry: it's
    /// the only declaration of that name, it takes no parameters, and
    /// nothing in the program names it, so nothing but the host can call it.
    /// (A call from the program would run it on globals that aren't zero.)
    pub(crate) fn init_entry_ok(name: Name, decls: &DeclTable) -> bool {
        let found = decls.find(name);
        let [Decl::Func(f)] = found else {
            return false;
        };
        if f.body.is_none() || !f.params.is_empty() || !f.typevars.is_empty() || !f.size_vars.is_empty() {
            return false;
        }
        !decls.decls.iter().any(|d| match d {
            Decl::Func(f) | Decl::Macro(f) => f.arena.exprs.iter().any(|e| matches!(e, Expr::Id(n) if *n == name)),
            _ => false,
        })
    }

    /// The invariants found by `check` (see `infer_global_invariants`), to
    /// check other declarations against, such as the ones monomorphization
    /// specializes, which `trackable_globals` keeps from assigning them.
    pub fn global_invariants(&self) -> HashMap<Name, IndexInterval> {
        self.global_invariants.clone()
    }

    /// The array and slice indices proven in bounds by the checks run so
    /// far, per function: those every counted visit proved, sorted. A site
    /// never visited isn't listed, so it keeps its runtime check.
    pub fn proven_indices(&self) -> HashMap<Name, Vec<ExprID>> {
        let mut failed: HashSet<(Name, ExprID)> = HashSet::new();
        for &(f, e, ok) in &self.index_sites {
            if !ok {
                failed.insert((f, e));
            }
        }
        let mut proven: HashMap<Name, Vec<ExprID>> = HashMap::new();
        for &(f, e, _) in &self.index_sites {
            if !failed.contains(&(f, e)) {
                proven.entry(f).or_default().push(e);
            }
        }
        for sites in proven.values_mut() {
            sites.sort_unstable();
            sites.dedup();
        }
        proven
    }

    /// Check later declarations assuming `invariants` (from
    /// `global_invariants`).
    pub fn set_global_invariants(&mut self, invariants: HashMap<Name, IndexInterval>) {
        self.invariant_names = invariants.keys().copied().collect();
        self.invariant_names.sort();
        self.global_invariants = invariants;
    }

    /// Find an interval for each global in `tracked` (name and the range of
    /// its type) that holds whenever code can start running, and check the
    /// program assuming it. Returns the checker that did, with its errors.
    ///
    /// Only the program writes these globals, and they start at zero. A
    /// guess is checked by assuming it wherever code can start running (on
    /// entry to a function or lambda, and after a call that can assign the
    /// global) and recording what the global holds wherever that code can
    /// stop (before a call, at a loop head and on return), since the host
    /// can only stop the program there: at a call, a function's entry or a
    /// loop's back edge. If every recording falls within the guess, it holds
    /// by induction. Otherwise the next guess adds what was recorded,
    /// widening a bound to the type's limit the second time it grows. A
    /// global still moving after `MAX_ROUNDS` gets its type's full range.
    ///
    /// `None` only if even that doesn't settle.
    ///
    /// With an init entry (`init_entry`), the zero globals are only where it
    /// starts, so the invariant needn't cover them: the first guess is what
    /// the init entry leaves, found by checking it alone with every
    /// invariant its type's full range. That's only where the search starts;
    /// the answer is still checked as above.
    fn infer_global_invariants(
        tracked: &[(Name, (i64, i64))],
        decls: &DeclTable,
        init_entry: Option<Name>,
    ) -> Option<SafetyChecker> {
        const MAX_ROUNDS: usize = 8;
        let zero = IndexInterval {
            min: 0,
            max: 0,
            non_zero: false,
        };
        let mut guess: HashMap<Name, IndexInterval> =
            tracked.iter().map(|(name, _)| (*name, zero)).collect();
        if let Some(init) = init_entry {
            let mut checker = SafetyChecker::new();
            checker.init_entry = Some(init);
            checker.set_global_invariants(
                tracked
                    .iter()
                    .map(|(name, (lo, hi))| (*name, IndexInterval::new(*lo, *hi)))
                    .collect(),
            );
            for decl in decls.find(init) {
                checker.check_decl(decl, decls);
            }
            for (name, (lo, hi)) in tracked {
                if let Some(seen) = checker.observed.get(name) {
                    guess.insert(*name, seen.clamp_to(*lo, *hi));
                }
            }
        }
        let check_with = |guess: &HashMap<Name, IndexInterval>| {
            let mut checker = SafetyChecker::new();
            checker.init_entry = init_entry;
            checker.set_global_invariants(guess.clone());
            for decl in &decls.decls {
                checker.check_decl(decl, decls);
            }
            checker
        };
        let mut grown: HashMap<Name, (u32, u32)> = HashMap::new();
        for round in 0..=MAX_ROUNDS {
            if round == MAX_ROUNDS {
                // Out of rounds: give every global still moving its type's
                // full range, which no recording can leave.
                for (name, (lo, hi)) in tracked {
                    if grown.get(name).is_some_and(|g| g.0 > 0 || g.1 > 0) {
                        guess.insert(*name, IndexInterval::new(*lo, *hi));
                    }
                }
            }
            let checker = check_with(&guess);
            let mut stable = true;
            for (name, (lo, hi)) in tracked {
                let Some(seen) = checker.observed.get(name) else { continue };
                let seen = seen.clamp_to(*lo, *hi);
                let current = guess[name];
                let mut next = enclose(current, seen);
                let growth = grown.entry(*name).or_default();
                if next.min < current.min {
                    growth.0 += 1;
                    if growth.0 > 1 {
                        next.min = *lo;
                    }
                }
                if next.max > current.max {
                    growth.1 += 1;
                    if growth.1 > 1 {
                        next.max = *hi;
                    }
                }
                if next != current {
                    stable = false;
                    guess.insert(*name, next);
                }
            }
            if stable {
                return Some(checker);
            }
        }
        None
    }

    /// Reject recursion under `--no-recursion` by building a conservative
    /// call graph that covers direct calls, inline lambda calls, and
    /// indirect calls (through parameters, `var`/`let` bindings, struct
    /// fields, etc.) and running Tarjan's SCC over it. Any cycle — whether
    /// entirely between top-level functions, between lambdas, or spanning
    /// both — is reported.
    ///
    /// The graph has one node per top-level function with a body and one
    /// node per `Expr::Lambda` literal in the program. Edges:
    ///   * Direct call to a top-level function (unshadowed `Expr::Id`) →
    ///     edge to that function's node.
    ///   * Direct call to an inline lambda literal → edge to that
    ///     lambda's node.
    ///   * Indirect call (anything else — call through a parameter, a
    ///     var/let/field, a lambda-valued expression, etc.) → conservative
    ///     edges to every function whose address has been "taken"
    ///     anywhere in the program. The address-taken set is:
    ///       (a) every top-level function whose name appears in a
    ///           non-callee position (passed as an argument, stored in a
    ///           binding, returned, etc.), plus
    ///       (b) every lambda literal in the program (creating a lambda
    ///           produces a first-class function value).
    ///
    /// Calls inside a lambda body are attributed to the lambda's node,
    /// not the enclosing function — so a lambda that calls through a
    /// captured fn-typed var forms a self-loop via the indirect edge,
    /// while a lambda with no fn-typed captures simply has no outgoing
    /// indirect edges.
    pub fn check_recursion(&mut self, decls: &DeclTable) {
        use std::collections::{HashMap, HashSet};

        // --- Node representation ---
        #[derive(Clone, Copy)]
        enum NodeKind {
            TopLevel,
            Lambda { arena_idx: ExprID },
        }
        struct NodeInfo {
            decl_idx: usize, // containing top-level decl
            kind: NodeKind,
        }

        // --- Step 1: create top-level nodes. ---
        let mut nodes: Vec<NodeInfo> = Vec::new();
        let mut top_node_of: HashMap<usize, usize> = HashMap::new();
        for (i, decl) in decls.decls.iter().enumerate() {
            if let Decl::Func(f) = decl {
                if f.body.is_some() {
                    top_node_of.insert(i, nodes.len());
                    nodes.push(NodeInfo {
                        decl_idx: i,
                        kind: NodeKind::TopLevel,
                    });
                }
            }
        }

        // --- Step 2: walk each top-level function recursively. ---
        // Per-node call-site list and per-(decl,arena_idx) lambda node
        // lookup for inline-lambda-call resolution.
        let mut calls_at: Vec<Vec<ExprID>> = vec![Vec::new(); nodes.len()];
        let mut lambda_node_of: HashMap<(usize, ExprID), usize> = HashMap::new();
        let mut address_taken_names: HashSet<Name> = HashSet::new();

        #[allow(clippy::too_many_arguments)]
        fn walk(
            expr: ExprID,
            arena: &ExprArena,
            decl_idx: usize,
            current: usize,
            in_callee_pos: bool,
            nodes: &mut Vec<NodeInfo>,
            calls_at: &mut Vec<Vec<ExprID>>,
            lambda_node_of: &mut HashMap<(usize, ExprID), usize>,
            address_taken: &mut HashSet<Name>,
        ) {
            let e = &arena.exprs[expr];
            match e {
                Expr::Id(name) => {
                    if !in_callee_pos {
                        address_taken.insert(*name);
                    }
                }
                Expr::Lambda { body, .. } => {
                    let new_node = nodes.len();
                    nodes.push(NodeInfo {
                        decl_idx,
                        kind: NodeKind::Lambda { arena_idx: expr },
                    });
                    calls_at.push(Vec::new());
                    lambda_node_of.insert((decl_idx, expr), new_node);
                    walk(
                        *body,
                        arena,
                        decl_idx,
                        new_node,
                        false,
                        nodes,
                        calls_at,
                        lambda_node_of,
                        address_taken,
                    );
                }
                Expr::Call(func_id, args) => {
                    calls_at[current].push(expr);
                    // Callee is walked in "callee position" so an `Expr::Id`
                    // callee is not added to the address-taken set.
                    walk(
                        *func_id,
                        arena,
                        decl_idx,
                        current,
                        true,
                        nodes,
                        calls_at,
                        lambda_node_of,
                        address_taken,
                    );
                    for a in args {
                        walk(
                            *a,
                            arena,
                            decl_idx,
                            current,
                            false,
                            nodes,
                            calls_at,
                            lambda_node_of,
                            address_taken,
                        );
                    }
                }
                _ => {
                    for child in e.subexprs() {
                        walk(
                            child,
                            arena,
                            decl_idx,
                            current,
                            false,
                            nodes,
                            calls_at,
                            lambda_node_of,
                            address_taken,
                        );
                    }
                }
            }
        }

        // Snapshot the top-level node list to iterate independently of
        // the growing `nodes` vector (we push lambda nodes during walk).
        let top_level_starts: Vec<(usize, usize)> = nodes
            .iter()
            .enumerate()
            .filter_map(|(n, info)| match info.kind {
                NodeKind::TopLevel => Some((n, info.decl_idx)),
                _ => None,
            })
            .collect();

        for &(top_node, decl_idx) in &top_level_starts {
            if let Decl::Func(func) = &decls.decls[decl_idx] {
                if let Some(body) = func.body {
                    walk(
                        body,
                        &func.arena,
                        decl_idx,
                        top_node,
                        false,
                        &mut nodes,
                        &mut calls_at,
                        &mut lambda_node_of,
                        &mut address_taken_names,
                    );
                }
            }
        }

        // --- Step 3: compute the address-taken node set. ---
        // Every lambda is implicitly address-taken (it's a first-class
        // function value). Top-level functions join it only if their
        // name appeared outside callee position.
        let mut at_nodes: Vec<usize> = Vec::new();
        for (n, info) in nodes.iter().enumerate() {
            match info.kind {
                NodeKind::Lambda { .. } => at_nodes.push(n),
                NodeKind::TopLevel => {
                    if let Decl::Func(f) = &decls.decls[info.decl_idx] {
                        if address_taken_names.contains(&f.name) {
                            at_nodes.push(n);
                        }
                    }
                }
            }
        }

        // --- Step 4: compute per-top-level locals set (for shadowing
        //     detection). Lambdas inside a top-level reuse this set.
        let mut locals_by_decl: HashMap<usize, HashSet<Name>> = HashMap::new();
        for &(_, decl_idx) in &top_level_starts {
            let Decl::Func(func) = &decls.decls[decl_idx] else {
                continue;
            };
            let mut local: HashSet<Name> = HashSet::new();
            for p in &func.params {
                local.insert(p.name);
            }
            for expr in &func.arena.exprs {
                match expr {
                    Expr::Let(name, _, _) => {
                        local.insert(*name);
                    }
                    Expr::Var(name, _, _) => {
                        local.insert(*name);
                    }
                    Expr::For { var, .. } => {
                        local.insert(*var);
                    }
                    Expr::Lambda { params, .. } => {
                        for p in params {
                            local.insert(p.name);
                        }
                    }
                    _ => {}
                }
            }
            locals_by_decl.insert(decl_idx, local);
        }

        // --- Step 5: build adjacency. For each node, classify its calls. ---
        let mut adj: Vec<Vec<usize>> = vec![Vec::new(); nodes.len()];
        for node_idx in 0..nodes.len() {
            let decl_idx = nodes[node_idx].decl_idx;
            let Decl::Func(func) = &decls.decls[decl_idx] else {
                continue;
            };
            let empty = HashSet::new();
            let locals = locals_by_decl.get(&decl_idx).unwrap_or(&empty);

            let mut callees: HashSet<usize> = HashSet::new();
            for &call_id in &calls_at[node_idx] {
                let Expr::Call(callee_expr, _) = &func.arena.exprs[call_id] else {
                    continue;
                };

                let callee = &func.arena.exprs[*callee_expr];
                let mut resolved_direct = false;
                match callee {
                    Expr::Id(name) if !locals.contains(name) => {
                        let mut found_any = false;
                        for (di, d) in decls.decls.iter().enumerate() {
                            if let Decl::Func(df) = d {
                                if df.name == *name {
                                    found_any = true;
                                    if df.body.is_some() {
                                        if let Some(&cn) = top_node_of.get(&di) {
                                            callees.insert(cn);
                                        }
                                    }
                                }
                            }
                        }
                        if found_any {
                            resolved_direct = true;
                        }
                    }
                    Expr::Lambda { .. } => {
                        if let Some(&cn) = lambda_node_of.get(&(decl_idx, *callee_expr)) {
                            callees.insert(cn);
                            resolved_direct = true;
                        }
                    }
                    _ => {}
                }

                if !resolved_direct {
                    // Indirect call: add edges to every address-taken node.
                    for &at in &at_nodes {
                        callees.insert(at);
                    }
                }
            }
            adj[node_idx] = callees.into_iter().collect();
        }

        // 3. Run Tarjan's SCC on the adjacency list.
        let sccs = strongly_connected_components(&adj);

        // 4. Report cycles. SCC size > 1 is always a cycle; size 1 is a
        //    cycle only if the single node has a self-edge.
        let describe = |n: usize| -> (Loc, String) {
            let info = &nodes[n];
            let Decl::Func(f) = &decls.decls[info.decl_idx] else {
                unreachable!("non-function decl appears as a call-graph node");
            };
            match info.kind {
                NodeKind::TopLevel => (f.loc, format!("function `{}`", f.name)),
                NodeKind::Lambda { arena_idx } => {
                    (f.arena.locs[arena_idx], format!("lambda in `{}`", f.name))
                }
            }
        };

        for scc in &sccs {
            if !scc_is_cycle(scc, &adj) {
                continue;
            }

            if scc.len() == 1 {
                let (loc, desc) = describe(scc[0]);
                self.push_error(SafetyError {
                    location: loc,
                    bounds: false,
                    divisor: false,
                    require_of: None,
                    message: format!("--no-recursion: {} is recursive", desc),
                    known: vec![],
                });
            } else {
                let descs: Vec<String> = scc.iter().map(|&n| describe(n).1).collect();
                let cycle_desc = descs.join(", ");
                for &n in scc {
                    let (loc, desc) = describe(n);
                    self.push_error(SafetyError {
                        location: loc,
                        bounds: false,
                        divisor: false,
                        require_of: None,
                        message: format!(
                            "--no-recursion: {} participates in a recursive cycle [{}]",
                            desc, cycle_desc
                        ),
                        known: vec![],
                    });
                }
            }
        }
    }

    pub fn print_errors(&self) {
        for err in &self.errors {
            print_error_with_context(err.location, &err.message);
            if let Some(line) = err.known_line() {
                println!("{line}");
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    pub fn check(s: &str) -> Vec<SafetyError> {
        check_program(s).1.errors
    }

    /// Type-check and safety-check the one-declaration program `s`.
    fn check_program(s: &str) -> (DeclTable, SafetyChecker) {
        let mut errors = vec![];
        let decls = parse_program_str(&s, &mut errors);
        assert!(errors.is_empty());
        assert_eq!(decls.len(), 1);
        let mut table = DeclTable::new(decls);
        let mut types = vec![];
        for decl in &table.decls {
            let mut type_checker = Checker::new();
            type_checker.check_decl(decl, &table);
            assert!(type_checker.errors.is_empty());
            types.push(type_checker.solved_types());
        }

        for i in 0..table.decls.len() {
            if let Decl::Func(ref mut fdecl) = &mut table.decls[i] {
                fdecl.types = types[i].clone();
            }
        }

        let mut array_checker = SafetyChecker::new();
        array_checker.check(&table);

        array_checker.print_errors();

        (table, array_checker)
    }

    #[test]
    fn proven_indices_lists_only_the_proven_sites() {
        let s = "
        f(x: i32) {
            var i = x
            var a: [i32; 100]
            if i >= 0 && i < 100 {
                a[i]
                i = i + 1
                a[i]
            }
            var j = 0
            while j < 100 {
                a[j]
                j = j + 1
            }
        }
        ";
        let (table, checker) = check_program(s);
        assert_eq!(checker.errors.len(), 1);
        let Decl::Func(f) = &table.decls[0] else { panic!("expected a function") };
        let proven = checker.proven_indices();
        let proven = &proven[&f.name];
        // Lines of the index sites, and whether each was proven: line 8 is
        // `a[i]` after `i = i + 1`. The loop's site is also checked in the
        // fixpoint's dry runs, which mustn't count.
        let mut sites: Vec<(u32, bool)> = (0..f.arena.exprs.len())
            .filter(|&e| matches!(f.arena.exprs[e], Expr::ArrayIndex(..)))
            .map(|e| (f.arena.locs[e].line, proven.contains(&e)))
            .collect();
        sites.sort();
        assert_eq!(sites, vec![(6, true), (8, false), (12, true)]);
    }

    #[test]
    pub fn test_array_if() {
        let s = "
        f(i: i32) {
            var a: [i32; 100]
            if i >= 0 && i < 100 {
                a[i]
            }
        }
        ";

        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_array_if_mutate_bad() {
        let s = "
        f(x: i32) {
            var i = x
            var a: [i32; 100]
            if i >= 0 && i < 100 {
                a[i]
                i = i + 1
                a[i]
            }
        }
        ";

        let errors = check(s);
        assert_eq!(errors.len(), 1);
    }

    #[test]
    pub fn test_array_if_bad() {
        let s = "
        f(i: i32) {
            var a: [i32; 100]
            if i < 100 {
                a[i]
            }
        }
        ";

        let errors = check(s);
        // i could be negative!
        assert_eq!(errors.len(), 1);
    }

    #[test]
    pub fn test_array_if_leq_bad() {
        let s = "
        f(i : u32) {
            var a: [i32; 100]
            if i <= 100u {
                a[i]
            }
        }
        ";

        let errors = check(s);
        assert_eq!(errors.len(), 1);
    }

    #[test]
    pub fn test_array_if_u32() {
        let s = "
        f {
            var i: u32
            var a: [i32; 100]
            if i < 50u {
                a[i]
            }
        }
        ";

        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_while() {
        let s = "
        f {
            var i: u32
            var a: [i32; 100]
            while i < 50u {
                a[i]
                i = i + 1u
            }
        }
        ";

        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_while_mutate_bad() {
        let s = "
        f {
            var i: u32
            var a: [i32; 50]
            while i < 50u {
                a[i]
                i = i + 1u
                a[i]
            }
        }
        ";

        let errors = check(s);
        assert_eq!(errors.len(), 1);
    }

    #[test]
    pub fn test_add_unconstrained() {
        let s = "
        f(x: i32) → i32 { x + 1 }
        ";

        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_subtraction_bounds() {
        // Test that n - 1 where n is in [1, 100] gives [0, 99]
        let s = "
        f(n: i32) {
            var a: [i32; 100]
            if n >= 1 && n <= 100 {
                a[n - 1]
            }
        }
        ";

        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_multiplication_bounds() {
        // Test that i * 2 where i is in [0, 49] gives [0, 98]
        let s = "
        f(i: i32) {
            var a: [i32; 100]
            if i >= 0 && i < 50 {
                a[i * 2]
            }
        }
        ";

        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_slice_unbounded() {
        let s = "
        f(s: [i32]) {
            s[0]
        }
        ";

        let errors = check(s);
        assert_eq!(errors.len(), 1);
    }

    #[test]
    pub fn test_slice_if_bounded() {
        let s = "
        f(s: [i32]) {
            var i = 0
            if i >= 0 && i < s.len {
                s[i]
            }
        }
        ";

        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_slice_for_bounded() {
        let s = "
        f(s: [i32]) {
            for i in 0 .. s.len {
                s[i]
            }
        }
        ";

        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_slice_wrong_len_bound() {
        // i is bounded by a.len, not b.len
        let s = "
        f(a: [i32], b: [i32]) {
            for i in 0 .. a.len {
                b[i]
            }
        }
        ";

        let errors = check(s);
        assert_eq!(errors.len(), 1);
    }

    #[test]
    pub fn test_div_by_zero_unconstrained() {
        let s = "
        f(a: i32, b: i32) → i32 { a / b }
        ";

        let errors = check(s);
        assert_eq!(errors.len(), 1);
    }

    #[test]
    pub fn test_div_by_literal_nonzero() {
        let s = "
        f(a: i32) → i32 { a / 2 }
        ";

        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_div_guarded_neq_zero() {
        let s = "
        f(a: i32, b: i32) → i32 {
            if b != 0 {
                a / b
            } else {
                0
            }
        }
        ";

        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_div_guarded_greater_zero() {
        let s = "
        f(a: i32, b: i32) → i32 {
            if b > 0 {
                a / b
            } else {
                0
            }
        }
        ";

        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_mod_by_zero_unconstrained() {
        let s = "
        f(a: i32, b: i32) → i32 { a % b }
        ";

        let errors = check(s);
        assert_eq!(errors.len(), 1);
    }

    #[test]
    pub fn test_float_div_by_zero_ok() {
        let s = "
        f(a: f32, b: f32) → f32 { a / b }
        ";

        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_nested_array_access() {
        // b[i] is unconstrained, so a[b[i]] can't be proven safe
        let s = "
        f(i: i32) {
            var a: [i32; 10]
            var b: [i32; 10]
            if i >= 0 && i < 10 {
                a[b[i]]
            }
        }
        ";

        let errors = check(s);
        // b[i] is safe (i is bounded), but a[b[i]] is unsafe
        // because b[i] could return any i32 value
        assert_eq!(errors.len(), 2); // can't prove >= 0 and can't prove < length
    }

    #[test]
    pub fn test_div_by_array_element() {
        // a[i] is unconstrained, so x / a[i] can't be proven non-zero
        let s = "
        f(x: i32) → i32 {
            var a: [i32; 5]
            if true {
                x / a[0]
            } else {
                0
            }
        }
        ";

        let errors = check(s);
        assert_eq!(errors.len(), 1); // can't prove divisor non-zero
    }

    #[test]
    pub fn test_for_loop_with_offset() {
        // for i in 1 .. a.len, then a[i-1] should be safe
        // i is in [1, len-1], so i-1 is in [0, len-2], which is < len
        let s = "
        f {
            var a: [i32; 100]
            for i in 1 .. 100 {
                a[i - 1]
            }
        }
        ";

        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_negative_literal_division() {
        // x / (-1) should be safe because -1 is non-zero
        let s = "
        f(x: i32) → i32 { x / (-1) }
        ";

        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_multiple_arrays_mixed_safety() {
        // a[i] is safe (i bounded), b[j] is unsafe (j unbounded)
        let s = "
        f(i: i32, j: i32) {
            var a: [i32; 100]
            var b: [i32; 50]
            if i >= 0 && i < 100 {
                a[i]
                b[j]
            }
        }
        ";

        let errors = check(s);
        // b[j] has two errors: can't prove >= 0 and can't prove < length
        assert_eq!(errors.len(), 2);
    }

    #[test]
    pub fn test_conditional_narrowing_lost_after_else() {
        // The constraint from if-guard should NOT persist after the if/else
        let s = "
        f(i: i32) {
            var a: [i32; 100]
            if i >= 0 && i < 100 {
                a[i]
            } else {
                0
            }
            a[i]
        }
        ";

        let errors = check(s);
        // The a[i] after the if/else should fail (constraints popped)
        assert_eq!(errors.len(), 2); // can't prove >= 0 and can't prove < length
    }

    // --- Edge cases for interval arithmetic gaps ---

    #[test]
    pub fn test_let_tracks_init_interval() {
        // let x = 5 should track x in [5, 5], so a[x] in [i32; 10] is safe
        let s = "
        f {
            var a: [i32; 10]
            let x = 5
            a[x]
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_var_tracks_init_interval() {
        // var x = 3 should track x in [3, 3], so a[x] in [i32; 5] is safe
        let s = "
        f {
            var a: [i32; 5]
            var x = 3
            a[x]
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_let_init_out_of_bounds() {
        // let x = 10 should fail for [i32; 10] (max index is 9)
        let s = "
        f {
            var a: [i32; 10]
            let x = 10
            a[x]
        }
        ";
        let errors = check(s);
        assert_eq!(errors.len(), 1);
    }

    #[test]
    pub fn test_division_narrows_interval() {
        // x in [0, 99], x / 10 should be in [0, 9], safe for [i32; 10]
        let s = "
        f(x: i32) {
            var a: [i32; 10]
            if x >= 0 && x < 100 {
                a[x / 10]
            }
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_division_still_catches_unsafe() {
        // x in [0, 199], x / 10 is [0, 19], NOT safe for [i32; 10]
        let s = "
        f(x: i32) {
            var a: [i32; 10]
            if x >= 0 && x < 200 {
                a[x / 10]
            }
        }
        ";
        let errors = check(s);
        assert_eq!(errors.len(), 1);
    }

    #[test]
    pub fn test_greater_arbitrary_value() {
        // if x > 5, then x >= 6, so x is safe as index for [i32; 100]
        // and x - 6 is safe as index for [i32; 100]
        let s = "
        f(x: i32) {
            var a: [i32; 100]
            if x > 5 && x < 100 {
                a[x]
            }
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_reversed_greater() {
        // 100 > i means i < 100
        let s = "
        f(i: i32) {
            var a: [i32; 100]
            if i >= 0 && 100 > i {
                a[i]
            }
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_reversed_less() {
        // 0 < i means i > 0, so i >= 1
        let s = "
        f(i: i32) {
            var a: [i32; 100]
            if 0 < i && i < 100 {
                a[i - 1]
            }
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_reversed_geq() {
        // 99 >= i means i <= 99
        let s = "
        f(i: i32) {
            var a: [i32; 100]
            if i >= 0 && 99 >= i {
                a[i]
            }
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_reversed_leq() {
        // 0 <= i means i >= 0
        let s = "
        f(i: i32) {
            var a: [i32; 100]
            if 0 <= i && i < 100 {
                a[i]
            }
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_nonzero_through_addition() {
        // x >= 0 means x + 1 >= 1, which is non-zero
        let s = "
        f(a: i32, x: i32) → i32 {
            if x >= 0 {
                a / (x + 1)
            } else {
                0
            }
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_nonzero_through_multiplication() {
        // x in [1, 99] and y in [1, 99] means x * y is in [1, 9801]
        let s = "
        f(a: i32, x: i32, y: i32) → i32 {
            if x > 0 && x < 100 && y > 0 && y < 100 {
                a / (x * y)
            } else {
                0
            }
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_nonzero_through_multiplication_wraps() {
        // x > 0 and y > 0 doesn't make x * y non-zero: the product wraps to
        // 32 bits, and 65536 * 65536 wraps to 0.
        let s = "
        f(a: i32, x: i32, y: i32) → i32 {
            if x > 0 && y > 0 {
                a / (x * y)
            } else {
                0
            }
        }
        ";
        let errors = check(s);
        assert_eq!(errors.len(), 1);
    }

    #[test]
    pub fn test_nonzero_through_addition_wraps() {
        // x + 1 with x >= 0 can wrap from i32::MAX to i32::MIN, but never
        // to 0, so it is still a valid divisor.
        let s = "
        f(a: i32, x: i32) → i32 {
            if x >= 0 {
                let d = x + 1
                a / d
            } else {
                0
            }
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_geq_with_variable() {
        // if i >= start where start is constrained
        let s = "
        f(start: i32, i: i32) {
            var a: [i32; 100]
            if start >= 0 && i >= start && i < 100 {
                a[i]
            }
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_computed_let_bounds() {
        // let y = x + 1, where x is in [0, 8] means y is in [1, 9]
        let s = "
        f(x: i32) {
            var a: [i32; 10]
            if x >= 0 && x < 9 {
                let y = x + 1
                a[y]
            }
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_div_by_literal_nonzero_via_interval() {
        // 2 is in [2, 2], which excludes zero — should be safe
        let s = "
        f(x: i32) → i32 { x / 5 }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_div_nonzero_via_greater() {
        // if b > 5, then b >= 6, excludes zero
        let s = "
        f(a: i32, b: i32) → i32 {
            if b > 5 {
                a / b
            } else {
                0
            }
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_negative_interval_division() {
        // x in [-10, -1], x / 2 is in [-5, 0] — that's safe for non-zero
        // but NOT safe for array indexing (negative)
        let s = "
        f(x: i32) {
            var a: [i32; 10]
            if x >= -10 && x < 0 {
                a[x / 2]
            }
        }
        ";
        let errors = check(s);
        assert_eq!(errors.len(), 1); // can't prove >= 0
    }

    #[test]
    pub fn test_var_reassignment_updates_interval() {
        // var x = 50; x = 3 should update x to [3, 3]
        let s = "
        f {
            var a: [i32; 5]
            var x = 50
            x = 3
            a[x]
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_let_arithmetic_propagation() {
        // let x = 2 * 3 should give x = [6, 6]
        let s = "
        f {
            var a: [i32; 10]
            let x = 2 * 3
            a[x]
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_subtraction_nonzero() {
        // x in [5, 10], 1 in [1, 1] → x - 1 in [4, 9], which is non-zero
        let s = "
        f(a: i32, x: i32) → i32 {
            if x > 4 {
                a / (x - 1)
            } else {
                0
            }
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    // --- Bug fix tests ---

    #[test]
    pub fn test_else_branch_no_condition_constraints() {
        // The else branch runs when the condition is FALSE,
        // so condition constraints must NOT apply there.
        let s = "
        f(i: i32) {
            var a: [i32; 100]
            if i >= 0 && i < 100 {
                a[i]
            } else {
                a[i]
            }
        }
        ";
        let errors = check(s);
        // a[i] in else should fail: can't prove >= 0 and can't prove < length
        assert_eq!(errors.len(), 2);
    }

    #[test]
    pub fn test_else_branch_safe_literal() {
        // Else branch with a safe literal should still be fine.
        let s = "
        f(i: i32) {
            var a: [i32; 100]
            if i >= 0 && i < 100 {
                a[i]
            } else {
                a[0]
            }
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_assign_unconstrained_clears_bounds() {
        // Assigning an unconstrained variable should clear old constraints.
        let s = "
        f(j: i32) {
            var a: [i32; 5]
            var i = 3
            i = j
            a[i]
        }
        ";
        let errors = check(s);
        // i was [3,3] but after i = j it's unconstrained
        assert_eq!(errors.len(), 2); // can't prove >= 0 and can't prove < length
    }

    #[test]
    pub fn test_assign_constrained_updates_bounds() {
        // Assigning a constrained value should update bounds correctly.
        let s = "
        f(j: i32) {
            var a: [i32; 10]
            var i = 50
            if j >= 0 && j < 10 {
                i = j
                a[i]
            }
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    // --- Aliased index tests ---

    #[test]
    pub fn test_aliased_index_let() {
        // let j = i should propagate i's constraints to j
        let s = "
        f(i: i32) {
            var a: [i32; 100]
            if i >= 0 && i < 100 {
                let j = i
                a[j]
            }
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_aliased_index_computed() {
        // let j = i + 1, where i in [0, 98], j in [1, 99], safe for [i32; 100]
        let s = "
        f(i: i32) {
            var a: [i32; 100]
            if i >= 0 && i < 99 {
                let j = i + 1
                a[j]
            }
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_aliased_index_unsafe() {
        // let j = i + 1, where i in [0, 99], j in [1, 100], NOT safe for [i32; 100]
        let s = "
        f(i: i32) {
            var a: [i32; 100]
            if i >= 0 && i < 100 {
                let j = i + 1
                a[j]
            }
        }
        ";
        let errors = check(s);
        assert_eq!(errors.len(), 1);
    }

    // --- Nested loop tests ---

    #[test]
    pub fn test_nested_for_loops_2d() {
        // Nested for loops indexing a flat array with i * cols + j
        let s = "
        f {
            var a: [i32; 100]
            for i in 0 .. 10 {
                for j in 0 .. 10 {
                    a[i * 10 + j]
                }
            }
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_nested_for_loops_2d_overflow() {
        // i * 10 + j where i in [0,9] and j in [0,9] gives [0,99],
        // but array is only 50 elements
        let s = "
        f {
            var a: [i32; 50]
            for i in 0 .. 10 {
                for j in 0 .. 10 {
                    a[i * 10 + j]
                }
            }
        }
        ";
        let errors = check(s);
        assert_eq!(errors.len(), 1);
    }

    #[test]
    pub fn test_while_loop_slice_bounded() {
        // while i < s.len should allow s[i]
        let s = "
        f(s: [i32]) {
            var i = 0
            while i < s.len {
                s[i]
                i = i + 1
            }
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    // --- Off-by-one edge cases ---

    #[test]
    pub fn test_exact_last_element() {
        // Accessing index length-1 should be safe
        let s = "
        f {
            var a: [i32; 10]
            a[9]
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_one_past_end() {
        // Accessing index == length should be caught
        let s = "
        f {
            var a: [i32; 10]
            a[10]
        }
        ";
        let errors = check(s);
        assert_eq!(errors.len(), 1);
    }

    #[test]
    pub fn test_for_loop_last_element() {
        // for i in 0 .. 10: i ranges [0, 9], a[i] in [i32; 10] is safe
        let s = "
        f {
            var a: [i32; 10]
            for i in 0 .. 10 {
                a[i]
            }
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_for_loop_one_past_end() {
        // for i in 0 .. 11: i ranges [0, 10], a[i] in [i32; 10] is NOT safe
        let s = "
        f {
            var a: [i32; 10]
            for i in 0 .. 11 {
                a[i]
            }
        }
        ";
        let errors = check(s);
        assert_eq!(errors.len(), 1);
    }

    #[test]
    pub fn test_single_element_array_bounds() {
        // [i32; 1] — only index 0 is valid
        let s = "
        f(i: i32) {
            var a: [i32; 1]
            if i >= 0 && i < 1 {
                a[i]
            }
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    // --- Slice edge cases ---

    #[test]
    pub fn test_slice_two_slices_same_index() {
        // i bounded by a.len should work for a[i] but not b[i]
        let s = "
        f(a: [i32], b: [i32]) {
            for i in 0 .. a.len {
                a[i]
                b[i]
            }
        }
        ";
        let errors = check(s);
        assert_eq!(errors.len(), 1); // b[i] fails
    }

    #[test]
    pub fn test_slice_both_bounded() {
        // Both bounded by their own .len
        let s = "
        f(a: [i32], b: [i32]) {
            for i in 0 .. a.len {
                a[i]
            }
            for j in 0 .. b.len {
                b[j]
            }
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_slice_while_no_bound() {
        // while loop without len comparison — should fail
        let s = "
        f(s: [i32]) {
            var i = 0
            while i < 100 {
                s[i]
                i = i + 1
            }
        }
        ";
        let errors = check(s);
        assert_eq!(errors.len(), 1); // can't prove < slice length
    }

    // --- Division edge cases ---

    #[test]
    pub fn test_div_by_zero_literal() {
        let s = "
        f(x: i32) → i32 { x / 0 }
        ";
        let errors = check(s);
        assert_eq!(errors.len(), 1);
    }

    #[test]
    pub fn test_mod_guarded_nonzero() {
        let s = "
        f(a: i32, b: i32) → i32 {
            if b != 0 {
                a % b
            } else {
                0
            }
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_div_negative_divisor_safe() {
        // b < 0 means b <= -1, which excludes zero
        let s = "
        f(a: i32, b: i32) → i32 {
            if b < 0 {
                a / b
            } else {
                0
            }
        }
        ";
        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_lambda_index_unconstrained() {
        let s = "
        f() {
            var a: [i32; 100]
            var g = (|i: i32| a[i])
        }
        ";

        let errors = check(s);
        // Nothing is known about i at the definition site.
        assert_eq!(errors.len(), 2);
    }

    #[test]
    pub fn test_lambda_index_guarded() {
        let s = "
        f() {
            var a: [i32; 100]
            var g = (|i| if i >= 0 && i < 100 { a[i] } else { 0 })
        }
        ";

        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_lambda_assign_index_unconstrained() {
        let s = "
        f() {
            var a: [i32; 100]
            var g = (|i: i32| a[i] = 7)
        }
        ";

        let errors = check(s);
        assert_eq!(errors.len(), 2);
    }

    #[test]
    pub fn test_lambda_div_by_param() {
        let s = "
        f() {
            var g = (|d| 100 / d)
        }
        ";

        let errors = check(s);
        assert_eq!(errors.len(), 1);
    }

    #[test]
    pub fn test_lambda_div_guarded() {
        let s = "
        f() {
            var g = (|d| if d != 0 { 100 / d } else { 0 })
        }
        ";

        let errors = check(s);
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_lambda_captures_constraint() {
        let s = "
        f() {
            var a: [i32; 100]
            let i = 5
            var g = (| | a[i])
        }
        ";

        let errors = check(s);
        // The captured i keeps the interval it has at the definition site.
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_lambda_param_shadows_capture() {
        let s = "
        f() {
            var a: [i32; 100]
            let i = 5
            var g = (|i: i32| a[i])
        }
        ";

        let errors = check(s);
        // The param shadows the captured i, so its bounds don't apply.
        assert_eq!(errors.len(), 2);
    }

    #[test]
    pub fn test_lambda_immediate_call_safe_arg() {
        let s = "
        f() {
            var a: [i32; 100]
            let x = (|i| a[i])(5)
        }
        ";

        let errors = check(s);
        // A direct call gives the param a known interval.
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_lambda_immediate_call_unsafe_arg() {
        let s = "
        f() {
            var a: [i32; 100]
            let x = (|i| a[i])(1000)
        }
        ";

        let errors = check(s);
        assert_eq!(errors.len(), 1);
    }

    #[test]
    pub fn test_lambda_nested_unconstrained() {
        let s = "
        f() {
            var a: [i32; 100]
            var g = (|i: i32| (|j| a[j])(i))
        }
        ";

        let errors = check(s);
        // The inner lambda is called with the outer's unconstrained param.
        assert_eq!(errors.len(), 2);
    }

    #[test]
    pub fn test_lambda_body_assignment_invalidates_capture() {
        let s = "
        f() {
            var a: [i32; 100]
            var i = 5
            var g = (| | i = 1000)
            a[i]
        }
        ";

        let errors = check(s);
        // Calling g could have changed i, so its interval no longer holds.
        assert_eq!(errors.len(), 2);
    }

    #[test]
    pub fn test_lambda_u32_param_non_negative() {
        let s = "
        f() {
            var a: [i32; 100]
            var g = (|i: u32| a[i])
        }
        ";

        let errors = check(s);
        // u32 is known to be >= 0, so only the upper bound is unproven.
        assert_eq!(errors.len(), 1);
    }

    #[test]
    pub fn test_lambda_capture_assigned_after_definition_div() {
        let s = "
        f() {
            var d = 1
            var g = (| | 100 / d)
            d = 0
        }
        ";

        let errors = check(s);
        // g runs at an unknown time, and d is 0 by then.
        assert_eq!(errors.len(), 1);
    }

    #[test]
    pub fn test_lambda_capture_assigned_after_definition_index() {
        let s = "
        f() {
            var a: [i32; 100]
            var i = 5
            var g = (| | a[i])
            i = 1000
        }
        ";

        let errors = check(s);
        assert_eq!(errors.len(), 2);
    }

    #[test]
    pub fn test_lambda_capture_unassigned_keeps_constraint() {
        let s = "
        f() {
            var a: [i32; 100]
            var i = 5
            var g = (| | a[i])
            let j = i
        }
        ";

        let errors = check(s);
        // i is never assigned, so the definition-site interval still holds.
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_lambda_assignment_seen_through_enclosing_loop() {
        let s = "
        f() {
            var a: [i32; 100]
            var i = 5
            for k in 0 .. 10 {
                var g = (| | i = 1000)
            }
            let x = a[i]
        }
        ";

        let errors = check(s);
        // The loop's invalidation has to reach the assignment inside the lambda.
        assert_eq!(errors.len(), 2);
    }

    #[test]
    pub fn test_lambda_self_assigned_capture_unconstrained() {
        let s = "
        f() {
            var a: [i32; 100]
            var i = 5
            var g = (| | { let x = a[i]
                           i = 1000 })
        }
        ";

        let errors = check(s);
        // g can be called more than once, so i is not [5, 5] in the body.
        assert_eq!(errors.len(), 2);
    }

    #[test]
    pub fn test_lambda_len_bound_survives_shadowing_param() {
        let s = "
        f() {
            var small: [i32; 4]
            var a: [i32; 100]
            for j in 0 .. a.len {
                let z = (|a: [i32; 4], i: i32| a[i])(small, j)
            }
        }
        ";

        let errors = check(s);
        // `j < a.len` is about the 100-element a, not the 4-element param.
        assert_eq!(errors.len(), 1);
    }

    #[test]
    pub fn test_lambda_len_bound_inherited_by_param() {
        let s = "
        f() {
            var a: [i32; 100]
            for j in 0 .. a.len {
                let z = (|i| a[i])(j)
            }
        }
        ";

        let errors = check(s);
        // The param inherits `j < a.len` from the argument.
        assert!(errors.is_empty());
    }

    #[test]
    pub fn test_lambda_in_tuple_is_checked() {
        let s = "
        f() {
            var a: [i32; 4]
            let t = (1, (|i: i32| a[i]))
        }
        ";

        let errors = check(s);
        assert_eq!(errors.len(), 2);
    }

    #[test]
    pub fn test_index_under_as_ty_is_checked() {
        let s = "
        f() {
            var a: [i32; 4]
            let x = (a[5] as f32)
        }
        ";

        let errors = check(s);
        // The operand of an `as` cast is still checked.
        assert_eq!(errors.len(), 1);
    }

    #[test]
    pub fn test_lambda_error_reported_once() {
        let s = "
        f() {
            var a: [i32; 4]
            var b: [i32; 4]
            var y = 1
            if a.len > (|i| b[i])(1000) { let z = y }
        }
        ";

        let errors = check(s);
        // match_expr visits the rhs twice; the diagnostic is still reported once.
        assert_eq!(errors.len(), 1);
    }

    #[test]
    pub fn test_mod_range_is_remainder_not_quotient() {
        // i % 7 for i in [0, 9] is in [0, 6], not the quotient range [0, 1].
        let s = "
        f() {
            var a: [i32; 2]
            for i in 0 .. 10 {
                a[i % 7] = 0
            }
        }
        ";
        assert_eq!(check(s).len(), 1);

        let s = "
        f() {
            var a: [i32; 2]
            for i in 0 .. 10 {
                a[i % 2] = 0
            }
        }
        ";
        assert_eq!(check(s).len(), 0);
    }

    #[test]
    pub fn test_div_by_minus_one_wraps_min() {
        // i32::MIN / -1 wraps to i32::MIN, so q < 4 doesn't make a[q] safe.
        let s = "
        f(x: i32) {
            var a: [i32; 4]
            if x < 0 {
                let q = x / (0 - 1)
                if q < 4 {
                    a[q] = 0
                }
            }
        }
        ";
        assert_eq!(check(s).len(), 1);
    }

    #[test]
    pub fn test_constraints_by_name() {
        let n = |s: &str| Name::str(s);
        let mut c = Constraints::default();
        c.add(n("x"), None, None);
        c.add(n("x"), Some(0), Some(9));
        c.add(n("x"), Some(2), Some(20));
        // Readers combine every constraint; `i < x` reads the first one.
        let r = c.interval_of(n("x"));
        assert_eq!((r.min, r.max, r.non_zero), (2, 9, false));
        assert_eq!(c.first_max(n("x")), None);
        c.add_non_zero(n("x"));
        assert!(c.interval_of(n("x")).non_zero);

        c.add(n("y"), Some(5), None);
        assert!(!c.any_contradictory());
        c.add(n("y"), None, Some(4));
        assert!(c.any_contradictory());
        c.remove(n("y"));
        assert!(!c.any_contradictory());

        // Dropping `h` drops its fields at any depth, but not other names
        // that start with "h".
        for k in ["h", "h.a", "h.a.b", "h1", "h1.a", "h_x.a", "hh"] {
            c.add(n(k), Some(1), Some(1));
        }
        c.remove_with_fields(n("h.a"));
        assert!(c.get(n("h.a")).is_none() && c.get(n("h.a.b")).is_none());
        assert!(c.get(n("h")).is_some());
        c.add(n("h.a.b"), Some(1), Some(1));
        c.remove_with_fields(n("h"));
        for k in ["h", "h.a", "h.a.b"] {
            assert!(c.get(n(k)).is_none(), "{} kept", k);
        }
        for k in ["x", "h1", "h1.a", "h_x.a", "hh"] {
            assert!(c.get(n(k)).is_some(), "{} dropped", k);
        }
        assert!(covered_by(&[n("h"), n("y")], n("h.a.b")));
        assert!(!covered_by(&[n("h"), n("y")], n("h1.a")));
    }

    #[test]
    pub fn test_many_variables_check_quickly() {
        // Each statement used to scan every variable's constraints, so this
        // took seconds in a debug build (issue #129).
        let count = 6000;
        let mut s = String::from("f() {\n let x0 = 1\n");
        for i in 1..count {
            s += &format!(" let x{} = x{} + 1\n", i, i - 1);
        }
        s += &format!(" var a: [i32; 4]\n a[x{} - {}] = 0\n}}\n", count - 1, count - 3);
        let mut errors = vec![];
        let decls = parse_program_str(&s, &mut errors);
        assert!(errors.is_empty());
        let mut table = DeclTable::new(decls);
        let mut type_checker = Checker::new();
        type_checker.check_decl(&table.decls[0], &table);
        assert!(type_checker.errors.is_empty());
        let types = type_checker.solved_types();
        if let Decl::Func(ref mut fdecl) = &mut table.decls[0] {
            fdecl.types = types;
        }

        let start = std::time::Instant::now();
        let mut checker = SafetyChecker::new();
        checker.check(&table);
        let elapsed = start.elapsed();
        // x5999 is 6000, so the index is 2.
        assert!(checker.errors.is_empty());
        // About 30ms now, and 1.8s before the fix.
        assert!(elapsed.as_secs_f64() < 0.5, "took {:?}", elapsed);
    }
    #[test]
    fn interval_fact_formats_unbounded_sides() {
        let iv = |min, max| IndexInterval::new(min, max);
        let i32_ty = Some(mk_type(Type::Int32));
        let u32_ty = Some(mk_type(Type::UInt32));
        let u8_ty = Some(mk_type(Type::UInt8));
        assert_eq!(interval_fact("i", iv(0, 100), i32_ty), "i ∈ [0, 100]");
        assert_eq!(interval_fact("i", iv(0, i64::MAX), i32_ty), "i ∈ [0, ∞]");
        assert_eq!(interval_fact("i", iv(i32::MIN as i64, 7), i32_ty), "i ∈ [-∞, 7]");
        assert_eq!(interval_fact("i", iv(3, 3), i32_ty), "i = 3");
        assert_eq!(interval_fact("i", IndexInterval::default(), None), "i: no bounds known");
        assert_eq!(
            interval_fact("i", iv(i32::MIN as i64, i32::MAX as i64), i32_ty),
            "i: no bounds known"
        );
        // A u32 bound past i32::MAX is still a bound.
        assert_eq!(
            interval_fact("x", iv(3_000_000_000, 4_000_000_000), u32_ty),
            "x ∈ [3000000000, 4000000000]"
        );
        assert_eq!(interval_fact("x", iv(0, i64::MAX), u32_ty), "x: no bounds known");
        assert_eq!(interval_fact("b", iv(0, 255), u8_ty), "b: no bounds known");
    }

    #[test]
    fn errors_carry_known_facts() {
        // A sized array's `.len` in a compound index is its length.
        let errors = check(
            "
        f(k: i32) {
            var a: [i32; 8]
            a[a.len - k] = 0
        }
        ",
        );
        assert_eq!(
            errors[0].known_line().unwrap(),
            "   known: a.len - k: no bounds known; a.len = 8; k: no bounds known"
        );

        let errors = check(
            "
        f(i: i32, d: i32) {
            var a: [i32; 5]
            if i >= 0 && i < 10 {
                a[i + 1] = 0
            }
            var x = 10 / d
        }
        ",
        );
        let known: Vec<String> = errors.iter().filter_map(|e| e.known_line()).collect();
        assert_eq!(
            known,
            vec![
                "   known: i + 1 ∈ [1, 10]; i ∈ [0, 9]; a.len = 5",
                "   known: d: no bounds known; d not known to be non-zero",
            ]
        );
    }
}
