//! Value semantics for by-value aggregate arguments.
//!
//! Every backend passes an array, struct or tuple argument as a pointer to
//! whatever storage the argument expression names; the callee reads through
//! it and never copies. That's only a value if nothing writes the storage while
//! the callee runs. Three things can:
//!
//! - a borrowed argument of the same call (`f(arr, arr)` with
//!   `f(p: &[i32; 4], a: [i32; 4])`, or `g(s.x, s)`): the callee writes
//!   through `p` and sees the change in `a`;
//! - a global the callee (or anything it calls) assigns to, when the argument
//!   is that global (`f(G)`), or a reference parameter that may point at it;
//! - a lambda the callee calls, when the argument is a variable the lambda
//!   captures (by address) and assigns to.
//!
//! [`copy_aliased_args`] finds the arguments where one of those is possible
//! and rewrites the call `f(.., y, ..)` to `{ let t = y; f(.., t, ..) }`. An
//! aggregate `let` already copies in every backend, and copy elision never
//! skips this one (the call is in its live range), so the rewrite needs no
//! backend support. Everything else, which is nearly every call, keeps passing
//! the caller's storage directly. In particular a by-value parameter passed
//! on is never copied again: parameters aren't assignable, and the caller
//! already made sure nothing else writes that storage during the call.
//!
//! The alternative was for the checker to reject the first case, like it
//! rejects passing one variable to two borrowed parameters. That can't catch
//! the other two, which need the callee's side effects, and it would reject
//! programs (`update(state, state.config)`) that are fine once the one
//! argument is copied.

use crate::decl::FuncDecl;
use crate::defs::{ExprID, Name};
use crate::expr::Expr;
use crate::hoist::{shadowed_names, SideEffects};
use crate::types::Type;
use std::collections::HashSet;

/// A storage location an argument expression may name: a variable and the
/// fields selected from it. Array indexing keeps the path (any element may be
/// meant), so `arr[i].x` is `arr.x`, which still doesn't overlap `arr.y`.
type Path = Vec<Name>;

/// What a variable name may refer to in the function being rewritten. A name
/// can be several of these at once when it is shadowed, and then every one
/// counts.
#[derive(Default)]
struct Kinds {
    /// A `let`, `var` or `for` binding of this function (or of a lambda in it),
    /// which only this function can name.
    local: bool,
    /// A local that some lambda in this function mentions, and so may hold
    /// the address of.
    captured: bool,
    /// A by-value parameter: the caller's storage, which nothing writes while
    /// we run.
    value_param: bool,
    /// A reference or slice parameter: someone's storage, possibly a global.
    /// Distinct reference parameters never alias (the checker's no-alias
    /// rule).
    ref_param: bool,
    /// A global.
    global: bool,
    /// A lambda parameter, or a name we can't place: anything.
    unknown: bool,
}

impl Kinds {
    /// May name storage that exists outside this function.
    fn external(&self) -> bool {
        self.ref_param || self.global || self.unknown
    }
}

struct Names<'a> {
    effects: &'a SideEffects,
    shadowed: HashSet<Name>,
    locals: HashSet<Name>,
    captured: HashSet<Name>,
    value_params: HashSet<Name>,
    ref_params: HashSet<Name>,
    lambda_params: HashSet<Name>,
}

impl Names<'_> {
    fn kinds(&self, name: Name) -> Kinds {
        let local = self.locals.contains(&name);
        let k = Kinds {
            local,
            captured: local && self.captured.contains(&name),
            value_param: self.value_params.contains(&name),
            ref_param: self.ref_params.contains(&name),
            global: self.effects.globals.contains(&name),
            unknown: self.lambda_params.contains(&name),
        };
        if !(k.local || k.value_param || k.ref_param || k.global || k.unknown) {
            return Kinds {
                unknown: true,
                ..k
            };
        }
        k
    }

    /// Whether storage named through two different variables may overlap.
    fn roots_may_alias(&self, a: Name, b: Name) -> bool {
        let (x, y) = (self.kinds(a), self.kinds(b));
        // Our own locals and by-value parameters are only reachable through
        // their own names.
        if !x.external() || !y.external() {
            return false;
        }
        if x.unknown || y.unknown {
            return true;
        }
        // Distinct globals are distinct, and so are distinct reference
        // parameters; a reference parameter may point at a global.
        (x.ref_param && y.global) || (x.global && y.ref_param)
    }
}

/// Rewrite every call in `fdecl` whose by-value aggregate argument may be
/// written while the callee runs, so that argument is copied first. See the
/// module docs.
///
/// Only appends expressions (and turns each rewritten call's id into the block
/// that wraps it, and points a borrowed argument's indexing at the temporary
/// its index moved to), so every existing expression id keeps its meaning.
pub fn copy_aliased_args(fdecl: &mut FuncDecl, effects: &SideEffects) {
    let Some(body) = fdecl.body else {
        return;
    };

    let mut names = Names {
        effects,
        shadowed: shadowed_names(fdecl, &effects.globals),
        locals: HashSet::new(),
        captured: fdecl.names_referenced_in_lambdas(),
        value_params: HashSet::new(),
        ref_params: HashSet::new(),
        lambda_params: HashSet::new(),
    };
    for p in &fdecl.params {
        match p.ty.as_deref() {
            Some(Type::Reference(_)) | Some(Type::Slice(_)) | None => {
                names.ref_params.insert(p.name);
            }
            Some(_) => {
                names.value_params.insert(p.name);
            }
        }
    }
    collect_bindings(body, fdecl, &mut names);

    let original_len = fdecl.arena.exprs.len();
    for id in 0..original_len {
        if let Expr::Call(..) = &fdecl.arena.exprs[id] {
            rewrite_call(id, fdecl, &names);
        }
    }
}

fn collect_bindings(id: ExprID, fdecl: &FuncDecl, names: &mut Names) {
    match &fdecl.arena.exprs[id] {
        Expr::Let(name, _, _) | Expr::Var(name, _, _) => {
            names.locals.insert(*name);
        }
        Expr::For { var, .. } => {
            names.locals.insert(*var);
        }
        Expr::Lambda { params, .. } => {
            for p in params {
                names.lambda_params.insert(p.name);
            }
        }
        _ => {}
    }
    for sub in fdecl.arena.exprs[id].subexprs() {
        collect_bindings(sub, fdecl, names);
    }
}

/// The storage locations `id` may evaluate to. Empty for a fresh value (a
/// literal, or a call's result); `None` if we can't tell.
fn storage_paths(id: ExprID, fdecl: &FuncDecl) -> Option<Vec<Path>> {
    match &fdecl.arena.exprs[id] {
        Expr::Id(name) => Some(vec![vec![*name]]),
        Expr::Field(base, field) => {
            let mut paths = storage_paths(*base, fdecl)?;
            for p in &mut paths {
                p.push(*field);
            }
            Some(paths)
        }
        Expr::ArrayIndex(base, _) => storage_paths(*base, fdecl),
        Expr::AsTy(e, _) => storage_paths(*e, fdecl),
        Expr::Block(stmts) => match stmts.last() {
            Some(&last) => storage_paths(last, fdecl),
            None => Some(vec![]),
        },
        Expr::If(_, then, els) => {
            let mut paths = storage_paths(*then, fdecl)?;
            if let Some(els) = els {
                paths.extend(storage_paths(*els, fdecl)?);
            }
            Some(paths)
        }
        Expr::Call(..)
        | Expr::StructLit(..)
        | Expr::ArrayLiteral(..)
        | Expr::Array(..)
        | Expr::Tuple(..)
        | Expr::Int(..)
        | Expr::Real(..)
        | Expr::String(..)
        | Expr::Char(..)
        | Expr::True
        | Expr::False
        | Expr::Enum(..)
        | Expr::Lambda { .. } => Some(vec![]),
        _ => None,
    }
}

fn is_prefix(a: &[Name], b: &[Name]) -> bool {
    a.len() <= b.len() && a.iter().zip(b).all(|(x, y)| x == y)
}

fn paths_may_overlap(a: &Path, b: &Path, names: &Names) -> bool {
    if a[0] == b[0] {
        is_prefix(a, b) || is_prefix(b, a)
    } else {
        names.roots_may_alias(a[0], b[0])
    }
}

/// True if this subtree runs a call (not counting lambda bodies, which don't
/// run where they're written).
fn runs_call(id: ExprID, fdecl: &FuncDecl) -> bool {
    match &fdecl.arena.exprs[id] {
        Expr::Call(..) | Expr::Macro(..) => true,
        Expr::Lambda { .. } => false,
        e => e.subexprs().into_iter().any(|s| runs_call(s, fdecl)),
    }
}

/// Something a call evaluates, in argument order, that `rewrite_call` may
/// bind to a `let` ahead of the call.
enum Unit {
    /// The whole argument at this position.
    Arg(usize),
    /// The index of the `ArrayIndex` expression with this id, inside the
    /// place a borrowed argument names.
    Index(ExprID),
}

/// The units of the borrowed argument `arg` at position `i`, in evaluation
/// order: the index expressions along the place it names. A fresh value (a
/// call's result passed to a slice parameter) is one unit, since binding it
/// only names the temporary the call makes anyway. Anything else that isn't a
/// place stays where it is.
fn borrowed_units(i: usize, arg: ExprID, fdecl: &FuncDecl, units: &mut Vec<Unit>) {
    fn place(e: ExprID, fdecl: &FuncDecl, units: &mut Vec<Unit>) -> bool {
        match &fdecl.arena.exprs[e] {
            Expr::Id(_) | Expr::TypeApp(..) => true,
            Expr::Field(base, _) | Expr::AsTy(base, _) => place(*base, fdecl, units),
            Expr::ArrayIndex(base, _) => {
                if !place(*base, fdecl, units) {
                    return false;
                }
                units.push(Unit::Index(e));
                true
            }
            _ => false,
        }
    }
    let before = units.len();
    if !place(arg, fdecl, units) {
        units.truncate(before);
        if matches!(storage_paths(arg, fdecl), Some(ref p) if p.is_empty()) {
            units.push(Unit::Arg(i));
        }
    }
}

/// A literal, which reads nothing and so can be evaluated at any point.
fn is_literal(id: ExprID, fdecl: &FuncDecl) -> bool {
    matches!(
        fdecl.arena.exprs[id],
        Expr::Int(..)
            | Expr::Real(..)
            | Expr::String(..)
            | Expr::Char(..)
            | Expr::True
            | Expr::False
            | Expr::Enum(..)
    )
}

fn rewrite_call(id: ExprID, fdecl: &mut FuncDecl, names: &Names) {
    let Expr::Call(callee, args) = fdecl.arena.exprs[id].clone() else {
        return;
    };

    // Parameter types come from the callee's solved type, which is concrete
    // after monomorphization and covers indirect calls too. Without them we
    // can't tell a by-value argument from a borrowed one, and copying a
    // borrowed one would be wrong, so there's no safe default. It doesn't
    // happen; the LLVM backend's `noalias` on reference parameters relies on
    // that, hence the assertion.
    let params = match &*fdecl.types[callee] {
        Type::Func(from, _) => match &**from {
            Type::Tuple(params) if params.len() == args.len() => Some(params.clone()),
            _ => None,
        },
        _ => None,
    };
    let Some(params) = params else {
        debug_assert!(
            false,
            "arg_copies: no parameter types for a call in {}",
            fdecl.name
        );
        return;
    };
    let borrowed: Vec<bool> = params
        .iter()
        .map(|p| matches!(**p, Type::Reference(_) | Type::Slice(_)))
        .collect();
    let by_value: Vec<bool> = params
        .iter()
        .map(crate::copy_elision::is_value_aggregate)
        .collect();
    if !by_value.iter().any(|&b| b) {
        return;
    }

    let writes = names
        .effects
        .writes_of_call(callee, fdecl, &names.shadowed);
    let may_write_anything = writes.as_ref().map_or(true, |w| !w.is_empty());
    let may_write_global =
        |g: Name| writes.as_ref().map_or(true, |w| w.contains(&g));

    // Storage the borrowed arguments name. `None` in the list: unknown.
    let borrows: Vec<Option<Vec<Path>>> = (0..args.len())
        .filter(|&i| borrowed[i])
        .map(|i| storage_paths(args[i], fdecl))
        .collect();

    let needs_copy: Vec<bool> = (0..args.len())
        .map(|i| {
            if !by_value[i] {
                return false;
            }
            let Some(paths) = storage_paths(args[i], fdecl) else {
                return true;
            };
            paths.iter().any(|path| {
                let k = names.kinds(path[0]);
                if (k.global && may_write_global(path[0]))
                    || ((k.ref_param || k.unknown) && may_write_anything)
                    || (k.captured && writes.is_none())
                {
                    return true;
                }
                borrows.iter().any(|b| match b {
                    None => true,
                    Some(bs) => bs.iter().any(|bp| paths_may_overlap(bp, path, names)),
                })
            })
        })
        .collect();

    let Some(last) = needs_copy.iter().rposition(|&c| c) else {
        return;
    };

    // Copying an argument moves its read ahead of the arguments before it, and
    // binding a call moves the call ahead of them too, so arguments must keep
    // their left-to-right order. We split the arguments up to the last copy
    // into the units the call evaluates in order: a non-borrowed argument is
    // one unit (its value), and a borrowed argument contributes the index
    // expressions of the place it names (its address is fixed by them), or
    // its whole value if it's a fresh one such as a call's result. A unit is
    // bound to a `let`, in order, if it's a copy, if it runs a call, or if it
    // comes before a bound call (which could change what it reads).
    let mut units: Vec<Unit> = Vec::new();
    for i in 0..=last {
        if borrowed[i] {
            borrowed_units(i, args[i], fdecl, &mut units);
        } else {
            units.push(Unit::Arg(i));
        }
    }
    let unit_exprs: Vec<ExprID> = units
        .iter()
        .map(|u| match *u {
            Unit::Arg(i) => args[i],
            Unit::Index(idx) => fdecl.arena.exprs[idx].subexprs()[1],
        })
        .collect();
    let last_call = unit_exprs.iter().rposition(|&e| runs_call(e, fdecl));

    let loc = fdecl.arena.locs[id];
    let mut stmts = Vec::new();
    let mut new_args = args.clone();
    for (n, (u, &e)) in units.iter().zip(&unit_exprs).enumerate() {
        let copy = matches!(*u, Unit::Arg(i) if needs_copy[i]);
        let before_call = last_call.map_or(false, |c| n < c) && !is_literal(e, fdecl);
        if !(copy || runs_call(e, fdecl) || before_call) {
            continue;
        }
        let ty = fdecl.types[e];
        let tmp = Name::new(format!("__arg_{}_{}", id, n));
        let let_expr = fdecl.arena.add(Expr::Let(tmp, e, None), loc);
        fdecl.types.push(ty);
        let use_expr = fdecl.arena.add(Expr::Id(tmp), loc);
        fdecl.types.push(ty);
        stmts.push(let_expr);
        match *u {
            Unit::Arg(i) => new_args[i] = use_expr,
            // The index expression moves into the `let`; the indexing
            // expression keeps its id (and so whatever the safety checker
            // proved about it) and now reads the temporary.
            Unit::Index(idx) => {
                if let Expr::ArrayIndex(_, i) = &mut fdecl.arena.exprs[idx] {
                    *i = use_expr;
                }
            }
        }
    }

    let call = fdecl.arena.add(Expr::Call(callee, new_args), loc);
    fdecl.types.push(fdecl.types[id]);
    stmts.push(call);
    fdecl.arena.exprs[id] = Expr::Block(stmts);
}
