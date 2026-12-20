use crate::*;

/// Formal parameter.
#[derive(Clone, Debug, Eq, PartialEq, Hash)]
pub struct Param {
    pub name: Name,
    pub ty: Option<TypeID>,
}

/// Struct field.
#[derive(Clone, Debug, Eq, PartialEq, Hash)]
pub struct Field {
    pub name: Name,
    pub ty: TypeID,
    pub loc: Loc,
}

#[derive(Clone, Debug, Eq, PartialEq, Hash)]
pub struct InterfaceConstraint {
    pub interface_name: Name,
    pub typevars: Vec<Name>,
}

/// A variable captured by a closure.
///
/// Closures always capture by address: the closure struct stores a pointer to
/// the variable's stack slot.  For `var` bindings the slot already exists; for
/// `let` bindings the JIT allocates a fresh slot and copies the value there.
#[derive(Clone, Debug, Eq, PartialEq, Hash)]
pub struct ClosureVar {
    pub name: Name,
    pub ty: TypeID,
}

/// Function declaration.
#[derive(Clone, Debug, Eq, PartialEq, Hash)]
pub struct FuncDecl {
    /// Function name.
    pub name: Name,

    /// Generic type variables.
    pub typevars: Vec<Name>,

    /// Generic integer size variables (used as array sizes).
    pub size_vars: Vec<Name>,

    /// Function parameters.
    pub params: Vec<Param>,

    /// Function body expression ID in the arena.
    pub body: Option<ExprID>,

    /// Return type.
    pub ret: TypeID,

    /// The interfaces that must be available for this function.
    pub constraints: Vec<InterfaceConstraint>,

    /// Precondition expressions checked by the safety checker:
    /// assumed true inside the body, must be provable at every call site.
    /// Each ExprID indexes into `arena`.
    pub requires: Vec<ExprID>,

    /// Location of the declaration in source code.
    pub loc: Loc,

    /// Expression arena for the function body.
    pub arena: ExprArena,

    /// Solved types from the type checker.
    pub types: Vec<TypeID>,

    /// Variables captured from the enclosing scope (non-empty for closures).
    ///
    /// At runtime the JIT passes a `closure_ptr` pointing to a contiguous
    /// array of `i64` slots, one per entry here.  Each slot holds the address
    /// of the captured variable's storage.
    pub closure_vars: Vec<ClosureVar>,

    /// True if this is an extern function provided by the host.
    /// Extern functions have no body and are called indirectly through
    /// a {fn_ptr, context} pair stored in the globals buffer.
    pub is_extern: bool,

    /// The `ArrayIndex` expressions the safety checker proved in bounds, and
    /// the integer divisions whose divisor it proved non-zero, sorted. Filled in only with dynamic checks (`Compiler::dynamic_checks`),
    /// whose codegen skips the runtime check at these sites. Empty means
    /// nothing is known, so every index is checked.
    pub proven_indices: Vec<ExprID>,

    /// The `require` clauses to check at runtime when the function is
    /// entered, trapping with "require clause failed" if one is false. Set
    /// only with dynamic checks: the clauses some call couldn't be proved
    /// at. The body's own proofs assume every clause, so a function with any
    /// listed mustn't be inlined without checking them.
    /// Each comes with whether every call proved it (checked only with
    /// `Compiler::verify_proofs`).
    pub checked_requires: Vec<(ExprID, bool)>,
}

impl FuncDecl {
    /// Whether the index expression `expr` was proven in bounds (see
    /// `proven_indices`).
    pub fn index_proven(&self, expr: ExprID) -> bool {
        self.proven_indices.binary_search(&expr).is_ok()
    }

    /// Whether a parameter may be passed by reference (an unknown type
    /// counts as one).
    fn has_reference_param(&self) -> bool {
        self.params
            .iter()
            .any(|p| p.ty.map_or(true, |ty| matches!(*ty, Type::Reference(_))))
    }

    /// The function a codegen compiles the lambda whose body is `body` (in
    /// this function's arena) into. It shares this function's arena and
    /// types, so expression ids are unchanged and the sites the safety
    /// checker proved here, which include those in lambda bodies, stay
    /// proven in the lambda (only matters for `body`'s own sites).
    ///
    /// Except if this function has a reference parameter: the lambda can
    /// capture it, and it can alias a global that a call writes before the
    /// lambda runs, which the safety checker doesn't account for. Then the
    /// lambda checks every site.
    pub fn lambda(
        &self,
        name: Name,
        params: Vec<Param>,
        body: ExprID,
        ret: TypeID,
        closure_vars: Vec<ClosureVar>,
    ) -> FuncDecl {
        FuncDecl {
            name,
            typevars: vec![],
            size_vars: vec![],
            params,
            body: Some(body),
            ret,
            constraints: vec![],
            requires: vec![],
            loc: self.loc,
            arena: self.arena.clone(),
            types: self.types.clone(),
            closure_vars,
            proven_indices: if self.has_reference_param() {
                Vec::new()
            } else {
                self.proven_indices.clone()
            },
            checked_requires: Vec::new(),
            is_extern: false,
        }
    }

    /// Every name mentioned anywhere inside a lambda body in this function.
    ///
    /// A `var` that a lambda captures is shared by address, so it has to live
    /// in memory. A backend that would otherwise keep a scalar in a register
    /// must skip that promotion for these names — de-promoting later, at the
    /// point of capture, puts the spill wherever the lambda happens to sit,
    /// and inside a loop that spill re-runs every iteration and clobbers the
    /// variable with a stale value.
    pub fn names_referenced_in_lambdas(&self) -> std::collections::HashSet<Name> {
        fn collect(
            expr: ExprID,
            arena: &ExprArena,
            result: &mut std::collections::HashSet<Name>,
        ) {
            if let Expr::Id(name) = &arena[expr] {
                result.insert(*name);
            }
            for sub in arena[expr].subexprs() {
                collect(sub, arena, result);
            }
        }

        let mut result = std::collections::HashSet::new();
        for expr in &self.arena.exprs {
            if let Expr::Lambda { body, .. } = expr {
                collect(*body, &self.arena, &mut result);
            }
        }
        result
    }

    /// Get the types of the function parameters.
    pub fn param_types(&self) -> Vec<TypeID> {
        self.params
            .iter()
            .map(|p| p.ty.expect("parameter type should be known"))
            .collect()
    }

    pub fn domain(&self) -> TypeID {
        crate::TypeID::new(crate::Type::Tuple(self.param_types()))
    }

    /// Expand all macro invocations in this function's arena.
    pub fn expand_macros(
        &mut self,
        macros: &std::collections::HashMap<Name, FuncDecl>,
    ) -> Result<(), (Loc, String)> {
        let mut i = 0;
        let mut expansion_count = 0;
        while i < self.arena.exprs.len() {
            if let Expr::Macro(name, ref args) = self.arena.exprs[i] {
                let loc = self.arena.locs[i];
                let args = args.clone();
                if let Some(mac) = macros.get(&name) {
                    expansion_count += 1;
                    if expansion_count > 100_000 {
                        return Err((
                            loc,
                            format!("macro expansion limit exceeded while expanding {}", name),
                        ));
                    }

                    let subst: Vec<(Name, ExprID)> = mac
                        .params
                        .iter()
                        .zip(args.iter())
                        .map(|(p, a)| (p.name, *a))
                        .collect();

                    let body = mac.body.expect("macro must have a body");
                    let new_body = copy_expr(body, &mac.arena, &mut self.arena, &subst);

                    self.arena.exprs[i] = self.arena.exprs[new_body].clone();
                    self.arena.locs[i] = self.arena.locs[new_body];
                    continue;
                }
            }
            i += 1;
        }
        if expansion_count > 0 {
            let roots: Vec<ExprID> = self.body.iter().chain(&self.requires).copied().collect();
            check_expanded_nesting(&self.arena, &roots)?;
        }
        Ok(())
    }
}

/// The parser bounds nesting per parsed body (`parser::MAX_NESTING_DEPTH`,
/// `parser::MAX_ELSE_IF_CHAIN`, `parser::MAX_OPERATOR_CHAIN`), but macros
/// are expanded into their call sites afterwards, so macros that invoke
/// each other inside brackets or chains can compose a tree deeper than any
/// of these limits, which later passes
/// would overflow the stack recursing through. This measures the expanded
/// trees under `roots` the way the parser counts and reports where the
/// first limit is exceeded.
///
/// Each edge counts as the parser does: one nesting level into a block's
/// statements, call or struct-literal arguments, an index, array or tuple
/// elements, a unary operand or a lambda body; one `else if` into an `If`
/// that is another `If`'s else branch. Edges the parser doesn't count
/// (binary operands, callees, field bases) count zero. Parentheses count
/// in the parser but leave no node, so they count zero here too, which can
/// only undercount. Operator links count once per link node on the path,
/// as the parser counts them through any nesting. So code the parser
/// accepts never measures past any limit, and only composed macros can.
///
/// Iterative, since the trees may be too deep to recurse through, and
/// memoized per node, since a macro argument is shared by every use of its
/// parameter: the expansion is a DAG, possibly with exponentially many paths.
/// Later passes walk it path by path, as a tree, so this also bounds the
/// tree's size, counting a shared node once per path to it
/// (`MAX_EXPANDED_TREE_SIZE`).
/// Most expressions a function's expanded tree may have, counting a node
/// shared by several uses of a macro parameter once per use (see
/// `check_expanded_nesting`). Later passes visit each use separately, so a
/// macro chain that uses its argument twice per step would otherwise make
/// them do exponential work. A larger function body is still allowed when
/// its arena alone is larger, since then the size isn't from sharing.
pub const MAX_EXPANDED_TREE_SIZE: u64 = 1 << 22;

use crate::parser::is_chain_link;

pub fn check_expanded_nesting(arena: &ExprArena, roots: &[ExprID]) -> Result<(), (Loc, String)> {
    use crate::parser::{MAX_ELSE_IF_CHAIN, MAX_NESTING_DEPTH, MAX_OPERATOR_CHAIN};

    // For each node: the most nesting levels, `else if`s and operator links
    // on any path below it (see `nesting_edges`), computed in post-order,
    // and its size as a tree.
    let mut heights: Vec<Option<[u32; 3]>> = vec![None; arena.exprs.len()];
    let mut sizes: Vec<u64> = vec![0; arena.exprs.len()];
    for &root in roots {
        let mut stack = vec![(root, false)];
        while let Some((id, children_done)) = stack.pop() {
            if heights[id].is_some() {
                continue;
            }
            let edges = nesting_edges(arena, id);
            if children_done {
                let mut h = [0u32; 3];
                let mut size = 1u64;
                for (child, w) in edges {
                    let ch = heights[child].expect("child height computed");
                    for k in 0..3 {
                        h[k] = h[k].max(ch[k].saturating_add(w[k]));
                    }
                    size = size.saturating_add(sizes[child]);
                }
                heights[id] = Some(h);
                sizes[id] = size;
            } else {
                stack.push((id, true));
                for (child, _) in edges {
                    if heights[child].is_none() {
                        stack.push((child, false));
                    }
                }
            }
        }
    }

    // A root's own operator link counts too: edges only count their child.
    let own = |id: ExprID| [0, 0, is_chain_link(&arena.exprs[id]) as u32];

    // Past a limit, follow a deepest path down from the root to the node
    // where the count first exceeds it, and report there.
    let locate = |root: ExprID, k: usize, limit: u32| -> Loc {
        let height = |id: ExprID| heights[id].expect("height computed")[k];
        let (mut id, mut count) = (root, own(root)[k]);
        if count > limit {
            return arena.locs[root];
        }
        loop {
            let (child, w) = nesting_edges(arena, id)
                .into_iter()
                .max_by_key(|&(c, w)| height(c).saturating_add(w[k]))
                .expect("a node past the limit has children");
            count += w[k];
            if count > limit {
                return arena.locs[child];
            }
            id = child;
        }
    };
    for &root in roots {
        let h = heights[root].expect("height computed");
        let total = |k: usize| h[k].saturating_add(own(root)[k]);
        if total(0) > MAX_NESTING_DEPTH {
            return Err((
                locate(root, 0, MAX_NESTING_DEPTH),
                format!(
                    "nesting is too deep after macro expansion (more than {} levels)",
                    MAX_NESTING_DEPTH
                ),
            ));
        }
        if total(1) > MAX_ELSE_IF_CHAIN {
            return Err((
                locate(root, 1, MAX_ELSE_IF_CHAIN),
                format!(
                    "else-if chain is too long after macro expansion (more than {} `else if`s, counting enclosing chains)",
                    MAX_ELSE_IF_CHAIN
                ),
            ));
        }
        if total(2) > MAX_OPERATOR_CHAIN {
            return Err((
                locate(root, 2, MAX_OPERATOR_CHAIN),
                format!(
                    "operator chain is too long after macro expansion (more than {} operators, counting enclosing chains)",
                    MAX_OPERATOR_CHAIN
                ),
            ));
        }
    }

    // Past the size bound, report at the smallest subtree that exceeds it:
    // descend while some child alone does.
    let max_size = MAX_EXPANDED_TREE_SIZE.max(arena.exprs.len() as u64);
    for &root in roots {
        if sizes[root] > max_size {
            let mut id = root;
            while let Some((child, _)) = nesting_edges(arena, id)
                .into_iter()
                .find(|&(c, _)| sizes[c] > max_size)
            {
                id = child;
            }
            return Err((
                arena.locs[id],
                format!(
                    "macro expansion is too large (more than {} expressions, counting each use of a macro argument)",
                    max_size
                ),
            ));
        }
    }
    Ok(())
}

/// An expression's children, each with the nesting levels, `else if`s and
/// operator links the parser counts for it (see `check_expanded_nesting`):
/// `[nesting, else_if, chain]`. An edge's chain weight is one when the
/// child is an operator link (`parser::is_chain_link`), so a path's total
/// is the links on it below the root, as `parser::MAX_OPERATOR_CHAIN`
/// counts them.
fn nesting_edges(arena: &ExprArena, id: ExprID) -> Vec<(ExprID, [u32; 3])> {
    let expr = &arena.exprs[id];
    let level = |ids: &[ExprID]| ids.iter().map(|&c| (c, 1, 0)).collect::<Vec<_>>();
    let edges = match expr {
        Expr::Block(es) | Expr::Tuple(es) | Expr::ArrayLiteral(es) | Expr::Macro(_, es) => {
            level(es)
        }
        Expr::Call(f, args) => {
            let mut v = vec![(*f, 0, 0)];
            v.extend(level(args));
            v
        }
        Expr::StructLit(_, fields) => fields.iter().map(|(_, e)| (*e, 1, 0)).collect(),
        Expr::ArrayIndex(a, i) => vec![(*a, 0, 0), (*i, 1, 0)],
        Expr::Array(t, s) => level(&[*t, *s]),
        Expr::Unop(_, e) | Expr::Lambda { body: e, .. } => vec![(*e, 1, 0)],
        Expr::If(c, t, Some(el)) => {
            let else_if = matches!(arena.exprs[*el], Expr::If(..)) as u32;
            vec![(*c, 0, 0), (*t, 0, 0), (*el, 0, else_if)]
        }
        _ => expr.subexprs().into_iter().map(|c| (c, 0, 0)).collect(),
    };
    edges
        .into_iter()
        .map(|(c, nest, else_if)| (c, [nest, else_if, is_chain_link(&arena.exprs[c]) as u32]))
        .collect()
}

#[derive(Clone, Debug, Eq, PartialEq, Hash)]
pub struct StructDecl {
    pub name: Name,
    pub typevars: Vec<Name>,
    pub fields: Vec<Field>,
}

impl StructDecl {
    pub fn find_field(&self, name: &Name) -> Option<Field> {
        for field in &self.fields {
            if field.name == *name {
                return Some(field.clone());
            }
        }
        None
    }

    pub fn field_offset(&self, name: &Name, decls: &DeclTable, inst: &Instance) -> i32 {
        let mut off = 0;
        for field in &self.fields {
            if field.name == *name {
                return off;
            }
            off += field.ty.subst(inst).size(decls);
        }
        panic!()
    }
}

/// Provides a set of functions that some type variables
/// must satisfy.
#[derive(Clone, Debug, Eq, PartialEq, Hash)]
pub struct Interface {
    pub name: Name,
    pub typevars: Vec<Name>,
    pub funcs: Vec<FuncDecl>,
    pub loc: Loc,
}

/// Top-level declaration.
#[derive(Clone, Debug, Eq, PartialEq, Hash)]
pub enum Decl {
    Func(FuncDecl),
    Macro(FuncDecl),
    Struct(StructDecl),
    Enum {
        name: Name,
        cases: Vec<Name>,
    },
    Global {
        name: Name,
        typevars: Vec<Name>,
        ty: TypeID,
        /// Location of the declaration in source code.
        loc: Loc,
        /// Whether the host can write this global between (or during) calls
        /// into the program, as it does for ports, `frames` and `sampleRate`.
        /// Nothing the program does to a host-written global can be relied
        /// on to hold the next time it runs. The host names the globals it
        /// writes with `Compiler::add_host_global`; if it names none, every
        /// global is assumed host-written.
        host_written: bool,
    },
    Interface(Interface),
    Const {
        name: Name,
        value: i64,
    },
    Assume {
        arena: ExprArena,
        cond: ExprID,
    },
}

impl Decl {
    pub fn find_field(&self, name: &Name) -> Option<Field> {
        if let Decl::Struct(st) = self {
            st.find_field(name)
        } else {
            None
        }
    }
}

pub fn find_field(fields: &[Field], name: Name) -> Option<Field> {
    for field in fields {
        if field.name == name {
            return Some(field.clone());
        }
    }
    None
}

impl Decl {
    pub fn name(&self) -> Name {
        match self {
            Decl::Func(FuncDecl { name, .. }) => *name,
            Decl::Macro(FuncDecl { name, .. }) => *name,
            Decl::Struct(StructDecl { name, .. }) => *name,
            Decl::Enum { name, .. } => *name,
            Decl::Global { name, .. } => *name,
            Decl::Interface(Interface { name, .. }) => *name,
            Decl::Const { name, .. } => *name,
            Decl::Assume { .. } => Name::str("__assume"),
        }
    }

    /// Pretty-print a declaration in lyte syntax.
    ///
    /// This method formats a declaration as it would appear in lyte source code,
    /// suitable for displaying to users or generating code.
    ///
    /// # Examples
    ///
    /// ```ignore
    /// // Given a function declaration:
    /// let decl = Decl::Func(func);
    /// let output = decl.pretty_print(&decls);
    /// // Output: "add(a: i32, b: i32) → i32"
    /// ```
    pub fn pretty_print(&self) -> String {
        match self {
            Decl::Func(func) => format_func_decl(func, false),
            Decl::Macro(func) => format_func_decl(func, true),
            Decl::Struct(st) => format_struct_decl(st),
            Decl::Enum { name, cases } => format_enum_decl(*name, cases),
            Decl::Global {
                name, typevars, ty, ..
            } => {
                let tvs = format_typevars(typevars);
                format!("var {}{}: {}", name, tvs, ty.pretty_print())
            }
            Decl::Interface(iface) => format_interface(iface),
            Decl::Const { name, value } => format!("const {} = {}", name, value),
            Decl::Assume { arena, cond } => {
                format!("assume {}", arena.exprs[*cond].pretty_print(arena, 0))
            }
        }
    }
}

fn format_typevars(typevars: &[Name]) -> String {
    if typevars.is_empty() {
        String::new()
    } else {
        format!(
            "<{}>",
            typevars
                .iter()
                .map(|tv| tv.to_string())
                .collect::<Vec<_>>()
                .join(", ")
        )
    }
}

fn format_params(params: &[Param]) -> String {
    params
        .iter()
        .map(|p| {
            if let Some(ty) = p.ty {
                format!("{}: {}", p.name, ty.pretty_print())
            } else {
                p.name.to_string()
            }
        })
        .collect::<Vec<_>>()
        .join(", ")
}

fn format_constraints(constraints: &[InterfaceConstraint]) -> String {
    if constraints.is_empty() {
        String::new()
    } else {
        let formatted = constraints
            .iter()
            .map(|c| {
                if c.typevars.is_empty() {
                    c.interface_name.to_string()
                } else {
                    format!(
                        "{}<{}>",
                        c.interface_name,
                        c.typevars
                            .iter()
                            .map(|tv| tv.to_string())
                            .collect::<Vec<_>>()
                            .join(", ")
                    )
                }
            })
            .collect::<Vec<_>>()
            .join(", ");
        format!(" where {}", formatted)
    }
}

fn format_func_decl(func: &FuncDecl, is_macro: bool) -> String {
    let keyword = if is_macro { "macro" } else { "" };
    let typevars = format_typevars(&func.typevars);
    let params = format_params(&func.params);
    let ret_type = if matches!(&*func.ret, Type::Void) {
        String::new()
    } else {
        format!(" → {}", func.ret.pretty_print())
    };
    let constraints = format_constraints(&func.constraints);
    let requires = func
        .requires
        .iter()
        .map(|&r| {
            format!(
                " require {}",
                func.arena.exprs[r].pretty_print(&func.arena, 0)
            )
        })
        .collect::<Vec<_>>()
        .join("");

    let signature = if is_macro {
        format!("macro {}{}", func.name, typevars)
    } else if keyword.is_empty() {
        format!("{}{}", func.name, typevars)
    } else {
        format!("{} {}{}", keyword, func.name, typevars)
    };

    if let Some(body_id) = func.body {
        let body_str = func.arena.exprs[body_id].pretty_print(&func.arena, 0);
        format!(
            "{}({}){}{}{} {}",
            signature, params, ret_type, constraints, requires, body_str
        )
    } else {
        format!(
            "{}({}){}{}{}",
            signature, params, ret_type, constraints, requires
        )
    }
}

fn format_struct_decl(st: &StructDecl) -> String {
    let typevars = format_typevars(&st.typevars);
    let fields = st
        .fields
        .iter()
        .map(|f| format!("    {}: {}", f.name, f.ty.pretty_print()))
        .collect::<Vec<_>>()
        .join(",\n");

    if fields.is_empty() {
        format!("struct {}{} {{}}", st.name, typevars)
    } else {
        format!("struct {}{} {{\n{}\n}}", st.name, typevars, fields)
    }
}

fn format_enum_decl(name: Name, cases: &[Name]) -> String {
    if cases.is_empty() {
        format!("enum {} {{}}", name)
    } else {
        let cases_str = cases
            .iter()
            .map(|c| c.to_string())
            .collect::<Vec<_>>()
            .join(", ");
        format!("enum {} {{ {} }}", name, cases_str)
    }
}

fn format_interface(iface: &Interface) -> String {
    let typevars = format_typevars(&iface.typevars);
    let funcs = iface
        .funcs
        .iter()
        .map(|f| format!("    {}", format_func_decl(f, false)))
        .collect::<Vec<_>>()
        .join("\n");

    if funcs.is_empty() {
        format!("interface {}{} {{}}", iface.name, typevars)
    } else {
        format!("interface {}{} {{\n{}\n}}", iface.name, typevars, funcs)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_pretty_print_func() {
        let func = FuncDecl {
            name: Name::str("add"),
            typevars: vec![],
            size_vars: vec![],
            params: vec![
                Param {
                    name: Name::str("a"),
                    ty: Some(mk_type(Type::Int32)),
                },
                Param {
                    name: Name::str("b"),
                    ty: Some(mk_type(Type::Int32)),
                },
            ],
            body: None,
            ret: mk_type(Type::Int32),
            constraints: vec![],
            requires: vec![],
            loc: test_loc(),
            arena: ExprArena::new(),
            types: vec![],
            closure_vars: vec![],
            proven_indices: Vec::new(),
            checked_requires: Vec::new(),
            is_extern: false,
        };

        let decl = Decl::Func(func);
        let output = decl.pretty_print();
        assert_eq!(output, "add(a: i32, b: i32) → i32");
    }

    #[test]
    fn test_pretty_print_generic_func() {
        let mut arena = ExprArena::new();
        let body_id = arena.add(Expr::Id(Name::str("x")), test_loc());

        let func = FuncDecl {
            name: Name::str("id"),
            typevars: vec![Name::str("T")],
            size_vars: vec![],
            params: vec![Param {
                name: Name::str("x"),
                ty: Some(mk_type(Type::Var(Name::str("T")))),
            }],
            body: Some(body_id),
            ret: mk_type(Type::Var(Name::str("T"))),
            constraints: vec![],
            requires: vec![],
            loc: test_loc(),
            arena,
            types: vec![],
            closure_vars: vec![],
            proven_indices: Vec::new(),
            checked_requires: Vec::new(),
            is_extern: false,
        };

        let decl = Decl::Func(func);
        let output = decl.pretty_print();
        assert_eq!(output, "id<T>(x: T) → T x");
    }

    #[test]
    fn test_pretty_print_struct() {
        let st = StructDecl {
            name: Name::str("Point"),
            typevars: vec![],
            fields: vec![
                Field {
                    name: Name::str("x"),
                    ty: mk_type(Type::Float32),
                    loc: test_loc(),
                },
                Field {
                    name: Name::str("y"),
                    ty: mk_type(Type::Float32),
                    loc: test_loc(),
                },
            ],
        };

        let decl = Decl::Struct(st);
        let output = decl.pretty_print();
        assert_eq!(output, "struct Point {\n    x: f32,\n    y: f32\n}");
    }

    #[test]
    fn test_pretty_print_interface() {
        let iface = Interface {
            name: Name::str("Compare"),
            typevars: vec![Name::str("A")],
            funcs: vec![FuncDecl {
                name: Name::str("cmp"),
                typevars: vec![],
                size_vars: vec![],
                params: vec![
                    Param {
                        name: Name::str("lhs"),
                        ty: Some(mk_type(Type::Var(Name::str("A")))),
                    },
                    Param {
                        name: Name::str("rhs"),
                        ty: Some(mk_type(Type::Var(Name::str("A")))),
                    },
                ],
                body: None,
                ret: mk_type(Type::Int32),
                constraints: vec![],
                requires: vec![],
                loc: test_loc(),
                arena: ExprArena::new(),
                types: vec![],
                closure_vars: vec![],
                proven_indices: Vec::new(),
                checked_requires: Vec::new(),
                is_extern: false,
            }],
            loc: test_loc(),
        };

        let decl = Decl::Interface(iface);
        let output = decl.pretty_print();
        assert_eq!(
            output,
            "interface Compare<A> {\n    cmp(lhs: A, rhs: A) → i32\n}"
        );
    }

    #[test]
    fn test_pretty_print_global() {
        let decl = Decl::Global {
            name: Name::str("counter"),
            typevars: vec![],
            ty: mk_type(Type::Int32),
            loc: test_loc(),
            host_written: true,
        };

        let output = decl.pretty_print();
        assert_eq!(output, "var counter: i32");
    }

    #[test]
    fn test_pretty_print_enum() {
        let decl = Decl::Enum {
            name: Name::str("Status"),
            cases: vec![Name::str("Active"), Name::str("Inactive")],
        };

        let output = decl.pretty_print();
        assert_eq!(output, "enum Status { Active, Inactive }");
    }

    #[test]
    fn test_pretty_print_func_with_block_body() {
        let mut arena = ExprArena::new();
        // Create body: { x + 1 }
        let x_id = arena.add(Expr::Id(Name::str("x")), test_loc());
        let one_id = arena.add(Expr::Int(1, None), test_loc());
        let add_id = arena.add(Expr::Binop(Binop::Plus, x_id, one_id), test_loc());
        let body_id = arena.add(Expr::Block(vec![add_id]), test_loc());

        let func = FuncDecl {
            name: Name::str("increment"),
            typevars: vec![],
            size_vars: vec![],
            params: vec![Param {
                name: Name::str("x"),
                ty: Some(mk_type(Type::Int32)),
            }],
            body: Some(body_id),
            ret: mk_type(Type::Int32),
            constraints: vec![],
            requires: vec![],
            loc: test_loc(),
            arena,
            types: vec![],
            closure_vars: vec![],
            proven_indices: Vec::new(),
            checked_requires: Vec::new(),
            is_extern: false,
        };

        let decl = Decl::Func(func);
        let output = decl.pretty_print();
        assert_eq!(output, "increment(x: i32) → i32 {\n    x + 1\n}");
    }
}
