use crate::*;
use std::collections::{HashMap, HashSet};

/// A declaration reached from a function body, waiting to be emitted.
///
/// Calls don't process their callee's body right away: that would make the
/// pass recurse once per call-chain link and overflow the stack on long
/// chains. Instead the call records a request, and [`MonomorphPass::drain`]
/// processes requests with an explicit stack.
///
/// Function requests borrow from the [`DeclTable`], so a function is cloned
/// only once, when its request is taken up, however many calls reach it.
enum Request<'a> {
    /// A specialization of a generic function.
    Generic {
        key: MonomorphKey,
        generic: &'a FuncDecl,
    },
    /// A non-generic function, to be emitted under the given name.
    NonGeneric { name: Name, func: &'a FuncDecl },
    /// A concrete instance of a generic global.
    Global(Decl),
}

/// A function whose body has been processed, waiting for the declarations
/// its body reached to be emitted before it is.
struct Frame<'a> {
    /// The instantiation key, for generic specializations, which sit on the
    /// recursion detector's stack while their frame is live.
    key: Option<MonomorphKey>,
    func: FuncDecl,
    children: std::vec::IntoIter<Request<'a>>,
}

/// Manages the monomorphization process, generating specialized versions
/// of generic functions and structs.
pub struct MonomorphPass<'a> {
    /// Maps (function_name, type_args) -> mangled_name of the specialized version
    instantiations: HashMap<MonomorphKey, Name>,

    /// Detects infinite generic recursion
    recursion_detector: RecursionDetector,

    /// Newly generated specialized declarations
    out_decls: Vec<Decl>,

    /// Non-generic functions whose bodies have been processed (to prevent reprocessing).
    processed_non_generic: HashSet<Name>,

    /// Requests made by the function body currently being processed.
    pending: Vec<Request<'a>>,

    /// The declarations (in the input table) of the functions emitted, or
    /// specialized: everything else is unreachable.
    reached: HashSet<*const FuncDecl>,
}

impl<'a> MonomorphPass<'a> {
    pub fn new() -> Self {
        Self {
            instantiations: HashMap::new(),
            recursion_detector: RecursionDetector::new(),
            out_decls: Vec::new(),
            processed_non_generic: HashSet::new(),
            pending: Vec::new(),
            reached: HashSet::new(),
        }
    }

    /// Main entry point: monomorphize all functions starting from the entry point.
    ///
    /// This performs a demand-driven monomorphization, only specializing
    /// generic functions that are actually called with concrete types.
    ///
    /// Returns all reached function declarations and other declarations.
    pub fn monomorphize(
        &mut self,
        decls: &'a DeclTable,
        entry_point: Name,
    ) -> Result<Vec<Decl>, String> {
        self.monomorphize_multi(decls, &[entry_point])
    }

    /// Monomorphize starting from multiple entry points.
    ///
    /// Each entry point is processed as a root. The `processed_non_generic`
    /// set prevents reprocessing shared functions reached from multiple roots.
    ///
    /// Entry points that aren't defined are skipped — whether a missing entry
    /// point is an error is up to the client.
    pub fn monomorphize_multi(
        &mut self,
        decls: &'a DeclTable,
        entry_points: &[Name],
    ) -> Result<Vec<Decl>, String> {
        for &entry_point in entry_points {
            if decls.entry_point_overloads(entry_point).count() > 1 {
                return Err(format!(
                    "Multiple overloads found for entry point function '{}'",
                    entry_point
                ));
            }

            let Some(fdecl) = decls.find_entry_point(entry_point) else {
                continue;
            };

            if !self.processed_non_generic.contains(&fdecl.name) {
                self.pending.push(Request::NonGeneric {
                    name: fdecl.name,
                    func: fdecl,
                });
                self.drain(decls)?;
            }
        }

        for decl in decls.decls.iter() {
            match decl {
                Decl::Func(_) => {
                    // Functions are processed on demand
                }
                Decl::Global { typevars, .. } if !typevars.is_empty() => {
                    // Generic globals — concrete instances emitted during process_expr
                }
                _ => {
                    self.out_decls.push(decl.clone());
                }
            }
        }

        // Collect all declarations: original + specialized
        Ok(self.out_decls.clone())
    }

    /// Emit the pending requests and everything they reach.
    ///
    /// Each function's declaration is emitted after the declarations its
    /// body reaches, in the order the body reaches them, as a depth-first
    /// recursion into callees would. The recursion is replaced by an
    /// explicit stack of [`Frame`]s so that stack depth doesn't grow with
    /// call-chain length.
    fn drain(&mut self, decls: &'a DeclTable) -> Result<(), String> {
        let mut roots = std::mem::take(&mut self.pending).into_iter();
        let mut stack: Vec<Frame> = Vec::new();
        loop {
            let next = match stack.last_mut() {
                Some(frame) => frame.children.next(),
                None => roots.next(),
            };
            if let Some(request) = next {
                match self.start(request, decls) {
                    Ok(Some(frame)) => stack.push(frame),
                    Ok(None) => {}
                    Err(err) => {
                        // Leave the pass in a consistent state, as if the
                        // live frames had finished.
                        self.pending.clear();
                        for frame in &stack {
                            if frame.key.is_some() {
                                self.recursion_detector.end_instantiation();
                            }
                        }
                        return Err(err);
                    }
                }
            } else if let Some(frame) = stack.pop() {
                if frame.key.is_some() {
                    self.recursion_detector.end_instantiation();
                }
                self.out_decls.push(Decl::Func(frame.func));
            } else {
                return Ok(());
            }
        }
    }

    /// Start on a request. Returns a frame if it needs a function body
    /// processed, or `None` if it was already handled or needs no body.
    fn start(
        &mut self,
        request: Request<'a>,
        decls: &'a DeclTable,
    ) -> Result<Option<Frame<'a>>, String> {
        let (key, mut func) = match request {
            Request::Global(decl) => {
                let Decl::Global { name, .. } = &decl else {
                    unreachable!("Request::Global holds a global");
                };
                if self.processed_non_generic.insert(*name) {
                    self.out_decls.push(decl);
                }
                return Ok(None);
            }
            Request::NonGeneric { name, func } => {
                if !self.processed_non_generic.insert(name) {
                    return Ok(None);
                }
                self.reached.insert(func as *const FuncDecl);
                let mut func = func.clone();
                func.name = name;
                (None, func)
            }
            Request::Generic { key, generic } => {
                if self.instantiations.contains_key(&key) {
                    return Ok(None);
                }
                // Check for infinite recursion
                self.recursion_detector.check(&key)?;
                self.recursion_detector.begin_instantiation(key.clone());
                self.reached.insert(generic as *const FuncDecl);
                let func = specialize(&key, generic);
                self.instantiations.insert(key.clone(), func.name);
                (Some(key), func)
            }
        };
        if let Err(err) = self.process_function(&mut func, decls) {
            if key.is_some() {
                self.recursion_detector.end_instantiation();
            }
            return Err(err);
        }
        Ok(Some(Frame {
            key,
            func,
            children: std::mem::take(&mut self.pending).into_iter(),
        }))
    }

    /// Process a single function, finding all generic calls within it.
    /// The declarations it reaches are left in `self.pending`.
    fn process_function(&mut self, fdecl: &mut FuncDecl, decls: &'a DeclTable) -> Result<(), String> {
        debug_assert!(self.pending.is_empty());
        if let Some(body) = fdecl.body {
            self.process_expr(body, fdecl, decls)?;
        }
        Ok(())
    }

    /// Recursively process an expression, looking for function calls
    fn process_expr(
        &mut self,
        expr_id: ExprID,
        fdecl: &mut FuncDecl,
        decls: &'a DeclTable,
    ) -> Result<(), String> {
        // Clone the expression to avoid borrow checker issues
        let expr = fdecl.arena[expr_id].clone();

        match &expr {
            Expr::TypeApp(name, type_args) => {
                // Explicit type application: name⟨i32⟩.
                // The type args are known directly — no inference needed.
                let fn_decls = decls.find(*name);

                // Check generic functions. When multiple overloads have the
                // same number of type params, use the solved type to pick the
                // right one (e.g. different arities like new⟨T⟩() vs new⟨T⟩(cap)).
                let solved_type = fdecl.types[expr_id];
                for decl in fn_decls.iter() {
                    if let Decl::Func(target_fdecl) = decl {
                        if target_fdecl.typevars.len() == type_args.len() {
                            // Substitute explicit type args into the generic signature
                            // and check if it unifies with the solved call-site type.
                            let mut inst = Instance::new();
                            for (tv, ta) in target_fdecl.typevars.iter().zip(type_args.iter()) {
                                inst.insert(mk_type(Type::Var(*tv)), *ta);
                            }
                            let mut fresh_index = 1000;
                            let candidate_ty = target_fdecl
                                .ty()
                                .subst(&inst)
                                .fresh_aux(&mut fresh_index, &mut Instance::new());
                            let mut unify_inst = Instance::new();
                            if !unify(candidate_ty, solved_type, &mut unify_inst) {
                                continue;
                            }
                            // Size variables aren't among the explicit type
                            // arguments; read them from the solved call type.
                            let mut size_bindings = HashMap::new();
                            infer_size_bindings_pair(target_fdecl.ty(), solved_type, &mut size_bindings);
                            let size_args: Vec<i32> = target_fdecl
                                .size_vars
                                .iter()
                                .map(|sv| size_bindings.get(sv).copied().unwrap_or(0))
                                .collect();
                            let mangled = self.request_instantiation(
                                *name,
                                type_args.clone(),
                                size_args,
                                target_fdecl,
                                decls,
                            );
                            fdecl.arena.exprs[expr_id] = Expr::Id(mangled);
                            return Ok(());
                        }
                    }
                }

                // Check generic globals.
                for decl in fn_decls.iter() {
                    if let Decl::Global {
                        name: gname,
                        typevars,
                        ty,
                        loc: gloc,
                        host_written,
                    } = decl
                    {
                        if typevars.len() == type_args.len() {
                            let mut inst = Instance::new();
                            for (tv, ta) in typevars.iter().zip(type_args.iter()) {
                                inst.insert(mk_type(Type::Var(*tv)), *ta);
                            }
                            let mangled = crate::mangle::mangle_name(*gname, type_args);
                            if !self.processed_non_generic.contains(&mangled) {
                                let concrete_ty = ty.subst(&inst);
                                self.pending.push(Request::Global(Decl::Global {
                                    name: mangled,
                                    typevars: vec![],
                                    ty: concrete_ty,
                                    loc: *gloc,
                                    host_written: *host_written,
                                }));
                            }
                            fdecl.arena.exprs[expr_id] = Expr::Id(mangled);
                            return Ok(());
                        }
                    }
                }
            }
            Expr::Id(name) => {
                // Check if this identifier refers to a function
                // Get the solved type for this expression
                let solved_type = fdecl.types[expr_id];

                // Look up the declaration
                let fn_decls = decls.find(*name);

                // Only attempt function monomorphization if the solved type is a
                // function type. If it's not, this identifier was resolved to a
                // local variable/parameter by the type checker (which shadows
                // global function names), so skip the function loop.
                let is_func_type = matches!(*solved_type, Type::Func(_, _));
                if is_func_type {
                    // Whether some overload fits the call, and the last
                    // inference error from one that doesn't.
                    let mut matched = false;
                    let mut last_err = None;
                    for decl in fn_decls {
                        if let Decl::Func(target_fdecl) = decl {
                            if !target_fdecl.typevars.is_empty() {
                                // This is a generic function - compute type arguments from solved type
                                let type_args = match self.infer_type_arguments(
                                    target_fdecl,
                                    solved_type,
                                    fdecl,
                                ) {
                                    Ok(type_args) => type_args,
                                    // This overload doesn't fit the call
                                    // (#208); another one may.
                                    Err(e) if fn_decls.len() > 1 => {
                                        last_err = Some(e);
                                        continue;
                                    }
                                    Err(e) => return Err(e),
                                };
                                matched = true;

                                if !type_args.is_empty() {
                                    // Create a specialized version
                                    let mangled_name = self.request_instantiation(
                                        *name,
                                        type_args,
                                        vec![],
                                        target_fdecl,
                                        decls,
                                    );

                                    // Rewrite the identifier to use the mangled name
                                    fdecl.arena.exprs[expr_id] = Expr::Id(mangled_name);
                                }
                            } else {
                                // Non-generic function - include it and recursively process its body.
                                let non_generic_overload_count = fn_decls
                                    .iter()
                                    .filter(|d| matches!(d, Decl::Func(f) if f.typevars.is_empty()))
                                    .count();

                                if non_generic_overload_count > 1 {
                                    let func_ty = TypeID::new(Type::Func(
                                        target_fdecl.domain(),
                                        target_fdecl.ret,
                                    ));
                                    let mut inst = Instance::new();
                                    if unify(func_ty, solved_type, &mut inst) {
                                        matched = true;
                                        let param_types = target_fdecl.param_types();
                                        let mangled =
                                            crate::mangle::mangle_overload(*name, &param_types);

                                        if !self.processed_non_generic.contains(&mangled) {
                                            self.pending.push(Request::NonGeneric {
                                                name: mangled,
                                                func: target_fdecl,
                                            });
                                        }

                                        fdecl.arena.exprs[expr_id] = Expr::Id(mangled);
                                    }
                                } else {
                                    matched = true;
                                    if !self.processed_non_generic.contains(&target_fdecl.name) {
                                        self.pending.push(Request::NonGeneric {
                                            name: target_fdecl.name,
                                            func: target_fdecl,
                                        });
                                    }
                                }
                            }
                        }
                    }
                    // No overload fits: report it here rather than leave the
                    // call naming the unspecialized generic.
                    if !matched {
                        if let Some(e) = last_err {
                            return Err(e);
                        }
                    }
                } // is_func_type

                // Check for generic globals.
                for decl in fn_decls {
                    if let Decl::Global {
                        name: gname,
                        typevars,
                        ty,
                        loc: gloc,
                        host_written,
                    } = decl
                    {
                        if !typevars.is_empty() {
                            // Infer type arguments by unifying the generic type with
                            // the solved type at this expression.
                            let mut inst = Instance::new();
                            if unify_with_vars(*ty, solved_type, &mut inst) {
                                let type_args: Vec<TypeID> = typevars
                                    .iter()
                                    .map(|tv| {
                                        let var_ty = mk_type(Type::Var(*tv));
                                        inst.get(&var_ty).copied().unwrap_or(var_ty)
                                    })
                                    .collect();

                                let mangled = crate::mangle::mangle_name(*gname, &type_args);

                                // Emit the concrete global if not already done.
                                if !self.processed_non_generic.contains(&mangled) {
                                    let concrete_ty = ty.subst(&inst);
                                    self.pending.push(Request::Global(Decl::Global {
                                        name: mangled,
                                        typevars: vec![],
                                        ty: concrete_ty,
                                        loc: *gloc,
                                        host_written: *host_written,
                                    }));
                                }

                                fdecl.arena.exprs[expr_id] = Expr::Id(mangled);
                            }
                        }
                    }
                }
            }
            Expr::Call(fn_id, arg_ids) => {
                // Process arguments first
                let arg_ids = arg_ids.clone();
                for arg_id in &arg_ids {
                    self.process_expr(*arg_id, fdecl, decls)?;
                }

                let fn_id = *fn_id;

                // Check if this is a call to a size-var generic function.
                // We handle it here because we need the solved argument types.
                if let Expr::Id(fn_name) = fdecl.arena[fn_id].clone() {
                    let fn_decls = decls.find(fn_name);
                    let overloaded = fn_decls
                        .iter()
                        .filter(|d| matches!(d, Decl::Func(_)))
                        .count()
                        > 1;
                    // The size-var overload the call resolves to: when the
                    // name is overloaded, the one whose type fits the call's
                    // solved type, not just the first one (#208).
                    let solved_fn_type = fdecl.types[fn_id];
                    let size_var_func = fn_decls.iter().find_map(|d| {
                        if let Decl::Func(f) = d {
                            if !f.size_vars.is_empty()
                                && (!overloaded || fits_call_type(f, solved_fn_type))
                            {
                                Some(f)
                            } else {
                                None
                            }
                        } else {
                            None
                        }
                    });
                    if let Some(target_fdecl) = size_var_func {
                        // Infer size bindings from the solved callee and argument
                        // types vs the generic signature.
                        let size_bindings =
                            infer_size_bindings(target_fdecl, solved_fn_type, &arg_ids, fdecl);
                        if !size_bindings.is_empty() {
                            let size_args: Vec<i32> = target_fdecl
                                .size_vars
                                .iter()
                                .map(|sv| size_bindings.get(sv).copied().unwrap_or(0))
                                .collect();
                            // Also infer type arguments if the function has type vars.
                            let type_args = if !target_fdecl.typevars.is_empty() {
                                let solved_type = fdecl.types[fn_id];
                                self.infer_type_arguments(target_fdecl, solved_type, fdecl)?
                            } else {
                                vec![]
                            };
                            let mangled = self.request_instantiation(
                                fn_name,
                                type_args,
                                size_args,
                                target_fdecl,
                                decls,
                            );
                            fdecl.arena.exprs[fn_id] = Expr::Id(mangled);
                            // Update ALL caller types to substitute the resolved size vars.
                            for ty in fdecl.types.iter_mut() {
                                *ty = subst_size_vars(*ty, &size_bindings);
                            }
                            return Ok(());
                        }
                    }
                }

                // Process the function expression (which handles Id rewriting for type-var generics)
                self.process_expr(fn_id, fdecl, decls)?;
            }
            Expr::Binop(_, lhs, rhs) => {
                self.process_expr(*lhs, fdecl, decls)?;
                self.process_expr(*rhs, fdecl, decls)?;
            }
            Expr::Unop(_, arg) => {
                self.process_expr(*arg, fdecl, decls)?;
            }
            Expr::Let(_, init, _) => {
                self.process_expr(*init, fdecl, decls)?;
            }
            Expr::Var(_, init, _) => {
                if let Some(init_id) = init {
                    self.process_expr(*init_id, fdecl, decls)?;
                }
            }
            Expr::Block(exprs) => {
                for expr in exprs {
                    self.process_expr(*expr, fdecl, decls)?;
                }
            }
            Expr::Field(lhs, _) => {
                self.process_expr(*lhs, fdecl, decls)?;
            }
            Expr::ArrayIndex(lhs, rhs) => {
                self.process_expr(*lhs, fdecl, decls)?;
                self.process_expr(*rhs, fdecl, decls)?;
            }
            Expr::ArrayLiteral(elements) => {
                for elem in elements {
                    self.process_expr(*elem, fdecl, decls)?;
                }
            }
            Expr::If(cond, then_expr, else_expr) => {
                self.process_expr(*cond, fdecl, decls)?;
                self.process_expr(*then_expr, fdecl, decls)?;
                if let Some(else_id) = else_expr {
                    self.process_expr(*else_id, fdecl, decls)?;
                }
            }
            Expr::While(cond, body) => {
                self.process_expr(*cond, fdecl, decls)?;
                self.process_expr(*body, fdecl, decls)?;
            }
            Expr::Lambda { body, .. } => {
                self.process_expr(*body, fdecl, decls)?;
            }
            Expr::Return(inner) | Expr::Assume(inner) => {
                self.process_expr(*inner, fdecl, decls)?;
            }
            Expr::For {
                start, end, body, ..
            } => {
                let (start, end, body) = (*start, *end, *body);
                self.process_expr(start, fdecl, decls)?;
                self.process_expr(end, fdecl, decls)?;
                self.process_expr(body, fdecl, decls)?;
            }
            Expr::AsTy(inner, _) => {
                self.process_expr(*inner, fdecl, decls)?;
            }
            Expr::Tuple(elems) => {
                for e in elems.clone() {
                    self.process_expr(e, fdecl, decls)?;
                }
            }
            Expr::Arena(inner) => {
                self.process_expr(*inner, fdecl, decls)?;
            }
            Expr::StructLit(_, fields) => {
                let fields = fields.clone();
                for (_, fval) in &fields {
                    self.process_expr(*fval, fdecl, decls)?;
                }
            }
            Expr::Array(val, sz) => {
                let (val, sz) = (*val, *sz);
                self.process_expr(val, fdecl, decls)?;
                self.process_expr(sz, fdecl, decls)?;
            }
            // True leaves
            Expr::Int(_, _)
            | Expr::Real(_, _)
            | Expr::String(_)
            | Expr::Char(_)
            | Expr::True
            | Expr::False
            | Expr::Enum(_)
            | Expr::Error
            | Expr::Macro(_, _)
            | Expr::Break
            | Expr::Continue => {}
        }
        Ok(())
    }

    /// Infer concrete type arguments for a generic function call.
    fn infer_type_arguments(
        &self,
        generic_fdecl: &FuncDecl,
        call_site_type: TypeID,
        _caller_fdecl: &FuncDecl,
    ) -> Result<Vec<TypeID>, String> {
        if generic_fdecl.typevars.is_empty() {
            return Ok(Vec::new());
        }
        // Build the generic function type using the same convention as the
        // type checker: domain is always a tuple of parameter types.
        let generic_func_type = generic_fdecl.ty();
        // Convert named type variables (Var) to anonymous (Anon) for unification.
        let mut fresh_index = 1000;
        let mut fresh_inst = Instance::new();
        let fresh_func_type = generic_func_type.fresh_aux(&mut fresh_index, &mut fresh_inst);
        // Build map from typevar name to its Anon type.
        let var_to_anon: Vec<(Name, TypeID)> = generic_fdecl
            .typevars
            .iter()
            .map(|tv_name| {
                let tv = typevar(&tv_name.to_string());
                let anon_ty = fresh_inst.get(&tv).copied().unwrap_or(tv);
                (*tv_name, anon_ty)
            })
            .collect();
        // Unify the fresh generic type with the call-site type.
        let mut unify_inst = Instance::new();
        if !unify(fresh_func_type, call_site_type, &mut unify_inst) {
            return Err(format!(
                "Cannot infer type arguments for {}",
                generic_fdecl.name
            ));
        }
        // Extract type arguments: look up what each Anon resolved to.
        let mut type_args = Vec::new();
        for (_tv_name, anon_ty) in &var_to_anon {
            let resolved = find(*anon_ty, &unify_inst);
            type_args.push(resolved);
        }
        Ok(type_args)
    }

    /// Create a specialized version of a generic function (type vars only)
    /// and emit it along with everything it reaches.
    #[cfg(test)]
    fn instantiate_function(
        &mut self,
        name: Name,
        type_args: Vec<TypeID>,
        generic_fdecl: &'a FuncDecl,
        decls: &'a DeclTable,
    ) -> Result<Name, String> {
        let mangled = self.request_instantiation(name, type_args, vec![], generic_fdecl, decls);
        self.drain(decls)?;
        Ok(mangled)
    }

    /// Request a specialized version of a generic function with both type
    /// and size args, and return its mangled name. The specialization is
    /// created later, by [`Self::drain`].
    fn request_instantiation(
        &mut self,
        name: Name,
        type_args: Vec<TypeID>,
        size_args: Vec<i32>,
        generic_fdecl: &'a FuncDecl,
        decls: &'a DeclTable,
    ) -> Name {
        // Check if this generic name has multiple generic overloads with the
        // same typevar count. If so, include concrete param types in the key
        // to disambiguate (e.g. new<T>() vs new<T>(cap: i32)). Overloads
        // generic only in sizes count too (h<N>(a) vs h<N>(a, b)).
        let same_typevar_count = decls
            .find(name)
            .iter()
            .filter(|d| {
                matches!(d, Decl::Func(f) if f.typevars.len() == generic_fdecl.typevars.len()
                    && (!f.typevars.is_empty()
                        || (!f.size_vars.is_empty()
                            && f.size_vars.len() == generic_fdecl.size_vars.len())))
            })
            .count();
        let key = if same_typevar_count > 1 {
            let mut inst = Instance::new();
            for (tv, ta) in generic_fdecl.typevars.iter().zip(type_args.iter()) {
                inst.insert(mk_type(Type::Var(*tv)), *ta);
            }
            let concrete_params: Vec<TypeID> = generic_fdecl
                .param_types()
                .iter()
                .map(|t| t.subst(&inst))
                .collect();
            MonomorphKey::new_with_sizes(name, type_args.clone(), size_args.clone())
                .with_param_types(concrete_params)
        } else {
            MonomorphKey::new_with_sizes(name, type_args.clone(), size_args.clone())
        };

        // Check if already instantiated
        if let Some(mangled) = self.instantiations.get(&key) {
            return *mangled;
        }

        let mangled_name = key.mangled_name();
        self.pending.push(Request::Generic {
            key,
            generic: generic_fdecl,
        });
        mangled_name
    }

    /// Get all generated specialized declarations
    pub fn specialized_declarations(&self) -> &[Decl] {
        &self.out_decls
    }

    /// The mangled names of all functions newly created by monomorphization
    /// (i.e., specialized versions of generic functions). Excludes entry
    /// points and any pre-existing non-generic functions.
    /// Whether `f`, a function in the table monomorphized, is reachable:
    /// emitted, or specialized.
    pub fn reached(&self, f: &FuncDecl) -> bool {
        self.reached.contains(&(f as *const FuncDecl))
    }

    pub fn instantiated_names(&self) -> impl Iterator<Item = Name> + '_ {
        self.instantiations.values().copied()
    }

    /// Get the mangled name for a specific instantiation, if it exists
    pub fn get_instantiation(&self, key: &MonomorphKey) -> Option<Name> {
        self.instantiations.get(key).copied()
    }

    /// Get the full rewrite map for all instantiations
    pub fn get_rewrite_map(&self) -> &HashMap<MonomorphKey, Name> {
        &self.instantiations
    }
}

/// Clone a generic function and substitute the type and size args of `key`
/// into it, giving the specialized function named `key.mangled_name()`.
fn specialize(key: &MonomorphKey, generic_fdecl: &FuncDecl) -> FuncDecl {
    let mangled_name = key.mangled_name();

    // Create type substitution map
    let mut instance = Instance::new();
    for (type_param, type_arg) in generic_fdecl.typevars.iter().zip(key.type_args.iter()) {
        let type_var = typevar(&type_param.to_string());
        instance.insert(type_var, *type_arg);
    }

    // Create size substitution map: Name -> i32
    let size_bindings: HashMap<Name, i32> = generic_fdecl
        .size_vars
        .iter()
        .zip(key.size_args.iter())
        .map(|(sv, &n)| (*sv, n))
        .collect();

    // Clone and specialize the function declaration
    let mut specialized = generic_fdecl.clone();
    specialized.name = mangled_name;
    specialized.typevars = Vec::new();
    specialized.size_vars = Vec::new(); // No longer generic

    // Substitute types in return type (type vars + size vars in array sizes)
    specialized.ret = subst_size_vars(specialized.ret.subst(&instance), &size_bindings);

    // Substitute types in parameters
    for param in &mut specialized.params {
        if let Some(ref mut ty) = param.ty {
            *ty = subst_size_vars(ty.subst(&instance), &size_bindings);
        }
    }

    // Substitute types in the body's type map
    for ty in specialized.types.iter_mut() {
        *ty = subst_size_vars(ty.subst(&instance), &size_bindings);
    }

    // Substitute type args in TypeApp expressions (e.g. pool⟨T⟩ → pool⟨i32⟩)
    for expr in specialized.arena.exprs.iter_mut() {
        if let Expr::TypeApp(_, ref mut args) = expr {
            for arg in args.iter_mut() {
                *arg = subst_size_vars(arg.subst(&instance), &size_bindings);
            }
        }
    }

    // Substitute size vars in the body expressions (e.g. Expr::Id("N") → Expr::Int(3, None))
    if !size_bindings.is_empty() {
        substitute_size_var_exprs(&mut specialized.arena, &size_bindings);
    }

    specialized
}

/// Whether `target`'s type, with its type variables fresh, unifies with a
/// call's solved callee type. Size variables unify with any size.
fn fits_call_type(target: &FuncDecl, call_type: TypeID) -> bool {
    let mut fresh_index = 1000;
    let mut fresh_inst = Instance::new();
    let fresh = target.ty().fresh_aux(&mut fresh_index, &mut fresh_inst);
    let mut inst = Instance::new();
    unify(fresh, call_type, &mut inst)
}

/// Substitute `ArraySize::Var(N)` → `Known(n)` in a type using the size bindings.
fn subst_size_vars(ty: TypeID, bindings: &HashMap<Name, i32>) -> TypeID {
    match &*ty {
        Type::Array(elem, ArraySize::Var(name)) => {
            let elem2 = subst_size_vars(*elem, bindings);
            let size = bindings
                .get(name)
                .copied()
                .map(ArraySize::Known)
                .unwrap_or_else(|| ArraySize::Var(*name));
            mk_type(Type::Array(elem2, size))
        }
        Type::Array(elem, sz) => mk_type(Type::Array(subst_size_vars(*elem, bindings), sz.clone())),
        Type::Tuple(vs) => mk_type(Type::Tuple(
            vs.iter().map(|t| subst_size_vars(*t, bindings)).collect(),
        )),
        Type::Func(a, b) => mk_type(Type::Func(
            subst_size_vars(*a, bindings),
            subst_size_vars(*b, bindings),
        )),
        Type::Name(n, ps) => mk_type(Type::Name(
            *n,
            ps.iter().map(|t| subst_size_vars(*t, bindings)).collect(),
        )),
        _ => ty,
    }
}

/// Replace `Expr::Id(N)` with `Expr::Int(n, None)` for each size var binding, across all arena slots.
fn substitute_size_var_exprs(arena: &mut ExprArena, bindings: &HashMap<Name, i32>) {
    for slot in arena.exprs.iter_mut() {
        if let Expr::Id(name) = slot {
            if let Some(&val) = bindings.get(name) {
                *slot = Expr::Int(val as i64, None);
            }
        }
    }
}

/// Walk a type pair (generic param type vs concrete arg type) to extract size var bindings.
fn infer_size_bindings_pair(generic: TypeID, concrete: TypeID, out: &mut HashMap<Name, i32>) {
    match (&*generic, &*concrete) {
        (Type::Array(ge, ArraySize::Var(name)), Type::Array(ce, ArraySize::Known(n)))
            if *n != 0 =>
        {
            out.insert(*name, *n);
            infer_size_bindings_pair(*ge, *ce, out);
        }
        (Type::Array(ge, _), Type::Array(ce, _)) => infer_size_bindings_pair(*ge, *ce, out),
        (Type::Tuple(gs), Type::Tuple(cs)) => {
            for (g, c) in gs.iter().zip(cs.iter()) {
                infer_size_bindings_pair(*g, *c, out);
            }
        }
        (Type::Func(ga, gb), Type::Func(ca, cb)) => {
            infer_size_bindings_pair(*ga, *ca, out);
            infer_size_bindings_pair(*gb, *cb, out);
        }
        _ => {}
    }
}

/// Infer size var bindings for a call to `target` given the solved callee
/// type and the solved types of the argument expressions. The checker
/// instantiates size variables per call (#217), so the callee type has them
/// all, including ones that appear only in the result (`zeros<N>() -> [i32; N]`).
fn infer_size_bindings(
    target: &FuncDecl,
    callee_ty: TypeID,
    arg_ids: &[ExprID],
    caller: &FuncDecl,
) -> HashMap<Name, i32> {
    let mut out = HashMap::new();
    infer_size_bindings_pair(target.ty(), callee_ty, &mut out);
    for (param, &arg_id) in target.params.iter().zip(arg_ids.iter()) {
        if let Some(param_ty) = param.ty {
            let concrete_ty = caller.types[arg_id];
            infer_size_bindings_pair(param_ty, concrete_ty, &mut out);
        }
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    fn mk_simple_func(name: &str, typevars: Vec<&str>) -> FuncDecl {
        let mut arena = ExprArena::new();
        let body_expr = arena.add(Expr::Int(0, None), test_loc());

        FuncDecl {
            name: Name::str(name),
            typevars: typevars.iter().map(|s| Name::str(s)).collect(),
            size_vars: vec![],
            params: Vec::new(),
            constraints: Vec::new(),
            requires: vec![],
            ret: mk_type(Type::Void),
            body: Some(body_expr),
            arena,
            types: vec![mk_type(Type::Int32)],
            loc: test_loc(),
            closure_vars: vec![],
            proven_indices: Vec::new(),
            checked_requires: Vec::new(),
            is_extern: false,
        }
    }

    #[test]
    fn test_monomorph_pass_creation() {
        let pass = MonomorphPass::new();
        assert_eq!(pass.instantiations.len(), 0);
        assert_eq!(pass.out_decls.len(), 0);
    }

    #[test]
    fn test_instantiate_simple_function() {
        let mut pass = MonomorphPass::new();
        let generic_func = mk_simple_func("id", vec!["T"]);
        let decls = DeclTable::new(vec![]);

        let type_args = vec![mk_type(Type::Int32)];
        let result = pass.instantiate_function(Name::str("id"), type_args, &generic_func, &decls);

        assert!(result.is_ok());
        let mangled = result.unwrap();
        assert_eq!(mangled, Name::str("id$i32"));
        assert_eq!(pass.out_decls.len(), 1);
    }

    #[test]
    fn test_instantiate_same_function_twice() {
        let mut pass = MonomorphPass::new();
        let generic_func = mk_simple_func("id", vec!["T"]);
        let decls = DeclTable::new(vec![]);

        let type_args = vec![mk_type(Type::Int32)];

        // First instantiation
        let result1 =
            pass.instantiate_function(Name::str("id"), type_args.clone(), &generic_func, &decls);
        assert!(result1.is_ok());

        // Second instantiation - should reuse
        let result2 = pass.instantiate_function(Name::str("id"), type_args, &generic_func, &decls);
        assert!(result2.is_ok());
        assert_eq!(result1.unwrap(), result2.unwrap());

        // Should only have one specialized version
        assert_eq!(pass.out_decls.len(), 1);
    }

    #[test]
    fn test_instantiate_different_type_args() {
        let mut pass = MonomorphPass::new();
        let generic_func = mk_simple_func("id", vec!["T"]);
        let decls = DeclTable::new(vec![]);

        // id<i32>
        let result1 = pass.instantiate_function(
            Name::str("id"),
            vec![mk_type(Type::Int32)],
            &generic_func,
            &decls,
        );
        assert!(result1.is_ok());
        assert_eq!(result1.unwrap(), Name::str("id$i32"));

        // id<bool>
        let result2 = pass.instantiate_function(
            Name::str("id"),
            vec![mk_type(Type::Bool)],
            &generic_func,
            &decls,
        );
        assert!(result2.is_ok());
        assert_eq!(result2.unwrap(), Name::str("id$bool"));

        // Should have two specialized versions
        assert_eq!(pass.out_decls.len(), 2);
    }

    #[test]
    fn test_instantiate_multiple_type_params() {
        let mut pass = MonomorphPass::new();
        let generic_func = mk_simple_func("map", vec!["T0", "T1"]);
        let decls = DeclTable::new(vec![]);

        let type_args = vec![mk_type(Type::Int32), mk_type(Type::Bool)];
        let result = pass.instantiate_function(Name::str("map"), type_args, &generic_func, &decls);

        assert!(result.is_ok());
        assert_eq!(result.unwrap(), Name::str("map$i32$bool"));
    }

    #[test]
    fn test_process_expr_block() {
        let mut pass = MonomorphPass::new();
        let decls = DeclTable::new(vec![]);

        let mut arena = ExprArena::new();
        let expr1 = arena.add(Expr::Int(1, None), test_loc());
        let expr2 = arena.add(Expr::Int(2, None), test_loc());
        let block = arena.add(Expr::Block(vec![expr1, expr2]), test_loc());

        let mut fdecl = FuncDecl {
            name: Name::str("test"),
            typevars: Vec::new(),
            size_vars: Vec::new(),
            params: Vec::new(),
            constraints: Vec::new(),
            requires: vec![],
            ret: mk_type(Type::Void),
            body: Some(block),
            arena,
            types: vec![mk_type(Type::Void); 3],
            loc: test_loc(),
            closure_vars: vec![],
            proven_indices: Vec::new(),
            checked_requires: Vec::new(),
            is_extern: false,
        };

        let result = pass.process_expr(block, &mut fdecl, &decls);
        assert!(result.is_ok());
    }

    #[test]
    fn test_process_expr_binop() {
        let mut pass = MonomorphPass::new();
        let decls = DeclTable::new(vec![]);

        let mut arena = ExprArena::new();
        let lhs = arena.add(Expr::Int(1, None), test_loc());
        let rhs = arena.add(Expr::Int(2, None), test_loc());
        let binop = arena.add(Expr::Binop(Binop::Plus, lhs, rhs), test_loc());

        let mut fdecl = FuncDecl {
            name: Name::str("test"),
            typevars: Vec::new(),
            size_vars: Vec::new(),
            params: Vec::new(),
            constraints: Vec::new(),
            requires: vec![],
            ret: mk_type(Type::Void),
            body: Some(binop),
            arena,
            types: vec![mk_type(Type::Int32); 3],
            loc: test_loc(),
            closure_vars: vec![],
            proven_indices: Vec::new(),
            checked_requires: Vec::new(),
            is_extern: false,
        };

        let result = pass.process_expr(binop, &mut fdecl, &decls);
        assert!(result.is_ok());
    }

    #[test]
    fn test_process_expr_array_literal() {
        let mut pass = MonomorphPass::new();
        let decls = DeclTable::new(vec![]);

        let mut arena = ExprArena::new();
        let elem1 = arena.add(Expr::Int(1, None), test_loc());
        let elem2 = arena.add(Expr::Int(2, None), test_loc());
        let array = arena.add(Expr::ArrayLiteral(vec![elem1, elem2]), test_loc());

        let mut fdecl = FuncDecl {
            name: Name::str("test"),
            typevars: Vec::new(),
            size_vars: Vec::new(),
            params: Vec::new(),
            constraints: Vec::new(),
            requires: vec![],
            ret: mk_type(Type::Void),
            body: Some(array),
            arena,
            types: vec![mk_type(Type::Int32); 3],
            loc: test_loc(),
            closure_vars: vec![],
            proven_indices: Vec::new(),
            checked_requires: Vec::new(),
            is_extern: false,
        };

        let result = pass.process_expr(array, &mut fdecl, &decls);
        assert!(result.is_ok());
    }

    #[test]
    fn test_get_instantiation() {
        let mut pass = MonomorphPass::new();
        let generic_func = mk_simple_func("id", vec!["T"]);
        let decls = DeclTable::new(vec![]);

        let type_args = vec![mk_type(Type::Int32)];
        let key = MonomorphKey::new(Name::str("id"), type_args.clone());

        // Before instantiation
        assert!(pass.get_instantiation(&key).is_none());

        // After instantiation
        pass.instantiate_function(Name::str("id"), type_args, &generic_func, &decls)
            .unwrap();
        assert_eq!(pass.get_instantiation(&key), Some(Name::str("id$i32")));
    }

    #[test]
    fn test_specialized_declarations() {
        let mut pass = MonomorphPass::new();
        let generic_func = mk_simple_func("id", vec!["T"]);
        let decls = DeclTable::new(vec![]);

        assert_eq!(pass.specialized_declarations().len(), 0);

        pass.instantiate_function(
            Name::str("id"),
            vec![mk_type(Type::Int32)],
            &generic_func,
            &decls,
        )
        .unwrap();

        assert_eq!(pass.specialized_declarations().len(), 1);
    }

    #[test]
    fn test_type_substitution_in_specialized_func() {
        let mut pass = MonomorphPass::new();
        let decls = DeclTable::new(vec![]);

        // Create a generic function id<T>(x: T) -> T
        let t_var = typevar("T");
        let mut generic_func = mk_simple_func("id", vec!["T"]);
        generic_func.params = vec![Param {
            name: Name::str("x"),
            ty: Some(t_var),
        }];
        generic_func.ret = t_var;

        // Instantiate with i32
        pass.instantiate_function(
            Name::str("id"),
            vec![mk_type(Type::Int32)],
            &generic_func,
            &decls,
        )
        .unwrap();

        // Check the specialized declaration
        let specialized = &pass.out_decls[0];
        if let Decl::Func(fdecl) = specialized {
            assert_eq!(fdecl.name, Name::str("id$i32"));
            assert_eq!(fdecl.typevars.len(), 0); // No longer generic

            // Check that return type was substituted
            assert_eq!(*fdecl.ret, Type::Int32);

            // Check that parameter type was substituted
            assert_eq!(fdecl.params.len(), 1);
            assert_eq!(*fdecl.params[0].ty.unwrap(), Type::Int32);
        } else {
            panic!("Expected function declaration");
        }
    }

    #[test]
    fn test_monomorphize_with_empty_decls() {
        let mut pass = MonomorphPass::new();
        let decls = DeclTable::new(vec![]);

        // A missing entry point is not an error — it's simply skipped.
        let result = pass.monomorphize(&decls, Name::str("main"));
        assert_eq!(result.unwrap().len(), 0);
    }

    #[test]
    fn test_instantiate_with_nested_generic() {
        let mut pass = MonomorphPass::new();
        let decls = DeclTable::new(vec![]);

        // Create a generic function that works with nested types
        let mut generic_func = mk_simple_func("process", vec!["T"]);
        let t_var = typevar("T");
        let array_of_t = mk_type(Type::Array(t_var, ArraySize::Known(10)));
        generic_func.params = vec![Param {
            name: Name::str("arr"),
            ty: Some(array_of_t),
        }];
        generic_func.ret = t_var;

        // Instantiate with i32 -> should create process$i32
        let result = pass.instantiate_function(
            Name::str("process"),
            vec![mk_type(Type::Int32)],
            &generic_func,
            &decls,
        );

        assert!(result.is_ok());
        assert_eq!(result.unwrap(), Name::str("process$i32"));

        // Check that the specialized version has the correct array type
        let specialized = &pass.out_decls[0];
        if let Decl::Func(fdecl) = specialized {
            assert_eq!(fdecl.params.len(), 1);
            if let Type::Array(elem_ty, size) = &*fdecl.params[0].ty.unwrap() {
                assert_eq!(**elem_ty, Type::Int32);
                assert_eq!(*size, ArraySize::Known(10));
            } else {
                panic!("Expected array type");
            }
        }
    }

    #[test]
    fn test_multiple_instantiations_same_function() {
        let mut pass = MonomorphPass::new();
        let decls = DeclTable::new(vec![]);

        let generic_func = mk_simple_func("id", vec!["T"]);

        // Create three different instantiations
        let types = vec![
            mk_type(Type::Int32),
            mk_type(Type::Bool),
            mk_type(Type::Float32),
        ];

        for ty in types {
            pass.instantiate_function(Name::str("id"), vec![ty], &generic_func, &decls)
                .unwrap();
        }

        // Should have 3 specialized versions
        assert_eq!(pass.out_decls.len(), 3);
        assert_eq!(pass.instantiations.len(), 3);
    }

    #[test]
    fn test_instantiate_function_with_constraints() {
        let mut pass = MonomorphPass::new();
        let decls = DeclTable::new(vec![]);

        // Create a generic function with interface constraints
        let mut generic_func = mk_simple_func("add", vec!["T"]);
        generic_func.constraints = vec![InterfaceConstraint {
            interface_name: Name::str("Addable"),
            typevars: vec![Name::str("T")],
        }];

        let result = pass.instantiate_function(
            Name::str("add"),
            vec![mk_type(Type::Int32)],
            &generic_func,
            &decls,
        );

        assert!(result.is_ok());

        // Check that constraints are preserved (they're on the original, not the specialized)
        let specialized = &pass.out_decls[0];
        if let Decl::Func(fdecl) = specialized {
            // Specialized version should have constraints copied
            assert_eq!(fdecl.constraints.len(), 1);
            assert_eq!(fdecl.constraints[0].interface_name, Name::str("Addable"));
        }
    }

    #[test]
    fn test_instantiation_deduplication() {
        let mut pass = MonomorphPass::new();
        let decls = DeclTable::new(vec![]);

        let generic_func = mk_simple_func("id", vec!["T"]);
        let type_args = vec![mk_type(Type::Int32)];

        // First instantiation
        let key1 = MonomorphKey::new(Name::str("id"), type_args.clone());
        pass.instantiate_function(Name::str("id"), type_args.clone(), &generic_func, &decls)
            .unwrap();

        assert_eq!(pass.out_decls.len(), 1);

        // Same instantiation again - should not create duplicate
        pass.instantiate_function(Name::str("id"), type_args.clone(), &generic_func, &decls)
            .unwrap();

        assert_eq!(pass.out_decls.len(), 1);
        assert!(pass.instantiations.contains_key(&key1));
    }

    #[test]
    fn test_expr_traversal_coverage() {
        let mut pass = MonomorphPass::new();
        let decls = DeclTable::new(vec![]);

        // Test If expression
        let mut arena = ExprArena::new();
        let cond = arena.add(Expr::True, test_loc());
        let then_expr = arena.add(Expr::Int(1, None), test_loc());
        let else_expr = arena.add(Expr::Int(2, None), test_loc());
        let if_expr = arena.add(Expr::If(cond, then_expr, Some(else_expr)), test_loc());

        let mut fdecl = FuncDecl {
            name: Name::str("test"),
            typevars: Vec::new(),
            size_vars: Vec::new(),
            params: Vec::new(),
            constraints: Vec::new(),
            requires: vec![],
            ret: mk_type(Type::Void),
            body: Some(if_expr),
            arena,
            types: vec![
                mk_type(Type::Bool),
                mk_type(Type::Int32),
                mk_type(Type::Int32),
                mk_type(Type::Int32),
            ],
            loc: test_loc(),
            closure_vars: vec![],
            proven_indices: Vec::new(),
            checked_requires: Vec::new(),
            is_extern: false,
        };

        let result = pass.process_expr(if_expr, &mut fdecl, &decls);
        assert!(result.is_ok());
    }

    #[test]
    fn test_monomorphize_single_entry_point() {
        let mut pass = MonomorphPass::new();

        // Create a simple non-generic entry point function
        // main() { 42 }
        let mut arena = ExprArena::new();
        let body_expr = arena.add(Expr::Int(42, None), test_loc());

        let entry_func = FuncDecl {
            name: Name::str("main"),
            typevars: Vec::new(),
            size_vars: Vec::new(),
            params: Vec::new(),
            constraints: Vec::new(),
            requires: vec![],
            ret: mk_type(Type::Int32),
            body: Some(body_expr),
            arena,
            types: vec![mk_type(Type::Int32)],
            loc: test_loc(),
            closure_vars: vec![],
            proven_indices: Vec::new(),
            checked_requires: Vec::new(),
            is_extern: false,
        };

        let decls = DeclTable::new(vec![Decl::Func(entry_func)]);

        // Monomorphize starting from "main"
        let result = pass.monomorphize(&decls, Name::str("main"));

        assert!(result.is_ok());
        let all_decls = result.unwrap();

        // Should have 1 decl (just main, no specializations)
        assert_eq!(all_decls.len(), 1);
    }

    #[test]
    fn test_monomorphize_entry_point_calling_generic() {
        let mut pass = MonomorphPass::new();

        // Create a generic function id<T>(x: T) -> T { x }
        let t_var = typevar("T");
        let mut id_arena = ExprArena::new();
        let id_param_expr = id_arena.add(Expr::Id(Name::str("x")), test_loc());

        let id_func = FuncDecl {
            name: Name::str("id"),
            typevars: vec![Name::str("T")],
            size_vars: vec![],
            params: vec![Param {
                name: Name::str("x"),
                ty: Some(t_var),
            }],
            constraints: Vec::new(),
            requires: vec![],
            ret: t_var,
            body: Some(id_param_expr),
            arena: id_arena,
            types: vec![t_var],
            loc: test_loc(),
            closure_vars: vec![],
            proven_indices: Vec::new(),
            checked_requires: Vec::new(),
            is_extern: false,
        };

        // Create entry point function that calls id(42)
        // main() { id(42) }
        let mut main_arena = ExprArena::new();
        let arg_expr = main_arena.add(Expr::Int(42, None), test_loc());
        let fn_expr = main_arena.add(Expr::Id(Name::str("id")), test_loc());
        let call_expr = main_arena.add(Expr::Call(fn_expr, vec![arg_expr]), test_loc());

        let i32_type = mk_type(Type::Int32);
        let func_type = mk_type(Type::Func(tuple(vec![i32_type]), i32_type));

        let main_func = FuncDecl {
            name: Name::str("main"),
            typevars: Vec::new(),
            size_vars: Vec::new(),
            params: Vec::new(),
            constraints: Vec::new(),
            requires: vec![],
            ret: i32_type,
            body: Some(call_expr),
            arena: main_arena,
            types: vec![i32_type, func_type, i32_type],
            loc: test_loc(),
            closure_vars: vec![],
            proven_indices: Vec::new(),
            checked_requires: Vec::new(),
            is_extern: false,
        };

        let decls = DeclTable::new(vec![Decl::Func(id_func), Decl::Func(main_func)]);

        // Monomorphize starting from "main"
        let result = pass.monomorphize(&decls, Name::str("main"));

        assert!(result.is_ok());
        let all_decls = result.unwrap();

        // Should have 2 decls: main, id$i32 (specialized)
        assert_eq!(all_decls.len(), 2);

        // Find the specialized version
        let specialized_id = all_decls.iter().find(|d| {
            if let Decl::Func(f) = d {
                f.name.to_string().starts_with("id$")
            } else {
                false
            }
        });

        assert!(specialized_id.is_some());
        if let Some(Decl::Func(fdecl)) = specialized_id {
            // Should be specialized (no type variables)
            assert_eq!(fdecl.typevars.len(), 0);
            // Return type should be i32
            assert_eq!(*fdecl.ret, Type::Int32);
            // Name should start with "id$"
            assert!(fdecl.name.to_string().starts_with("id$"));
        } else {
            panic!("Expected function declaration");
        }

        assert_eq!(all_decls[0].pretty_print(), "id$i32(x: i32) → i32 x");
        assert_eq!(all_decls[1].pretty_print(), "main() → i32 id$i32(42)");
    }
}
