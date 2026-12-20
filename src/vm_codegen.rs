//! VM code generator.
//!
//! This module translates a DeclTable into a VMProgram that can be
//! executed by the register-based virtual machine.

use crate::decl::*;
use crate::defs::*;
use crate::expr::*;
use crate::types::*;
use crate::vm::*;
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
    func_idx: FuncIdx,
    /// Index of the Call instruction within that function.
    instr_idx: usize,
    /// Name of the function being called.
    callee: Name,
}

/// Code generator for the VM.
pub struct VMCodegen {
    /// The program being built.
    program: VMProgram,

    /// Map from function names to their indices in the program.
    func_indices: HashMap<Name, FuncIdx>,

    /// Functions that have been compiled.
    compiled_functions: HashSet<Name>,

    /// Functions that need to be compiled.
    pending_functions: Vec<Name>,

    /// Calls that need to be patched after all functions are compiled.
    pending_calls: Vec<PendingCall>,

    /// LoadImm instructions for function references that need patching.
    pending_func_loads: Vec<PendingCall>,

    /// Global variable offsets.
    globals: HashMap<Name, i32>,

    /// Counter for generating unique lambda names.
    lambda_counter: usize,

    /// Checked mode: emit `CheckIndex` before every indexed access and
    /// `CheckNonZero` before every integer division, so running the program
    /// traps on what the safety checker claims to rule out. For testing the
    /// checker's soundness only; see `new_checked`.
    checked: bool,

    /// Emit a runtime bounds check at every array and slice index
    /// (`Compiler::dynamic_checks`). Unlike checked mode, f32x4 lanes and
    /// divisors stay unchecked.
    pub dynamic_checks: bool,

    /// With dynamic checks, check proven indices and `require` clauses too
    /// (`Compiler::verify_proofs`).
    pub verify_proofs: bool,
}

impl Default for VMCodegen {
    fn default() -> Self {
        Self::new()
    }
}

impl VMCodegen {
    pub fn new() -> Self {
        Self {
            program: VMProgram::new(),
            func_indices: HashMap::new(),
            compiled_functions: HashSet::new(),
            pending_functions: Vec::new(),
            pending_calls: Vec::new(),
            pending_func_loads: Vec::new(),
            globals: HashMap::new(),
            lambda_counter: 0,
            checked: false,
            dynamic_checks: false,
            verify_proofs: false,
        }
    }

    /// A codegen for checked mode: the program traps with "index out of
    /// bounds" or "division by zero" instead of performing an access or
    /// division the safety checker should have ruled out. Run the result
    /// on `VM::run`; the ARM64 interpreter doesn't implement the checks.
    pub fn new_checked() -> Self {
        Self {
            checked: true,
            ..Self::new()
        }
    }

    /// Collect global variables and compute their offsets.
    fn declare_globals(&mut self, decls: &DeclTable) {
        let mut offset: i32 = 0;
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

    /// Compile a DeclTable into a VMProgram.
    ///
    /// This looks for a "main" function and compiles it along with all
    /// functions it calls.
    pub fn compile(&mut self, decls: &DeclTable) -> Result<VMProgram, String> {
        let main_name = Name::str("main");
        self.compile_multi(decls, &[main_name])
    }

    /// Compile multiple entry points into a VMProgram.
    ///
    /// Entry points that aren't defined are skipped: only the ones that were
    /// found show up in `program.entry_points`.
    pub fn compile_multi(
        &mut self,
        decls: &DeclTable,
        entry_points: &[Name],
    ) -> Result<VMProgram, String> {
        // First, collect all global variables.
        self.declare_globals(decls);

        // Compile each entry point root.
        for &ep_name in entry_points {
            if self.compiled_functions.contains(&ep_name) {
                continue;
            }
            let Some(ep_decl) = decls.find_entry_point(ep_name) else {
                continue;
            };
            self.compile_function(ep_decl, decls)?;

            // Compile any pending functions (called by this entry point or transitively).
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
        // point that was actually found (for backward compat). If none were
        // found, program.entry stays at its default and the map is empty.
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

        // Patch all pending calls with the correct function indices.
        for pending in &self.pending_calls {
            if let Some(&callee_idx) = self.func_indices.get(&pending.callee) {
                let func = &mut self.program.functions[pending.func_idx as usize];
                if let Opcode::Call {
                    func: ref mut f, ..
                } = func.code[pending.instr_idx]
                {
                    *f = callee_idx;
                }
            }
        }

        // Patch all pending function reference loads with the correct function indices.
        for pending in &self.pending_func_loads {
            if let Some(&callee_idx) = self.func_indices.get(&pending.callee) {
                let func = &mut self.program.functions[pending.func_idx as usize];
                if let Opcode::LoadImm { ref mut value, .. } = func.code[pending.instr_idx] {
                    *value = callee_idx as i64;
                }
            }
        }

        // Phase 2: Strip NOPs now that all patching is done.
        for func in &mut self.program.functions {
            crate::vm_optimize::compact(&mut func.code);
        }

        Ok(std::mem::take(&mut self.program))
    }

    /// Compile a single function.
    fn compile_function(&mut self, decl: &FuncDecl, decls: &DeclTable) -> Result<FuncIdx, String> {
        let mut func = VMFunction::new(&*decl.name);
        func.param_count = crate::compiler::encoded_arg_count(decl.params.len(), false);

        let mut translator = FunctionTranslator::new(
            decl,
            decls,
            &mut self.pending_functions,
            &mut self.lambda_counter,
            &self.globals,
        );
        translator.checked = self.checked;
        translator.dynamic_checks = self.dynamic_checks;
        translator.verify_proofs = self.verify_proofs;
        translator.site_base = self.program.check_sites.0.len() as u32;
        translator.translate(&mut func);
        let sites = std::mem::take(&mut translator.check_sites);
        self.program.check_sites.0.extend(sites);

        // Extract debug info: register and slot names for disassembly.
        for (&name, &reg) in &translator.variables {
            if translator.reg_promoted.contains(&name) {
                func.reg_names.push((reg, format!("{}", name)));
            }
        }
        for (&name, &slot) in &translator.local_slots {
            func.slot_names.push((slot, format!("{}", name)));
        }

        // Peephole optimize: eliminate redundant instructions + register allocation.
        let opaque: std::collections::HashSet<usize> = translator
            .func_load_patches
            .iter()
            .map(|patch| patch.instr_idx)
            .chain(translator.lambda_patches.iter().map(|(idx, _)| *idx))
            .collect();
        if let Some(alloc) = crate::vm_optimize::optimize(
            &mut func.code,
            func.param_count as u8,
            func.local_slots as u32,
            &opaque,
        ) {
            let mapping = alloc.mapping;
            // Spill code shifts instructions: move the indices recorded for
            // patching calls and function/lambda references.
            if let Some(map) = &alloc.index_map {
                for call in &mut translator.calls_to_patch {
                    call.instr_idx = map[call.instr_idx];
                }
                for patch in &mut translator.func_load_patches {
                    patch.instr_idx = map[patch.instr_idx];
                }
                for (instr_idx, _) in &mut translator.lambda_patches {
                    *instr_idx = map[*instr_idx];
                }
            }
            // Register allocation compacted the register numbering, and may
            // have spilled registers to slots after the variable slots.
            // Update locals_size: variable and spill slots, then the
            // (now smaller) register save area.
            func.local_slots = (func.local_slots as u32)
                .checked_add(alloc.spill_slots)
                .expect("VM locals size exceeds u32");
            func.locals_size = (func.local_slots as u32)
                .checked_add(alloc.reg_count as u32)
                .and_then(|slots| slots.checked_mul(8))
                .expect("VM locals size exceeds u32");
            // Update debug register names with the new physical register numbers.
            for entry in &mut func.reg_names {
                let idx = entry.0 as usize;
                if idx < mapping.len() {
                    let preg = mapping[idx];
                    if preg != Reg::MAX {
                        entry.0 = preg;
                    }
                }
            }
            // Remove entries where the register was optimized away.
            func.reg_names.retain(|&(reg, _)| reg != Reg::MAX);
        }

        let idx = self.program.add_function(func);
        self.func_indices.insert(decl.name, idx);
        self.compiled_functions.insert(decl.name);

        // Extract data from translator before it's dropped (it borrows self.pending_functions).
        let calls_to_patch = std::mem::take(&mut translator.calls_to_patch);
        let func_load_patches = std::mem::take(&mut translator.func_load_patches);
        let pending_lambdas = std::mem::take(&mut translator.pending_lambdas);
        let lambda_patches = std::mem::take(&mut translator.lambda_patches);
        let extern_funcs = std::mem::take(&mut translator.extern_funcs);
        drop(translator);

        // Collect extern function descriptors.
        self.program.extern_funcs.extend(extern_funcs);

        // Collect pending calls.
        for call in calls_to_patch {
            self.pending_calls.push(PendingCall {
                func_idx: idx,
                instr_idx: call.instr_idx,
                callee: call.callee,
            });
        }

        // Collect pending function reference loads.
        for patch in func_load_patches {
            self.pending_func_loads.push(PendingCall {
                func_idx: idx,
                instr_idx: patch.instr_idx,
                callee: patch.callee,
            });
        }

        // Compile lambda functions and patch their indices into the parent function.
        for lambda_decl in pending_lambdas {
            let lambda_name = lambda_decl.name;
            let lambda_idx = self.compile_function(&lambda_decl, decls)?;
            // Patch every LoadImm placeholder for this lambda.
            for &(instr_idx, patch_name) in &lambda_patches {
                if patch_name == lambda_name {
                    if let Opcode::LoadImm { ref mut value, .. } =
                        self.program.functions[idx as usize].code[instr_idx]
                    {
                        *value = lambda_idx as i64;
                    }
                }
            }
        }

        Ok(idx)
    }

    /// Get or create a function index for a given name.
    fn get_or_create_func_index(&mut self, name: Name) -> FuncIdx {
        if let Some(&idx) = self.func_indices.get(&name) {
            idx
        } else {
            // Create a placeholder index - the function will be compiled later.
            let idx = self.program.functions.len() as FuncIdx;
            self.func_indices.insert(name, idx);
            self.pending_functions.push(name);
            idx
        }
    }
}

/// Check if an expression is simple enough to inline: no blocks, control flow,
/// let/var bindings, or nested calls. Only arithmetic, comparisons, literals,
/// identifiers, type casts, and field access are allowed.
fn is_inline_expr(id: ExprID, arena: &ExprArena) -> bool {
    match &arena[id] {
        Expr::Int(_, _) | Expr::Real(_, _) | Expr::Id(_) | Expr::True | Expr::False => true,
        Expr::Binop(op, lhs, rhs) => {
            !matches!(op, Binop::Assign)
                && is_inline_expr(*lhs, arena)
                && is_inline_expr(*rhs, arena)
        }
        Expr::Unop(_, operand) => is_inline_expr(*operand, arena),
        Expr::AsTy(inner, _) => is_inline_expr(*inner, arena),
        Expr::Field(base, _) => is_inline_expr(*base, arena),
        // A block with a single expression (e.g. `{ lhs - rhs }`) is inlineable.
        Expr::Block(exprs) if exprs.len() == 1 => is_inline_expr(exprs[0], arena),
        // If-else with simple branches (e.g. `if x < y { -1 } else { 1 }`)
        Expr::If(cond, then_expr, Some(else_expr)) => {
            is_inline_expr(*cond, arena)
                && is_inline_expr(*then_expr, arena)
                && is_inline_expr(*else_expr, arena)
        }
        _ => false,
    }
}

/// A snapshot of a translator's name-keyed binding state. See
/// `FunctionTranslator::save_bindings`.
struct SavedBindings {
    variables: HashMap<Name, Reg>,
    variable_types: HashMap<Name, TypeID>,
    local_slots: HashMap<Name, u32>,
    reg_promoted: HashSet<Name>,
    reference_vars: HashSet<Name>,
    captured_vars: HashSet<Name>,
}

/// A call instruction that needs patching.
struct CallToPatch {
    /// Index of the Call instruction.
    instr_idx: usize,
    /// Name of the function being called.
    callee: Name,
}

/// Translator for a single function body.
struct FunctionTranslator<'a> {
    /// The function declaration being translated.
    decl: &'a FuncDecl,

    /// Declaration table for looking up types and functions.
    decls: &'a DeclTable,

    /// Map from variable names to their register numbers.
    /// For pointer types, the register holds the memory address.
    /// For register-promoted scalars, the register holds the value directly.
    variables: HashMap<Name, Reg>,

    /// Declared representation type for local bindings.
    variable_types: HashMap<Name, TypeID>,

    /// Set of variable names that are register-promoted (value in register, not memory).
    reg_promoted: HashSet<Name>,

    /// Names a lambda in this function mentions. These are shared with the
    /// closure by address, so they must never be register-promoted.
    lambda_referenced: HashSet<Name>,

    /// Set of variable names whose register stores a reference address.
    reference_vars: HashSet<Name>,

    /// Map from variable names to their local slot indices (for addressable vars).
    local_slots: HashMap<Name, u32>,

    /// `Expr::Let` ids whose value-copy is unobservable, so the binding can
    /// alias the initializer's storage instead. See `crate::copy_elision`.
    elidable_lets: HashSet<crate::ExprID>,

    /// Next available register.
    next_reg: Reg,

    /// Next available local slot.
    next_slot: u32,

    /// Total size of local variables in bytes.
    locals_size: u32,

    /// Functions that are called and need to be compiled.
    pending_functions: &'a mut Vec<Name>,

    /// Counter for generating unique lambda names.
    lambda_counter: &'a mut usize,

    /// Map from function name to expected function index.
    called_functions: HashMap<Name, FuncIdx>,

    /// Current next function index for placeholders.
    next_func_idx: FuncIdx,

    /// Calls that need patching.
    calls_to_patch: Vec<CallToPatch>,

    /// Lambda FuncDecls extracted from this function body, to be compiled afterward.
    pending_lambdas: Vec<FuncDecl>,

    /// LoadImm instructions that need to be patched with lambda function indices.
    lambda_patches: Vec<(usize, Name)>,

    /// LoadImm instructions that need to be patched with function indices (function references).
    func_load_patches: Vec<CallToPatch>,

    /// Global variable offsets.
    globals: &'a HashMap<Name, i32>,

    /// Output pointer register for functions returning pointer types.
    output_ptr: Option<Reg>,

    /// Local slot where the output pointer is saved (survives across calls).
    output_ptr_slot: Option<u32>,

    /// Tracks if a return has been emitted (so we don't emit epilogue).
    has_returned: bool,

    /// Stack of loop context for nested loops.
    /// continue_target: code position to jump to for continue (0 = use continue_patches).
    /// continue_patches: positions of Jump instructions needing patching to continue target.
    /// break_patches: positions of Jump instructions needing patching to loop exit.
    loop_stack: Vec<LoopContext>,

    /// Byte offset in locals where registers are saved.
    save_regs_offset: u32,

    /// Variables captured from an enclosing scope (accessed via double indirection).
    captured_vars: HashSet<Name>,

    /// Extern function info collected during translation.
    extern_funcs: Vec<crate::vm::ExternFuncInfo>,

    /// Checked mode (see `VMCodegen::checked`).
    checked: bool,

    /// Dynamic bounds checks (see `VMCodegen::dynamic_checks`).
    dynamic_checks: bool,

    /// Check proven indices too (see `VMCodegen::verify_proofs`).
    verify_proofs: bool,

    /// The locations of the checks this function adds, which get the sites
    /// `site_base`, `site_base + 1`, ...; appended to the program's
    /// `check_sites`.
    check_sites: Vec<crate::cancel::CheckSite>,
    site_base: u32,
}

/// Convert a Lyte type to ExternTypes for FFI marshalling.
/// Slices expand to two arguments: (pointer, i32 length).
fn type_to_extern_types(ty: TypeID) -> Vec<crate::vm::ExternType> {
    match &*ty {
        Type::Void => vec![crate::vm::ExternType::Void],
        Type::Bool => vec![crate::vm::ExternType::Bool],
        Type::Int32 => vec![crate::vm::ExternType::I32],
        Type::Float32 => vec![crate::vm::ExternType::F32],
        Type::Float64 => vec![crate::vm::ExternType::F64],
        Type::Slice(_) => vec![crate::vm::ExternType::Ptr, crate::vm::ExternType::I32],
        Type::Reference(_) => vec![crate::vm::ExternType::Ptr],
        _ => panic!(
            "unsupported extern function parameter type: {}",
            ty.pretty_print()
        ),
    }
}

/// Check if a type should be returned via output pointer.
fn returns_via_pointer(ty: TypeID) -> bool {
    matches!(
        &*ty,
        Type::Array(_, _) | Type::Slice(_) | Type::Name(_, _) | Type::Tuple(_) | Type::Float32x4
    )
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
            decls,
            variables: HashMap::new(),
            variable_types: HashMap::new(),
            reg_promoted: HashSet::new(),
            lambda_referenced: decl.names_referenced_in_lambdas(),
            reference_vars: HashSet::new(),
            local_slots: HashMap::new(),
            elidable_lets: crate::copy_elision::elidable_let_copies(decl),
            next_reg: 0,
            next_slot: 0,
            locals_size: 0,
            pending_functions,
            lambda_counter,
            called_functions: HashMap::new(),
            next_func_idx: 0,
            calls_to_patch: Vec::new(),
            pending_lambdas: Vec::new(),
            lambda_patches: Vec::new(),
            func_load_patches: Vec::new(),
            globals,
            output_ptr: None,
            output_ptr_slot: None,
            has_returned: false,
            save_regs_offset: 0,
            captured_vars: HashSet::new(),
            loop_stack: Vec::new(),
            extern_funcs: Vec::new(),
            checked: false,
            dynamic_checks: false,
            verify_proofs: false,
            check_sites: Vec::new(),
            site_base: 0,
        }
    }

    /// In checked mode, or with dynamic checks at an array or slice index
    /// `site` the safety checker didn't prove, an index into a value of type
    /// `arr_ty` needs a runtime check: record it and return its check site.
    /// Checked mode checks proven sites too: it's for testing those proofs.
    /// Array and slice indices fold the check into a checked indexing op
    /// (`SliceLoad32Checked` and the rest); f32x4 lanes use `CheckIndex`.
    fn index_check_site(&mut self, site: ExprID, arr_ty: TypeID) -> Option<u32> {
        let proven = self.decl.index_proven(site);
        let dynamic = self.dynamic_checks
            && matches!(&*arr_ty, Type::Array(..) | Type::Slice(_))
            && (!proven || self.verify_proofs);
        if !self.checked && !dynamic {
            return None;
        }
        if !matches!(&*arr_ty, Type::Float32x4 | Type::Array(..) | Type::Slice(_)) {
            return None;
        }
        // Report the index inside the brackets: in `a[i][j]` both index
        // expressions share `a`'s location.
        let loc = match &self.decl.arena.exprs[site] {
            Expr::ArrayIndex(_, index) => self.decl.arena.locs[*index],
            _ => self.decl.arena.locs[site],
        };
        Some(self.add_check_site(crate::cancel::CheckSite { loc, proven }))
    }

    /// Emit a separate `CheckIndex` of `idx` against the length of `arr`,
    /// of type `arr_ty`, reporting check site `site`.
    fn emit_check_index_op(&mut self, arr_ty: TypeID, arr: Reg, idx: Reg, site: u32, func: &mut VMFunction) {
        let len = self.alloc_reg();
        match &*arr_ty {
            Type::Float32x4 => {
                func.emit(Opcode::LoadImm { dst: len, value: 4 });
            }
            Type::Array(_, n) => {
                func.emit(Opcode::LoadImm {
                    dst: len,
                    value: n.known() as i64,
                });
            }
            Type::Slice(_) => {
                func.emit(Opcode::Load32Off {
                    dst: len,
                    base: arr,
                    offset: 8,
                });
            }
            _ => return,
        }
        func.emit(Opcode::CheckIndex { idx, len, site });
    }

    /// With `check` the site of a needed index check: the checked address
    /// of element `idx` (of `elem_size` bytes) of the array or slice `arr`,
    /// of type `arr_ty`, in one op. If that op can't hold the operands, emit
    /// a separate `CheckIndex` instead and return `None`, as without
    /// `check`: the caller computes the address.
    fn emit_checked_element_addr(
        &mut self,
        arr_ty: TypeID,
        arr: Reg,
        idx: Reg,
        elem_size: i32,
        check: Option<u32>,
        func: &mut VMFunction,
    ) -> Option<Reg> {
        let site = check?;
        match &*arr_ty {
            Type::Array(_, n) => {
                if let (Ok(len), Ok(elem_size)) = (std::convert::TryFrom::try_from(n.known()), std::convert::TryFrom::try_from(elem_size)) {
                    let dst = self.alloc_reg();
                    func.emit(Opcode::ArrayIndexAddrChecked {
                        dst,
                        base: arr,
                        index: idx,
                        len,
                        elem_size,
                        site,
                    });
                    return Some(dst);
                }
            }
            Type::Slice(_) => {
                if let Ok(elem_size) = std::convert::TryFrom::try_from(elem_size) {
                    let dst = self.alloc_reg();
                    func.emit(Opcode::SliceIndexAddrChecked {
                        dst,
                        slice: arr,
                        index: idx,
                        elem_size,
                        site,
                    });
                    return Some(dst);
                }
            }
            _ => {}
        }
        self.emit_check_index_op(arr_ty, arr, idx, site, func);
        None
    }

    /// Record a runtime check and return its site: its index in the
    /// program's `check_sites`, which a failed check reports.
    fn add_check_site(&mut self, check: crate::cancel::CheckSite) -> u32 {
        self.check_sites.push(check);
        self.site_base + self.check_sites.len() as u32 - 1
    }

    /// Trap if the integer divisor `b`, the expression `divisor_id` of the
    /// division `site`, is zero: in checked mode always, and with dynamic
    /// checks unless the safety checker proved it non-zero (and
    /// `verify_proofs` is off).
    fn emit_divisor_check(&mut self, site: ExprID, divisor_id: ExprID, b: Reg, func: &mut VMFunction) {
        let proven = self.decl.index_proven(site);
        let dynamic = self.dynamic_checks && (!proven || self.verify_proofs);
        if !self.checked && !dynamic {
            return;
        }
        let loc = self.decl.arena.locs[divisor_id];
        let site = self.add_check_site(crate::cancel::CheckSite { loc, proven });
        func.emit(Opcode::CheckNonZero { src: b, site });
    }

    /// Translate the function body.
    fn translate(&mut self, func: &mut VMFunction) {
        // If return type is a pointer type, first parameter is output pointer.
        if returns_via_pointer(self.decl.ret) {
            self.output_ptr = Some(self.alloc_reg());
            func.param_count += 1;
        }

        // Reserve registers for parameters (these are the incoming argument positions).
        let param_count = self.decl.params.len();
        for _ in 0..param_count {
            self.alloc_reg();
        }

        // Ensure r0 is reserved even for 0-parameter functions.
        // r0 is the return value register and is clobbered by every Call instruction.
        // Variables must never live in r0 across calls.
        if self.next_reg == 0 {
            self.alloc_reg();
        }

        // Emit SaveRegs with placeholders. Both count and slot will be patched
        // after translation when we know how many registers are used.
        // The save area is placed after all local variable slots to avoid
        // over-reserving space.
        func.emit(Opcode::SaveRegs {
            start_reg: 0,
            count: 0, // Placeholder - will be patched
            slot: 0,  // Placeholder - will be patched
        });

        // Save the output pointer to a local slot so it survives across calls.
        if let Some(out_reg) = self.output_ptr {
            let slot = self.alloc_local(8);
            self.output_ptr_slot = Some(slot);
            let addr = self.alloc_reg();
            func.emit(Opcode::LocalAddr { dst: addr, slot });
            func.emit(Opcode::Store64 { addr, src: out_reg });
        }

        // Handle parameters. Scalars stay in registers (SaveRegs preserves them
        // across calls). Pointer types are stored to local slots.
        let param_offset = if returns_via_pointer(self.decl.ret) {
            1u8
        } else {
            0u8
        };
        for (i, param) in self.decl.params.iter().enumerate() {
            let src_reg = i as Reg + param_offset as Reg;
            let ty = param.ty.expect("parameter must have type");

            if let Type::Reference(inner) = &*ty {
                let reg = self.alloc_reg();
                func.emit(Opcode::Move {
                    dst: reg,
                    src: src_reg,
                });
                self.variables.insert(param.name, reg);
                self.variable_types.insert(param.name, *inner);
                self.reference_vars.insert(param.name);
            } else if !self.is_ptr_type(&ty) {
                // Scalar parameter: copy to a dedicated register so the param
                // register can be reused. The copy will be eliminated by
                // move forwarding if possible.
                let reg = self.alloc_reg();
                func.emit(Opcode::Move {
                    dst: reg,
                    src: src_reg,
                });
                self.variables.insert(param.name, reg);
                self.variable_types.insert(param.name, ty);
                self.reg_promoted.insert(param.name);
            } else {
                // Pointer-represented parameters are passed as addresses.
                // Copy them out of the call argument registers so scalar
                // returns in r0 cannot clobber long-lived pointer params.
                let reg = self.alloc_reg();
                func.emit(Opcode::Move {
                    dst: reg,
                    src: src_reg,
                });
                self.variables.insert(param.name, reg);
                self.variable_types.insert(param.name, ty);
            }
        }

        // Set up captured closure variables.
        // The closure pointer was set by CallClosure before entering this function.
        if !self.decl.closure_vars.is_empty() {
            let closure_ptr_reg = self.alloc_reg();
            func.emit(Opcode::GetClosurePtr {
                dst: closure_ptr_reg,
            });
            for (i, cv) in self.decl.closure_vars.iter().enumerate() {
                // Load the address of the captured variable from closure_struct[i].
                let addr_reg = self.alloc_reg();
                func.emit(Opcode::Load64Off {
                    dst: addr_reg,
                    base: closure_ptr_reg,
                    offset: (i * 8) as i32,
                });
                // Store this address in a local slot so it survives across calls.
                let slot = self.alloc_local(8);
                self.local_slots.insert(cv.name, slot);
                let slot_addr = self.alloc_reg();
                func.emit(Opcode::LocalAddr {
                    dst: slot_addr,
                    slot,
                });
                func.emit(Opcode::Store64 {
                    addr: slot_addr,
                    src: addr_reg,
                });
                // The variable maps to the address of the captured storage (a pointer).
                // Access goes: load addr from local slot → load/store value through addr.
                self.variables.insert(cv.name, addr_reg);
                self.variable_types.insert(cv.name, cv.ty);
                // Mark as a captured variable (accessed via double indirection).
                self.captured_vars.insert(cv.name);
            }
        }

        // Check the `require` clauses on entry (see `FuncDecl::checked_requires`).
        if self.decl.body.is_some() {
            for &(req, proven) in &self.decl.checked_requires {
                let holds = self.translate_expr(req, func);
                let loc = self.decl.arena.locs[req];
                let site = self.add_check_site(crate::cancel::CheckSite { loc, proven });
                func.emit(Opcode::CheckRequire { src: holds, site });
            }
        }

        // Translate the body if present.
        if let Some(body) = self.decl.body {
            let result_reg = self.translate_expr(body, func);

            // Skip epilogue if we already emitted a return (e.g., explicit return statement).
            if !self.has_returned {
                // Return the result.
                if returns_via_pointer(self.decl.ret) {
                    // Reload output pointer from local slot (r0 may have been
                    // clobbered by subcalls).
                    let output = self.reload_output_ptr(func);
                    let size = self.decl.ret.size(self.decls) as u32;
                    func.emit(Opcode::MemCopy {
                        dst: output,
                        src: result_reg,
                        size,
                    });
                    // Restore all registers before return.
                    func.emit(Opcode::RestoreRegs {
                        start_reg: 0,
                        count: 0, // Placeholder - will be patched
                        slot: self.save_regs_offset,
                    });
                    func.emit(Opcode::Return);
                } else {
                    // Move result to r0, restore r1..N, return
                    if result_reg != 0 {
                        func.emit(Opcode::Move {
                            dst: 0,
                            src: result_reg,
                        });
                    }
                    func.emit(Opcode::RestoreRegs {
                        start_reg: 1, // Skip r0 which has the return value
                        count: 0,     // Placeholder - will be patched
                        slot: self.save_regs_offset + 8,
                    });
                    func.emit(Opcode::Return);
                }
            }
        } else {
            // No body - restore all registers and return
            func.emit(Opcode::RestoreRegs {
                start_reg: 0,
                count: 0, // Placeholder - will be patched
                slot: self.save_regs_offset,
            });
            func.emit(Opcode::Return);
        }

        // Now that translation is complete, place the save area after all variable
        // slots and patch SaveRegs/RestoreRegs with the actual count and offset.
        let reg_count = self.next_reg;
        self.save_regs_offset = self
            .next_slot
            .checked_mul(8)
            .expect("VM locals size exceeds u32");
        self.locals_size = self
            .save_regs_offset
            .checked_add((reg_count as u32) * 8)
            .expect("VM locals size exceeds u32");

        for op in &mut func.code {
            match op {
                Opcode::SaveRegs { count, slot, .. } => {
                    *count = reg_count as u8;
                    *slot = self.save_regs_offset;
                }
                Opcode::RestoreRegs {
                    start_reg,
                    count,
                    slot,
                    ..
                } => {
                    if *start_reg == 1 {
                        *count = if reg_count > 1 {
                            (reg_count - 1) as u8
                        } else {
                            0
                        };
                        *slot = self.save_regs_offset + 8;
                    } else {
                        *count = reg_count as u8;
                        *slot = self.save_regs_offset;
                    }
                }
                _ => {}
            }
        }

        // Set function metadata.
        func.locals_size = self.locals_size;
        func.local_slots = self.next_slot;
    }

    /// Allocate a new register.
    fn alloc_reg(&mut self) -> Reg {
        let reg = self.next_reg;
        self.next_reg += 1;
        reg
    }

    /// Allocate a local slot for a variable.
    fn alloc_local(&mut self, size: u32) -> u32 {
        // The compiler rejects frames over the locals limit
        // (`check_frame_sizes` in compiler.rs) before codegen, so these can't
        // overflow; check anyway so a missed case panics instead of wrapping
        // into overlapping slots.
        let slot = self.next_slot;
        let slots_needed = size.div_ceil(8); // Round up to 8-byte slots.
        self.locals_size = slots_needed
            .checked_mul(8)
            .and_then(|bytes| self.locals_size.checked_add(bytes))
            .expect("VM locals size exceeds u32");
        // locals_size is next_slot * 8, so the check above also bounds this.
        self.next_slot += slots_needed;
        slot
    }

    /// Reload the output pointer from its local slot into a fresh register.
    fn reload_output_ptr(&mut self, func: &mut VMFunction) -> Reg {
        let slot = self.output_ptr_slot.expect("output_ptr_slot not set");
        let addr = self.alloc_reg();
        func.emit(Opcode::LocalAddr { dst: addr, slot });
        let ptr = self.alloc_reg();
        func.emit(Opcode::Load64 { dst: ptr, addr });
        ptr
    }

    /// Forget everything known about an outer binding of `name`, so a new
    /// binding that shadows it is a clean rebinding rather than a mix of the
    /// two. Every read path consults these name-keyed sets before falling back
    /// to `variables`, so a leftover entry sends reads to the outer binding's
    /// storage (or through an indirection the new binding doesn't have).
    /// Block scope saves and restores all of them, so the outer binding's
    /// state comes back at block exit.
    fn shadow_outer_binding(&mut self, name: &Name) {
        self.local_slots.remove(name);
        self.reg_promoted.remove(name);
        self.reference_vars.remove(name);
        self.captured_vars.remove(name);
    }

    /// Snapshot every name-keyed binding fact, to be restored when the scope
    /// that shadowed it ends. Blocks and `for` loops both need this: a binding
    /// made inside one must stop being visible when it ends, and an outer
    /// binding of the same name must come back.
    fn save_bindings(&self) -> SavedBindings {
        SavedBindings {
            variables: self.variables.clone(),
            variable_types: self.variable_types.clone(),
            local_slots: self.local_slots.clone(),
            reg_promoted: self.reg_promoted.clone(),
            reference_vars: self.reference_vars.clone(),
            captured_vars: self.captured_vars.clone(),
        }
    }

    fn restore_bindings(&mut self, saved: SavedBindings) {
        self.variables = saved.variables;
        self.variable_types = saved.variable_types;
        self.local_slots = saved.local_slots;
        self.reg_promoted = saved.reg_promoted;
        self.reference_vars = saved.reference_vars;
        self.captured_vars = saved.captured_vars;
    }

    /// Give a scalar variable a local slot instead of a register, and return a
    /// register holding the slot's address.
    fn alloc_scalar_slot(&mut self, name: Name, ty: TypeID, func: &mut VMFunction) -> Reg {
        self.shadow_outer_binding(&name);
        let slot = self.alloc_local(ty.size(self.decls) as u32);
        self.local_slots.insert(name, slot);
        let addr = self.alloc_reg();
        func.emit(Opcode::LocalAddr { dst: addr, slot });
        self.variables.insert(name, addr);
        self.variable_types.insert(name, ty);
        self.reg_promoted.remove(&name);
        addr
    }

    /// Get the address of a variable's storage (for closure capture).
    /// For register-promoted vars, spills to a local slot first.
    fn get_var_address(&mut self, name: &Name, func: &mut VMFunction) -> Reg {
        if self.captured_vars.contains(name) {
            // This variable was itself captured from an enclosing scope.
            // Our local slot holds a *pointer* to the actual storage, so we
            // must follow the indirection to return the real address.
            let slot = *self.local_slots.get(name).unwrap();
            let slot_addr = self.alloc_reg();
            func.emit(Opcode::LocalAddr {
                dst: slot_addr,
                slot,
            });
            let actual_addr = self.alloc_reg();
            func.emit(Opcode::Load64 {
                dst: actual_addr,
                addr: slot_addr,
            });
            actual_addr
        } else if self.reg_promoted.contains(name) {
            // Register-promoted scalar: spill to a local slot so we have a stable address.
            let val_reg = *self.variables.get(name).unwrap();
            let slot = self.alloc_local(8);
            self.local_slots.insert(*name, slot);
            let addr = self.alloc_reg();
            func.emit(Opcode::LocalAddr { dst: addr, slot });
            func.emit(Opcode::Store64 { addr, src: val_reg });
            // Change variable from register-promoted to stack-allocated.
            self.reg_promoted.remove(name);
            self.variables.insert(*name, addr);
            addr
        } else if let Some(&slot) = self.local_slots.get(name) {
            // Already stack-allocated: return its address.
            let addr = self.alloc_reg();
            func.emit(Opcode::LocalAddr { dst: addr, slot });
            addr
        } else {
            // Should not happen for captured variables.
            panic!("get_var_address: variable {:?} has no storage", name);
        }
    }

    /// Get the type of an expression.
    fn expr_type(&self, expr: ExprID) -> TypeID {
        self.decl.types[expr]
    }

    /// Get the type that determines how an expression is represented at runtime.
    ///
    /// Type solving may coerce an array expression to a slice at a call site, but
    /// codegen still receives an array address and must build the slice fat
    /// pointer itself.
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

    /// Translate an expression and return the register containing the result.
    fn translate_expr(&mut self, expr: ExprID, func: &mut VMFunction) -> Reg {
        match &self.decl.arena.exprs[expr] {
            Expr::Int(n, _) => {
                let dst = self.alloc_reg();
                func.emit(Opcode::LoadImm { dst, value: *n });
                dst
            }

            Expr::Real(s, _) => {
                let dst = self.alloc_reg();
                let ty = self.expr_type(expr);
                match &*ty {
                    Type::Float32 => {
                        let value: f32 = s.parse().unwrap_or(0.0);
                        func.emit(Opcode::LoadF32 { dst, value });
                    }
                    Type::Float64 => {
                        let value: f64 = s.parse().unwrap_or(0.0);
                        func.emit(Opcode::LoadF64 { dst, value });
                    }
                    _ => {
                        let value: f32 = s.parse().unwrap_or(0.0);
                        func.emit(Opcode::LoadF32 { dst, value });
                    }
                }
                dst
            }

            Expr::True => {
                let dst = self.alloc_reg();
                func.emit(Opcode::LoadImm { dst, value: 1 });
                dst
            }

            Expr::False => {
                let dst = self.alloc_reg();
                func.emit(Opcode::LoadImm { dst, value: 0 });
                dst
            }

            Expr::Id(name) => {
                let ty = self.expr_type(expr);

                // Check if it's a captured closure variable (double indirection).
                if self.captured_vars.contains(name) {
                    // Load pointer-to-captured-storage from our local slot.
                    let slot = *self.local_slots.get(name).unwrap();
                    let slot_addr = self.alloc_reg();
                    func.emit(Opcode::LocalAddr {
                        dst: slot_addr,
                        slot,
                    });
                    let captured_addr = self.alloc_reg();
                    func.emit(Opcode::Load64 {
                        dst: captured_addr,
                        addr: slot_addr,
                    });
                    // Aggregates and slices are represented by their address,
                    // and the captured pointer already is that address —
                    // dereferencing it would yield the first word of the value.
                    if self.is_ptr_type(&ty) {
                        return captured_addr;
                    }
                    // Now load the value from the captured variable's storage.
                    let dst = self.alloc_reg();
                    self.emit_load(&ty, dst, captured_addr, func);
                    return dst;
                }

                // Check if it's a local variable.
                if let Some(&reg) = self.variables.get(name) {
                    if self.reference_vars.contains(name) {
                        if self.is_ptr_type(&ty) {
                            return reg;
                        }
                        let dst = self.alloc_reg();
                        self.emit_load(&ty, dst, reg, func);
                        dst
                    } else if self.reg_promoted.contains(name) {
                        // Register-promoted scalar: value is already in the register.
                        reg
                    } else if self.is_ptr_type(&ty) {
                        // Pointer type: re-emit LocalAddr to ensure the register
                        // is correct after calls that may have clobbered it.
                        if let Some(&slot) = self.local_slots.get(name) {
                            func.emit(Opcode::LocalAddr { dst: reg, slot });
                        }
                        reg
                    } else if let Some(&slot) = self.local_slots.get(name) {
                        // Non-promoted scalar in local slot: load from memory.
                        let dst = self.alloc_reg();
                        func.emit(Opcode::LocalAddr { dst, slot });
                        let load_dst = self.alloc_reg();
                        self.emit_load(&ty, load_dst, dst, func);
                        load_dst
                    } else {
                        reg
                    }
                } else if let Some(&offset) = self.globals.get(name) {
                    // Global variable - load from globals memory.
                    let addr = self.alloc_reg();
                    func.emit(Opcode::GlobalAddr { dst: addr, offset });
                    // Composite types (arrays, structs) are pointer-represented:
                    // return the address, don't load the value.
                    if self.is_ptr_type(&ty) {
                        addr
                    } else {
                        let dst = self.alloc_reg();
                        self.emit_load(&ty, dst, addr, func);
                        dst
                    }
                } else {
                    // Check if it's a function.
                    if let Type::Func(_, _) = &*ty {
                        // Build a 16-byte fat pointer {func_idx, 0} on the stack.
                        let fat_slot = self.alloc_local(16);
                        let fat_addr = self.alloc_reg();
                        func.emit(Opcode::LocalAddr {
                            dst: fat_addr,
                            slot: fat_slot,
                        });
                        // Store func_idx (patched later).
                        let func_idx_reg = self.alloc_reg();
                        self.pending_functions.push(*name);
                        let instr_idx = func.emit(Opcode::LoadImm {
                            dst: func_idx_reg,
                            value: 0,
                        });
                        self.func_load_patches.push(CallToPatch {
                            instr_idx,
                            callee: *name,
                        });
                        func.emit(Opcode::Store64 {
                            addr: fat_addr,
                            src: func_idx_reg,
                        });
                        // Store closure_ptr = 0.
                        let zero_reg = self.alloc_reg();
                        func.emit(Opcode::LoadImm {
                            dst: zero_reg,
                            value: 0,
                        });
                        func.emit(Opcode::Store64Off {
                            base: fat_addr,
                            offset: 8,
                            src: zero_reg,
                        });
                        fat_addr
                    } else {
                        // Unknown identifier - this shouldn't happen after type checking.
                        let dst = self.alloc_reg();
                        func.emit(Opcode::LoadImm { dst, value: 0 });
                        dst
                    }
                }
            }

            Expr::Binop(op, lhs_id, rhs_id) => {
                self.translate_binop(*op, *lhs_id, *rhs_id, expr, func)
            }

            Expr::Unop(op, arg_id) => self.translate_unop(*op, *arg_id, func),

            Expr::Call(fn_id, arg_ids) => self.translate_call(*fn_id, arg_ids, expr, func),

            Expr::Let(name, init, _) => {
                let ty = self.expr_type(expr);
                let init_reg = self.translate_expr(*init, func);
                let init_reg = self.wrap_for_expected_slice(init_reg, ty, *init, func);

                if !self.is_ptr_type(&ty) && self.lambda_referenced.contains(name) {
                    // Captured by a lambda: must live in memory, not a register.
                    let addr = self.alloc_scalar_slot(*name, ty, func);
                    self.emit_store(&ty, addr, init_reg, func);
                } else if !self.is_ptr_type(&ty) {
                    // Scalar: keep value in a register (SaveRegs preserves it across calls).
                    let reg = self.alloc_reg();
                    func.emit(Opcode::Move {
                        dst: reg,
                        src: init_reg,
                    });
                    self.shadow_outer_binding(name);
                    self.variables.insert(*name, reg);
                    self.variable_types.insert(*name, ty);
                    self.reg_promoted.insert(*name);
                } else if crate::copy_elision::is_value_aggregate(&ty)
                    && !self.elidable_lets.contains(&expr)
                {
                    // `let` binds aggregates by value, so the initializer's
                    // storage has to be copied — otherwise a slice coerced from
                    // the binding writes back into the source. Same shape as
                    // `var`, which has always copied.
                    let size = self.vm_type_size(&ty);
                    let slot = self.alloc_local(size);
                    self.shadow_outer_binding(name);
                    self.local_slots.insert(*name, slot);

                    let addr_reg = self.alloc_reg();
                    func.emit(Opcode::LocalAddr {
                        dst: addr_reg,
                        slot,
                    });
                    self.variables.insert(*name, addr_reg);
                    self.variable_types.insert(*name, ty);
                    self.emit_store(&ty, addr_reg, init_reg, func);
                    return addr_reg;
                } else {
                    // Pointer-represented let bindings carry the address value.
                    let reg = self.alloc_reg();
                    func.emit(Opcode::Move {
                        dst: reg,
                        src: init_reg,
                    });
                    // This binding has no slot of its own. If it shadows one
                    // that does, the outer slot mapping has to go: reads
                    // re-emit LocalAddr for any slot the name still maps to,
                    // which would clobber this binding's address register.
                    self.shadow_outer_binding(name);
                    self.variables.insert(*name, reg);
                    self.variable_types.insert(*name, ty);
                    return reg;
                }
                init_reg
            }

            Expr::Var(name, init, _) => {
                let ty = self.expr_type(expr);

                if !self.is_ptr_type(&ty) && self.lambda_referenced.contains(name) {
                    // Captured by a lambda: must live in memory, not a register.
                    let init_reg = if let Some(init_id) = init {
                        self.translate_expr(*init_id, func)
                    } else {
                        let zero = self.alloc_reg();
                        func.emit(Opcode::LoadImm { dst: zero, value: 0 });
                        zero
                    };
                    let addr = self.alloc_scalar_slot(*name, ty, func);
                    self.emit_store(&ty, addr, init_reg, func);
                } else if !self.is_ptr_type(&ty) {
                    // Scalar: keep value in a register.
                    let reg = self.alloc_reg();
                    if let Some(init_id) = init {
                        let init_reg = self.translate_expr(*init_id, func);
                        func.emit(Opcode::Move {
                            dst: reg,
                            src: init_reg,
                        });
                    } else {
                        func.emit(Opcode::LoadImm { dst: reg, value: 0 });
                    }
                    self.shadow_outer_binding(name);
                    self.variables.insert(*name, reg);
                    self.variable_types.insert(*name, ty);
                    self.reg_promoted.insert(*name);
                } else {
                    // Pointer type: store to local slot.
                    let size = self.vm_type_size(&ty);
                    let slot = self.alloc_local(size);
                    self.shadow_outer_binding(name);
                    self.local_slots.insert(*name, slot);

                    let addr_reg = self.alloc_reg();
                    func.emit(Opcode::LocalAddr {
                        dst: addr_reg,
                        slot,
                    });
                    self.variables.insert(*name, addr_reg);
                    self.variable_types.insert(*name, ty);

                    if let Some(init_id) = init {
                        let init_reg = self.translate_expr(*init_id, func);
                        let init_reg = self.wrap_for_expected_slice(init_reg, ty, *init_id, func);
                        func.emit(Opcode::LocalAddr {
                            dst: addr_reg,
                            slot,
                        });
                        self.emit_store(&ty, addr_reg, init_reg, func);
                    } else {
                        func.emit(Opcode::MemZero {
                            dst: addr_reg,
                            size,
                        });
                    }
                }

                // Return 0 for void-like expression.
                let result = self.alloc_reg();
                func.emit(Opcode::LoadImm {
                    dst: result,
                    value: 0,
                });
                result
            }

            Expr::StructLit(struct_name, fields) => {
                let ty = self.expr_type(expr);
                let size = self.vm_type_size(&ty);
                let slot = self.alloc_local(size);

                let base_reg = self.alloc_reg();
                func.emit(Opcode::LocalAddr {
                    dst: base_reg,
                    slot,
                });
                func.emit(Opcode::MemZero {
                    dst: base_reg,
                    size,
                });

                if let Type::Name(_, type_args) = &*ty {
                    let struct_decl = self.decls.find(*struct_name);
                    if let Decl::Struct(s) = &struct_decl[0] {
                        let inst: crate::Instance = s
                            .typevars
                            .iter()
                            .map(|tv| crate::types::mk_type(crate::Type::Var(*tv)))
                            .zip(type_args.iter().copied())
                            .collect();
                        for (fname, fval) in fields {
                            let val_reg = self.translate_expr(*fval, func);
                            let offset = s.field_offset(fname, self.decls, &inst);
                            let field_ty = self.expr_type(*fval);
                            // Re-load base address after translate_expr
                            // (it may have allocated registers that alias base_reg).
                            let addr = self.alloc_reg();
                            func.emit(Opcode::LocalAddr { dst: addr, slot });
                            self.emit_store_offset(&field_ty, addr, offset, val_reg, func);
                        }
                    }
                }

                // Re-emit the address as the result.
                let result = self.alloc_reg();
                func.emit(Opcode::LocalAddr { dst: result, slot });
                result
            }

            Expr::Block(exprs) => {
                if exprs.is_empty() {
                    let dst = self.alloc_reg();
                    func.emit(Opcode::LoadImm { dst, value: 0 });
                    dst
                } else {
                    // Save variable scope — declarations inside this block
                    // shadow outer names only for the duration of the block.
                    let saved = self.save_bindings();
                    let mut result = 0;
                    for expr_id in exprs {
                        result = self.translate_expr(*expr_id, func);
                    }
                    self.restore_bindings(saved);
                    result
                }
            }

            Expr::If(cond_id, then_id, else_id) => {
                self.translate_if(*cond_id, *then_id, *else_id, func)
            }

            Expr::While(cond_id, body_id) => self.translate_while(*cond_id, *body_id, func),

            Expr::For {
                var,
                start,
                end,
                body,
            } => self.translate_for(*var, *start, *end, *body, func),

            Expr::Assume(_) => {
                // No-op: assume is only used by the safety checker.
                let result = self.alloc_reg();
                func.emit(Opcode::LoadImm {
                    dst: result,
                    value: 0,
                });
                result
            }
            Expr::Return(expr_id) => {
                let result = self.translate_expr(*expr_id, func);
                let ret_ty = self.expr_type(*expr_id);

                if returns_via_pointer(ret_ty) {
                    // Reload output pointer from local slot (r0 may have been
                    // clobbered by subcalls).
                    let output = self.reload_output_ptr(func);
                    let size = ret_ty.size(self.decls) as u32;
                    func.emit(Opcode::MemCopy {
                        dst: output,
                        src: result,
                        size,
                    });
                    // Restore caller's registers before returning.
                    func.emit(Opcode::RestoreRegs {
                        start_reg: 0,
                        count: 0, // Will be patched
                        slot: self.save_regs_offset,
                    });
                    func.emit(Opcode::Return);
                } else {
                    // Move result to r0 before restoring (it will be preserved).
                    if result != 0 {
                        func.emit(Opcode::Move {
                            dst: 0,
                            src: result,
                        });
                    }
                    // Restore caller's registers, but skip r0 which has return value.
                    func.emit(Opcode::RestoreRegs {
                        start_reg: 1,                    // Skip r0
                        count: 0,                        // Will be patched to next_reg - 1
                        slot: self.save_regs_offset + 8, // Skip first 8 bytes (r0's slot)
                    });
                    func.emit(Opcode::Return);
                }
                self.has_returned = true;
                result
            }

            Expr::Break => {
                let break_jump = func.emit(Opcode::Jump { offset: 0 });
                self.loop_stack
                    .last_mut()
                    .expect("break outside loop")
                    .break_patches
                    .push(break_jump);
                let result = self.alloc_reg();
                func.emit(Opcode::LoadImm {
                    dst: result,
                    value: 0,
                });
                result
            }

            Expr::Continue => {
                let ctx = self.loop_stack.last().expect("continue outside loop");
                let continue_target = ctx.continue_target;
                if continue_target == 0 {
                    // For-loop: target not known yet, emit patch.
                    let jump_pos = func.emit(Opcode::Jump { offset: 0 });
                    self.loop_stack
                        .last_mut()
                        .unwrap()
                        .continue_patches
                        .push(jump_pos);
                } else {
                    let pos = func.code.len();
                    func.emit(Opcode::Jump {
                        offset: (continue_target as i32) - (pos as i32) - 1,
                    });
                }
                let result = self.alloc_reg();
                func.emit(Opcode::LoadImm {
                    dst: result,
                    value: 0,
                });
                result
            }

            Expr::Field(lhs_id, name) => self.translate_field(*lhs_id, *name, func),

            Expr::ArrayIndex(arr_id, idx_id) => {
                self.translate_array_index(expr, *arr_id, *idx_id, func)
            }

            Expr::ArrayLiteral(elements) => self.translate_array_literal(elements, expr, func),

            Expr::Array(value_expr, _size_expr) => {
                // Fill-array expression: [value; size], e.g. [0; 5]
                let fill_val = self.translate_expr(*value_expr, func);
                let ty = self.expr_type(expr);
                let size = ty.size(self.decls);

                let slot = self.alloc_local(size as u32);
                let addr_reg = self.alloc_reg();
                func.emit(Opcode::LocalAddr {
                    dst: addr_reg,
                    slot,
                });

                if let Type::Array(elem_ty, sz) = &*ty {
                    let count = sz.known();
                    let elem_size = elem_ty.size(self.decls);
                    let fill_val =
                        self.wrap_for_expected_slice(fill_val, *elem_ty, *value_expr, func);
                    for i in 0..count {
                        let offset = i * elem_size;
                        self.emit_store_offset(elem_ty, addr_reg, offset, fill_val, func);
                    }
                }

                addr_reg
            }

            Expr::String(s) => {
                let bytes = s.as_bytes();
                let total_size = bytes.len() as u32 + 1;
                let slot = self.alloc_local(total_size);
                let addr_reg = self.alloc_reg();
                func.emit(Opcode::LocalAddr {
                    dst: addr_reg,
                    slot,
                });
                let int8_ty = mk_type(Type::Int8);
                for (i, &b) in bytes.iter().enumerate() {
                    let val_reg = self.alloc_reg();
                    func.emit(Opcode::LoadImm {
                        dst: val_reg,
                        value: b as i64,
                    });
                    self.emit_store_offset(&int8_ty, addr_reg, i as i32, val_reg, func);
                }
                let null_reg = self.alloc_reg();
                func.emit(Opcode::LoadImm {
                    dst: null_reg,
                    value: 0,
                });
                self.emit_store_offset(&int8_ty, addr_reg, bytes.len() as i32, null_reg, func);
                addr_reg
            }

            Expr::Tuple(elements) => self.translate_tuple(elements, expr, func),

            Expr::AsTy(expr_id, target_ty) => self.translate_cast(*expr_id, *target_ty, func),

            Expr::Lambda { params, body } => {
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
                        let param_names: std::collections::HashSet<String> =
                            params.iter().map(|p| p.name.to_string()).collect();
                        let free_vars = collect_free_var_names(
                            *body,
                            &self.decl.arena,
                            &param_names,
                            &self.variables,
                            &self.decl.types,
                        );

                        // Build closure struct if there are captures.
                        let closure_ptr_val = if !free_vars.is_empty() {
                            let n = free_vars.len();
                            let closure_slot = self.alloc_local((n * 8) as u32);
                            let closure_addr = self.alloc_reg();
                            func.emit(Opcode::LocalAddr {
                                dst: closure_addr,
                                slot: closure_slot,
                            });
                            for (i, (name, _ty)) in free_vars.iter().enumerate() {
                                let var_name = Name::new(name.clone());
                                let var_addr = self.get_var_address(&var_name, func);
                                func.emit(Opcode::Store64Off {
                                    base: closure_addr,
                                    offset: (i * 8) as i32,
                                    src: var_addr,
                                });
                            }
                            closure_addr
                        } else {
                            let zero = self.alloc_reg();
                            func.emit(Opcode::LoadImm {
                                dst: zero,
                                value: 0,
                            });
                            zero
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
                            body: Some(*body),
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

                        // Build a 16-byte fat pointer {func_idx, closure_ptr}.
                        let fat_slot = self.alloc_local(16);
                        let fat_addr = self.alloc_reg();
                        func.emit(Opcode::LocalAddr {
                            dst: fat_addr,
                            slot: fat_slot,
                        });
                        // Store func_idx (patched later).
                        let func_idx_reg = self.alloc_reg();
                        let instr_idx = func.emit(Opcode::LoadImm {
                            dst: func_idx_reg,
                            value: 0,
                        });
                        self.lambda_patches.push((instr_idx, lambda_name));
                        func.emit(Opcode::Store64 {
                            addr: fat_addr,
                            src: func_idx_reg,
                        });
                        // Store closure_ptr.
                        func.emit(Opcode::Store64Off {
                            base: fat_addr,
                            offset: 8,
                            src: closure_ptr_val,
                        });
                        fat_addr
                    } else {
                        panic!(
                            "VM codegen lambda: expected tuple domain type, got {:?}",
                            dom
                        );
                    }
                } else {
                    panic!(
                        "VM codegen lambda: expected function type, got {:?}",
                        lambda_ty
                    );
                }
            }

            Expr::Char(c) => {
                let dst = self.alloc_reg();
                func.emit(Opcode::LoadImm {
                    dst,
                    value: *c as i64,
                });
                dst
            }

            Expr::Enum(case_name) => {
                let index = if let crate::Type::Name(enum_name, _) = &*self.decl.types[expr] {
                    let enum_decls = self.decls.find(*enum_name);
                    if let Some(crate::Decl::Enum { cases, .. }) = enum_decls
                        .iter()
                        .find(|d| matches!(d, crate::Decl::Enum { .. }))
                    {
                        cases.iter().position(|c| c == case_name).unwrap_or(0) as i64
                    } else {
                        0
                    }
                } else {
                    0
                };
                // Enums are pointer types (Type::Name). Allocate a local
                // slot for the i32 discriminant and return its address.
                let slot = self.alloc_local(4);
                let addr = self.alloc_reg();
                func.emit(Opcode::LocalAddr { dst: addr, slot });
                let val = self.alloc_reg();
                func.emit(Opcode::LoadImm {
                    dst: val,
                    value: index,
                });
                func.emit(Opcode::Store32 { addr, src: val });
                addr
            }

            Expr::Arena(inner) => self.translate_expr(*inner, func),

            _ => {
                // Unimplemented expression - return 0.
                let dst = self.alloc_reg();
                func.emit(Opcode::LoadImm { dst, value: 0 });
                dst
            }
        }
    }

    /// Try to emit a fused multiply-add/subtract instruction.
    /// Returns Some(dst) if successful, None if the pattern doesn't match.
    fn try_emit_fma(
        &mut self,
        op: Binop,
        lhs_id: ExprID,
        rhs_id: ExprID,
        is_f64: bool,
        func: &mut VMFunction,
    ) -> Option<Reg> {
        let arena = &self.decl.arena;

        if op == Binop::Plus {
            // a + b*c → FMulAdd { dst, a: b, b: c, c: a }
            if let Expr::Binop(Binop::Mult, ma, mb) = arena.exprs[rhs_id] {
                let c = self.translate_expr(lhs_id, func);
                let a = self.translate_expr(ma, func);
                let b = self.translate_expr(mb, func);
                let dst = self.alloc_reg();
                func.emit(if is_f64 {
                    Opcode::DMulAdd { dst, a, b, c }
                } else {
                    Opcode::FMulAdd { dst, a, b, c }
                });
                return Some(dst);
            }
            // b*c + a → FMulAdd { dst, a: b, b: c, c: a }
            if let Expr::Binop(Binop::Mult, ma, mb) = arena.exprs[lhs_id] {
                let a = self.translate_expr(ma, func);
                let b = self.translate_expr(mb, func);
                let c = self.translate_expr(rhs_id, func);
                let dst = self.alloc_reg();
                func.emit(if is_f64 {
                    Opcode::DMulAdd { dst, a, b, c }
                } else {
                    Opcode::FMulAdd { dst, a, b, c }
                });
                return Some(dst);
            }
        } else if op == Binop::Minus {
            // b*c - a → FMulSub { dst, a: b, b: c, c: a }  (b*c - a)
            if let Expr::Binop(Binop::Mult, ma, mb) = arena.exprs[lhs_id] {
                let a = self.translate_expr(ma, func);
                let b = self.translate_expr(mb, func);
                let c = self.translate_expr(rhs_id, func);
                let dst = self.alloc_reg();
                func.emit(if is_f64 {
                    Opcode::DMulSub { dst, a, b, c }
                } else {
                    Opcode::FMulSub { dst, a, b, c }
                });
                return Some(dst);
            }
            // a - b*c → FNMulAdd { dst, a: b, b: c, c: a }  (a - b*c)
            if let Expr::Binop(Binop::Mult, ma, mb) = arena.exprs[rhs_id] {
                let c = self.translate_expr(lhs_id, func);
                let a = self.translate_expr(ma, func);
                let b = self.translate_expr(mb, func);
                let dst = self.alloc_reg();
                func.emit(if is_f64 {
                    Opcode::DNMulAdd { dst, a, b, c }
                } else {
                    Opcode::FNMulAdd { dst, a, b, c }
                });
                return Some(dst);
            }
        }
        None
    }

    /// Translate a binary operation.
    /// Translate the binary operation `expr`, `lhs_id op rhs_id`.
    fn translate_binop(
        &mut self,
        op: Binop,
        lhs_id: ExprID,
        rhs_id: ExprID,
        expr: ExprID,
        func: &mut VMFunction,
    ) -> Reg {
        // Handle assignment specially.
        if op == Binop::Assign {
            return self.translate_assign(lhs_id, rhs_id, func);
        }

        // `a && b` evaluates `b` only if `a` is true, and `a || b` only if
        // `a` is false. The safety checker relies on this: in
        // `i > 0 && a[i - 1] < x` the index is proved only where `i > 0`.
        // A `b` that can't trap or have effects is evaluated eagerly
        // instead, which is cheaper and indistinguishable.
        if (op == Binop::And || op == Binop::Or)
            && !self.decl.arena.is_speculatable(&self.decl.types, rhs_id)
        {
            let dst = self.alloc_reg();
            let lhs = self.translate_expr(lhs_id, func);
            func.emit(Opcode::Move { dst, src: lhs });
            let skip_rhs = if op == Binop::And {
                func.emit(Opcode::JumpIfZero { cond: dst, offset: 0 })
            } else {
                func.emit(Opcode::JumpIfNotZero { cond: dst, offset: 0 })
            };
            // Like a single-branch `if`: a return in `b` may not run.
            let saved_has_returned = self.has_returned;
            let rhs = self.translate_expr(rhs_id, func);
            func.emit(Opcode::Move { dst, src: rhs });
            self.has_returned = saved_has_returned;
            func.patch_jump(skip_rhs);
            return dst;
        }

        // FMA: emit FMulAdd/FMulSub directly from the expression tree.
        if op == Binop::Plus || op == Binop::Minus {
            let ty = self.expr_type(lhs_id);
            let is_f32 = matches!(&*ty, Type::Float32);
            let is_f64 = matches!(&*ty, Type::Float64);
            if is_f32 || is_f64 {
                if let Some(reg) = self.try_emit_fma(op, lhs_id, rhs_id, is_f64, func) {
                    return reg;
                }
            }
        }

        // f32x4: ptr-represented SIMD ops — allocate result slot and emit SIMD opcode
        {
            let ty = self.expr_type(lhs_id);
            if matches!(&*ty, Type::Float32x4) {
                let lhs = self.translate_expr(lhs_id, func);
                let rhs = self.translate_expr(rhs_id, func);
                let slot = self.alloc_local(16);
                let dst = self.alloc_reg();
                func.emit(Opcode::LocalAddr { dst, slot });
                match op {
                    Binop::Plus => {
                        func.emit(Opcode::F32x4Add {
                            dst,
                            a: lhs,
                            b: rhs,
                        });
                    }
                    Binop::Minus => {
                        func.emit(Opcode::F32x4Sub {
                            dst,
                            a: lhs,
                            b: rhs,
                        });
                    }
                    Binop::Mult => {
                        func.emit(Opcode::F32x4Mul {
                            dst,
                            a: lhs,
                            b: rhs,
                        });
                    }
                    Binop::Div => {
                        func.emit(Opcode::F32x4Div {
                            dst,
                            a: lhs,
                            b: rhs,
                        });
                    }
                    _ => panic!("unsupported f32x4 binop: {:?}", op),
                }
                return dst;
            }
        }

        let lhs = self.translate_expr(lhs_id, func);
        let rhs = self.translate_expr(rhs_id, func);
        let dst = self.alloc_reg();

        let ty = self.expr_type(lhs_id);

        match op {
            Binop::Plus => match &*ty {
                Type::Int32 | Type::UInt32 | Type::Int8 | Type::UInt8 => {
                    func.emit(Opcode::IAdd {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
                Type::Float32 => {
                    func.emit(Opcode::FAdd {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
                Type::Float64 => {
                    func.emit(Opcode::DAdd {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
                _ => {
                    func.emit(Opcode::IAdd {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
            },

            Binop::Minus => match &*ty {
                Type::Int32 | Type::UInt32 | Type::Int8 | Type::UInt8 => {
                    func.emit(Opcode::ISub {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
                Type::Float32 => {
                    func.emit(Opcode::FSub {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
                Type::Float64 => {
                    func.emit(Opcode::DSub {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
                _ => {
                    func.emit(Opcode::ISub {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
            },

            Binop::Mult => match &*ty {
                Type::Int32 | Type::UInt32 | Type::Int8 | Type::UInt8 => {
                    func.emit(Opcode::IMul {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
                Type::Float32 => {
                    func.emit(Opcode::FMul {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
                Type::Float64 => {
                    func.emit(Opcode::DMul {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
                _ => {
                    func.emit(Opcode::IMul {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
            },

            Binop::Div => match &*ty {
                Type::Int32 | Type::Int8 => {
                    self.emit_divisor_check(expr, rhs_id, rhs, func);
                    func.emit(Opcode::IDiv {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
                Type::UInt32 | Type::UInt8 => {
                    self.emit_divisor_check(expr, rhs_id, rhs, func);
                    func.emit(Opcode::UDiv {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
                Type::Float32 => {
                    func.emit(Opcode::FDiv {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
                Type::Float64 => {
                    func.emit(Opcode::DDiv {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
                _ => {
                    self.emit_divisor_check(expr, rhs_id, rhs, func);
                    func.emit(Opcode::IDiv {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
            },

            // Float `%` is lowered to a call to the stdlib's `__mod` before
            // codegen, so only integer operands reach here.
            Binop::Mod => match &*ty {
                Type::Float32 | Type::Float64 | Type::Float32x4 => {
                    unreachable!("type {:?} not supported for modulo", ty)
                }
                _ => {
                    self.emit_divisor_check(expr, rhs_id, rhs, func);
                    func.emit(Opcode::IRem {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
            },

            // Registers hold i32 values sign-extended and u32 values
            // zero-extended to 64 bits; and/or/xor preserve either form.
            Binop::BitAnd => {
                func.emit(Opcode::And {
                    dst,
                    a: lhs,
                    b: rhs,
                });
            }
            Binop::BitOr => {
                func.emit(Opcode::Or {
                    dst,
                    a: lhs,
                    b: rhs,
                });
            }
            Binop::BitXor => {
                func.emit(Opcode::Xor {
                    dst,
                    a: lhs,
                    b: rhs,
                });
            }

            Binop::Shl => {
                let b = self.shift_amount(rhs_id, rhs, func);
                func.emit(Opcode::Shl { dst, a: lhs, b });
                // The 64-bit shift carries into the high word; re-normalize.
                match &*ty {
                    Type::UInt32 => {
                        func.emit(Opcode::I64ToU32 { dst, src: dst });
                    }
                    _ => {
                        func.emit(Opcode::I64ToI32 { dst, src: dst });
                    }
                }
            }
            Binop::Shr => {
                let b = self.shift_amount(rhs_id, rhs, func);
                match &*ty {
                    Type::UInt32 => {
                        func.emit(Opcode::UShr { dst, a: lhs, b });
                    }
                    _ => {
                        func.emit(Opcode::Shr { dst, a: lhs, b });
                    }
                }
            }

            Binop::Equal => match &*ty {
                Type::Float32 => {
                    func.emit(Opcode::FEq {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
                Type::Float64 => {
                    func.emit(Opcode::DEq {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
                Type::Name(_, _) | Type::Tuple(_) | Type::Array(_, _) => {
                    let size = ty.size(self.decls) as u32;
                    func.emit(Opcode::MemEq {
                        dst,
                        a: lhs,
                        b: rhs,
                        size,
                    });
                }
                Type::Slice(elem) => {
                    let elem_size = elem.size(self.decls) as u32;
                    func.emit(Opcode::SliceEq {
                        dst,
                        a: lhs,
                        b: rhs,
                        elem_size,
                    });
                }
                _ => {
                    func.emit(Opcode::IEq {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
            },

            Binop::NotEqual => match &*ty {
                Type::Float32 => {
                    func.emit(Opcode::FNe {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
                Type::Name(_, _) | Type::Tuple(_) | Type::Array(_, _) => {
                    let size = ty.size(self.decls) as u32;
                    func.emit(Opcode::MemNe {
                        dst,
                        a: lhs,
                        b: rhs,
                        size,
                    });
                }
                Type::Slice(elem) => {
                    let elem_size = elem.size(self.decls) as u32;
                    func.emit(Opcode::SliceNe {
                        dst,
                        a: lhs,
                        b: rhs,
                        elem_size,
                    });
                }
                _ => {
                    func.emit(Opcode::INe {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
            },

            Binop::Less => match &*ty {
                Type::Float32 => {
                    func.emit(Opcode::FLt {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
                Type::Float64 => {
                    func.emit(Opcode::DLt {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
                Type::UInt32 | Type::UInt8 => {
                    func.emit(Opcode::ULt {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
                _ => {
                    func.emit(Opcode::ILt {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
            },

            Binop::Greater => match &*ty {
                Type::Float32 => {
                    // a > b ≡ b < a
                    func.emit(Opcode::FLt {
                        dst,
                        a: rhs,
                        b: lhs,
                    });
                }
                Type::Float64 => {
                    // a > b ≡ b < a
                    func.emit(Opcode::DLt {
                        dst,
                        a: rhs,
                        b: lhs,
                    });
                }
                Type::UInt32 | Type::UInt8 => {
                    // a > b ≡ b < a
                    func.emit(Opcode::ULt {
                        dst,
                        a: rhs,
                        b: lhs,
                    });
                }
                _ => {
                    // a > b ≡ b < a
                    func.emit(Opcode::ILt {
                        dst,
                        a: rhs,
                        b: lhs,
                    });
                }
            },

            Binop::Leq => match &*ty {
                Type::Float32 => {
                    func.emit(Opcode::FLe {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
                Type::Float64 => {
                    func.emit(Opcode::DLe {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
                _ => {
                    func.emit(Opcode::ILe {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
            },

            Binop::Geq => match &*ty {
                Type::Float32 => {
                    // a >= b ≡ b <= a
                    func.emit(Opcode::FLe {
                        dst,
                        a: rhs,
                        b: lhs,
                    });
                }
                Type::Float64 => {
                    // a >= b ≡ b <= a
                    func.emit(Opcode::DLe {
                        dst,
                        a: rhs,
                        b: lhs,
                    });
                }
                _ => {
                    // a >= b ≡ b <= a
                    func.emit(Opcode::ILe {
                        dst,
                        a: rhs,
                        b: lhs,
                    });
                }
            },

            // Only a speculatable right operand reaches here.
            Binop::And => {
                func.emit(Opcode::And {
                    dst,
                    a: lhs,
                    b: rhs,
                });
            }

            Binop::Or => {
                func.emit(Opcode::Or {
                    dst,
                    a: lhs,
                    b: rhs,
                });
            }

            Binop::Pow => match &*ty {
                Type::Float32 => {
                    func.emit(Opcode::FPow {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
                Type::Float64 => {
                    func.emit(Opcode::DPow {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
                _ => {
                    func.emit(Opcode::IPow {
                        dst,
                        a: lhs,
                        b: rhs,
                    });
                }
            },

            Binop::Assign => {
                // Handled above.
                unreachable!("Assign binop should be handled before translate_binop")
            }
        }

        // The integer arithmetic ops wrap to 32 bits and sign-extend; a u32
        // result must stay zero-extended in its register.
        if matches!(&*ty, Type::UInt32)
            && matches!(op, Binop::Plus | Binop::Minus | Binop::Mult | Binop::Pow)
        {
            func.emit(Opcode::I64ToU32 { dst, src: dst });
        }

        dst
    }

    /// Translate an assignment expression.
    fn translate_assign(&mut self, lhs_id: ExprID, rhs_id: ExprID, func: &mut VMFunction) -> Reg {
        // Check for captured variable assignment (double indirection).
        if let Expr::Id(name) = &self.decl.arena.exprs[lhs_id] {
            if self.captured_vars.contains(name) {
                let rhs = self.translate_expr(rhs_id, func);
                let ty = self.representation_type(lhs_id);
                let rhs = self.wrap_for_expected_slice(rhs, ty, rhs_id, func);
                let slot = *self.local_slots.get(name).unwrap();
                let slot_addr = self.alloc_reg();
                func.emit(Opcode::LocalAddr {
                    dst: slot_addr,
                    slot,
                });
                let captured_addr = self.alloc_reg();
                func.emit(Opcode::Load64 {
                    dst: captured_addr,
                    addr: slot_addr,
                });
                self.emit_store(&ty, captured_addr, rhs, func);
                return rhs;
            }
        }
        // Check for direct register-promoted scalar assignment (e.g., `x = expr`).
        if let Expr::Id(name) = &self.decl.arena.exprs[lhs_id] {
            if self.reg_promoted.contains(name) {
                let rhs = self.translate_expr(rhs_id, func);
                let reg = *self.variables.get(name).unwrap();
                if reg != rhs {
                    func.emit(Opcode::Move { dst: reg, src: rhs });
                }
                return rhs;
            }
        }
        // Slice store superinstruction: a[i] = rhs where a is a slice of 32-bit elements.
        if let Expr::ArrayIndex(arr_id, idx_id) = &self.decl.arena.exprs[lhs_id] {
            let arr_ty = self.expr_type(*arr_id);
            if let Type::Slice(elem_ty) = &*arr_ty {
                let elem_size = elem_ty.size(self.decls);
                if !self.is_ptr_type(elem_ty) && elem_size == 4 {
                    let rhs = self.translate_expr(rhs_id, func);
                    let slice = self.translate_expr(*arr_id, func);
                    let idx = self.translate_expr(*idx_id, func);
                    match self.index_check_site(lhs_id, arr_ty) {
                        Some(site) => func.emit(Opcode::SliceStore32Checked {
                            slice,
                            index: idx,
                            src: rhs,
                            site,
                        }),
                        None => func.emit(Opcode::SliceStore32 {
                            slice,
                            index: idx,
                            src: rhs,
                        }),
                    };
                    return rhs;
                }
            }
        }

        let ty = self.representation_type(lhs_id);
        let rhs = self.translate_expr(rhs_id, func);
        let rhs = self.wrap_for_expected_slice(rhs, ty, rhs_id, func);
        let lhs_addr = self.translate_lvalue(lhs_id, func);
        // Struct field assignment of Func type: only copy 8 bytes (func_idx).
        // The struct field stores only the func_idx, not the full 16-byte fat pointer.
        if matches!(&*ty, Type::Func(_, _)) {
            // Tuple elements hold the full fat pointer, so only struct fields
            // take this path.
            let struct_field = match &self.decl.arena.exprs[lhs_id] {
                Expr::Field(base, _) => matches!(&*self.expr_type(*base), Type::Name(_, _)),
                _ => false,
            };
            if struct_field {
                // rhs is a fat pointer address; load func_idx from it and store to struct field.
                let func_idx_reg = self.alloc_reg();
                func.emit(Opcode::Load64 {
                    dst: func_idx_reg,
                    addr: rhs,
                });
                func.emit(Opcode::Store64 {
                    addr: lhs_addr,
                    src: func_idx_reg,
                });
                return rhs;
            }
        }
        self.emit_store(&ty, lhs_addr, rhs, func);
        rhs
    }

    /// Translate an lvalue expression (returns address).
    fn translate_lvalue(&mut self, expr: ExprID, func: &mut VMFunction) -> Reg {
        match &self.decl.arena.exprs[expr] {
            Expr::Id(name) => {
                if let Some(&reg) = self.variables.get(name) {
                    if self.reg_promoted.contains(name) {
                        let ty = self
                            .variable_types
                            .get(name)
                            .copied()
                            .unwrap_or(self.expr_type(expr));
                        let slot = self.alloc_local(ty.size(self.decls) as u32);
                        let addr = self.alloc_reg();
                        func.emit(Opcode::LocalAddr { dst: addr, slot });
                        self.emit_store(&ty, addr, reg, func);
                        self.variables.insert(*name, addr);
                        self.local_slots.insert(*name, slot);
                        self.reg_promoted.remove(name);
                        addr
                    } else {
                        reg
                    }
                } else if let Some(&offset) = self.globals.get(name) {
                    // Global variable - return its address.
                    let dst = self.alloc_reg();
                    func.emit(Opcode::GlobalAddr { dst, offset });
                    dst
                } else {
                    let dst = self.alloc_reg();
                    func.emit(Opcode::LoadImm { dst, value: 0 });
                    dst
                }
            }

            Expr::Field(lhs_id, name) => {
                let lhs_addr = self.translate_lvalue(*lhs_id, func);
                let lhs_ty = self.expr_type(*lhs_id);

                if matches!(&*lhs_ty, Type::Float32x4) {
                    let s: &str = name;
                    let offset: i32 = match s {
                        "x" | "r" => 0,
                        "y" | "g" => 4,
                        "z" | "b" => 8,
                        "w" | "a" => 12,
                        _ => panic!("invalid f32x4 field: {}", name),
                    };
                    return self.emit_offset_addr(lhs_addr, offset, func);
                }

                if let Type::Name(struct_name, type_args) = &*lhs_ty {
                    let struct_decl = self.decls.find(*struct_name);
                    if let Decl::Struct(s) = &struct_decl[0] {
                        let inst: crate::Instance = s
                            .typevars
                            .iter()
                            .zip(type_args.iter())
                            .map(|(tv, ty)| (crate::types::mk_type(crate::Type::Var(*tv)), *ty))
                            .collect();
                        let offset = s.field_offset(name, self.decls, &inst);
                        return self.emit_offset_addr(lhs_addr, offset, func);
                    }
                } else if let Type::Tuple(elem_types) = &*lhs_ty {
                    let (_, offset) =
                        crate::types::tuple_field_offset(elem_types, name, self.decls);
                    return self.emit_offset_addr(lhs_addr, offset, func);
                }
                lhs_addr
            }

            Expr::ArrayIndex(arr_id, idx_id) => {
                let arr_addr = self.translate_lvalue(*arr_id, func);
                let idx = self.translate_expr(*idx_id, func);
                let arr_ty = self.representation_type(*arr_id);
                let check = self.index_check_site(expr, arr_ty);

                // f32x4 lane store: the lane address is base + idx * 4.
                // The lane index is in 0..4: the safety checker proves it.
                if matches!(&*arr_ty, Type::Float32x4) {
                    if let Some(site) = check {
                        self.emit_check_index_op(arr_ty, arr_addr, idx, site, func);
                    }
                    let size_reg = self.alloc_reg();
                    func.emit(Opcode::LoadImm {
                        dst: size_reg,
                        value: 4,
                    });
                    let offset = self.alloc_reg();
                    func.emit(Opcode::PtrMul {
                        dst: offset,
                        a: idx,
                        b: size_reg,
                    });
                    let dst = self.alloc_reg();
                    func.emit(Opcode::PtrAdd {
                        dst,
                        a: arr_addr,
                        b: offset,
                    });
                    return dst;
                }

                let (elem_ty, is_slice) = match &*arr_ty {
                    Type::Array(elem_ty, _) => (*elem_ty, false),
                    Type::Slice(elem_ty) => (*elem_ty, true),
                    _ => return arr_addr,
                };
                let elem_size = elem_ty.size(self.decls);
                if let Some(dst) = self.emit_checked_element_addr(arr_ty, arr_addr, idx, elem_size, check, func) {
                    return dst;
                }

                // For slices, load the data pointer from the fat pointer.
                let base = if is_slice {
                    let data_ptr = self.alloc_reg();
                    func.emit(Opcode::Load64 {
                        dst: data_ptr,
                        addr: arr_addr,
                    });
                    data_ptr
                } else {
                    arr_addr
                };

                let offset_reg = self.alloc_reg();

                // offset = idx * elem_size
                let size_reg = self.alloc_reg();
                func.emit(Opcode::LoadImm {
                    dst: size_reg,
                    value: elem_size as i64,
                });
                func.emit(Opcode::PtrMul {
                    dst: offset_reg,
                    a: idx,
                    b: size_reg,
                });

                // result = base + offset
                let dst = self.alloc_reg();
                func.emit(Opcode::PtrAdd {
                    dst,
                    a: base,
                    b: offset_reg,
                });
                dst
            }

            _ => {
                // For other expressions, translate and return result.
                self.translate_expr(expr, func)
            }
        }
    }

    /// Translate a unary operation.
    fn translate_unop(&mut self, op: Unop, arg_id: ExprID, func: &mut VMFunction) -> Reg {
        let arg = self.translate_expr(arg_id, func);
        let ty = self.expr_type(arg_id);

        // f32x4 negation: ptr-represented
        if op == Unop::Neg && matches!(&*ty, Type::Float32x4) {
            let slot = self.alloc_local(16);
            let dst = self.alloc_reg();
            func.emit(Opcode::LocalAddr { dst, slot });
            func.emit(Opcode::F32x4Neg { dst, src: arg });
            return dst;
        }

        let dst = self.alloc_reg();

        match op {
            Unop::Neg => match &*ty {
                Type::Float32 => {
                    func.emit(Opcode::FNeg { dst, src: arg });
                }
                Type::Float64 => {
                    func.emit(Opcode::DNeg { dst, src: arg });
                }
                _ => {
                    func.emit(Opcode::INeg { dst, src: arg });
                    if matches!(&*ty, Type::UInt32) {
                        // INeg sign-extends; keep the u32 zero-extended.
                        func.emit(Opcode::I64ToU32 { dst, src: dst });
                    }
                }
            },
            Unop::Not => {
                func.emit(Opcode::Not { dst, src: arg });
                // Mask to 1 bit for boolean.
                let one = self.alloc_reg();
                func.emit(Opcode::LoadImm { dst: one, value: 1 });
                func.emit(Opcode::And {
                    dst,
                    a: dst,
                    b: one,
                });
            }
            Unop::BitNot => {
                func.emit(Opcode::Not { dst, src: arg });
                if matches!(&*ty, Type::UInt32) {
                    // Keep the u32 zero-extended in its register.
                    func.emit(Opcode::I64ToU32 { dst, src: dst });
                } else if matches!(&*ty, Type::UInt8) {
                    // Keep the u8 zero-extended in its register.
                    let mask = self.alloc_reg();
                    func.emit(Opcode::LoadImm {
                        dst: mask,
                        value: 0xFF,
                    });
                    func.emit(Opcode::And {
                        dst,
                        a: dst,
                        b: mask,
                    });
                }
            }
        }

        dst
    }

    /// Shift amounts are taken modulo 32 on every backend. The VM shifts
    /// 64-bit registers, so mask the amount unless it's a literal in range.
    fn shift_amount(&mut self, rhs_id: ExprID, rhs: Reg, func: &mut VMFunction) -> Reg {
        if let Expr::Int(n, _) = &self.decl.arena.exprs[rhs_id] {
            if (0..32).contains(n) {
                return rhs;
            }
        }
        let mask = self.alloc_reg();
        func.emit(Opcode::LoadImm {
            dst: mask,
            value: 31,
        });
        let amount = self.alloc_reg();
        func.emit(Opcode::And {
            dst: amount,
            a: rhs,
            b: mask,
        });
        amount
    }

    /// Translate a function call.
    fn translate_call(
        &mut self,
        fn_id: ExprID,
        arg_ids: &[ExprID],
        call_expr: ExprID,
        func: &mut VMFunction,
    ) -> Reg {
        if self.holds_fat_pointer(fn_id) {
            return self.translate_closure_call(fn_id, arg_ids, call_expr, func);
        }

        // Special handling for built-in functions.
        if let Expr::Id(name) = &self.decl.arena.exprs[fn_id] {
            if **name == "print" {
                // Print the first argument.
                if let Some(&arg_id) = arg_ids.first() {
                    let arg = self.translate_expr(arg_id, func);
                    let ty = self.expr_type(arg_id);
                    match &*ty {
                        Type::Float32 => {
                            func.emit(Opcode::PrintF32 { src: arg });
                        }
                        _ => {
                            func.emit(Opcode::PrintI32 { src: arg });
                        }
                    }
                }
                let dst = self.alloc_reg();
                func.emit(Opcode::LoadImm { dst, value: 0 });
                return dst;
            }

            if **name == "assert" {
                if let Some(&arg_id) = arg_ids.first() {
                    let arg = self.translate_expr(arg_id, func);
                    func.emit(Opcode::Assert { src: arg });
                }
                let dst = self.alloc_reg();
                func.emit(Opcode::LoadImm { dst, value: 0 });
                return dst;
            }

            if **name == "putc" {
                if let Some(&arg_id) = arg_ids.first() {
                    let arg = self.translate_expr(arg_id, func);
                    func.emit(Opcode::Putc { src: arg });
                }
                let dst = self.alloc_reg();
                func.emit(Opcode::LoadImm { dst, value: 0 });
                return dst;
            }

            // f32x4 constructor: f32x4(x, y, z, w) → allocate 16-byte slot, store 4 f32s
            if **name == "f32x4" && arg_ids.len() == 4 {
                let x = self.translate_expr(arg_ids[0], func);
                let y = self.translate_expr(arg_ids[1], func);
                let z = self.translate_expr(arg_ids[2], func);
                let w = self.translate_expr(arg_ids[3], func);
                let slot = self.alloc_local(16);
                let dst = self.alloc_reg();
                func.emit(Opcode::LocalAddr { dst, slot });
                func.emit(Opcode::Store32Off {
                    base: dst,
                    offset: 0,
                    src: x,
                });
                func.emit(Opcode::Store32Off {
                    base: dst,
                    offset: 4,
                    src: y,
                });
                func.emit(Opcode::Store32Off {
                    base: dst,
                    offset: 8,
                    src: z,
                });
                func.emit(Opcode::Store32Off {
                    base: dst,
                    offset: 12,
                    src: w,
                });
                return dst;
            }

            // f32x4_splat: broadcast one f32 to all 4 lanes
            if **name == "f32x4_splat" && arg_ids.len() == 1 {
                let x = self.translate_expr(arg_ids[0], func);
                let slot = self.alloc_local(16);
                let dst = self.alloc_reg();
                func.emit(Opcode::LocalAddr { dst, slot });
                func.emit(Opcode::Store32Off {
                    base: dst,
                    offset: 0,
                    src: x,
                });
                func.emit(Opcode::Store32Off {
                    base: dst,
                    offset: 4,
                    src: x,
                });
                func.emit(Opcode::Store32Off {
                    base: dst,
                    offset: 8,
                    src: x,
                });
                func.emit(Opcode::Store32Off {
                    base: dst,
                    offset: 12,
                    src: x,
                });
                return dst;
            }

            // Unary math builtins (f32 and f64).
            let unary_math_f32: &[(&str, fn(Reg, Reg) -> Opcode)] = &[
                ("sin$f32", |dst, src| Opcode::SinF32 { dst, src }),
                ("cos$f32", |dst, src| Opcode::CosF32 { dst, src }),
                ("tan$f32", |dst, src| Opcode::TanF32 { dst, src }),
                ("asin$f32", |dst, src| Opcode::AsinF32 { dst, src }),
                ("acos$f32", |dst, src| Opcode::AcosF32 { dst, src }),
                ("atan$f32", |dst, src| Opcode::AtanF32 { dst, src }),
                ("sinh$f32", |dst, src| Opcode::SinhF32 { dst, src }),
                ("cosh$f32", |dst, src| Opcode::CoshF32 { dst, src }),
                ("tanh$f32", |dst, src| Opcode::TanhF32 { dst, src }),
                ("asinh$f32", |dst, src| Opcode::AsinhF32 { dst, src }),
                ("acosh$f32", |dst, src| Opcode::AcoshF32 { dst, src }),
                ("atanh$f32", |dst, src| Opcode::AtanhF32 { dst, src }),
                ("ln$f32", |dst, src| Opcode::LnF32 { dst, src }),
                ("exp$f32", |dst, src| Opcode::ExpF32 { dst, src }),
                ("exp2$f32", |dst, src| Opcode::Exp2F32 { dst, src }),
                ("log10$f32", |dst, src| Opcode::Log10F32 { dst, src }),
                ("log2$f32", |dst, src| Opcode::Log2F32 { dst, src }),
                ("sqrt$f32", |dst, src| Opcode::SqrtF32 { dst, src }),
                ("abs$f32", |dst, src| Opcode::AbsF32 { dst, src }),
                ("floor$f32", |dst, src| Opcode::FloorF32 { dst, src }),
                ("ceil$f32", |dst, src| Opcode::CeilF32 { dst, src }),
                ("isinf$f32", |dst, src| Opcode::IsinfF32 { dst, src }),
                ("isnan$f32", |dst, src| Opcode::IsnanF32 { dst, src }),
            ];
            let unary_math_f64: &[(&str, fn(Reg, Reg) -> Opcode)] = &[
                ("sin$f64", |dst, src| Opcode::SinF64 { dst, src }),
                ("cos$f64", |dst, src| Opcode::CosF64 { dst, src }),
                ("tan$f64", |dst, src| Opcode::TanF64 { dst, src }),
                ("asin$f64", |dst, src| Opcode::AsinF64 { dst, src }),
                ("acos$f64", |dst, src| Opcode::AcosF64 { dst, src }),
                ("atan$f64", |dst, src| Opcode::AtanF64 { dst, src }),
                ("sinh$f64", |dst, src| Opcode::SinhF64 { dst, src }),
                ("cosh$f64", |dst, src| Opcode::CoshF64 { dst, src }),
                ("tanh$f64", |dst, src| Opcode::TanhF64 { dst, src }),
                ("asinh$f64", |dst, src| Opcode::AsinhF64 { dst, src }),
                ("acosh$f64", |dst, src| Opcode::AcoshF64 { dst, src }),
                ("atanh$f64", |dst, src| Opcode::AtanhF64 { dst, src }),
                ("ln$f64", |dst, src| Opcode::LnF64 { dst, src }),
                ("exp$f64", |dst, src| Opcode::ExpF64 { dst, src }),
                ("exp2$f64", |dst, src| Opcode::Exp2F64 { dst, src }),
                ("log10$f64", |dst, src| Opcode::Log10F64 { dst, src }),
                ("log2$f64", |dst, src| Opcode::Log2F64 { dst, src }),
                ("sqrt$f64", |dst, src| Opcode::SqrtF64 { dst, src }),
                ("abs$f64", |dst, src| Opcode::AbsF64 { dst, src }),
                ("floor$f64", |dst, src| Opcode::FloorF64 { dst, src }),
                ("ceil$f64", |dst, src| Opcode::CeilF64 { dst, src }),
                ("isinf$f64", |dst, src| Opcode::IsinfF64 { dst, src }),
                ("isnan$f64", |dst, src| Opcode::IsnanF64 { dst, src }),
            ];
            for (n, mk_op) in unary_math_f32.iter().chain(unary_math_f64.iter()) {
                if **name == *n {
                    let src = self.translate_expr(arg_ids[0], func);
                    let dst = self.alloc_reg();
                    func.emit(mk_op(dst, src));
                    return dst;
                }
            }

            // Binary math builtins (f32 and f64).
            let binary_math: &[(&str, fn(Reg, Reg, Reg) -> Opcode)] = &[
                ("pow$f32$f32", |dst, a, b| Opcode::PowF32 { dst, a, b }),
                ("pow$f64$f64", |dst, a, b| Opcode::PowF64 { dst, a, b }),
                ("atan2$f32$f32", |dst, a, b| Opcode::Atan2F32 { dst, a, b }),
                ("atan2$f64$f64", |dst, a, b| Opcode::Atan2F64 { dst, a, b }),
                ("min$f32$f32", |dst, a, b| Opcode::MinF32 { dst, a, b }),
                ("min$f64$f64", |dst, a, b| Opcode::MinF64 { dst, a, b }),
                ("max$f32$f32", |dst, a, b| Opcode::MaxF32 { dst, a, b }),
                ("max$f64$f64", |dst, a, b| Opcode::MaxF64 { dst, a, b }),
            ];
            for (n, mk_op) in binary_math {
                if **name == *n {
                    let a = self.translate_expr(arg_ids[0], func);
                    let b = self.translate_expr(arg_ids[1], func);
                    let dst = self.alloc_reg();
                    func.emit(mk_op(dst, a, b));
                    return dst;
                }
            }

            // Check for extern function calls — emit CallExtern instead of Call.
            if let Expr::Id(callee_name) = &self.decl.arena.exprs[fn_id] {
                let callee_decls = self.decls.find(*callee_name);
                if let Some(Decl::Func(f)) = callee_decls.first() {
                    if f.is_extern {
                        let globals_offset = *self
                            .globals
                            .get(callee_name)
                            .expect("extern function not in globals");

                        // Build the C-level parameter types (slices expand to ptr + i32).
                        let mut c_param_types: Vec<crate::vm::ExternType> = Vec::new();
                        for p in &f.params {
                            c_param_types.extend(type_to_extern_types(p.ty.unwrap()));
                        }
                        // Aggregate results (tuples, structs, arrays) come back
                        // through a trailing output pointer and the C function
                        // returns void.
                        let output_slot = if f.ret.extern_returns_via_pointer() {
                            c_param_types.push(crate::vm::ExternType::Ptr);
                            Some(self.alloc_local(f.ret.size(self.decls) as u32))
                        } else {
                            None
                        };
                        // libffi marshalling has a fixed argument budget that
                        // includes the context pointer. Catch it here rather
                        // than panicking on the first call at runtime.
                        assert!(
                            c_param_types.len() + 1 <= crate::vm::MAX_EXTERN_ARGS,
                            "extern function {} has too many C-level arguments ({} including context; max {})",
                            f.name,
                            c_param_types.len() + 1,
                            crate::vm::MAX_EXTERN_ARGS
                        );
                        let ret_type = if output_slot.is_some() {
                            crate::vm::ExternType::Void
                        } else {
                            type_to_extern_types(f.ret)[0]
                        };
                        self.extern_funcs.push(crate::vm::ExternFuncInfo {
                            globals_offset,
                            param_types: c_param_types.clone(),
                            ret_type,
                        });

                        // Translate arguments, wrapping arrays as slices where needed.
                        let mut arg_values = Vec::new();
                        for (i, arg_id) in arg_ids.iter().enumerate() {
                            let param_ty = f.params[i].ty.unwrap();
                            let arg_reg = if matches!(&*param_ty, Type::Reference(_)) {
                                self.translate_lvalue(*arg_id, func)
                            } else {
                                self.translate_expr(*arg_id, func)
                            };
                            if matches!(&*param_ty, Type::Slice(_)) {
                                // Coerce array → slice if needed.
                                let wrapped = self.wrap_as_slice(
                                    arg_reg,
                                    self.representation_type(*arg_id),
                                    func,
                                );
                                arg_values.push(wrapped);
                            } else {
                                arg_values.push(arg_reg);
                            }
                        }

                        // Stage arguments into consecutive registers.
                        // Slices expand: load data_ptr and len from the fat pointer.
                        let args_start = self.next_reg;
                        let mut c_arg_count: u8 = 0;
                        for (i, param) in f.params.iter().enumerate() {
                            let arg_reg = arg_values[i];
                            let param_ty = param.ty.unwrap();
                            if matches!(&*param_ty, Type::Slice(_)) {
                                // arg_reg points to fat pointer {data_ptr: i64, len: i32}.
                                let ptr_reg = self.alloc_reg();
                                func.emit(Opcode::Load64 {
                                    dst: ptr_reg,
                                    addr: arg_reg,
                                });
                                let len_reg = self.alloc_reg();
                                func.emit(Opcode::Load32Off {
                                    dst: len_reg,
                                    base: arg_reg,
                                    offset: 8,
                                });
                                c_arg_count += 2;
                            } else {
                                let target = self.alloc_reg();
                                if arg_reg != target {
                                    func.emit(Opcode::Move {
                                        dst: target,
                                        src: arg_reg,
                                    });
                                }
                                c_arg_count += 1;
                            }
                        }
                        if let Some(slot) = output_slot {
                            let addr_reg = self.alloc_reg();
                            func.emit(Opcode::LocalAddr {
                                dst: addr_reg,
                                slot,
                            });
                            c_arg_count += 1;
                        }

                        func.emit(Opcode::CallExtern {
                            args_start,
                            arg_count: c_arg_count,
                            globals_offset,
                        });

                        // An aggregate result lives in the output slot; hand
                        // back its address like a regular sret call does.
                        if let Some(slot) = output_slot {
                            let addr_reg = self.alloc_reg();
                            func.emit(Opcode::LocalAddr {
                                dst: addr_reg,
                                slot,
                            });
                            return addr_reg;
                        }

                        let result_reg = self.alloc_reg();
                        func.emit(Opcode::Move {
                            dst: result_reg,
                            src: 0,
                        });
                        return result_reg;
                    }
                }
            }

            // Try to inline small leaf functions. This avoids Call overhead
            // for trivial functions like `cmp(lhs, rhs) { lhs - rhs }`.
            if let Expr::Id(callee_name) = &self.decl.arena.exprs[fn_id] {
                let callee_decls = self.decls.find(*callee_name);
                for d in callee_decls {
                    if let Decl::Func(callee) = d {
                        if let Some(result) = self.try_inline(callee, arg_ids, func) {
                            return result;
                        }
                    }
                }
            }

            // Get the return type of the call expression.
            let ret_ty = self.expr_type(call_expr);
            let returns_ptr = returns_via_pointer(ret_ty);

            // If returning a pointer type, allocate local storage for the result.
            let output_slot = if returns_ptr {
                let size = ret_ty.size(self.decls);
                Some(self.alloc_local(size as u32))
            } else {
                None
            };

            // Get the callee's declared parameter types to detect slice params.
            // We use the declaration (not the solved call-site type) because
            // the solver may retain Array types where the callee expects Slice.
            let param_types: Vec<TypeID> =
                if let Expr::Id(callee_name) = &self.decl.arena.exprs[fn_id] {
                    let callee_decls = self.decls.find(*callee_name);
                    if let Some(Decl::Func(f)) = callee_decls.first() {
                        f.param_types()
                    } else {
                        vec![]
                    }
                } else {
                    self.closure_param_types(fn_id)
                };

            // First, translate all arguments to get their values.
            // We need to do this before allocating the consecutive arg registers
            // because translation may allocate temporary registers.
            let mut arg_values = Vec::new();
            for (i, arg_id) in arg_ids.iter().enumerate() {
                let param_ty = param_types.get(i).copied();
                let arg_reg = if param_ty.is_some_and(|ty| matches!(&*ty, Type::Reference(_))) {
                    self.translate_lvalue(*arg_id, func)
                } else {
                    self.translate_expr(*arg_id, func)
                };
                // If the callee expects a slice, wrap sized arrays in a fat pointer.
                if param_ty.is_some_and(|ty| matches!(&*ty, Type::Slice(_))) {
                    let wrapped =
                        self.wrap_as_slice(arg_reg, self.representation_type(*arg_id), func);
                    arg_values.push(wrapped);
                    continue;
                }
                arg_values.push(arg_reg);
            }

            // Now allocate consecutive registers for the call arguments.
            let args_start = self.next_reg;

            if let Some(slot) = output_slot {
                // Allocate register for output pointer.
                let addr_reg = self.alloc_reg();
                func.emit(Opcode::LocalAddr {
                    dst: addr_reg,
                    slot,
                });
            }

            // Move argument values to consecutive registers starting at args_start
            // (or args_start + 1 if we have an output pointer).
            let first_arg_reg = if output_slot.is_some() {
                args_start + 1
            } else {
                args_start
            };

            for (i, &arg_reg) in arg_values.iter().enumerate() {
                let target_reg = first_arg_reg + i as Reg;
                // Allocate the target register (to keep next_reg in sync).
                let _ = self.alloc_reg();
                if arg_reg != target_reg {
                    func.emit(Opcode::Move {
                        dst: target_reg,
                        src: arg_reg,
                    });
                }
            }

            // Add function to pending list.
            self.pending_functions.push(*name);

            // Calculate arg count (including output pointer if present).
            let arg_count =
                crate::compiler::encoded_arg_count(arg_ids.len(), output_slot.is_some());

            // Emit the call with a placeholder function index.
            // Record the instruction index for later patching.
            let instr_idx = func.emit(Opcode::Call {
                func: 0, // Placeholder - needs relocation.
                args_start,
                arg_count,
            });

            // Record this call for patching.
            self.calls_to_patch.push(CallToPatch {
                instr_idx,
                callee: *name,
            });

            // If returning pointer type, return the address of the output storage.
            if let Some(slot) = output_slot {
                let addr_reg = self.alloc_reg();
                func.emit(Opcode::LocalAddr {
                    dst: addr_reg,
                    slot,
                });
                return addr_reg;
            }

            // Result is in register 0. Move it to a fresh register so it doesn't
            // get clobbered by subsequent operations that might use register 0.
            let result_reg = self.alloc_reg();
            func.emit(Opcode::Move {
                dst: result_reg,
                src: 0,
            });
            result_reg
        } else {
            // Indirect call via expression (e.g. lambda literal in call position).
            // The expression evaluates to a fat pointer {func_idx, closure_ptr}.
            self.translate_closure_call(fn_id, arg_ids, call_expr, func)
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

    /// Translate a call through a fat pointer {func_idx, closure_ptr}. Mirrors
    /// the direct-call ABI: an sret output pointer is passed as the first
    /// argument, `Reference` params are passed by address, and sized arrays are
    /// wrapped as slices where the callee expects one.
    fn translate_closure_call(
        &mut self,
        fn_id: ExprID,
        arg_ids: &[ExprID],
        call_expr: ExprID,
        func: &mut VMFunction,
    ) -> Reg {
        let fat_ptr_reg = self.translate_expr(fn_id, func);

        let param_types = self.closure_param_types(fn_id);

        let ret_ty = self.expr_type(call_expr);
        let output_slot = if returns_via_pointer(ret_ty) {
            let size = ret_ty.size(self.decls);
            Some(self.alloc_local(size as u32))
        } else {
            None
        };

        let mut arg_values = Vec::new();
        for (i, arg_id) in arg_ids.iter().enumerate() {
            let param_ty = param_types.get(i).copied();
            let arg_reg = if param_ty.is_some_and(|ty| matches!(&*ty, Type::Reference(_))) {
                self.translate_lvalue(*arg_id, func)
            } else {
                self.translate_expr(*arg_id, func)
            };
            if param_ty.is_some_and(|ty| matches!(&*ty, Type::Slice(_))) {
                let wrapped = self.wrap_as_slice(arg_reg, self.representation_type(*arg_id), func);
                arg_values.push(wrapped);
                continue;
            }
            arg_values.push(arg_reg);
        }

        let args_start = self.next_reg;

        if let Some(slot) = output_slot {
            let addr_reg = self.alloc_reg();
            func.emit(Opcode::LocalAddr {
                dst: addr_reg,
                slot,
            });
        }

        let first_arg_reg = if output_slot.is_some() {
            args_start + 1
        } else {
            args_start
        };

        for (i, &arg_reg) in arg_values.iter().enumerate() {
            let target = first_arg_reg + i as Reg;
            let _ = self.alloc_reg();
            if arg_reg != target {
                func.emit(Opcode::Move {
                    dst: target,
                    src: arg_reg,
                });
            }
        }

        func.emit(Opcode::CallClosure {
            fat_ptr: fat_ptr_reg,
            args_start,
            arg_count: crate::compiler::encoded_arg_count(arg_ids.len(), output_slot.is_some()),
        });

        // sret callees return void; the result is the address of the output
        // storage we passed in.
        if let Some(slot) = output_slot {
            let addr_reg = self.alloc_reg();
            func.emit(Opcode::LocalAddr {
                dst: addr_reg,
                slot,
            });
            return addr_reg;
        }

        let result_reg = self.alloc_reg();
        func.emit(Opcode::Move {
            dst: result_reg,
            src: 0,
        });
        result_reg
    }

    /// Translate an if expression.
    fn translate_if(
        &mut self,
        cond_id: ExprID,
        then_id: ExprID,
        else_id: Option<ExprID>,
        func: &mut VMFunction,
    ) -> Reg {
        let cond = self.translate_expr(cond_id, func);
        let result_reg = self.alloc_reg();

        // Jump to else branch if condition is false.
        let jump_to_else = func.emit(Opcode::JumpIfZero { cond, offset: 0 });

        // Save has_returned before branches — a return inside one branch
        // should not suppress the epilogue for the other branch.
        let saved_has_returned = self.has_returned;

        // Then branch.
        let then_result = self.translate_expr(then_id, func);
        func.emit(Opcode::Move {
            dst: result_reg,
            src: then_result,
        });
        let then_returned = self.has_returned;

        if let Some(else_expr_id) = else_id {
            // Jump over else branch.
            let jump_to_end = func.emit(Opcode::Jump { offset: 0 });

            // Patch jump to else (which is now here, after the then branch's jump to end).
            func.patch_jump(jump_to_else);

            // Else branch.
            self.has_returned = saved_has_returned;
            let else_result = self.translate_expr(else_expr_id, func);
            func.emit(Opcode::Move {
                dst: result_reg,
                src: else_result,
            });
            let else_returned = self.has_returned;

            // Patch jump to end.
            func.patch_jump(jump_to_end);

            // Only mark as returned if BOTH branches returned.
            self.has_returned = then_returned && else_returned;
        } else {
            // No else branch — patch jump to here directly.
            func.patch_jump(jump_to_else);
            // Single-branch if can never guarantee a return.
            self.has_returned = saved_has_returned;
        }

        result_reg
    }

    /// Translate a while loop.
    fn translate_while(&mut self, cond_id: ExprID, body_id: ExprID, func: &mut VMFunction) -> Reg {
        let loop_start = func.code.len();

        // continue → loop_start (re-check condition), break patches collected below.
        self.loop_stack.push(LoopContext {
            continue_target: loop_start,
            continue_patches: Vec::new(),
            break_patches: Vec::new(),
        });

        // Evaluate condition.
        let cond = self.translate_expr(cond_id, func);

        // Jump to end if condition is false.
        let jump_to_end = func.emit(Opcode::JumpIfZero { cond, offset: 0 });

        // Execute body.
        self.translate_expr(body_id, func);

        // Jump back to loop start.
        let loop_end = func.code.len();
        func.emit(Opcode::Jump {
            offset: (loop_start as i32) - (loop_end as i32) - 1,
        });

        // Patch jump to end and all break jumps.
        func.patch_jump(jump_to_end);
        let ctx = self.loop_stack.pop().unwrap();
        for bp in ctx.break_patches {
            func.patch_jump(bp);
        }

        // While loops return 0.
        let result = self.alloc_reg();
        func.emit(Opcode::LoadImm {
            dst: result,
            value: 0,
        });
        result
    }

    /// Translate a for loop.
    fn translate_for(
        &mut self,
        var: Name,
        start_id: ExprID,
        end_id: ExprID,
        body_id: ExprID,
        func: &mut VMFunction,
    ) -> Reg {
        // Initialize loop variable. Both bounds are outside its scope, so
        // they still see any outer binding of the same name.
        let start = self.translate_expr(start_id, func);
        let end = self.translate_expr(end_id, func);

        let loop_var = self.alloc_reg();
        func.emit(Opcode::Move {
            dst: loop_var,
            src: start,
        });

        // The counter is a scalar bound to `var` for the duration of the loop.
        // Shadowing an outer binding has to forget the outer binding's
        // name-keyed state — otherwise reads of the name go to its slot
        // instead of the counter — and the snapshot brings that state back at
        // loop exit, where the loop variable is out of scope again.
        let saved = self.save_bindings();
        let int_ty = mk_type(Type::Int32);
        let counter_slot = if self.lambda_referenced.contains(&var) {
            // A lambda shares the counter by address, so it needs storage of
            // its own, allocated up front the way `let` and `var` do it.
            // Leaving it register-promoted and letting `get_var_address` spill
            // it lazily would put the store at the capture site, which can sit
            // on a conditionally-executed path — iterations that don't reach
            // it would then read an unwritten slot.
            self.alloc_scalar_slot(var, int_ty, func);
            self.local_slots.get(&var).copied()
        } else {
            self.shadow_outer_binding(&var);
            self.variables.insert(var, loop_var);
            self.variable_types.insert(var, int_ty);
            self.reg_promoted.insert(var);
            None
        };

        let loop_start = func.code.len();

        // Check if loop_var < end.
        let cond = self.alloc_reg();
        func.emit(Opcode::ILt {
            dst: cond,
            a: loop_var,
            b: end,
        });

        // Jump to end if condition is false.
        let jump_to_end = func.emit(Opcode::JumpIfZero { cond, offset: 0 });

        // Push loop stack: continue target will be set to the increment position.
        // Use 0 as placeholder; continue jumps will be collected as patches.
        self.loop_stack.push(LoopContext {
            continue_target: 0,
            continue_patches: Vec::new(),
            break_patches: Vec::new(),
        });

        // A counter that lives in a slot is refreshed from the register at
        // the top of every iteration. The loop variable is immutable, so
        // nothing ever writes back the other way.
        if let Some(slot) = counter_slot {
            let addr = self.alloc_reg();
            func.emit(Opcode::LocalAddr { dst: addr, slot });
            self.emit_store(&int_ty, addr, loop_var, func);
        }

        // Execute body.
        self.translate_expr(body_id, func);
        self.restore_bindings(saved);

        // Increment position — this is where continue jumps to.
        let increment_pos = func.code.len();

        // Increment loop variable.
        func.emit(Opcode::IAddImm {
            dst: loop_var,
            src: loop_var,
            imm: 1,
        });

        // Jump back to loop start.
        let loop_end = func.code.len();
        func.emit(Opcode::Jump {
            offset: (loop_start as i32) - (loop_end as i32) - 1,
        });

        // Patch jump to end, break jumps, and continue jumps.
        func.patch_jump(jump_to_end);
        let ctx = self.loop_stack.pop().unwrap();
        for bp in ctx.break_patches {
            func.patch_jump(bp);
        }
        // Patch continue jumps to point to the increment position.
        for cp in ctx.continue_patches {
            let jump_offset = (increment_pos as i32) - (cp as i32) - 1;
            if let Opcode::Jump { offset } = &mut func.code[cp] {
                *offset = jump_offset;
            }
        }

        // For loops return 0.
        let result = self.alloc_reg();
        func.emit(Opcode::LoadImm {
            dst: result,
            value: 0,
        });
        result
    }

    /// Translate a field access.
    fn translate_field(&mut self, lhs_id: ExprID, name: Name, func: &mut VMFunction) -> Reg {
        let lhs_ty = self.expr_type(lhs_id);

        // Handle array.len / slice.len.
        if *name == "len" {
            match &*lhs_ty {
                Type::Slice(_) => {
                    // Slice: load length from fat pointer at offset 8.
                    let lhs = self.translate_expr(lhs_id, func);
                    let dst = self.alloc_reg();
                    func.emit(Opcode::Load32Off {
                        dst,
                        base: lhs,
                        offset: 8,
                    });
                    return dst;
                }
                Type::Array(_, len) => {
                    let dst = self.alloc_reg();
                    func.emit(Opcode::LoadImm {
                        dst,
                        value: len.known() as i64,
                    });
                    return dst;
                }
                _ => {}
            }
        }

        // f32x4 swizzle fields: x/r=0, y/g=1, z/b=2, w/a=3
        if matches!(&*lhs_ty, Type::Float32x4) {
            let s: &str = &name;
            let lane: i32 = match s {
                "x" | "r" => 0,
                "y" | "g" => 1,
                "z" | "b" => 2,
                "w" | "a" => 3,
                _ => panic!("invalid f32x4 field: {}", name),
            };
            let lhs = self.translate_expr(lhs_id, func);
            let dst = self.alloc_reg();
            func.emit(Opcode::Load32Off {
                dst,
                base: lhs,
                offset: lane * 4,
            });
            return dst;
        }

        let lhs = self.translate_expr(lhs_id, func);

        if let Type::Name(struct_name, type_args) = &*lhs_ty {
            let struct_decl = self.decls.find(*struct_name);
            if let Decl::Struct(s) = &struct_decl[0] {
                let inst: crate::Instance = s
                    .typevars
                    .iter()
                    .zip(type_args.iter())
                    .map(|(tv, ty)| (crate::types::mk_type(crate::Type::Var(*tv)), *ty))
                    .collect();
                let offset = s.field_offset(&name, self.decls, &inst);

                // Find field type and substitute type variables.
                let field = s.find_field(&name);
                if let Some(field) = field {
                    let field_ty = field.ty.subst(&inst);
                    // Func fields in structs are 8 bytes (func_idx only).
                    // Construct a 16-byte fat pointer locally for indirect calls.
                    if matches!(&*field_ty, Type::Func(_, _)) {
                        let func_idx_reg = self.alloc_reg();
                        self.emit_load_offset(
                            &mk_type(Type::Int32),
                            func_idx_reg,
                            lhs,
                            offset,
                            func,
                        );
                        // Actually load as 64-bit since func_idx is i64:
                        let func_idx_reg2 = self.alloc_reg();
                        func.emit(Opcode::Load64Off {
                            dst: func_idx_reg2,
                            base: lhs,
                            offset,
                        });
                        let fat_slot = self.alloc_local(16);
                        let fat_addr = self.alloc_reg();
                        func.emit(Opcode::LocalAddr {
                            dst: fat_addr,
                            slot: fat_slot,
                        });
                        func.emit(Opcode::Store64 {
                            addr: fat_addr,
                            src: func_idx_reg2,
                        });
                        let zero = self.alloc_reg();
                        func.emit(Opcode::LoadImm {
                            dst: zero,
                            value: 0,
                        });
                        func.emit(Opcode::Store64Off {
                            base: fat_addr,
                            offset: 8,
                            src: zero,
                        });
                        return fat_addr;
                    }
                    // Arrays and other pointer types are stored inline,
                    // so return the address of the field instead of loading.
                    if self.is_ptr_type(&field_ty) {
                        return self.emit_offset_addr(lhs, offset, func);
                    } else {
                        let dst = self.alloc_reg();
                        self.emit_load_offset(&field_ty, dst, lhs, offset, func);
                        return dst;
                    }
                }
            }
        } else if let Type::Tuple(elem_types) = &*lhs_ty {
            // Tuple field access: x.0, x.1, etc.
            let (index, offset) = crate::types::tuple_field_offset(elem_types, &name, self.decls);
            let elem_ty = &elem_types[index];
            if self.is_ptr_type(elem_ty) {
                return self.emit_offset_addr(lhs, offset, func);
            } else {
                let dst = self.alloc_reg();
                self.emit_load_offset(elem_ty, dst, lhs, offset, func);
                return dst;
            }
        }

        // Fallback - return lhs.
        lhs
    }

    /// Translate an array index.
    /// Translate the index expression `expr`, `arr_id[idx_id]`.
    fn translate_array_index(
        &mut self,
        expr: ExprID,
        arr_id: ExprID,
        idx_id: ExprID,
        func: &mut VMFunction,
    ) -> Reg {
        let arr = self.translate_expr(arr_id, func);
        let idx = self.translate_expr(idx_id, func);
        let arr_ty = self.representation_type(arr_id);
        let check = self.index_check_site(expr, arr_ty);

        // f32x4 element extraction: base[idx] where base is a ptr to 4 f32s
        if matches!(&*arr_ty, Type::Float32x4) {
            if let Some(site) = check {
                self.emit_check_index_op(arr_ty, arr, idx, site, func);
            }
            let size_reg = self.alloc_reg();
            func.emit(Opcode::LoadImm {
                dst: size_reg,
                value: 4,
            });
            let offset = self.alloc_reg();
            func.emit(Opcode::PtrMul {
                dst: offset,
                a: idx,
                b: size_reg,
            });
            let addr = self.alloc_reg();
            func.emit(Opcode::PtrAdd {
                dst: addr,
                a: arr,
                b: offset,
            });
            let dst = self.alloc_reg();
            func.emit(Opcode::Load32 { dst, addr });
            return dst;
        }

        let (elem_ty, is_slice) = match &*arr_ty {
            Type::Array(elem_ty, _) => (*elem_ty, false),
            Type::Slice(elem_ty) => (*elem_ty, true),
            _ => return arr, // Fallback
        };

        // Slice superinstruction: fuse data-pointer load, offset computation,
        // and element load/store into a single instruction.
        if is_slice {
            let elem_size = elem_ty.size(self.decls);
            if !self.is_ptr_type(&elem_ty) && elem_size == 4 {
                let dst = self.alloc_reg();
                match check {
                    Some(site) => func.emit(Opcode::SliceLoad32Checked {
                        dst,
                        slice: arr,
                        index: idx,
                        site,
                    }),
                    None => func.emit(Opcode::SliceLoad32 {
                        dst,
                        slice: arr,
                        index: idx,
                    }),
                };
                if matches!(&*elem_ty, Type::UInt32) {
                    // SliceLoad32 sign-extends; keep the u32 zero-extended.
                    func.emit(Opcode::I64ToU32 { dst, src: dst });
                }
                return dst;
            }
        }

        // General path: manual address computation.
        let elem_size = elem_ty.size(self.decls);
        let addr_reg = match self.emit_checked_element_addr(arr_ty, arr, idx, elem_size, check, func) {
            Some(addr) => addr,
            None => self.emit_element_addr(is_slice, arr, idx, elem_size, func),
        };

        if self.is_ptr_type(&elem_ty) {
            addr_reg
        } else {
            let dst = self.alloc_reg();
            self.emit_load(&elem_ty, dst, addr_reg, func);
            dst
        }
    }

    /// The address of element `idx` (of `elem_size` bytes) of the array or
    /// (if `is_slice`) slice `arr`, unchecked.
    fn emit_element_addr(&mut self, is_slice: bool, arr: Reg, idx: Reg, elem_size: i32, func: &mut VMFunction) -> Reg {
        let base = if is_slice {
            let data_ptr = self.alloc_reg();
            func.emit(Opcode::Load64 {
                dst: data_ptr,
                addr: arr,
            });
            data_ptr
        } else {
            arr
        };

        let size_reg = self.alloc_reg();
        func.emit(Opcode::LoadImm {
            dst: size_reg,
            value: elem_size as i64,
        });

        let offset_reg = self.alloc_reg();
        func.emit(Opcode::PtrMul {
            dst: offset_reg,
            a: idx,
            b: size_reg,
        });

        let addr_reg = self.alloc_reg();
        func.emit(Opcode::PtrAdd {
            dst: addr_reg,
            a: base,
            b: offset_reg,
        });
        addr_reg
    }

    /// Try to inline a callee function at the call site. Returns Some(result_reg)
    /// if inlining succeeded, None if the function is too complex to inline.
    ///
    /// Inlineable functions must:
    /// - Have a body that is a single expression (not a block)
    /// - Take only scalar (non-pointer) parameters
    /// - Return a scalar (non-pointer) type
    /// - Not be recursive
    ///
    /// The inlined body is translated using the callee's arena and types,
    /// with callee parameter names temporarily bound to argument registers.
    fn try_inline(
        &mut self,
        callee: &'a FuncDecl,
        arg_ids: &[ExprID],
        func: &mut VMFunction,
    ) -> Option<Reg> {
        let body = callee.body?;

        // Inlining would skip the `require` clauses it checks on entry.
        if !callee.checked_requires.is_empty() {
            return None;
        }

        // Only inline functions with matching parameter count.
        if callee.params.len() != arg_ids.len() {
            return None;
        }

        // Only inline if the return type is scalar (not a pointer/struct/tuple).
        if returns_via_pointer(callee.ret) {
            return None;
        }

        // Only inline scalar parameters (no slices, structs, arrays).
        for param in &callee.params {
            if let Some(ty) = param.ty {
                if ty.is_ptr() || matches!(&*ty, Type::Slice(_)) {
                    return None;
                }
            }
        }

        // Only inline simple expression bodies (no blocks, no control flow).
        if !is_inline_expr(body, &callee.arena) {
            return None;
        }

        // Evaluate arguments in the caller's context.
        let arg_regs: Vec<Reg> = arg_ids
            .iter()
            .map(|arg| self.translate_expr(*arg, func))
            .collect();

        // Temporarily bind callee parameters to argument registers.
        for (param, &reg) in callee.params.iter().zip(arg_regs.iter()) {
            self.variables.insert(param.name, reg);
            self.reg_promoted.insert(param.name);
        }

        // Save the caller's decl and switch to the callee's.
        let saved_decl = self.decl;
        self.decl = callee;

        // Translate the callee body in-place.
        let result = self.translate_expr(body, func);

        // Restore caller context.
        self.decl = saved_decl;
        for param in &callee.params {
            self.variables.remove(&param.name);
            self.reg_promoted.remove(&param.name);
        }

        Some(result)
    }

    /// Translate an array literal.
    fn translate_array_literal(
        &mut self,
        elements: &[ExprID],
        expr: ExprID,
        func: &mut VMFunction,
    ) -> Reg {
        let ty = self.expr_type(expr);
        let size = ty.size(self.decls);

        // Allocate local storage.
        let slot = self.alloc_local(size as u32);
        let addr_reg = self.alloc_reg();
        func.emit(Opcode::LocalAddr {
            dst: addr_reg,
            slot,
        });

        if let Type::Array(elem_ty, _) = &*ty {
            let elem_size = elem_ty.size(self.decls);

            // Store each element.
            for (i, &elem_id) in elements.iter().enumerate() {
                let elem_val = self.translate_expr(elem_id, func);
                let elem_val = self.wrap_for_expected_slice(elem_val, *elem_ty, elem_id, func);
                let offset = (i as i32) * elem_size;
                self.emit_store_offset(elem_ty, addr_reg, offset, elem_val, func);
            }
        }

        addr_reg
    }

    /// Translate a tuple literal.
    fn translate_tuple(&mut self, elements: &[ExprID], expr: ExprID, func: &mut VMFunction) -> Reg {
        let ty = self.expr_type(expr);
        let size = ty.size(self.decls);

        // Allocate local storage.
        let slot = self.alloc_local(size as u32);
        let addr_reg = self.alloc_reg();
        func.emit(Opcode::LocalAddr {
            dst: addr_reg,
            slot,
        });

        if let Type::Tuple(elem_types) = &*ty {
            let mut offset = 0;
            for (i, &elem_id) in elements.iter().enumerate() {
                let elem_val = self.translate_expr(elem_id, func);
                let elem_ty = &elem_types[i];
                self.emit_store_offset(elem_ty, addr_reg, offset, elem_val, func);
                offset += elem_ty.size(self.decls);
            }
        }

        addr_reg
    }

    /// Translate a type cast.
    fn translate_cast(&mut self, expr_id: ExprID, target_ty: TypeID, func: &mut VMFunction) -> Reg {
        let src = self.translate_expr(expr_id, func);
        let src_ty = self.expr_type(expr_id);
        let dst = self.alloc_reg();

        match (&*src_ty, &*target_ty) {
            (Type::Int32, Type::Float32) => {
                func.emit(Opcode::I32ToF32 { dst, src });
            }
            (Type::Float32, Type::Int32) => {
                func.emit(Opcode::F32ToI32 { dst, src });
            }
            (Type::Int32, Type::Float64) => {
                func.emit(Opcode::I32ToF64 { dst, src });
            }
            (Type::Float64, Type::Int32) => {
                func.emit(Opcode::F64ToI32 { dst, src });
            }
            (Type::Float32, Type::Float64) => {
                func.emit(Opcode::F32ToF64 { dst, src });
            }
            (Type::Float64, Type::Float32) => {
                func.emit(Opcode::F64ToF32 { dst, src });
            }
            (Type::Int32 | Type::UInt32 | Type::UInt8, Type::Int8) => {
                func.emit(Opcode::I32ToI8 { dst, src });
            }
            (Type::Int8, Type::Int32) => {
                func.emit(Opcode::I8ToI32 { dst, src });
            }
            (Type::Int8, Type::UInt32) => {
                // Sign-extend to 32 bits, then keep the low 32 bits as u32.
                func.emit(Opcode::I8ToI32 { dst, src });
                func.emit(Opcode::I64ToU32 { dst, src: dst });
            }
            (Type::Int32 | Type::UInt32 | Type::Int8, Type::UInt8)
            | (Type::UInt8, Type::Int32 | Type::UInt32) => {
                // u8 lives in a register as its zero-extended byte value.
                let mask = self.alloc_reg();
                func.emit(Opcode::LoadImm {
                    dst: mask,
                    value: 0xFF,
                });
                func.emit(Opcode::And {
                    dst,
                    a: src,
                    b: mask,
                });
            }
            (Type::Int32, Type::UInt32) => {
                // Same size, just reinterpret — keep the u32 zero-extended.
                func.emit(Opcode::I64ToU32 { dst, src });
            }
            (Type::UInt32, Type::Int32) => {
                // Same size, just reinterpret — keep the i32 sign-extended.
                func.emit(Opcode::I64ToI32 { dst, src });
            }
            _ => {
                // No conversion needed or unsupported - just move.
                func.emit(Opcode::Move { dst, src });
            }
        }

        dst
    }

    /// Wraps a sized array value in a slice fat pointer {data_ptr: i64, len: i32} on the stack.
    /// If the value is already a slice, returns it as-is.
    fn wrap_as_slice(&mut self, val: Reg, actual_ty: TypeID, func: &mut VMFunction) -> Reg {
        match &*actual_ty {
            Type::Slice(_) => val,
            Type::Array(_, sz) => {
                // Allocate 12 bytes for fat pointer {data_ptr: i64, len: i32}.
                let slot = self.alloc_local(12);
                let fat_addr = self.alloc_reg();
                func.emit(Opcode::LocalAddr {
                    dst: fat_addr,
                    slot,
                });
                // Store data_ptr at offset 0.
                func.emit(Opcode::Store64 {
                    addr: fat_addr,
                    src: val,
                });
                // Store len at offset 8.
                let len_reg = self.alloc_reg();
                func.emit(Opcode::LoadImm {
                    dst: len_reg,
                    value: sz.known() as i64,
                });
                func.emit(Opcode::Store32Off {
                    base: fat_addr,
                    offset: 8,
                    src: len_reg,
                });
                fat_addr
            }
            _ => panic!(
                "VM codegen wrap_as_slice: expected array type, got {:?}",
                actual_ty
            ),
        }
    }

    fn wrap_for_expected_slice(
        &mut self,
        val: Reg,
        expected_ty: TypeID,
        actual_expr: ExprID,
        func: &mut VMFunction,
    ) -> Reg {
        if matches!(&*expected_ty, Type::Slice(_)) {
            let actual_ty = self.representation_type(actual_expr);
            self.wrap_as_slice(val, actual_ty, func)
        } else {
            val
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

    /// Size of a type in the VM. Function types use 16-byte fat pointers
    /// {func_idx, closure_ptr} rather than the language-level 8 bytes.
    fn vm_type_size(&self, ty: &TypeID) -> u32 {
        if matches!(&**ty, Type::Func(_, _)) {
            16
        } else {
            ty.size(self.decls) as u32
        }
    }

    /// Emit `base + offset` into a fresh register. `PtrAddImm` packs its
    /// immediate as an i8, so materialize the constant when the offset is
    /// out of range — aggregates larger than 128 bytes reach this.
    fn emit_offset_addr(&mut self, base: Reg, offset: i32, func: &mut VMFunction) -> Reg {
        let dst = self.alloc_reg();
        if (i8::MIN as i32..=i8::MAX as i32).contains(&offset) {
            func.emit(Opcode::PtrAddImm {
                dst,
                src: base,
                imm: offset,
            });
        } else {
            let off_reg = self.alloc_reg();
            func.emit(Opcode::LoadImm {
                dst: off_reg,
                value: offset as i64,
            });
            func.emit(Opcode::PtrAdd {
                dst,
                a: base,
                b: off_reg,
            });
        }
        dst
    }

    /// Emit a load instruction based on type.
    fn emit_load(&self, ty: &TypeID, dst: Reg, addr: Reg, func: &mut VMFunction) {
        match &**ty {
            Type::Int8 => {
                // Load8 zero-extends; i8 lives in a register sign-extended.
                func.emit(Opcode::Load8 { dst, addr });
                func.emit(Opcode::I8ToI32 { dst, src: dst });
            }
            Type::Bool | Type::UInt8 => {
                func.emit(Opcode::Load8 { dst, addr });
            }
            Type::UInt32 => {
                // Load32 sign-extends; u32 lives in a register zero-extended.
                func.emit(Opcode::Load32 { dst, addr });
                func.emit(Opcode::I64ToU32 { dst, src: dst });
            }
            Type::Int32 | Type::Float32 => {
                func.emit(Opcode::Load32 { dst, addr });
            }
            Type::Float64 => {
                func.emit(Opcode::Load64 { dst, addr });
            }
            _ => {
                func.emit(Opcode::Load64 { dst, addr });
            }
        }
    }

    /// Emit a load instruction with offset based on type.
    fn emit_load_offset(
        &mut self,
        ty: &TypeID,
        dst: Reg,
        base: Reg,
        offset: i32,
        func: &mut VMFunction,
    ) {
        match &**ty {
            Type::Int8 => {
                let addr = self.emit_offset_addr(base, offset, func);
                func.emit(Opcode::Load8 { dst, addr });
                func.emit(Opcode::I8ToI32 { dst, src: dst });
            }
            Type::Bool | Type::UInt8 => {
                let addr = self.emit_offset_addr(base, offset, func);
                func.emit(Opcode::Load8 { dst, addr });
            }
            Type::UInt32 => {
                // Load32Off sign-extends; u32 lives in a register zero-extended.
                func.emit(Opcode::Load32Off { dst, base, offset });
                func.emit(Opcode::I64ToU32 { dst, src: dst });
            }
            Type::Int32 | Type::Float32 => {
                func.emit(Opcode::Load32Off { dst, base, offset });
            }
            Type::Float64 => {
                func.emit(Opcode::Load64Off { dst, base, offset });
            }
            _ => {
                func.emit(Opcode::Load64Off { dst, base, offset });
            }
        }
    }

    /// Emit a store instruction based on type.
    fn emit_store(&self, ty: &TypeID, addr: Reg, src: Reg, func: &mut VMFunction) {
        if self.is_ptr_type(ty) {
            let size = self.vm_type_size(ty);
            func.emit(Opcode::MemCopy {
                dst: addr,
                src,
                size,
            });
        } else {
            match &**ty {
                Type::Bool | Type::Int8 | Type::UInt8 => {
                    func.emit(Opcode::Store8 { addr, src });
                }
                Type::Int32 | Type::UInt32 | Type::Float32 => {
                    func.emit(Opcode::Store32 { addr, src });
                }
                Type::Float64 => {
                    func.emit(Opcode::Store64 { addr, src });
                }
                _ => {
                    func.emit(Opcode::Store64 { addr, src });
                }
            }
        }
    }

    /// Emit a store instruction with offset.
    fn emit_store_offset(
        &mut self,
        ty: &TypeID,
        base: Reg,
        offset: i32,
        src: Reg,
        func: &mut VMFunction,
    ) {
        if self.is_ptr_type(ty) {
            // Composite values (structs, tuples, arrays, slices, closures) are
            // represented by the address of their storage, so copy the bytes
            // into place rather than storing the pointer itself.
            let dst = self.emit_offset_addr(base, offset, func);
            let size = self.vm_type_size(ty);
            func.emit(Opcode::MemCopy { dst, src, size });
            return;
        }
        match &**ty {
            Type::Bool | Type::Int8 | Type::UInt8 => {
                func.emit(Opcode::Store8Off { base, offset, src });
            }
            Type::Int32 | Type::UInt32 | Type::Float32 => {
                func.emit(Opcode::Store32Off { base, offset, src });
            }
            Type::Float64 => {
                func.emit(Opcode::Store64Off { base, offset, src });
            }
            _ => {
                func.emit(Opcode::Store32Off { base, offset, src });
            }
        }
    }
}

/// Collect free variable names referenced in a lambda body that come from the enclosing scope.
fn collect_free_var_names(
    body: crate::ExprID,
    arena: &crate::ExprArena,
    exclude: &std::collections::HashSet<String>,
    local_vars: &HashMap<Name, Reg>,
    types: &[crate::TypeID],
) -> Vec<(String, crate::TypeID)> {
    let mut result = Vec::new();
    let mut seen = std::collections::HashSet::new();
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
    expr: crate::ExprID,
    arena: &crate::ExprArena,
    exclude: &std::collections::HashSet<String>,
    local_vars: &HashMap<Name, Reg>,
    types: &[crate::TypeID],
    result: &mut Vec<(String, crate::TypeID)>,
    seen: &mut std::collections::HashSet<String>,
) {
    match &arena[expr] {
        Expr::TypeApp(_, _) => {} // Rewritten to Id by monomorphizer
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
        Expr::ArrayLiteral(elems) => {
            for e in elems {
                collect_free_vars_rec(*e, arena, exclude, local_vars, types, result, seen);
            }
        }
        Expr::Tuple(elems) => {
            for e in elems {
                collect_free_vars_rec(*e, arena, exclude, local_vars, types, result, seen);
            }
        }
        Expr::AsTy(e, _) => {
            collect_free_vars_rec(*e, arena, exclude, local_vars, types, result, seen);
        }
        Expr::Arena(e) => {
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::vm::VM;

    /// Helper to create a simple function for testing.
    fn make_simple_decl_table(body: Expr, ret_ty: TypeID) -> DeclTable {
        let mut arena = ExprArena::new();
        let body_id = arena.add(body, crate::test_loc());

        let func = FuncDecl {
            name: Name::str("main"),
            typevars: vec![],
            size_vars: vec![],
            params: vec![],
            body: Some(body_id),
            ret: ret_ty,
            constraints: vec![],
            requires: vec![],
            loc: crate::test_loc(),
            arena,
            types: vec![ret_ty], // Simplified - just use return type.
            closure_vars: vec![],
            proven_indices: Vec::new(),
            checked_requires: Vec::new(),
            is_extern: false,
        };

        DeclTable::new(vec![Decl::Func(func)])
    }

    #[test]
    fn test_compile_simple_int() {
        let mut arena = ExprArena::new();
        let expr = arena.add(Expr::Int(42, None), crate::test_loc());

        let func = FuncDecl {
            name: Name::str("main"),
            typevars: vec![],
            size_vars: vec![],
            params: vec![],
            body: Some(expr),
            ret: mk_type(Type::Int32),
            constraints: vec![],
            requires: vec![],
            loc: crate::test_loc(),
            arena,
            types: vec![mk_type(Type::Int32)],
            closure_vars: vec![],
            proven_indices: Vec::new(),
            checked_requires: Vec::new(),
            is_extern: false,
        };

        let decls = DeclTable::new(vec![Decl::Func(func)]);

        let mut codegen = VMCodegen::new();
        let program = codegen.compile(&decls).unwrap();

        let mut vm = VM::new();
        let result = vm.run(&program);
        assert_eq!(result, 42);
    }

    #[test]
    fn test_compile_addition() {
        let mut arena = ExprArena::new();
        let lhs = arena.add(Expr::Int(10, None), crate::test_loc());
        let rhs = arena.add(Expr::Int(32, None), crate::test_loc());
        let add = arena.add(Expr::Binop(Binop::Plus, lhs, rhs), crate::test_loc());

        let int32 = mk_type(Type::Int32);
        let func = FuncDecl {
            name: Name::str("main"),
            typevars: vec![],
            size_vars: vec![],
            params: vec![],
            body: Some(add),
            ret: int32,
            constraints: vec![],
            requires: vec![],
            loc: crate::test_loc(),
            arena,
            types: vec![int32, int32, int32],
            closure_vars: vec![],
            proven_indices: Vec::new(),
            checked_requires: Vec::new(),
            is_extern: false,
        };

        let decls = DeclTable::new(vec![Decl::Func(func)]);

        let mut codegen = VMCodegen::new();
        let program = codegen.compile(&decls).unwrap();

        let mut vm = VM::new();
        let result = vm.run(&program);
        assert_eq!(result, 42);
    }

    #[test]
    fn test_compile_float_arithmetic() {
        let mut arena = ExprArena::new();
        let lhs = arena.add(Expr::Real("1.5".to_string(), None), crate::test_loc());
        let rhs = arena.add(Expr::Real("2.5".to_string(), None), crate::test_loc());
        let mul = arena.add(Expr::Binop(Binop::Mult, lhs, rhs), crate::test_loc());

        let f32_ty = mk_type(Type::Float32);
        let func = FuncDecl {
            name: Name::str("main"),
            typevars: vec![],
            size_vars: vec![],
            params: vec![],
            body: Some(mul),
            ret: f32_ty,
            constraints: vec![],
            requires: vec![],
            loc: crate::test_loc(),
            arena,
            types: vec![f32_ty, f32_ty, f32_ty],
            closure_vars: vec![],
            proven_indices: Vec::new(),
            checked_requires: Vec::new(),
            is_extern: false,
        };

        let decls = DeclTable::new(vec![Decl::Func(func)]);

        let mut codegen = VMCodegen::new();
        let program = codegen.compile(&decls).unwrap();

        let mut vm = VM::new();
        let result = vm.run_f32(&program);
        assert!((result - 3.75).abs() < 0.0001);
    }

    #[test]
    fn test_compile_if_else() {
        let mut arena = ExprArena::new();
        let cond = arena.add(Expr::True, crate::test_loc());
        let then_val = arena.add(Expr::Int(100, None), crate::test_loc());
        let else_val = arena.add(Expr::Int(200, None), crate::test_loc());
        let if_expr = arena.add(Expr::If(cond, then_val, Some(else_val)), crate::test_loc());

        let int32 = mk_type(Type::Int32);
        let bool_ty = mk_type(Type::Bool);
        let func = FuncDecl {
            name: Name::str("main"),
            typevars: vec![],
            size_vars: vec![],
            params: vec![],
            body: Some(if_expr),
            ret: int32,
            constraints: vec![],
            requires: vec![],
            loc: crate::test_loc(),
            arena,
            types: vec![bool_ty, int32, int32, int32],
            closure_vars: vec![],
            proven_indices: Vec::new(),
            checked_requires: Vec::new(),
            is_extern: false,
        };

        let decls = DeclTable::new(vec![Decl::Func(func)]);

        let mut codegen = VMCodegen::new();
        let program = codegen.compile(&decls).unwrap();

        let mut vm = VM::new();
        let result = vm.run(&program);
        assert_eq!(result, 100);
    }

    #[test]
    fn test_compile_while_loop() {
        // while (false) { 1 }
        let mut arena = ExprArena::new();
        let cond = arena.add(Expr::False, crate::test_loc());
        let body = arena.add(Expr::Int(1, None), crate::test_loc());
        let while_expr = arena.add(Expr::While(cond, body), crate::test_loc());
        let result = arena.add(Expr::Int(42, None), crate::test_loc());
        let block = arena.add(Expr::Block(vec![while_expr, result]), crate::test_loc());

        let int32 = mk_type(Type::Int32);
        let bool_ty = mk_type(Type::Bool);
        let func = FuncDecl {
            name: Name::str("main"),
            typevars: vec![],
            size_vars: vec![],
            params: vec![],
            body: Some(block),
            ret: int32,
            constraints: vec![],
            requires: vec![],
            loc: crate::test_loc(),
            arena,
            types: vec![bool_ty, int32, int32, int32, int32],
            closure_vars: vec![],
            proven_indices: Vec::new(),
            checked_requires: Vec::new(),
            is_extern: false,
        };

        let decls = DeclTable::new(vec![Decl::Func(func)]);

        let mut codegen = VMCodegen::new();
        let program = codegen.compile(&decls).unwrap();

        let mut vm = VM::new();
        let result = vm.run(&program);
        assert_eq!(result, 42);
    }
}
