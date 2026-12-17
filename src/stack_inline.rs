//! Trivial function inlining pass for the stack VM.
//!
//! Identifies functions whose body is of the form
//!   LocalGet(0), LocalGet(1), ..., LocalGet(N-1), <stackless ops>, Return/ReturnVoid
//! where N == param_count, and inlines their call sites by replacing the
//! Call instruction with the stackless op sequence.
//!
//! This eliminates the call/return overhead for leaf functions like
//! `cmp(a, b) -> a - b` that are called in tight loops.
//!
//! Small integer-only leaf functions with control flow, like
//! `cmp(a, b) -> if a < b { -1 } else if a > b { 1 } else { 0 }`, are
//! inlined too: the call site pops the args into locals added to the
//! caller and runs a copy of the body that uses those locals. A trailing
//! arg that is a plain `local.get x` the body never writes is forwarded
//! instead: the body reads `x` directly and the get is dropped.

use std::collections::HashMap;

use crate::stack_ir::{StackFunction, StackOp, StackProgram};

/// Longest body (in ops, excluding the return) inlined with locals.
const MAX_LOCALS_BODY: usize = 32;

/// How calls to a function are inlined.
enum InlineBody {
    /// Straight-line ops that consume the args from the stack directly.
    Trivial(Vec<StackOp>),
    /// A small leaf with control flow, run with its params in caller locals.
    Locals {
        params: u32,
        /// The body without its final return. Jumps stay inside it, or land
        /// just past its end (where the return was).
        body: Vec<StackOp>,
        /// Which params the body writes (those can't be forwarded).
        writes: Vec<bool>,
        /// Whether some jump in the body lands on its first op.
        first_is_target: bool,
    },
}

/// Ops of the float window, which a locals-inlined body may not use: only
/// the int stack carries args, so keep inlined bodies to it.
fn uses_float_window(op: &StackOp) -> bool {
    matches!(
        op,
        StackOp::F32ConstF(_)
            | StackOp::FAddF
            | StackOp::FSubF
            | StackOp::FMulF
            | StackOp::FDivF
            | StackOp::FPowF
            | StackOp::FNegF
            | StackOp::FEqF
            | StackOp::FNeF
            | StackOp::FLtF
            | StackOp::FLeF
            | StackOp::FGtF
            | StackOp::FGeF
            | StackOp::F32ToI32F
            | StackOp::I32ToF32F
            | StackOp::FToBitsF
            | StackOp::BitsToFF
    )
}

/// Analyze a function to see if it can be inlined with its params in
/// caller locals: a leaf with no locals beyond its params, no local memory,
/// only pure int-stack ops, local access to its params and jumps within
/// its body, and a single return at the end.
fn locals_inline_body(func: &StackFunction) -> Option<InlineBody> {
    if func.local_memory != 0 || func.local_count != func.param_count as u32 {
        return None;
    }
    let params = func.param_count as u32;
    let ops = &func.ops;
    let last = ops.len().checked_sub(1)?;
    match (&ops[last], func.has_return_value) {
        (StackOp::Return, true) | (StackOp::ReturnVoid, false) => {}
        _ => return None,
    }
    if last > MAX_LOCALS_BODY {
        return None;
    }
    let mut writes = vec![false; params as usize];
    let mut first_is_target = false;
    for (i, op) in ops[..last].iter().enumerate() {
        match op {
            StackOp::LocalGet(n) if *n < params => {}
            StackOp::LocalSet(n) | StackOp::LocalTee(n) if *n < params => {
                writes[*n as usize] = true;
            }
            _ if op.is_plain_jump() => {
                let t = i as i64 + 1 + op.jump_offset().unwrap() as i64;
                if t < 0 || t > last as i64 {
                    return None;
                }
                first_is_target |= t == 0;
            }
            _ if is_safe_to_inline(op) && !uses_float_window(op) => {}
            _ => return None,
        }
    }
    Some(InlineBody::Locals {
        params,
        body: ops[..last].to_vec(),
        writes,
        first_is_target,
    })
}

/// Analyze a function to see if it's a trivial inline candidate.
/// Returns the ops to inline (the tail after the local.gets, minus the return)
/// if inlinable, else None.
fn trivial_inline_body(func: &StackFunction) -> Option<Vec<StackOp>> {
    // Must have no local memory and no extra locals beyond params.
    if func.local_memory != 0 {
        return None;
    }
    if func.local_count != func.param_count as u32 {
        return None;
    }

    let ops = &func.ops;
    let pc = func.param_count as usize;

    // Must start with local.get 0, local.get 1, ..., local.get pc-1.
    if ops.len() < pc + 1 {
        return None;
    }
    for i in 0..pc {
        match &ops[i] {
            StackOp::LocalGet(n) if *n as usize == i => {}
            _ => return None,
        }
    }

    // The rest, up to (but excluding) the final Return/ReturnVoid, must be
    // "stackless" ops — no calls, no jumps, no local ops.
    let last = ops.len() - 1;
    match &ops[last] {
        StackOp::Return | StackOp::ReturnVoid => {}
        _ => return None,
    }

    let tail = &ops[pc..last];
    for op in tail {
        if !is_safe_to_inline(op) {
            return None;
        }
    }

    Some(tail.to_vec())
}

/// Whether an op is safe to include in an inlined body.
/// Excludes control flow, calls, local access, and anything that could
/// have side effects across the call boundary.
fn is_safe_to_inline(op: &StackOp) -> bool {
    match op {
        // Arithmetic, comparisons, bitwise — all pure.
        StackOp::IAdd | StackOp::ISub | StackOp::IMul | StackOp::IDiv |
        StackOp::UDiv | StackOp::IRem | StackOp::IPow | StackOp::INeg |
        StackOp::IAddImm(_) |
        StackOp::PtrAdd | StackOp::PtrMul | StackOp::PtrAddImm(_) |
        StackOp::DAdd | StackOp::DSub | StackOp::DMul | StackOp::DDiv |
        StackOp::DPow | StackOp::DNeg |
        StackOp::IEq | StackOp::INe | StackOp::ILt | StackOp::ILe |
        StackOp::IGt | StackOp::IGe | StackOp::ULt | StackOp::UGt |
        StackOp::DEq | StackOp::DLt | StackOp::DLe |
        StackOp::And | StackOp::Or | StackOp::Xor | StackOp::Not |
        StackOp::Shl | StackOp::Shr | StackOp::UShr |
        StackOp::I32ToF64 |
        StackOp::F64ToI32 | StackOp::F32ToF64 | StackOp::F64ToF32 |
        StackOp::I32ToI8 | StackOp::I8ToI32 | StackOp::I64ToU32 | StackOp::I64ToI32 |
        StackOp::I64Const(_) | StackOp::F32Const(_) | StackOp::F64Const(_) |
        // F-window f32 variants are also pure (no side effects outside
        // their own window / spill buffer).
        StackOp::F32ConstF(_) |
        StackOp::FAddF | StackOp::FSubF | StackOp::FMulF | StackOp::FDivF |
        StackOp::FPowF | StackOp::FNegF |
        StackOp::FEqF | StackOp::FNeF | StackOp::FLtF | StackOp::FLeF |
        StackOp::FGtF | StackOp::FGeF |
        StackOp::F32ToI32F | StackOp::I32ToF32F |
        StackOp::FToBitsF | StackOp::BitsToFF => true,
        _ => false,
    }
}

/// Rewrite a single function, inlining calls to the functions in `bodies`.
/// Adjusts all relative jump offsets to account for expanded call sites.
fn inline_calls_in(func: &mut StackFunction, bodies: &[Option<InlineBody>]) {
    let old_ops = std::mem::take(&mut func.ops);
    let old_len = old_ops.len();
    let is_target = crate::stack_optimize::compute_jump_targets(&old_ops);
    // For each old instruction: where it (or its replacement) starts in the
    // new ops, and how many new ops replace it.
    let mut old_to_new = vec![0usize; old_len + 1]; // +1 for end-of-function
    let mut site_len = vec![1usize; old_len];
    let mut new_ops: Vec<StackOp> = Vec::with_capacity(old_len);
    // Locals reserved for each locals-inlined callee in this function: the
    // first one and how many. Inlined bodies never nest and write params
    // before reading them, so call sites of one callee can share them.
    let mut bases: HashMap<u32, (u32, u32)> = HashMap::new();

    for (i, op) in old_ops.iter().enumerate() {
        old_to_new[i] = new_ops.len();
        let StackOp::Call { func: target, .. } = op else {
            new_ops.push(op.clone());
            continue;
        };
        match &bodies[*target as usize] {
            None => new_ops.push(op.clone()),
            Some(InlineBody::Trivial(body)) => {
                new_ops.extend_from_slice(body);
                site_len[i] = body.len();
            }
            Some(InlineBody::Locals {
                params,
                body,
                writes,
                first_is_target,
            }) => {
                // Forward trailing args pushed by `local.get x`. Nothing may
                // jump in between them and the call, or another path could
                // reach the call with different args.
                let mut fwd: Vec<Option<u32>> = vec![None; *params as usize];
                let mut first_fwd = i;
                for p in (0..*params as usize).rev() {
                    let Some(k) = first_fwd.checked_sub(1) else {
                        break;
                    };
                    if writes[p] || is_target[k + 1] {
                        break;
                    }
                    match old_ops[k] {
                        StackOp::LocalGet(x) => {
                            fwd[p] = Some(x);
                            first_fwd = k;
                        }
                        _ => break,
                    }
                }
                for k in first_fwd..i {
                    new_ops[old_to_new[k]] = StackOp::Nop;
                }
                // Forwarded args are a suffix, and a param the body writes is
                // never forwarded, so the body only uses locals for params
                // below `popped`.
                let popped = fwd.iter().take_while(|f| f.is_none()).count() as u32;
                let base = match bases.get(target) {
                    Some(&(b, count)) if count >= popped => b,
                    _ => {
                        let b = func.local_count;
                        func.local_count += popped;
                        bases.insert(*target, (b, popped));
                        b
                    }
                };
                let local = |n: u32| fwd[n as usize].unwrap_or(base + n);

                let start = new_ops.len();
                // The remaining args are on the stack, last on top.
                for p in (0..popped).rev() {
                    new_ops.push(StackOp::LocalSet(base + p));
                }
                for op in body {
                    new_ops.push(match *op {
                        StackOp::LocalGet(n) => StackOp::LocalGet(local(n)),
                        StackOp::LocalSet(n) => StackOp::LocalSet(base + n),
                        StackOp::LocalTee(n) => StackOp::LocalTee(base + n),
                        ref other => other.clone(),
                    });
                }
                // `local.set a; local.get a` -> `local.tee a`.
                let set_at = start + popped as usize;
                if popped > 0
                    && !first_is_target
                    && body.first() == Some(&StackOp::LocalGet(0))
                {
                    new_ops[set_at - 1] = StackOp::LocalTee(base);
                    new_ops[set_at] = StackOp::Nop;
                }
                site_len[i] = new_ops.len() - start;
            }
        }
    }
    old_to_new[old_len] = new_ops.len();

    // Now fix the caller's own jump offsets. Ops copied from inlined bodies
    // keep theirs: each body is copied whole, so its relative jumps still
    // land in the same place.
    for (i, op) in old_ops.iter().enumerate() {
        let start = old_to_new[i];

        // If this is a jump, fix its offset.
        let jump_target_old: Option<usize> = match op {
            StackOp::Jump(off) | StackOp::JumpIfZero(off) | StackOp::JumpIfNotZero(off) => {
                Some((i as i64 + 1 + *off as i64) as usize)
            }
            StackOp::FusedGetGetILtJumpIfZero(_, _, off) => {
                Some((i as i64 + 1 + *off as i64) as usize)
            }
            StackOp::FusedBoundsCheck1JumpIfZero(_, off)
            | StackOp::FusedBoundsCheck2JumpIfZero(_, off)
            | StackOp::FusedBoundsCheck3JumpIfZero(_, off)
            | StackOp::FusedBoundsCheck4JumpIfZero(_, off)
            | StackOp::FusedBoundsCheck5JumpIfZero(_, off)
            | StackOp::FusedBoundsCheck6JumpIfZero(_, off)
            | StackOp::FusedBoundsCheck7JumpIfZero(_, off)
            | StackOp::FusedBoundsCheck8JumpIfZero(_, off) => {
                Some((i as i64 + 1 + *off as i64) as usize)
            }
            StackOp::FusedF32ConstFGtJumpIfZeroF(_, off) => {
                Some((i as i64 + 1 + *off as i64) as usize)
            }
            StackOp::FusedGetF32ConstFGtJumpIfZeroF(_, _, off) => {
                Some((i as i64 + 1 + *off as i64) as usize)
            }
            StackOp::FusedF64ConstDGtJumpIfZeroD(_, off) => {
                Some((i as i64 + 1 + *off as i64) as usize)
            }
            StackOp::FusedGetF64ConstDGtJumpIfZeroD(_, _, off) => {
                Some((i as i64 + 1 + *off as i64) as usize)
            }
            _ => None,
        };

        if let Some(target_old) = jump_target_old {
            let target_new = if target_old >= old_to_new.len() {
                new_ops.len()
            } else {
                old_to_new[target_old]
            };
            // The jump is at new position `start`. Its origin for offset
            // computation is `start + 1`. So new_off = target_new - (start + 1).
            let new_off = target_new as i64 - (start as i64 + 1);
            // Jumps are never inlined, so they're replaced by themselves.
            debug_assert_eq!(site_len[i], 1);
            match &mut new_ops[start] {
                StackOp::Jump(o) | StackOp::JumpIfZero(o) | StackOp::JumpIfNotZero(o) => {
                    *o = new_off as i32
                }
                StackOp::FusedGetGetILtJumpIfZero(_, _, o) => *o = new_off as i32,
                StackOp::FusedBoundsCheck1JumpIfZero(_, o)
                | StackOp::FusedBoundsCheck2JumpIfZero(_, o)
                | StackOp::FusedBoundsCheck3JumpIfZero(_, o)
                | StackOp::FusedBoundsCheck4JumpIfZero(_, o)
                | StackOp::FusedBoundsCheck5JumpIfZero(_, o)
                | StackOp::FusedBoundsCheck6JumpIfZero(_, o)
                | StackOp::FusedBoundsCheck7JumpIfZero(_, o)
                | StackOp::FusedBoundsCheck8JumpIfZero(_, o) => *o = new_off as i32,
                StackOp::FusedF32ConstFGtJumpIfZeroF(_, o) => *o = new_off as i32,
                StackOp::FusedGetF32ConstFGtJumpIfZeroF(_, _, o) => *o = new_off as i32,
                StackOp::FusedF64ConstDGtJumpIfZeroD(_, o) => *o = new_off as i32,
                StackOp::FusedGetF64ConstDGtJumpIfZeroD(_, _, o) => *o = new_off as i32,
                _ => unreachable!(),
            }
        }

    }

    func.ops = new_ops;
}

/// Run the inlining pass over a program.
pub fn inline_trivial(program: &mut StackProgram) {
    // Analyze each function to find inline candidates.
    let bodies: Vec<Option<InlineBody>> = program
        .functions
        .iter()
        .map(|f| {
            trivial_inline_body(f)
                .map(InlineBody::Trivial)
                .or_else(|| locals_inline_body(f))
        })
        .collect();

    // Skip if nothing is inlinable.
    if bodies.iter().all(|b| b.is_none()) {
        return;
    }

    // Rewrite each function, inlining calls.
    for func in &mut program.functions {
        inline_calls_in(func, &bodies);
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use StackOp::*;

    /// `f(a, b) -> if a < b { 1 } else { 0 }`, which has control flow.
    fn branchy_callee() -> StackFunction {
        let mut f = StackFunction::new("lt");
        f.param_count = 2;
        f.local_count = 2;
        f.has_return_value = true;
        f.ops = vec![
            LocalGet(0),
            LocalGet(1),
            ILt,
            JumpIfZero(2),
            I64Const(1),
            Jump(1),
            I64Const(0),
            Return,
        ];
        f
    }

    fn program(caller_ops: Vec<StackOp>) -> StackProgram {
        let mut caller = StackFunction::new("main");
        caller.param_count = 2;
        caller.local_count = 2;
        caller.has_return_value = true;
        caller.ops = caller_ops;
        let mut p = StackProgram::new();
        p.functions = vec![caller, branchy_callee()];
        p
    }

    #[test]
    fn inlines_branchy_leaf_into_caller_locals() {
        let mut p = program(vec![
            I64Const(5),
            LocalGet(1),
            Call { func: 1, args: 2, preserve: 0 },
            Return,
        ]);
        inline_trivial(&mut p);
        let main = &p.functions[0];
        // The first arg goes to a new local (local 2), via a tee since the
        // body reads it first; the second is read from local 1 directly.
        // Only the popped param gets a local.
        assert_eq!(main.local_count, 3);
        assert_eq!(
            main.ops,
            vec![
                I64Const(5),
                Nop,
                LocalTee(2),
                Nop,
                LocalGet(1),
                ILt,
                JumpIfZero(2),
                I64Const(1),
                Jump(1),
                I64Const(0),
                Return,
            ]
        );
    }

    #[test]
    fn does_not_forward_args_at_a_merge() {
        // The call is a jump target: the last arg may come from another path.
        let mut p = program(vec![
            LocalGet(0),     // 0
            JumpIfZero(2),   // 1: -> 4
            I64Const(5),     // 2
            LocalGet(1),     // 3
            Call { func: 1, args: 2, preserve: 0 }, // 4
            Return,          // 5
        ]);
        inline_trivial(&mut p);
        let main = &p.functions[0];
        assert_eq!(main.ops[3], LocalGet(1));
        assert_eq!(main.ops[4], LocalSet(3));
        assert_eq!(main.ops[5], LocalTee(2));
        // The branch still lands on the inlined body's first op.
        assert_eq!(main.ops[1], JumpIfZero(2));
    }

    #[test]
    fn grows_reserved_locals_when_a_later_site_pops_more() {
        // The first site forwards its second arg; the second pops both.
        let mut p = program(vec![
            I64Const(5),
            LocalGet(1),
            Call { func: 1, args: 2, preserve: 0 },
            I64Const(6),
            I64Const(7),
            Call { func: 1, args: 2, preserve: 0 },
            IAdd,
            Return,
        ]);
        inline_trivial(&mut p);
        let main = &p.functions[0];
        // Local 2 for the first site; locals 3 and 4 for the second.
        assert_eq!(main.local_count, 5);
        assert_eq!(main.ops[12], LocalSet(4));
        assert_eq!(main.ops[13], LocalTee(3));
        assert_eq!(main.ops[15], LocalGet(4));
    }
}
