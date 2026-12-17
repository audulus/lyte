//! Jump threading for stack IR, before fusion.
//!
//! An `if` expression with constant arms that is then branched on, like an
//! inlined `cmp(a, b) < 0`, leaves each arm pushing a constant and jumping
//! to a join that compares it and branches:
//!
//! ```text
//!     i64.const 0
//!     i64.const 1
//!     i32.sub             // -1
//!     jump J
//!     ...
//! J:  i64.const 0
//!     i64.lt_s
//!     jump_if_zero Skip
//! ```
//!
//! From the start of an arm, the branch at `J` is decided by values the arm
//! itself pushed, and those are all consumed by the time it branches. So
//! the arm can jump straight to the branch's outcome: the stack there is
//! the same as where the arm started, and no local was written on the way.
//!
//! Only plain `jump`/`jump_if_zero`/`jump_if_not_zero` are handled; the pass
//! leaves any function with other jump forms (fused ones) alone. Rewrites
//! are in place, with dead code turned into `nop`s that fusion strips.

use crate::stack_ir::{StackFunction, StackOp};

/// Longest path, in ops, simulated from one start.
const MAX_STEPS: usize = 32;

fn jump_offset(op: &StackOp) -> Option<i32> {
    match op {
        StackOp::Jump(off) | StackOp::JumpIfZero(off) | StackOp::JumpIfNotZero(off) => Some(*off),
        _ => None,
    }
}

fn set_jump_offset(op: &mut StackOp, new: i32) {
    match op {
        StackOp::Jump(off) | StackOp::JumpIfZero(off) | StackOp::JumpIfNotZero(off) => *off = new,
        _ => unreachable!("not a jump"),
    }
}

fn target(i: usize, off: i32) -> usize {
    (i as i64 + 1 + off as i64) as usize
}

fn offset_to(from: usize, to: usize) -> i32 {
    (to as i64 - from as i64 - 1) as i32
}

fn ends_flow(op: &StackOp) -> bool {
    matches!(
        op,
        StackOp::Jump(_) | StackOp::Return | StackOp::ReturnVoid | StackOp::Halt
    )
}

/// Whether every jump in the function is a plain one, which is all this
/// pass's control flow follows.
fn only_plain_jumps(ops: &[StackOp]) -> bool {
    ops.iter()
        .all(|op| op.jump_offset().is_none() || op.is_plain_jump())
}

/// Evaluate a pure int op on known operands, as the C interpreter does:
/// i32 arithmetic wraps to 32 bits and sign-extends, comparisons are on
/// the full 64-bit values.
fn eval_binary(op: &StackOp, a: i64, b: i64) -> Option<i64> {
    let sext = |v: u32| v as i32 as i64;
    Some(match op {
        StackOp::IAdd => sext((a as u32).wrapping_add(b as u32)),
        StackOp::ISub => sext((a as u32).wrapping_sub(b as u32)),
        StackOp::IMul => sext((a as u32).wrapping_mul(b as u32)),
        StackOp::IEq => (a == b) as i64,
        StackOp::INe => (a != b) as i64,
        StackOp::ILt => (a < b) as i64,
        StackOp::ILe => (a <= b) as i64,
        StackOp::IGt => (a > b) as i64,
        StackOp::IGe => (a >= b) as i64,
        _ => return None,
    })
}

/// Where control at `p` can go directly: the outcome of a branch that the
/// path from `p` decides with values it pushed itself and fully consumed.
fn simulate(ops: &[StackOp], p: usize) -> Option<usize> {
    let n = ops.len();
    let mut stack: Vec<i64> = Vec::new();
    let mut pc = p;
    for _ in 0..MAX_STEPS {
        if pc >= n {
            return None;
        }
        let op = &ops[pc];
        match op {
            StackOp::Nop => pc += 1,
            StackOp::Jump(off) => pc = target(pc, *off),
            StackOp::I64Const(v) => {
                stack.push(*v);
                pc += 1;
            }
            StackOp::INeg => {
                let v = stack.pop()?;
                stack.push((0u32.wrapping_sub(v as u32)) as i32 as i64);
                pc += 1;
            }
            StackOp::JumpIfZero(off) | StackOp::JumpIfNotZero(off) => {
                let v = stack.pop()?;
                if !stack.is_empty() {
                    return None;
                }
                let taken = match op {
                    StackOp::JumpIfZero(_) => v == 0,
                    _ => v != 0,
                };
                let dest = if taken { target(pc, *off) } else { pc + 1 };
                // Forward only: loops keep the backward jumps codegen gave
                // them (and their cancellation polls).
                if dest <= p || dest >= n {
                    return None;
                }
                if let StackOp::Jump(o) = ops[p] {
                    if target(p, o) == dest {
                        return None;
                    }
                }
                return Some(dest);
            }
            _ => {
                let b = *stack.last()?;
                let a = *stack.get(stack.len().checked_sub(2)?)?;
                let v = eval_binary(op, a, b)?;
                stack.truncate(stack.len() - 2);
                stack.push(v);
                pc += 1;
            }
        }
    }
    None
}

fn thread(ops: &mut [StackOp]) -> bool {
    let mut changed = false;
    for p in 0..ops.len() {
        if let Some(dest) = simulate(ops, p) {
            ops[p] = StackOp::Jump(offset_to(p, dest));
            changed = true;
        }
    }
    changed
}

/// Follow nops and unconditional jumps from `i`.
fn resolve(ops: &[StackOp], mut i: usize) -> usize {
    for _ in 0..MAX_STEPS {
        match ops.get(i) {
            Some(StackOp::Nop) => i += 1,
            Some(StackOp::Jump(off)) => i = target(i, *off),
            _ => break,
        }
    }
    i
}

/// Retarget jumps through jump chains (forward only), and drop jumps to
/// the next op.
fn collapse_jumps(ops: &mut [StackOp]) -> bool {
    let n = ops.len();
    let mut changed = false;
    for i in 0..n {
        let Some(off) = jump_offset(&ops[i]) else {
            continue;
        };
        let t = target(i, off);
        let dest = resolve(ops, t);
        if t <= i || dest <= i || dest >= n {
            continue;
        }
        if dest != t {
            set_jump_offset(&mut ops[i], offset_to(i, dest));
            changed = true;
        }
        if matches!(ops[i], StackOp::Jump(_))
            && ops[i + 1..dest].iter().all(|op| matches!(op, StackOp::Nop))
        {
            ops[i] = StackOp::Nop;
            changed = true;
        }
    }
    changed
}

/// Turn ops no path from the entry reaches into nops.
fn remove_unreachable(ops: &mut [StackOp]) -> bool {
    let n = ops.len();
    let mut seen = vec![false; n];
    let mut work = vec![0usize];
    while let Some(i) = work.pop() {
        if i >= n || seen[i] {
            continue;
        }
        seen[i] = true;
        if let Some(off) = jump_offset(&ops[i]) {
            work.push(target(i, off));
        }
        if !ends_flow(&ops[i]) {
            work.push(i + 1);
        }
    }
    let mut changed = false;
    for i in 0..n {
        if !seen[i] && !matches!(ops[i], StackOp::Nop) {
            ops[i] = StackOp::Nop;
            changed = true;
        }
    }
    changed
}

/// Skip nops from `i`.
fn skip_nops(ops: &[StackOp], mut i: usize) -> usize {
    while matches!(ops.get(i), Some(StackOp::Nop)) {
        i += 1;
    }
    i
}

/// `jump_if_zero L; jump X; L:` -> `jump_if_not_zero X`, and the reverse
/// (with any nops in between).
fn invert_branches(ops: &mut [StackOp]) -> bool {
    let is_target = crate::stack_optimize::compute_jump_targets(ops);
    let n = ops.len();
    let mut changed = false;
    for i in 0..n {
        let (StackOp::JumpIfZero(off) | StackOp::JumpIfNotZero(off)) = ops[i] else {
            continue;
        };
        let j = skip_nops(ops, i + 1);
        let Some(&StackOp::Jump(jo)) = ops.get(j) else {
            continue;
        };
        let x = target(j, jo);
        if (i + 1..=j).any(|k| is_target[k])
            || x <= j
            || skip_nops(ops, target(i, off)) != skip_nops(ops, j + 1)
        {
            continue;
        }
        ops[i] = match ops[i] {
            StackOp::JumpIfZero(_) => StackOp::JumpIfNotZero(offset_to(i, x)),
            _ => StackOp::JumpIfZero(offset_to(i, x)),
        };
        ops[j] = StackOp::Nop;
        changed = true;
    }
    changed
}

/// A conditional branch whose two edges land in the same place only needs
/// to pop its condition.
fn drop_redundant_branches(ops: &mut [StackOp]) -> bool {
    let n = ops.len();
    let mut changed = false;
    for i in 0..n.saturating_sub(1) {
        let (StackOp::JumpIfZero(off) | StackOp::JumpIfNotZero(off)) = ops[i] else {
            continue;
        };
        if resolve(ops, target(i, off)) == resolve(ops, i + 1) {
            ops[i] = StackOp::Drop;
            changed = true;
        }
    }
    changed
}

/// Ops that push one value and read nothing but locals.
fn pushes_one(op: &StackOp) -> bool {
    matches!(op, StackOp::I64Const(_) | StackOp::LocalGet(_))
}

/// Remove `push; drop` and `push; push; binop; drop` when the binop is a
/// pure integer op.
fn remove_dead_values(ops: &mut [StackOp]) -> bool {
    let is_target = crate::stack_optimize::compute_jump_targets(ops);
    let n = ops.len();
    let mut changed = false;
    for i in 0..n {
        if ops[i] != StackOp::Drop {
            continue;
        }
        // Gather the previous non-nop ops, newest first.
        let mut prev = Vec::new();
        let mut j = i;
        while prev.len() < 3 && j > 0 {
            j -= 1;
            if ops[j] != StackOp::Nop {
                prev.push(j);
            }
        }
        // Everything after the first op of the pattern must be entered only
        // by falling through from it.
        let entered_only_from = |first: usize| (first + 1..=i).all(|k| !is_target[k]);
        if let [a, ..] = prev[..] {
            if pushes_one(&ops[a]) && entered_only_from(a) {
                ops[a] = StackOp::Nop;
                ops[i] = StackOp::Nop;
                changed = true;
                continue;
            }
        }
        if let [op, b, a] = prev[..] {
            if pushes_one(&ops[a])
                && pushes_one(&ops[b])
                && eval_binary(&ops[op], 0, 1).is_some()
                && entered_only_from(a)
            {
                for k in [a, b, op, i] {
                    ops[k] = StackOp::Nop;
                }
                changed = true;
            }
        }
    }
    changed
}

/// Stores to inliner locals (numbered from `first_temp`) that nothing reads:
/// `local.tee` becomes a nop and `local.set` a drop. The inliner only
/// accesses its locals with plain get/set/tee, so those are all the reads.
fn remove_dead_temps(ops: &mut [StackOp], first_temp: u32) -> bool {
    let mut read = std::collections::HashSet::new();
    for op in ops.iter() {
        if let StackOp::LocalGet(n) = op {
            read.insert(*n);
        }
    }
    let mut changed = false;
    for op in ops.iter_mut() {
        match *op {
            StackOp::LocalTee(n) if n >= first_temp && !read.contains(&n) => {
                *op = StackOp::Nop;
                changed = true;
            }
            StackOp::LocalSet(n) if n >= first_temp && !read.contains(&n) => {
                *op = StackOp::Drop;
                changed = true;
            }
            _ => {}
        }
    }
    changed
}

/// Thread jumps through branches decided by constants, then clean up.
/// Locals from `first_temp` on were added by the inliner.
pub fn optimize(func: &mut StackFunction, first_temp: u32) {
    if func.ops.is_empty() || !only_plain_jumps(&func.ops) {
        return;
    }
    for _ in 0..8 {
        let ops = &mut func.ops;
        let mut changed = thread(ops);
        changed |= collapse_jumps(ops);
        changed |= remove_unreachable(ops);
        changed |= invert_branches(ops);
        changed |= drop_redundant_branches(ops);
        changed |= remove_dead_values(ops);
        changed |= remove_dead_temps(ops, first_temp);
        if !changed {
            break;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use StackOp::*;

    fn func(ops: Vec<StackOp>) -> StackFunction {
        let mut f = StackFunction::new("f");
        f.param_count = 2;
        f.local_count = 3;
        f.ops = ops;
        f
    }

    #[test]
    fn threads_inlined_tri_state_compare() {
        // if (if l0 < l1 { 0 - 1 } else { 1 }) < 0 { l2 = 7 }
        let mut f = func(vec![
            LocalGet(0),   // 0
            LocalGet(1),   // 1
            ILt,           // 2
            JumpIfZero(4), // 3: -> 8
            I64Const(0),   // 4
            I64Const(1),   // 5
            ISub,          // 6
            Jump(1),       // 7: -> 9
            I64Const(1),   // 8
            I64Const(0),   // 9
            ILt,           // 10
            JumpIfZero(2), // 11: -> 14
            I64Const(7),   // 12
            LocalSet(2),   // 13
            ReturnVoid,    // 14
        ]);
        optimize(&mut f, 3);
        crate::stack_optimize::strip_nops(&mut f);
        assert_eq!(
            f.ops,
            vec![
                LocalGet(0),
                LocalGet(1),
                ILt,
                JumpIfZero(2),
                I64Const(7),
                LocalSet(2),
                ReturnVoid,
            ]
        );
    }

    #[test]
    fn never_uses_values_pushed_before_the_path() {
        // The compare reads l0, which isn't known: nothing to thread.
        let ops = vec![
            LocalGet(0),
            I64Const(0),
            ILt,
            JumpIfZero(2),
            I64Const(7),
            LocalSet(2),
            ReturnVoid,
        ];
        let mut f = func(ops.clone());
        optimize(&mut f, 3);
        assert_eq!(f.ops, ops);
    }

    #[test]
    fn folds_with_i32_wraparound() {
        // i32::MIN - 1 wraps to i32::MAX, which isn't < 0.
        let mut f = func(vec![
            I64Const(i32::MIN as i64),
            I64Const(1),
            ISub,
            I64Const(0),
            ILt,
            JumpIfZero(2), // -> 8
            I64Const(7),
            LocalSet(2),
            ReturnVoid,
        ]);
        optimize(&mut f, 3);
        crate::stack_optimize::strip_nops(&mut f);
        assert_eq!(f.ops, vec![ReturnVoid]);
    }

    #[test]
    fn drops_stores_to_unread_inliner_locals_only() {
        let mut f = func(vec![
            LocalGet(0),
            LocalTee(3), // inliner local, never read
            LocalSet(1), // the function's own local, never read: kept
            ReturnVoid,
        ]);
        f.local_count = 4;
        optimize(&mut f, 3);
        assert_eq!(f.ops, vec![LocalGet(0), Nop, LocalSet(1), ReturnVoid]);
    }
}
