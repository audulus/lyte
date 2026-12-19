//! Constant folding and jump threading for register VM bytecode.
//!
//! An `if`/`else` expression whose arms are constants, and whose result is
//! then branched on, compiles to code that loads a constant on each arm,
//! jumps to a join point, and compares there:
//!
//! ```text
//!     ILtJump a, b -> L1     // if a < b
//!     LoadImm r, -1          //     r = -1
//!     Jump -> J
//! L1: ...
//!     LoadImm r, 1           //     r = 1
//! J:  LoadImm z, 0
//!     ILtJump r, z -> Skip   // if r < 0
//! ```
//!
//! On each arm `r` is known, so the compare at `J` is decided before it
//! runs. Jump threading sends each arm straight to the branch's outcome. It
//! only does so when every register the skipped instructions would write is
//! dead where the arm now lands, so skipping them changes nothing. The
//! stdlib's `cmp` inlined into `quicksort` is the motivating case.
//!
//! Like the rest of the optimizer, these passes never insert or remove
//! instructions: they rewrite in place and turn dead code into `Nop`s, so
//! instruction indices recorded for later patching stay valid.

use crate::vm::{Opcode, Reg};
use std::collections::{HashMap, HashSet};

/// Longest path, in instructions, that threading simulates from one start.
const MAX_THREAD_STEPS: usize = 32;

/// Liveness is skipped (and threading with it) when the bit sets would
/// take more than this many 64-bit words.
const MAX_LIVENESS_WORDS: usize = 1 << 20;

/// Target index of a jump at `i` with relative `offset`.
fn target(i: usize, offset: i32) -> usize {
    (i as i64 + 1 + offset as i64) as usize
}

/// Offset that makes the jump at `from` land on `to`.
fn offset_to(from: usize, to: usize) -> i32 {
    (to as i64 - from as i64 - 1) as i32
}

fn is_conditional(op: &Opcode) -> bool {
    matches!(
        op,
        Opcode::JumpIfZero { .. }
            | Opcode::JumpIfNotZero { .. }
            | Opcode::ILtJump { .. }
            | Opcode::FLtJump { .. }
    )
}

/// Control never falls through to the next instruction.
fn ends_flow(op: &Opcode) -> bool {
    matches!(
        op,
        Opcode::Jump { .. } | Opcode::Return | Opcode::ReturnReg { .. } | Opcode::Halt
    )
}

/// Successors of instruction `i`.
fn successors(code: &[Opcode], i: usize, out: &mut Vec<usize>) {
    out.clear();
    let op = &code[i];
    if let Some(off) = op.jump_offset() {
        out.push(target(i, off));
    }
    if !ends_flow(op) && i + 1 < code.len() {
        out.push(i + 1);
    }
}

/// Instructions that write no register and touch no register state beyond
/// the sources they report, so known constants survive them.
fn writes_no_register(op: &Opcode) -> bool {
    matches!(
        op,
        Opcode::Nop
            | Opcode::Store8 { .. }
            | Opcode::Store32 { .. }
            | Opcode::Store64 { .. }
            | Opcode::Store8Off { .. }
            | Opcode::Store32Off { .. }
            | Opcode::Store64Off { .. }
            | Opcode::StoreSlot32 { .. }
            | Opcode::MemCopy { .. }
            | Opcode::MemZero { .. }
            | Opcode::PrintI32 { .. }
            | Opcode::PrintF32 { .. }
            | Opcode::Assert { .. }
            | Opcode::Putc { .. }
            | Opcode::CheckIndex { .. }
            | Opcode::CheckRequire { .. }
            | Opcode::CheckNonZero { .. }
            | Opcode::Jump { .. }
            | Opcode::JumpIfZero { .. }
            | Opcode::JumpIfNotZero { .. }
            | Opcode::ILtJump { .. }
            | Opcode::FLtJump { .. }
    )
}

/// Known register values, as the VM holds them (64-bit, i32 results
/// sign-extended).
type Consts = HashMap<Reg, i64>;

/// The value `op` writes to its destination, if it is a simple integer op
/// whose operands are all known (`get` looks a register's value up).
/// Mirrors the VM's semantics exactly.
fn eval(
    op: &Opcode,
    get: impl Fn(Reg) -> Option<i64>,
    opaque: &HashSet<usize>,
    idx: usize,
) -> Option<i64> {
    match *op {
        Opcode::LoadImm { value, .. } if !opaque.contains(&idx) => Some(value),
        Opcode::Move { src, .. } => get(src),
        Opcode::INeg { src, .. } => get(src).map(|v| (v as i32).wrapping_neg() as i64),
        Opcode::IAddImm { src, imm, .. } => get(src).map(|v| (v as i32).wrapping_add(imm) as i64),
        Opcode::IAdd { a, b, .. } => Some((get(a)? as i32).wrapping_add(get(b)? as i32) as i64),
        Opcode::ISub { a, b, .. } => Some((get(a)? as i32).wrapping_sub(get(b)? as i32) as i64),
        Opcode::ILt { a, b, .. } => Some((get(a)? < get(b)?) as i64),
        _ => None,
    }
}

/// Update known constants for executing `op` at index `idx`.
fn step(op: &Opcode, k: &mut Consts, opaque: &HashSet<usize>, idx: usize) {
    if matches!(
        op,
        Opcode::Call { .. }
            | Opcode::CallIndirect { .. }
            | Opcode::CallClosure { .. }
            | Opcode::CallExtern { .. }
    ) {
        k.clear();
    } else if let Some(dst) = op.get_dst() {
        match eval(op, |r| k.get(&r).copied(), opaque, idx) {
            Some(v) => {
                k.insert(dst, v);
            }
            None => {
                k.remove(&dst);
            }
        }
    } else if !writes_no_register(op) {
        // SaveRegs/RestoreRegs, vector ops and anything else we don't model.
        k.clear();
    }
}

/// The instruction a conditional branch at `i` goes to, if the register
/// values `get` knows decide it.
fn decide(code: &[Opcode], i: usize, get: impl Fn(Reg) -> Option<i64>) -> Option<usize> {
    let taken = match code[i] {
        Opcode::JumpIfZero { cond, .. } => get(cond)? == 0,
        Opcode::JumpIfNotZero { cond, .. } => get(cond)? != 0,
        // ILtJump jumps unless a < b.
        Opcode::ILtJump { a, b, .. } => get(a)? >= get(b)?,
        _ => return None,
    };
    let off = code[i].jump_offset().unwrap();
    Some(if taken { target(i, off) } else { i + 1 })
}

/// Indices that start a basic block.
fn block_starts(code: &[Opcode]) -> Vec<bool> {
    let n = code.len();
    let mut start = vec![false; n];
    if n > 0 {
        start[0] = true;
    }
    for (i, op) in code.iter().enumerate() {
        if let Some(off) = op.jump_offset() {
            let t = target(i, off);
            if t < n {
                start[t] = true;
            }
        }
        if (op.jump_offset().is_some() || ends_flow(op)) && i + 1 < n {
            start[i + 1] = true;
        }
    }
    start
}

/// Live-in register sets at the start of each basic block.
struct Liveness {
    words: usize,
    /// Block number of each block-start instruction.
    block_of: HashMap<usize, usize>,
    live_in: Vec<Vec<u64>>,
}

impl Liveness {
    fn compute(code: &[Opcode], starts: &[bool]) -> Option<Liveness> {
        let n = code.len();
        let mut nregs = 1usize;
        for op in code {
            if let Some(d) = op.get_dst() {
                nregs = nregs.max(d as usize + 1);
            }
            op.for_each_src(|r| nregs = nregs.max(r as usize + 1));
        }
        let words = nregs.div_ceil(64);
        let begins: Vec<usize> = (0..n).filter(|&i| starts[i]).collect();
        let nblocks = begins.len();
        if nblocks.checked_mul(words)? > MAX_LIVENESS_WORDS / 3 {
            return None;
        }
        let block_of: HashMap<usize, usize> =
            begins.iter().enumerate().map(|(b, &s)| (s, b)).collect();

        // Per block: registers read before written (gen), registers
        // written (kill), and successor blocks.
        let mut gen = vec![vec![0u64; words]; nblocks];
        let mut kill = vec![vec![0u64; words]; nblocks];
        let mut succ: Vec<Vec<usize>> = vec![Vec::new(); nblocks];
        let mut tmp = Vec::new();
        for b in 0..nblocks {
            let s = begins[b];
            let e = if b + 1 < nblocks { begins[b + 1] } else { n };
            for i in (s..e).rev() {
                if let Some(d) = code[i].get_dst() {
                    let d = d as usize;
                    gen[b][d / 64] &= !(1 << (d % 64));
                    kill[b][d / 64] |= 1 << (d % 64);
                }
                code[i].for_each_src(|r| {
                    let r = r as usize;
                    gen[b][r / 64] |= 1 << (r % 64);
                });
            }
            successors(code, e - 1, &mut tmp);
            for &t in &tmp {
                if let Some(&tb) = block_of.get(&t) {
                    succ[b].push(tb);
                }
            }
        }

        // r0 holds the return value, which Return reads implicitly.
        let mut live_in = gen.clone();
        for li in &mut live_in {
            li[0] |= 1;
        }
        let mut out = vec![0u64; words];
        let mut changed = true;
        while changed {
            changed = false;
            for b in (0..nblocks).rev() {
                out.iter_mut().for_each(|w| *w = 0);
                for &sb in &succ[b] {
                    for w in 0..words {
                        out[w] |= live_in[sb][w];
                    }
                }
                for w in 0..words {
                    let v = gen[b][w] | (out[w] & !kill[b][w]) | live_in[b][w];
                    if v != live_in[b][w] {
                        live_in[b][w] = v;
                        changed = true;
                    }
                }
            }
        }
        Some(Liveness {
            words,
            block_of,
            live_in,
        })
    }

    /// Whether `reg` may be read on some path from block start `at`.
    fn live_at(&self, at: usize, reg: Reg) -> bool {
        let r = reg as usize;
        match self.block_of.get(&at) {
            Some(&b) if r / 64 < self.words => self.live_in[b][r / 64] & (1 << (r % 64)) != 0,
            _ => true,
        }
    }
}

/// Fold simple integer ops whose operands are constants within the block
/// into `LoadImm`, e.g. `LoadImm t, 1; INeg r, t` into `LoadImm r, -1`.
/// The old `LoadImm` is left for dead-code elimination.
fn fold_constants(code: &mut [Opcode], opaque: &HashSet<usize>) -> bool {
    let starts = block_starts(code);
    let mut k = Consts::new();
    let mut changed = false;
    for i in 0..code.len() {
        if starts[i] {
            k.clear();
        }
        if matches!(
            code[i],
            Opcode::INeg { .. }
                | Opcode::IAddImm { .. }
                | Opcode::IAdd { .. }
                | Opcode::ISub { .. }
                | Opcode::ILt { .. }
        ) {
            let value = eval(&code[i], |r| k.get(&r).copied(), opaque, i);
            if let (Some(dst), Some(value)) = (code[i].get_dst(), value) {
                code[i] = Opcode::LoadImm { dst, value };
                changed = true;
            }
        }
        step(&code[i], &mut k, opaque, i);
    }
    changed
}

/// Follow `Nop`s and unconditional jumps from `i` to the first instruction
/// that does something.
fn resolve(code: &[Opcode], mut i: usize) -> usize {
    for _ in 0..MAX_THREAD_STEPS {
        if i >= code.len() {
            break;
        }
        match code[i] {
            Opcode::Nop => i += 1,
            Opcode::Jump { offset } => i = target(i, offset),
            _ => break,
        }
    }
    i
}

/// Retarget branches to where they finally land: through chains of jumps,
/// and replace conditional branches whose two edges land in the same place,
/// and jumps to the next instruction.
fn collapse_jumps(code: &mut [Opcode]) -> bool {
    let n = code.len();
    let mut changed = false;
    for i in 0..n {
        let Some(off) = code[i].jump_offset() else {
            continue;
        };
        let t = target(i, off);
        let dest = resolve(code, t);
        // Forward only: the register allocator finds loops by their
        // backward jumps, so those stay where codegen put them.
        if dest >= n || t <= i || dest <= i {
            continue;
        }
        if dest != t {
            code[i].set_jump_offset(offset_to(i, dest));
            changed = true;
        }
        if is_conditional(&code[i]) && i + 1 < n && resolve(code, i + 1) == dest {
            code[i] = Opcode::Jump {
                offset: offset_to(i, dest),
            };
            changed = true;
        }
        if matches!(code[i], Opcode::Jump { .. })
            && code[i + 1..dest].iter().all(|op| matches!(op, Opcode::Nop))
        {
            code[i] = Opcode::Nop;
            changed = true;
        }
    }
    changed
}

/// Thread jumps through branches that known constants decide.
///
/// From each instruction `p`, simulate forward through simple integer ops
/// and jumps with the constants known at `p`. If that reaches a conditional
/// branch the constants decide, and every register written on the way is
/// dead where the branch goes, replace `p` with a jump straight there.
///
/// Liveness is only computed once some path reaches a decided branch, so
/// functions with nothing to thread don't pay for it. It is computed on the
/// code as it is then; later rewrites only make registers dead sooner, so it
/// stays safe for the rest of the sweep.
fn thread(code: &mut [Opcode], opaque: &HashSet<usize>) -> bool {
    let starts = block_starts(code);
    let mut live: Option<Option<Liveness>> = None;
    let n = code.len();
    let mut k = Consts::new();
    let mut changed = false;
    for p in 0..n {
        if starts[p] {
            k.clear();
        }
        if let Some(dest) = simulate(code, p, &k, opaque, &mut live) {
            code[p] = Opcode::Jump {
                offset: offset_to(p, dest),
            };
            changed = true;
            // The rest of this block is now unreachable from here.
            k.clear();
            continue;
        }
        step(&code[p], &mut k, opaque, p);
    }
    changed
}

/// Where control from `p` can be sent directly, given constants `k` known
/// before `p`: see `thread`. `live` is computed on first use.
fn simulate(
    code: &[Opcode],
    p: usize,
    k: &Consts,
    opaque: &HashSet<usize>,
    live: &mut Option<Option<Liveness>>,
) -> Option<usize> {
    let n = code.len();
    // Values written along the path (None: written, value unknown), over
    // the block's constants `k`, which this leaves untouched.
    let mut over: HashMap<Reg, Option<i64>> = HashMap::new();
    let mut writes: Vec<Reg> = Vec::new();
    // Instructions the path executes, not counting Nops.
    let mut executed = 0usize;
    let mut pc = p;
    for _ in 0..MAX_THREAD_STEPS {
        if pc >= n {
            return None;
        }
        let get = |r: Reg| match over.get(&r) {
            Some(v) => *v,
            None => k.get(&r).copied(),
        };
        match code[pc] {
            Opcode::Nop => pc += 1,
            Opcode::Jump { offset } => {
                executed += 1;
                pc = target(pc, offset);
            }
            Opcode::LoadImm { dst, .. }
            | Opcode::Move { dst, .. }
            | Opcode::INeg { dst, .. }
            | Opcode::IAddImm { dst, .. }
            | Opcode::IAdd { dst, .. }
            | Opcode::ISub { dst, .. }
            | Opcode::ILt { dst, .. } => {
                let v = eval(&code[pc], get, opaque, pc);
                over.insert(dst, v);
                writes.push(dst);
                executed += 1;
                pc += 1;
            }
            Opcode::JumpIfZero { .. } | Opcode::JumpIfNotZero { .. } | Opcode::ILtJump { .. } => {
                let dest = decide(code, pc, get)?;
                // Forward only, as in `collapse_jumps`.
                if dest <= p || dest >= n {
                    return None;
                }
                // The rewrite leaves one Jump where the path ran `executed`
                // instructions plus this branch. Retargeting an existing
                // Jump always saves the branch; replacing a Nop with a Jump
                // only pays if the path did more than branch.
                match code[p] {
                    Opcode::Jump { offset } if target(p, offset) == dest => return None,
                    Opcode::Nop if executed == 0 => return None,
                    _ => {}
                }
                // Block starts as of now: earlier rewrites in this sweep
                // may have added jumps (and so block boundaries).
                let live = live.get_or_insert_with(|| Liveness::compute(code, &block_starts(code)));
                let live = live.as_ref()?;
                if writes.iter().any(|&r| r == 0 || live.live_at(dest, r)) {
                    return None;
                }
                return Some(dest);
            }
            _ => return None,
        }
    }
    None
}

/// Turn instructions no path from the entry reaches into `Nop`s.
fn remove_unreachable(code: &mut [Opcode]) -> bool {
    let n = code.len();
    let mut seen = vec![false; n];
    let mut stack = vec![0usize];
    let mut tmp = Vec::new();
    while let Some(i) = stack.pop() {
        if i >= n || seen[i] {
            continue;
        }
        seen[i] = true;
        successors(code, i, &mut tmp);
        stack.extend_from_slice(&tmp);
    }
    let mut changed = false;
    for i in 0..n {
        if !seen[i] && !matches!(code[i], Opcode::Nop) {
            code[i] = Opcode::Nop;
            changed = true;
        }
    }
    changed
}

/// Run constant folding, jump threading and cleanup until nothing changes.
/// `opaque` holds indices of `LoadImm`s whose values are placeholders that
/// get patched later (function and lambda references).
pub(crate) fn optimize(code: &mut Vec<Opcode>, opaque: &HashSet<usize>) {
    for _ in 0..4 {
        let mut changed = fold_constants(code, opaque);
        changed |= thread(code, opaque);
        changed |= collapse_jumps(code);
        changed |= remove_unreachable(code);
        if !changed {
            break;
        }
        for _ in 0..3 {
            crate::vm_optimize::dead_code_elimination(code);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// `r4 = if r1 < r2 { -1 } else { 1 }; if r4 < 0 { print(r_used) }`,
    /// where `r_used` is the register printed on the less-than path.
    fn tri_state(r_used: Reg) -> Vec<Opcode> {
        vec![
            Opcode::ILtJump {
                a: 1,
                b: 2,
                offset: 2,
            }, // 0: unless r1 < r2 goto 3
            Opcode::LoadImm { dst: 4, value: -1 }, // 1
            Opcode::Jump { offset: 1 },            // 2: goto 4
            Opcode::LoadImm { dst: 4, value: 1 },  // 3
            Opcode::LoadImm { dst: 5, value: 0 },  // 4
            Opcode::ILtJump {
                a: 4,
                b: 5,
                offset: 2,
            }, // 5: unless r4 < 0 goto 8
            Opcode::PrintI32 { src: r_used },      // 6
            Opcode::Jump { offset: 0 },            // 7
            Opcode::Return,                        // 8
        ]
    }

    #[test]
    fn threads_constant_arms_into_one_branch() {
        let mut code = tri_state(1);
        optimize(&mut code, &HashSet::new());
        assert_eq!(
            code,
            vec![
                Opcode::ILtJump {
                    a: 1,
                    b: 2,
                    offset: 7
                }, // unless r1 < r2 goto 8
                Opcode::Nop,
                Opcode::Nop,
                Opcode::Nop,
                Opcode::Nop,
                Opcode::Nop,
                Opcode::PrintI32 { src: 1 },
                Opcode::Nop,
                Opcode::Return,
            ]
        );
    }

    #[test]
    fn keeps_writes_that_are_live_at_the_destination() {
        // The less-than path prints r4, so its LoadImm must still run;
        // threading starts at the Jump after it instead, which skips only
        // the dead r5 and then falls straight through to the print.
        let mut code = tri_state(4);
        optimize(&mut code, &HashSet::new());
        assert_eq!(
            code[0],
            Opcode::ILtJump {
                a: 1,
                b: 2,
                offset: 7
            }
        );
        assert_eq!(code[1], Opcode::LoadImm { dst: 4, value: -1 });
        assert!(code[2..6].iter().all(|op| *op == Opcode::Nop));
        assert_eq!(code[6], Opcode::PrintI32 { src: 4 });
    }

    #[test]
    fn never_trusts_placeholder_loads() {
        // A LoadImm patched later (a function reference) has no known value.
        let mut code = tri_state(1);
        optimize(&mut code, &HashSet::from([1]));
        assert_eq!(code[1], Opcode::LoadImm { dst: 4, value: -1 });
        assert_eq!(
            code[5],
            Opcode::ILtJump {
                a: 4,
                b: 5,
                offset: 2
            }
        );
    }

    #[test]
    fn folds_with_i32_wraparound() {
        let min = i32::MIN as i64;
        let mut code = vec![
            Opcode::LoadImm { dst: 1, value: min },
            Opcode::INeg { dst: 2, src: 1 },
            Opcode::PrintI32 { src: 2 },
            Opcode::LoadImm { dst: 3, value: 1 },
            Opcode::ISub { dst: 4, a: 1, b: 3 },
            Opcode::PrintI32 { src: 4 },
            Opcode::IAdd { dst: 5, a: 4, b: 3 },
            Opcode::PrintI32 { src: 5 },
            Opcode::Return,
        ];
        optimize(&mut code, &HashSet::new());
        assert_eq!(code[1], Opcode::LoadImm { dst: 2, value: min });
        assert_eq!(
            code[4],
            Opcode::LoadImm {
                dst: 4,
                value: i32::MAX as i64
            }
        );
        assert_eq!(code[6], Opcode::LoadImm { dst: 5, value: min });
    }

    #[test]
    fn calls_forget_constants() {
        let mut code = vec![
            Opcode::LoadImm { dst: 1, value: 5 },
            Opcode::Call {
                func: 0,
                args_start: 0,
                arg_count: 0,
            },
            Opcode::INeg { dst: 2, src: 1 },
            Opcode::PrintI32 { src: 2 },
            Opcode::Return,
        ];
        optimize(&mut code, &HashSet::new());
        assert_eq!(code[2], Opcode::INeg { dst: 2, src: 1 });
    }

    #[test]
    fn leaves_backward_jumps_alone() {
        // A loop whose back edge lands on a branch that r1 = 0 decides.
        let mut code = vec![
            Opcode::LoadImm { dst: 1, value: 0 },      // 0
            Opcode::JumpIfZero { cond: 1, offset: 1 }, // 1: goto 3
            Opcode::PrintI32 { src: 1 },               // 2
            Opcode::PrintI32 { src: 2 },               // 3
            Opcode::LoadImm { dst: 1, value: 0 },      // 4
            Opcode::Jump { offset: -5 },               // 5: goto 1
        ];
        let before = code.clone();
        optimize(&mut code, &HashSet::new());
        assert_eq!(code[5], before[5]);
    }
}
