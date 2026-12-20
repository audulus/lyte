//! Peephole optimizer for VM bytecode.
//!
//! Runs as a post-pass on `Vec<Opcode>` after codegen, before execution.
//! Uses NOP replacement (not removal) so jump offsets stay valid.

use crate::vm::{Opcode, Reg};
use std::collections::{HashMap, HashSet};

/// Sentinel value for unassigned registers in mapping vectors.
const UNASSIGNED: Reg = Reg::MAX;

/// Collect all jump target indices in the code.
fn jump_targets(code: &[Opcode]) -> HashSet<usize> {
    let mut targets = HashSet::new();
    for (i, op) in code.iter().enumerate() {
        if let Some(off) = op.jump_offset() {
            let target = (i as i32 + 1 + off) as usize;
            targets.insert(target);
        }
    }
    targets
}

/// Find the number of virtual registers used in the code (max reg + 1).
fn num_vregs(code: &[Opcode]) -> usize {
    let mut max_r: Reg = 0;
    for op in code {
        if let Some(dst) = op.get_dst() {
            max_r = max_r.max(dst);
        }
        op.for_each_src(|r| {
            max_r = max_r.max(r);
        });
    }
    max_r as usize + 1
}

/// Result of register allocation.
pub struct Allocation {
    /// Number of physical registers used (r0..count).
    pub reg_count: u8,
    /// Virtual register → physical register (`UNASSIGNED` if unused).
    pub mapping: Vec<Reg>,
    /// 8-byte frame slots added for spilled registers. They sit right after
    /// the function's `local_slots`, and the register save area moves past
    /// them.
    pub spill_slots: u32,
    /// If spilling inserted instructions: the new index of each original
    /// instruction, for callers that recorded instruction indices to patch.
    pub index_map: Option<Vec<usize>>,
}

/// Phase 1: Peephole optimizations, then register allocation.
/// `local_slots` is the number of 8-byte variable slots in the frame;
/// spilled registers get slots after them. `opaque` holds the indices of
/// `LoadImm`s whose values are placeholders patched after optimization
/// (function and lambda references), so no pass may treat them as known.
pub fn optimize(
    code: &mut Vec<Opcode>,
    param_count: u8,
    local_slots: u32,
    opaque: &HashSet<usize>,
) -> Option<Allocation> {
    if code.is_empty() {
        return None;
    }
    // Run optimization passes iteratively until no more changes.
    for _ in 0..3 {
        move_forwarding(code);
        copy_propagation(code);
        redundant_local_addr(code);
        dead_code_elimination(code);
    }
    // Fuse LocalAddr+Load/Store into superinstructions (after all other opts)
    fuse_local_access(code);
    // Fuse PtrAddImm+Load/Store into offset-addressing superinstructions
    fuse_offset_access(code);
    // Fuse FMul+FAdd/FSub into FMulAdd/FMulSub/FNMulAdd (and f64 variants)
    fuse_multiply_add(code);
    // Fuse compare+branch into single instructions
    fuse_compare_branch(code);
    // Fold constants and thread jumps through branches they decide
    crate::vm_jump_thread::optimize(code, opaque);
    // Register allocation: compact register numbering via linear scan
    Some(allocate_registers(code, param_count, local_slots))
}

/// Dead code elimination: NOP any instruction that writes to a register
/// that is never read.
pub(crate) fn dead_code_elimination(code: &mut Vec<Opcode>) {
    let mut uses = compute_use_counts(code);
    // Register 0 is the implicit return value register — always considered live
    uses[0] = uses[0].saturating_add(1);
    for i in 0..code.len() {
        if let Some(dst) = code[i].get_dst() {
            if uses[dst as usize] == 0 {
                // Don't eliminate instructions with side effects
                match &code[i] {
                    Opcode::Call { .. }
                    | Opcode::CallIndirect { .. }
                    | Opcode::CallClosure { .. }
                    | Opcode::CallExtern { .. }
                    | Opcode::Store8 { .. }
                    | Opcode::Store32 { .. }
                    | Opcode::Store64 { .. }
                    | Opcode::Store8Off { .. }
                    | Opcode::Store32Off { .. }
                    | Opcode::Store64Off { .. }
                    | Opcode::MemCopy { .. }
                    | Opcode::MemZero { .. }
                    | Opcode::PrintI32 { .. }
                    | Opcode::PrintF32 { .. }
                    | Opcode::Assert { .. }
                    | Opcode::Putc { .. }
                    | Opcode::CheckIndex { .. }
                    | Opcode::CheckRequire { .. }
                    | Opcode::CheckNonZero { .. }
                    // The checked index ops trap on a bad index.
                    | Opcode::SliceLoad32Checked { .. }
                    | Opcode::ArrayIndexAddrChecked { .. }
                    | Opcode::SliceIndexAddrChecked { .. } => {}
                    _ => {
                        code[i] = Opcode::Nop;
                    }
                }
            }
        }
    }
}

/// Phase 2: Strip NOPs and adjust jump offsets. Call after all patching is done.
pub fn compact(code: &mut Vec<Opcode>) {
    strip_nops(code);
}

/// Pass 3: Remove all Nop instructions and adjust jump offsets.
fn strip_nops(code: &mut Vec<Opcode>) {
    let n = code.len();
    // Build a mapping from old index to new index
    let mut new_index = vec![0usize; n];
    let mut new_pos = 0usize;
    for i in 0..n {
        new_index[i] = new_pos;
        if !matches!(code[i], Opcode::Nop) {
            new_pos += 1;
        }
    }
    let new_len = new_pos;
    if new_len == n {
        return; // No Nops to strip
    }

    // Adjust jump offsets. Jump offset semantics: target = current_pos + 1 + offset
    for i in 0..n {
        if matches!(code[i], Opcode::Nop) {
            continue;
        }
        if let Some(offset) = code[i].jump_offset() {
            let old_target = (i as i32 + 1 + offset) as usize;
            let new_src = new_index[i] as i32;
            let new_tgt = new_index[old_target] as i32;
            code[i].set_jump_offset(new_tgt - new_src - 1);
        }
    }

    // Compact: remove Nops
    let mut write = 0;
    for read in 0..n {
        if !matches!(code[read], Opcode::Nop) {
            code[write] = code[read].clone();
            write += 1;
        }
    }
    code.truncate(new_len);
}

/// Count how many times each register is read as a source operand.
fn compute_use_counts(code: &[Opcode]) -> Vec<u32> {
    let n = num_vregs(code);
    let mut counts = vec![0u32; n];
    for op in code {
        op.for_each_src(|r| {
            counts[r as usize] += 1;
        });
    }
    counts
}

/// Pass 1: Move forwarding.
///
/// Pattern: instruction writes to R, next instruction is `Move { dst: D, src: R }`,
/// and R is only used by that Move. Rewrite the instruction to write to D directly
/// and NOP the Move.
fn move_forwarding(code: &mut [Opcode]) {
    let uses = compute_use_counts(code);

    // Count how many times each register is defined (written to).
    // If move_dst is defined more than once (e.g. from both branches of
    // an if-expression), forwarding is unsafe: it would cause one branch's
    // def to be lost when DCE removes the now-unused intermediate register.
    let n = num_vregs(code);
    let mut defs = vec![0u32; n];
    for op in code.iter() {
        if let Some(dst) = op.get_dst() {
            if (dst as usize) < n {
                defs[dst as usize] += 1;
            }
        }
    }

    for i in 0..code.len().saturating_sub(1) {
        if let Opcode::Move {
            dst: move_dst,
            src: move_src,
        } = code[i + 1]
        {
            // Never forward into r0. It is the return value register and is
            // clobbered by every Call instruction, so no variable should live
            // there across calls.
            if move_dst == 0 {
                continue;
            }
            // Check: instruction at i writes to move_src
            if let Some(prev_dst) = code[i].get_dst() {
                if prev_dst == move_src {
                    // Check: move_src is only read by this one Move
                    if uses[move_src as usize] == 1 {
                        // Don't forward if move_src has multiple definitions
                        // (e.g. if-expression result register written by both
                        // branches). The Move is a phi-like merge and must be
                        // preserved so all defs flow to move_dst.
                        if defs[move_src as usize] > 1 {
                            continue;
                        }
                        // Rewrite: make instruction i write to move_dst directly.
                        // Only eliminate the Move if set_dst succeeds (e.g. Call
                        // has an implicit dst that can't be changed).
                        if code[i].set_dst(move_dst) {
                            code[i + 1] = Opcode::Nop;
                        }
                    }
                }
            }
        }
    }
}

/// Copy propagation: for `Move { dst: D, src: S }`, replace reads of D with S
/// in subsequent instructions, then NOP the Move when all uses are propagated.
///
/// Mechanically derived from `proofs/CopyPropagation.v`, Theorem
/// `copy_propagation_correct`. Each precondition check and rewrite step
/// corresponds to a named component in the proof:
///
///   (P1) D ≠ S                — self-moves are no-ops
///   (P2) D ≠ 0                — never clobber the return register
///   (P3) not_written_in D     — defs[D] == 1 (only the Move defines D)
///   (P4) not_written_in S     — stop propagation when S is clobbered
///   (P5) opaque_safe D        — stop before Call/SaveRegs/RestoreRegs
///                               (Opaque instructions whose args_start denotes
///                               a contiguous register range — substituting one
///                               register would shift the entire range)
///   [subst_src_instr D S]     — replace_src_reg(D, S) on each instruction
///   [Opaque unchanged]        — break before Call/SaveRegs/RestoreRegs
///   [Nop]                     — code[i] = Opcode::Nop
///
/// This catches cases move_forwarding misses (e.g., after Call, whose dst
/// can't be redirected).
fn copy_propagation(code: &mut [Opcode]) {
    let targets = jump_targets(code);
    let uses = compute_use_counts(code);

    // [P3] Count definitions per register. D must have exactly one def (the Move).
    let n = num_vregs(code);
    let mut defs = vec![0u32; n];
    for op in code.iter() {
        if let Some(dst) = op.get_dst() {
            if (dst as usize) < n {
                defs[dst as usize] += 1;
            }
        }
    }

    for i in 0..code.len() {
        if let Opcode::Move { dst: d, src: s } = code[i] {
            // [P1] D ≠ S
            if d == s {
                continue;
            }
            // [P2] D ≠ 0
            if d == 0 {
                continue;
            }
            // [P3] not_written_in D rest: D has exactly one definition (this Move)
            if defs[d as usize] != 1 {
                continue;
            }

            // [subst_src D S rest]: replace reads of D with S in subsequent
            // instructions within the basic block.
            let mut propagated = 0u32;
            for j in (i + 1)..code.len() {
                // Basic block boundary — the proof assumes sequential flow.
                if targets.contains(&j) {
                    break;
                }

                // [P5] opaque_safe D: stop before Opaque instructions.
                // Call/CallIndirect/CallClosure have args_start denoting a
                // contiguous register range — substituting one register would
                // shift the entire range. SaveRegs/RestoreRegs have similar
                // range semantics. The proof models these as Opaque.
                match code[j] {
                    Opcode::Call { .. }
                    | Opcode::CallIndirect { .. }
                    | Opcode::CallClosure { .. }
                    | Opcode::CallExtern { .. }
                    | Opcode::SaveRegs { .. }
                    | Opcode::RestoreRegs { .. } => break,
                    _ => {}
                }

                // Count source operand slots that reference D (before replacing).
                code[j].for_each_src(|r| {
                    if r == d {
                        propagated += 1;
                    }
                });

                // [subst_src_instr D S]: replace reads of D with S.
                code[j].replace_src_reg(d, s);

                // [P4] not_written_in S rest: stop if S is clobbered.
                // Also stop if D is somehow written (defensive; shouldn't
                // happen with defs[D]==1).
                if let Some(dst) = code[j].get_dst() {
                    if dst == s || dst == d {
                        break;
                    }
                }

                // Stop at control flow (branches leave the basic block).
                match code[j] {
                    Opcode::Jump { .. }
                    | Opcode::JumpIfZero { .. }
                    | Opcode::JumpIfNotZero { .. }
                    | Opcode::ILtJump { .. }
                    | Opcode::FLtJump { .. } => break,
                    _ => {}
                }
            }

            // [Nop]: only NOP the Move if ALL uses of D were propagated.
            // If some uses are beyond the basic block or after S is clobbered,
            // the Move must be preserved.
            if propagated >= uses[d as usize] {
                code[i] = Opcode::Nop;
            }
        }
    }
}

/// Pass 2: Redundant LocalAddr elimination.
///
/// Within a basic block, if the same slot is loaded into a different register,
/// rewrite downstream users to reference the original register and NOP the
/// duplicate LocalAddr.
fn redundant_local_addr(code: &mut [Opcode]) {
    let targets = jump_targets(code);

    // Track slot → register that holds its address
    // Key: slot, Value: register
    let mut slot_reg: std::collections::HashMap<u32, Reg> = std::collections::HashMap::new();

    for i in 0..code.len() {
        // Clear tracking at jump targets (control flow merge point)
        if targets.contains(&i) {
            slot_reg.clear();
        }

        match code[i] {
            Opcode::LocalAddr { dst, slot } => {
                if let Some(&existing_reg) = slot_reg.get(&slot) {
                    // Same slot already in existing_reg. Rewrite users of dst
                    // to use existing_reg instead, then NOP this instruction.
                    let old_reg = dst;
                    replace_reg_uses_until_clobber(code, i + 1, old_reg, existing_reg, &targets);
                    code[i] = Opcode::Nop;
                } else {
                    slot_reg.insert(slot, dst);
                }
            }
            // Instructions that can clobber registers: clear tracking
            Opcode::Call { .. }
            | Opcode::CallIndirect { .. }
            | Opcode::CallClosure { .. }
            | Opcode::CallExtern { .. }
            | Opcode::SaveRegs { .. }
            | Opcode::RestoreRegs { .. } => {
                slot_reg.clear();
            }
            // Jumps: clear tracking (we're leaving this basic block)
            Opcode::Jump { .. }
            | Opcode::JumpIfZero { .. }
            | Opcode::JumpIfNotZero { .. }
            | Opcode::ILtJump { .. }
            | Opcode::FLtJump { .. } => {
                slot_reg.clear();
            }
            // If something else writes to a register that's tracked, invalidate
            _ => {
                if let Some(dst) = code[i].get_dst() {
                    slot_reg.retain(|_, &mut reg| reg != dst);
                }
            }
        }
    }
}

/// Replace reads of `old_reg` with `new_reg` in instructions starting from `start`,
/// stopping at control flow boundaries or when `new_reg` is clobbered.
fn replace_reg_uses_until_clobber(
    code: &mut [Opcode],
    start: usize,
    old_reg: Reg,
    new_reg: Reg,
    targets: &HashSet<usize>,
) {
    for i in start..code.len() {
        // Stop at control flow boundaries
        if targets.contains(&i) {
            break;
        }
        match &code[i] {
            Opcode::Jump { .. }
            | Opcode::JumpIfZero { .. }
            | Opcode::JumpIfNotZero { .. }
            | Opcode::ILtJump { .. }
            | Opcode::FLtJump { .. }
            | Opcode::SaveRegs { .. }
            | Opcode::RestoreRegs { .. } => break,
            // For Call/CallIndirect/CallClosure/CallExtern: replace in the args range, then stop.
            Opcode::Call { .. }
            | Opcode::CallIndirect { .. }
            | Opcode::CallClosure { .. }
            | Opcode::CallExtern { .. } => {
                code[i].replace_src_reg(old_reg, new_reg);
                break;
            }
            _ => {}
        }
        // Replace reads of old_reg with new_reg
        code[i].replace_src_reg(old_reg, new_reg);
        // Stop if either register gets clobbered (the replacement is only
        // valid while old_reg still holds the LocalAddr value and new_reg
        // still holds the same address).
        if let Some(dst) = code[i].get_dst() {
            if dst == new_reg || dst == old_reg {
                break;
            }
        }
    }
}

/// Fuse LocalAddr + Load32 → LoadSlot32, LocalAddr + Store32 → StoreSlot32.
///
/// Pattern: `LocalAddr { dst: A, slot: S }` followed by `Load32 { dst: B, addr: A }`
/// where A is only used by the Load32. Fuse into `LoadSlot32 { dst: B, slot: S }`.
/// Similarly for Store32.
fn fuse_local_access(code: &mut Vec<Opcode>) {
    let uses = compute_use_counts(code);

    for i in 0..code.len().saturating_sub(1) {
        if let Opcode::LocalAddr {
            dst: addr_reg,
            slot,
        } = code[i]
        {
            // Only fuse if the address register is used exactly once (by the next instruction)
            if uses[addr_reg as usize] != 1 {
                continue;
            }
            // The fused ops encode the slot in 16 bits; leave far slots unfused.
            if slot > u16::MAX as u32 {
                continue;
            }
            let slot = slot as u16;
            match code[i + 1] {
                Opcode::Load32 { dst, addr } if addr == addr_reg => {
                    code[i] = Opcode::LoadSlot32 { dst, slot };
                    code[i + 1] = Opcode::Nop;
                }
                Opcode::Store32 { addr, src } if addr == addr_reg => {
                    code[i] = Opcode::StoreSlot32 { slot, src };
                    code[i + 1] = Opcode::Nop;
                }
                _ => {}
            }
        }
    }
}

/// Fuse PtrAddImm + Load32/Store32 into Load32Off/Store32Off.
///
/// Pattern: `PtrAddImm { dst: A, src: B, imm: N }` followed by `Store32 { addr: A, src: V }`
/// where A is only used by the Store32. Fuse into `Store32Off { base: B, offset: N, src: V }`.
/// Similarly for Load32, Load64, Store64, etc.
fn fuse_offset_access(code: &mut Vec<Opcode>) {
    let uses = compute_use_counts(code);

    for i in 0..code.len().saturating_sub(1) {
        if let Opcode::PtrAddImm {
            dst: addr_reg,
            src: base,
            imm,
        } = code[i]
        {
            // Only fuse if the computed address register is used exactly once
            if uses[addr_reg as usize] != 1 {
                continue;
            }
            let offset = imm as i32;
            match code[i + 1] {
                Opcode::Store32 { addr, src } if addr == addr_reg => {
                    code[i] = Opcode::Store32Off { base, offset, src };
                    code[i + 1] = Opcode::Nop;
                }
                Opcode::Store64 { addr, src } if addr == addr_reg => {
                    code[i] = Opcode::Store64Off { base, offset, src };
                    code[i + 1] = Opcode::Nop;
                }
                Opcode::Store8 { addr, src } if addr == addr_reg => {
                    code[i] = Opcode::Store8Off { base, offset, src };
                    code[i + 1] = Opcode::Nop;
                }
                Opcode::Load32 { dst, addr } if addr == addr_reg => {
                    code[i] = Opcode::Load32Off { dst, base, offset };
                    code[i + 1] = Opcode::Nop;
                }
                Opcode::Load64 { dst, addr } if addr == addr_reg => {
                    code[i] = Opcode::Load64Off { dst, base, offset };
                    code[i + 1] = Opcode::Nop;
                }
                _ => {}
            }
        }
    }
}

/// Fuse FMul + FAdd/FSub into FMulAdd/FMulSub (and f64 variants).
///
/// Patterns (T must be single-use and not a jump target):
///   FMul { dst: T, a, b } + FAdd { dst: D, a: X, b: T } → FMulAdd { dst: D, a, b, c: X }
///   FMul { dst: T, a, b } + FAdd { dst: D, a: T, b: X } → FMulAdd { dst: D, a, b, c: X }
///   FMul { dst: T, a, b } + FSub { dst: D, a: X, b: T } → FMulSub { dst: D, a, b, c: X }  (X - a*b)
///   (Same patterns for DMul + DAdd/DSub → DMulAdd/DMulSub)
fn fuse_multiply_add(code: &mut Vec<Opcode>) {
    let uses = compute_use_counts(code);
    let targets = jump_targets(code);

    for i in 0..code.len().saturating_sub(1) {
        if targets.contains(&(i + 1)) {
            continue;
        }
        match code[i] {
            Opcode::FMul { dst: t, a, b } if uses[t as usize] == 1 => {
                match code[i + 1] {
                    Opcode::FAdd { dst: d, a: x, b: y } if y == t => {
                        code[i] = Opcode::FMulAdd { dst: d, a, b, c: x };
                        code[i + 1] = Opcode::Nop;
                    }
                    Opcode::FAdd { dst: d, a: x, b: y } if x == t => {
                        code[i] = Opcode::FMulAdd { dst: d, a, b, c: y };
                        code[i + 1] = Opcode::Nop;
                    }
                    Opcode::FSub { dst: d, a: x, b: y } if x == t => {
                        // D = T - Y = a*b - Y → FMulSub { dst: D, a, b, c: Y }
                        code[i] = Opcode::FMulSub { dst: d, a, b, c: y };
                        code[i + 1] = Opcode::Nop;
                    }
                    Opcode::FSub { dst: d, a: x, b: y } if y == t => {
                        // D = X - T = X - a*b → FNMulAdd { dst: D, a, b, c: X }
                        code[i] = Opcode::FNMulAdd { dst: d, a, b, c: x };
                        code[i + 1] = Opcode::Nop;
                    }
                    _ => {}
                }
            }
            Opcode::DMul { dst: t, a, b } if uses[t as usize] == 1 => {
                match code[i + 1] {
                    Opcode::DAdd { dst: d, a: x, b: y } if y == t => {
                        code[i] = Opcode::DMulAdd { dst: d, a, b, c: x };
                        code[i + 1] = Opcode::Nop;
                    }
                    Opcode::DAdd { dst: d, a: x, b: y } if x == t => {
                        code[i] = Opcode::DMulAdd { dst: d, a, b, c: y };
                        code[i + 1] = Opcode::Nop;
                    }
                    Opcode::DSub { dst: d, a: x, b: y } if x == t => {
                        // D = T - Y = a*b - Y → DMulSub { dst: D, a, b, c: Y }
                        code[i] = Opcode::DMulSub { dst: d, a, b, c: y };
                        code[i + 1] = Opcode::Nop;
                    }
                    Opcode::DSub { dst: d, a: x, b: y } if y == t => {
                        // D = X - T = X - a*b → DNMulAdd { dst: D, a, b, c: X }
                        code[i] = Opcode::DNMulAdd { dst: d, a, b, c: x };
                        code[i + 1] = Opcode::Nop;
                    }
                    _ => {}
                }
            }
            _ => {}
        }
    }
}

/// Fuse compare + branch into single superinstructions.
///
/// Patterns:
///   ILt { dst, a, b } + JumpIfZero { cond: dst, offset } → ILtJump { a, b, offset }
///   FLt { dst, a, b } + JumpIfZero { cond: dst, offset } → FLtJump { a, b, offset }
fn fuse_compare_branch(code: &mut Vec<Opcode>) {
    let uses = compute_use_counts(code);

    // Don't fuse if the JumpIfZero is a jump target, because another path
    // can reach it without executing the preceding compare.
    let targets = jump_targets(code);

    for i in 0..code.len().saturating_sub(1) {
        // Don't fuse if the JumpIfZero at i+1 is a jump target.
        if targets.contains(&(i + 1)) {
            continue;
        }
        match code[i] {
            Opcode::ILt { dst, a, b } => {
                if uses[dst as usize] == 1 {
                    if let Opcode::JumpIfZero { cond, offset } = code[i + 1] {
                        if cond == dst {
                            // offset was relative to JumpIfZero (i+1), now relative to ILt (i)
                            code[i] = Opcode::ILtJump {
                                a,
                                b,
                                offset: offset + 1,
                            };
                            code[i + 1] = Opcode::Nop;
                        }
                    }
                }
            }
            Opcode::FLt { dst, a, b } => {
                if uses[dst as usize] == 1 {
                    if let Opcode::JumpIfZero { cond, offset } = code[i + 1] {
                        if cond == dst {
                            code[i] = Opcode::FLtJump {
                                a,
                                b,
                                offset: offset + 1,
                            };
                            code[i + 1] = Opcode::Nop;
                        }
                    }
                }
            }
            _ => {}
        }
    }
}

/// Compute live ranges for all virtual registers.
/// Returns (def_point, last_use, is_used) vectors indexed by register number.
fn compute_live_ranges(code: &[Opcode]) -> (Vec<u32>, Vec<u32>, Vec<bool>) {
    let n = num_vregs(code);
    let mut def_point = vec![u32::MAX; n];
    let mut last_use = vec![0u32; n];
    let mut is_used = vec![false; n];

    for (i, op) in code.iter().enumerate() {
        let i = i as u32;
        if let Some(dst) = op.get_dst() {
            let d = dst as usize;
            if def_point[d] == u32::MAX {
                def_point[d] = i;
            }
            // Extend range to cover all definitions. A later write to this
            // register still occupies the physical register, so it must not
            // be reused by another virtual register before the last write.
            last_use[d] = last_use[d].max(i);
            is_used[d] = true;
        }
        op.for_each_src(|r| {
            let u = r as usize;
            last_use[u] = last_use[u].max(i);
            is_used[u] = true;
            if def_point[u] == u32::MAX {
                def_point[u] = 0;
            }
        });
        // A scalar return's epilogue, `RestoreRegs { start_reg: 1 }` then
        // `Return`, implicitly reads r0: it skips r0 because r0 carries the
        // result. Without this, a function whose result is its first
        // parameter, already in r0, has no visible read of r0 after entry,
        // and r0 gets handed to another register before the return (#149).
        // Pointer returns restore from r0, so r0 isn't live there.
        if matches!(op, Opcode::RestoreRegs { start_reg: 1, .. }) {
            last_use[0] = last_use[0].max(i);
            is_used[0] = true;
            if def_point[0] == u32::MAX {
                def_point[0] = 0;
            }
        }
    }

    // Extend live ranges through loops (backward jumps).
    for (i, op) in code.iter().enumerate() {
        if let Some(off) = op.jump_offset() {
            let target = (i as i32 + 1 + off) as u32;
            let i = i as u32;
            if target <= i {
                let loop_start = target;
                let loop_end = i;
                for r in 0..n {
                    if !is_used[r] {
                        continue;
                    }
                    if def_point[r] < loop_start
                        && last_use[r] >= loop_start
                        && last_use[r] <= loop_end
                    {
                        last_use[r] = loop_end;
                    }
                    if def_point[r] >= loop_start
                        && def_point[r] <= loop_end
                        && last_use[r] >= loop_start
                        && last_use[r] <= loop_end
                    {
                        for j in loop_start..def_point[r] {
                            if code[j as usize].reads_reg(r as Reg) {
                                def_point[r] = loop_start;
                                last_use[r] = loop_end;
                                break;
                            }
                        }
                    }
                }
            }
        }
    }

    (def_point, last_use, is_used)
}

/// Copy coalescing: merge virtual registers connected by Move instructions
/// when their live ranges don't interfere. This eliminates moves and reduces
/// register pressure. Runs as a pre-pass before linear scan allocation.
fn copy_coalesce(code: &mut [Opcode], param_count: u8) {
    let n = num_vregs(code);
    // Union-find for register coalescing.
    let mut parent: Vec<Reg> = (0..n as Reg).collect();

    fn find(parent: &mut [Reg], mut x: Reg) -> Reg {
        while parent[x as usize] != x {
            parent[x as usize] = parent[parent[x as usize] as usize]; // path compression
            x = parent[x as usize];
        }
        x
    }

    fn union(parent: &mut [Reg], a: Reg, b: Reg) {
        // Prefer lower-numbered register as representative (keeps reg 0 as itself).
        let ra = find(parent, a);
        let rb = find(parent, b);
        if ra != rb {
            if ra < rb {
                parent[rb as usize] = ra;
            } else {
                parent[ra as usize] = rb;
            }
        }
    }

    // Don't coalesce registers used as call arguments (contiguity requirement).
    let mut call_arg_reg = vec![false; n];
    for op in code.iter() {
        let (args_start, arg_count) = match op {
            Opcode::Call {
                args_start,
                arg_count,
                ..
            } => (*args_start, *arg_count),
            Opcode::CallIndirect {
                args_start,
                arg_count,
                ..
            } => (*args_start, *arg_count),
            Opcode::CallClosure {
                args_start,
                arg_count,
                ..
            } => (*args_start, *arg_count),
            Opcode::CallExtern {
                args_start,
                arg_count,
                ..
            } => (*args_start, *arg_count),
            _ => continue,
        };
        for r in args_start..(args_start + arg_count as Reg) {
            call_arg_reg[r as usize] = true;
        }
    }

    // Iterate coalescing until no more merges.
    // Coalesce one pair per pass (recompute live ranges each time for safety).
    for _ in 0..64 {
        let (def_point, last_use, is_used) = compute_live_ranges(code);
        let mut coalesced = false;

        for i in 0..code.len() {
            if let Opcode::Move { dst, src } = code[i] {
                if dst == src {
                    code[i] = Opcode::Nop;
                    coalesced = true;
                    break;
                }

                let d = dst as usize;
                let s = src as usize;
                if !is_used[d] || !is_used[s] {
                    continue;
                }
                // Skip registers involved in call arguments.
                if call_arg_reg[d] || call_arg_reg[s] {
                    continue;
                }
                // Never coalesce into r0. It is the return value register
                // and is clobbered by every Call instruction.
                if dst == 0 || src == 0 {
                    continue;
                }
                // Don't coalesce parameter copies: Move { dst: D, src: param_reg }.
                // The src register is the physical parameter position at function entry.
                // Coalescing would eliminate the copy, leaving the value stranded in
                // the parameter register when regalloc maps the vreg elsewhere.
                if src < param_count as Reg {
                    continue;
                }

                let d_def = def_point[d];
                let s_end = last_use[s].max(def_point[s]);
                let move_point = i as u32;

                // Conservative: only coalesce when src dies at the move and
                // dst is first defined at the move. This guarantees no interference.
                let src_dies_here = s_end == move_point;
                let dst_born_here = d_def == move_point;
                let can_coalesce = src_dies_here && dst_born_here;

                if can_coalesce {
                    union(&mut parent, dst, src);
                    let rep = find(&mut parent, dst);
                    for op in code.iter_mut() {
                        rewrite_coalesced_reg(op, dst, rep);
                        rewrite_coalesced_reg(op, src, rep);
                    }
                    code[i] = Opcode::Nop;
                    coalesced = true;
                    break; // Restart with fresh live ranges
                }
            }
        }
        if !coalesced {
            break;
        }
    }
}

/// Rewrite all occurrences of `old` register to `new` in an instruction.
fn rewrite_coalesced_reg(op: &mut Opcode, old: Reg, new: Reg) {
    if old == new {
        return;
    }
    // Rewrite dst
    match op {
        Opcode::Move { dst, src } => {
            if *dst == old {
                *dst = new;
            }
            if *src == old {
                *src = new;
            }
        }
        _ => {
            if let Some(d) = op.get_dst() {
                if d == old {
                    op.set_dst(new);
                }
            }
            op.replace_src_reg(old, new);
        }
    }
}

/// Register allocation for a function with no variable slots (unit tests).
#[cfg(test)]
fn register_allocation(code: &mut Vec<Opcode>, param_count: u8) -> (u8, Vec<Reg>) {
    let alloc = allocate_registers(code, param_count, 0);
    (alloc.reg_count, alloc.mapping)
}

/// Physical registers kept free when choosing how much to spill, for the
/// short-lived registers that spill code itself loads and stores through.
const SPILL_RESERVE: usize = 16;

/// Linear scan register allocation with spilling.
///
/// Maps virtual registers (0..N, potentially sparse and high-numbered) to
/// compacted physical registers (0..M where M << N). This reduces SaveRegs
/// count and improves cache utilization of the register file.
///
/// The VM has 256 registers. When a function needs more, some virtual
/// registers are spilled to frame slots (see `spill_vregs`) and allocation
/// is retried. Functions that fit are allocated exactly as without
/// spilling.
fn allocate_registers(code: &mut Vec<Opcode>, param_count: u8, local_slots: u32) -> Allocation {
    if code.is_empty() {
        return Allocation {
            reg_count: 0,
            mapping: Vec::new(),
            spill_slots: 0,
            index_map: None,
        };
    }

    // Pre-pass: copy coalescing to eliminate moves.
    copy_coalesce(code, param_count);

    // Registers created by spill code: already as short-lived as possible.
    let mut spill_temps: HashSet<Reg> = HashSet::new();
    let mut spill_slots: u32 = 0;
    let mut index_map: Option<Vec<usize>> = None;
    loop {
        match try_assign(code, param_count, &spill_temps) {
            Ok((new_count, mapping)) => {
                // Patch SaveRegs/RestoreRegs BEFORE rewriting (start_reg still has
                // virtual numbers). The save area moves past the spill slots.
                let shift = spill_slots * 8;
                for op in code.iter_mut() {
                    match op {
                        Opcode::SaveRegs { count, slot, .. } => {
                            *count = new_count;
                            *slot += shift;
                        }
                        Opcode::RestoreRegs {
                            start_reg,
                            count,
                            slot,
                        } => {
                            if *start_reg == 1 {
                                *count = if new_count > 1 { new_count - 1 } else { 0 };
                            } else {
                                *count = new_count;
                            }
                            *slot += shift;
                        }
                        _ => {}
                    }
                }

                // Rewrite all instructions with the new register mapping.
                for op in code.iter_mut() {
                    op.rewrite_regs(&mapping);
                }

                return Allocation {
                    reg_count: new_count,
                    mapping,
                    spill_slots,
                    index_map,
                };
            }
            Err(to_spill) => {
                let first_slot = local_slots
                    .checked_add(spill_slots)
                    .expect("VM frame slots exceed u32");
                let moved = spill_vregs(code, &to_spill, first_slot, &mut spill_temps);
                index_map = Some(match index_map {
                    Some(map) => map.into_iter().map(|i| moved[i]).collect(),
                    None => moved,
                });
                spill_slots += to_spill.len() as u32;
            }
        }
    }
}

/// Virtual registers that must stay in registers: r0 (return value), the
/// parameters (which arrive in r0..param_count), call arguments (which
/// must sit in a contiguous register block at the call), sources of
/// `ReturnReg` (which run after `RestoreRegs`, when a spill load would
/// clobber a restored caller register), and spill temporaries.
fn unspillable_vregs(code: &[Opcode], n: usize, param_count: u8, spill_temps: &HashSet<Reg>) -> Vec<bool> {
    let mut keep = vec![false; n];
    for r in 0..(param_count as usize).max(1).min(n) {
        keep[r] = true;
    }
    for &t in spill_temps {
        if (t as usize) < n {
            keep[t as usize] = true;
        }
    }
    for op in code {
        let args = match op {
            Opcode::Call {
                args_start,
                arg_count,
                ..
            }
            | Opcode::CallIndirect {
                args_start,
                arg_count,
                ..
            }
            | Opcode::CallClosure {
                args_start,
                arg_count,
                ..
            }
            | Opcode::CallExtern {
                args_start,
                arg_count,
                ..
            } => Some((*args_start as usize, *arg_count as usize)),
            Opcode::ReturnReg { src } => Some((*src as usize, 1)),
            _ => None,
        };
        if let Some((start, count)) = args {
            for r in start..(start + count).min(n) {
                keep[r] = true;
            }
        }
    }
    keep
}

/// Chooses registers to spill when `live` (virtual registers live at the
/// point where allocation failed) needs `live.len()` registers but only
/// `budget` remain. Spills the longest-lived spillable ones, enough to fit
/// with `SPILL_RESERVE` registers to spare for the spill code's own
/// temporaries.
fn choose_spills(
    mut live: Vec<Reg>,
    budget: usize,
    def_point: &[u32],
    last_use: &[u32],
    keep: &[bool],
) -> Vec<Reg> {
    // Unspillable registers still take room, so count them in what's needed.
    let needed = (live.len() + SPILL_RESERVE).saturating_sub(budget).max(1);
    live.retain(|&r| !keep[r as usize]);
    live.sort_by_key(|&r| {
        let r = r as usize;
        std::cmp::Reverse(last_use[r].saturating_sub(def_point[r]))
    });
    live.truncate(needed);
    assert!(
        !live.is_empty(),
        "register allocation: out of registers and nothing left to spill"
    );
    live
}

/// Rewrites `code` so each register in `vregs` lives in an 8-byte frame
/// slot (`first_slot`, `first_slot + 1`, ...) instead of a register. Every
/// read loads the slot into a fresh register just before the instruction;
/// every write goes to a fresh register that is stored to the slot just
/// after. Jump offsets are fixed up so jumps land on the inserted loads.
/// The fresh registers are added to `temps`. Returns the new index of each
/// original instruction.
fn spill_vregs(
    code: &mut Vec<Opcode>,
    vregs: &[Reg],
    first_slot: u32,
    temps: &mut HashSet<Reg>,
) -> Vec<usize> {
    let mut slot_of: HashMap<Reg, u32> = HashMap::new();
    for (k, &v) in vregs.iter().enumerate() {
        slot_of.insert(v, first_slot + k as u32);
    }
    let mut next_vreg = num_vregs(code);
    let mut fresh = |temps: &mut HashSet<Reg>| -> Reg {
        assert!(
            next_vreg <= Reg::MAX as usize - 1,
            "register allocation: too many virtual registers to spill"
        );
        let r = next_vreg as Reg;
        next_vreg += 1;
        temps.insert(r);
        r
    };

    let old = std::mem::take(code);
    // group_start[i] = new index of the first instruction emitted for old
    // instruction i (its spill loads, if any).
    let mut group_start = Vec::with_capacity(old.len() + 1);
    // new_index[i] = new index of old instruction i itself.
    let mut new_index = Vec::with_capacity(old.len());
    for op in old.iter() {
        group_start.push(code.len());
        let mut op = *op;

        // Reads: load each spilled source into a fresh register.
        let mut srcs = Vec::new();
        op.for_each_src(|r| {
            if slot_of.contains_key(&r) && !srcs.contains(&r) {
                srcs.push(r);
            }
        });
        for v in srcs {
            let t = fresh(temps);
            code.push(Opcode::LocalAddr {
                dst: t,
                slot: slot_of[&v],
            });
            code.push(Opcode::Load64 { dst: t, addr: t });
            op.replace_src_reg(v, t);
        }
        // A source the rename missed would read a register that no longer
        // holds the value: fail loudly instead of miscompiling.
        op.for_each_src(|r| {
            assert!(
                !slot_of.contains_key(&r),
                "spilling r{} left {:?} reading it",
                r,
                op
            );
        });

        // Write: define a fresh register and store it after.
        let store = match op.get_dst() {
            Some(d) if slot_of.contains_key(&d) => {
                let t = fresh(temps);
                assert!(op.set_dst(t), "spilled destination could not be redirected");
                Some((t, slot_of[&d]))
            }
            _ => None,
        };

        new_index.push(code.len());
        code.push(op);
        if let Some((t, slot)) = store {
            let addr = fresh(temps);
            code.push(Opcode::LocalAddr { dst: addr, slot });
            code.push(Opcode::Store64 { addr, src: t });
        }
    }
    group_start.push(code.len());

    // Fix jump offsets: a jump to old instruction t now goes to the start
    // of t's group, so t's spill loads run first.
    for (i, op) in old.iter().enumerate() {
        let Some(offset) = op.jump_offset() else {
            continue;
        };
        let target = (i as i32 + 1 + offset) as usize;
        let at = new_index[i];
        let new_offset = group_start[target] as i32 - (at as i32 + 1);
        code[at].set_jump_offset(new_offset);
    }
    new_index
}

/// One linear-scan pass. Returns the register count and mapping, or the
/// virtual registers to spill if the function needs more than 256.
fn try_assign(
    code: &[Opcode],
    param_count: u8,
    spill_temps: &HashSet<Reg>,
) -> Result<(u8, Vec<Reg>), Vec<Reg>> {
    let n = num_vregs(code);
    let keep = unspillable_vregs(code, n, param_count, spill_temps);

    // Step 1: Find live ranges.
    let (def_point, last_use, is_used) = compute_live_ranges(code);

    // Step 3: Build sorted interval list.
    let mut intervals: Vec<(Reg, u32, u32)> = Vec::new(); // (vreg, start, end)
    for r in 0..n {
        if is_used[r] {
            let start = def_point[r];
            let end = last_use[r].max(start);
            intervals.push((r as Reg, start, end));
        }
    }
    intervals.sort_by_key(|&(_, start, end)| (start, end));

    // Step 3.5a: Pin registers that are live across calls.
    // Calls clobber all low registers (callee uses its own register range from 0).
    // Registers that span calls must keep their original (high) virtual register numbers
    // to avoid conflicts with callee registers.
    let mut pinned = vec![false; n];
    for (i, op) in code.iter().enumerate() {
        let is_call = matches!(
            op,
            Opcode::Call { .. }
                | Opcode::CallIndirect { .. }
                | Opcode::CallClosure { .. }
                | Opcode::CallExtern { .. }
        );
        if !is_call {
            continue;
        }
        let i = i as u32;
        for r in 0..n {
            if is_used[r] && def_point[r] < i && last_use[r] > i {
                pinned[r] = true;
            }
        }
    }

    // Step 3.5b: Identify call argument groups that must be contiguous.
    // Map vreg → (group_start_vreg, offset_in_group).
    let mut call_group: Vec<Option<(Reg, u8)>> = vec![None; n];
    for op in code.iter() {
        let (args_start, arg_count) = match op {
            Opcode::Call {
                args_start,
                arg_count,
                ..
            } => (*args_start, *arg_count),
            Opcode::CallIndirect {
                args_start,
                arg_count,
                ..
            } => (*args_start, *arg_count),
            Opcode::CallClosure {
                args_start,
                arg_count,
                ..
            } => (*args_start, *arg_count),
            Opcode::CallExtern {
                args_start,
                arg_count,
                ..
            } => (*args_start, *arg_count),
            _ => continue,
        };
        if arg_count >= 2 {
            for offset in 0..arg_count {
                let vreg = args_start + offset as Reg;
                call_group[vreg as usize] = Some((args_start, offset));
            }
        }
    }

    // Step 3.5c: Build register hints from remaining Move instructions.
    // If Move { dst: D, src: S } exists, hint that D should use the same preg as S.
    let mut hint: Vec<Reg> = vec![UNASSIGNED; n]; // vreg -> hinted vreg
    for op in code.iter() {
        if let Opcode::Move { dst, src } = op {
            if *dst != *src && !pinned[*dst as usize] && !pinned[*src as usize] {
                hint[*dst as usize] = *src;
            }
        }
    }

    // Step 4: Linear scan — assign physical registers.
    let mut mapping = vec![UNASSIGNED; n]; // vreg -> preg (UNASSIGNED = not yet assigned)
                                           // Track which physical registers are free. Use a simple bitset.
    let mut preg_free = [true; 256];
    // Active intervals sorted by end point: (end, vreg, preg)
    let mut active: Vec<(u32, Reg, u8)> = Vec::new();

    // Pin virtual register 0 to physical register 0 (implicit return value).
    if is_used[0] {
        mapping[0] = 0;
        preg_free[0] = false;
        let end = last_use[0].max(def_point[0]);
        active.push((end, 0, 0));
    }

    // Pin remaining parameter registers to themselves. The calling convention
    // requires r0..param_count-1 to hold the function's parameters at entry.
    for p in 1..(param_count as usize).min(n) {
        if is_used[p] {
            mapping[p] = p as Reg;
            preg_free[p] = false;
            let end = last_use[p].max(def_point[p]);
            active.push((end, p as Reg, p as u8));
        }
    }

    // Cross-call registers will be assigned after the main allocation (see below).

    for &(vreg, start, end) in &intervals {
        // Skip parameter registers — already pinned
        if (vreg as usize) < param_count as usize {
            continue;
        }
        // Skip cross-call registers — assigned later above the compacted range
        if pinned[vreg as usize] {
            continue;
        }
        // Skip if already allocated (part of a group that was allocated earlier)
        if mapping[vreg as usize] != UNASSIGNED {
            continue;
        }

        // Expire intervals that ended before this one starts
        active.retain(|&(active_end, _vr, pr)| {
            if active_end < start {
                preg_free[pr as usize] = true;
                false
            } else {
                true
            }
        });

        if let Some((group_start, _offset)) = call_group[vreg as usize] {
            // This vreg is part of a call arg group. Allocate the entire group contiguously.
            // Find group size (excluding pinned regs in the group).
            let mut group_size: u8 = 0;
            while {
                let idx = (group_start + group_size as Reg) as usize;
                idx < call_group.len() && call_group[idx].map_or(false, |(gs, _)| gs == group_start)
            } {
                group_size += 1;
            }

            // Find a contiguous block of `group_size` free physical registers.
            let Some(block_start) = (0..=(256 - group_size as usize))
                .find(|&p| (0..group_size as usize).all(|j| preg_free[p + j]))
                .map(|p| p as u8)
            else {
                let live = live_at(start, &intervals, &pinned);
                return Err(choose_spills(live, 256 - group_size as usize, &def_point, &last_use, &keep));
            };

            // Assign the entire group.
            for j in 0..group_size {
                let gvreg = group_start + j as Reg;
                if is_used[gvreg as usize] && !pinned[gvreg as usize] {
                    mapping[gvreg as usize] = (block_start + j) as Reg;
                    preg_free[(block_start + j) as usize] = false;
                    let gend = last_use[gvreg as usize].max(def_point[gvreg as usize]);
                    active.push((gend, gvreg, block_start + j));
                }
            }
        } else {
            // Normal register — try hinted register first, then lowest free.
            let hinted_vreg = hint[vreg as usize];
            let hinted_preg = if hinted_vreg != UNASSIGNED {
                mapping[hinted_vreg as usize]
            } else {
                UNASSIGNED
            };
            let preg = if hinted_preg != UNASSIGNED && preg_free[hinted_preg as usize] {
                hinted_preg as u8
            } else if let Some(p) = preg_free.iter().position(|&free| free) {
                p as u8
            } else {
                let live = live_at(start, &intervals, &pinned);
                return Err(choose_spills(live, 256, &def_point, &last_use, &keep));
            };
            preg_free[preg as usize] = false;
            mapping[vreg as usize] = preg as Reg;
            active.push((end, vreg, preg));
        }
    }

    // Step 4b: Assign cross-call registers above the compacted range.
    // Each gets its own register, so if they don't all fit, spill some:
    // values live across calls are the natural ones to keep in memory.
    let max_compact = (0..n)
        .filter(|&r| mapping[r] != UNASSIGNED)
        .map(|r| mapping[r] as usize)
        .max()
        .unwrap_or(0);
    let cross_call: Vec<Reg> = (0..n)
        .filter(|&r| pinned[r] && is_used[r] && mapping[r] == UNASSIGNED)
        .map(|r| r as Reg)
        .collect();
    if max_compact + 1 + cross_call.len() > 256 {
        return Err(choose_spills(
            cross_call,
            256 - (max_compact + 1),
            &def_point,
            &last_use,
            &keep,
        ));
    }
    let mut next_cross_call = max_compact + 1;
    for &r in &cross_call {
        mapping[r as usize] = next_cross_call as Reg;
        next_cross_call += 1;
    }

    // Step 5: Find max physical register used.
    let max_preg = (0..n)
        .filter(|&r| is_used[r] && mapping[r] != UNASSIGNED)
        .map(|r| mapping[r] as usize)
        .max()
        .unwrap_or(0);
    let new_count = (max_preg + 1) as u8;
    debug_assert!(max_preg <= 255);

    // Validate: no two vregs with overlapping live ranges share a physical register.
    assert_no_conflicts(&mapping, &def_point, &last_use, &is_used);

    Ok((new_count, mapping))
}

/// Non-pinned virtual registers whose live interval contains `point`.
fn live_at(point: u32, intervals: &[(Reg, u32, u32)], pinned: &[bool]) -> Vec<Reg> {
    intervals
        .iter()
        .filter(|&&(r, start, end)| start <= point && point <= end && !pinned[r as usize])
        .map(|&(r, _, _)| r)
        .collect()
}


/// Panics if two virtual registers with overlapping live ranges share a
/// physical register. Sorting by (preg, start) makes this O(n log n):
/// within one preg, an interval overlaps an earlier one exactly when it
/// starts at or before the latest end seen so far.
fn assert_no_conflicts(mapping: &[Reg], def_point: &[u32], last_use: &[u32], is_used: &[bool]) {
    let mut assigned: Vec<(Reg, u32, u32, usize)> = (0..mapping.len())
        .filter(|&r| is_used[r] && mapping[r] != UNASSIGNED)
        .map(|r| (mapping[r], def_point[r], last_use[r].max(def_point[r]), r))
        .collect();
    assigned.sort_unstable();
    // The interval of the current preg that ends last: (preg, start, end, vreg).
    let mut latest: Option<(Reg, u32, u32, usize)> = None;
    for &(preg, start, end, vreg) in &assigned {
        match latest {
            Some((lp, ls, le, lv)) if lp == preg => {
                if start <= le {
                    panic!(
                        "register allocation conflict: vreg {} and vreg {} both mapped to preg {} \
                         with overlapping live ranges [{},{}] and [{},{}]",
                        lv, vreg, preg, ls, le, start, end
                    );
                }
                if end > le {
                    latest = Some((preg, start, end, vreg));
                }
            }
            _ => latest = Some((preg, start, end, vreg)),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::vm::Opcode;

    /// One instance of every opcode, with distinct register operands
    /// (r10, r11, ...) and zero for everything else, so calls pass no
    /// arguments and only their function/closure register is a source.
    fn every_opcode() -> Vec<Opcode> {
        vec![
            Opcode::Nop,
            Opcode::Halt,
            Opcode::Move { dst: 10, src: 11 },
            Opcode::LoadImm { dst: 10, value: 0 },
            Opcode::LoadF32 { dst: 10, value: 0.0 },
            Opcode::LoadF64 { dst: 10, value: 0.0 },
            Opcode::LoadConst { dst: 10, idx: 0 },
            Opcode::IAdd { dst: 10, a: 11, b: 12 },
            Opcode::ISub { dst: 10, a: 11, b: 12 },
            Opcode::IMul { dst: 10, a: 11, b: 12 },
            Opcode::IDiv { dst: 10, a: 11, b: 12 },
            Opcode::UDiv { dst: 10, a: 11, b: 12 },
            Opcode::IRem { dst: 10, a: 11, b: 12 },
            Opcode::IPow { dst: 10, a: 11, b: 12 },
            Opcode::INeg { dst: 10, src: 11 },
            Opcode::IAddImm { dst: 10, src: 11, imm: 0 },
            Opcode::PtrAdd { dst: 10, a: 11, b: 12 },
            Opcode::PtrMul { dst: 10, a: 11, b: 12 },
            Opcode::PtrAddImm { dst: 10, src: 11, imm: 0 },
            Opcode::FAdd { dst: 10, a: 11, b: 12 },
            Opcode::FSub { dst: 10, a: 11, b: 12 },
            Opcode::FMul { dst: 10, a: 11, b: 12 },
            Opcode::FDiv { dst: 10, a: 11, b: 12 },
            Opcode::FNeg { dst: 10, src: 11 },
            Opcode::FPow { dst: 10, a: 11, b: 12 },
            Opcode::FMulAdd { dst: 10, a: 11, b: 12, c: 13 },
            Opcode::FMulSub { dst: 10, a: 11, b: 12, c: 13 },
            Opcode::FNMulAdd { dst: 10, a: 11, b: 12, c: 13 },
            Opcode::DAdd { dst: 10, a: 11, b: 12 },
            Opcode::DSub { dst: 10, a: 11, b: 12 },
            Opcode::DMul { dst: 10, a: 11, b: 12 },
            Opcode::DDiv { dst: 10, a: 11, b: 12 },
            Opcode::DNeg { dst: 10, src: 11 },
            Opcode::DPow { dst: 10, a: 11, b: 12 },
            Opcode::DMulAdd { dst: 10, a: 11, b: 12, c: 13 },
            Opcode::DMulSub { dst: 10, a: 11, b: 12, c: 13 },
            Opcode::DNMulAdd { dst: 10, a: 11, b: 12, c: 13 },
            Opcode::F32x4Add { dst: 10, a: 11, b: 12 },
            Opcode::F32x4Sub { dst: 10, a: 11, b: 12 },
            Opcode::F32x4Mul { dst: 10, a: 11, b: 12 },
            Opcode::F32x4Div { dst: 10, a: 11, b: 12 },
            Opcode::F32x4Neg { dst: 10, src: 11 },
            Opcode::And { dst: 10, a: 11, b: 12 },
            Opcode::Or { dst: 10, a: 11, b: 12 },
            Opcode::Xor { dst: 10, a: 11, b: 12 },
            Opcode::Not { dst: 10, src: 11 },
            Opcode::Shl { dst: 10, a: 11, b: 12 },
            Opcode::Shr { dst: 10, a: 11, b: 12 },
            Opcode::UShr { dst: 10, a: 11, b: 12 },
            Opcode::IEq { dst: 10, a: 11, b: 12 },
            Opcode::INe { dst: 10, a: 11, b: 12 },
            Opcode::ILt { dst: 10, a: 11, b: 12 },
            Opcode::ILe { dst: 10, a: 11, b: 12 },
            Opcode::ULt { dst: 10, a: 11, b: 12 },
            Opcode::FEq { dst: 10, a: 11, b: 12 },
            Opcode::FNe { dst: 10, a: 11, b: 12 },
            Opcode::FLt { dst: 10, a: 11, b: 12 },
            Opcode::FLe { dst: 10, a: 11, b: 12 },
            Opcode::MemEq { dst: 10, a: 11, b: 12, size: 0 },
            Opcode::MemNe { dst: 10, a: 11, b: 12, size: 0 },
            Opcode::SliceEq { dst: 10, a: 11, b: 12, elem_size: 0 },
            Opcode::SliceNe { dst: 10, a: 11, b: 12, elem_size: 0 },
            Opcode::DEq { dst: 10, a: 11, b: 12 },
            Opcode::DLt { dst: 10, a: 11, b: 12 },
            Opcode::DLe { dst: 10, a: 11, b: 12 },
            Opcode::I32ToF32 { dst: 10, src: 11 },
            Opcode::F32ToI32 { dst: 10, src: 11 },
            Opcode::I32ToF64 { dst: 10, src: 11 },
            Opcode::F64ToI32 { dst: 10, src: 11 },
            Opcode::F32ToF64 { dst: 10, src: 11 },
            Opcode::F64ToF32 { dst: 10, src: 11 },
            Opcode::I32ToI8 { dst: 10, src: 11 },
            Opcode::I8ToI32 { dst: 10, src: 11 },
            Opcode::I64ToU32 { dst: 10, src: 11 },
            Opcode::I64ToI32 { dst: 10, src: 11 },
            Opcode::Load8 { dst: 10, addr: 11 },
            Opcode::Load32 { dst: 10, addr: 11 },
            Opcode::Load64 { dst: 10, addr: 11 },
            Opcode::Load32Off { dst: 10, base: 11, offset: 0 },
            Opcode::Load64Off { dst: 10, base: 11, offset: 0 },
            Opcode::Store8 { addr: 10, src: 11 },
            Opcode::Store32 { addr: 10, src: 11 },
            Opcode::Store64 { addr: 10, src: 11 },
            Opcode::Store8Off { base: 10, offset: 0, src: 11 },
            Opcode::Store32Off { base: 10, offset: 0, src: 11 },
            Opcode::Store64Off { base: 10, offset: 0, src: 11 },
            Opcode::LocalAddr { dst: 10, slot: 0 },
            Opcode::GlobalAddr { dst: 10, offset: 0 },
            Opcode::Jump { offset: 0 },
            Opcode::JumpIfZero { cond: 10, offset: 0 },
            Opcode::JumpIfNotZero { cond: 10, offset: 0 },
            Opcode::ILtJump { a: 10, b: 11, offset: 0 },
            Opcode::FLtJump { a: 10, b: 11, offset: 0 },
            Opcode::LoadSlot32 { dst: 10, slot: 0 },
            Opcode::StoreSlot32 { slot: 0, src: 10 },
            Opcode::SliceLoad32 { dst: 10, slice: 11, index: 12 },
            Opcode::SliceStore32 { slice: 10, index: 11, src: 12 },
            Opcode::SliceLoad32Checked { dst: 10, slice: 11, index: 12, site: 0 },
            Opcode::SliceStore32Checked { slice: 10, index: 11, src: 12, site: 0 },
            Opcode::ArrayIndexAddrChecked { dst: 10, base: 11, index: 12, len: 4, elem_size: 8, site: 0 },
            Opcode::SliceIndexAddrChecked { dst: 10, slice: 11, index: 12, elem_size: 8, site: 0 },
            Opcode::Call { func: 0, args_start: 10, arg_count: 0 },
            Opcode::CallIndirect { func_reg: 10, args_start: 11, arg_count: 0 },
            Opcode::CallClosure { fat_ptr: 10, args_start: 11, arg_count: 0 },
            Opcode::CallExtern { args_start: 10, arg_count: 0, globals_offset: 0 },
            Opcode::GetClosurePtr { dst: 10 },
            Opcode::Return,
            Opcode::ReturnReg { src: 10 },
            Opcode::AllocLocals { size: 0 },
            Opcode::MemCopy { dst: 10, src: 11, size: 0 },
            Opcode::MemZero { dst: 10, size: 0 },
            Opcode::SaveRegs { start_reg: 10, count: 0, slot: 0 },
            Opcode::RestoreRegs { start_reg: 10, count: 0, slot: 0 },
            Opcode::PrintI32 { src: 10 },
            Opcode::PrintF32 { src: 10 },
            Opcode::Assert { src: 10 },
            Opcode::Putc { src: 10 },
            Opcode::SinF32 { dst: 10, src: 11 },
            Opcode::CosF32 { dst: 10, src: 11 },
            Opcode::TanF32 { dst: 10, src: 11 },
            Opcode::AsinF32 { dst: 10, src: 11 },
            Opcode::AcosF32 { dst: 10, src: 11 },
            Opcode::AtanF32 { dst: 10, src: 11 },
            Opcode::SinhF32 { dst: 10, src: 11 },
            Opcode::CoshF32 { dst: 10, src: 11 },
            Opcode::TanhF32 { dst: 10, src: 11 },
            Opcode::AsinhF32 { dst: 10, src: 11 },
            Opcode::AcoshF32 { dst: 10, src: 11 },
            Opcode::AtanhF32 { dst: 10, src: 11 },
            Opcode::LnF32 { dst: 10, src: 11 },
            Opcode::ExpF32 { dst: 10, src: 11 },
            Opcode::Exp2F32 { dst: 10, src: 11 },
            Opcode::Log10F32 { dst: 10, src: 11 },
            Opcode::Log2F32 { dst: 10, src: 11 },
            Opcode::SqrtF32 { dst: 10, src: 11 },
            Opcode::AbsF32 { dst: 10, src: 11 },
            Opcode::FloorF32 { dst: 10, src: 11 },
            Opcode::CeilF32 { dst: 10, src: 11 },
            Opcode::SinF64 { dst: 10, src: 11 },
            Opcode::CosF64 { dst: 10, src: 11 },
            Opcode::TanF64 { dst: 10, src: 11 },
            Opcode::AsinF64 { dst: 10, src: 11 },
            Opcode::AcosF64 { dst: 10, src: 11 },
            Opcode::AtanF64 { dst: 10, src: 11 },
            Opcode::SinhF64 { dst: 10, src: 11 },
            Opcode::CoshF64 { dst: 10, src: 11 },
            Opcode::TanhF64 { dst: 10, src: 11 },
            Opcode::AsinhF64 { dst: 10, src: 11 },
            Opcode::AcoshF64 { dst: 10, src: 11 },
            Opcode::AtanhF64 { dst: 10, src: 11 },
            Opcode::LnF64 { dst: 10, src: 11 },
            Opcode::ExpF64 { dst: 10, src: 11 },
            Opcode::Exp2F64 { dst: 10, src: 11 },
            Opcode::Log10F64 { dst: 10, src: 11 },
            Opcode::Log2F64 { dst: 10, src: 11 },
            Opcode::SqrtF64 { dst: 10, src: 11 },
            Opcode::AbsF64 { dst: 10, src: 11 },
            Opcode::FloorF64 { dst: 10, src: 11 },
            Opcode::CeilF64 { dst: 10, src: 11 },
            Opcode::IsinfF32 { dst: 10, src: 11 },
            Opcode::IsinfF64 { dst: 10, src: 11 },
            Opcode::IsnanF32 { dst: 10, src: 11 },
            Opcode::IsnanF64 { dst: 10, src: 11 },
            Opcode::PowF32 { dst: 10, a: 11, b: 12 },
            Opcode::Atan2F32 { dst: 10, a: 11, b: 12 },
            Opcode::MinF32 { dst: 10, a: 11, b: 12 },
            Opcode::MaxF32 { dst: 10, a: 11, b: 12 },
            Opcode::PowF64 { dst: 10, a: 11, b: 12 },
            Opcode::Atan2F64 { dst: 10, a: 11, b: 12 },
            Opcode::MinF64 { dst: 10, a: 11, b: 12 },
            Opcode::MaxF64 { dst: 10, a: 11, b: 12 },
        ]
    }

    /// Spilling and copy propagation find sources with `for_each_src` and
    /// rename them with `replace_src_reg`, and redirect destinations with
    /// `set_dst`. The helpers must agree for every opcode, or a rewrite
    /// silently leaves an instruction reading the old register.
    #[test]
    fn test_register_helpers_agree_for_every_opcode() {
        for op in every_opcode() {
            let mut srcs = Vec::new();
            op.for_each_src(|r| srcs.push(r));
            for &r in &srcs {
                let mut renamed = op;
                renamed.replace_src_reg(r, 99);
                let mut after = Vec::new();
                renamed.for_each_src(|x| after.push(x));
                let expected: Vec<Reg> = srcs.iter().map(|&x| if x == r { 99 } else { x }).collect();
                assert_eq!(after, expected, "replace_src_reg({}, 99) on {:?}", r, op);
                assert_eq!(renamed.get_dst(), op.get_dst(), "replace_src_reg changed the dst of {:?}", op);
            }
            if let Some(d) = op.get_dst() {
                let mut redirected = op;
                if redirected.set_dst(98) {
                    assert_eq!(redirected.get_dst(), Some(98), "set_dst on {:?}", op);
                    let mut after = Vec::new();
                    redirected.for_each_src(|x| after.push(x));
                    assert_eq!(after, srcs, "set_dst changed the sources of {:?}", op);
                } else {
                    // Only calls, whose implicit r0 result can't move, refuse.
                    assert_eq!(d, 0, "set_dst refused {:?}", op);
                }
            }
        }
    }

    // ========== spilling tests ==========

    /// Runs `code` as a one-function program with a frame of `slots` 8-byte
    /// slots and returns r0.
    fn run_code(code: Vec<Opcode>, slots: u32) -> i64 {
        let mut func = crate::vm::VMFunction::new("main");
        func.code = code;
        func.locals_size = slots * 8;
        let mut program = crate::vm::VMProgram::new();
        program.entry = program.add_function(func);
        crate::vm::VM::new().run(&program)
    }

    /// acc = 5 + 4 + 3 + 2 + 1 in a loop, with acc (r1) and the counter (r2).
    fn sum_loop() -> Vec<Opcode> {
        vec![
            Opcode::LoadImm { dst: 1, value: 0 },
            Opcode::LoadImm { dst: 2, value: 5 },
            Opcode::JumpIfZero { cond: 2, offset: 3 }, // to 6
            Opcode::IAdd { dst: 1, a: 1, b: 2 },
            Opcode::IAddImm { dst: 2, src: 2, imm: -1 },
            Opcode::Jump { offset: -4 }, // to 2
            Opcode::Move { dst: 0, src: 1 },
            Opcode::Return,
        ]
    }

    #[test]
    fn test_spill_vregs_preserves_loop() {
        assert_eq!(run_code(sum_loop(), 0), 15);
        let mut code = sum_loop();
        let mut temps = HashSet::new();
        let moved = spill_vregs(&mut code, &[1, 2], 0, &mut temps);
        // Both registers now live in memory: only the temporaries remain.
        assert!(code.iter().all(|op| !op.reads_reg(1) && !op.reads_reg(2)));
        assert!(code.iter().all(|op| op.get_dst() != Some(1) && op.get_dst() != Some(2)));
        assert_eq!(moved.len(), 8);
        // The back edge lands on the loads in front of the loop test.
        let Opcode::Jump { offset } = code[moved[5]] else {
            panic!("expected the back-edge jump at its new index")
        };
        let target = (moved[5] as i32 + 1 + offset) as usize;
        assert!(matches!(code[target], Opcode::LocalAddr { .. }));
        assert!(target < moved[2]);
        assert_eq!(run_code(code, 2), 15);
    }

    #[test]
    fn test_allocation_spills_past_256_live_registers() {
        // 300 values live at once: r1..=300 each = i, then r0 = sum.
        let n = 300;
        let mut code: Vec<Opcode> = (1..=n)
            .map(|i| Opcode::LoadImm {
                dst: i as Reg,
                value: i as i64,
            })
            .collect();
        code.push(Opcode::LoadImm { dst: 0, value: 0 });
        for i in 1..=n {
            code.push(Opcode::IAdd {
                dst: 0,
                a: 0,
                b: i as Reg,
            });
        }
        code.push(Opcode::Return);
        let alloc = allocate_registers(&mut code, 0, 0);
        assert!(alloc.spill_slots > 0);
        assert!(alloc.index_map.is_some());
        let expected = (n * (n + 1) / 2) as i64;
        assert_eq!(run_code(code, alloc.spill_slots + alloc.reg_count as u32), expected);
    }

    // ========== wide virtual register tests ==========

    /// Codegen numbers every intermediate value afresh, so a large function
    /// can use virtual registers past 65,535. They must survive optimization
    /// and allocation, and compact into a few physical registers.
    #[test]
    fn test_virtual_registers_past_u16() {
        let (a, b, c, d): (Reg, Reg, Reg, Reg) = (65_536, 70_000, 100_000, 131_071);
        let mut code = vec![
            Opcode::LoadImm { dst: a, value: 7 },
            Opcode::LoadImm { dst: b, value: 5 },
            Opcode::IAdd { dst: c, a, b },
            Opcode::IAddImm { dst: d, src: c, imm: 30 },
            Opcode::Move { dst: 0, src: d },
            Opcode::Return,
        ];
        let alloc = optimize(&mut code, 0, 0, &HashSet::new()).expect("non-empty code");
        let (count, mapping) = (alloc.reg_count, alloc.mapping);
        assert!(count <= 4, "expected a few physical registers, got {}", count);
        for &v in &[a, b, c, d] {
            assert!(mapping[v as usize] == UNASSIGNED || mapping[v as usize] < 256);
        }
        let mut func = crate::vm::VMFunction::new("main");
        func.code = code;
        func.locals_size = 0;
        let mut program = crate::vm::VMProgram::new();
        program.entry = program.add_function(func);
        assert_eq!(crate::vm::VM::new().run(&program), 42);
    }

    // ========== conflict check tests ==========

    /// Runs `assert_no_conflicts` on (preg, start, end) per vreg.
    fn check(intervals: &[(Reg, u32, u32)]) {
        let mapping: Vec<Reg> = intervals.iter().map(|i| i.0).collect();
        let def_point: Vec<u32> = intervals.iter().map(|i| i.1).collect();
        let last_use: Vec<u32> = intervals.iter().map(|i| i.2).collect();
        assert_no_conflicts(&mapping, &def_point, &last_use, &vec![true; intervals.len()]);
    }

    #[test]
    fn test_no_conflicts_accepts_disjoint_and_other_pregs() {
        check(&[(1, 0, 3), (1, 4, 9), (2, 0, 9), (1, 10, 12)]);
    }

    #[test]
    #[should_panic(expected = "register allocation conflict")]
    fn test_no_conflicts_catches_overlap() {
        check(&[(1, 0, 5), (1, 5, 9)]);
    }

    #[test]
    #[should_panic(expected = "register allocation conflict")]
    fn test_no_conflicts_catches_overlap_after_nested_interval() {
        // [0,10] contains [1,2]; [4,5] overlaps [0,10], not [1,2]. Comparing
        // only adjacent intervals would miss it.
        check(&[(3, 0, 10), (3, 1, 2), (3, 4, 5)]);
    }

    // ========== move_forwarding tests ==========

    #[test]
    fn test_move_forwarding_basic() {
        let mut code = vec![
            Opcode::LoadImm { dst: 0, value: 42 },
            Opcode::Move { dst: 1, src: 0 },
        ];
        move_forwarding(&mut code);
        assert_eq!(code[0], Opcode::LoadImm { dst: 1, value: 42 });
        assert_eq!(code[1], Opcode::Nop);
    }

    #[test]
    fn test_move_forwarding_src_used_elsewhere() {
        // r0 is used by both the Move and the IAdd, so forwarding should NOT happen
        let mut code = vec![
            Opcode::LoadImm { dst: 0, value: 42 },
            Opcode::Move { dst: 1, src: 0 },
            Opcode::IAdd { dst: 2, a: 0, b: 1 },
        ];
        move_forwarding(&mut code);
        // Should remain unchanged because r0 has use count > 1
        assert_eq!(code[0], Opcode::LoadImm { dst: 0, value: 42 });
        assert_eq!(code[1], Opcode::Move { dst: 1, src: 0 });
    }

    #[test]
    fn test_move_forwarding_chain() {
        // Two independent move-forwarding opportunities
        let mut code = vec![
            Opcode::LoadImm { dst: 0, value: 10 },
            Opcode::Move { dst: 2, src: 0 },
            Opcode::LoadImm { dst: 1, value: 20 },
            Opcode::Move { dst: 3, src: 1 },
        ];
        move_forwarding(&mut code);
        assert_eq!(code[0], Opcode::LoadImm { dst: 2, value: 10 });
        assert_eq!(code[1], Opcode::Nop);
        assert_eq!(code[2], Opcode::LoadImm { dst: 3, value: 20 });
        assert_eq!(code[3], Opcode::Nop);
    }

    #[test]
    fn test_move_forwarding_arith() {
        // IAdd writes to r2, then Move r2 -> r5, and r2 only used by that move
        let mut code = vec![
            Opcode::LoadImm { dst: 0, value: 1 },
            Opcode::LoadImm { dst: 1, value: 2 },
            Opcode::IAdd { dst: 2, a: 0, b: 1 },
            Opcode::Move { dst: 5, src: 2 },
        ];
        move_forwarding(&mut code);
        assert_eq!(code[2], Opcode::IAdd { dst: 5, a: 0, b: 1 });
        assert_eq!(code[3], Opcode::Nop);
    }

    // ========== redundant_local_addr tests ==========

    #[test]
    fn test_redundant_local_addr_basic() {
        // Two LocalAddr for the same slot -> second should be eliminated
        let mut code = vec![
            Opcode::LocalAddr { dst: 0, slot: 0 },
            Opcode::Store32 { addr: 0, src: 5 },
            Opcode::LocalAddr { dst: 1, slot: 0 },
            Opcode::Load32 { dst: 2, addr: 1 },
        ];
        redundant_local_addr(&mut code);
        // Second LocalAddr should be NOPed, Load32 should use r0 instead of r1
        assert_eq!(code[2], Opcode::Nop);
        assert_eq!(code[3], Opcode::Load32 { dst: 2, addr: 0 });
    }

    #[test]
    fn test_redundant_local_addr_different_slots() {
        // Different slots -> no elimination
        let mut code = vec![
            Opcode::LocalAddr { dst: 0, slot: 0 },
            Opcode::Store32 { addr: 0, src: 5 },
            Opcode::LocalAddr { dst: 1, slot: 1 },
            Opcode::Load32 { dst: 2, addr: 1 },
        ];
        let original = code.clone();
        redundant_local_addr(&mut code);
        assert_eq!(code, original);
    }

    #[test]
    fn test_redundant_local_addr_clobbered() {
        // Original register gets clobbered before the duplicate -> no elimination
        let mut code = vec![
            Opcode::LocalAddr { dst: 0, slot: 0 },
            Opcode::Store32 { addr: 0, src: 5 },
            Opcode::LoadImm { dst: 0, value: 99 }, // clobbers r0
            Opcode::LocalAddr { dst: 1, slot: 0 },
            Opcode::Load32 { dst: 2, addr: 1 },
        ];
        redundant_local_addr(&mut code);
        // r0 was clobbered, so slot_reg entry for slot 0 was invalidated
        assert_eq!(code[3], Opcode::LocalAddr { dst: 1, slot: 0 });
    }

    #[test]
    fn test_redundant_local_addr_jump_target_clears() {
        // Jump target between the two LocalAddrs should prevent optimization
        let mut code = vec![
            Opcode::LocalAddr { dst: 0, slot: 0 },
            Opcode::Store32 { addr: 0, src: 5 },
            Opcode::Jump { offset: 0 }, // jumps to index 3
            Opcode::LocalAddr { dst: 1, slot: 0 },
            Opcode::Load32 { dst: 2, addr: 1 },
        ];
        redundant_local_addr(&mut code);
        // The jump clears slot_reg, then index 3 is a jump target which also clears.
        assert_eq!(code[3], Opcode::LocalAddr { dst: 1, slot: 0 });
    }

    // ========== dead_code_elimination tests ==========

    #[test]
    fn test_dce_basic() {
        let mut code = vec![
            Opcode::LoadImm { dst: 1, value: 42 }, // r1 never used -> dead
            Opcode::LoadImm { dst: 0, value: 10 }, // r0 is return reg -> live
        ];
        dead_code_elimination(&mut code);
        assert_eq!(code[0], Opcode::Nop);
        assert_eq!(code[1], Opcode::LoadImm { dst: 0, value: 10 });
    }

    #[test]
    fn test_dce_preserves_side_effects() {
        // PrintI32 has side effects; its source register should stay live
        let mut code = vec![
            Opcode::LoadImm { dst: 1, value: 42 },
            Opcode::PrintI32 { src: 1 },
        ];
        dead_code_elimination(&mut code);
        assert_eq!(code[0], Opcode::LoadImm { dst: 1, value: 42 });
        assert_eq!(code[1], Opcode::PrintI32 { src: 1 });
    }

    #[test]
    fn test_dce_keeps_used_registers() {
        let mut code = vec![
            Opcode::LoadImm { dst: 1, value: 5 },
            Opcode::LoadImm { dst: 2, value: 10 },
            Opcode::IAdd { dst: 0, a: 1, b: 2 }, // r0 is live (return)
        ];
        dead_code_elimination(&mut code);
        assert_eq!(code[0], Opcode::LoadImm { dst: 1, value: 5 });
        assert_eq!(code[1], Opcode::LoadImm { dst: 2, value: 10 });
        assert_eq!(code[2], Opcode::IAdd { dst: 0, a: 1, b: 2 });
    }

    #[test]
    fn test_dce_eliminates_unused_chain() {
        // r3 unused, so IAdd to r3 is dead
        let mut code = vec![
            Opcode::LoadImm { dst: 0, value: 99 }, // r0 is return -> live
            Opcode::LoadImm { dst: 1, value: 5 },
            Opcode::LoadImm { dst: 2, value: 10 },
            Opcode::IAdd { dst: 3, a: 1, b: 2 }, // r3 never used -> dead
        ];
        dead_code_elimination(&mut code);
        assert_eq!(code[3], Opcode::Nop);
    }

    // ========== fuse_local_access tests ==========

    #[test]
    fn test_fuse_local_load() {
        let mut code = vec![
            Opcode::LocalAddr { dst: 0, slot: 3 },
            Opcode::Load32 { dst: 1, addr: 0 },
        ];
        fuse_local_access(&mut code);
        assert_eq!(code[0], Opcode::LoadSlot32 { dst: 1, slot: 3 });
        assert_eq!(code[1], Opcode::Nop);
    }

    #[test]
    fn test_fuse_local_store() {
        let mut code = vec![
            Opcode::LocalAddr { dst: 0, slot: 5 },
            Opcode::Store32 { addr: 0, src: 2 },
        ];
        fuse_local_access(&mut code);
        assert_eq!(code[0], Opcode::StoreSlot32 { slot: 5, src: 2 });
        assert_eq!(code[1], Opcode::Nop);
    }

    #[test]
    fn test_fuse_local_addr_used_twice_no_fuse() {
        // addr register used by both Store32 and Load32 -> use count > 1 -> no fusion
        let mut code = vec![
            Opcode::LocalAddr { dst: 0, slot: 3 },
            Opcode::Store32 { addr: 0, src: 1 },
            Opcode::Load32 { dst: 2, addr: 0 },
        ];
        let original = code.clone();
        fuse_local_access(&mut code);
        assert_eq!(code, original);
    }

    // ========== fuse_offset_access tests ==========

    #[test]
    fn test_fuse_offset_store32() {
        let mut code = vec![
            Opcode::PtrAddImm {
                dst: 1,
                src: 0,
                imm: 8,
            },
            Opcode::Store32 { addr: 1, src: 2 },
        ];
        fuse_offset_access(&mut code);
        assert_eq!(
            code[0],
            Opcode::Store32Off {
                base: 0,
                offset: 8,
                src: 2
            }
        );
        assert_eq!(code[1], Opcode::Nop);
    }

    #[test]
    fn test_fuse_offset_load32() {
        let mut code = vec![
            Opcode::PtrAddImm {
                dst: 1,
                src: 0,
                imm: 4,
            },
            Opcode::Load32 { dst: 2, addr: 1 },
        ];
        fuse_offset_access(&mut code);
        assert_eq!(
            code[0],
            Opcode::Load32Off {
                dst: 2,
                base: 0,
                offset: 4
            }
        );
        assert_eq!(code[1], Opcode::Nop);
    }

    #[test]
    fn test_fuse_offset_load64() {
        let mut code = vec![
            Opcode::PtrAddImm {
                dst: 1,
                src: 0,
                imm: 16,
            },
            Opcode::Load64 { dst: 2, addr: 1 },
        ];
        fuse_offset_access(&mut code);
        assert_eq!(
            code[0],
            Opcode::Load64Off {
                dst: 2,
                base: 0,
                offset: 16
            }
        );
        assert_eq!(code[1], Opcode::Nop);
    }

    #[test]
    fn test_fuse_offset_addr_used_twice_no_fuse() {
        // addr reg used by both Store32 and Load32
        let mut code = vec![
            Opcode::PtrAddImm {
                dst: 1,
                src: 0,
                imm: 8,
            },
            Opcode::Store32 { addr: 1, src: 2 },
            Opcode::Load32 { dst: 3, addr: 1 },
        ];
        let original = code.clone();
        fuse_offset_access(&mut code);
        assert_eq!(code, original);
    }

    // ========== fuse_compare_branch tests ==========

    #[test]
    fn test_fuse_ilt_jump() {
        let mut code = vec![
            Opcode::ILt { dst: 2, a: 0, b: 1 },
            Opcode::JumpIfZero { cond: 2, offset: 5 },
        ];
        fuse_compare_branch(&mut code);
        // offset adjusts: was 5 relative to JumpIfZero (i+1), now 5+1=6 relative to ILt (i)
        assert_eq!(
            code[0],
            Opcode::ILtJump {
                a: 0,
                b: 1,
                offset: 6
            }
        );
        assert_eq!(code[1], Opcode::Nop);
    }

    #[test]
    fn test_fuse_flt_jump() {
        let mut code = vec![
            Opcode::FLt { dst: 3, a: 0, b: 1 },
            Opcode::JumpIfZero {
                cond: 3,
                offset: 10,
            },
        ];
        fuse_compare_branch(&mut code);
        assert_eq!(
            code[0],
            Opcode::FLtJump {
                a: 0,
                b: 1,
                offset: 11
            }
        );
        assert_eq!(code[1], Opcode::Nop);
    }

    #[test]
    fn test_fuse_compare_branch_cond_used_elsewhere() {
        // Compare result used by both JumpIfZero and later instruction -> no fusion
        let mut code = vec![
            Opcode::ILt { dst: 2, a: 0, b: 1 },
            Opcode::JumpIfZero { cond: 2, offset: 5 },
            Opcode::PrintI32 { src: 2 }, // extra use of r2
        ];
        let original = code.clone();
        fuse_compare_branch(&mut code);
        assert_eq!(code, original);
    }

    #[test]
    fn test_fuse_compare_branch_wrong_cond() {
        // JumpIfZero uses a different register than what ILt wrote to
        let mut code = vec![
            Opcode::ILt { dst: 2, a: 0, b: 1 },
            Opcode::JumpIfZero { cond: 3, offset: 5 },
        ];
        let original = code.clone();
        fuse_compare_branch(&mut code);
        assert_eq!(code, original);
    }

    // ========== strip_nops / compact tests ==========

    #[test]
    fn test_compact_strips_nops() {
        let mut code = vec![
            Opcode::LoadImm { dst: 0, value: 1 },
            Opcode::Nop,
            Opcode::LoadImm { dst: 1, value: 2 },
            Opcode::Nop,
            Opcode::IAdd { dst: 0, a: 0, b: 1 },
        ];
        compact(&mut code);
        assert_eq!(code.len(), 3);
        assert_eq!(code[0], Opcode::LoadImm { dst: 0, value: 1 });
        assert_eq!(code[1], Opcode::LoadImm { dst: 1, value: 2 });
        assert_eq!(code[2], Opcode::IAdd { dst: 0, a: 0, b: 1 });
    }

    #[test]
    fn test_compact_adjusts_jump_offsets() {
        // Jump over Nops: offset should shrink
        let mut code = vec![
            Opcode::Jump { offset: 2 }, // target = 0 + 1 + 2 = index 3
            Opcode::Nop,
            Opcode::Nop,
            Opcode::LoadImm { dst: 0, value: 42 },
        ];
        compact(&mut code);
        assert_eq!(code.len(), 2);
        // After compaction: Jump at 0, LoadImm at 1. offset = 1 - 0 - 1 = 0
        assert_eq!(code[0], Opcode::Jump { offset: 0 });
        assert_eq!(code[1], Opcode::LoadImm { dst: 0, value: 42 });
    }

    // ========== move_forwarding edge cases ==========

    #[test]
    fn test_move_forwarding_move_to_move() {
        // Move → Move chain: Move{dst:1, src:0} + Move{dst:2, src:1}
        // Should forward: Move{dst:2, src:0} + Nop
        let mut code = vec![
            Opcode::LoadImm { dst: 0, value: 7 },
            Opcode::Move { dst: 1, src: 0 },
            Opcode::Move { dst: 2, src: 1 },
        ];
        move_forwarding(&mut code);
        // r1 only used by second move, so first Move rewrites dst to 2
        // but r0 is used by both the LoadImm consumer and the first Move src,
        // so we need to check use counts carefully
        // Actually r0 has use_count=1 (only first Move reads it), r1 has use_count=1 (only second Move)
        // First pass: LoadImm→Move: r0 used once → forward LoadImm dst to 1, Nop
        // Then at i=1 (now Nop) + i=2: Move{dst:2,src:1} — src=1, but r1 was result of LoadImm
        // Let's just check the outcome
        assert_eq!(code[1], Opcode::Nop);
    }

    #[test]
    fn test_move_forwarding_self_move() {
        // Move { dst: 0, src: 0 } — trivial self-move, but dst is r0 so
        // move forwarding skips it (r0 is reserved for return values).
        let mut code = vec![
            Opcode::LoadImm { dst: 0, value: 1 },
            Opcode::Move { dst: 0, src: 0 },
        ];
        move_forwarding(&mut code);
        assert_eq!(code[0], Opcode::LoadImm { dst: 0, value: 1 });
        assert_eq!(code[1], Opcode::Move { dst: 0, src: 0 });
    }

    // ========== DCE edge cases ==========

    #[test]
    fn test_dce_preserves_calls() {
        // Calls have side effects even if their result is unused
        let mut code = vec![
            Opcode::LoadImm { dst: 1, value: 0 },
            Opcode::LoadImm { dst: 2, value: 1 },
            Opcode::Call {
                func: 0,
                args_start: 1,
                arg_count: 2,
            },
            Opcode::LoadImm { dst: 0, value: 99 },
        ];
        dead_code_elimination(&mut code);
        // Call must be preserved; its arg registers (1,2) must stay alive
        assert_eq!(code[0], Opcode::LoadImm { dst: 1, value: 0 });
        assert_eq!(code[1], Opcode::LoadImm { dst: 2, value: 1 });
        assert!(matches!(code[2], Opcode::Call { .. }));
    }

    #[test]
    fn test_dce_preserves_stores() {
        // Store instructions have side effects
        let mut code = vec![
            Opcode::LoadImm { dst: 1, value: 42 },
            Opcode::LocalAddr { dst: 2, slot: 0 },
            Opcode::Store32 { addr: 2, src: 1 },
            Opcode::LoadImm { dst: 0, value: 0 },
        ];
        dead_code_elimination(&mut code);
        // Store32 and its dependencies must survive
        assert_eq!(code[0], Opcode::LoadImm { dst: 1, value: 42 });
        assert_eq!(code[1], Opcode::LocalAddr { dst: 2, slot: 0 });
        assert!(matches!(code[2], Opcode::Store32 { .. }));
    }

    #[test]
    fn test_dce_iterative_dead_chain() {
        // r3 = r1 + r2, r4 = r3 + r1, both dead.
        // First DCE pass kills r4 (unused), second pass kills r3 (now unused).
        let mut code = vec![
            Opcode::LoadImm { dst: 0, value: 99 }, // r0 live (return)
            Opcode::LoadImm { dst: 1, value: 5 },
            Opcode::LoadImm { dst: 2, value: 10 },
            Opcode::IAdd { dst: 3, a: 1, b: 2 },
            Opcode::IAdd { dst: 4, a: 3, b: 1 }, // r4 unused
        ];
        // Single pass: r4 unused → NOP [4]; but r3 now still has use_count from [4]
        dead_code_elimination(&mut code);
        assert_eq!(code[4], Opcode::Nop);
        // After first pass, r3 may still appear used. Run again:
        dead_code_elimination(&mut code);
        assert_eq!(code[3], Opcode::Nop);
        // r1, r2 only fed into dead code, run third pass:
        dead_code_elimination(&mut code);
        assert_eq!(code[1], Opcode::Nop);
        assert_eq!(code[2], Opcode::Nop);
    }

    // ========== fuse_offset_access edge cases ==========

    #[test]
    fn test_fuse_offset_store8() {
        let mut code = vec![
            Opcode::PtrAddImm {
                dst: 1,
                src: 0,
                imm: 3,
            },
            Opcode::Store8 { addr: 1, src: 2 },
        ];
        fuse_offset_access(&mut code);
        assert_eq!(
            code[0],
            Opcode::Store8Off {
                base: 0,
                offset: 3,
                src: 2
            }
        );
        assert_eq!(code[1], Opcode::Nop);
    }

    #[test]
    fn test_fuse_offset_store64() {
        let mut code = vec![
            Opcode::PtrAddImm {
                dst: 1,
                src: 0,
                imm: 24,
            },
            Opcode::Store64 { addr: 1, src: 2 },
        ];
        fuse_offset_access(&mut code);
        assert_eq!(
            code[0],
            Opcode::Store64Off {
                base: 0,
                offset: 24,
                src: 2
            }
        );
        assert_eq!(code[1], Opcode::Nop);
    }

    // ========== fuse_compare_branch edge cases ==========

    #[test]
    fn test_fuse_ilt_jump_if_not_zero() {
        // ILt + JumpIfNotZero should NOT fuse (only JumpIfZero fuses)
        let mut code = vec![
            Opcode::ILt { dst: 2, a: 0, b: 1 },
            Opcode::JumpIfNotZero { cond: 2, offset: 5 },
        ];
        let original = code.clone();
        fuse_compare_branch(&mut code);
        assert_eq!(code, original);
    }

    // ========== fuse_multiply_add tests ==========

    #[test]
    fn test_fuse_fmul_add() {
        // FMul { dst: 2 } + FAdd { dst: 3, a: 1, b: 2 } → FMulAdd { dst: 3, a: 0, b: 1, c: 1 }
        let mut code = vec![
            Opcode::FMul { dst: 2, a: 0, b: 1 },
            Opcode::FAdd { dst: 3, a: 4, b: 2 },
        ];
        fuse_multiply_add(&mut code);
        assert_eq!(
            code[0],
            Opcode::FMulAdd {
                dst: 3,
                a: 0,
                b: 1,
                c: 4
            }
        );
        assert_eq!(code[1], Opcode::Nop);
    }

    #[test]
    fn test_fuse_fmul_add_commuted() {
        // FAdd with the mul result as the first operand
        let mut code = vec![
            Opcode::FMul { dst: 2, a: 0, b: 1 },
            Opcode::FAdd { dst: 3, a: 2, b: 4 },
        ];
        fuse_multiply_add(&mut code);
        assert_eq!(
            code[0],
            Opcode::FMulAdd {
                dst: 3,
                a: 0,
                b: 1,
                c: 4
            }
        );
        assert_eq!(code[1], Opcode::Nop);
    }

    #[test]
    fn test_fuse_fmul_sub() {
        // FMul { dst: 2 } + FSub { dst: 3, a: 2, b: 4 } → FMulSub (a*b - c)
        let mut code = vec![
            Opcode::FMul { dst: 2, a: 0, b: 1 },
            Opcode::FSub { dst: 3, a: 2, b: 4 },
        ];
        fuse_multiply_add(&mut code);
        assert_eq!(
            code[0],
            Opcode::FMulSub {
                dst: 3,
                a: 0,
                b: 1,
                c: 4
            }
        );
        assert_eq!(code[1], Opcode::Nop);
    }

    #[test]
    fn test_fuse_fnmul_add() {
        // FSub { a: X, b: T } where T is the mul result → X - a*b → FNMulAdd
        let mut code = vec![
            Opcode::FMul { dst: 2, a: 0, b: 1 },
            Opcode::FSub { dst: 3, a: 4, b: 2 },
        ];
        fuse_multiply_add(&mut code);
        assert_eq!(
            code[0],
            Opcode::FNMulAdd {
                dst: 3,
                a: 0,
                b: 1,
                c: 4
            }
        );
        assert_eq!(code[1], Opcode::Nop);
    }

    #[test]
    fn test_fuse_fmul_add_multi_use_no_fuse() {
        // T is used more than once — don't fuse
        let mut code = vec![
            Opcode::FMul { dst: 2, a: 0, b: 1 },
            Opcode::FAdd { dst: 3, a: 4, b: 2 },
            Opcode::FAdd { dst: 5, a: 6, b: 2 }, // second use of reg 2
        ];
        let original = code.clone();
        fuse_multiply_add(&mut code);
        assert_eq!(code, original);
    }

    // ========== compact edge cases ==========

    #[test]
    fn test_compact_backward_jump() {
        // Backward jump (loop): Jump at index 3 targets index 1
        // offset = target - (pos+1) = 1 - 4 = -3
        let mut code = vec![
            Opcode::LoadImm { dst: 0, value: 0 },
            Opcode::LoadImm { dst: 1, value: 1 }, // loop start
            Opcode::Nop,
            Opcode::IAdd { dst: 0, a: 0, b: 1 },
            Opcode::Nop,
            Opcode::Jump { offset: -5 }, // target = 5+1+(-5) = 1
        ];
        compact(&mut code);
        // After removing 2 Nops: [LoadImm, LoadImm, IAdd, Jump]
        assert_eq!(code.len(), 4);
        // Jump at new index 3, target should be new index 1
        // offset = 1 - 3 - 1 = -3
        assert_eq!(code[3], Opcode::Jump { offset: -3 });
    }

    #[test]
    fn test_compact_no_nops() {
        let mut code = vec![
            Opcode::LoadImm { dst: 0, value: 1 },
            Opcode::LoadImm { dst: 1, value: 2 },
        ];
        let original = code.clone();
        compact(&mut code);
        assert_eq!(code, original);
    }

    #[test]
    fn test_compact_all_nops() {
        let mut code = vec![Opcode::Nop, Opcode::Nop, Opcode::Nop];
        compact(&mut code);
        assert!(code.is_empty());
    }

    // ========== compute_live_ranges tests ==========

    #[test]
    fn test_live_ranges_basic() {
        let code = vec![
            Opcode::LoadImm { dst: 0, value: 1 }, // def r0 at 0
            Opcode::LoadImm { dst: 1, value: 2 }, // def r1 at 1
            Opcode::IAdd { dst: 2, a: 0, b: 1 },  // use r0,r1 at 2; def r2 at 2
        ];
        let (def_point, last_use, is_used) = compute_live_ranges(&code);
        assert!(is_used[0] && is_used[1] && is_used[2]);
        assert_eq!(def_point[0], 0);
        assert_eq!(def_point[1], 1);
        assert_eq!(def_point[2], 2);
        assert_eq!(last_use[0], 2); // r0 last used at IAdd
        assert_eq!(last_use[1], 2); // r1 last used at IAdd
    }

    #[test]
    fn test_live_ranges_loop_extension() {
        // Backward jump extends live ranges of registers used in the loop
        let code = vec![
            Opcode::LoadImm { dst: 0, value: 0 },  // 0: def r0
            Opcode::LoadImm { dst: 1, value: 10 }, // 1: def r1
            Opcode::IAdd { dst: 0, a: 0, b: 1 },   // 2: use r0,r1 (loop body)
            Opcode::Jump { offset: -2 },           // 3: jump to index 2 (offset = 2 - 3 - 1 = -2)
        ];
        let (def_point, last_use, _is_used) = compute_live_ranges(&code);
        // r1 is defined before loop (at 1), used in loop body (at 2).
        // Backward jump from 3 to 2 should extend r1's last_use to 3 (loop end).
        assert_eq!(def_point[1], 1);
        assert!(
            last_use[1] >= 3,
            "r1 last_use should be extended to loop end, got {}",
            last_use[1]
        );
    }

    #[test]
    fn test_live_ranges_unused_register() {
        let code = vec![
            Opcode::LoadImm { dst: 5, value: 42 }, // r5 defined but never used
        ];
        let (_def_point, _last_use, is_used) = compute_live_ranges(&code);
        // r5 is "used" because it has a def point (get_dst returns it)
        assert!(is_used[5]);
        // But registers 0-4, 6-255 should not be used
        assert!(!is_used[0]);
        assert!(!is_used[1]);
    }

    // ========== copy_coalesce tests ==========

    #[test]
    fn test_copy_coalesce_basic() {
        // r1 = 42, Move r1 → r2, use r2
        // r1 dies at the Move, r2 is born at the Move → can coalesce
        let mut code = vec![
            Opcode::LoadImm { dst: 1, value: 42 },
            Opcode::Move { dst: 2, src: 1 },
            Opcode::PrintI32 { src: 2 },
        ];
        copy_coalesce(&mut code, 0);
        // Move should be eliminated; r1 and r2 merged to same register
        assert!(matches!(code[1], Opcode::Nop));
        // The PrintI32 should use whichever register the coalescer chose (the lower one = 1)
        assert!(matches!(code[2], Opcode::PrintI32 { src: 1 }));
    }

    #[test]
    fn test_copy_coalesce_skip_call_args() {
        // Registers used as call args shouldn't be coalesced (contiguity requirement)
        let mut code = vec![
            Opcode::LoadImm { dst: 3, value: 1 },
            Opcode::Move { dst: 4, src: 3 },
            Opcode::Call {
                func: 0,
                args_start: 4,
                arg_count: 1,
            },
        ];
        copy_coalesce(&mut code, 0);
        // r4 is a call arg → should NOT be coalesced
        assert!(matches!(code[1], Opcode::Move { dst: 4, src: 3 }));
    }

    #[test]
    fn test_copy_coalesce_self_move() {
        // Move { dst: 1, src: 1 } → should be eliminated as Nop
        let mut code = vec![
            Opcode::LoadImm { dst: 1, value: 5 },
            Opcode::Move { dst: 1, src: 1 },
            Opcode::PrintI32 { src: 1 },
        ];
        copy_coalesce(&mut code, 0);
        assert_eq!(code[1], Opcode::Nop);
    }

    #[test]
    fn test_copy_coalesce_interference() {
        // r1 and r2 both live at the same time → cannot coalesce
        let mut code = vec![
            Opcode::LoadImm { dst: 1, value: 1 },
            Opcode::LoadImm { dst: 2, value: 2 },
            Opcode::Move { dst: 3, src: 1 }, // r1 still live (used below)
            Opcode::IAdd { dst: 0, a: 1, b: 2 },
        ];
        copy_coalesce(&mut code, 0);
        // r1 doesn't die at the Move (it's used at IAdd), so can't coalesce
        assert!(matches!(code[2], Opcode::Move { dst: 3, src: 1 }));
    }

    // ========== register_allocation tests ==========

    #[test]
    fn test_register_allocation_compacts() {
        // Uses r0, r5, r10 → should be compacted to r0, r1, r2
        let mut code = vec![
            Opcode::LoadImm { dst: 5, value: 1 },
            Opcode::LoadImm { dst: 10, value: 2 },
            Opcode::IAdd {
                dst: 0,
                a: 5,
                b: 10,
            },
        ];
        let (count, mapping) = register_allocation(&mut code, 0);
        // r0 pinned to preg 0
        assert_eq!(mapping[0], 0);
        // r5 and r10 should map to pregs 1 and 2 (or 2 and 1)
        assert!(mapping[5] < count as Reg);
        assert!(mapping[10] < count as Reg);
        assert_ne!(mapping[5], mapping[10]);
        assert!(count <= 3, "expected at most 3 pregs, got {}", count);
        // Verify instruction was rewritten
        if let Opcode::IAdd { dst, a, b } = code[2] {
            assert_eq!(dst, 0);
            assert_eq!(a, mapping[5]);
            assert_eq!(b, mapping[10]);
        } else {
            panic!("expected IAdd");
        }
    }

    #[test]
    fn test_register_allocation_reuses_expired() {
        // r1 used then dead, r2 used then dead → should reuse same preg
        let mut code = vec![
            Opcode::LoadImm { dst: 1, value: 1 },
            Opcode::Move { dst: 0, src: 1 }, // r1 dies here
            Opcode::LoadImm { dst: 2, value: 2 },
            Opcode::IAdd { dst: 0, a: 0, b: 2 }, // r2 dies here
        ];
        let (count, _mapping) = register_allocation(&mut code, 0);
        // r0 always needed; r1 and r2 don't overlap, so can share → 2 pregs total
        assert!(count <= 2, "expected ≤2 pregs, got {}", count);
    }

    #[test]
    fn test_register_allocation_preserves_call_arg_contiguity() {
        // Call args r3,r4 must remain contiguous after allocation
        let mut code = vec![
            Opcode::LoadImm { dst: 3, value: 10 },
            Opcode::LoadImm { dst: 4, value: 20 },
            Opcode::Call {
                func: 0,
                args_start: 3,
                arg_count: 2,
            },
            Opcode::LoadImm { dst: 0, value: 0 },
        ];
        let (_count, mapping) = register_allocation(&mut code, 0);
        // The mapped registers for r3 and r4 must be contiguous
        let p3 = mapping[3];
        let p4 = mapping[4];
        assert_eq!(
            p4,
            p3 + 1,
            "call args must be contiguous: r3→{}, r4→{}",
            p3,
            p4
        );
        // Verify the Call instruction was updated
        if let Opcode::Call {
            args_start,
            arg_count,
            ..
        } = code[2]
        {
            assert_eq!(args_start, p3);
            assert_eq!(arg_count, 2);
        } else {
            panic!("expected Call");
        }
    }

    #[test]
    fn test_register_allocation_empty_code() {
        let mut code: Vec<Opcode> = vec![];
        let result = optimize(&mut code, 0, 0, &HashSet::new());
        assert!(result.is_none());
    }

    // ========== full optimize pipeline ==========

    #[test]
    fn test_optimize_pipeline_simple() {
        // LoadImm → Move → PrintI32
        // move_forwarding merges LoadImm+Move, DCE keeps PrintI32 alive
        let mut code = vec![
            Opcode::LoadImm { dst: 5, value: 42 },
            Opcode::Move { dst: 10, src: 5 },
            Opcode::PrintI32 { src: 10 },
        ];
        let result = optimize(&mut code, 0, 0, &HashSet::new());
        assert!(result.is_some());
        // After optimize, code still has Nops; need compact to remove them
        compact(&mut code);
        // Should be: LoadImm + PrintI32 (move eliminated, regs compacted)
        assert_eq!(code.len(), 2);
        // First instruction loads a value, second prints it
        assert!(matches!(code[0], Opcode::LoadImm { .. }));
        assert!(matches!(code[1], Opcode::PrintI32 { .. }));
    }

    #[test]
    fn test_optimize_pipeline_fuse_and_compact() {
        // LocalAddr + Load32 should fuse to LoadSlot32, then Nop gets stripped
        let mut code = vec![
            Opcode::LocalAddr { dst: 3, slot: 8 },
            Opcode::Load32 { dst: 0, addr: 3 },
        ];
        let result = optimize(&mut code, 0, 0, &HashSet::new());
        assert!(result.is_some());
        compact(&mut code);
        assert_eq!(code.len(), 1);
        assert!(matches!(code[0], Opcode::LoadSlot32 { .. }));
    }

    #[test]
    fn test_move_forwarding_then_dce() {
        // Move into r0 is not forwarded (r0 is reserved for return values).
        // The Move stays, and DCE preserves both since r0 is implicitly live.
        let mut code = vec![
            Opcode::LoadImm { dst: 2, value: 42 },
            Opcode::Move { dst: 0, src: 2 }, // r0 is return, r2 only used here
        ];
        move_forwarding(&mut code);
        assert_eq!(code[0], Opcode::LoadImm { dst: 2, value: 42 });
        assert_eq!(code[1], Opcode::Move { dst: 0, src: 2 });
        dead_code_elimination(&mut code);
        // Both survive: r2 is used by Move, r0 is implicitly live (return value).
        assert_eq!(code[0], Opcode::LoadImm { dst: 2, value: 42 });
        assert_eq!(code[1], Opcode::Move { dst: 0, src: 2 });
    }

    // ========== replace_reg_uses_until_clobber tests ==========

    #[test]
    fn test_replace_reg_uses_stops_at_clobber() {
        let targets = HashSet::new();
        let mut code = vec![
            Opcode::IAdd { dst: 2, a: 0, b: 1 },   // uses r1
            Opcode::LoadImm { dst: 0, value: 99 }, // clobbers r0 (the new_reg)
            Opcode::ISub { dst: 3, a: 0, b: 1 },   // should NOT be rewritten
        ];
        // Replace r1 with r0, starting from index 0
        replace_reg_uses_until_clobber(&mut code, 0, 1, 0, &targets);
        // First instruction: r1 replaced with r0
        assert_eq!(code[0], Opcode::IAdd { dst: 2, a: 0, b: 0 });
        // Third instruction: r0 was clobbered at [1], so replacement stopped
        assert_eq!(code[2], Opcode::ISub { dst: 3, a: 0, b: 1 });
    }

    #[test]
    fn test_replace_reg_uses_stops_at_jump_target() {
        let mut targets = HashSet::new();
        targets.insert(1usize); // index 1 is a jump target
        let mut code = vec![
            Opcode::IAdd { dst: 2, a: 0, b: 1 }, // uses r1
            Opcode::ISub { dst: 3, a: 0, b: 1 }, // at jump target → stop before this
        ];
        replace_reg_uses_until_clobber(&mut code, 0, 1, 0, &targets);
        // Replacement should stop at index 1 (jump target), but index 0 is before it
        assert_eq!(code[0], Opcode::IAdd { dst: 2, a: 0, b: 0 });
        // Index 1 NOT reached (replacement stopped before jump target)
        assert_eq!(code[1], Opcode::ISub { dst: 3, a: 0, b: 1 });
    }

    #[test]
    fn test_replace_reg_uses_stops_at_call() {
        let targets = HashSet::new();
        let mut code = vec![
            Opcode::IAdd { dst: 2, a: 0, b: 1 },
            Opcode::Call {
                func: 0,
                args_start: 0,
                arg_count: 1,
            },
            Opcode::ISub { dst: 3, a: 0, b: 1 },
        ];
        replace_reg_uses_until_clobber(&mut code, 0, 1, 0, &targets);
        assert_eq!(code[0], Opcode::IAdd { dst: 2, a: 0, b: 0 });
        // Call stops replacement; instruction after call untouched
        assert_eq!(code[2], Opcode::ISub { dst: 3, a: 0, b: 1 });
    }
}
