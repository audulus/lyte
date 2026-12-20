//! Stack IR instruction set for a Silverfir-nano-style interpreter.
//!
//! This defines a stack-based bytecode designed for efficient interpretation
//! with instruction fusion, TOS register windows, and `preserve_none` dispatch.
//!
//! Key design properties:
//! - Operand stack is implicit (instructions pop inputs, push outputs)
//! - Locals are separate numbered slots, preserved across calls
//! - Stack heights are statically known at each instruction
//! - Common sequences (local.get + arithmetic) are fusable

use std::collections::HashMap;
use std::fmt;

use crate::defs::Name;

/// C ABI return type for a stack extern call.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum StackExternRet {
    Void,
    Bool,
    I32,
    F32,
    F64,
    Ptr,
}

impl StackExternRet {
    pub fn encode(self) -> u8 {
        match self {
            StackExternRet::Void => 0,
            StackExternRet::Bool => 1,
            StackExternRet::I32 => 2,
            StackExternRet::F32 => 3,
            StackExternRet::F64 => 4,
            StackExternRet::Ptr => 5,
        }
    }
}

/// Stack IR instruction.
///
/// All values on the operand stack are 64-bit (i64/f64/pointer).
/// Type-specific instructions interpret the bits appropriately.
#[derive(Clone, Debug, PartialEq)]
pub enum StackOp {
    // === Constants (push 1) ===
    I64Const(i64),
    F32Const(f32),
    F64Const(f64),

    // === Local variables ===
    /// Push the value of scalar local N onto the stack.
    LocalGet(u32),
    /// Pop the top of stack into scalar local N.
    LocalSet(u32),
    /// Copy top of stack into scalar local N (don't pop).
    LocalTee(u32),
    /// Push the memory address of local slot N.
    LocalAddr(u32),

    // === Global variables ===
    /// Push the address of a global at the given byte offset.
    GlobalAddr(i32),

    // === Integer arithmetic (pop 2, push 1 unless noted) ===
    //
    // Stack slots hold i32 values sign-extended and u32 values
    // zero-extended to 64 bits. IAdd, ISub, IMul, IDiv, IPow, INeg and
    // IAddImm (and their fused forms) are i32 ops: they wrap to 32 bits and
    // sign-extend the result, like the JIT. Codegen follows them with
    // I64ToU32 for u32 operands. Address arithmetic uses the 64-bit
    // PtrAdd, PtrMul and PtrAddImm.
    IAdd,
    ISub,
    IMul,
    /// i32::MIN / -1 == i32::MIN.
    IDiv,
    UDiv,
    /// Remainder of the 64-bit slot values: exact for normalized i32 and
    /// u32 operands.
    IRem,
    IPow,
    /// Pop 1, push 1: negate.
    INeg,
    /// Pop 1, push 1: add signed immediate.
    IAddImm(i32),

    // === 64-bit address arithmetic ===
    PtrAdd,
    PtrMul,
    /// Pop 1, push 1: add signed immediate.
    PtrAddImm(i32),

    // (Float32 arithmetic is F-window only — see F32ConstF, FAddF, etc.
    // below. The int-window variants were removed.)

    // === Float64 arithmetic ===
    DAdd,
    DSub,
    DMul,
    DDiv,
    DPow,
    DNeg,

    // === Comparisons (pop 2, push i64 0 or 1) ===
    IEq,
    INe,
    ILt,
    ILe,
    IGt,
    IGe,
    ULt,
    UGt,
    // (f32 comparisons are F-window only — see FEqF, FNeF, etc. below.)
    DEq,
    DLt,
    DLe,

    // === Bitwise ===
    And,
    Or,
    Xor,
    /// Pop 1, push 1.
    Not,
    Shl,
    Shr,
    UShr,

    // === Type conversions (pop 1, push 1) ===
    // (f32↔i32 conversions are F-window variants — I32ToF32F, F32ToI32F.)
    I32ToF64,
    F64ToI32,
    F32ToF64,
    F64ToF32,
    I32ToI8,
    I8ToI32,
    I64ToU32,
    /// Sign-extend the low 32 bits (normalize an i32 after a left shift).
    I64ToI32,

    // === Memory loads (pop addr, push value) ===
    Load8,
    Load32,
    Load64,
    /// Pop base, push *(i32*)(base + offset). Sign-extended to i64.
    Load32Off(i32),
    /// Pop base, push *(i64*)(base + offset).
    Load64Off(i32),

    // === Memory stores (pop value, pop addr) ===
    Store8,
    Store32,
    Store64,
    /// Pop value, pop base, *(i8*)(base + offset) = value.
    Store8Off(i32),
    /// Pop value, pop base, *(i32*)(base + offset) = value.
    Store32Off(i32),
    /// Pop value, pop base, *(i64*)(base + offset) = value.
    Store64Off(i32),

    // === Bulk memory ===
    /// Pop src, pop dst, copy N bytes.
    MemCopy(u32),
    /// Pop dst, zero N bytes.
    MemZero(u32),
    /// Pop b, pop a, push 1 if equal, 0 otherwise.
    MemEq(u32),
    MemNe(u32),

    // === Slice operations ===
    SliceEq(u32),
    SliceNe(u32),
    /// Pop index, pop slice_fat_ptr, push i32 value.
    SliceLoad32,
    /// Pop value, pop index, pop slice_fat_ptr.
    SliceStore32,

    // === Control flow ===
    /// Unconditional relative jump.
    Jump(i32),
    /// Pop condition, jump if zero.
    JumpIfZero(i32),
    /// Pop condition, jump if non-zero.
    JumpIfNotZero(i32),

    // === Function calls ===
    /// Pop N args (first arg deepest), call function, push result.
    /// `preserve` is the number of caller TOS values below the args that
    /// must be spilled to memory before the call (non-arg live TOS values,
    /// 0..=4 - args). Filled in by a post-codegen pass from static stack
    /// depth; codegen emits 0 as a placeholder.
    Call {
        func: u32,
        args: u8,
        preserve: u8,
    },
    /// Pop N C-level args (first arg deepest), call extern function from globals, push result.
    CallExtern {
        globals_offset: i32,
        args: u8,
        ret: StackExternRet,
    },
    /// Pop func_idx, pop N args, call, push result.
    CallIndirect {
        args: u8,
    },
    /// Pop fat_ptr_addr, pop N args, call closure, push result.
    CallClosure {
        args: u8,
    },
    /// Pop result value, return to caller.
    Return,
    /// Return without a value (void functions).
    ReturnVoid,

    // === Stack manipulation ===
    /// Pop and discard top of stack.
    Drop,

    // === Math builtins (pop 1, push 1) ===
    // (f32 math intrinsics are F-window only — see SinF32F, CosF32F,
    // etc. in the float-window section below.)
    SinF64,
    CosF64,
    TanF64,
    AsinF64,
    AcosF64,
    AtanF64,
    SinhF64,
    CoshF64,
    TanhF64,
    AsinhF64,
    AcoshF64,
    AtanhF64,
    LnF64,
    ExpF64,
    Exp2F64,
    Log10F64,
    Log2F64,
    SqrtF64,
    AbsF64,
    FloorF64,
    CeilF64,
    /// Pop 1, push i64 (1 if NaN, 0 otherwise).
    IsnanF64,
    /// Pop 1, push i64 (1 if infinite, 0 otherwise).
    IsinfF64,
    /// Pop 2, push 1.
    Atan2F64,

    // === Debug ===
    /// Pop and print as i32.
    PrintI32,
    /// (f32 print is PrintF32F — F-window only.)
    /// Pop and print as char.
    Putc,
    /// Pop, panic if zero.
    Assert,

    /// Pop a `require` clause's value; trap with "require clause failed" if
    /// it's zero (dynamic checks only).
    CheckRequire(u32),
    /// Trap with "division by zero" if TOS, an integer divisor, is zero.
    /// Leaves the stack as it was (dynamic checks only).
    CheckDivisor(u32),

    // === Bounds-checked indexing (emitted only with dynamic checks) ===
    //
    // Each does what the op without `Checked` in its name does, after
    // trapping with "index out of bounds" unless the index is below the
    // length: the slice's length field, or the immediate `n` for a local
    // array. The compare is unsigned, so a negative index traps too.
    //
    // The last field of each (and of `CheckRequire`) is the check's site,
    // its index in the program's `check_sites`, which a failed check
    // reports. It isn't encoded in the instruction: the interpreter records
    // which instruction trapped, and the bridge maps that back to the site.
    /// Checked `SliceLoad32`.
    CheckedSliceLoad32(u32),
    /// Checked `SliceStore32`.
    CheckedSliceStore32(u32),
    /// Checked `SliceLoad32F`.
    CheckedSliceLoad32F(u32),
    /// Checked `SliceStore32F`.
    CheckedSliceStore32F(u32),
    /// Checked `FusedAddrGetSliceLoad32(slot, idx_local)`.
    CheckedFusedAddrGetSliceLoad32(u32, u32, u32),
    /// Checked `FusedAddrGetSliceStore32(slot, idx_local)`.
    CheckedFusedAddrGetSliceStore32(u32, u32, u32),
    /// Checked `FusedAddrGetSliceLoad32F(slot, idx_local)`.
    CheckedFusedAddrGetSliceLoad32F(u32, u32, u32),
    /// Checked `FusedAddrGetSliceStore32F(slot, idx_local)`.
    CheckedFusedAddrGetSliceStore32F(u32, u32, u32),
    /// Checked `FusedTeeSliceStore32(tee_local, slot, idx_local)`.
    CheckedFusedTeeSliceStore32(u32, u32, u32, u32),
    /// Checked `FusedTeeSliceStore32F(tee_local, slot, idx_local)`.
    CheckedFusedTeeSliceStore32F(u32, u32, u32, u32),
    /// Checked `FusedLocalArrayLoad32(slot, idx_local)`; the third
    /// immediate is the array's length.
    CheckedFusedLocalArrayLoad32(u32, u32, u32, u32),
    /// Checked `FusedLocalArrayStore32(slot, idx_local)`, with length.
    CheckedFusedLocalArrayStore32(u32, u32, u32, u32),
    /// Checked `FusedLocalArrayLoad32F(slot, idx_local)`, with length.
    CheckedFusedLocalArrayLoad32F(u32, u32, u32, u32),
    /// Checked `FusedLocalArrayStore32F(slot, idx_local)`, with length.
    CheckedFusedLocalArrayStore32F(u32, u32, u32, u32),
    /// Pop index, pop a slice's fat pointer, push the address of element
    /// `index` (data + index * elem_size), checked against the slice's
    /// length.
    CheckedSliceIndexAddr(u32, u32),
    /// Pop index, pop an array's base address, push base + index *
    /// elem_size, checked against the length. Immediates: (len, elem_size).
    CheckedArrayIndexAddr(u32, u32, u32),

    /// Push the closure pointer set by the most recent CallClosure.
    GetClosurePtr,

    // === Fused superinstructions (generated by stack_optimize) ===

    // (The int-window f32 fusions — FusedGetGetFMul/FAdd/FSub,
    // FusedGetFMul/FAdd/FSub, FusedFMulFAdd/FSub,
    // FusedGetAddrFMulFAdd/FSub, and the FW-peephole outputs
    // FusedGetGetFMulFW / FusedGetAddrFMulF*FW / LocalSetL*FW — were
    // all removed. f32 fusion happens in F-variants only, in the
    // float-window section below.)
    /// locals[a] + locals[b] (i64). Pop 0, push 1.
    FusedGetGetIAdd(u32, u32),
    /// locals[a] < locals[b] (i64 signed). Pop 0, push 1.
    FusedGetGetILt(u32, u32),
    /// Push *(i32*)(lm + slot*8 + offset). Pop 0, push 1.
    FusedAddrLoad32Off(u32, i32),
    /// locals[dst] = locals[src] + imm. Pop 0, push 0.
    FusedGetAddImmSet(u32, i32, u32),
    /// if !(locals[a] < locals[b]) jump. Pop 0, push 0.
    FusedGetGetILtJumpIfZero(u32, u32, i32),
    /// if any packed `(idx < len)` check fails, jump. Pop 0, push 0.
    FusedBoundsCheck1JumpIfZero([u8; 2], i32),
    FusedBoundsCheck2JumpIfZero([u8; 4], i32),
    FusedBoundsCheck3JumpIfZero([u8; 6], i32),
    FusedBoundsCheck4JumpIfZero([u8; 8], i32),
    FusedBoundsCheck5JumpIfZero([u8; 10], i32),
    FusedBoundsCheck6JumpIfZero([u8; 12], i32),
    FusedBoundsCheck7JumpIfZero([u8; 14], i32),
    FusedBoundsCheck8JumpIfZero([u8; 16], i32),
    /// locals[n] = const. Pop 0, push 0.
    FusedConstSet(i64, u32),
    /// locals[n] = f32 const. Pop 0, push 0.
    FusedF32ConstSet(f32, u32),
    /// Push slice_data[locals[idx] * 4] from slice at lm+slot*8. Pop 0, push 1.
    FusedAddrGetSliceLoad32(u32, u32),
    /// *(i32*)(slice_data + locals[idx]*4) = TOS. Pop 1, push 0.
    FusedAddrGetSliceStore32(u32, u32),
    /// Push *(i32*)((uint8_t*)(locals + slot) + locals[idx]*4). Pop 0, push 1.
    /// Fast load from an inline local fixed-size array (no fat-pointer
    /// indirection like the slice variant — the data is inline in the frame).
    FusedLocalArrayLoad32(u32, u32),
    /// *(i32*)((uint8_t*)(locals + slot) + locals[idx]*4) = TOS. Pop 1, push 0.
    FusedLocalArrayStore32(u32, u32),

    /// locals[b] = locals[a]. Pop 0, push 0.
    FusedGetSet(u32, u32),
    /// locals[dst] = *(i32*)(lm + slot*8 + off). Pop 0, push 0.
    FusedAddrLoad32OffSet(u32, i32, u32),
    /// *(i32*)(lm + slot*8 + off) = locals[src]. Pop 0, push 0.
    FusedAddrImmGetStore32(u32, i32, u32),
    /// locals[dst] = locals[a] + locals[b] (f32). Pop 0, push 0.
    FusedGetGetFAddSet(u32, u32, u32),
    /// locals[dst] = locals[a] - locals[b] (f32). Pop 0, push 0.
    FusedGetGetFSubSet(u32, u32, u32),
    /// locals[dst] = locals[a] * locals[b] (f32). Pop 0, push 0.
    FusedGetGetFMulSet(u32, u32, u32),
    /// locals[dst] = locals[a] / locals[b] (f32). Pop 0, push 0.
    FusedGetGetFDivSet(u32, u32, u32),
    /// locals[dst] = locals[a] + locals[b] (i64). Pop 0, push 0.
    FusedGetGetIAddSet(u32, u32, u32),
    /// locals[dst] = locals[a] - locals[b] (i64). Pop 0, push 0.
    FusedGetGetISubSet(u32, u32, u32),
    /// locals[dst] = locals[a] * locals[b] (i64). Pop 0, push 0.
    FusedGetGetIMulSet(u32, u32, u32),
    /// Copy struct field: *(i32*)(lm+s*8+dst_off) = *(i32*)(lm+s*8+src_off). Pop 0, push 0.
    FusedFieldCopy32(u32, i32, i32),
    /// locals[n] = TOS; slice[locals[idx]*4] = TOS; pop. Combines local.tee + slice store.
    /// Args: n (local to tee), s (slice slot), idx (index local).
    FusedTeeSliceStore32(u32, u32, u32),
    // (FusedTeeSinCosSet removed — the twiddle-factor fusion matched
    // int-window CosF32/SinF32, which no longer exist. The F-variant
    // fusion for the same pattern is a future optimization.)

    // === Float-window (FP register) ops — the only path for f32 ===
    //
    // f32 values live in f0..f3, the FP TOS window (v0-v3 on aarch64,
    // xmm0-xmm3 on x86-64). Every f32 op reads and writes f0..f3
    // directly, so f32 arithmetic never visits a GPR and never pays a
    // GPR↔FP crossing. The legacy integer-window f32 ops were removed
    // because the F handlers are strictly shorter (3+ fewer fmov
    // crossings per hot op) — see docs/FP_CODEGEN_PLAN.md.
    //
    // The window is typed as `float`, not `double`, so f32 arithmetic
    // compiles to direct single-precision FMA/fadd/... without the
    // fcvt round-trips that a double-typed window forces on every op
    // (see §12.2 of the plan).
    /// Push an f32 constant onto the float window.
    F32ConstF(f32),
    /// Push the value of scalar local N (interpreted as f32) onto the float window.
    LocalGetF(u32),
    /// Pop top of float window into scalar local N (stored as f32 bit pattern).
    LocalSetF(u32),
    /// Copy top of float window into scalar local N (don't pop).
    LocalTeeF(u32),
    /// Pop and discard top of float window.
    DropF,

    // Float arithmetic (binary, pop 2 push 1, all in f-window).
    FAddF,
    FSubF,
    FMulF,
    FDivF,
    FPowF,
    /// Pop 1 push 1 (negate) on f-window.
    FNegF,

    // Float comparisons: pop 2 from f-window, push 0/1 to **int** window.
    FEqF,
    FNeF,
    FLtF,
    FLeF,
    FGtF,
    FGeF,

    // Conversions / window crossings
    /// Pop f0 (as float), push int t0 (= signed i32 cast).
    F32ToI32F,
    /// Pop t0 (as i32), push f0.
    I32ToF32F,
    /// Pop f0, push t0 holding the f32 bit pattern (no numeric conversion).
    /// Used at function-call boundaries where args/returns are passed via
    /// the integer locals path.
    FToBitsF,
    /// Inverse of FToBitsF.
    BitsToFF,
    /// Pop index and slice_fat_ptr from the int window, push f32 to f0.
    SliceLoad32F,
    /// Pop f0, then pop index and slice_fat_ptr from the int window.
    SliceStore32F,

    // Float memory loads: pop address from int window, push float to f0.
    LoadF32F,
    LoadF32OffF(i32),
    // Float memory stores: pop float from f0, pop address from int window.
    StoreF32F,
    StoreF32OffF(i32),

    // Float math intrinsics — all read f0, write f0.
    SinF32F,
    CosF32F,
    TanF32F,
    AsinF32F,
    AcosF32F,
    AtanF32F,
    SinhF32F,
    CoshF32F,
    TanhF32F,
    AsinhF32F,
    AcoshF32F,
    AtanhF32F,
    LnF32F,
    ExpF32F,
    Exp2F32F,
    Log10F32F,
    Log2F32F,
    SqrtF32F,
    AbsF32F,
    FloorF32F,
    CeilF32F,
    /// Read f0 and f1, push result to f0.
    Atan2F32F,
    /// Pop f0, push int t0 (1 if NaN, else 0).
    IsnanF32F,
    /// Pop f0, push int t0 (1 if infinite, else 0).
    IsinfF32F,

    // Debug
    /// Pop f0, printf as f32.
    PrintF32F,

    // === Float-window fused superinstructions (Phase 5) ===
    /// f0 = locals[a] + locals[b] (f32). Pop 0, push 1.
    FusedGetGetFAddF(u32, u32),
    /// f0 = locals[a] - locals[b] (f32).
    FusedGetGetFSubF(u32, u32),
    /// f0 = locals[a] * locals[b] (f32).
    FusedGetGetFMulF(u32, u32),
    /// f0 = f0 * locals[a] (f32). Pop 0, push 0.
    FusedGetFMulF(u32),
    /// f0 = f0 + locals[a] (f32).
    FusedGetFAddF(u32),
    /// f0 = f0 - locals[a] (f32).
    FusedGetFSubF(u32),
    /// Pop f0=b, f1=a, f2=c (in f-window), push c + a*b. 3→1.
    FusedFMulFAddF,
    /// Same but a*b - c — i.e. push c - a*b.
    FusedFMulFSubF,
    /// Pop f0=b, f1=a, f2=c; locals[dst] = c + a*b. 3→0.
    FusedFMulFAddSetF(u32),
    /// Pop f0=b, f1=a, f2=c; locals[dst] = c - a*b. 3→0.
    FusedFMulFSubSetF(u32),
    /// f0 = f0 + locals[a] * locals[b] (f32). Pop 0, push 0.
    FusedGetGetFMulFAddF(u32, u32),
    /// f0 = f0 - locals[a] * locals[b] (f32). Pop 0, push 0.
    FusedGetGetFMulFSubF(u32, u32),
    /// f0 = sum of 2 signed local-local products. `sub_mask` bits select subtraction.
    FusedGetGetFMulSum2F([u8; 4], u8),
    /// f0 = sum of 3 signed local-local products. `sub_mask` bits select subtraction.
    FusedGetGetFMulSum3F([u8; 6], u8),
    /// f0 = sum of 4 signed local-local products. `sub_mask` bits select subtraction.
    FusedGetGetFMulSum4F([u8; 8], u8),
    /// f0 = sum of 5 signed local-local products. `sub_mask` bits select subtraction.
    FusedGetGetFMulSum5F([u8; 10], u8),
    /// f0 = sum of 6 signed local-local products. `sub_mask` bits select subtraction.
    FusedGetGetFMulSum6F([u8; 12], u8),
    /// f0 = sum of 7 signed local-local products. `sub_mask` bits select subtraction.
    FusedGetGetFMulSum7F([u8; 14], u8),
    /// f0 = sum of 8 signed local-local products. `sub_mask` bits select subtraction.
    FusedGetGetFMulSum8F([u8; 16], u8),
    /// f0 = f0 + locals[a] * load_f32(slot, off). Pop 0, push 0.
    FusedGetAddrFMulFAddF(u32, u32, i32),
    /// f0 = f0 - locals[a] * load_f32(slot, off).
    FusedGetAddrFMulFSubF(u32, u32, i32),
    /// f0 = load_f32(slot, off). Pop 0, push 1.
    FusedAddrLoad32OffF(u32, i32),
    /// f0 = slice[locals[idx] * 4] from slice at slot (f32).
    FusedAddrGetSliceLoad32F(u32, u32),
    /// Pop f0, store to slice[locals[idx] * 4] at slot.
    FusedAddrGetSliceStore32F(u32, u32),
    /// Float-window mirror of FusedTeeSliceStore32: pop f0, write its bits
    /// to locals[n], and also store it as f32 to slice[locals[idx]*4] at
    /// `slot`. Order: (local_idx_n, slot, idx_local). Pops 1 from f-window.
    FusedTeeSliceStore32F(u32, u32, u32),
    /// f0 = local_array[locals[idx] * 4] at slot.
    FusedLocalArrayLoad32F(u32, u32),
    /// Pop f0, store to local_array[locals[idx] * 4] at slot.
    FusedLocalArrayStore32F(u32, u32),
    /// locals[dst] = locals[src] (f32). No stack change.
    FusedGetSetF(u8, u8),
    /// Sequential float local copies packed as src0,dst0,src1,dst1,...
    FusedGetSet2F([u8; 4]),
    FusedGetSet3F([u8; 6]),
    FusedGetSet4F([u8; 8]),
    FusedGetSet5F([u8; 10]),
    FusedGetSet6F([u8; 12]),
    FusedGetSet7F([u8; 14]),
    FusedGetSet8F([u8; 16]),
    /// if !(f0 > const) jump. Pop 1 (f-window), conditionally jump.
    FusedF32ConstFGtJumpIfZeroF(f32, i32),
    /// if !(locals[n] > const) jump. Pop 0, conditionally jump.
    FusedGetF32ConstFGtJumpIfZeroF(u32, f32, i32),

    // === Double-window (D) ops — the f64 analogue of the float window ===
    // f64 values live in a parallel 4-slot FP register window (d0..d3),
    // spilling through `dfsp`. These mirror the F-window ops one-for-one
    // so f64 arithmetic stays in FP registers and never pays the GPR↔FP
    // crossing the old int-window f64 path forced on every op.
    /// Push an f64 constant onto the double window.
    F64ConstD(f64),
    /// Push scalar local N (interpreted as f64) onto the double window.
    LocalGetD(u32),
    /// Pop top of double window into scalar local N (stored as f64 bits).
    LocalSetD(u32),
    /// Copy top of double window into scalar local N (don't pop).
    LocalTeeD(u32),
    /// Pop and discard top of double window.
    DropD,

    // Double arithmetic (binary pop 2 push 1, all in d-window).
    DAddD,
    DSubD,
    DMulD,
    DDivD,
    DPowD,
    /// Pop 1 push 1 (negate) on d-window.
    DNegD,

    // Double comparisons: pop 2 from d-window, push 0/1 to the int window.
    DEqD,
    DNeD,
    DLtD,
    DLeD,
    DGtD,
    DGeD,

    // Crossings between the double window and the int / float windows.
    /// Pop d0 (f64), push i32 (truncated) to int window.
    F64ToI32D,
    /// Pop i32 from int window, push f64 to d-window.
    I32ToF64D,
    /// Pop d0, push its raw u64 bit pattern to the int window (call/return
    /// bridge — mirrors FToBitsF).
    DToBitsD,
    /// Pop u64 bits from int window, push as f64 to d-window (mirrors BitsToFF).
    BitsToDD,
    /// Pop f0 (f32) from the float window, push widened f64 to d-window.
    F32ToF64D,
    /// Pop d0 (f64) from the double window, push narrowed f32 to f-window.
    F64ToF32D,

    // Double memory loads/stores: address comes from the int window, the
    // value lives in the d-window.
    LoadF64D,
    LoadF64OffD(i32),
    StoreF64D,
    StoreF64OffD(i32),

    // Double math intrinsics (pop 1 push 1 in d-window unless noted).
    SinF64D,
    CosF64D,
    TanF64D,
    AsinF64D,
    AcosF64D,
    AtanF64D,
    SinhF64D,
    CoshF64D,
    TanhF64D,
    AsinhF64D,
    AcoshF64D,
    AtanhF64D,
    LnF64D,
    ExpF64D,
    Exp2F64D,
    Log10F64D,
    Log2F64D,
    SqrtF64D,
    AbsF64D,
    FloorF64D,
    CeilF64D,
    /// Pop d0, push i32 0/1 to int window.
    IsnanF64D,
    IsinfF64D,
    /// Pop 2 from d-window, push 1 (atan2).
    Atan2F64D,
    /// Pop d0 and print it.
    PrintF64D,

    // === Double-window fused superinstructions (mirror the F-window set) ===
    /// Push locals[a] * locals[b] onto the d-window.
    FusedGetGetDMulD(u32, u32),
    /// d0 += locals[a] * locals[b] (accumulate; net 0 on the d-window).
    FusedGetGetDMulDAddD(u32, u32),
    /// d0 -= locals[a] * locals[b].
    FusedGetGetDMulDSubD(u32, u32),
    /// Fused multiply-accumulate sum: read N (local,local) pairs, multiply
    /// each, sum with per-term add/sub from the mask, push one result.
    FusedGetGetDMulSum2D([u8; 4], u8),
    FusedGetGetDMulSum3D([u8; 6], u8),
    FusedGetGetDMulSum4D([u8; 8], u8),
    FusedGetGetDMulSum5D([u8; 10], u8),
    FusedGetGetDMulSum6D([u8; 12], u8),
    FusedGetGetDMulSum7D([u8; 14], u8),
    FusedGetGetDMulSum8D([u8; 16], u8),
    /// d-window variable-move chains: locals[dst] = locals[src] (×N).
    FusedGetSetD(u8, u8),
    FusedGetSet2D([u8; 4]),
    FusedGetSet3D([u8; 6]),
    FusedGetSet4D([u8; 8]),
    FusedGetSet5D([u8; 10]),
    FusedGetSet6D([u8; 12]),
    FusedGetSet7D([u8; 14]),
    FusedGetSet8D([u8; 16]),
    /// if !(d0 > const) jump; pops d0.
    FusedF64ConstDGtJumpIfZeroD(f64, i32),
    /// if !(locals[n] > const) jump. Pop 0, conditionally jump.
    FusedGetF64ConstDGtJumpIfZeroD(u32, f64, i32),

    // === f32x4 SIMD ops ===
    //
    // An f32x4 value is 16 bytes of frame memory referenced by its address
    // in the int window, the same as any other pointer-represented type.
    // These ops load whole vectors, do the arithmetic with a C vector type
    // (one SIMD instruction), and store the result — replacing the four
    // per-lane load/op/store sequences the F-window path emitted.
    //
    // The plain forms name a destination frame slot in the immediate and
    // push its address, for use in expression position. The `*Store` forms
    // pop the destination address off the int window and push nothing, so
    // an assignment lands in its destination without a temp + 16-byte copy.
    /// locals[dst] = a <op> b, where b and a are addresses popped from the
    /// int window. Pushes the address of `dst`. Pop 2, push 1.
    F32x4Add(u32),
    F32x4Sub(u32),
    F32x4Mul(u32),
    F32x4Div(u32),
    /// locals[dst] = -a. Pop 1, push 1.
    F32x4Neg(u32),
    /// locals[dst] = the four lanes on the float window (lane 0 pushed
    /// first, so f0 holds lane 3). Pops 4 from the float window, pushes
    /// the destination address.
    F32x4Build(u32),
    /// locals[dst] = splat(f0). Pops 1 from the float window, pushes the
    /// destination address.
    F32x4Splat(u32),
    /// Pop dst, b, a (dst on top); *dst = a <op> b. Pop 3, push 0.
    F32x4AddStore,
    F32x4SubStore,
    F32x4MulStore,
    F32x4DivStore,
    /// Pop dst, a; *dst = -a. Pop 2, push 0.
    F32x4NegStore,
    /// Pop dst from the int window and four lanes from the float window.
    F32x4BuildStore,
    /// Pop dst from the int window and one lane from the float window.
    F32x4SplatStore,

    // Three-address forms. When every operand and the destination is a
    // 16-byte frame slot, the whole computation needs no addresses on the
    // stack at all: these read and write `locals` directly and are the
    // f32x4 analogue of FusedGetGetFMulSet and friends. Pop 0, push 0.
    /// locals[dst] = locals[a] <op> locals[b].
    F32x4Add3(u32, u32, u32),
    F32x4Sub3(u32, u32, u32),
    F32x4Mul3(u32, u32, u32),
    F32x4Div3(u32, u32, u32),
    /// locals[dst] = -locals[a].
    F32x4Neg2(u32, u32),
    /// locals[dst] = locals[a] * locals[b] + locals[c] — the DSP workhorse,
    /// and one instruction (`fmla.4s`) once the C compiler contracts it.
    F32x4MulAddSet(u32, u32, u32, u32),
    /// locals[dst] = locals[a] * locals[b] - locals[c].
    F32x4MulSubSet(u32, u32, u32, u32),

    Halt,
    Nop,
}

/// A compiled stack-based function.
pub struct StackFunction {
    pub name: String,
    pub param_count: u8,
    /// Number of scalar local slots (includes params).
    pub local_count: u32,
    /// Bytes of memory-backed local storage.
    pub local_memory: u32,
    /// The instruction stream.
    pub ops: Vec<StackOp>,
    /// Whether this function returns a value.
    pub has_return_value: bool,
}

impl StackOp {
    /// For a runtime check, its site (its index in the program's
    /// `check_sites`).
    pub fn check_site(&self) -> Option<u32> {
        match *self {
            StackOp::CheckRequire(site)
            | StackOp::CheckDivisor(site)
            | StackOp::CheckedSliceLoad32(site)
            | StackOp::CheckedSliceStore32(site)
            | StackOp::CheckedSliceLoad32F(site)
            | StackOp::CheckedSliceStore32F(site)
            | StackOp::CheckedFusedAddrGetSliceLoad32(_, _, site)
            | StackOp::CheckedFusedAddrGetSliceStore32(_, _, site)
            | StackOp::CheckedFusedAddrGetSliceLoad32F(_, _, site)
            | StackOp::CheckedFusedAddrGetSliceStore32F(_, _, site)
            | StackOp::CheckedFusedTeeSliceStore32(_, _, _, site)
            | StackOp::CheckedFusedTeeSliceStore32F(_, _, _, site)
            | StackOp::CheckedFusedLocalArrayLoad32(_, _, _, site)
            | StackOp::CheckedFusedLocalArrayStore32(_, _, _, site)
            | StackOp::CheckedFusedLocalArrayLoad32F(_, _, _, site)
            | StackOp::CheckedFusedLocalArrayStore32F(_, _, _, site)
            | StackOp::CheckedSliceIndexAddr(_, site)
            | StackOp::CheckedArrayIndexAddr(_, _, site) => Some(site),
            _ => None,
        }
    }

    /// The relative offset of any jump or branch, fused forms included
    /// (target = index + 1 + offset). Passes that follow control flow
    /// should go through this, so a new jump form only needs adding here.
    pub fn jump_offset(&self) -> Option<i32> {
        match self {
            StackOp::Jump(off) | StackOp::JumpIfZero(off) | StackOp::JumpIfNotZero(off) => {
                Some(*off)
            }
            StackOp::FusedGetGetILtJumpIfZero(_, _, off) => Some(*off),
            StackOp::FusedBoundsCheck1JumpIfZero(_, off)
            | StackOp::FusedBoundsCheck2JumpIfZero(_, off)
            | StackOp::FusedBoundsCheck3JumpIfZero(_, off)
            | StackOp::FusedBoundsCheck4JumpIfZero(_, off)
            | StackOp::FusedBoundsCheck5JumpIfZero(_, off)
            | StackOp::FusedBoundsCheck6JumpIfZero(_, off)
            | StackOp::FusedBoundsCheck7JumpIfZero(_, off)
            | StackOp::FusedBoundsCheck8JumpIfZero(_, off) => Some(*off),
            StackOp::FusedF32ConstFGtJumpIfZeroF(_, off) => Some(*off),
            StackOp::FusedGetF32ConstFGtJumpIfZeroF(_, _, off) => Some(*off),
            StackOp::FusedF64ConstDGtJumpIfZeroD(_, off) => Some(*off),
            StackOp::FusedGetF64ConstDGtJumpIfZeroD(_, _, off) => Some(*off),
            _ => None,
        }
    }

    /// Whether this is a plain (unfused) jump or branch.
    pub fn is_plain_jump(&self) -> bool {
        matches!(
            self,
            StackOp::Jump(_) | StackOp::JumpIfZero(_) | StackOp::JumpIfNotZero(_)
        )
    }
}

impl StackFunction {
    pub fn new(name: &str) -> Self {
        Self {
            name: name.to_string(),
            param_count: 0,
            local_count: 0,
            local_memory: 0,
            ops: Vec::new(),
            has_return_value: false,
        }
    }

    pub fn emit(&mut self, op: StackOp) {
        self.ops.push(op);
    }

    /// Current instruction index (for jump targets).
    pub fn pos(&self) -> usize {
        self.ops.len()
    }

    /// Patch a jump instruction at `idx` to target the current position.
    pub fn patch_jump(&mut self, idx: usize) {
        let target = self.ops.len() as i32;
        let origin = idx as i32 + 1; // jumps are relative to instruction after the jump
        match &mut self.ops[idx] {
            StackOp::Jump(ref mut off)
            | StackOp::JumpIfZero(ref mut off)
            | StackOp::JumpIfNotZero(ref mut off) => {
                *off = target - origin;
            }
            _ => panic!("patch_jump on non-jump instruction"),
        }
    }
}

/// A compiled stack program.
pub struct StackProgram {
    pub functions: Vec<StackFunction>,
    pub entry: u32,
    pub entry_points: HashMap<Name, u32>,
    pub globals_size: usize,
    /// The locations of the runtime checks; see `StackOp::check_site`.
    pub check_sites: crate::cancel::CheckSites,
}

impl StackProgram {
    pub fn new() -> Self {
        Self {
            functions: Vec::new(),
            entry: 0,
            entry_points: HashMap::new(),
            globals_size: 0,
            check_sites: Default::default(),
        }
    }

    pub fn add_function(&mut self, func: StackFunction) -> u32 {
        let idx = self.functions.len() as u32;
        self.functions.push(func);
        idx
    }

    /// True if `entry` names a real function. Entry points are optional, and
    /// `entry` defaults to 0, so a program compiled with none resolved would
    /// otherwise run function 0 (or index out of bounds).
    pub fn has_entry(&self) -> bool {
        (self.entry as usize) < self.functions.len()
    }
}

/// Display support for stack IR disassembly.
impl fmt::Display for StackOp {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            StackOp::I64Const(v) => write!(f, "i64.const {}", v),
            StackOp::F32Const(v) => write!(f, "f32.const {}", v),
            StackOp::F64Const(v) => write!(f, "f64.const {}", v),
            StackOp::LocalGet(n) => write!(f, "local.get {}", n),
            StackOp::LocalSet(n) => write!(f, "local.set {}", n),
            StackOp::LocalTee(n) => write!(f, "local.tee {}", n),
            StackOp::LocalAddr(n) => write!(f, "local.addr {}", n),
            StackOp::GlobalAddr(off) => write!(f, "global.addr {}", off),
            StackOp::IAdd => write!(f, "i32.add"),
            StackOp::ISub => write!(f, "i32.sub"),
            StackOp::IMul => write!(f, "i32.mul"),
            StackOp::IDiv => write!(f, "i32.div_s"),
            StackOp::UDiv => write!(f, "i64.div_u"),
            StackOp::IRem => write!(f, "i64.rem_s"),
            StackOp::IPow => write!(f, "i32.pow"),
            StackOp::INeg => write!(f, "i32.neg"),
            StackOp::IAddImm(v) => write!(f, "i32.add_imm {}", v),
            StackOp::PtrAdd => write!(f, "ptr.add"),
            StackOp::PtrMul => write!(f, "ptr.mul"),
            StackOp::PtrAddImm(v) => write!(f, "ptr.add_imm {}", v),
            StackOp::DAdd => write!(f, "f64.add"),
            StackOp::DSub => write!(f, "f64.sub"),
            StackOp::DMul => write!(f, "f64.mul"),
            StackOp::DDiv => write!(f, "f64.div"),
            StackOp::DPow => write!(f, "f64.pow"),
            StackOp::DNeg => write!(f, "f64.neg"),
            StackOp::IEq => write!(f, "i64.eq"),
            StackOp::INe => write!(f, "i64.ne"),
            StackOp::ILt => write!(f, "i64.lt_s"),
            StackOp::ILe => write!(f, "i64.le_s"),
            StackOp::IGt => write!(f, "i64.gt_s"),
            StackOp::IGe => write!(f, "i64.ge_s"),
            StackOp::ULt => write!(f, "i64.lt_u"),
            StackOp::UGt => write!(f, "i64.gt_u"),
            StackOp::DEq => write!(f, "f64.eq"),
            StackOp::DLt => write!(f, "f64.lt"),
            StackOp::DLe => write!(f, "f64.le"),
            StackOp::And => write!(f, "i64.and"),
            StackOp::Or => write!(f, "i64.or"),
            StackOp::Xor => write!(f, "i64.xor"),
            StackOp::Not => write!(f, "i64.not"),
            StackOp::Shl => write!(f, "i64.shl"),
            StackOp::Shr => write!(f, "i64.shr_s"),
            StackOp::UShr => write!(f, "i64.shr_u"),
            StackOp::I32ToF64 => write!(f, "convert.i32_to_f64"),
            StackOp::F64ToI32 => write!(f, "convert.f64_to_i32"),
            StackOp::F32ToF64 => write!(f, "convert.f32_to_f64"),
            StackOp::F64ToF32 => write!(f, "convert.f64_to_f32"),
            StackOp::I32ToI8 => write!(f, "convert.i32_to_i8"),
            StackOp::I8ToI32 => write!(f, "convert.i8_to_i32"),
            StackOp::I64ToU32 => write!(f, "convert.i64_to_u32"),
            StackOp::I64ToI32 => write!(f, "convert.i64_to_i32"),
            StackOp::Load8 => write!(f, "i8.load"),
            StackOp::Load32 => write!(f, "i32.load"),
            StackOp::Load64 => write!(f, "i64.load"),
            StackOp::Load32Off(off) => write!(f, "i32.load offset={}", off),
            StackOp::Load64Off(off) => write!(f, "i64.load offset={}", off),
            StackOp::Store8 => write!(f, "i8.store"),
            StackOp::Store32 => write!(f, "i32.store"),
            StackOp::Store64 => write!(f, "i64.store"),
            StackOp::Store8Off(off) => write!(f, "i8.store offset={}", off),
            StackOp::Store32Off(off) => write!(f, "i32.store offset={}", off),
            StackOp::Store64Off(off) => write!(f, "i64.store offset={}", off),
            StackOp::MemCopy(n) => write!(f, "memory.copy {}", n),
            StackOp::MemZero(n) => write!(f, "memory.zero {}", n),
            StackOp::MemEq(n) => write!(f, "memory.eq {}", n),
            StackOp::MemNe(n) => write!(f, "memory.ne {}", n),
            StackOp::SliceEq(n) => write!(f, "slice.eq elem_size={}", n),
            StackOp::SliceNe(n) => write!(f, "slice.ne elem_size={}", n),
            StackOp::SliceLoad32 => write!(f, "slice.load32"),
            StackOp::SliceStore32 => write!(f, "slice.store32"),
            StackOp::Jump(off) => write!(f, "jump {}", off),
            StackOp::JumpIfZero(off) => write!(f, "jump_if_zero {}", off),
            StackOp::JumpIfNotZero(off) => write!(f, "jump_if_not_zero {}", off),
            StackOp::Call {
                func,
                args,
                preserve,
            } => {
                write!(f, "call func={} args={} preserve={}", func, args, preserve)
            }
            StackOp::CallExtern {
                globals_offset,
                args,
                ret,
            } => write!(
                f,
                "call_extern globals_offset={} args={} ret={:?}",
                globals_offset, args, ret
            ),
            StackOp::CallIndirect { args } => write!(f, "call_indirect args={}", args),
            StackOp::CallClosure { args } => write!(f, "call_closure args={}", args),
            StackOp::Return => write!(f, "return"),
            StackOp::ReturnVoid => write!(f, "return_void"),
            StackOp::Drop => write!(f, "drop"),
            StackOp::SinF64 => write!(f, "f64.sin"),
            StackOp::CosF64 => write!(f, "f64.cos"),
            StackOp::TanF64 => write!(f, "f64.tan"),
            StackOp::AsinF64 => write!(f, "f64.asin"),
            StackOp::AcosF64 => write!(f, "f64.acos"),
            StackOp::AtanF64 => write!(f, "f64.atan"),
            StackOp::SinhF64 => write!(f, "f64.sinh"),
            StackOp::CoshF64 => write!(f, "f64.cosh"),
            StackOp::TanhF64 => write!(f, "f64.tanh"),
            StackOp::AsinhF64 => write!(f, "f64.asinh"),
            StackOp::AcoshF64 => write!(f, "f64.acosh"),
            StackOp::AtanhF64 => write!(f, "f64.atanh"),
            StackOp::LnF64 => write!(f, "f64.ln"),
            StackOp::ExpF64 => write!(f, "f64.exp"),
            StackOp::Exp2F64 => write!(f, "f64.exp2"),
            StackOp::Log10F64 => write!(f, "f64.log10"),
            StackOp::Log2F64 => write!(f, "f64.log2"),
            StackOp::SqrtF64 => write!(f, "f64.sqrt"),
            StackOp::AbsF64 => write!(f, "f64.abs"),
            StackOp::FloorF64 => write!(f, "f64.floor"),
            StackOp::CeilF64 => write!(f, "f64.ceil"),
            StackOp::IsnanF64 => write!(f, "f64.isnan"),
            StackOp::IsinfF64 => write!(f, "f64.isinf"),
            StackOp::Atan2F64 => write!(f, "f64.atan2"),
            StackOp::PrintI32 => write!(f, "debug.print_i32"),
            StackOp::Putc => write!(f, "debug.putc"),
            StackOp::Assert => write!(f, "debug.assert"),
            StackOp::CheckRequire(_) => write!(f, "check.require"),
            StackOp::CheckDivisor(_) => write!(f, "check.divisor"),
            StackOp::CheckedSliceLoad32(_) => write!(f, "checked.slice.load32"),
            StackOp::CheckedSliceStore32(_) => write!(f, "checked.slice.store32"),
            StackOp::CheckedSliceLoad32F(_) => write!(f, "fw.checked.slice.load32"),
            StackOp::CheckedSliceStore32F(_) => write!(f, "fw.checked.slice.store32"),
            StackOp::CheckedFusedAddrGetSliceLoad32(s, i, _) => {
                write!(f, "checked.fused.addr_get_sload32 {} {}", s, i)
            }
            StackOp::CheckedFusedAddrGetSliceStore32(s, i, _) => {
                write!(f, "checked.fused.addr_get_sstore32 {} {}", s, i)
            }
            StackOp::CheckedFusedAddrGetSliceLoad32F(s, i, _) => {
                write!(f, "fw.checked.fused.addr_get_sload32 {} {}", s, i)
            }
            StackOp::CheckedFusedAddrGetSliceStore32F(s, i, _) => {
                write!(f, "fw.checked.fused.addr_get_sstore32 {} {}", s, i)
            }
            StackOp::CheckedFusedTeeSliceStore32(n, s, i, _) => {
                write!(f, "checked.fused.tee_sstore32 {} {} {}", n, s, i)
            }
            StackOp::CheckedFusedTeeSliceStore32F(n, s, i, _) => {
                write!(f, "fw.checked.fused.tee_sstore32 {} {} {}", n, s, i)
            }
            StackOp::CheckedFusedLocalArrayLoad32(s, i, n, _) => {
                write!(f, "checked.fused.local_array_load32 {} {} {}", s, i, n)
            }
            StackOp::CheckedFusedLocalArrayStore32(s, i, n, _) => {
                write!(f, "checked.fused.local_array_store32 {} {} {}", s, i, n)
            }
            StackOp::CheckedFusedLocalArrayLoad32F(s, i, n, _) => {
                write!(f, "fw.checked.fused.local_array_load32 {} {} {}", s, i, n)
            }
            StackOp::CheckedFusedLocalArrayStore32F(s, i, n, _) => {
                write!(f, "fw.checked.fused.local_array_store32 {} {} {}", s, i, n)
            }
            StackOp::CheckedSliceIndexAddr(size, _) => write!(f, "checked.slice.index_addr {}", size),
            StackOp::CheckedArrayIndexAddr(n, size, _) => {
                write!(f, "checked.array.index_addr {} {}", n, size)
            }
            StackOp::GetClosurePtr => write!(f, "get_closure_ptr"),
            StackOp::FusedGetGetIAdd(a, b) => write!(f, "fused.get_get_iadd {} {}", a, b),
            StackOp::FusedGetGetILt(a, b) => write!(f, "fused.get_get_ilt {} {}", a, b),
            StackOp::FusedAddrLoad32Off(s, o) => write!(f, "fused.addr_load32off {} {}", s, o),
            StackOp::FusedGetAddImmSet(s, v, d) => {
                write!(f, "fused.get_addimm_set {} {} {}", s, v, d)
            }
            StackOp::FusedGetGetILtJumpIfZero(a, b, o) => {
                write!(f, "fused.get_get_ilt_jiz {} {} {}", a, b, o)
            }
            StackOp::FusedBoundsCheck1JumpIfZero(p, o) => {
                write!(f, "fused.bounds_check1_jiz {} {} {}", p[0], p[1], o)
            }
            StackOp::FusedBoundsCheck2JumpIfZero(p, o) => write!(
                f,
                "fused.bounds_check2_jiz {} {} {} {} {}",
                p[0], p[1], p[2], p[3], o
            ),
            StackOp::FusedBoundsCheck3JumpIfZero(p, o) => write!(
                f,
                "fused.bounds_check3_jiz {} {} {} {} {} {} {}",
                p[0], p[1], p[2], p[3], p[4], p[5], o
            ),
            StackOp::FusedBoundsCheck4JumpIfZero(p, o) => write!(
                f,
                "fused.bounds_check4_jiz {} {} {} {} {} {} {} {} {}",
                p[0], p[1], p[2], p[3], p[4], p[5], p[6], p[7], o
            ),
            StackOp::FusedBoundsCheck5JumpIfZero(p, o) => write!(
                f,
                "fused.bounds_check5_jiz {} {} {} {} {} {} {} {} {} {} {}",
                p[0], p[1], p[2], p[3], p[4], p[5], p[6], p[7], p[8], p[9], o
            ),
            StackOp::FusedBoundsCheck6JumpIfZero(p, o) => write!(
                f,
                "fused.bounds_check6_jiz {} {} {} {} {} {} {} {} {} {} {} {} {}",
                p[0], p[1], p[2], p[3], p[4], p[5], p[6], p[7], p[8], p[9], p[10], p[11], o
            ),
            StackOp::FusedBoundsCheck7JumpIfZero(p, o) => write!(
                f,
                "fused.bounds_check7_jiz {} {} {} {} {} {} {} {} {} {} {} {} {} {} {}",
                p[0],
                p[1],
                p[2],
                p[3],
                p[4],
                p[5],
                p[6],
                p[7],
                p[8],
                p[9],
                p[10],
                p[11],
                p[12],
                p[13],
                o
            ),
            StackOp::FusedBoundsCheck8JumpIfZero(p, o) => write!(
                f,
                "fused.bounds_check8_jiz {} {} {} {} {} {} {} {} {} {} {} {} {} {} {} {} {}",
                p[0],
                p[1],
                p[2],
                p[3],
                p[4],
                p[5],
                p[6],
                p[7],
                p[8],
                p[9],
                p[10],
                p[11],
                p[12],
                p[13],
                p[14],
                p[15],
                o
            ),
            StackOp::FusedConstSet(v, n) => write!(f, "fused.const_set {} {}", v, n),
            StackOp::FusedF32ConstSet(v, n) => write!(f, "fused.f32const_set {} {}", v, n),
            StackOp::FusedAddrGetSliceLoad32(s, i) => {
                write!(f, "fused.addr_get_sload32 {} {}", s, i)
            }
            StackOp::FusedAddrGetSliceStore32(s, i) => {
                write!(f, "fused.addr_get_sstore32 {} {}", s, i)
            }
            StackOp::FusedLocalArrayLoad32(s, i) => {
                write!(f, "fused.local_array_load32 {} {}", s, i)
            }
            StackOp::FusedLocalArrayStore32(s, i) => {
                write!(f, "fused.local_array_store32 {} {}", s, i)
            }
            StackOp::FusedGetSet(a, b) => write!(f, "fused.get_set {} {}", a, b),
            StackOp::FusedAddrLoad32OffSet(s, o, d) => {
                write!(f, "fused.addr_load32off_set {} {} {}", s, o, d)
            }
            StackOp::FusedAddrImmGetStore32(s, o, src) => {
                write!(f, "fused.addr_imm_get_store32 {} {} {}", s, o, src)
            }
            StackOp::FusedGetGetFAddSet(a, b, d) => {
                write!(f, "fused.get_get_fadd_set {} {} {}", a, b, d)
            }
            StackOp::FusedGetGetFSubSet(a, b, d) => {
                write!(f, "fused.get_get_fsub_set {} {} {}", a, b, d)
            }
            StackOp::FusedGetGetFMulSet(a, b, d) => {
                write!(f, "fused.get_get_fmul_set {} {} {}", a, b, d)
            }
            StackOp::FusedGetGetFDivSet(a, b, d) => {
                write!(f, "fused.get_get_fdiv_set {} {} {}", a, b, d)
            }
            StackOp::FusedGetGetIAddSet(a, b, d) => {
                write!(f, "fused.get_get_iadd_set {} {} {}", a, b, d)
            }
            StackOp::FusedGetGetISubSet(a, b, d) => {
                write!(f, "fused.get_get_isub_set {} {} {}", a, b, d)
            }
            StackOp::FusedGetGetIMulSet(a, b, d) => {
                write!(f, "fused.get_get_imul_set {} {} {}", a, b, d)
            }
            StackOp::FusedFieldCopy32(s, src, dst) => {
                write!(f, "fused.field_copy32 {} {} {}", s, src, dst)
            }
            StackOp::FusedTeeSliceStore32(n, s, idx) => {
                write!(f, "fused.tee_sstore32 {} {} {}", n, s, idx)
            }
            // === Float-window ops (Phase 1+) ===
            StackOp::F32ConstF(v) => write!(f, "fw.f32.const {}", v),
            StackOp::LocalGetF(n) => write!(f, "fw.local.get {}", n),
            StackOp::LocalSetF(n) => write!(f, "fw.local.set {}", n),
            StackOp::LocalTeeF(n) => write!(f, "fw.local.tee {}", n),
            StackOp::DropF => write!(f, "fw.drop"),
            StackOp::FAddF => write!(f, "fw.f32.add"),
            StackOp::FSubF => write!(f, "fw.f32.sub"),
            StackOp::FMulF => write!(f, "fw.f32.mul"),
            StackOp::FDivF => write!(f, "fw.f32.div"),
            StackOp::FPowF => write!(f, "fw.f32.pow"),
            StackOp::FNegF => write!(f, "fw.f32.neg"),
            StackOp::FEqF => write!(f, "fw.f32.eq"),
            StackOp::FNeF => write!(f, "fw.f32.ne"),
            StackOp::FLtF => write!(f, "fw.f32.lt"),
            StackOp::FLeF => write!(f, "fw.f32.le"),
            StackOp::FGtF => write!(f, "fw.f32.gt"),
            StackOp::FGeF => write!(f, "fw.f32.ge"),
            StackOp::F32ToI32F => write!(f, "fw.convert.f32_to_i32"),
            StackOp::I32ToF32F => write!(f, "fw.convert.i32_to_f32"),
            StackOp::FToBitsF => write!(f, "fw.to_bits"),
            StackOp::BitsToFF => write!(f, "fw.from_bits"),
            StackOp::SliceLoad32F => write!(f, "fw.slice.load32"),
            StackOp::SliceStore32F => write!(f, "fw.slice.store32"),
            StackOp::LoadF32F => write!(f, "fw.f32.load"),
            StackOp::LoadF32OffF(o) => write!(f, "fw.f32.load offset={}", o),
            StackOp::StoreF32F => write!(f, "fw.f32.store"),
            StackOp::StoreF32OffF(o) => write!(f, "fw.f32.store offset={}", o),
            StackOp::SinF32F => write!(f, "fw.f32.sin"),
            StackOp::CosF32F => write!(f, "fw.f32.cos"),
            StackOp::TanF32F => write!(f, "fw.f32.tan"),
            StackOp::AsinF32F => write!(f, "fw.f32.asin"),
            StackOp::AcosF32F => write!(f, "fw.f32.acos"),
            StackOp::AtanF32F => write!(f, "fw.f32.atan"),
            StackOp::SinhF32F => write!(f, "fw.f32.sinh"),
            StackOp::CoshF32F => write!(f, "fw.f32.cosh"),
            StackOp::TanhF32F => write!(f, "fw.f32.tanh"),
            StackOp::AsinhF32F => write!(f, "fw.f32.asinh"),
            StackOp::AcoshF32F => write!(f, "fw.f32.acosh"),
            StackOp::AtanhF32F => write!(f, "fw.f32.atanh"),
            StackOp::LnF32F => write!(f, "fw.f32.ln"),
            StackOp::ExpF32F => write!(f, "fw.f32.exp"),
            StackOp::Exp2F32F => write!(f, "fw.f32.exp2"),
            StackOp::Log10F32F => write!(f, "fw.f32.log10"),
            StackOp::Log2F32F => write!(f, "fw.f32.log2"),
            StackOp::SqrtF32F => write!(f, "fw.f32.sqrt"),
            StackOp::AbsF32F => write!(f, "fw.f32.abs"),
            StackOp::FloorF32F => write!(f, "fw.f32.floor"),
            StackOp::CeilF32F => write!(f, "fw.f32.ceil"),
            StackOp::Atan2F32F => write!(f, "fw.f32.atan2"),
            StackOp::IsnanF32F => write!(f, "fw.f32.isnan"),
            StackOp::IsinfF32F => write!(f, "fw.f32.isinf"),
            StackOp::PrintF32F => write!(f, "fw.debug.print_f32"),
            StackOp::FusedGetGetFAddF(a, b) => write!(f, "fw.fused.get_get_fadd {} {}", a, b),
            StackOp::FusedGetGetFSubF(a, b) => write!(f, "fw.fused.get_get_fsub {} {}", a, b),
            StackOp::FusedGetGetFMulF(a, b) => write!(f, "fw.fused.get_get_fmul {} {}", a, b),
            StackOp::FusedGetFMulF(a) => write!(f, "fw.fused.get_fmul {}", a),
            StackOp::FusedGetFAddF(a) => write!(f, "fw.fused.get_fadd {}", a),
            StackOp::FusedGetFSubF(a) => write!(f, "fw.fused.get_fsub {}", a),
            StackOp::FusedFMulFAddF => write!(f, "fw.fused.fmul_fadd"),
            StackOp::FusedFMulFSubF => write!(f, "fw.fused.fmul_fsub"),
            StackOp::FusedFMulFAddSetF(dst) => write!(f, "fw.fused.fmul_fadd_set {}", dst),
            StackOp::FusedFMulFSubSetF(dst) => write!(f, "fw.fused.fmul_fsub_set {}", dst),
            StackOp::FusedGetGetFMulFAddF(a, b) => {
                write!(f, "fw.fused.get_get_fmul_fadd {} {}", a, b)
            }
            StackOp::FusedGetGetFMulFSubF(a, b) => {
                write!(f, "fw.fused.get_get_fmul_fsub {} {}", a, b)
            }
            StackOp::FusedGetGetFMulSum2F(p, mask) => write!(
                f,
                "fw.fused.get_get_fmul_sum2 {} {} {} {} {}",
                p[0], p[1], p[2], p[3], mask
            ),
            StackOp::FusedGetGetFMulSum3F(p, mask) => write!(
                f,
                "fw.fused.get_get_fmul_sum3 {} {} {} {} {} {} {}",
                p[0], p[1], p[2], p[3], p[4], p[5], mask
            ),
            StackOp::FusedGetGetFMulSum4F(p, mask) => write!(
                f,
                "fw.fused.get_get_fmul_sum4 {} {} {} {} {} {} {} {} {}",
                p[0], p[1], p[2], p[3], p[4], p[5], p[6], p[7], mask
            ),
            StackOp::FusedGetGetFMulSum5F(p, mask) => write!(
                f,
                "fw.fused.get_get_fmul_sum5 {} {} {} {} {} {} {} {} {} {} {}",
                p[0], p[1], p[2], p[3], p[4], p[5], p[6], p[7], p[8], p[9], mask
            ),
            StackOp::FusedGetGetFMulSum6F(p, mask) => write!(
                f,
                "fw.fused.get_get_fmul_sum6 {} {} {} {} {} {} {} {} {} {} {} {} {}",
                p[0], p[1], p[2], p[3], p[4], p[5], p[6], p[7], p[8], p[9], p[10], p[11], mask
            ),
            StackOp::FusedGetGetFMulSum7F(p, mask) => write!(
                f,
                "fw.fused.get_get_fmul_sum7 {} {} {} {} {} {} {} {} {} {} {} {} {} {} {}",
                p[0],
                p[1],
                p[2],
                p[3],
                p[4],
                p[5],
                p[6],
                p[7],
                p[8],
                p[9],
                p[10],
                p[11],
                p[12],
                p[13],
                mask
            ),
            StackOp::FusedGetGetFMulSum8F(p, mask) => write!(
                f,
                "fw.fused.get_get_fmul_sum8 {} {} {} {} {} {} {} {} {} {} {} {} {} {} {} {} {}",
                p[0],
                p[1],
                p[2],
                p[3],
                p[4],
                p[5],
                p[6],
                p[7],
                p[8],
                p[9],
                p[10],
                p[11],
                p[12],
                p[13],
                p[14],
                p[15],
                mask
            ),
            StackOp::FusedGetAddrFMulFAddF(a, s, o) => {
                write!(f, "fw.fused.get_addr_fmul_fadd {} {} {}", a, s, o)
            }
            StackOp::FusedGetAddrFMulFSubF(a, s, o) => {
                write!(f, "fw.fused.get_addr_fmul_fsub {} {} {}", a, s, o)
            }
            StackOp::FusedAddrLoad32OffF(s, o) => write!(f, "fw.fused.addr_load32off {} {}", s, o),
            StackOp::FusedAddrGetSliceLoad32F(s, i) => {
                write!(f, "fw.fused.addr_get_sload32 {} {}", s, i)
            }
            StackOp::FusedAddrGetSliceStore32F(s, i) => {
                write!(f, "fw.fused.addr_get_sstore32 {} {}", s, i)
            }
            StackOp::FusedTeeSliceStore32F(n, s, i) => {
                write!(f, "fw.fused.tee_sstore32 {} {} {}", n, s, i)
            }
            StackOp::FusedLocalArrayLoad32F(s, i) => {
                write!(f, "fw.fused.local_array_load32 {} {}", s, i)
            }
            StackOp::FusedLocalArrayStore32F(s, i) => {
                write!(f, "fw.fused.local_array_store32 {} {}", s, i)
            }
            StackOp::FusedGetSetF(src, dst) => write!(f, "fw.fused.get_set {} {}", src, dst),
            StackOp::FusedGetSet2F(p) => {
                write!(f, "fw.fused.get_set2 {} {} {} {}", p[0], p[1], p[2], p[3])
            }
            StackOp::FusedGetSet3F(p) => write!(
                f,
                "fw.fused.get_set3 {} {} {} {} {} {}",
                p[0], p[1], p[2], p[3], p[4], p[5]
            ),
            StackOp::FusedGetSet4F(p) => write!(
                f,
                "fw.fused.get_set4 {} {} {} {} {} {} {} {}",
                p[0], p[1], p[2], p[3], p[4], p[5], p[6], p[7]
            ),
            StackOp::FusedGetSet5F(p) => write!(
                f,
                "fw.fused.get_set5 {} {} {} {} {} {} {} {} {} {}",
                p[0], p[1], p[2], p[3], p[4], p[5], p[6], p[7], p[8], p[9]
            ),
            StackOp::FusedGetSet6F(p) => write!(
                f,
                "fw.fused.get_set6 {} {} {} {} {} {} {} {} {} {} {} {}",
                p[0], p[1], p[2], p[3], p[4], p[5], p[6], p[7], p[8], p[9], p[10], p[11]
            ),
            StackOp::FusedGetSet7F(p) => write!(
                f,
                "fw.fused.get_set7 {} {} {} {} {} {} {} {} {} {} {} {} {} {}",
                p[0],
                p[1],
                p[2],
                p[3],
                p[4],
                p[5],
                p[6],
                p[7],
                p[8],
                p[9],
                p[10],
                p[11],
                p[12],
                p[13]
            ),
            StackOp::FusedGetSet8F(p) => write!(
                f,
                "fw.fused.get_set8 {} {} {} {} {} {} {} {} {} {} {} {} {} {} {} {}",
                p[0],
                p[1],
                p[2],
                p[3],
                p[4],
                p[5],
                p[6],
                p[7],
                p[8],
                p[9],
                p[10],
                p[11],
                p[12],
                p[13],
                p[14],
                p[15]
            ),
            StackOp::FusedF32ConstFGtJumpIfZeroF(v, o) => {
                write!(f, "fw.fused.f32const_fgt_jiz {} {}", v, o)
            }
            StackOp::FusedGetF32ConstFGtJumpIfZeroF(n, v, o) => {
                write!(f, "fw.fused.get_f32const_fgt_jiz {} {} {}", n, v, o)
            }
            // === Double-window (D) ops ===
            StackOp::F64ConstD(v) => write!(f, "dw.f64.const {}", v),
            StackOp::LocalGetD(n) => write!(f, "dw.local.get {}", n),
            StackOp::LocalSetD(n) => write!(f, "dw.local.set {}", n),
            StackOp::LocalTeeD(n) => write!(f, "dw.local.tee {}", n),
            StackOp::DropD => write!(f, "dw.drop"),
            StackOp::DAddD => write!(f, "dw.f64.add"),
            StackOp::DSubD => write!(f, "dw.f64.sub"),
            StackOp::DMulD => write!(f, "dw.f64.mul"),
            StackOp::DDivD => write!(f, "dw.f64.div"),
            StackOp::DPowD => write!(f, "dw.f64.pow"),
            StackOp::DNegD => write!(f, "dw.f64.neg"),
            StackOp::DEqD => write!(f, "dw.f64.eq"),
            StackOp::DNeD => write!(f, "dw.f64.ne"),
            StackOp::DLtD => write!(f, "dw.f64.lt"),
            StackOp::DLeD => write!(f, "dw.f64.le"),
            StackOp::DGtD => write!(f, "dw.f64.gt"),
            StackOp::DGeD => write!(f, "dw.f64.ge"),
            StackOp::F64ToI32D => write!(f, "dw.convert.f64_to_i32"),
            StackOp::I32ToF64D => write!(f, "dw.convert.i32_to_f64"),
            StackOp::DToBitsD => write!(f, "dw.to_bits"),
            StackOp::BitsToDD => write!(f, "dw.from_bits"),
            StackOp::F32ToF64D => write!(f, "dw.convert.f32_to_f64"),
            StackOp::F64ToF32D => write!(f, "dw.convert.f64_to_f32"),
            StackOp::LoadF64D => write!(f, "dw.f64.load"),
            StackOp::LoadF64OffD(o) => write!(f, "dw.f64.load offset={}", o),
            StackOp::StoreF64D => write!(f, "dw.f64.store"),
            StackOp::StoreF64OffD(o) => write!(f, "dw.f64.store offset={}", o),
            StackOp::SinF64D => write!(f, "dw.f64.sin"),
            StackOp::CosF64D => write!(f, "dw.f64.cos"),
            StackOp::TanF64D => write!(f, "dw.f64.tan"),
            StackOp::AsinF64D => write!(f, "dw.f64.asin"),
            StackOp::AcosF64D => write!(f, "dw.f64.acos"),
            StackOp::AtanF64D => write!(f, "dw.f64.atan"),
            StackOp::SinhF64D => write!(f, "dw.f64.sinh"),
            StackOp::CoshF64D => write!(f, "dw.f64.cosh"),
            StackOp::TanhF64D => write!(f, "dw.f64.tanh"),
            StackOp::AsinhF64D => write!(f, "dw.f64.asinh"),
            StackOp::AcoshF64D => write!(f, "dw.f64.acosh"),
            StackOp::AtanhF64D => write!(f, "dw.f64.atanh"),
            StackOp::LnF64D => write!(f, "dw.f64.ln"),
            StackOp::ExpF64D => write!(f, "dw.f64.exp"),
            StackOp::Exp2F64D => write!(f, "dw.f64.exp2"),
            StackOp::Log10F64D => write!(f, "dw.f64.log10"),
            StackOp::Log2F64D => write!(f, "dw.f64.log2"),
            StackOp::SqrtF64D => write!(f, "dw.f64.sqrt"),
            StackOp::AbsF64D => write!(f, "dw.f64.abs"),
            StackOp::FloorF64D => write!(f, "dw.f64.floor"),
            StackOp::CeilF64D => write!(f, "dw.f64.ceil"),
            StackOp::IsnanF64D => write!(f, "dw.f64.isnan"),
            StackOp::IsinfF64D => write!(f, "dw.f64.isinf"),
            StackOp::Atan2F64D => write!(f, "dw.f64.atan2"),
            StackOp::PrintF64D => write!(f, "dw.debug.print_f64"),
            // === Double-window fused superinstructions ===
            StackOp::FusedGetGetDMulD(a, b) => write!(f, "dw.fused.get_get_dmul {} {}", a, b),
            StackOp::FusedGetGetDMulDAddD(a, b) => {
                write!(f, "dw.fused.get_get_dmul_dadd {} {}", a, b)
            }
            StackOp::FusedGetGetDMulDSubD(a, b) => {
                write!(f, "dw.fused.get_get_dmul_dsub {} {}", a, b)
            }
            StackOp::FusedGetGetDMulSum2D(p, mask) => write!(
                f,
                "dw.fused.get_get_dmul_sum2 {} {} {} {} {}",
                p[0], p[1], p[2], p[3], mask
            ),
            StackOp::FusedGetGetDMulSum3D(p, mask) => write!(
                f,
                "dw.fused.get_get_dmul_sum3 {} {} {} {} {} {} {}",
                p[0], p[1], p[2], p[3], p[4], p[5], mask
            ),
            StackOp::FusedGetGetDMulSum4D(p, mask) => write!(
                f,
                "dw.fused.get_get_dmul_sum4 {} {} {} {} {} {} {} {} {}",
                p[0], p[1], p[2], p[3], p[4], p[5], p[6], p[7], mask
            ),
            StackOp::FusedGetGetDMulSum5D(p, mask) => write!(
                f,
                "dw.fused.get_get_dmul_sum5 {} {} {} {} {} {} {} {} {} {} {}",
                p[0], p[1], p[2], p[3], p[4], p[5], p[6], p[7], p[8], p[9], mask
            ),
            StackOp::FusedGetGetDMulSum6D(p, mask) => write!(
                f,
                "dw.fused.get_get_dmul_sum6 {} {} {} {} {} {} {} {} {} {} {} {} {}",
                p[0], p[1], p[2], p[3], p[4], p[5], p[6], p[7], p[8], p[9], p[10], p[11], mask
            ),
            StackOp::FusedGetGetDMulSum7D(p, mask) => write!(
                f,
                "dw.fused.get_get_dmul_sum7 {} {} {} {} {} {} {} {} {} {} {} {} {} {} {}",
                p[0], p[1], p[2], p[3], p[4], p[5], p[6], p[7], p[8], p[9], p[10], p[11], p[12],
                p[13], mask
            ),
            StackOp::FusedGetGetDMulSum8D(p, mask) => write!(
                f,
                "dw.fused.get_get_dmul_sum8 {} {} {} {} {} {} {} {} {} {} {} {} {} {} {} {} {}",
                p[0], p[1], p[2], p[3], p[4], p[5], p[6], p[7], p[8], p[9], p[10], p[11], p[12],
                p[13], p[14], p[15], mask
            ),
            StackOp::FusedGetSetD(src, dst) => write!(f, "dw.fused.get_set {} {}", src, dst),
            StackOp::FusedGetSet2D(p) => {
                write!(f, "dw.fused.get_set2 {} {} {} {}", p[0], p[1], p[2], p[3])
            }
            StackOp::FusedGetSet3D(p) => write!(
                f,
                "dw.fused.get_set3 {} {} {} {} {} {}",
                p[0], p[1], p[2], p[3], p[4], p[5]
            ),
            StackOp::FusedGetSet4D(p) => write!(
                f,
                "dw.fused.get_set4 {} {} {} {} {} {} {} {}",
                p[0], p[1], p[2], p[3], p[4], p[5], p[6], p[7]
            ),
            StackOp::FusedGetSet5D(p) => write!(
                f,
                "dw.fused.get_set5 {} {} {} {} {} {} {} {} {} {}",
                p[0], p[1], p[2], p[3], p[4], p[5], p[6], p[7], p[8], p[9]
            ),
            StackOp::FusedGetSet6D(p) => write!(
                f,
                "dw.fused.get_set6 {} {} {} {} {} {} {} {} {} {} {} {}",
                p[0], p[1], p[2], p[3], p[4], p[5], p[6], p[7], p[8], p[9], p[10], p[11]
            ),
            StackOp::FusedGetSet7D(p) => write!(
                f,
                "dw.fused.get_set7 {} {} {} {} {} {} {} {} {} {} {} {} {} {}",
                p[0], p[1], p[2], p[3], p[4], p[5], p[6], p[7], p[8], p[9], p[10], p[11], p[12],
                p[13]
            ),
            StackOp::FusedGetSet8D(p) => write!(
                f,
                "dw.fused.get_set8 {} {} {} {} {} {} {} {} {} {} {} {} {} {} {} {}",
                p[0], p[1], p[2], p[3], p[4], p[5], p[6], p[7], p[8], p[9], p[10], p[11], p[12],
                p[13], p[14], p[15]
            ),
            StackOp::FusedF64ConstDGtJumpIfZeroD(v, o) => {
                write!(f, "dw.fused.f64const_dgt_jiz {} {}", v, o)
            }
            StackOp::FusedGetF64ConstDGtJumpIfZeroD(n, v, o) => {
                write!(f, "dw.fused.get_f64const_dgt_jiz {} {} {}", n, v, o)
            }
            StackOp::F32x4Add(d) => write!(f, "f32x4.add {}", d),
            StackOp::F32x4Sub(d) => write!(f, "f32x4.sub {}", d),
            StackOp::F32x4Mul(d) => write!(f, "f32x4.mul {}", d),
            StackOp::F32x4Div(d) => write!(f, "f32x4.div {}", d),
            StackOp::F32x4Neg(d) => write!(f, "f32x4.neg {}", d),
            StackOp::F32x4Build(d) => write!(f, "f32x4.build {}", d),
            StackOp::F32x4Splat(d) => write!(f, "f32x4.splat {}", d),
            StackOp::F32x4AddStore => write!(f, "f32x4.add_store"),
            StackOp::F32x4SubStore => write!(f, "f32x4.sub_store"),
            StackOp::F32x4MulStore => write!(f, "f32x4.mul_store"),
            StackOp::F32x4DivStore => write!(f, "f32x4.div_store"),
            StackOp::F32x4NegStore => write!(f, "f32x4.neg_store"),
            StackOp::F32x4BuildStore => write!(f, "f32x4.build_store"),
            StackOp::F32x4SplatStore => write!(f, "f32x4.splat_store"),
            StackOp::F32x4Add3(a, b, d) => write!(f, "f32x4.add3 {} {} {}", a, b, d),
            StackOp::F32x4Sub3(a, b, d) => write!(f, "f32x4.sub3 {} {} {}", a, b, d),
            StackOp::F32x4Mul3(a, b, d) => write!(f, "f32x4.mul3 {} {} {}", a, b, d),
            StackOp::F32x4Div3(a, b, d) => write!(f, "f32x4.div3 {} {} {}", a, b, d),
            StackOp::F32x4Neg2(a, d) => write!(f, "f32x4.neg2 {} {}", a, d),
            StackOp::F32x4MulAddSet(a, b, c, d) => {
                write!(f, "f32x4.muladd_set {} {} {} {}", a, b, c, d)
            }
            StackOp::F32x4MulSubSet(a, b, c, d) => {
                write!(f, "f32x4.mulsub_set {} {} {} {}", a, b, c, d)
            }
            StackOp::Halt => write!(f, "halt"),
            StackOp::Nop => write!(f, "nop"),
        }
    }
}

/// Programs that each return the result of one integer op, and the value it
/// must return: the i32 ops wrap to 32 bits and sign-extend, the Ptr ops
/// don't. `fused` adds the fused superinstructions, which only the C
/// interpreter runs.
#[cfg(test)]
pub(crate) fn int_wrap_cases(fused: bool) -> Vec<(StackProgram, i64)> {
    let (max, min) = (i32::MAX as i64, i32::MIN as i64);
    let binary = |op: StackOp, a: i64, b: i64| vec![StackOp::I64Const(a), StackOp::I64Const(b), op];
    let unary = |op: StackOp, a: i64| vec![StackOp::I64Const(a), op];
    // locals[0] = a, locals[1] = b, then `op`.
    let with_locals = |op: StackOp, a: i64, b: i64, tail: &[StackOp]| {
        let mut ops = vec![
            StackOp::I64Const(a),
            StackOp::LocalSet(0),
            StackOp::I64Const(b),
            StackOp::LocalSet(1),
            op,
        ];
        ops.extend_from_slice(tail);
        ops
    };
    let mut cases = vec![
        (binary(StackOp::IAdd, max, 1), min),
        (binary(StackOp::ISub, min, 1), max),
        (binary(StackOp::IMul, 65536, 65536), 0),
        (binary(StackOp::IMul, max, 2), -2),
        (binary(StackOp::IDiv, min, -1), min),
        (binary(StackOp::IDiv, -7, 2), -3),
        (binary(StackOp::IRem, min, -1), 0),
        (binary(StackOp::IRem, -7, 2), -1),
        (binary(StackOp::IPow, 2, 31), min),
        (binary(StackOp::IPow, 3, 40), 689956897),
        (unary(StackOp::INeg, min), min),
        (unary(StackOp::IAddImm(1), max), min),
        (unary(StackOp::IAddImm(-1), min), max),
        (binary(StackOp::PtrAdd, max, 1), max + 1),
        (binary(StackOp::PtrMul, 65536, 65536), 1 << 32),
        (unary(StackOp::PtrAddImm(1), max), max + 1),
    ];
    if fused {
        let get2 = [StackOp::LocalGet(2)];
        cases.extend([
            (with_locals(StackOp::FusedGetGetIAdd(0, 1), max, 1, &[]), min),
            (with_locals(StackOp::FusedGetGetIAddSet(0, 1, 2), max, 1, &get2), min),
            (with_locals(StackOp::FusedGetGetISubSet(0, 1, 2), min, 1, &get2), max),
            (with_locals(StackOp::FusedGetGetIMulSet(0, 1, 2), max, 2, &get2), -2),
            (with_locals(StackOp::FusedGetAddImmSet(0, 1, 2), max, 0, &get2), min),
        ]);
    }
    cases
        .into_iter()
        .map(|(ops, expected)| {
            let mut func = StackFunction::new("entry");
            func.local_count = 3;
            for op in ops {
                func.emit(op);
            }
            func.emit(StackOp::Return);
            let mut program = StackProgram::new();
            program.entry = program.add_function(func);
            (program, expected)
        })
        .collect()
}
