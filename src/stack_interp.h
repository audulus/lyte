// Stack VM interpreter using preserve_none + musttail dispatch.
//
// Following the Silverfir-nano design (INTERPRETER_DESIGN.md):
// - Each handler is a preserve_none function
// - Hot state passed through function arguments (registers)
// - musttail guarantees zero-overhead dispatch
// - Direct-threaded: instructions contain handler pointers

#ifndef STACK_INTERP_H
#define STACK_INTERP_H

#include <stdbool.h>
#include <stdint.h>
#include <stddef.h>

// Cancel callback type: returns true to cancel execution. Mirrors
// CancelCallback in src/cancel.rs.
typedef bool (*CancelCallback)(void* user_data);

// Trap reason codes. Must stay in sync with TRAP_* in src/cancel.rs so
// the host can read ctx->trap_reason uniformly across backends.
#define STACK_TRAP_NONE                0u
#define STACK_TRAP_CANCELLED           1u
#define STACK_TRAP_CALL_STACK_OVERFLOW 2u
#define STACK_TRAP_ASSERTION_FAILED    3u
#define STACK_TRAP_INDEX_OUT_OF_BOUNDS 4u
#define STACK_TRAP_REQUIRE_FAILED      5u
#define STACK_TRAP_DIVISION_BY_ZERO    6u

// Instruction encoding: 32 bytes (4 x u64).
// [0] handler function pointer
// [1] imm0 (local index, constant, jump offset, etc.)
// [2] imm1 (second operand)
// [3] imm2 (third operand)
typedef struct Instruction {
    void*    handler;
    uint64_t imm[3];
} Instruction;

// Call frame saved on the call stack.
typedef struct CallFrame {
    Instruction* return_pc;    // instruction to resume at after return
    uint64_t*    saved_locals; // caller's locals pointer (= caller's fp)
    uint32_t     func_idx;    // caller's function index (for looking up metadata)
    size_t       saved_frame_size; // frame_stack_size to restore on return
} CallFrame;

// Per-function metadata (set up by Rust, read by C).
typedef struct FuncMeta {
    Instruction* code;         // instruction array for this function
    uint32_t     local_count;  // number of scalar locals (includes params)
    uint32_t     local_memory; // bytes of memory-backed locals (after scalars in frame)
    uint32_t     param_count;  // number of parameters
} FuncMeta;

// Execution context (cold state, accessed through pointer).
typedef struct Ctx {
    // Call stack
    CallFrame*   call_stack;
    uint32_t     call_depth;
    uint32_t     call_stack_cap;

    // Function table
    FuncMeta*    functions;
    uint32_t     func_count;

    // Global variables
    uint8_t*     globals;

    // Unified frame stack (bump-allocated, one buffer for all frames).
    // Each call allocates: max(local_count, 3) u64 slots for scalar
    // locals, followed by ceil(local_memory/8) u64 slots for memory
    // locals (structs/arrays accessed by byte offset). fp points at the
    // start of the scalar locals, and lm = (uint8_t*)(fp + local_count).
    uint64_t*    frame_stack;
    size_t       frame_stack_size;  // current top (in u64 slots)
    size_t       frame_stack_cap;

    // Operand stack base (for bounds checking if needed)
    uint64_t*    stack_base;

    // Float spill stack: backing store for the float TOS window when
    // its depth exceeds 4. Each slot is a float (single precision) —
    // the f-window is typed as `float` so f32 arithmetic never pays
    // double↔float fcvt round-trips. The live "top" pointer lives in
    // the `fsp` handler argument (kept in a register by preserve_none);
    // this field is just the base for bounds checks and the initial
    // value passed to the entry handler. Separate from stack_base so
    // int and float spills don't interleave.
    float*       float_stack;
    size_t       float_stack_cap;

    // Double spill stack: backing store for the f64 TOS window (d0..d3)
    // when its depth exceeds 4. Mirrors float_stack but typed `double`,
    // so f64 arithmetic stays in FP registers and never pays the GPR↔FP
    // crossing the old "f64 bit-pattern in u64" design forced. The live
    // top pointer lives in the `dfsp` handler argument; this is the base
    // for bounds checks and the initial value passed to the entry handler.
    double*      double_stack;
    size_t       double_stack_cap;

    // Closure pointer (set by call_closure, read by handlers)
    uint64_t     closure_ptr;

    // Return value
    int64_t      result;

    // Flag: set when we should exit the interpreter
    int          done;

    // Error message set by handlers on a trap (stack overflow, assertion
    // failed, etc.). NULL means "no error" — a normal exit through
    // op_return/op_halt leaves this unchanged. Statically-allocated string
    // pointer; not owned by the context.
    const char*  error;

    // Cancel callback, polled at backward jumps. NULL disables polling.
    CancelCallback cancel_callback;
    void*          cancel_userdata;
    // Counter decremented on each backward jump; on hit zero, the callback
    // is invoked and the counter reset. Initialized by stack_interp_run.
    int32_t        cancel_counter;
    // Set to true if the callback returned true. The host distinguishes
    // a clean exit from cancellation by reading this after run() returns.
    bool           cancelled;

    // Structural trap reason set alongside `error` at each trap site (and
    // on cancellation). Lets the host distinguish assertion-failed vs
    // call-stack-overflow vs cancelled without string matching. Matches
    // the TRAP_* codes in src/cancel.rs so read_trap_reason() in the
    // globals buffer can surface the same value across backends.
    uint32_t       trap_reason;

    // For a failed bounds or `require` check, the instruction that trapped.
    // The host maps it back to the check's source location. NULL otherwise.
    Instruction*   trap_pc;
} Ctx;

// Handler function signature.
// Hot state is passed as arguments so it stays in registers:
//   ctx     - execution context (cold state)
//   pc      - current instruction pointer
//   sp      - operand stack pointer (grows upward, points BELOW TOS window)
//   fsp     - float spill pointer (top of float TOS window's spill area)
//   locals  - frame pointer (scalars, then local memory contiguously)
//   t0-t3   - int TOS register window (t0 = top, t3 = deepest in window)
//   f0-f3   - float TOS register window
//
// With preserve_none, all these arguments stay in hardware registers
// across the entire handler chain — zero memory traffic for values in
// the TOS window. Deleting the hot-local cache (see docs/HOT_LOCALS.md)
// freed up three preserve_none GPR arg slots, which is what lets
// `locals` and `fsp` live in registers on x86-64 too — a single handler
// signature now serves both aarch64 and x86-64.
#define PRESERVE_NONE __attribute__((preserve_none))

// Handler type uses void* for the nh parameter since C can't have
// self-referential function pointer typedefs.
//
// The f0..f3 parameters form a parallel "float TOS window" living in
// FP/SIMD registers (v0-v3 on aarch64, xmm0-xmm3 on x86-64). Float
// handlers read/write these directly, avoiding the GPR↔FP crossings
// that the u64 TOS window would force (3+ cycles each way). Int and
// float values coexist on the logical stack; static types at each
// position tell the codegen which window to use.
//
// The f32 window is typed as `float` (not `double`) so f32 arithmetic
// compiles to direct single-precision FMA/fadd/... instructions without
// the fcvt round-trips that a double-typed window forces on every op.
//
// f64 gets its own parallel 4-slot window (d0..d3) typed `double`, living
// in a separate set of FP/SIMD registers, with its own spill pointer
// `dfsp`. f64 arithmetic stays in FP registers throughout, the same way
// f32 does. The two windows together use 8 FP argument registers
// (v0..v7 on aarch64, xmm0..xmm7 on x86-64) — the full FP arg budget.
typedef PRESERVE_NONE void (*Handler)(
    Ctx*          ctx,
    Instruction*  pc,
    uint64_t*     sp,
    float*        fsp,    // float (f32) spill pointer (lives in a GPR via preserve_none)
    double*       dfsp,   // double (f64) spill pointer (lives in a GPR via preserve_none)
    uint64_t*     locals, // frame pointer: scalars, then local memory contiguously
    uint64_t      t0,     // int TOS window (GPRs)
    uint64_t      t1,
    uint64_t      t2,
    uint64_t      t3,
    float         f0,     // f32 TOS window (FP regs)
    float         f1,
    float         f2,
    float         f3,
    double        d0,     // f64 TOS window (FP regs)
    double        d1,
    double        d2,
    double        d3,
    void*         nh      // preloaded handler for the NEXT instruction (cast to Handler)
);

// Entry point: called from Rust via FFI.
//
// This function performs no heap allocation and is safe to call from
// a realtime audio thread. The caller must pre-populate all runtime
// buffers on the context before the first call: call_stack /
// call_stack_cap, frame_stack / frame_stack_cap, and stack_base.
// A single context can be reused across invocations — done, result,
// error, frame_stack_size, and call_depth are reset on entry.
int64_t stack_interp_run(Ctx* ctx, uint32_t entry_func);

#endif // STACK_INTERP_H
