# Opt-in dynamic bounds checks, with the safety checker removing proven checks

Status: proposal, not implemented.

## Motivation

The safety checker (`src/safety_checker.rs`) rejects any array or slice index
it can't prove is in bounds. For data-dependent indices (delay taps, storage
slots, values computed from knobs), the author has to write a runtime guard by
hand. A survey of the 108 Lyte scripts embedded in the Audulus pro patches
(about 72k lines) found:

- 662 hand-written range guards like `if idx >= 0 && idx < buf.len { ... }`
- 247 `require` clauses, mostly on a helper
  `read_mem(buf, idx) require idx >= 0 require idx < buf.len`
- about 200 `clamp`/`clampi` calls on values that then become indices

These guards are dynamic bounds checks, written by hand, and they are worse
than a built-in one in two ways:

1. **They fail silently.** A typical case, J-23 Reverb's `buffer_read`:

   ```
   var out = 0.0
   if tap0 >= 0 && tap0 < len && tap0 < buf.len {
       if tap1 >= 0 && tap1 < len && tap1 < buf.len {
           out = mix(read_mem(buf, tap0), read_mem(buf, tap1), frac)
       }
   }
   out
   ```

   If `delay > len`, the tap reads silence and nothing reports it.
   `write_delay` drops out-of-range writes the same way.

2. **They are slower.** On the stack VM, which Audulus runs on iOS, the
   guard `i >= 0 && i < len && i < b.len` takes 11 dispatched instructions
   (`local.get, i64.const, i64.ge_s, fused.get_get_ilt, i64.and, local.get,
   local.get, i32.load, i64.lt_s, i64.and, jump_if_zero`) before the load.
   In the register VM it takes 7. A built-in check is one unsigned compare.

Before this work the backends emitted unchecked loads and relied entirely on
the static proof.

## Which backends matter

`build-xcframework.sh` and the `LyteProgram` variants in `src/ffi.rs` decide
what Audulus runs: the **LLVM JIT** on macOS and the **stack VM** (the C
interpreter in `stack_interp.c`) on iOS and the simulator. The Cranelift JIT
and the register VM (Rust interpreter and `vm_arm64.S`) back the CLI, the
golden tests and the FFI build with neither LLVM nor iOS. All five are
covered, since the golden tests run every program on each of them.

## The idea

The default stays as it is today: the safety checker must prove every index,
and an unproven one is a compile error. Programs compiled this way never
trap on a bounds check and pay nothing for one.

A new option, **dynamic checks**, relaxes that. With it on, every `a[i]` and
`a[i] = v` gets a runtime bounds check unless the safety checker proved it
safe. If the checker can't prove an index, compilation still succeeds, the
check stays, and the editor shows a hint instead of an error. Scripts with
data-dependent indices can opt in and drop their hand-written guards.

The option is exposed as:

- `--dynamic-checks` on the CLI
- a compile option in the FFI / Swift API, so Audulus can choose per script
  (or per patch)
- an `@dynamic_checks` directive at the top of a script, so the choice
  travels with the source (see "Per-script opt-in as built" below)

In dynamic mode the checker still runs, but only as an optimizer: its proofs
remove checks, and its failures become hints. It is never skipped, because
skipping it would put a check on every index, including the loop indices it
proves today.

## 1. Checker output: a side table on each function, defaulting to "check"

This table is only consulted in dynamic mode. In the default mode every
index is proven (or compilation failed), so codegen is unchanged.

Today the checker only collects `SafetyError`s, and any error stops
compilation (`src/compiler.rs`, the `SafetyChecker::new()` call in `check`).
Nothing it proves reaches the backends.

- Add a field to `FuncDecl`: `index_checks: BitSet` over its `ExprID`s, with
  a bit set meaning "emit a check". It starts with every `ArrayIndex` set.
- At each place the checker would push one of the "couldn't prove index…"
  errors (the `Expr::ArrayIndex` arm of `check_expr`), it still pushes the
  error, tagged as a bounds error so dynamic mode can downgrade it to a hint.
  A site it proves gets its bit cleared. The checker takes
  `&DeclTable`, so it returns the cleared sites per declaration and
  `compiler.rs` writes them into the table.
- **Safe by default:** any code the checker never looked at keeps its checks,
  including generic bodies skipped before monomorphization, new nodes added by
  later passes, and new kinds of expression. If the checker misses something,
  the program runs a little slower; it doesn't become unsound.
- It survives the later passes because the arena only grows or replaces nodes
  in place, so `ExprID`s stay stable (`hoist.rs` and `compiler.rs` only call
  `arena.add`, or assign over an existing node). `FuncDecl` is cloned through
  monomorphization and renaming, so the field comes along. The second checker
  run on specialized functions (in `specialize`) clears bits on those
  functions.
- Other safety errors (unproven f32x4 lane indices, recursion when it's
  disallowed) stay errors in dynamic mode. Unproven divisors became runtime
  checks in step 8.

## 2. Trap plumbing

- Add `TRAP_INDEX_OUT_OF_BOUNDS = 4` in `src/cancel.rs`, mirrored in
  `vm_arm64.S`, `stack_interp.c` and `trap_reason_message`. `ffi.rs` already
  passes the trap reason through to the host for every backend.
- **Location:** the asm VM's `ASSERT` already passes `ip - 1` to a callback,
  and the bounds trap should do the same. The JIT and LLVM trap helpers take a
  site id (`u32`) that the compiler maps back to a `Loc`, so the host can
  report "index out of bounds at line 212".
- Write the check as one unsigned compare, `(idx as u32) < len`, which catches
  negative indices too.

## 3. Lowering in each backend

| Backend | Unproven site | Extra cost |
|---|---|---|
| Cranelift (`jit.rs`, `Expr::ArrayIndex` in `translate_expr`) | `icmp uge idx, len` → `brif` to a cold block that calls the trap helper. `len` is a constant for `[T; N]`, or loaded from the slice's length field (offset 8). | 1 compare and 1 branch the CPU predicts. Cranelift doesn't remove redundant checks, so the checker's proofs matter most here. |
| Register VM (`vm_codegen.rs`, `translate_array_index`) | **Slices:** give the existing superinstructions (`SliceLoad32`, `SliceStore32`, …) a checked twin, selected from the side table. In asm that adds `ldr w6,[x3,#8]; cmp x4,x6; b.hs Lbounds_trap` inside the handler. **Arrays `[T; N]`:** add `CheckIndexImm { index, n }` before the existing `PtrMul`/`PtrAdd`/`Load`, and fuse it later if profiling says so. | Slices: no extra dispatch. Arrays: 1 extra dispatch. Today's hand-written guard costs 7. |
| Stack VM (`stack_codegen.rs`) | The same pair of choices (checked twin or separate check op) | Same as the register VM |
| LLVM (`llvm_jit.rs`) | `icmp ult` plus a branch to a trap block marked `cold`. LLVM's own passes remove many redundant checks. | Usually close to zero |
| `f32x4` dynamic lane | Keep the static `< 4` rule, or emit a check the same way | Rare case |

## 4. `require` clauses

Today an unproven `require` at a call site is a hard error ("couldn't prove
require clause … for call to …"). In the default mode it stays one. In
dynamic mode:

- If it is proven at every call site, there is no runtime cost.
- If it is unproven at some call site, the compiler emits an `Assert` of the
  clause at that call site, with a distinct trap reason or message. That
  reuses the existing `Assert` op and its location reporting.

Then `read_mem(buf, idx) require idx < buf.len` becomes a contract that costs
nothing when proven and is checked at the call site when not. Scripts that
opt in can delete their hand-written guards gradually; every existing patch
compiles unchanged, because the default mode doesn't change and dynamic mode
only loosens what gets rejected.

## 5. Integer division by zero

In dynamic mode the same shape could apply: add `TRAP_DIVIDE_BY_ZERO`, which the checker removes
where it proves a non-zero divisor. The other option is to define
`x / 0 = 0` and `x % 0 = 0`, as some DSP languages do. That never traps and is
cheap, but it hides bugs the same way the guards do. Trapping is consistent
with indexing, but this is a separate decision.

## 6. Testing, and checking the checker itself

- **Soundness check:** add a debug mode (`--verify-proofs`, on in tests and
  fuzzing) that emits checks at proven sites too, with a distinct
  `TRAP_PROOF_UNSOUND`. If that ever fires, the checker proved something
  false. That gives the checker a correctness oracle, which it doesn't have
  now.
- **Differential fuzzer:** let the generator produce indices that can fail,
  and require the JIT, VM, stack VM and LLVM to agree on the trap reason as
  well as the output.
- **Golden tests:** add `tests/cases/arrays/` cases with
  `// args: --dynamic-checks` for an out-of-bounds trap, and for "proven, so
  no check" via `--bytecode` (no `CheckIndexImm` in the output). The existing
  error tests keep covering the default mode.

## 7. Editor feedback

In dynamic mode the LSP turns bounds errors into hints: "runtime bounds check
here". A code action could offer to add a `require` or a `clampi`. Hot loops
stay visible to anyone tuning performance, without blocking anyone. The LSP
needs to know which mode a script is compiled in, which is one reason to
prefer a per-script pragma over a host-only setting.

## Order of work

1. Add the option (CLI flag and FFI compile option), threaded through to the
   compiler and backends. With it off, nothing changes.
2. Trap code, plus checked lowering in every backend, checking every index.
   It is safe on its own and measures the worst case. **Done** (see
   "Step 2 as built" below).
3. The side table: the checker records proven sites, and the backends
   skip their checks. **Done** (see "Step 3 as built" below).
4. In dynamic mode, downgrade bounds errors to hints. **Done** (see
   "Step 4 as built" below).
5. An unproven `require` is checked at runtime in dynamic mode. **Done**
   (see "Step 5 as built" below).
6. Trap locations (which index failed). **Done** (see "Step 6 as built"
   below).
7. `--verify-proofs` and the fuzzer changes. **Done** (see "Step 7 as
   built" below).
8. Division by zero. **Done**, as a trap (see "Step 8 as built" below).
9. AOT support: the trap needs a helper the host links in. **Done** (see
   "Step 9 as built" below).

## Step 2 as built

Where it differs from the sketch above:

- **No side table yet.** With dynamic checks on, every index is checked,
  proven or not. The table only matters once the checker fills it (step 3).
- **No trap location yet.** The trap reports only "index out of bounds",
  like the existing assertion trap.
- **Trap code:** `TRAP_INDEX_OUT_OF_BOUNDS = 4`, mirrored in `vm_arm64.S`,
  `vm_arm64.rs`, `stack_interp.h`, and `trap_reason_message`.
- **Cranelift and LLVM:** `icmp uge` against the static length or the
  slice's length field, branching to a cold block that calls a trap helper
  (marked `cold` and `noreturn` for LLVM).
- **Register VM:** as first built, the `CheckIndex { idx, len }` op that
  checked mode (`--checked`, for the soundness fuzzer) already emits, after
  a `LoadImm` (arrays) or `Load32Off 8` (slices), so each check cost two
  dispatches. Dynamic checks reuse checked mode's index checks but not its
  divisor or f32x4 lane checks. Since #159 the check is part of the
  indexing op, as in the stack VM, in both checked mode and dynamic checks:
  `SliceLoad32Checked` and `SliceStore32Checked` (tags 193 and 194) are
  checked twins of the fused slice ops, and the general path (arrays, and
  slices of wider elements) uses `ArrayIndexAddrChecked` (195, the length
  and element size in data words) and `SliceIndexAddrChecked` (196), which
  replace the check and `LoadImm, PtrMul, PtrAdd` (and the slice's `Load64`)
  with one op. Each keeps its site in its last data word. Only f32x4 lanes
  (checked mode) and arrays too big for the op's fields still use a
  separate `CheckIndex`.
- **Stack VM:** the check is part of the indexing op, so it costs no extra
  dispatch. Every index op has a `Checked*` twin that compares inside the
  handler: the slice loads and stores (`checked.slice.load32` and the rest),
  the fused slice and local-array ops (the local-array ones carry the length
  as a third immediate), and the tee-store fusion the optimizer forms. The
  general path (wider elements, structs) uses `checked.slice.index_addr` and
  `checked.array.index_addr`, which replace `load64, i64.const, ptr.mul,
  ptr.add` with one op. The Rust `StackVM`, which implements no fused ops,
  implements only the unfused checked ones.
- **AOT** refused `--dynamic-checks` until step 9: the trap helper isn't
  available at link time.
- **Tests:** `tests/cases/traps/index_oob_*.lyte` cover slice and array
  reads and writes, negative indices, wider elements and nested arrays, on
  all five backends. They use `assume` to get a bad index past the checker,
  since unproven indices are still errors until step 4. Running the whole
  golden suite with `--dynamic-checks` forced on gave the same output on
  every backend, except for the tests that print bytecode or IR.

Worst case, every index checked (release build, best of 3, Apple Silicon;
stack VM best of 5, after fusing its checks; before that it was +17% and
+9%; the register VMs as first built, with a separate `CheckIndex`):

| Backend | fft | sort |
|---|---|---|
| LLVM | 30 → 32 ms (+7%) | 21 → 22 ms (+5%) |
| Cranelift | 87 → 93 ms (+7%) | 38 → 38 ms (0%) |
| Stack VM | 450 → 465 ms (+3%) | 90 → 91 ms (+1%) |
| asm VM | 452 → 568 ms (+26%) | 66 → 85 ms (+29%) |
| Rust VM | 681 → 1023 ms (+50%) | 87 → 136 ms (+56%) |

The checker proves every index in both benchmarks, so step 3 should bring
these back to the default mode's times.

After #159 folded the register VM's checks into its indexing ops, with
every index checked (`--dynamic-checks --verify-proofs`; release build,
best of 9, Apple Silicon, on a loaded machine, so only the ratios within a
row mean much):

| Backend | fft | sort |
|---|---|---|
| asm VM, before | 529 → 714 ms (+35%) | 71 → 90 ms (+27%) |
| asm VM, after | 538 → 557 ms (+4%) | 66 → 67 ms (+2%) |
| Rust VM, before | 720 → 976 ms (+36%) | 96 → 135 ms (+41%) |
| Rust VM, after | 761 → 764 ms (0%) | 105 → 101 ms (-4%) |

The array op saves more than the check costs: unchecked, an array index is
`LoadImm, PtrMul, PtrAdd`, and checked it is one op. The default-mode
bytecode is unchanged, but the Rust interpreter's unchecked times went up
by about 3-5% (761 against 720 ms on fft): the four new arms in its
dispatch `match` cost the rest of the loop a little. Moving them out of
line didn't help the unchecked times and made checked fft 30% slower.

## Step 3 as built

- **What the checker records.** Every array and slice index it visits
  for real, and whether it proved it there. Visits in a loop's fixpoint
  passes and in `eval_pure` don't count: they're truncated along with the
  errors those passes make. A site is proven only if every visit that
  counts proved it, and a site never visited isn't listed, so it keeps its
  check. `SafetyChecker::proven_indices` returns the sites per function.
- **When.** In dynamic mode, `Compiler::specialize` runs the checker once
  more over the program as it will be compiled: after monomorphization and
  renaming, so function names are unique and expression ids final, and
  before field hoisting, which only appends expressions or replaces field
  reads. The result goes in `FuncDecl::proven_indices` (sorted; empty means
  check everything). A name that two functions share gets no proven sites.
  This second run costs about 0.3 ms of front-end time on fft and sort,
  roughly doubling it; reusing the first run's results would avoid that,
  but the ids and names change between them.
- **Backends.** Each check site asks `decl.index_proven(expr)`. The
  register VM's inliner switches `self.decl` to the callee, so inlined code
  uses the callee's sites. Lambdas are compiled as new declarations with no
  proven sites, so their indices stay checked. Checked mode (`--checked`)
  ignores the proofs, since it exists to test them.
- **What a proof trusts.** The same things the default mode does: `assume`
  statements, `require` clauses (proven at every call site, until step 5),
  and the host's promises about the globals it writes and the init entry.
- **`--verify-proofs`** (step 7) keeps the checks at proven sites, so an
  index an `assume` lied about still traps
  (`tests/cases/traps/verify_proofs_assume.lyte`).
- **Results.** With `--dynamic-checks` forced on, every golden test gives
  the same output as without it, including the ones that print bytecode and
  stack IR: every program in the suite compiles to exactly its default-mode
  code. fft and sort run at default-mode speed on all five backends.

## Step 4 as built

- **The split.** The checker marks each error from an index site as a
  bounds error (`SafetyError::bounds`). In dynamic mode,
  `Compiler::report_safety_errors` moves those to `last_safety_hints`
  instead of failing the compile. Everything else stays an error: unproven
  divisors (until step 8), and recursion with `--no-recursion` (unproven
  `require` clauses too, until step 5). f32x4 lane indices also stay errors,
  since they never get runtime checks.
- **Output.** The CLI doesn't print hints. The LSP shows them as hints
  ("checked at runtime: ..."). It has no host setting, so it shows them
  for scripts with the `@dynamic_checks` directive (see "Per-script opt-in
  as built").
- **Tests.** The trap tests now use plain unproven indices, with no
  `assume`: they compile only in dynamic mode, and each bad index traps. A
  unit test checks that an unproven index is a hint in dynamic mode and an
  error otherwise, and (until step 8) that an unproven divisor is an error
  either way.
- **What it means for the pro patches.** A guard around a direct `buf[i]`
  can now be deleted in a script that opts in. A guard around a call to a
  helper like `read_mem(buf, idx) require idx < buf.len` can't, until
  step 5 turns an unproven `require` into a check at the call.

## Step 5 as built

Where it differs from section 4's sketch:

- **The check is on entry to the callee, not at the call.** A function
  checks, when it's entered, each of its `require` clauses that some call
  couldn't be proved at (`FuncDecl::checked_requires`); a clause every call
  proves isn't checked. That needs no temporaries for the arguments (a
  check at the call would have to evaluate each argument once, and copying
  an array argument would change what the callee writes to), and it covers
  every caller. The cost is that calls the checker did prove pay for the
  check too.
- **Trap:** "require clause failed" (`TRAP_REQUIRE_FAILED = 5`), from a new
  op in each VM (`CheckRequire`; tag 192 in the register VM, `check.require`
  in the stack VM) and a trap helper in the JIT and LLVM.
- **Which clauses.** The final-program checker run from step 3 records, for
  each unproven clause, the callee and the clause
  (`SafetyError::require_of`). With `--verify-proofs` every clause is
  checked.
- **Inlining.** The body's proofs assume every clause, so the register VM
  doesn't inline a function that checks any. The stack VM's leaf inliner
  already refuses bodies with ops it doesn't know are pure.
- **Tests.** `tests/cases/traps/require_unproven.lyte` traps on all five
  backends. A unit test checks that only the unproven clause is checked,
  that the inlinable function keeps its check, and that default mode still
  rejects the call.
- **For the pro patches.** With step 4, a script that opts in can now drop
  the guards around `read_mem(buf, idx)` calls as well as around direct
  indexing: an out-of-range tap then traps instead of reading silence.
- **Scratch evaluation.** When the checker evaluates part of a clause with
  one call's argument intervals (`side_interval`, from #153), the index
  sites it visits are dropped with its errors: they say nothing about the
  clause in general, and a clause's index runs at the entry check.

## Step 6 as built

- **What's reported.** A failed bounds check reports the location of the
  index inside the brackets (`j` in `grid[i][j]`, since both index
  expressions share `grid`'s location); a failed `require` check reports
  the clause. The CLI prints `trap: index out of bounds at file:line:col`.
  Checked mode (`--checked`) reports locations too, through the same op.
- **Site tables.** Each compiled program keeps its checks' locations in a
  `CheckSites` table (`JIT::check_sites`, `LLVMCompiledProgram`,
  `VMProgram`, `StackProgram`), and each check carries its index there,
  its site. Each function's translator numbers its checks from the table's
  current length, and they're appended when it finishes.
- **How each backend reports the site.**
  - JIT and LLVM: the trap helper takes the site as an argument and writes
    1 + site to a new slot in the globals header, `TRAP_SITE_OFFSET` (28,
    between the trap reason and the jump buffer, previously unused). Only
    the cold trap path changes.
  - Register VM: `CheckIndex` and `CheckRequire` take a data word after
    the op holding the site, as `SLICE_NE` takes its element size; the
    interpreter and the ARM64 handler skip it, and on a trap store it
    (`VM::trap_site`, a new `trap_site` field in the asm context). The
    checked index ops added later (#159) keep the site in their last data
    word too.
  - Stack VM: each `Checked*` op and `CheckRequire` holds its site as a
    last field, not encoded in the instruction, whose immediates are full
    for some of them. The C handlers record the trapping instruction
    (`Ctx::trap_pc`), and `StackBackend::trap_site` maps it back through a
    per-instruction table built when the program is loaded. The optimizer's
    fusions carry the site into the fused op.
- **For hosts.** `lyte_program_get_trap(program, globals, &line, &column)`
  returns the trap's message after a call returns false, or NULL, and the
  check's location for a failed check. On the register-VM build (macOS
  without LLVM) it reads the trap from the VM, since that build's globals
  have no header; there, `lyte_entry_point_call` now also returns false on
  a trap, as the other builds do. The Swift wrapper exposes both:
  `LyteCompiler.dynamicChecks` and `Program.lastTrap(globals:)`.

## Step 7 as built

- **`--verify-proofs`** (`Compiler::verify_proofs`), with
  `--dynamic-checks`, keeps the runtime check at every index and `require`
  clause the checker proved, as well as at the ones it didn't. Each entry in
  a program's `CheckSites` records whether the checker proved it
  (`CheckSite::proven`), and a proven check that fails reports it: `trap:
  index out of bounds at f.lyte:3:5, which the safety checker proved can't
  happen`. That means the checker proved something false, or an `assume`
  isn't true. It replaces step 3's `--keep-proven-checks`.
- **Not a separate trap code.** Section 6 sketched `TRAP_PROOF_UNSOUND`.
  Instead the backends trap as before, and the report looks the site up,
  which needs no backend changes; `lyte_program_get_trap` still returns
  "index out of bounds" for it. Hosts don't run with `--verify-proofs`.
- **`checker_soundness` fuzzer:** besides checked mode (for programs the
  checker accepts), it now compiles every program, accepted or not, with
  dynamic checks and `--verify-proofs`, runs it as the host would, and
  fails if a proven check fails. That tests the proofs dynamic checks rely
  on (`proven_indices`, `require` clauses proven at every call), in rejected
  programs too. `LYTE_SOUNDNESS_STATS=1` counts these runs: in a 3-minute
  run about two thirds of programs compiled this way, with about 7 proven
  checks each, and none failed.
- **`differential` fuzzer:** the first input byte now picks dynamic-checks
  mode. In it, array reads and some stores use computed indices that can be
  out of bounds, and every backend must print the same output and the same
  trap, at the same check (`Compiler::last_trap` for the JIT and LLVM,
  `stack_interp_bridge::run_reporting_trap` for the stack VM).
  `LYTE_DIFF_DUMP=1` prints each program and its VM output, and the
  programs the quick check rejects. Of 285 random dynamic-mode inputs, 124
  trapped, all alike on every backend. (The fuzz crate has no `cranelift`
  feature, so this target has never compared the Cranelift JIT.)

## Step 8 as built

Section 5's first option: in dynamic mode, an integer `/` or `%` whose
divisor the checker can't prove non-zero is a hint, not an error, and gets
a runtime check that traps with "division by zero" (`TRAP_DIVISION_BY_ZERO
= 6`) at the divisor's location. Float division is unchanged (IEEE).

- **Checker.** An unproven divisor's error is marked
  `SafetyError::divisor`, and each integer division is recorded as a site
  alongside the index sites, so a proven divisor gets no check
  (`FuncDecl::proven_indices` holds both kinds of site).
- **Backends.**
  - JIT and LLVM: a compare and a branch to a cold trap helper, before the
    divide (whose `MIN / -1` handling is unchanged).
  - Register VM: checked mode's `CheckNonZero` op, now with a site word.
    It's emitted for dynamic checks too, and the ARM64 interpreter now
    implements it, so checked-mode division tests run there as well.
  - Stack VM: a `check.divisor` op that reads the divisor in place before
    `i32.div_s` / `div_u` / `rem`. Division isn't hot enough to need fused
    checked twins.
- **Fuzzing.** The differential fuzzer's dynamic mode generates `/` and
  `%`, with the divisor masked to `(e & 1)` half the time so it's often
  zero. Of 300 random dynamic-mode inputs, 60 trapped on division and 116 on
  an index, alike on every backend. In the soundness fuzzer every program
  now compiles in verify mode (unproven divisors no longer stop it), with
  about 8 proven checks each, and in 3,000 programs none failed.

## Step 9 as built

`--aot` now compiles `--dynamic-checks` (and `--verify-proofs`). The object
can't call the Rust trap helpers or long-jump to a `setjmp` the JIT path
sets up, so it does what it already does for `assert`:

- **Weak hooks.** A failed check calls `<prefix>_index_trap`,
  `<prefix>_require_trap` or `<prefix>_div_trap` with the state and the
  check's site. The object defines a weak default for each hook it uses,
  which aborts. A host overrides one to report the failure; it must not
  return (abort, or long-jump out), since the code after the call is
  unreachable.
- **Header.** For the hooks the program uses, the generated `.h` declares
  them and adds the site tables `<prefix>_check_site_line`,
  `<prefix>_check_site_column` and `<prefix>_check_site_proven`, with
  `<PREFIX>_CHECK_SITE_COUNT`. It also lists the new trap codes 4 to 6. A
  program without runtime checks gets the same object and header as before.
- **Test.** `aot_dynamic_checks_call_the_trap_hook` (macOS arm64) compiles
  an object for this machine, links it into two C harnesses with `cc`, and
  runs them: one overrides the hook and prints the failed check's line and
  column, the other keeps the default and aborts.

## Per-script opt-in as built

Issue #155. A script asks for dynamic checks itself:

```
// A delay line that relies on runtime bounds checks.
@dynamic_checks

var buf: [f32; 48000]
...
```

- **Syntax: a directive, `@name` alone on a line.** `@` already starts a
  macro invocation in an expression, but never a declaration, so at the top
  level it is free and adds no keyword (`pragma` or `dynamic_checks` as
  keywords would break existing identifiers). It reads like a Swift
  attribute. Only `@dynamic_checks` exists so far; the parser returns
  directives as `parser::Directives` from `parse_program_with_directives`
  (`parse_program` drops them), so they aren't declarations and no pass
  over `Decl` sees them.
- **Position: before the first declaration.** Comments and blank lines may
  come first, so golden-test headers and license comments are fine. A
  directive after a declaration, an unknown name (`@bogus`), or anything
  else on the directive's line is a parse error, and a misplaced directive
  has no effect. Keeping directives at the top makes the setting visible at
  a glance and keeps it a file-level property.
- **Scope: the whole compile.** Files are compiled as one program, so a
  directive in any parsed file turns dynamic checks on for all of them
  (the CLI given a directory, the LSP with several open documents, an FFI
  host adding several sources). Dynamic mode is sound either way (an
  unproven index gets a check), so the cost of the wider scope is only that
  another file's unproven indices compile with checks instead of being
  rejected.
- **Host interaction: OR.** `Compiler::dynamic_checks` stays the host's
  setting (`--dynamic-checks`, `lyte_compiler_set_dynamic_checks`);
  `Compiler::dynamic_checks_enabled()` is true if it or a directive is set,
  and is what the checker and codegen consult. So the host can force
  dynamic mode on, but can't refuse it: a script written for runtime checks
  would just fail to compile otherwise. The FFI and Swift layers need no
  change. A host that wants to refuse (say, to require statically proven
  scripts) would need a tri-state setting (on / script's choice / off);
  that's left open below.
- **Not the default.** A script without the directive compiles exactly as
  before: every unproven index is a compile error unless the host turns
  dynamic mode on.
- **LSP.** It runs no host setting, so the directive is what turns its
  "checked at runtime" hints on.
- **Tests.** `tests/cases/directives/`: `dynamic_checks_trap.lyte` (an
  unproven index compiles with no flag and traps on every backend),
  `dynamic_checks_missing.lyte` (the same program without the directive is
  rejected), and parse errors for a directive after a declaration, an
  unknown directive, and trailing tokens. Unit tests cover the parser
  (`test_directives`), the host/script OR
  (`dynamic_checks_directive_turns_dynamic_mode_on`) and the LSP hints
  (`dynamic_checks_directive_turns_errors_into_hints`).
- **Not done.** `--ast` and `Decl::pretty_print` don't print directives.

## Open questions

- **What Audulus does when a node traps on the audio thread:** mute it, show
  an error badge, or retry on the next block? A trap is only better than the
  current silent zero if the user can see it.
- **Where the option lives:** both, as built: a host setting and the
  `@dynamic_checks` directive, OR'd. Open: whether a host should be able to
  refuse a script's directive (a tri-state host setting).
- **Whether dynamic mode should ever become the default**, once there is data
  from scripts that opt in.
- **Hoisting checks out of loops:** if a loop runs `0..n` and indexes `a[i]`,
  one check of `n <= a.len` before the loop could replace the per-iteration
  check. Worth doing later, if benchmarks show the per-iteration checks
  matter.
