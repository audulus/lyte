
Requires nightly and cargo-fuzz:

```
rustup toolchain install nightly
cargo install cargo-fuzz
```

Fuzz targets:

```
cargo +nightly fuzz run lexer         # tokenizer only
cargo +nightly fuzz run parser        # parse to AST
cargo +nightly fuzz run checker       # parse + type check
cargo +nightly fuzz run compile_jit   # full pipeline: parse, check, JIT compile & run
cargo +nightly fuzz run compile_vm    # full pipeline: parse, check, VM compile & run
cargo +nightly fuzz run checker_soundness  # safety checker soundness (see below)
```

`checker_soundness` tests that the safety checker is sound: if it accepts a
program, running the program must never index out of bounds or divide an
integer by zero. It generates programs full of those risks (indices from loop
variables, arithmetic and globals; division by variables; `&&`/`||`/`!`
guards, some subtly wrong; mutation in loops; calls that write globals or
reference arguments; helpers with `require` clauses), and runs each one the
checker accepts on the VM in checked mode (`Compiler::compile_vm_checked`),
which traps on every out-of-bounds index and integer division by zero. Any
such trap is a checker bug: the panic message has the program, which should
be minimized into a golden test under `tests/cases/` once fixed. Run a
program in checked mode from the CLI with `--checked`.

Set `LYTE_SOUNDNESS_STATS=1` to print, every 1000 programs, how many the
checker accepted and how many it rejected that ran without a trap anyway (a
rough measure of how conservative it is), and `LYTE_SOUNDNESS_DUMP=1` to
print every generated program.

Useful flags:

```
cargo +nightly fuzz run compile_jit -- -max_total_time=120 -max_len=256
```

## CI

Fuzzing in CI is split in two:

- **Fuzz** (`.github/workflows/fuzz.yml`) fuzzes every target for 5 minutes
  nightly, on every push to main, and on demand (Actions -> Fuzz -> Run
  workflow, which takes the number of seconds). It never runs on pull
  requests, so it never fails one. It keeps each target's corpus in the
  Actions cache between runs, and uploads crashing inputs as
  `fuzz-artifacts-<target>`.
- **fuzz-replay** (a job in `.github/workflows/rust.yml`) runs on every push
  and pull request. It doesn't fuzz: it runs every input in that corpus and in
  `fuzz/regressions/` once (`-- -runs=0`), so it gives the same answer on
  every run. See `regressions/README.md` for turning a crash into a
  regression input.
