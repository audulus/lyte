Inputs that once crashed a fuzz target, one directory per target
(`fuzz/regressions/<target>/`). The `fuzz-replay` job in
`.github/workflows/rust.yml` runs every file here, along with the corpus the
nightly Fuzz workflow has built up, on every push and pull request, so a bug
that was fixed stays fixed.

When the Fuzz workflow (`.github/workflows/fuzz.yml`) finds a crash:

1. Download the `fuzz-artifacts-<target>` artifact from the failed run.
2. Reproduce it: `cargo +nightly fuzz run <target> <crash-file>`.
3. Minimize it: `cargo +nightly fuzz tmin <target> <crash-file>`.
4. Fix the bug, then copy the minimized input here as
   `fuzz/regressions/<target>/<short-name>`. Where the input is a Lyte
   program, a golden test under `tests/cases/` is usually worth adding too.

Replay them locally with:

```
cargo +nightly fuzz run <target> fuzz/regressions/<target> -- -runs=0
```
