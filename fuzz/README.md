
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
cargo +nightly fuzz run differential  # generate programs, compare output across backends
```

`differential` runs each generated program on the register VM and compares
the output from the Cranelift JIT, the stack VM (when built with Clang) and
the ARM64 assembly interpreter (on aarch64) against it. To include the LLVM
backend, build with the `llvm` feature and point `LLVM_SYS_191_PREFIX` at an
LLVM 19 install:

```
LLVM_SYS_191_PREFIX=/opt/homebrew/opt/llvm@19 cargo +nightly fuzz run differential --features llvm
```

CI runs it this way in the `build-llvm` job.

Useful flags:

```
cargo +nightly fuzz run compile_jit -- -max_total_time=120 -max_len=256
```
