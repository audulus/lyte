# lyte

![build status](https://github.com/audulus/lyte/actions/workflows/rust.yml/badge.svg)
[![dependency status](https://deps.rs/repo/github/audulus/lyte/status.svg)](https://deps.rs/repo/github/audulus/lyte)

Lyte is a simple, statically-typed programming language designed for writing [Audulus](https://audulus.com) nodes. It compiles to native code via Cranelift or LLVM, with a VM backend for environments where JIT isn't available (iOS).

## Features

- Familiar syntax (a mix of Rust and Swift)
- Function and operator overloading
- Generics constrained by interfaces
- Type inference
- No GC — no recursive data structures, no heap allocation
- Memory safety with static bounds checking
- Cranelift and LLVM JIT backends
- VM backend for sandboxed environments (iOS)
- Safe cancellation of long-running programs

## Quick Start

```bash
# Build
cargo build

# Run a file with JIT
cargo run --bin lyte hello.lyte -c

# Run a file with VM
cargo run --bin lyte hello.lyte -r

# Run all tests
cargo test --workspace
```

The CLI's exit status says how the run went, on every backend and with `--checked`:

| Status | Meaning |
|--------|---------|
| 0 | Success |
| 1 | Compile error (parse, type or safety check, codegen), unreadable file, or internal compiler error |
| 2 | Bad command line |
| 3 | The program trapped: a failed check or `assert`, call stack overflow, or cancellation. The trap is printed on stderr as `trap: ...` |

Given a directory, the CLI compiles its files together as one program, so the status is that program's.

Golden tests declare a nonzero status with `// expected exit status: 3`.

## Documentation

- [Lyte DSP Quick Start](docs/quickstart.md) - practical Audulus DSP node examples and current DSP authoring notes.
- [Learning Lyte](docs/language-guide.md) - beginner-friendly language guide for current Lyte syntax and behavior.
- [Optimization Tips for Lyte](docs/optimizing_lyte.md) - control-rate processing, timing, SIMD, and performance measurement.

### LLVM JIT Backend (Optional)

Lyte includes an optional LLVM JIT backend alongside the default Cranelift backend. It needs LLVM 19.

On macOS, LLVM comes from the [official LLVM release binaries](https://github.com/llvm/llvm-project/releases/tag/llvmorg-19.1.7), not Homebrew. `ci/prepare-llvm.sh` downloads them (about 1.3 GB per architecture), compiles their LTO bitcode archives to native code, and prints a prefix for `llvm-sys`. The first run takes a few minutes; the result is cached under `~/Library/Caches/lyte/llvm`.

```bash
# Build with LLVM support (requires the "llvm" feature)
export LLVM_SYS_191_PREFIX="$(ci/prepare-llvm.sh arm64)"
cargo build --features llvm

# Run a file with the LLVM backend
cargo run -p lyte-cli --features llvm -- hello.lyte -l
```

`./test.sh` does this for you. On Linux, install LLVM 19 via your package manager (e.g. `apt install llvm-19-dev libpolly-19-dev libzstd-dev`) and set `LLVM_SYS_191_PREFIX` to the install prefix (e.g. `/usr/lib/llvm-19`).

## Language Tour

### Hello World

```rust
main {
    println("hello world")
}
```

### Variables and Control Flow

```rust
main {
    var x = 42
    let y = x + 1    // immutable binding

    if x > 0 {
        println("positive")
    } else {
        println("non-positive")
    }

    var sum = 0
    for i in 0 .. 10 {
        sum = sum + i
    }
}
```

### Functions

Functions support type annotations, overloading, and implicit returns (the last expression is the return value).

```rust
add(a: i32, b: i32) -> i32 {
    a + b
}

add(a: f32, b: f32) -> f32 {
    a + b
}

fact(x: i32) -> i32 {
    if x == 1 { return 1 }
    x * fact(x - 1)
}

main {
    assert(add(2, 3) == 5)
    assert(add(1.0, 2.0) == 3.0)
    assert(fact(5) == 120)
}
```

### Structs

```rust
struct Point {
    x: f32,
    y: f32
}

length(p: Point) -> f32 {
    sqrt(p.x * p.x + p.y * p.y)
}

main {
    var p: Point
    p.x = 3.0
    p.y = 4.0
    assert(length(p) == 5.0)
}
```

### Operator Overloading

Define `__add`, `__sub`, `__mul`, `__div`, `__mod`, or the bitwise `__and`, `__or`, `__xor`, `__shl`, `__shr` for custom types:

```rust
__add(lhs: Point, rhs: Point) -> Point {
    var p: Point
    p.x = lhs.x + rhs.x
    p.y = lhs.y + rhs.y
    p
}

__mul(lhs: Point, rhs: f32) -> Point {
    var p: Point
    p.x = lhs.x * rhs
    p.y = lhs.y * rhs
    p
}
```

### Enums

```rust
enum Direction { Up, Down, Left, Right }

is_vertical(d: Direction) -> bool {
    (d == .Up) || (d == .Down)
}

main {
    var d = Direction.Up
    assert(is_vertical(d))
    assert(!is_vertical(.Left))
}
```

### Arrays

Fixed-size arrays with static bounds checking:

```rust
main {
    var a = [1, 2, 3, 4, 5]
    assert(a[0] == 1)
    assert(a.len == 5)

    var grid: [f32; 64]
    for i in 0 .. 64 {
        grid[i] = 0.0
    }
}
```

### Tuples

```rust
main {
    var pair = (1, 2)
    assert(pair.0 == 1)
    assert(pair.1 == 2)
}
```

### Slices

Slices are dynamically-sized views into arrays. Passing a slice shares the underlying elements with the caller:

```rust
sum(a: [i32]) -> i32 {
    var s = 0
    for i in 0 .. a.len {
        s = s + a[i]
    }
    s
}

main {
    assert(sum([1, 2, 3]) == 6)

    var data = [10, 20, 30, 40, 50]
    assert(sum(data) == 150)
}
```

### Lambdas and Closures

```rust
apply(x: i32, f: i32 -> i32) -> i32 {
    f(x)
}

main {
    var f = |x| x * 2
    assert(f(3) == 6)

    assert(apply(5, |x| x + 1) == 6)

    // closures capture variables by reference
    var count = 0
    var inc = || count = count + 1
    inc()
    inc()
    assert(count == 2)
}
```

### Generics

Generic functions infer type parameters from arguments:

```rust
id<T>(x: T) -> T { x }

map<T0, T1, N>(a: [T0; N], f: T0 -> T1) -> [T1; N] {
    var i = 0
    var b: [T1; N]
    while i < a.len {
        b[i] = f(a[i])
        i = i + 1
    }
    b
}

main {
    assert(id(42) == 42)
    assert(id("hello") == "hello")
    assert(map([1, 2, 3], |x| x + 1) == [2, 3, 4])
}
```

### Generic Structs

```rust
struct Pair<A, B> {
    first: A,
    second: B
}

main {
    var p: Pair<i32, f32>
    p.first = 1
    p.second = 2.0
}
```

### Interfaces

Interfaces constrain generics and enable static dispatch:

```rust
interface Compare<A> {
    cmp(lhs: A, rhs: A) -> i32
}

sort<T, N>(array: [T; N]) -> [T; N] where Compare<T> {
    var a = array
    var i = 0
    while i < a.len {
        var j = 0
        while j < a.len - 1 - i {
            if cmp(a[j], a[j + 1]) > 0 {
                var tmp = a[j]
                a[j] = a[j + 1]
                a[j + 1] = tmp
            }
            j = j + 1
        }
        i = i + 1
    }
    a
}

// Implement Compare for i32 (not as lhs - rhs, which can wrap)
cmp(lhs: i32, rhs: i32) -> i32 {
    if lhs < rhs { -1 } else if lhs > rhs { 1 } else { 0 }
}

main {
    assert(sort([3, 1, 2]) == [1, 2, 3])
}
```

### A Real-World Example: Biquad Filter

```rust
struct Biquad {
    b0: f32, b1: f32, b2: f32,
    a1: f32, a2: f32,
    x1: f32, x2: f32,
    y1: f32, y2: f32
}

lpf(fc: f32, fs: f32, q: f32) -> Biquad {
    var w0 = 2.0 * 3.14159265 * fc / fs
    var alpha = sin(w0) / (2.0 * q)
    var cs = cos(w0)
    var a0 = 1.0 + alpha
    var inv = 1.0 / a0

    var bq: Biquad
    bq.b1 = (1.0 - cs) * inv
    bq.b0 = bq.b1 / 2.0
    bq.b2 = bq.b0
    bq.a1 = (0.0 - 2.0 * cs) * inv
    bq.a2 = (1.0 - alpha) * inv
    return bq
}

process(bq: Biquad, x: f32) -> (Biquad, f32) {
    var y = bq.b0*x + bq.b1*bq.x1 + bq.b2*bq.x2
              - bq.a1*bq.y1 - bq.a2*bq.y2
    bq.x2 = bq.x1
    bq.x1 = x
    bq.y2 = bq.y1
    bq.y1 = y
    (bq, y)
}
```

## Language Server

Lyte includes an LSP server (`lyte-lsp`) that provides IDE features for any editor that supports the Language Server Protocol.

### Features

- **Diagnostics** — parse errors, type errors, and safety warnings as you type
- **Hover** — show inferred types for expressions and variables
- **Go to Definition** — jump to function and struct field definitions

### Building

```bash
cargo build -p lyte-lsp
```

The binary is at `target/debug/lyte-lsp` (or `target/release/lyte-lsp` with `--release`).

### VS Code

A VS Code extension is included in `vscode-lyte/`. To install it locally:

```bash
cd vscode-lyte
npm install
code --install-extension .
```

The extension activates on `.lyte` files and starts the language server automatically. Set `lyte.lspPath` in VS Code settings if the `lyte-lsp` binary isn't on your `PATH`.

### Other Editors

Point your editor's LSP client at the `lyte-lsp` binary. It communicates over stdin/stdout using the standard LSP protocol. For example, in Neovim with `nvim-lspconfig`:

```lua
vim.lsp.start({
    name = 'lyte',
    cmd = { 'lyte-lsp' },
    filetypes = { 'lyte' },
})
```

## Embedding via Swift Package

Lyte is available as a Swift package for embedding in macOS and iOS apps. Add it to your `Package.swift`:

```swift
dependencies: [
    .package(url: "https://github.com/audulus/lyte.git", from: "0.12.0")
]
```

The package auto-selects the best backend: LLVM JIT on ARM macOS, VM on iOS and other platforms.

```swift
let compiler = LyteCompiler(entryPoints: ["init", "process"])
try compiler.addSource(source, filename: "node.lyte")
let program = try compiler.compile()

let globals = program.allocGlobals()
let initEP = program.entryPoint(named: "init")!
let processEP = program.entryPoint(named: "process")!

initEP.call(globals: globals)     // initialize state
processEP.call(globals: globals)  // run on audio thread
```

Entry point handles are resolved once at compile time and called with zero overhead — no string lookups on the hot path.

By default, an array index the safety checker can't prove in bounds is a compile error. Set `dynamicChecks` to compile it with a runtime bounds check instead (unproven `require` clauses and integer divisors are checked at runtime too). A call that traps — a failed check or assert, or cancellation — returns false, and `lastTrap(globals:)` says why and, for a failed check, where:

```swift
let compiler = LyteCompiler(entryPoints: ["process"])
compiler.dynamicChecks = true
let program = try compiler.compile(source: source, filename: "node.lyte")
let globals = program.allocGlobals()
if !program.entryPoint(named: "process")!.call(globals: globals),
   let trap = program.lastTrap(globals: globals) {
    print(trap.message, trap.line, trap.column)  // e.g. "index out of bounds" 3 12
}
```

The trap is kept in the globals buffer itself: a call on one buffer doesn't change another's, a new buffer starts with none, and the next call on the same buffer replaces it. Calls take no lock to record it. See `docs/CHECKED_INDEXING.md`.

On the JIT backends, Lyte locals live on the calling thread's stack. The compiler allows stack frames up to 1 MB, and all backends allow nested calls to use about 4 MB of frames in total before trapping. So call JIT entry points from a thread with a stack of at least 8 MB, which leaves margin for the host's own frames. A smaller stack can crash the process instead of trapping. The 512 KB default for secondary pthreads on macOS is far too small. The VM backends keep locals in their own preallocated 4 MB buffer and don't depend on the thread stack size.

Compiling doesn't need a large thread stack: the compiler's entry points switch to their own 64 MB stack when less than 32 MB is left, so hosts and editors can check and compile from any thread. Brackets, blocks, unary operators and lambdas may nest at most 256 levels deep, counting the function body's braces; deeper nesting is a compile error. An `else if` chain may have at most 1,024 `else if`s (counting chains nested in its branches); a longer one is a compile error. Both limits also apply after macros are expanded into their call sites, so macros that invoke each other inside brackets or chains can't compose past them. A chain of operators like `a + b + c`, or of postfix calls, fields, indexing and casts like `x.a.b`, may have at most 1,024 operators (counting chains it sits in, such as an operand or argument of another chain); a longer one is a compile error. Like the others, it also applies after macro expansion.

## Releasing

Run the **Release xcframework** workflow from the Actions tab (or with `gh`),
passing the version number:

```bash
gh workflow run release.yml -f version=0.36
```

Do **not** create the release or the tag by hand — the workflow creates both,
and creating them yourself produces a release with no xcframework attached.

The `release.yml` CI workflow:

1. Fails fast if the version is malformed or the tag/release already exists
2. Builds `CLyte.xcframework` for macOS (ARM64 + x86_64) and iOS
3. Builds the Swift package against that xcframework, before publishing anything
4. Commits the new URL + checksum to `Package.swift` on a `release/<version>` branch
5. Creates the release and tag **at that commit**, uploading `CLyte.xcframework.zip`
6. Clones the fresh tag and runs `swift build` against it
7. Fast-forwards `main` onto the released commit, and deletes the staging branch

The tag comes last because `Package.swift`'s `binaryTarget` has to name the URL
and checksum of the artifact for the release being cut, so the commit updating
it must exist before the tag does. Tagging first leaves the tag pointing at the
previous release's xcframework, which breaks consumers who pin a version as soon
as the Swift wrapper starts calling a newly added FFI symbol (see issue #37).

`main` comes last for the mirror-image reason: a `Package.swift` on `main` naming
an artifact that does not exist yet breaks everyone resolving by branch. Hence
the staging branch — nothing reaches `main` until the release is published and
verified. If a release fails or the version is wrong, the release and tag are
deleted so the version can be re-run, and `main` was never touched.

If `main` moves while the xcframework is building, the workflow aborts before
publishing rather than tagging sources the binary was not built from. Re-run it.

The xcframework is self-contained: LLVM and its zstd dependency are statically linked into both macOS slices, built from the official LLVM 19 release binaries by `ci/prepare-llvm.sh` for the deployment target in `build-xcframework.sh`. Swift consumers only need system libraries (libc++, libz, libcurses, and on macOS libffi), which `Package.swift` links.

## Architecture

The compiler pipeline:

1. **Lexer** — tokenizes source text
2. **Parser** — builds an AST
3. **Type Checker** — Hindley-Milner inference with constraint solving
4. **Safety Checker** — static bounds checking and division-by-zero detection via abstract interpretation
5. **Code Generation** — Cranelift JIT, LLVM JIT, or VM bytecode

See [`src/README.md`](src/README.md) for detailed design notes.

## Benchmarks

Three benchmarks compare Lyte (VM, ARM64 VM, JIT, LLVM) against C, Lua 5.5, and LuaJIT:

| Benchmark | Description |
|-----------|-------------|
| **Biquad** | 10M samples through a 1kHz lowpass filter (DSP) |
| **Sort** | Quicksort 10K elements × 50 iterations |
| **FFT** | 1024-point radix-2 FFT × 2000 iterations |

Results from the latest CI run are in the [Actions workflow summary](../../actions/workflows/rust.yml) (click the latest run, scroll to "Benchmark Results").

```bash
./benchmark/run.sh        # run locally (requires lua and luajit)
```
