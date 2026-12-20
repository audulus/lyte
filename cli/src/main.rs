use clap::Parser;
use std::fs;
use std::panic;
use std::time::Instant;

#[derive(Parser, Debug)]
#[clap(author, version, about, long_about = None)]
struct Args {
    file: String,

    /// Parse and type-check only, do not compile or run.
    #[clap(long)]
    check: bool,

    #[clap(long)]
    ast: bool,

    #[clap(long)]
    ir: bool,

    #[clap(long)]
    bytecode: bool,

    /// Dump stack-based IR (for Silverfir-nano-style interpreters).
    #[clap(long)]
    stack_ir: bool,

    /// Discover fusion patterns in the stack IR.
    #[clap(long)]
    discover_fusion: bool,

    #[clap(long)]
    timing: bool,

    /// Select backend: "jit" (default), "vm", or "llvm".
    /// Falls back to LYTE_BACKEND env var if not specified.
    #[clap(long, default_value = "")]
    backend: String,

    /// Skip this backend (for golden tests). If the source contains
    /// `// skip-backend: <value>`, reproduce expected stdout and exit.
    /// Falls back to LYTE_SKIP_BACKEND env var if not specified.
    #[clap(long, default_value = "")]
    skip_backend: String,

    /// Run on the VM in checked mode, whatever `--backend` says: trap on
    /// any out-of-bounds index or integer division by zero, which the
    /// safety checker should have ruled out. For testing its soundness.
    #[clap(long)]
    checked: bool,

    /// Allow `assume` statements (parse file as if it were a prelude).
    #[clap(long)]
    allow_assume: bool,

    /// A global the host writes, such as a port (repeatable, or
    /// comma-separated). With none given, every global is host-written.
    #[clap(long = "host-global", value_delimiter = ',')]
    host_globals: Vec<String>,

    /// The entry point the host runs once, before anything else, such as
    /// `init`. The safety checker starts it from zeroed globals and the
    /// rest of the program from the state it leaves.
    #[clap(long = "init-entry")]
    init_entry: Option<String>,

    /// Reject recursive functions (direct or mutual) in the safety checker
    /// and skip call-depth runtime checks in the JIT/LLVM backends.
    #[clap(long)]
    no_recursion: bool,

    /// Give array indices, `require` clauses and integer divisors the safety
    /// checker can't prove a runtime check instead of rejecting them (see
    /// docs/CHECKED_INDEXING.md). A failed check stops the program with
    /// "index out of bounds", "require clause failed" or "division by
    /// zero".
    #[clap(long)]
    dynamic_checks: bool,

    /// With --dynamic-checks, keep the runtime checks the safety checker
    /// proved can't fail too, and report one that fails as the checker's
    /// mistake (for testing the checker, or an `assume`).
    #[clap(long)]
    verify_proofs: bool,

    /// Entry point function name(s), comma-separated. Defaults to "main".
    #[clap(long)]
    entry: Option<String>,

    /// Ahead-of-time compile to a Mach-O object file at the given path. A
    /// companion `.h` is written next to it. Requires the `llvm` feature and
    /// implies `--no-recursion`. Combine outputs from multiple `--target`
    /// runs with `lipo -create` to produce a fat universal object.
    #[clap(long)]
    aot: Option<String>,

    /// Symbol prefix for AOT outputs. Defaults to the stem of the --aot path.
    #[clap(long)]
    aot_prefix: Option<String>,

    /// Target for `--aot`. One of: `ios-arm64` (default), `macos-arm64`,
    /// `macos-x86_64`.
    #[clap(long, default_value = "ios-arm64")]
    target: String,
}

/// The compiler treats entry points as optional (undefined ones are skipped),
/// so requiring them is the client's job. The CLI needs every requested entry
/// point to exist before it compiles or runs anything.
fn require_entry_points(compiler: &lyte::Compiler) -> bool {
    let missing = compiler.missing_entry_points();
    for name in &missing {
        eprintln!("entry point function '{}' not found", name);
    }
    missing.is_empty()
}

/// Exit status after a compile error, a bad file or an internal compiler
/// error. (clap exits 2 on a bad command line.)
const EXIT_COMPILE_ERROR: i32 = 1;

/// Exit status after the program traps: a failed check or assert, stack
/// overflow, or cancellation.
const EXIT_TRAP: i32 = 3;

fn run(args: Args) -> i32 {
    let mut paths = vec![];

    if let Ok(entries) = fs::read_dir(args.file.clone()) {
        for entry in entries {
            let path = entry.unwrap().path();
            paths.push(path.into_os_string().into_string().unwrap());
        }
    } else {
        paths.push(args.file.clone());
    }

    // Check for skip-backend directive: if the source contains
    // `// skip-backend: <backend>` and the current skip-backend matches,
    // reproduce expected stdout from the test file and exit (for golden tests).
    let skip_backend = if args.skip_backend.is_empty() {
        std::env::var("LYTE_SKIP_BACKEND").unwrap_or_default()
    } else {
        args.skip_backend.clone()
    };
    if !skip_backend.is_empty() {
        for path in &paths {
            if let Ok(contents) = fs::read_to_string(path) {
                let directive = format!("// skip-backend: {}", skip_backend);
                if contents.contains(&directive) {
                    // Replay expected stdout AND expected stderr so golden test
                    // comparison passes on a skipped backend.
                    #[derive(Copy, Clone, PartialEq)]
                    enum Mode {
                        None,
                        Stdout,
                        Stderr,
                    }
                    let mut mode = Mode::None;
                    let mut status = 0;
                    for line in contents.lines() {
                        if let Some(rest) = line.strip_prefix("// expected exit status:") {
                            status = rest.trim().parse().unwrap_or(0);
                            continue;
                        }
                        if line.starts_with("// expected stdout:") {
                            mode = Mode::Stdout;
                            continue;
                        }
                        if line.starts_with("// expected stderr:") {
                            mode = Mode::Stderr;
                            continue;
                        }
                        if mode != Mode::None {
                            if let Some(rest) = line.strip_prefix("// ") {
                                match mode {
                                    Mode::Stdout => println!("{}", rest),
                                    Mode::Stderr => eprintln!("{}", rest),
                                    Mode::None => {}
                                }
                            } else {
                                mode = Mode::None;
                            }
                        }
                    }
                    return status;
                }
            }
        }
    }

    let mut compiler = lyte::Compiler::new();
    compiler.no_recursion = args.no_recursion;
    compiler.dynamic_checks = args.dynamic_checks;
    compiler.verify_proofs = args.verify_proofs;
    for name in &args.host_globals {
        compiler.add_host_global(name);
    }
    if let Some(name) = &args.init_entry {
        compiler.set_init_entry(name);
    }
    for path in &paths {
        if let Ok(contents) = fs::read_to_string(path) {
            let parse_path = if args.allow_assume {
                "<prelude>"
            } else {
                path.as_str()
            };
            if !compiler.parse(&contents, parse_path) {
                return EXIT_COMPILE_ERROR;
            }
        } else {
            eprintln!("could not read file {:?}", path);
            return EXIT_COMPILE_ERROR;
        }
    }

    if let Some(ref entry) = args.entry {
        let names: Vec<&str> = entry.split(',').collect();
        compiler.set_entry_points(&names);
    }

    if args.ast {
        compiler.print_ast();
    }

    if !compiler.check() {
        return EXIT_COMPILE_ERROR;
    }

    // For `--check`, also run monomorphization so the post-monomorph safety
    // check (which catches bounds violations in `[T; N]` function bodies)
    // fires here too. The actual compiled code is discarded. Undefined entry
    // points are simply skipped — many test snippets are entry-point-less.
    if args.check && compiler.has_decls() {
        if let Err(e) = compiler.specialize() {
            eprintln!("{}", e);
            return EXIT_COMPILE_ERROR;
        }
    }

    compiler.print_ir = args.ir;

    // Set when the program traps on any backend, so the run exits with
    // EXIT_TRAP. The backends print the trap themselves.
    let mut trapped = false;

    // Handle AOT compile (writes a .o + .h and exits).
    #[cfg(feature = "llvm")]
    {
        if let Some(out) = args.aot.as_deref() {
            if !require_entry_points(&compiler) {
                return EXIT_COMPILE_ERROR;
            }
            return run_aot(
                &mut compiler,
                out,
                args.aot_prefix.as_deref(),
                &args.target,
            );
        }
    }
    #[cfg(not(feature = "llvm"))]
    {
        if args.aot.is_some() {
            eprintln!("--aot requires the `llvm` cargo feature");
            return EXIT_COMPILE_ERROR;
        }
    }

    // Select backend via --backend flag, falling back to LYTE_BACKEND env var.
    // Checked mode exists only in the VM, so it picks the VM backend.
    let backend = if args.checked {
        "vm".to_string()
    } else if args.backend.is_empty() {
        std::env::var("LYTE_BACKEND").unwrap_or_default()
    } else {
        args.backend.clone()
    };
    let should_run = !args.check
        && !args.ast
        && !args.bytecode
        && !args.ir
        && !args.stack_ir
        && !args.discover_fusion;
    #[cfg(feature = "cranelift")]
    let run_jit = should_run && (backend.is_empty() || backend == "jit");
    #[cfg(not(feature = "cranelift"))]
    let run_jit = false;
    // Fall back to VM when no JIT backend is available and no backend specified.
    #[cfg(feature = "cranelift")]
    let run_vm = should_run && backend == "vm";
    #[cfg(not(feature = "cranelift"))]
    let run_vm = should_run && (backend.is_empty() || backend == "vm");
    #[cfg(target_arch = "aarch64")]
    let run_asm = should_run && backend == "asm";
    #[cfg(not(target_arch = "aarch64"))]
    let run_asm = false;
    #[cfg(feature = "llvm")]
    let run_llvm = should_run && backend == "llvm";
    #[cfg(not(feature = "llvm"))]
    let run_llvm = false;
    let run_stack = should_run && backend == "stack";

    if run_jit
        || run_vm
        || run_asm
        || run_llvm
        || run_stack
        || args.bytecode
        || args.stack_ir
        || args.discover_fusion
        || args.ir
    {
        if !compiler.has_decls() {
            println!("{:?}", Err::<(), _>("No declarations to compile"));
            return EXIT_COMPILE_ERROR;
        }

        if !require_entry_points(&compiler) {
            return EXIT_COMPILE_ERROR;
        }

        let compile_start = Instant::now();
        if let Err(e) = compiler.specialize() {
            eprintln!("{}", e);
            return EXIT_COMPILE_ERROR;
        }

        if args.bytecode {
            let compiled = if args.checked {
                compiler.compile_vm_checked()
            } else {
                compiler.compile_vm()
            };
            match compiled {
                Ok(program) => {
                    for func in &program.functions {
                        print!("{}", func);
                    }
                }
                Err(e) => {
                    eprintln!("VM compilation error: {}", e);
                    return EXIT_COMPILE_ERROR;
                }
            }
        }

        if args.stack_ir {
            match compiler.compile_stack() {
                Ok(program) => {
                    for func in &program.functions {
                        println!(
                            "fn {} (params: {}, locals: {}, memory: {} bytes):",
                            func.name, func.param_count, func.local_count, func.local_memory
                        );
                        for (i, op) in func.ops.iter().enumerate() {
                            println!("  {:>4}: {}", i, op);
                        }
                        println!();
                    }
                }
                Err(e) => {
                    eprintln!("Stack IR compilation error: {}", e);
                    return EXIT_COMPILE_ERROR;
                }
            }
        }

        if args.discover_fusion {
            // Compile WITHOUT the optimizer to see unfused patterns.
            match compiler.compile_stack_unfused() {
                Ok(program) => {
                    lyte::stack_discover::print_report(&[&program]);
                }
                Err(e) => {
                    eprintln!("Stack IR compilation error: {}", e);
                    return EXIT_COMPILE_ERROR;
                }
            }
        }

        let compile_elapsed = compile_start.elapsed();

        #[cfg(feature = "cranelift")]
        if run_jit {
            if args.timing {
                eprintln!("compile: {:.0}µs", compile_elapsed.as_micros());
            }
            let start = Instant::now();
            if !compiler.run() {
                return EXIT_COMPILE_ERROR;
            }
            trapped |= compiler.last_trap.is_some();
            let elapsed = start.elapsed();
            if args.timing {
                eprintln!("jit exec: {:.3}s", elapsed.as_secs_f64());
            }
        }

        #[cfg(feature = "llvm")]
        if run_llvm {
            let (llvm_compile, llvm_exec) = compiler.run_llvm();
            trapped |= compiler.last_trap.is_some();
            if args.timing {
                eprintln!(
                    "compile: {:.0}µs (front {:.0}µs + llvm {:.0}µs)",
                    compile_elapsed.as_micros() as f64 + llvm_compile.as_micros() as f64,
                    compile_elapsed.as_micros(),
                    llvm_compile.as_micros()
                );
                eprintln!("llvm exec: {:.3}s", llvm_exec.as_secs_f64());
            }
        }

        if args.ir && !should_run {
            if backend == "llvm" {
                #[cfg(feature = "llvm")]
                compiler.print_llvm_ir();
            } else {
                #[cfg(feature = "cranelift")]
                {
                    if let Err(e) = compiler.jit() {
                        eprintln!("compilation error: {}", e);
                        return EXIT_COMPILE_ERROR;
                    }
                }
            }
        }

        if run_vm || run_asm {
            let vm_compile_start = Instant::now();
            let compiled = if args.checked {
                compiler.compile_vm_checked()
            } else {
                compiler.compile_vm()
            };
            let program = match compiled {
                Ok(p) => p,
                Err(e) => {
                    eprintln!("VM compilation error: {}", e);
                    return EXIT_COMPILE_ERROR;
                }
            };
            let vm_compile_elapsed = vm_compile_start.elapsed();
            if args.timing {
                let label = if run_asm { "asm" } else { "vm" };
                eprintln!(
                    "compile: {:.0}µs (front {:.0}µs + {} codegen {:.0}µs)",
                    compile_elapsed.as_micros() as f64 + vm_compile_elapsed.as_micros() as f64,
                    compile_elapsed.as_micros(),
                    label,
                    vm_compile_elapsed.as_micros()
                );
            }

            println!("compilation successful");
            let start = Instant::now();
            let mut vm = lyte::vm::VM::new();
            if run_asm {
                #[cfg(target_arch = "aarch64")]
                {
                    let _result = vm.run_asm(&program);
                }
                if args.timing {
                    eprintln!("asm exec: {:.3}s", start.elapsed().as_secs_f64());
                }
            } else {
                let _result = vm.run(&program);
                if args.timing {
                    eprintln!("vm exec: {:.3}s", start.elapsed().as_secs_f64());
                }
            }
            if let Some(msg) = vm.trap {
                trapped = true;
                let loc = program.check_sites.get(vm.trap_site);
                eprintln!("trap: {}", lyte::cancel::trap_text(msg, loc));
            }
        }

        if run_stack {
            #[cfg(has_stack_interp)]
            {
                let stack_compile_start = Instant::now();
                let program = match compiler.compile_stack() {
                    Ok(p) => p,
                    Err(e) => {
                        eprintln!("Stack VM compilation error: {}", e);
                        return EXIT_COMPILE_ERROR;
                    }
                };
                let stack_compile_elapsed = stack_compile_start.elapsed();
                if args.timing {
                    eprintln!(
                        "compile: {:.0}µs (front {:.0}µs + stack codegen {:.0}µs)",
                        compile_elapsed.as_micros() as f64
                            + stack_compile_elapsed.as_micros() as f64,
                        compile_elapsed.as_micros(),
                        stack_compile_elapsed.as_micros()
                    );
                }

                println!("compilation successful");
                let start = Instant::now();
                // Prints the trap itself.
                trapped |= lyte::stack_interp_bridge::run_reporting_trap(&program).is_some();
                if args.timing {
                    eprintln!("stack exec: {:.3}s", start.elapsed().as_secs_f64());
                }
            }
            #[cfg(not(has_stack_interp))]
            {
                eprintln!("Stack VM backend requires Clang (preserve_none + musttail)");
                return EXIT_COMPILE_ERROR;
            }
        }
    }

    if trapped {
        EXIT_TRAP
    } else {
        0
    }
}

#[cfg(feature = "llvm")]
fn run_aot(
    compiler: &mut lyte::Compiler,
    output: &str,
    prefix_override: Option<&str>,
    target_str: &str,
) -> i32 {
    if !compiler.no_recursion {
        eprintln!("--aot requires --no-recursion");
        return EXIT_COMPILE_ERROR;
    }
    if !compiler.has_decls() {
        eprintln!("--aot: no declarations to compile");
        return EXIT_COMPILE_ERROR;
    }
    let target = match lyte::llvm_aot::AotTarget::parse(target_str) {
        Ok(t) => t,
        Err(e) => {
            eprintln!("{}", e);
            return EXIT_COMPILE_ERROR;
        }
    };
    if let Err(e) = compiler.specialize() {
        eprintln!("{}", e);
        return EXIT_COMPILE_ERROR;
    }
    let path = std::path::PathBuf::from(output);
    let prefix = match prefix_override {
        Some(p) => p.to_string(),
        None => path
            .file_stem()
            .and_then(|s| s.to_str())
            .map(sanitize_aot_prefix)
            .unwrap_or_else(|| "lyte".to_string()),
    };
    if prefix.is_empty() {
        eprintln!("--aot: prefix is empty (use --aot-prefix to override)");
        return EXIT_COMPILE_ERROR;
    }
    match compiler.compile_aot(&path, &prefix, target) {
        Ok(()) => 0,
        Err(e) => {
            eprintln!("{}", e);
            EXIT_COMPILE_ERROR
        }
    }
}

#[cfg(feature = "llvm")]
fn sanitize_aot_prefix(stem: &str) -> String {
    let mut out: String = stem
        .chars()
        .map(|c| {
            if c.is_ascii_alphanumeric() || c == '_' {
                c
            } else {
                '_'
            }
        })
        .collect();
    // C identifiers can't start with a digit.
    if let Some(first) = out.chars().next() {
        if first.is_ascii_digit() {
            out.insert(0, '_');
        }
    }
    out
}

fn main() {
    let args = Args::parse();

    let result = panic::catch_unwind(panic::AssertUnwindSafe(|| run(args)));

    match result {
        Ok(code) => std::process::exit(code),
        Err(e) => {
            let msg = if let Some(s) = e.downcast_ref::<&str>() {
                s.to_string()
            } else if let Some(s) = e.downcast_ref::<String>() {
                s.clone()
            } else {
                "unknown error".to_string()
            };
            eprintln!("internal compiler error: {}", msg);
            std::process::exit(EXIT_COMPILE_ERROR);
        }
    }
}
