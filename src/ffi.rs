#[cfg(not(feature = "llvm"))]
use std::cell::UnsafeCell;
use std::ffi::{CStr, CString};
use std::os::raw::c_char;
use std::panic::{self, AssertUnwindSafe};
use std::ptr;

use crate::compiler::Compiler;
#[cfg(all(not(feature = "llvm"), target_os = "ios"))]
use crate::stack_interp_bridge::StackBackend;
use crate::vm::PrintCallbackFn;
#[cfg(all(not(feature = "llvm"), not(target_os = "ios")))]
use crate::vm::{LinkedProgram, VMProgram, VM};

/// Info about a single global variable, with pre-computed C strings.
struct GlobalInfo {
    name: CString,
    offset: usize,
    size: usize,
    ty: CString,
    is_extern: bool,
}

/// An entry point: backend-specific data.
/// Index matches the order of entry points passed to lyte_compiler_new.
/// Entry points are optional — a requested name that isn't defined in the
/// source keeps its slot (as None) so the indices stay stable.
struct EntryPointInfo {
    #[cfg(feature = "llvm")]
    fn_addr: usize,
    #[cfg(all(not(feature = "llvm"), not(target_os = "ios")))]
    func_idx: crate::vm::FuncIdx,
    #[cfg(all(not(feature = "llvm"), target_os = "ios"))]
    func_idx: u32,
}

/// Opaque handle to a lyte compiler instance.
pub struct LyteCompiler {
    compiler: Compiler,
    last_error: Option<CString>,
    /// Whether an internal compiler error (panic) has occurred,
    /// rendering this compiler instance invalid.
    ice_occurred: bool,
}

impl LyteCompiler {
    fn set_error(&mut self, msg: &str) {
        self.last_error = Some(CString::new(msg).unwrap_or_default());
    }
}

/// Run a closure, catching any panic and storing it as the last error.
/// Returns `false` if a panic occurred or if the compiler is in an invalid
/// state due to a previous ICE.
unsafe fn catch_panic(c: *mut LyteCompiler, f: impl FnOnce(&mut LyteCompiler) -> bool) -> bool {
    if (*c).ice_occurred {
        (*c).set_error("compiler is in an invalid state after a previous internal compiler error");
        return false;
    }
    let result = panic::catch_unwind(AssertUnwindSafe(|| f(&mut *c)));
    match result {
        Ok(v) => v,
        Err(e) => {
            let msg = if let Some(s) = e.downcast_ref::<&str>() {
                format!("internal compiler error: {}", s)
            } else if let Some(s) = e.downcast_ref::<String>() {
                format!("internal compiler error: {}", s)
            } else {
                "internal compiler error".to_string()
            };
            (*c).set_error(&msg);
            (*c).ice_occurred = true;
            false
        }
    }
}

/// Create a new compiler instance with the given entry point names.
/// Pass NULL/0 to default to a single "main" entry point.
///
/// Compilers created through this FFI enable `--no-recursion` by
/// default: the safety checker rejects any recursive call graph and
/// the native backends skip the per-function call-depth check, which
/// recovers the ~2x DSP regression documented in
/// docs/LLVM_CALL_DEPTH_REGRESSION.md. Lyte code compiled through the
/// xcframework must therefore have a DAG call graph.
#[no_mangle]
pub unsafe extern "C" fn lyte_compiler_new(
    entry_points: *const *const c_char,
    count: usize,
) -> *mut LyteCompiler {
    let mut compiler = Compiler::new();
    compiler.no_recursion = true;

    if !entry_points.is_null() && count > 0 {
        let mut names = Vec::with_capacity(count);
        for i in 0..count {
            let name_ptr = *entry_points.add(i);
            if !name_ptr.is_null() {
                if let Ok(s) = CStr::from_ptr(name_ptr).to_str() {
                    names.push(s.to_string());
                }
            }
        }
        let refs: Vec<&str> = names.iter().map(|s| s.as_str()).collect();
        compiler.set_entry_points(&refs);
    }

    Box::into_raw(Box::new(LyteCompiler {
        compiler,
        last_error: None,
        ice_occurred: false,
    }))
}

/// Free a compiler instance.
#[no_mangle]
pub unsafe extern "C" fn lyte_compiler_free(ptr: *mut LyteCompiler) {
    if !ptr.is_null() {
        drop(Box::from_raw(ptr));
    }
}

/// Returns true if an internal compiler error (panic) has occurred,
/// rendering this compiler instance invalid. A new compiler must be created.
#[no_mangle]
pub unsafe extern "C" fn lyte_compiler_had_ice(ptr: *const LyteCompiler) -> bool {
    if ptr.is_null() {
        return false;
    }
    (*ptr).ice_occurred
}

/// Get the last error message, or NULL if no error.
#[no_mangle]
pub unsafe extern "C" fn lyte_compiler_get_error(ptr: *const LyteCompiler) -> *const c_char {
    if ptr.is_null() {
        return ptr::null();
    }
    match &(*ptr).last_error {
        Some(s) => s.as_ptr(),
        None => ptr::null(),
    }
}

/// Add source code to the compiler. May be called multiple times.
/// Returns true on success.
#[no_mangle]
pub unsafe extern "C" fn lyte_compiler_add_source(
    ptr: *mut LyteCompiler,
    source: *const c_char,
    filename: *const c_char,
) -> bool {
    if ptr.is_null() || source.is_null() || filename.is_null() {
        return false;
    }
    let src = source;
    let fname = filename;
    catch_panic(ptr, |c| {
        let source = match CStr::from_ptr(src).to_str() {
            Ok(s) => s,
            Err(_) => {
                c.set_error("invalid UTF-8 in source");
                return false;
            }
        };
        let filename = match CStr::from_ptr(fname).to_str() {
            Ok(s) => s,
            Err(_) => {
                c.set_error("invalid UTF-8 in filename");
                return false;
            }
        };
        c.last_error = None;
        if !c.compiler.parse(source, filename) {
            c.set_error(&c.compiler.last_errors.join("\n"));
            return false;
        }
        true
    })
}

/// Add trusted prelude source code to the compiler.
/// The prelude is allowed to use `assume` statements.
/// Line numbers in the prelude are independent of the main source.
/// Returns true on success.
#[no_mangle]
pub unsafe extern "C" fn lyte_compiler_add_prelude(
    ptr: *mut LyteCompiler,
    source: *const c_char,
) -> bool {
    if ptr.is_null() || source.is_null() {
        return false;
    }
    let src = source;
    catch_panic(ptr, |c| {
        let source = match CStr::from_ptr(src).to_str() {
            Ok(s) => s,
            Err(_) => {
                c.set_error("invalid UTF-8 in prelude source");
                return false;
            }
        };
        c.last_error = None;
        if !c.compiler.parse(source, "<prelude>") {
            c.set_error(&c.compiler.last_errors.join("\n"));
            return false;
        }
        true
    })
}

/// Declare that the host writes the global named `name`: a port, `frames`,
/// `sampleRate` and the like. Once any is declared, every other global is
/// the program's own, written only by the program. If none is declared,
/// every global is treated as host-written. A name the program doesn't
/// declare is ignored. Call before lyte_compiler_check or
/// lyte_compiler_compile. Returns true on success.
///
/// Safety checks rely on this. Once any global is declared, the host must:
/// - run the program only on a globals buffer from lyte_globals_alloc,
///   which starts zeroed, and never reuse it for another program;
/// - never write a global it didn't declare, directly, through an extern
///   function's context, or by copying values into it (such as carrying
///   state over when a script is recompiled).
/// Otherwise an array index the checker proved in bounds may not be, and
/// is accessed without a runtime check.
#[no_mangle]
pub unsafe extern "C" fn lyte_compiler_add_host_global(
    ptr: *mut LyteCompiler,
    name: *const c_char,
) -> bool {
    if ptr.is_null() || name.is_null() {
        return false;
    }
    let name_ptr = name;
    catch_panic(ptr, |c| {
        let name = match CStr::from_ptr(name_ptr).to_str() {
            Ok(s) => s,
            Err(_) => {
                c.set_error("invalid UTF-8 in host global name");
                return false;
            }
        };
        c.last_error = None;
        c.compiler.add_host_global(name);
        true
    })
}

/// Declare that the host runs the entry point `name` (such as "init") once,
/// before anything else in the program, and never again. The safety checker
/// then starts it from zeroed globals and everything else from the state it
/// leaves. It affects only globals the program owns, so it does nothing
/// unless the host also names its globals with lyte_compiler_add_host_global,
/// and it's ignored if the program can call `name` itself or `name` isn't an
/// entry point the compiler was created with. Call before
/// lyte_compiler_check or lyte_compiler_compile. Returns true on success.
///
/// Safety checks rely on this, on top of what lyte_compiler_add_host_global
/// asks. The host must call `name` first on a fresh globals buffer, exactly
/// once, and if it doesn't return normally (a runtime fault, or cancelled),
/// never run anything on that buffer again. Otherwise an array index the
/// checker proved in bounds may not be, and is accessed without a runtime
/// check.
#[no_mangle]
pub unsafe extern "C" fn lyte_compiler_set_init_entry(
    ptr: *mut LyteCompiler,
    name: *const c_char,
) -> bool {
    if ptr.is_null() || name.is_null() {
        return false;
    }
    let name_ptr = name;
    catch_panic(ptr, |c| {
        let name = match CStr::from_ptr(name_ptr).to_str() {
            Ok(s) => s,
            Err(_) => {
                c.set_error("invalid UTF-8 in init entry name");
                return false;
            }
        };
        c.last_error = None;
        c.compiler.set_init_entry(name);
        true
    })
}

/// Choose whether an array index the safety checker can't prove in bounds
/// gets a runtime bounds check (`enabled`) or is a compile error (the
/// default). See docs/CHECKED_INDEXING.md. A failed check stops the call
/// like a failed assert, with TRAP_INDEX_OUT_OF_BOUNDS. Proven indices get
/// no check. A `require` clause the checker can't prove at a call is checked
/// on entry to the function instead (TRAP_REQUIRE_FAILED), and an integer
/// divisor it can't prove non-zero is checked before the division
/// (TRAP_DIVISION_BY_ZERO). Call before lyte_compiler_check or
/// lyte_compiler_compile. Returns true on success.
#[no_mangle]
pub unsafe extern "C" fn lyte_compiler_set_dynamic_checks(
    ptr: *mut LyteCompiler,
    enabled: bool,
) -> bool {
    if ptr.is_null() {
        return false;
    }
    catch_panic(ptr, |c| {
        c.last_error = None;
        c.compiler.dynamic_checks = enabled;
        true
    })
}

/// Parse and type-check (including safety checks) all added source,
/// without specializing or invoking any backend.
/// Returns true if the program is well-typed and safe; false otherwise.
/// On failure, the error message is available via lyte_compiler_get_error.
#[no_mangle]
pub unsafe extern "C" fn lyte_compiler_check(ptr: *mut LyteCompiler) -> bool {
    if ptr.is_null() {
        return false;
    }
    catch_panic(ptr, |c| {
        c.last_error = None;
        if !c.compiler.check() {
            c.set_error(&c.compiler.last_errors.join("\n"));
            return false;
        }
        true
    })
}

// ============ Program API ============

// On LLVM builds: JIT backend with function pointers.
#[cfg(feature = "llvm")]
pub struct LyteProgram {
    inner: crate::llvm_jit::LLVMCompiledProgram,
    globals_size: usize,
    globals_info: Vec<GlobalInfo>,
    entry_points: Vec<Option<EntryPointInfo>>,
    cancel_callback: Option<unsafe extern "C" fn(*mut u8) -> bool>,
    cancel_userdata: *mut u8,
    print_callback: Option<PrintCallbackFn>,
    print_userdata: *mut u8,
}

// On non-LLVM non-iOS builds: byte-VM backend with function indices.
// Used by the default (non-xcframework) build, CLI, fuzz targets, etc.
#[cfg(all(not(feature = "llvm"), not(target_os = "ios")))]
pub struct LyteProgram {
    vm_program: VMProgram,
    linked: LinkedProgram,
    /// The VM's mutable state. lyte_entry_point_call mutates it through the
    /// cell rather than through a `&mut LyteProgram`, so other threads may
    /// hold a `&LyteProgram` during a call (lyte_program_get_trap reading
    /// another buffer's trap, which reads only fields outside the cell).
    vm: UnsafeCell<VM>,
    /// The size of the globals the VM uses, which start at offset 0. The
    /// buffer's trap trailer (see `vm_trap_trailer_offset`) follows them.
    vm_globals_size: usize,
    /// The buffer size hosts allocate: `vm_globals_size` plus the trailer.
    globals_size: usize,
    globals_info: Vec<GlobalInfo>,
    entry_points: Vec<Option<EntryPointInfo>>,
    cancel_callback: Option<unsafe extern "C" fn(*mut u8) -> bool>,
    cancel_userdata: *mut u8,
    print_callback: Option<PrintCallbackFn>,
    print_userdata: *mut u8,
}

// On iOS (non-LLVM) builds: stack interpreter backend via the C interp.
// Requires has_stack_interp (set by build.rs when compiling with clang,
// which is always the case for iOS cross-builds). The cancel callback is
// forwarded into the C interp's Ctx by lyte_entry_point_call and polled
// at backward jumps.
/// Where the register VM's globals buffer keeps the trap of its last call:
/// after the VM's globals, which start at offset 0 and so leave no room for
/// the header the other backends use. The trailer is a trap reason (u32)
/// then a trap site (u32, 1 + the check's index, or 0), like the header's
/// `TRAP_REASON_OFFSET` and `TRAP_SITE_OFFSET` slots. The VM never touches
/// it: only lyte_entry_point_call writes it, and lyte_program_get_trap reads
/// it. Keeping the trap in the buffer, rather than in a table on the
/// program, means the call takes no lock and allocates nothing, and a
/// buffer's trap can't outlive it. The trailer is one 64-bit word, written
/// and read atomically (see `write_vm_trap`).
#[cfg(all(not(feature = "llvm"), not(target_os = "ios")))]
fn vm_trap_trailer_offset(vm_globals_size: usize) -> usize {
    vm_globals_size.next_multiple_of(8)
}

/// The size of the register VM's trap trailer.
#[cfg(all(not(feature = "llvm"), not(target_os = "ios")))]
const VM_TRAP_TRAILER_SIZE: usize = 8;

/// Store a trap (reason, site) in the register VM's trailer at `trailer`.
/// Reason and site go in one 64-bit atomic store, so a reader on another
/// thread sees both from the same call, never a torn pair, and the store
/// takes no lock (`AtomicU64` is lock-free on every target we build for).
/// A trailer that isn't 8-byte aligned (only in a host's own buffer, since
/// lyte_globals_alloc aligns to 16) falls back to a plain store.
#[cfg(all(not(feature = "llvm"), not(target_os = "ios")))]
unsafe fn write_vm_trap(trailer: *mut u8, reason: u32, site: Option<u32>) {
    let word = reason as u64 | (site.map_or(0, |s| s + 1) as u64) << 32;
    if trailer as usize % 8 == 0 {
        (*(trailer as *const std::sync::atomic::AtomicU64))
            .store(word, std::sync::atomic::Ordering::Release);
    } else {
        ptr::write_unaligned(trailer as *mut u64, word);
    }
}

/// Load the trap `write_vm_trap` stored at `trailer`.
#[cfg(all(not(feature = "llvm"), not(target_os = "ios")))]
unsafe fn read_vm_trap(trailer: *const u8) -> (u32, Option<u32>) {
    let word = if trailer as usize % 8 == 0 {
        (*(trailer as *const std::sync::atomic::AtomicU64)).load(std::sync::atomic::Ordering::Acquire)
    } else {
        ptr::read_unaligned(trailer as *const u64)
    };
    let site = match (word >> 32) as u32 {
        0 => None,
        n => Some(n - 1),
    };
    (word as u32, site)
}

#[cfg(all(not(feature = "llvm"), target_os = "ios"))]
pub struct LyteProgram {
    /// The interpreter's mutable state, mutated by lyte_entry_point_call
    /// through the cell so a `&LyteProgram` may exist during a call (see
    /// the register VM's `vm` field).
    backend: UnsafeCell<StackBackend>,
    /// The program's check sites, kept outside `backend` so
    /// lyte_program_get_trap can read them while a call is running.
    check_sites: crate::cancel::CheckSites,
    globals_size: usize,
    globals_info: Vec<GlobalInfo>,
    entry_points: Vec<Option<EntryPointInfo>>,
    cancel_callback: Option<unsafe extern "C" fn(*mut u8) -> bool>,
    cancel_userdata: *mut u8,
    print_callback: Option<PrintCallbackFn>,
    print_userdata: *mut u8,
}

/// Parse, type-check, specialize, and compile all added source into
/// a LyteProgram (auto-selects JIT or VM backend).
/// Returns NULL on error. Caller must free with lyte_program_free.
#[no_mangle]
pub unsafe extern "C" fn lyte_compiler_compile(ptr: *mut LyteCompiler) -> *mut LyteProgram {
    if ptr.is_null() {
        return ptr::null_mut();
    }
    let c = &mut *ptr;
    if c.ice_occurred {
        c.set_error("compiler is in an invalid state after a previous internal compiler error");
        return ptr::null_mut();
    }
    let result = panic::catch_unwind(AssertUnwindSafe(|| {
        c.last_error = None;

        if !c.compiler.check() {
            c.set_error(&c.compiler.last_errors.join("\n"));
            return ptr::null_mut();
        }
        let errors_before = c.compiler.last_errors.len();
        if let Err(e) = c.compiler.specialize() {
            // Prefer the located errors specialize() recorded (type too large,
            // post-monomorph safety failures) over its one-line summary.
            let detailed = &c.compiler.last_errors[errors_before..];
            if detailed.is_empty() {
                c.set_error(&e);
            } else {
                c.set_error(&detailed.join("\n"));
            }
            return ptr::null_mut();
        }

        let make_globals_info = |base_offset: usize| -> Vec<GlobalInfo> {
            c.compiler
                .globals_info_with_offset(base_offset)
                .into_iter()
                .map(|(name, offset, size, ty, is_extern)| GlobalInfo {
                    name: CString::new(name).unwrap_or_default(),
                    offset,
                    size,
                    ty: CString::new(ty).unwrap_or_default(),
                    is_extern,
                })
                .collect()
        };
        let entry_point_names = c.compiler.effective_entry_points();

        #[cfg(feature = "llvm")]
        {
            match c.compiler.compile_program() {
                Ok(compiled) => {
                    let globals_size = compiled.globals_size();
                    let globals_info =
                        make_globals_info(crate::cancel::CANCEL_FLAG_RESERVED as usize);
                    let inner = match compiled {
                        crate::compiler::CompiledProgram::Llvm(p) => p,
                        _ => unreachable!(),
                    };

                    let entry_points: Vec<Option<EntryPointInfo>> = entry_point_names
                        .iter()
                        .map(|ep_name| {
                            inner
                                .entry_points
                                .get(ep_name)
                                .map(|&fn_addr| EntryPointInfo { fn_addr })
                        })
                        .collect();

                    let program = Box::new(LyteProgram {
                        inner,
                        globals_size,
                        globals_info,
                        entry_points,
                        cancel_callback: None,
                        cancel_userdata: ptr::null_mut(),
                        print_callback: None,
                        print_userdata: ptr::null_mut(),
                    });

                    Box::into_raw(program)
                }
                Err(e) => {
                    c.set_error(&e);
                    ptr::null_mut()
                }
            }
        }

        #[cfg(all(not(feature = "llvm"), not(target_os = "ios")))]
        {
            match c.compiler.compile_vm() {
                Ok(vm_program) => {
                    let vm_globals_size = vm_program.globals_size;
                    let globals_size =
                        vm_trap_trailer_offset(vm_globals_size) + VM_TRAP_TRAILER_SIZE;
                    let globals_info = make_globals_info(0);
                    let linked = LinkedProgram::from_program(&vm_program);
                    let vm = VM::new();

                    let entry_points: Vec<Option<EntryPointInfo>> = entry_point_names
                        .iter()
                        .map(|ep_name| {
                            vm_program
                                .entry_points
                                .get(ep_name)
                                .map(|&func_idx| EntryPointInfo { func_idx })
                        })
                        .collect();

                    let program = Box::new(LyteProgram {
                        vm_program,
                        linked,
                        vm: UnsafeCell::new(vm),
                        vm_globals_size,
                        globals_size,
                        globals_info,
                        entry_points,
                        cancel_callback: None,
                        cancel_userdata: ptr::null_mut(),
                        print_callback: None,
                        print_userdata: ptr::null_mut(),
                    });

                    Box::into_raw(program)
                }
                Err(e) => {
                    c.set_error(&e);
                    ptr::null_mut()
                }
            }
        }

        #[cfg(all(not(feature = "llvm"), target_os = "ios"))]
        {
            match c.compiler.compile_stack() {
                Ok(stack_program) => {
                    let globals_size = stack_program.globals_size;
                    let globals_info =
                        make_globals_info(crate::cancel::CANCEL_FLAG_RESERVED as usize);

                    let entry_points: Vec<Option<EntryPointInfo>> = entry_point_names
                        .iter()
                        .map(|ep_name| {
                            stack_program
                                .entry_points
                                .get(ep_name)
                                .map(|&func_idx| EntryPointInfo { func_idx })
                        })
                        .collect();

                    let backend = StackBackend::new(&stack_program);

                    let program = Box::new(LyteProgram {
                        backend: UnsafeCell::new(backend),
                        check_sites: stack_program.check_sites.clone(),
                        globals_size,
                        globals_info,
                        entry_points,
                        cancel_callback: None,
                        cancel_userdata: ptr::null_mut(),
                        print_callback: None,
                        print_userdata: ptr::null_mut(),
                    });

                    Box::into_raw(program)
                }
                Err(e) => {
                    c.set_error(&e);
                    ptr::null_mut()
                }
            }
        }
    }));
    match result {
        Ok(p) => p,
        Err(e) => {
            let msg = if let Some(s) = e.downcast_ref::<&str>() {
                format!("internal compiler error: {}", s)
            } else if let Some(s) = e.downcast_ref::<String>() {
                format!("internal compiler error: {}", s)
            } else {
                "internal compiler error".to_string()
            };
            c.set_error(&msg);
            c.ice_occurred = true;
            ptr::null_mut()
        }
    }
}

/// Free a compiled program.
#[no_mangle]
pub unsafe extern "C" fn lyte_program_free(ptr: *mut LyteProgram) {
    if !ptr.is_null() {
        drop(Box::from_raw(ptr));
    }
}

/// Get the size in bytes of the globals buffer needed.
#[no_mangle]
pub unsafe extern "C" fn lyte_program_get_globals_size(ptr: *const LyteProgram) -> usize {
    if ptr.is_null() {
        return 0;
    }
    (*ptr).globals_size
}

/// Get the number of global variables.
#[no_mangle]
pub unsafe extern "C" fn lyte_program_get_globals_count(ptr: *const LyteProgram) -> usize {
    if ptr.is_null() {
        return 0;
    }
    (*ptr).globals_info.len()
}

/// Get the name of a global variable by index.
#[no_mangle]
pub unsafe extern "C" fn lyte_program_get_global_name(
    ptr: *const LyteProgram,
    index: usize,
) -> *const c_char {
    if ptr.is_null() {
        return ptr::null();
    }
    let p = &*ptr;
    p.globals_info
        .get(index)
        .map_or(ptr::null(), |g| g.name.as_ptr())
}

/// Get the byte offset of a global variable.
#[no_mangle]
pub unsafe extern "C" fn lyte_program_get_global_offset(
    ptr: *const LyteProgram,
    index: usize,
) -> usize {
    if ptr.is_null() {
        return 0;
    }
    let p = &*ptr;
    p.globals_info.get(index).map_or(0, |g| g.offset)
}

/// Get the size in bytes of a global variable.
#[no_mangle]
pub unsafe extern "C" fn lyte_program_get_global_size(
    ptr: *const LyteProgram,
    index: usize,
) -> usize {
    if ptr.is_null() {
        return 0;
    }
    let p = &*ptr;
    p.globals_info.get(index).map_or(0, |g| g.size)
}

/// Get the type of a global variable as a string.
#[no_mangle]
pub unsafe extern "C" fn lyte_program_get_global_type(
    ptr: *const LyteProgram,
    index: usize,
) -> *const c_char {
    if ptr.is_null() {
        return ptr::null();
    }
    let p = &*ptr;
    p.globals_info
        .get(index)
        .map_or(ptr::null(), |g| g.ty.as_ptr())
}

/// Returns true if the global at this index is an extern function.
#[no_mangle]
pub unsafe extern "C" fn lyte_program_get_global_is_extern(
    ptr: *const LyteProgram,
    index: usize,
) -> bool {
    if ptr.is_null() {
        return false;
    }
    let p = &*ptr;
    p.globals_info.get(index).map_or(false, |g| g.is_extern)
}

/// Bind a host function to an extern function slot in the globals buffer.
/// The offset should come from lyte_program_get_global_offset for an extern function global.
/// The host function must use C calling conventions with a prepended context parameter:
///   extern fn foo(i32) -> f32  →  float (*)(void* ctx, int32_t)
/// The caller must ensure func_ptr and context remain valid for program execution.
#[no_mangle]
pub unsafe extern "C" fn lyte_globals_bind_extern(
    globals: *mut u8,
    offset: usize,
    func_ptr: *const u8,
    context: *mut u8,
) {
    if globals.is_null() {
        return;
    }
    // Extern layout: {fn_ptr: *const (), context: *const ()} — 16 bytes
    ptr::write_unaligned(globals.add(offset) as *mut usize, func_ptr as usize);
    ptr::write_unaligned(globals.add(offset + 8) as *mut usize, context as usize);
}

/// Returns true if the entry point at the given index was defined in the
/// compiled source. Entry points are optional: a requested name that isn't
/// defined simply isn't compiled, and it's up to the caller to decide whether
/// that's an error.
#[no_mangle]
pub unsafe extern "C" fn lyte_program_has_entry_point(
    ptr: *const LyteProgram,
    entry_point: usize,
) -> bool {
    if ptr.is_null() {
        return false;
    }
    let program = &*ptr;
    matches!(program.entry_points.get(entry_point), Some(Some(_)))
}

/// Call an entry point by index with an external globals buffer.
/// The index corresponds to the order of entry points passed to lyte_compiler_new.
/// Returns true on success, false if cancelled, if the index is invalid, or if
/// that entry point wasn't defined in the source.
#[no_mangle]
pub unsafe extern "C" fn lyte_entry_point_call(
    ptr: *mut LyteProgram,
    entry_point: usize,
    globals: *mut u8,
) -> bool {
    if ptr.is_null() || globals.is_null() {
        return false;
    }
    // Only a shared reference: lyte_program_get_trap may read this program
    // on another thread while the call runs, so a `&mut LyteProgram` here
    // would alias its `&LyteProgram` (UB, #196). The state a call mutates
    // lives in an UnsafeCell (`vm`, `backend`), and lyte_program_get_trap
    // reads only fields outside it.
    let program = &*ptr;
    let ep = match program.entry_points.get(entry_point) {
        Some(Some(ep)) => ep,
        _ => return false,
    };

    // Install print callback for the duration of this call.
    crate::vm::set_print_callback(program.print_callback, program.print_userdata);

    let result;

    #[cfg(feature = "llvm")]
    {
        extern "C" {
            fn setjmp(env: *mut u8) -> i32;
        }
        type Entry = unsafe extern "C" fn(*mut u8, *mut u8);
        crate::cancel::set_cancel_callback(
            globals,
            program.cancel_callback,
            program.cancel_userdata,
        );
        let jmp_buf_ptr = globals.add(crate::cancel::JMPBUF_OFFSET);
        if setjmp(jmp_buf_ptr) == 0 {
            let code_fn: Entry = std::mem::transmute(ep.fn_addr);
            code_fn(globals, ptr::null_mut());
            result = true;
        } else {
            result = false; // cancelled
        }
    }

    #[cfg(all(not(feature = "llvm"), not(target_os = "ios")))]
    {
        let func_idx = ep.func_idx;
        // Calls on one program must not overlap (they share this VM, as
        // the `LyteProgram*` parameter implies), so this is the only
        // reference to it.
        let vm = &mut *program.vm.get();
        if let Some(cb) = program.cancel_callback {
            vm.set_cancel_callback(Some(cb), program.cancel_userdata);
        }
        let gs = program.vm_globals_size;
        #[cfg(target_arch = "aarch64")]
        {
            vm.call_with_external_globals_asm(
                &program.linked,
                &program.vm_program,
                func_idx,
                globals,
                gs,
            );
        }
        #[cfg(not(target_arch = "aarch64"))]
        {
            vm.call_with_external_globals(
                &program.linked,
                &program.vm_program,
                func_idx,
                globals,
                gs,
            );
        }
        // Record the trap in the buffer's trailer for lyte_program_get_trap:
        // one atomic store, no lock, no allocation.
        let reason = match vm.trap {
            None if vm.cancelled => crate::cancel::TRAP_CANCELLED,
            None => crate::cancel::TRAP_NONE,
            Some(msg) => crate::cancel::trap_reason_for_message(msg).unwrap_or(u32::MAX),
        };
        let site = if reason == crate::cancel::TRAP_NONE {
            None
        } else {
            vm.trap_site
        };
        write_vm_trap(globals.add(vm_trap_trailer_offset(gs)), reason, site);
        result = reason == crate::cancel::TRAP_NONE;
    }

    #[cfg(all(not(feature = "llvm"), target_os = "ios"))]
    {
        // Calls on one program must not overlap (they share this backend),
        // so this is the only reference to it.
        let backend = &mut *program.backend.get();
        backend.set_cancel_callback(program.cancel_callback, program.cancel_userdata);
        // Clear any prior trap reason so read_trap_reason() reflects only
        // this invocation even if the caller reuses the globals buffer.
        *(globals.add(crate::cancel::TRAP_REASON_OFFSET as usize) as *mut u32) =
            crate::cancel::TRAP_NONE;
        backend.call_entry(ep.func_idx, globals);
        let reason = backend.trap_reason();
        // Mirror the structural trap reason into the globals header so
        // read_trap_reason() works uniformly across JIT/LLVM/VM/stack.
        *(globals.add(crate::cancel::TRAP_REASON_OFFSET as usize) as *mut u32) = reason;
        crate::cancel::write_trap_site(globals, backend.trap_site());
        // Any trap (cancelled / call-stack-overflow / assertion-failed)
        // surfaces as a failed call, matching the LLVM setjmp path.
        result = reason == crate::cancel::TRAP_NONE;
    }

    // Clear print callback.
    crate::vm::set_print_callback(None, ptr::null_mut());
    result
}

/// After lyte_entry_point_call returns false: why the last call on
/// `globals` stopped, as a message ("cancelled", "index out of bounds",
/// "require clause failed", ...), or NULL if it didn't trap. For a failed
/// bounds or `require` check (with dynamic checks), `*line` and `*column`
/// get the check's source location; otherwise they're set to 0. `line` and
/// `column` may be NULL. The message is a static string: don't free it.
/// Call it after the call returns and before calling the program on
/// `globals` again, not while a call on `globals` is running.
#[no_mangle]
pub unsafe extern "C" fn lyte_program_get_trap(
    ptr: *const LyteProgram,
    globals: *const u8,
    line: *mut u32,
    column: *mut u32,
) -> *const c_char {
    if !line.is_null() {
        *line = 0;
    }
    if !column.is_null() {
        *column = 0;
    }
    if ptr.is_null() {
        return ptr::null();
    }
    let program = &*ptr;
    let Some((reason, site)) = last_trap(program, globals) else {
        return ptr::null();
    };
    if let Some(crate::cancel::CheckSite { loc, .. }) = program_check_sites(program).get(site) {
        if !line.is_null() {
            *line = loc.line;
        }
        if !column.is_null() {
            *column = loc.col;
        }
    }
    let message: &'static [u8] = match reason {
        crate::cancel::TRAP_CANCELLED => b"cancelled\0",
        crate::cancel::TRAP_CALL_STACK_OVERFLOW => b"call stack overflow\0",
        crate::cancel::TRAP_ASSERTION_FAILED => b"assertion failed\0",
        crate::cancel::TRAP_INDEX_OUT_OF_BOUNDS => b"index out of bounds\0",
        crate::cancel::TRAP_REQUIRE_FAILED => b"require clause failed\0",
        crate::cancel::TRAP_DIVISION_BY_ZERO => b"division by zero\0",
        crate::cancel::TRAP_NONE => return ptr::null(),
        _ => b"unknown trap\0",
    };
    message.as_ptr() as *const c_char
}

/// The trap reason and check site of the last call on `globals`. The
/// native backends and the stack VM keep them in the globals header; the
/// register VM keeps them in a trailer after its globals.
unsafe fn last_trap(program: &LyteProgram, globals: *const u8) -> Option<(u32, Option<u32>)> {
    #[cfg(all(not(feature = "llvm"), not(target_os = "ios")))]
    {
        if globals.is_null() {
            return None;
        }
        Some(read_vm_trap(
            globals.add(vm_trap_trailer_offset(program.vm_globals_size)),
        ))
    }
    #[cfg(any(feature = "llvm", target_os = "ios"))]
    {
        let _ = program;
        if globals.is_null() {
            return None;
        }
        Some((
            crate::cancel::read_trap_reason(globals),
            crate::cancel::read_trap_site(globals),
        ))
    }
}

/// The program's runtime check locations, which a trap site indexes.
fn program_check_sites(program: &LyteProgram) -> &crate::cancel::CheckSites {
    #[cfg(feature = "llvm")]
    {
        &program.inner.check_sites
    }
    #[cfg(all(not(feature = "llvm"), not(target_os = "ios")))]
    {
        &program.vm_program.check_sites
    }
    #[cfg(all(not(feature = "llvm"), target_os = "ios"))]
    {
        &program.check_sites
    }
}

/// Bind an external buffer to a global slice variable.
/// Writes the data pointer and length into the globals buffer at the given offset.
#[no_mangle]
pub unsafe extern "C" fn lyte_globals_bind_slice(
    globals: *mut u8,
    offset: usize,
    data: *const u8,
    len: i32,
) {
    if globals.is_null() {
        return;
    }
    // Slice layout: data_ptr (i64, 8 bytes) at offset, len (i32, 4 bytes) at offset+8
    ptr::write_unaligned(globals.add(offset) as *mut usize, data as usize);
    ptr::write_unaligned(globals.add(offset + 8) as *mut i32, len);
}

/// Allocate a zeroed globals buffer of the correct size.
/// Caller must free with lyte_globals_free().
#[no_mangle]
pub unsafe extern "C" fn lyte_globals_alloc(ptr: *const LyteProgram) -> *mut u8 {
    if ptr.is_null() {
        return ptr::null_mut();
    }
    let size = (*ptr).globals_size;
    if size == 0 {
        return ptr::null_mut();
    }
    let layout = std::alloc::Layout::from_size_align(size, 16).unwrap();
    // Zeroed, so on the register VM the trap trailer reads as no trap.
    let mem = std::alloc::alloc_zeroed(layout);
    // Initialize the cancel counter in the header. The register VM has no
    // header: its globals start at offset 0, so leave them zeroed.
    #[cfg(any(feature = "llvm", target_os = "ios"))]
    if !mem.is_null() {
        *(mem as *mut i32) = crate::cancel::CANCEL_CHECK_INTERVAL;
    }
    mem
}

/// Free a globals buffer allocated by lyte_globals_alloc.
#[no_mangle]
pub unsafe extern "C" fn lyte_globals_free(globals: *mut u8, size: usize) {
    if !globals.is_null() && size > 0 {
        let layout = std::alloc::Layout::from_size_align(size, 16).unwrap();
        std::alloc::dealloc(globals, layout);
    }
}

/// Set a cancel callback for this program.
/// The callback is called periodically at backward jumps.
/// If it returns true, execution is cancelled.
#[no_mangle]
pub unsafe extern "C" fn lyte_program_set_cancel_callback(
    ptr: *mut LyteProgram,
    callback: Option<unsafe extern "C" fn(*mut u8) -> bool>,
    user_data: *mut u8,
) {
    if ptr.is_null() {
        return;
    }
    (*ptr).cancel_callback = callback;
    (*ptr).cancel_userdata = user_data;
}

/// Set a print callback for this program.
/// When set, all print/println/putc output from lyte scripts is routed
/// through this callback instead of stdout. Pass NULL to restore default behavior.
#[no_mangle]
pub unsafe extern "C" fn lyte_program_set_print_callback(
    ptr: *mut LyteProgram,
    callback: Option<PrintCallbackFn>,
    user_data: *mut u8,
) {
    if ptr.is_null() {
        return;
    }
    (*ptr).print_callback = callback;
    (*ptr).print_userdata = user_data;
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Compile `source` through the C API and return the error message.
    unsafe fn compile_error(source: &str) -> String {
        let c = lyte_compiler_new(ptr::null(), 0);
        let src = CString::new(source).unwrap();
        let fname = CString::new("test.lyte").unwrap();
        assert!(lyte_compiler_add_source(c, src.as_ptr(), fname.as_ptr()));
        let prog = lyte_compiler_compile(c);
        assert!(prog.is_null(), "expected compilation to fail");
        let err = lyte_compiler_get_error(c);
        assert!(!err.is_null());
        let msg = CStr::from_ptr(err).to_str().unwrap().to_string();
        lyte_compiler_free(c);
        msg
    }

    #[test]
    fn set_init_entry_starts_the_rest_from_what_init_leaves() {
        unsafe {
            let check = |init_entry: bool| {
                let names = [CString::new("init").unwrap(), CString::new("process").unwrap()];
                let entries = [names[0].as_ptr(), names[1].as_ptr()];
                let c = lyte_compiler_new(entries.as_ptr(), 2);
                let init = CString::new("init").unwrap();
                assert!(!lyte_compiler_set_init_entry(ptr::null_mut(), init.as_ptr()));
                assert!(!lyte_compiler_set_init_entry(c, ptr::null()));
                let frames = CString::new("frames").unwrap();
                assert!(lyte_compiler_add_host_global(c, frames.as_ptr()));
                if init_entry {
                    assert!(lyte_compiler_set_init_entry(c, init.as_ptr()));
                }
                let src = CString::new(
                    "var frames: i32\nvar skip: i32\nvar n: i32\n\
                     init { skip = 1 }\nprocess { n = frames % skip }\n",
                )
                .unwrap();
                let fname = CString::new("test.lyte").unwrap();
                assert!(lyte_compiler_add_source(c, src.as_ptr(), fname.as_ptr()));
                let ok = lyte_compiler_check(c);
                lyte_compiler_free(c);
                ok
            };
            // `skip` is zero until init runs: without the contract,
            // process might run first.
            assert!(!check(false));
            assert!(check(true));
        }
    }

    /// With dynamic checks, a failed check stops the call, and
    /// lyte_program_get_trap reports why and where.
    #[test]
    fn get_trap_reports_a_failed_check_and_its_location() {
        unsafe {
            let main = CString::new("main").unwrap();
            let entries = [main.as_ptr()];
            let c = lyte_compiler_new(entries.as_ptr(), 1);
            assert!(lyte_compiler_set_dynamic_checks(c, true));
            let src = CString::new(
                "get(s: [i32], i: i32) -> i32 { s[i] }\nmain {\n    var a: [i32; 2]\n    n = get(a, 2)\n}\nvar n: i32\n",
            )
            .unwrap();
            let fname = CString::new("trap.lyte").unwrap();
            assert!(lyte_compiler_add_source(c, src.as_ptr(), fname.as_ptr()));
            let prog = lyte_compiler_compile(c);
            assert!(!prog.is_null());
            let globals = lyte_globals_alloc(prog);
            assert!(!globals.is_null());

            let (mut line, mut column) = (9, 9);
            assert!(lyte_program_get_trap(prog, globals, &mut line, &mut column).is_null());
            assert!(!lyte_entry_point_call(prog, 0, globals));
            let msg = lyte_program_get_trap(prog, globals, &mut line, &mut column);
            assert!(!msg.is_null());
            assert_eq!(CStr::from_ptr(msg).to_str().unwrap(), "index out of bounds");
            assert_eq!((line, column), (1, 34));
            // NULL out-parameters are allowed.
            assert!(!lyte_program_get_trap(prog, globals, ptr::null_mut(), ptr::null_mut()).is_null());

            lyte_globals_free(globals, lyte_program_get_globals_size(prog));
            lyte_program_free(prog);
            lyte_compiler_free(c);
        }
    }

    /// The trap lyte_program_get_trap reports belongs to the globals
    /// buffer it's asked about: a call on another buffer neither hides it
    /// nor lends it to a buffer that never trapped.
    #[test]
    fn get_trap_is_per_globals_buffer() {
        unsafe {
            let main = CString::new("main").unwrap();
            let entries = [main.as_ptr()];
            let c = lyte_compiler_new(entries.as_ptr(), 1);
            assert!(lyte_compiler_set_dynamic_checks(c, true));
            // Indexes out of bounds unless `i` is set below 2.
            let src = CString::new(
                "get(s: [i32], i: i32) -> i32 { s[i] }\nmain {\n    var a: [i32; 2]\n    n = get(a, i)\n}\nvar i: i32\nvar n: i32\n",
            )
            .unwrap();
            let fname = CString::new("trap.lyte").unwrap();
            assert!(lyte_compiler_add_source(c, src.as_ptr(), fname.as_ptr()));
            let prog = lyte_compiler_compile(c);
            assert!(!prog.is_null());
            let i_index = (0..lyte_program_get_globals_count(prog))
                .find(|&k| CStr::from_ptr(lyte_program_get_global_name(prog, k)).to_bytes() == b"i")
                .unwrap();
            let i_offset = lyte_program_get_global_offset(prog, i_index);
            let a = lyte_globals_alloc(prog);
            let b = lyte_globals_alloc(prog);
            let never_called = lyte_globals_alloc(prog);
            assert!(!a.is_null() && !b.is_null() && !never_called.is_null());
            *(a.add(i_offset) as *mut i32) = 2;
            *(b.add(i_offset) as *mut i32) = 0;

            let trap = |g: *const u8| {
                let msg = lyte_program_get_trap(prog, g, ptr::null_mut(), ptr::null_mut());
                (!msg.is_null()).then(|| CStr::from_ptr(msg).to_str().unwrap().to_owned())
            };
            assert!(!lyte_entry_point_call(prog, 0, a));
            assert!(lyte_entry_point_call(prog, 0, b));
            // a's trap survives a successful call on b.
            assert_eq!(trap(a).as_deref(), Some("index out of bounds"));
            let (mut line, mut column) = (0, 0);
            assert!(!lyte_program_get_trap(prog, a, &mut line, &mut column).is_null());
            assert_eq!((line, column), (1, 34));
            // Neither b nor a buffer never called reports a's trap.
            assert_eq!(trap(b), None);
            assert_eq!(trap(never_called), None);
            // A successful call on a clears its trap.
            *(a.add(i_offset) as *mut i32) = 1;
            assert!(lyte_entry_point_call(prog, 0, a));
            assert_eq!(trap(a), None);

            let size = lyte_program_get_globals_size(prog);
            lyte_globals_free(a, size);
            lyte_globals_free(b, size);
            lyte_globals_free(never_called, size);
            lyte_program_free(prog);
            lyte_compiler_free(c);
        }
    }

    /// Compile `source` with dynamic checks and a `main` entry point.
    unsafe fn compile_checked_main(source: &str) -> (*mut LyteCompiler, *mut LyteProgram) {
        let main = CString::new("main").unwrap();
        let entries = [main.as_ptr()];
        let c = lyte_compiler_new(entries.as_ptr(), 1);
        assert!(lyte_compiler_set_dynamic_checks(c, true));
        let src = CString::new(source).unwrap();
        let fname = CString::new("trap.lyte").unwrap();
        assert!(lyte_compiler_add_source(c, src.as_ptr(), fname.as_ptr()));
        let prog = lyte_compiler_compile(c);
        assert!(!prog.is_null());
        (c, prog)
    }

    unsafe fn trap_message(prog: *const LyteProgram, g: *const u8) -> Option<String> {
        let msg = lyte_program_get_trap(prog, g, ptr::null_mut(), ptr::null_mut());
        (!msg.is_null()).then(|| CStr::from_ptr(msg).to_str().unwrap().to_owned())
    }

    /// A buffer at the address of a freed one that trapped doesn't report
    /// that trap (#180), however it was allocated.
    #[test]
    fn get_trap_ignores_a_freed_buffer_at_the_same_address() {
        unsafe {
            let (c, prog) = compile_checked_main(
                "get(s: [i32], i: i32) -> i32 { s[i] }\nmain {\n    var a: [i32; 2]\n    n = get(a, 2)\n}\nvar n: i32\n",
            );
            let size = lyte_program_get_globals_size(prog);

            // Through lyte_globals_alloc.
            let a = lyte_globals_alloc(prog);
            assert!(!lyte_entry_point_call(prog, 0, a));
            assert_eq!(trap_message(prog, a).as_deref(), Some("index out of bounds"));
            lyte_globals_free(a, size);
            let b = lyte_globals_alloc(prog);
            assert_eq!(trap_message(prog, b), None, "b at {:p}, a was at {:p}", b, a);
            lyte_globals_free(b, size);

            // A host's own zeroed buffer, reused in place: exactly the same
            // address, as with Swift's old 1-byte buffer for no globals.
            let mut host = vec![0u8; size];
            assert!(!lyte_entry_point_call(prog, 0, host.as_mut_ptr()));
            assert_eq!(trap_message(prog, host.as_ptr()).as_deref(), Some("index out of bounds"));
            host.fill(0);
            assert_eq!(trap_message(prog, host.as_ptr()), None);

            lyte_program_free(prog);
            lyte_compiler_free(c);
        }
    }

    /// A program with no globals still gets a buffer from
    /// lyte_globals_alloc, and its traps are reported per buffer.
    #[test]
    fn get_trap_works_for_a_program_with_no_globals() {
        unsafe {
            let (c, prog) = compile_checked_main(
                "get(s: [i32], i: i32) -> i32 { s[i] }\nmain {\n    var a: [i32; 2]\n    let n = get(a, 2)\n}\n",
            );
            assert_eq!(lyte_program_get_globals_count(prog), 0);
            let size = lyte_program_get_globals_size(prog);
            assert!(size > 0);
            let a = lyte_globals_alloc(prog);
            let b = lyte_globals_alloc(prog);
            assert!(!a.is_null() && !b.is_null());
            assert_eq!(trap_message(prog, a), None);
            assert!(!lyte_entry_point_call(prog, 0, a));
            assert_eq!(trap_message(prog, a).as_deref(), Some("index out of bounds"));
            let (mut line, mut column) = (0, 0);
            assert!(!lyte_program_get_trap(prog, a, &mut line, &mut column).is_null());
            assert_eq!((line, column), (1, 34));
            assert_eq!(trap_message(prog, b), None);
            lyte_globals_free(a, size);
            lyte_globals_free(b, size);
            lyte_program_free(prog);
            lyte_compiler_free(c);
        }
    }

    /// The trap state lives in the globals buffer and nowhere else, so
    /// recording it on a call needs no lock or allocation (#179): a byte
    /// copy of a trapped buffer reports the same trap, and the program has
    /// no other place to keep one.
    #[test]
    fn trap_state_lives_only_in_the_globals_buffer() {
        unsafe {
            let (c, prog) = compile_checked_main(
                "get(s: [i32], i: i32) -> i32 { s[i] }\nmain {\n    var a: [i32; 2]\n    n = get(a, 2)\n}\nvar n: i32\n",
            );
            let size = lyte_program_get_globals_size(prog);
            let a = lyte_globals_alloc(prog);
            assert!(!lyte_entry_point_call(prog, 0, a));
            let copy = lyte_globals_alloc(prog);
            ptr::copy_nonoverlapping(a, copy, size);
            assert_eq!(trap_message(prog, copy).as_deref(), Some("index out of bounds"));
            let (mut line, mut column) = (0, 0);
            assert!(!lyte_program_get_trap(prog, copy, &mut line, &mut column).is_null());
            assert_eq!((line, column), (1, 34));
            lyte_globals_free(a, size);
            lyte_globals_free(copy, size);
            lyte_program_free(prog);
            lyte_compiler_free(c);
        }
    }

    /// On the register VM, another thread can read a buffer's trap while
    /// calls on it run, and sees a whole trap from one call: never one
    /// call's reason with another's site. The LLVM and stack-VM builds keep
    /// the trap in plain (non-atomic) header slots that the call clears and
    /// rewrites, so there a trap must be read on the calling thread or after
    /// the call returns, and this test doesn't apply.
    #[cfg(all(not(feature = "llvm"), not(target_os = "ios")))]
    #[test]
    fn get_trap_on_another_thread_sees_whole_traps() {
        unsafe {
            let (c, prog) = compile_checked_main(
                "get(s: [i32], i: i32) -> i32 { s[i] }\nmain {\n    var a: [i32; 2]\n    n = get(a, i)\n}\nvar i: i32\nvar n: i32\n",
            );
            let i_index = (0..lyte_program_get_globals_count(prog))
                .find(|&k| CStr::from_ptr(lyte_program_get_global_name(prog, k)).to_bytes() == b"i")
                .unwrap();
            let i_offset = lyte_program_get_global_offset(prog, i_index);
            let g = lyte_globals_alloc(prog);
            let done = std::sync::atomic::AtomicBool::new(false);
            let (prog_addr, g_addr) = (prog as usize, g as usize);
            std::thread::scope(|scope| {
                let reader = scope.spawn(|| {
                    let mut seen = 0;
                    while !done.load(std::sync::atomic::Ordering::Relaxed) {
                        let (mut line, mut column) = (0, 0);
                        let msg = lyte_program_get_trap(
                            prog_addr as *const LyteProgram,
                            g_addr as *const u8,
                            &mut line,
                            &mut column,
                        );
                        if msg.is_null() {
                            assert_eq!((line, column), (0, 0));
                        } else {
                            assert_eq!(CStr::from_ptr(msg).to_bytes(), b"index out of bounds");
                            assert_eq!((line, column), (1, 34));
                            seen += 1;
                        }
                    }
                    seen
                });
                for k in 0..2000 {
                    let trap = k % 2 == 0;
                    // `i` is only read by the call, on this thread.
                    ptr::write_volatile(g.add(i_offset) as *mut i32, if trap { 2 } else { 0 });
                    assert_eq!(lyte_entry_point_call(prog, 0, g), !trap);
                }
                done.store(true, std::sync::atomic::Ordering::Relaxed);
                reader.join().unwrap();
            });
            lyte_globals_free(g, lyte_program_get_globals_size(prog));
            lyte_program_free(prog);
            lyte_compiler_free(c);
        }
    }

    /// lyte_globals_alloc's buffer is zeroed where the program's globals
    /// are: on the register VM they start at offset 0, where the other
    /// backends keep the cancel counter.
    #[test]
    fn globals_alloc_leaves_the_programs_globals_zeroed() {
        unsafe {
            let (c, prog) = compile_checked_main("var n: i32\nvar m: i32\nmain { m = n }\n");
            let g = lyte_globals_alloc(prog);
            for k in 0..lyte_program_get_globals_count(prog) {
                let offset = lyte_program_get_global_offset(prog, k);
                let size = lyte_program_get_global_size(prog, k);
                let bytes = std::slice::from_raw_parts(g.add(offset), size);
                assert!(bytes.iter().all(|&b| b == 0), "global {} is {:?}", k, bytes);
            }
            lyte_globals_free(g, lyte_program_get_globals_size(prog));
            lyte_program_free(prog);
            lyte_compiler_free(c);
        }
    }

    #[test]
    fn set_dynamic_checks_is_stored_and_rejects_null() {
        unsafe {
            assert!(!lyte_compiler_set_dynamic_checks(ptr::null_mut(), true));
            let c = lyte_compiler_new(ptr::null(), 0);
            assert!(!(*c).compiler.dynamic_checks);
            assert!(lyte_compiler_set_dynamic_checks(c, true));
            assert!((*c).compiler.dynamic_checks);
            assert!(lyte_compiler_set_dynamic_checks(c, false));
            assert!(!(*c).compiler.dynamic_checks);
            lyte_compiler_free(c);
        }
    }

    #[test]
    fn add_host_global_accepts_names_and_rejects_null() {
        unsafe {
            let c = lyte_compiler_new(ptr::null(), 0);
            let name = CString::new("frames").unwrap();
            assert!(!lyte_compiler_add_host_global(ptr::null_mut(), name.as_ptr()));
            assert!(!lyte_compiler_add_host_global(c, ptr::null()));
            assert!(lyte_compiler_add_host_global(c, name.as_ptr()));
            // Naming globals doesn't change what compiles.
            let src = CString::new("var frames: i32\nvar x: i32\nmain { x = frames }\n").unwrap();
            let fname = CString::new("test.lyte").unwrap();
            assert!(lyte_compiler_add_source(c, src.as_ptr(), fname.as_ptr()));
            let prog = lyte_compiler_compile(c);
            assert!(!prog.is_null());
            lyte_program_free(prog);
            lyte_compiler_free(c);
        }
    }

    #[test]
    fn post_monomorph_type_too_large_error_has_location() {
        // The oversized type only exists once N is instantiated, inside the
        // body (the signature mentions no large type), so it's reported by
        // specialize() rather than check().
        let msg = unsafe {
            compile_error(
                "fn grow<N>(x: [f32; N]) -> i32 {\n\
                 \x20   var r: [[f32; N]; 1000000]\n\
                 \x20   0\n\
                 }\n\
                 main {\n\
                 \x20   var a: [f32; 1000]\n\
                 \x20   let b = grow(a)\n\
                 }\n",
            )
        };
        assert!(
            msg.contains("test.lyte:2:") && msg.contains("[[f32; 1000]; 1000000] is too large"),
            "unexpected error: {}",
            msg
        );
    }
}
