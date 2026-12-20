/// Globals buffer header layout for cancel/longjmp/trap infrastructure.
/// Shared between JIT, LLVM, VM, and FFI backends.
///
///   offset 0:  cancel_counter (i32) — decremented at backward jumps
///   offset 4:  call_depth (i32) — tracks current recursion depth for
///              stack-overflow detection in generated code
///   offset 8:  cancel_callback fn ptr — called when counter hits 0
///   offset 16: cancel_userdata ptr — passed to callback
///   offset 24: trap_reason (u32) — set by trap helpers before longjmp,
///              read by the host after setjmp returns non-zero
///   offset 28: trap_site (u32) — for a failed bounds or `require` check,
///              1 + the check's index in the program's `CheckSites`;
///              0 for any other trap
///   offset 32: jmp_buf — longjmp target for cancellation / traps
///
/// User globals start at `CANCEL_FLAG_RESERVED`.
/// The jmp_buf starts at offset 32 for 16-byte alignment (required on Linux x86_64
/// where setjmp may save SSE registers with aligned stores).

// Opaque jmp_buf: 512 bytes (64 * u64), 16-byte aligned.
// Must be at least as large as the platform's jmp_buf.
struct JmpBuf([u64; 64]);

pub const CANCEL_COUNTER_OFFSET: i32 = 0;
pub const CALL_DEPTH_OFFSET: i32 = 4;
pub const CANCEL_CALLBACK_OFFSET: usize = 8;
pub const CANCEL_USERDATA_OFFSET: usize = 16;
pub const TRAP_REASON_OFFSET: i32 = 24;
pub const TRAP_SITE_OFFSET: i32 = 28;
pub const JMPBUF_OFFSET: usize = 32;
pub const CANCEL_FLAG_RESERVED: i32 = (JMPBUF_OFFSET + std::mem::size_of::<JmpBuf>()) as i32;

/// How many backward jumps between cancel callback invocations.
pub const CANCEL_CHECK_INTERVAL: i32 = 1024;

/// Maximum recursion depth for JIT/LLVM backends before a
/// "call stack overflow" trap fires. The counter is decremented in
/// each function prologue and incremented in each epilogue so it
/// reflects the CURRENT depth (not total call count).
pub const MAX_CALL_DEPTH: i32 = 4096;

/// Frame bytes that cost one extra unit of the call-depth budget.
pub const CALL_DEPTH_UNIT_BYTES: usize = 1024;

/// How much of the `MAX_CALL_DEPTH` budget a call to a function with an
/// estimated `frame_bytes` frame takes: 1, plus 1 per KB of frame. Small
/// frames cost 1, so ordinary recursion traps at the same depth as before.
/// Large frames cost more, so recursion through them traps with "call stack
/// overflow" before it overruns the native stack: the budget bounds frames
/// counted this way to about `MAX_CALL_DEPTH` KB (4 MB).
pub fn call_depth_cost(frame_bytes: usize) -> i32 {
    let units = frame_bytes / CALL_DEPTH_UNIT_BYTES;
    // Frames are capped at MAX_LOCALS_BYTES (1024 units) at compile time;
    // the clamp just keeps the i32 conversion safe.
    1 + units.min(MAX_CALL_DEPTH as usize) as i32
}

/// Trap reason codes written to the globals TRAP_REASON_OFFSET slot
/// before the helper longjmps back to the host entry point.
/// Must stay in sync with the VM and stack backends.
pub const TRAP_NONE: u32 = 0;
pub const TRAP_CANCELLED: u32 = 1;
pub const TRAP_CALL_STACK_OVERFLOW: u32 = 2;
pub const TRAP_ASSERTION_FAILED: u32 = 3;
/// A runtime bounds check failed (only emitted with `Compiler::dynamic_checks`).
pub const TRAP_INDEX_OUT_OF_BOUNDS: u32 = 4;
/// A `require` clause checked on entry to a function was false (only with
/// `Compiler::dynamic_checks`).
pub const TRAP_REQUIRE_FAILED: u32 = 5;
/// An integer divisor checked at runtime was zero (dynamic checks, or the
/// register VM's checked mode).
pub const TRAP_DIVISION_BY_ZERO: u32 = 6;

/// Cancel callback type: returns true to cancel execution.
pub type CancelCallback = unsafe extern "C" fn(user_data: *mut u8) -> bool;

/// Write a cancel callback and user_data into a globals buffer.
/// Also initializes the cancel counter, call depth, and trap reason.
/// Call this before executing JIT code.
pub unsafe fn set_cancel_callback(
    globals: *mut u8,
    callback: Option<CancelCallback>,
    user_data: *mut u8,
) {
    // Set counter
    *(globals.add(CANCEL_COUNTER_OFFSET as usize) as *mut i32) = CANCEL_CHECK_INTERVAL;
    // Call depth starts at MAX_CALL_DEPTH and decrements in each prologue.
    // The first function call brings it to MAX_CALL_DEPTH - 1, and the
    // check is "if new_value < 0 → trap", so we get exactly MAX_CALL_DEPTH
    // nested calls before the trap fires.
    *(globals.add(CALL_DEPTH_OFFSET as usize) as *mut i32) = MAX_CALL_DEPTH;
    // No trap yet.
    *(globals.add(TRAP_REASON_OFFSET as usize) as *mut u32) = TRAP_NONE;
    *(globals.add(TRAP_SITE_OFFSET as usize) as *mut u32) = 0;
    // Set callback (null if None)
    let cb_ptr: usize = match callback {
        Some(f) => f as usize,
        None => 0,
    };
    *(globals.add(CANCEL_CALLBACK_OFFSET) as *mut usize) = cb_ptr;
    *(globals.add(CANCEL_USERDATA_OFFSET) as *mut usize) = user_data as usize;
}

/// Call the natively compiled (JIT or LLVM) entry point at `code` with
/// `globals`, a null closure pointer, and zero in every other argument
/// register. The CLI doesn't supply an entry point's parameters, so they
/// read as 0, as they do on the VMs, whose registers and locals start at 0,
/// rather than as whatever the registers held. (Six integer and eight float
/// registers: all of them on arm64 and x86-64.)
pub unsafe fn call_entry_zeroed(code: *const u8, globals: *mut u8) {
    type Entry = unsafe extern "C" fn(
        *mut u8,
        *mut u8,
        u64,
        u64,
        u64,
        u64,
        u64,
        u64,
        f64,
        f64,
        f64,
        f64,
        f64,
        f64,
        f64,
        f64,
    );
    let entry: Entry = std::mem::transmute(code);
    entry(
        globals,
        std::ptr::null_mut(),
        0,
        0,
        0,
        0,
        0,
        0,
        0.0,
        0.0,
        0.0,
        0.0,
        0.0,
        0.0,
        0.0,
        0.0,
    );
}

/// Read which check failed, for a bounds or `require` trap: its index in
/// the program's `CheckSites`. `None` for any other trap, or none.
pub unsafe fn read_trap_site(globals: *const u8) -> Option<u32> {
    match *(globals.add(TRAP_SITE_OFFSET as usize) as *const u32) {
        0 => None,
        n => Some(n - 1),
    }
}

/// Record in the globals header which check failed (see `read_trap_site`).
pub unsafe fn write_trap_site(globals: *mut u8, site: Option<u32>) {
    *(globals.add(TRAP_SITE_OFFSET as usize) as *mut u32) = site.map_or(0, |s| s + 1);
}

/// A runtime check (a bounds or `require` check, with dynamic checks or
/// checked mode): where it is, and whether the safety checker proved it
/// can't fail. A proven check is only compiled with `--verify-proofs` (or in
/// checked mode, which doesn't record proofs), and if it fails, the checker
/// proved something false.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct CheckSite {
    pub loc: crate::Loc,
    pub proven: bool,
}

/// The runtime checks of a program. A check refers to its entry by index,
/// its site, which is what a failed check reports.
#[derive(Clone, Debug, Default)]
pub struct CheckSites(pub Vec<CheckSite>);

impl CheckSites {
    /// Add a check and return its site.
    pub fn add(&mut self, site: CheckSite) -> u32 {
        self.0.push(site);
        (self.0.len() - 1) as u32
    }

    pub fn get(&self, site: Option<u32>) -> Option<CheckSite> {
        site.and_then(|s| self.0.get(s as usize).copied())
    }
}

/// The trap reason code for a register-VM trap message (`VM::trap`), so a
/// host reads the same codes from every backend. A message with no code of
/// its own maps to `None`.
pub fn trap_reason_for_message(message: &str) -> Option<u32> {
    match message {
        "cancelled" => Some(TRAP_CANCELLED),
        "call stack overflow" | "stack overflow" => Some(TRAP_CALL_STACK_OVERFLOW),
        "assertion failed" => Some(TRAP_ASSERTION_FAILED),
        "index out of bounds" => Some(TRAP_INDEX_OUT_OF_BOUNDS),
        "require clause failed" => Some(TRAP_REQUIRE_FAILED),
        "division by zero" => Some(TRAP_DIVISION_BY_ZERO),
        _ => None,
    }
}

/// The text for a trap: its message, then where it happened, if known
/// ("index out of bounds at file.lyte:3:5"), and for a check the safety
/// checker proved can't fail, that it did.
pub fn trap_text(message: &str, site: Option<CheckSite>) -> String {
    match site {
        Some(CheckSite { loc, proven }) => format!(
            "{} at {}:{}:{}{}",
            message,
            loc.file,
            loc.line,
            loc.col,
            if proven {
                ", which the safety checker proved can't happen"
            } else {
                ""
            }
        ),
        None => message.to_string(),
    }
}

/// Read the trap reason set by JIT/LLVM trap helpers.
/// Returns TRAP_NONE if no trap fired.
pub unsafe fn read_trap_reason(globals: *const u8) -> u32 {
    *(globals.add(TRAP_REASON_OFFSET as usize) as *const u32)
}

/// Decode a trap reason code into a static string, matching the labels
/// the VM/stack backends use so the CLI can report identically.
pub fn trap_reason_message(reason: u32) -> Option<&'static str> {
    match reason {
        TRAP_NONE => None,
        TRAP_CANCELLED => Some("cancelled"),
        TRAP_CALL_STACK_OVERFLOW => Some("call stack overflow"),
        TRAP_ASSERTION_FAILED => Some("assertion failed"),
        TRAP_INDEX_OUT_OF_BOUNDS => Some("index out of bounds"),
        TRAP_REQUIRE_FAILED => Some("require clause failed"),
        TRAP_DIVISION_BY_ZERO => Some("division by zero"),
        _ => Some("unknown trap"),
    }
}

/// Panics if our JmpBuf is smaller than the platform's actual jmp_buf.
/// The size is measured at build time by build.rs compiling a C snippet.
pub fn assert_jmpbuf_size() {
    if let Some(size) = option_env!("PLATFORM_JMPBUF_SIZE") {
        let platform_size: usize = size.parse().unwrap();
        assert!(
            std::mem::size_of::<JmpBuf>() >= platform_size,
            "JmpBuf ({} bytes) is too small for this platform's jmp_buf ({} bytes)",
            std::mem::size_of::<JmpBuf>(),
            platform_size,
        );
    }
}
