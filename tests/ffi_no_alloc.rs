// lyte_entry_point_call runs on the host's real-time audio thread, so in
// steady state it must not touch the heap (#194). This is its own test
// binary so its counting allocator sees only this test.

use lyte::ffi::*;
use std::alloc::{GlobalAlloc, Layout, System};
use std::cell::Cell;
use std::ffi::{CStr, CString};

struct CountingAlloc;

thread_local! {
    // Allocations made on this thread while COUNTING is set.
    static COUNTING: Cell<bool> = const { Cell::new(false) };
    static ALLOCS: Cell<usize> = const { Cell::new(0) };
}

fn note_alloc() {
    // try_with: the thread-locals may be gone during thread teardown.
    let _ = COUNTING.try_with(|c| {
        if c.get() {
            let _ = ALLOCS.try_with(|a| a.set(a.get() + 1));
        }
    });
}

unsafe impl GlobalAlloc for CountingAlloc {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        note_alloc();
        System.alloc(layout)
    }
    unsafe fn alloc_zeroed(&self, layout: Layout) -> *mut u8 {
        note_alloc();
        System.alloc_zeroed(layout)
    }
    unsafe fn realloc(&self, ptr: *mut u8, layout: Layout, new_size: usize) -> *mut u8 {
        note_alloc();
        System.realloc(ptr, layout, new_size)
    }
    unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
        System.dealloc(ptr, layout)
    }
}

#[global_allocator]
static GLOBAL: CountingAlloc = CountingAlloc;

/// Heap allocations made by `f` on this thread.
fn allocations_in(f: impl FnOnce()) -> usize {
    ALLOCS.with(|a| a.set(0));
    COUNTING.with(|c| c.set(true));
    f();
    COUNTING.with(|c| c.set(false));
    ALLOCS.with(|a| a.get())
}

#[test]
fn entry_point_call_does_not_allocate() {
    unsafe {
        let process = CString::new("process").unwrap();
        let entries = [process.as_ptr()];
        let c = lyte_compiler_new(entries.as_ptr(), 1);
        // Nested calls, so the call stack is used.
        let src = CString::new(
            "var n: i32\n\
             inc(x: i32) -> i32 { x + 1 }\n\
             twice(x: i32) -> i32 { inc(inc(x)) }\n\
             process { n = twice(n) }\n",
        )
        .unwrap();
        let fname = CString::new("no_alloc.lyte").unwrap();
        assert!(lyte_compiler_add_source(c, src.as_ptr(), fname.as_ptr()));
        let prog = lyte_compiler_compile(c);
        assert!(!prog.is_null());
        let globals = lyte_globals_alloc(prog);
        assert!(!globals.is_null());

        // Warm up: anything allocated once (thread-locals, lazy state) is
        // allowed before the steady state.
        assert!(lyte_entry_point_call(prog, 0, globals));

        let mut ok = true;
        let allocs = allocations_in(|| {
            for _ in 0..100 {
                ok &= lyte_entry_point_call(prog, 0, globals);
            }
        });
        assert!(ok);
        assert_eq!(allocs, 0, "lyte_entry_point_call allocated");
        // 101 calls, each adding 2.
        let n = (0..lyte_program_get_globals_count(prog))
            .find(|&k| CStr::from_ptr(lyte_program_get_global_name(prog, k)).to_bytes() == b"n")
            .unwrap();
        let n_offset = lyte_program_get_global_offset(prog, n);
        assert_eq!(*(globals.add(n_offset) as *const i32), 202);

        lyte_globals_free(globals, lyte_program_get_globals_size(prog));
        lyte_program_free(prog);
        lyte_compiler_free(c);
    }
}
