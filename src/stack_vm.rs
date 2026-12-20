//! Stack-based virtual machine interpreter for StackProgram bytecode.

use crate::stack_ir::{StackExternRet, StackOp, StackProgram};
use crate::vm::{print_output, println_output};

/// Size of the memory-backed locals buffer. Matches the C stack
/// interpreter's frame stack: room for a frame at the 1 MB declared-locals
/// cap (`crate::vm::MAX_LOCALS_BYTES`) plus its callees.
const LOCAL_MEMORY_BYTES: usize = 4 * 1024 * 1024;
const _: () = assert!(LOCAL_MEMORY_BYTES >= crate::vm::LOCALS_STACK_BYTES);

struct CallFrame {
    func_idx: u32,
    ip: usize,
    locals: Vec<u64>,
    local_memory_base: usize,
    operand_stack_base: usize,
}

pub struct StackVM {
    operand_stack: Vec<u64>,
    call_stack: Vec<CallFrame>,
    globals: Vec<u8>,
    /// Bump-allocated memory-backed locals. Allocated once at a fixed size
    /// and never resized: `LocalAddr` hands out raw pointers into it, which
    /// a reallocation would leave dangling.
    local_memory: Vec<u8>,
    /// Bytes of `local_memory` in use by live frames.
    local_memory_top: usize,
    closure_ptr: u64,

    /// Set to true if execution was cancelled via the callback.
    pub cancelled: bool,

    /// Set when execution stopped on a trap, such as "stack overflow".
    pub error: Option<&'static str>,

    /// Cancel callback, polled at backward jumps. Returns true to cancel.
    cancel_callback: Option<unsafe extern "C" fn(*mut u8) -> bool>,

    /// User data passed to the cancel callback.
    cancel_userdata: *mut u8,
}

impl StackVM {
    pub fn new() -> Self {
        Self {
            operand_stack: Vec::with_capacity(1024),
            call_stack: Vec::with_capacity(256),
            globals: Vec::new(),
            local_memory: vec![0; LOCAL_MEMORY_BYTES],
            local_memory_top: 0,
            closure_ptr: 0,
            cancelled: false,
            error: None,
            cancel_callback: None,
            cancel_userdata: std::ptr::null_mut(),
        }
    }

    pub fn globals(&self) -> &[u8] {
        &self.globals
    }

    pub fn globals_mut(&mut self) -> &mut Vec<u8> {
        &mut self.globals
    }

    /// Set a cancel callback that is polled periodically at backward jumps.
    /// If it returns true, `run` returns 0 with `cancelled` set.
    pub fn set_cancel_callback(
        &mut self,
        callback: Option<unsafe extern "C" fn(*mut u8) -> bool>,
        user_data: *mut u8,
    ) {
        self.cancel_callback = callback;
        self.cancel_userdata = user_data;
    }

    #[inline]
    fn poll_cancel(&mut self, counter: &mut i32) -> bool {
        *counter -= 1;
        if *counter > 0 {
            return false;
        }
        *counter = crate::cancel::CANCEL_CHECK_INTERVAL;
        if let Some(cb) = self.cancel_callback {
            if unsafe { cb(self.cancel_userdata) } {
                self.cancelled = true;
                return true;
            }
        }
        false
    }

    #[inline(always)]
    fn push(&mut self, val: u64) {
        self.operand_stack.push(val);
    }

    #[inline(always)]
    fn pop(&mut self) -> u64 {
        self.operand_stack.pop().expect("stack underflow")
    }

    #[inline(always)]
    fn peek(&self) -> u64 {
        *self.operand_stack.last().expect("stack underflow")
    }

    fn enter_function(
        &mut self,
        program: &StackProgram,
        func_idx: u32,
        args: &[u64],
    ) -> Option<(Vec<u64>, usize)> {
        let func = &program.functions[func_idx as usize];
        let alloc_count = (func.local_count as usize).max(3);
        let mut new_locals = vec![0u64; alloc_count];
        for (i, &arg) in args.iter().enumerate() {
            new_locals[i] = arg;
        }
        let lm_base = self.local_memory_top;
        let lm_top = lm_base + func.local_memory as usize;
        if lm_top > self.local_memory.len() {
            self.error = Some("stack overflow");
            return None;
        }
        // Frames reuse memory freed by returned callees, so zero it.
        self.local_memory[lm_base..lm_top].fill(0);
        self.local_memory_top = lm_top;
        Some((new_locals, lm_base))
    }

    pub fn run(&mut self, program: &StackProgram) -> i64 {
        self.globals.resize(program.globals_size, 0);
        self.cancelled = false;
        self.error = None;
        // A cancelled or trapped run returns mid-call and leaves its frames
        // behind; start clean so they can't be resumed.
        self.call_stack.clear();
        self.operand_stack.clear();
        self.local_memory_top = 0;

        // Nothing to run: no entry point was resolved at compile time, so
        // program.entry is a meaningless default.
        if !program.has_entry() {
            return 0;
        }

        let mut func_idx = program.entry;
        let Some((mut locals, mut lm_base)) = self.enter_function(program, func_idx, &[]) else {
            return 0;
        };
        let mut ip: usize = 0;
        let mut os_base = self.operand_stack.len();
        let mut cancel_counter: i32 = crate::cancel::CANCEL_CHECK_INTERVAL;

        loop {
            let func = &program.functions[func_idx as usize];
            if ip >= func.ops.len() {
                // Implicit return void at end of function.
                if let Some(frame) = self.call_stack.pop() {
                    self.local_memory_top = lm_base;
                    self.operand_stack.truncate(frame.operand_stack_base);
                    func_idx = frame.func_idx;
                    ip = frame.ip;
                    locals = frame.locals;
                    lm_base = frame.local_memory_base;
                    os_base = if let Some(f) = self.call_stack.last() {
                        f.operand_stack_base
                    } else {
                        0
                    };
                    continue;
                } else {
                    break;
                }
            }

            // Clone the op to avoid borrowing program across the match.
            let op = func.ops[ip].clone();
            ip += 1;

            match op {
                // === Constants ===
                StackOp::I64Const(v) => self.push(v as u64),
                StackOp::F32Const(v) => self.push(f32::to_bits(v) as u64),
                StackOp::F64Const(v) => self.push(f64::to_bits(v)),

                // === Local variables ===
                StackOp::LocalGet(n) => self.push(locals[n as usize]),
                StackOp::LocalSet(n) => {
                    locals[n as usize] = self.pop();
                }
                StackOp::LocalTee(n) => {
                    locals[n as usize] = self.peek();
                }
                StackOp::LocalAddr(slot) => {
                    // After the rebase pass, slot is shifted by local_count,
                    // so (slot - local_count) is the original memory slot index
                    // into the separate local_memory buffer.
                    let local_count = func.local_count as usize;
                    let mem_slot = (slot as usize).saturating_sub(local_count);
                    let addr = self.local_memory[lm_base + mem_slot * 8..].as_ptr() as u64;
                    self.push(addr);
                }

                // === Global variables ===
                StackOp::GlobalAddr(off) => {
                    let addr = self.globals[off as usize..].as_ptr() as u64;
                    self.push(addr);
                }

                // === Integer arithmetic ===
                // i32 ops: wrap to 32 bits and sign-extend.
                StackOp::IAdd => {
                    let b = self.pop() as i32;
                    let a = self.pop() as i32;
                    self.push(a.wrapping_add(b) as i64 as u64);
                }
                StackOp::ISub => {
                    let b = self.pop() as i32;
                    let a = self.pop() as i32;
                    self.push(a.wrapping_sub(b) as i64 as u64);
                }
                StackOp::IMul => {
                    let b = self.pop() as i32;
                    let a = self.pop() as i32;
                    self.push(a.wrapping_mul(b) as i64 as u64);
                }
                StackOp::IDiv => {
                    let b = self.pop() as i32;
                    let a = self.pop() as i32;
                    if b == 0 {
                        panic!("division by zero");
                    }
                    // i32::MIN / -1 wraps to i32::MIN.
                    self.push(a.wrapping_div(b) as i64 as u64);
                }
                StackOp::UDiv => {
                    let b = self.pop();
                    let a = self.pop();
                    if b == 0 {
                        panic!("division by zero");
                    }
                    self.push(a / b);
                }
                StackOp::IRem => {
                    let b = self.pop() as i64;
                    let a = self.pop() as i64;
                    if b == 0 {
                        panic!("division by zero");
                    }
                    self.push(a.wrapping_rem(b) as u64);
                }
                StackOp::IPow => {
                    let b = self.pop() as u32;
                    let a = self.pop() as i32;
                    self.push(a.wrapping_pow(b) as i64 as u64);
                }
                StackOp::INeg => {
                    let a = self.pop() as i32;
                    self.push(a.wrapping_neg() as i64 as u64);
                }
                StackOp::IAddImm(imm) => {
                    let a = self.pop() as i32;
                    self.push(a.wrapping_add(imm) as i64 as u64);
                }

                // 64-bit address arithmetic
                StackOp::PtrAdd => {
                    let b = self.pop();
                    let a = self.pop();
                    self.push(a.wrapping_add(b));
                }
                StackOp::PtrMul => {
                    let b = self.pop();
                    let a = self.pop();
                    self.push(a.wrapping_mul(b));
                }
                StackOp::PtrAddImm(imm) => {
                    let a = self.pop();
                    self.push(a.wrapping_add(imm as i64 as u64));
                }

                // (Float32 arithmetic is F-window only — routed through
                // the fused/unimplemented catchall below.)

                // === Float64 arithmetic ===
                StackOp::DAdd => {
                    let b = f64::from_bits(self.pop());
                    let a = f64::from_bits(self.pop());
                    self.push(f64::to_bits(a + b));
                }
                StackOp::DSub => {
                    let b = f64::from_bits(self.pop());
                    let a = f64::from_bits(self.pop());
                    self.push(f64::to_bits(a - b));
                }
                StackOp::DMul => {
                    let b = f64::from_bits(self.pop());
                    let a = f64::from_bits(self.pop());
                    self.push(f64::to_bits(a * b));
                }
                StackOp::DDiv => {
                    let b = f64::from_bits(self.pop());
                    let a = f64::from_bits(self.pop());
                    self.push(f64::to_bits(a / b));
                }
                StackOp::DPow => {
                    let b = f64::from_bits(self.pop());
                    let a = f64::from_bits(self.pop());
                    self.push(f64::to_bits(a.powf(b)));
                }
                StackOp::DNeg => {
                    let a = f64::from_bits(self.pop());
                    self.push(f64::to_bits(-a));
                }

                // === Comparisons ===
                StackOp::IEq => {
                    let b = self.pop();
                    let a = self.pop();
                    self.push(if a == b { 1 } else { 0 });
                }
                StackOp::INe => {
                    let b = self.pop();
                    let a = self.pop();
                    self.push(if a != b { 1 } else { 0 });
                }
                StackOp::ILt => {
                    let b = self.pop() as i64;
                    let a = self.pop() as i64;
                    self.push(if a < b { 1 } else { 0 });
                }
                StackOp::ILe => {
                    let b = self.pop() as i64;
                    let a = self.pop() as i64;
                    self.push(if a <= b { 1 } else { 0 });
                }
                StackOp::IGt => {
                    let b = self.pop() as i64;
                    let a = self.pop() as i64;
                    self.push(if a > b { 1 } else { 0 });
                }
                StackOp::IGe => {
                    let b = self.pop() as i64;
                    let a = self.pop() as i64;
                    self.push(if a >= b { 1 } else { 0 });
                }
                StackOp::ULt => {
                    let b = self.pop();
                    let a = self.pop();
                    self.push(if a < b { 1 } else { 0 });
                }
                StackOp::UGt => {
                    let b = self.pop();
                    let a = self.pop();
                    self.push(if a > b { 1 } else { 0 });
                }
                // (f32 comparisons are F-window only — fused catchall.)
                StackOp::DEq => {
                    let b = f64::from_bits(self.pop());
                    let a = f64::from_bits(self.pop());
                    self.push(if a == b { 1 } else { 0 });
                }
                StackOp::DLt => {
                    let b = f64::from_bits(self.pop());
                    let a = f64::from_bits(self.pop());
                    self.push(if a < b { 1 } else { 0 });
                }
                StackOp::DLe => {
                    let b = f64::from_bits(self.pop());
                    let a = f64::from_bits(self.pop());
                    self.push(if a <= b { 1 } else { 0 });
                }

                // === Bitwise ===
                StackOp::And => {
                    let b = self.pop();
                    let a = self.pop();
                    self.push(a & b);
                }
                StackOp::Or => {
                    let b = self.pop();
                    let a = self.pop();
                    self.push(a | b);
                }
                StackOp::Xor => {
                    let b = self.pop();
                    let a = self.pop();
                    self.push(a ^ b);
                }
                StackOp::Not => {
                    let a = self.pop();
                    self.push(!a);
                }
                StackOp::Shl => {
                    let b = self.pop() as u32;
                    let a = self.pop() as i64;
                    self.push((a << b) as u64);
                }
                StackOp::Shr => {
                    let b = self.pop() as u32;
                    let a = self.pop() as i64;
                    self.push((a >> b) as u64);
                }
                StackOp::UShr => {
                    let b = self.pop() as u32;
                    let a = self.pop();
                    self.push(a >> b);
                }

                // === Type conversions ===
                // (f32↔i32 conversions are F-window variants — catchall.)
                StackOp::I32ToF64 => {
                    let v = self.pop() as i32;
                    self.push(f64::to_bits(v as f64));
                }
                StackOp::F64ToI32 => {
                    let v = f64::from_bits(self.pop());
                    self.push(v as i32 as i64 as u64);
                }
                StackOp::F32ToF64 => {
                    let v = f32::from_bits(self.pop() as u32);
                    self.push(f64::to_bits(v as f64));
                }
                StackOp::F64ToF32 => {
                    let v = f64::from_bits(self.pop());
                    self.push(f32::to_bits(v as f32) as u64);
                }
                StackOp::I32ToI8 => {
                    let v = self.pop() as i32 as i8;
                    self.push(v as i64 as u64);
                }
                StackOp::I8ToI32 => {
                    let v = self.pop() as i8;
                    self.push(v as i32 as i64 as u64);
                }
                StackOp::I64ToU32 => {
                    let v = self.pop() as u32;
                    self.push(v as u64);
                }
                StackOp::I64ToI32 => {
                    let v = self.pop() as i32;
                    self.push(v as i64 as u64);
                }

                // === Memory loads ===
                StackOp::Load8 => {
                    let addr = self.pop() as *const i8;
                    let val = unsafe { *addr } as i64;
                    self.push(val as u64);
                }
                StackOp::Load32 => {
                    let addr = self.pop() as *const i32;
                    let val = unsafe { *addr } as i64;
                    self.push(val as u64);
                }
                StackOp::Load64 => {
                    let addr = self.pop() as *const u64;
                    let val = unsafe { *addr };
                    self.push(val);
                }
                StackOp::Load32Off(off) => {
                    let base = self.pop() as *const u8;
                    let addr = unsafe { base.offset(off as isize) } as *const i32;
                    let val = unsafe { *addr } as i64;
                    self.push(val as u64);
                }
                StackOp::Load64Off(off) => {
                    let base = self.pop() as *const u8;
                    let addr = unsafe { base.offset(off as isize) } as *const u64;
                    let val = unsafe { *addr };
                    self.push(val);
                }

                // === Memory stores ===
                StackOp::Store8 => {
                    let val = self.pop() as i8;
                    let addr = self.pop() as *mut i8;
                    unsafe { *addr = val };
                }
                StackOp::Store32 => {
                    let val = self.pop() as i32;
                    let addr = self.pop() as *mut i32;
                    unsafe { *addr = val };
                }
                StackOp::Store64 => {
                    let val = self.pop();
                    let addr = self.pop() as *mut u64;
                    unsafe { *addr = val };
                }
                StackOp::Store8Off(off) => {
                    let val = self.pop() as i8;
                    let base = self.pop() as *const u8;
                    let addr = unsafe { base.offset(off as isize) } as *mut i8;
                    unsafe { *addr = val };
                }
                StackOp::Store32Off(off) => {
                    let val = self.pop() as i32;
                    let base = self.pop() as *const u8;
                    let addr = unsafe { base.offset(off as isize) } as *mut i32;
                    unsafe { *addr = val };
                }
                StackOp::Store64Off(off) => {
                    let val = self.pop();
                    let base = self.pop() as *const u8;
                    let addr = unsafe { base.offset(off as isize) } as *mut u64;
                    unsafe { *addr = val };
                }

                // === Bulk memory ===
                StackOp::MemCopy(n) => {
                    let src = self.pop() as *const u8;
                    let dst = self.pop() as *mut u8;
                    unsafe { std::ptr::copy_nonoverlapping(src, dst, n as usize) };
                }
                StackOp::MemZero(n) => {
                    let dst = self.pop() as *mut u8;
                    unsafe { std::ptr::write_bytes(dst, 0, n as usize) };
                }
                StackOp::MemEq(n) => {
                    let b = self.pop() as *const u8;
                    let a = self.pop() as *const u8;
                    let eq = unsafe {
                        std::slice::from_raw_parts(a, n as usize)
                            == std::slice::from_raw_parts(b, n as usize)
                    };
                    self.push(if eq { 1 } else { 0 });
                }
                StackOp::MemNe(n) => {
                    let b = self.pop() as *const u8;
                    let a = self.pop() as *const u8;
                    let eq = unsafe {
                        std::slice::from_raw_parts(a, n as usize)
                            == std::slice::from_raw_parts(b, n as usize)
                    };
                    self.push(if eq { 0 } else { 1 });
                }

                // === Slice operations ===
                StackOp::SliceEq(elem_size) => {
                    let fat_b = self.pop() as *const u8;
                    let fat_a = self.pop() as *const u8;
                    unsafe {
                        let data_a = std::ptr::read_unaligned(fat_a as *const *const u8);
                        let len_a = std::ptr::read_unaligned(fat_a.add(8) as *const i32);
                        let data_b = std::ptr::read_unaligned(fat_b as *const *const u8);
                        let len_b = std::ptr::read_unaligned(fat_b.add(8) as *const i32);
                        if len_a != len_b {
                            self.push(0);
                        } else {
                            let total = len_a as usize * elem_size as usize;
                            let eq = std::slice::from_raw_parts(data_a, total)
                                == std::slice::from_raw_parts(data_b, total);
                            self.push(if eq { 1 } else { 0 });
                        }
                    }
                }
                StackOp::SliceNe(elem_size) => {
                    let fat_b = self.pop() as *const u8;
                    let fat_a = self.pop() as *const u8;
                    unsafe {
                        let data_a = std::ptr::read_unaligned(fat_a as *const *const u8);
                        let len_a = std::ptr::read_unaligned(fat_a.add(8) as *const i32);
                        let data_b = std::ptr::read_unaligned(fat_b as *const *const u8);
                        let len_b = std::ptr::read_unaligned(fat_b.add(8) as *const i32);
                        if len_a != len_b {
                            self.push(1);
                        } else {
                            let total = len_a as usize * elem_size as usize;
                            let eq = std::slice::from_raw_parts(data_a, total)
                                == std::slice::from_raw_parts(data_b, total);
                            self.push(if eq { 0 } else { 1 });
                        }
                    }
                }
                StackOp::SliceLoad32 => {
                    let index = self.pop() as i64;
                    let fat_ptr = self.pop() as *const u8;
                    unsafe {
                        let data_ptr = std::ptr::read_unaligned(fat_ptr as *const *const u8);
                        let addr = data_ptr.offset(index as isize * 4) as *const i32;
                        self.push((*addr) as i64 as u64);
                    }
                }
                StackOp::SliceStore32 => {
                    let val = self.pop() as i32;
                    let index = self.pop() as i64;
                    let fat_ptr = self.pop() as *const u8;
                    unsafe {
                        let data_ptr = std::ptr::read_unaligned(fat_ptr as *const *const u8);
                        let addr = data_ptr.offset(index as isize * 4) as *mut i32;
                        *addr = val;
                    }
                }
                StackOp::SliceLoad32F => {
                    let index = self.pop() as i64;
                    let fat_ptr = self.pop() as *const u8;
                    unsafe {
                        let data_ptr = std::ptr::read_unaligned(fat_ptr as *const *const u8);
                        let addr = data_ptr.offset(index as isize * 4) as *const f32;
                        self.push(f32::to_bits(*addr) as u64);
                    }
                }
                StackOp::SliceStore32F => {
                    let val = f32::from_bits(self.pop() as u32);
                    let index = self.pop() as i64;
                    let fat_ptr = self.pop() as *const u8;
                    unsafe {
                        let data_ptr = std::ptr::read_unaligned(fat_ptr as *const *const u8);
                        let addr = data_ptr.offset(index as isize * 4) as *mut f32;
                        *addr = val;
                    }
                }

                // === Control flow ===
                StackOp::Jump(off) => {
                    ip = (ip as i64 + off as i64) as usize;
                    if off < 0 && self.poll_cancel(&mut cancel_counter) {
                        return 0;
                    }
                }
                StackOp::JumpIfZero(off) => {
                    let cond = self.pop();
                    if cond == 0 {
                        ip = (ip as i64 + off as i64) as usize;
                        if off < 0 && self.poll_cancel(&mut cancel_counter) {
                            return 0;
                        }
                    }
                }
                StackOp::JumpIfNotZero(off) => {
                    let cond = self.pop();
                    if cond != 0 {
                        ip = (ip as i64 + off as i64) as usize;
                        if off < 0 && self.poll_cancel(&mut cancel_counter) {
                            return 0;
                        }
                    }
                }

                // === Function calls ===
                StackOp::Call { func, args, .. } => {
                    let n = args as usize;
                    let stack_len = self.operand_stack.len();
                    let arg_values: Vec<u64> = self.operand_stack[stack_len - n..].to_vec();
                    self.operand_stack.truncate(stack_len - n);

                    self.call_stack.push(CallFrame {
                        func_idx,
                        ip,
                        locals,
                        local_memory_base: lm_base,
                        operand_stack_base: os_base,
                    });

                    func_idx = func;
                    ip = 0;
                    os_base = self.operand_stack.len();
                    let Some((new_locals, new_lm_base)) =
                        self.enter_function(program, func_idx, &arg_values)
                    else {
                        return 0;
                    };
                    locals = new_locals;
                    lm_base = new_lm_base;
                }
                StackOp::CallExtern {
                    globals_offset,
                    args,
                    ret,
                } => {
                    let n = args as usize;
                    let stack_len = self.operand_stack.len();
                    let arg_values: Vec<u64> = self.operand_stack[stack_len - n..].to_vec();
                    self.operand_stack.truncate(stack_len - n);

                    let offset = globals_offset as usize;
                    let fn_ptr = unsafe {
                        std::ptr::read_unaligned(self.globals.as_ptr().add(offset) as *const usize)
                    };
                    let context = unsafe {
                        std::ptr::read_unaligned(
                            self.globals.as_ptr().add(offset + 8) as *const usize,
                        ) as *mut u8
                    };
                    if fn_ptr == 0 {
                        panic!(
                            "called unbound extern function (globals offset {})",
                            globals_offset
                        );
                    }

                    macro_rules! call_ret {
                        ($ret:ty) => {
                            match n {
                                0 => {
                                    let f: unsafe extern "C" fn(*mut u8) -> $ret =
                                        std::mem::transmute(fn_ptr);
                                    f(context)
                                }
                                1 => {
                                    let f: unsafe extern "C" fn(*mut u8, u64) -> $ret =
                                        std::mem::transmute(fn_ptr);
                                    f(context, arg_values[0])
                                }
                                2 => {
                                    let f: unsafe extern "C" fn(*mut u8, u64, u64) -> $ret =
                                        std::mem::transmute(fn_ptr);
                                    f(context, arg_values[0], arg_values[1])
                                }
                                3 => {
                                    let f: unsafe extern "C" fn(*mut u8, u64, u64, u64) -> $ret =
                                        std::mem::transmute(fn_ptr);
                                    f(context, arg_values[0], arg_values[1], arg_values[2])
                                }
                                4 => {
                                    let f: unsafe extern "C" fn(
                                        *mut u8,
                                        u64,
                                        u64,
                                        u64,
                                        u64,
                                    ) -> $ret = std::mem::transmute(fn_ptr);
                                    f(
                                        context,
                                        arg_values[0],
                                        arg_values[1],
                                        arg_values[2],
                                        arg_values[3],
                                    )
                                }
                                _ => panic!("extern function has too many parameters"),
                            }
                        };
                    }

                    macro_rules! call_void {
                        () => {
                            match n {
                                0 => {
                                    let f: unsafe extern "C" fn(*mut u8) =
                                        std::mem::transmute(fn_ptr);
                                    f(context);
                                }
                                1 => {
                                    let f: unsafe extern "C" fn(*mut u8, u64) =
                                        std::mem::transmute(fn_ptr);
                                    f(context, arg_values[0]);
                                }
                                2 => {
                                    let f: unsafe extern "C" fn(*mut u8, u64, u64) =
                                        std::mem::transmute(fn_ptr);
                                    f(context, arg_values[0], arg_values[1]);
                                }
                                3 => {
                                    let f: unsafe extern "C" fn(*mut u8, u64, u64, u64) =
                                        std::mem::transmute(fn_ptr);
                                    f(context, arg_values[0], arg_values[1], arg_values[2]);
                                }
                                4 => {
                                    let f: unsafe extern "C" fn(*mut u8, u64, u64, u64, u64) =
                                        std::mem::transmute(fn_ptr);
                                    f(
                                        context,
                                        arg_values[0],
                                        arg_values[1],
                                        arg_values[2],
                                        arg_values[3],
                                    );
                                }
                                _ => panic!("extern function has too many parameters"),
                            }
                        };
                    }

                    let result = unsafe {
                        match ret {
                            StackExternRet::Void => {
                                call_void!();
                                0
                            }
                            StackExternRet::Bool => call_ret!(bool) as u64,
                            StackExternRet::I32 => call_ret!(i32) as i64 as u64,
                            StackExternRet::F32 => call_ret!(f32).to_bits() as u64,
                            StackExternRet::F64 => call_ret!(f64).to_bits(),
                            StackExternRet::Ptr => call_ret!(*mut u8) as u64,
                        }
                    };
                    self.push(result);
                }
                StackOp::CallIndirect { args } => {
                    let target = self.pop() as u32;
                    let n = args as usize;
                    let stack_len = self.operand_stack.len();
                    let arg_values: Vec<u64> = self.operand_stack[stack_len - n..].to_vec();
                    self.operand_stack.truncate(stack_len - n);

                    self.call_stack.push(CallFrame {
                        func_idx,
                        ip,
                        locals,
                        local_memory_base: lm_base,
                        operand_stack_base: os_base,
                    });

                    func_idx = target;
                    ip = 0;
                    os_base = self.operand_stack.len();
                    let Some((new_locals, new_lm_base)) =
                        self.enter_function(program, func_idx, &arg_values)
                    else {
                        return 0;
                    };
                    locals = new_locals;
                    lm_base = new_lm_base;
                }
                StackOp::CallClosure { args } => {
                    let fat_ptr = self.pop() as *const u8;
                    let (target, closure_ptr) = unsafe {
                        let fid = std::ptr::read_unaligned(fat_ptr as *const i64) as u32;
                        let cptr = std::ptr::read_unaligned(fat_ptr.add(8) as *const u64);
                        (fid, cptr)
                    };

                    let n = args as usize;
                    let stack_len = self.operand_stack.len();
                    let arg_values: Vec<u64> = self.operand_stack[stack_len - n..].to_vec();
                    self.operand_stack.truncate(stack_len - n);

                    self.call_stack.push(CallFrame {
                        func_idx,
                        ip,
                        locals,
                        local_memory_base: lm_base,
                        operand_stack_base: os_base,
                    });

                    self.closure_ptr = closure_ptr;
                    func_idx = target;
                    ip = 0;
                    os_base = self.operand_stack.len();
                    let Some((new_locals, new_lm_base)) =
                        self.enter_function(program, func_idx, &arg_values)
                    else {
                        return 0;
                    };
                    locals = new_locals;
                    lm_base = new_lm_base;
                }

                StackOp::Return => {
                    let retval = self.pop();
                    if let Some(frame) = self.call_stack.pop() {
                        self.local_memory_top = lm_base;
                        self.operand_stack.truncate(frame.operand_stack_base);
                        func_idx = frame.func_idx;
                        ip = frame.ip;
                        locals = frame.locals;
                        lm_base = frame.local_memory_base;
                        os_base = if let Some(f) = self.call_stack.last() {
                            f.operand_stack_base
                        } else {
                            0
                        };
                        self.push(retval);
                    } else {
                        // Returning from entry function.
                        self.push(retval);
                        return retval as i64;
                    }
                }
                StackOp::ReturnVoid => {
                    if let Some(frame) = self.call_stack.pop() {
                        self.local_memory_top = lm_base;
                        self.operand_stack.truncate(frame.operand_stack_base);
                        func_idx = frame.func_idx;
                        ip = frame.ip;
                        locals = frame.locals;
                        lm_base = frame.local_memory_base;
                        os_base = if let Some(f) = self.call_stack.last() {
                            f.operand_stack_base
                        } else {
                            0
                        };
                    } else {
                        return 0;
                    }
                }

                // === Stack manipulation ===
                StackOp::Drop => {
                    self.pop();
                }

                // (f32 math intrinsics are F-window only — catchall.)

                // === Math builtins: f64 unary ===
                StackOp::SinF64 => {
                    self.f64_unary(f64::sin);
                }
                StackOp::CosF64 => {
                    self.f64_unary(f64::cos);
                }
                StackOp::TanF64 => {
                    self.f64_unary(f64::tan);
                }
                StackOp::AsinF64 => {
                    self.f64_unary(f64::asin);
                }
                StackOp::AcosF64 => {
                    self.f64_unary(f64::acos);
                }
                StackOp::AtanF64 => {
                    self.f64_unary(f64::atan);
                }
                StackOp::SinhF64 => {
                    self.f64_unary(f64::sinh);
                }
                StackOp::CoshF64 => {
                    self.f64_unary(f64::cosh);
                }
                StackOp::TanhF64 => {
                    self.f64_unary(f64::tanh);
                }
                StackOp::AsinhF64 => {
                    self.f64_unary(f64::asinh);
                }
                StackOp::AcoshF64 => {
                    self.f64_unary(f64::acosh);
                }
                StackOp::AtanhF64 => {
                    self.f64_unary(f64::atanh);
                }
                StackOp::LnF64 => {
                    self.f64_unary(f64::ln);
                }
                StackOp::ExpF64 => {
                    self.f64_unary(f64::exp);
                }
                StackOp::Exp2F64 => {
                    self.f64_unary(f64::exp2);
                }
                StackOp::Log10F64 => {
                    self.f64_unary(f64::log10);
                }
                StackOp::Log2F64 => {
                    self.f64_unary(f64::log2);
                }
                StackOp::SqrtF64 => {
                    self.f64_unary(f64::sqrt);
                }
                StackOp::AbsF64 => {
                    self.f64_unary(f64::abs);
                }
                StackOp::FloorF64 => {
                    self.f64_unary(f64::floor);
                }
                StackOp::CeilF64 => {
                    self.f64_unary(f64::ceil);
                }

                StackOp::IsnanF64 => {
                    let v = f64::from_bits(self.pop());
                    self.push(if v.is_nan() { 1 } else { 0 });
                }
                StackOp::IsinfF64 => {
                    let v = f64::from_bits(self.pop());
                    self.push(if v.is_infinite() { 1 } else { 0 });
                }

                // === Math builtins: binary ===
                StackOp::Atan2F64 => {
                    let b = f64::from_bits(self.pop());
                    let a = f64::from_bits(self.pop());
                    self.push(f64::to_bits(a.atan2(b)));
                }

                // === Debug / IO ===
                StackOp::PrintI32 => {
                    let val = self.pop() as i32;
                    println_output(&format!("{}", val));
                }
                StackOp::Putc => {
                    let val = self.pop() as u32;
                    if let Some(c) = char::from_u32(val) {
                        print_output(&format!("{}", c));
                    }
                }
                StackOp::Assert => {
                    let val = self.pop();
                    let ok = val != 0;
                    println_output(&format!("assert({})", ok));
                    if !ok {
                        panic!(
                            "Assertion failed at {}:{}",
                            program.functions[func_idx as usize].name,
                            ip - 1
                        );
                    }
                }

                StackOp::CheckDivisor(_) => {
                    if self.peek() == 0 {
                        self.error = Some("division by zero");
                        return 0;
                    }
                }
                StackOp::CheckRequire(_) => {
                    if self.pop() == 0 {
                        self.error = Some("require clause failed");
                        return 0;
                    }
                }
                // Bounds-checked indexing. The fused checked ops, like the
                // other fused ops, aren't supported here.
                StackOp::CheckedSliceLoad32(_)
                | StackOp::CheckedSliceLoad32F(_)
                | StackOp::CheckedSliceIndexAddr(_, _) => {
                    let index = self.pop();
                    let fat_ptr = self.pop() as *const u8;
                    if index >= unsafe { slice_len(fat_ptr) } {
                        self.error = Some("index out of bounds");
                        return 0;
                    }
                    unsafe {
                        let data_ptr = std::ptr::read_unaligned(fat_ptr as *const *const u8);
                        let elem = data_ptr.offset(index as i64 as isize * 4);
                        match op {
                            StackOp::CheckedSliceLoad32(_) => {
                                self.push((*(elem as *const i32)) as i64 as u64)
                            }
                            StackOp::CheckedSliceLoad32F(_) => {
                                self.push(f32::to_bits(*(elem as *const f32)) as u64)
                            }
                            StackOp::CheckedSliceIndexAddr(size, _) => self.push(
                                data_ptr.offset(index as i64 as isize * size as isize) as u64,
                            ),
                            _ => unreachable!(),
                        }
                    }
                }
                StackOp::CheckedSliceStore32(_) | StackOp::CheckedSliceStore32F(_) => {
                    let val = self.pop() as u32;
                    let index = self.pop();
                    let fat_ptr = self.pop() as *const u8;
                    if index >= unsafe { slice_len(fat_ptr) } {
                        self.error = Some("index out of bounds");
                        return 0;
                    }
                    unsafe {
                        let data_ptr = std::ptr::read_unaligned(fat_ptr as *const *mut u8);
                        // Both store the low 32 bits: an i32, or an f32's bits.
                        *(data_ptr.offset(index as i64 as isize * 4) as *mut u32) = val;
                    }
                }
                StackOp::CheckedArrayIndexAddr(len, size, _) => {
                    let index = self.pop();
                    let base = self.pop();
                    if index >= len as u64 {
                        self.error = Some("index out of bounds");
                        return 0;
                    }
                    self.push(base.wrapping_add((index as i64).wrapping_mul(size as i64) as u64));
                }
                StackOp::GetClosurePtr => {
                    self.push(self.closure_ptr);
                }

                StackOp::Halt => {
                    if self.operand_stack.is_empty() {
                        return 0;
                    } else {
                        return self.pop() as i64;
                    }
                }

                StackOp::Nop => {}

                // Fused superinstructions — not executed by the Rust VM.
                _ => unimplemented!("fused op {:?} not supported in Rust stack VM", op),
            }
        }

        // Entry function fell through without explicit return.
        if self.operand_stack.is_empty() {
            0
        } else {
            self.pop() as i64
        }
    }

    #[inline(always)]
    fn f32_unary(&mut self, f: fn(f32) -> f32) {
        let v = f32::from_bits(self.pop() as u32);
        self.push(f32::to_bits(f(v)) as u64);
    }

    #[inline(always)]
    fn f64_unary(&mut self, f: fn(f64) -> f64) {
        let v = f64::from_bits(self.pop());
        self.push(f64::to_bits(f(v)));
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::stack_ir::{StackFunction, StackOp, StackProgram};

    #[test]
    fn test_infinite_loop_cancels() {
        // Single backward Jump(-1) — after the loop's `ip += 1`, this lands
        // back on itself, polling the cancel callback each time the counter
        // hits zero.
        let mut func = StackFunction::new("entry");
        func.emit(StackOp::Jump(-1));

        let mut program = StackProgram::new();
        program.entry = program.add_function(func);

        let mut vm = StackVM::new();

        unsafe extern "C" fn always_cancel(_user_data: *mut u8) -> bool {
            true
        }
        vm.set_cancel_callback(Some(always_cancel), std::ptr::null_mut());

        vm.run(&program);
        assert!(vm.cancelled, "expected the infinite loop to be cancelled");
    }

    /// A pointer into a caller's memory-backed locals must stay valid after
    /// a callee pushes a large frame. `local_memory` used to be a `Vec`
    /// grown with `resize`, so a big callee frame could move it.
    #[test]
    fn test_local_addr_stable_across_large_callee() {
        // callee: 3 MB of local memory, does nothing. (The old code broke
        // only when the allocator moved the Vec to grow it; 3 MB did on
        // macOS where 1 MB grew in place. The buffer-address check below
        // doesn't depend on that.)
        let mut callee = StackFunction::new("callee");
        callee.local_count = 0;
        callee.local_memory = 3 * 1024 * 1024;
        callee.emit(StackOp::ReturnVoid);

        // entry: scalar slot 0 holds the address of memory slot 0 (rebased
        // to slot 1). Store 42 through it, call the callee, then compare
        // the address and value afterward.
        let mut entry = StackFunction::new("entry");
        entry.local_count = 1;
        entry.local_memory = 8;
        entry.emit(StackOp::LocalAddr(1));
        entry.emit(StackOp::LocalTee(0));
        entry.emit(StackOp::I64Const(42));
        entry.emit(StackOp::Store64);
        entry.emit(StackOp::Call { func: 1, args: 0, preserve: 0 });
        entry.emit(StackOp::LocalGet(0));
        entry.emit(StackOp::LocalAddr(1));
        entry.emit(StackOp::IEq);
        entry.emit(StackOp::LocalGet(0));
        entry.emit(StackOp::Load64);
        entry.emit(StackOp::I64Const(42));
        entry.emit(StackOp::IEq);
        entry.emit(StackOp::And);
        entry.emit(StackOp::Return);

        let mut program = StackProgram::new();
        program.entry = program.add_function(entry);
        program.add_function(callee);

        let mut vm = StackVM::new();
        let buf = (vm.local_memory.as_ptr(), vm.local_memory.len());
        assert_eq!(vm.run(&program), 1);
        // The buffer itself must not move or resize, whatever the allocator
        // does with a growing Vec.
        assert_eq!((vm.local_memory.as_ptr(), vm.local_memory.len()), buf);
    }

    #[test]
    fn test_i32_ops_wrap() {
        for (program, expected) in crate::stack_ir::int_wrap_cases(false) {
            let mut vm = StackVM::new();
            assert_eq!(vm.run(&program), expected, "{:?}", program.functions[0].ops);
        }
    }

    #[test]
    fn test_local_memory_overflow_traps() {
        let mut entry = StackFunction::new("entry");
        entry.local_memory = (LOCAL_MEMORY_BYTES + 8) as u32;
        entry.emit(StackOp::ReturnVoid);

        let mut program = StackProgram::new();
        program.entry = program.add_function(entry);
        let mut vm = StackVM::new();
        vm.run(&program);
        assert_eq!(vm.error, Some("stack overflow"));
    }

    /// A run cancelled inside a callee must not leave its frame for the next
    /// run on the same VM to return into.
    #[test]
    fn test_rerun_after_cancel_starts_clean() {
        // callee: spins forever.
        let mut callee = StackFunction::new("callee");
        callee.emit(StackOp::Jump(-1));

        // entry: on the first run sets global byte 0 and calls the callee,
        // which gets cancelled. A second run sees the flag and returns 7. If
        // the first run's frame were left on the call stack, that Return
        // would resume it after the Call and return 99 instead.
        let mut entry = StackFunction::new("entry");
        entry.emit(StackOp::GlobalAddr(0));
        entry.emit(StackOp::Load8);
        entry.emit(StackOp::JumpIfNotZero(6));
        entry.emit(StackOp::GlobalAddr(0));
        entry.emit(StackOp::I64Const(1));
        entry.emit(StackOp::Store8);
        entry.emit(StackOp::Call { func: 1, args: 0, preserve: 0 });
        entry.emit(StackOp::I64Const(99));
        entry.emit(StackOp::Return);
        entry.emit(StackOp::I64Const(7));
        entry.emit(StackOp::Return);

        let mut program = StackProgram::new();
        program.globals_size = 8;
        program.entry = program.add_function(entry);
        program.add_function(callee);

        static CANCEL: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(true);
        unsafe extern "C" fn cancel_while_flagged(_user_data: *mut u8) -> bool {
            CANCEL.load(std::sync::atomic::Ordering::Relaxed)
        }

        let mut vm = StackVM::new();
        vm.set_cancel_callback(Some(cancel_while_flagged), std::ptr::null_mut());
        vm.run(&program);
        assert!(vm.cancelled);

        CANCEL.store(false, std::sync::atomic::Ordering::Relaxed);
        assert_eq!(vm.run(&program), 7);
        assert!(!vm.cancelled);
    }
}

/// The length field of the slice whose fat pointer is `fat_ptr` (the data
/// pointer, then a u32 length at offset 8).
unsafe fn slice_len(fat_ptr: *const u8) -> u64 {
    std::ptr::read_unaligned(fat_ptr.add(8) as *const u32) as u64
}
