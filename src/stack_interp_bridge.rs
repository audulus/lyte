//! FFI bridge between Rust StackProgram and C stack interpreter.
//!
//! Converts StackOp instructions into the C Instruction format
//! (handler pointer + 3 immediates) and calls stack_interp_run.

use crate::stack_ir::{StackOp, StackProgram};

// C types matching stack_interp.h
#[repr(C)]
struct Instruction {
    handler: *const (),
    imm: [u64; 3],
}

#[repr(C)]
struct CallFrame {
    return_pc: *mut Instruction,
    saved_locals: *mut u64,
    func_idx: u32,
    saved_frame_size: usize,
}

#[repr(C)]
struct FuncMeta {
    code: *mut Instruction,
    local_count: u32,
    local_memory: u32,
    param_count: u32,
}

#[repr(C)]
struct Ctx {
    call_stack: *mut CallFrame,
    call_depth: u32,
    call_stack_cap: u32,
    functions: *mut FuncMeta,
    func_count: u32,
    globals: *mut u8,
    frame_stack: *mut u64,
    frame_stack_size: usize,
    frame_stack_cap: usize,
    stack_base: *mut u64,
    float_stack: *mut f32,
    float_stack_cap: usize,
    double_stack: *mut f64,
    double_stack_cap: usize,
    closure_ptr: u64,
    result: i64,
    done: i32,
    error: *const std::os::raw::c_char,
    cancel_callback: Option<unsafe extern "C" fn(*mut u8) -> bool>,
    cancel_userdata: *mut u8,
    cancel_counter: i32,
    cancelled: bool,
    trap_reason: u32,
    trap_pc: *const Instruction,
}

/// Frame stack size in u64 units (4 MB): room for a frame at the 1 MB
/// declared-locals cap plus its callees. At least as big as the register
/// VM's runtime locals stack.
const FRAME_STACK_CAP: usize = 512 * 1024;
const _: () = assert!(FRAME_STACK_CAP * 8 >= crate::vm::LOCALS_STACK_BYTES);

extern "C" {
    fn stack_interp_run(ctx: *mut Ctx, entry_func: u32) -> i64;

    // Handler function pointers (defined in stack_interp.c)
    fn op_i64_const();
    fn op_f32_const();
    fn op_f64_const();
    fn op_local_get();
    fn op_local_set();
    fn op_local_tee();
    fn op_local_addr();
    fn op_global_addr();
    fn op_iadd();
    fn op_isub();
    fn op_imul();
    fn op_idiv();
    fn op_udiv();
    fn op_irem();
    fn op_ipow();
    fn op_ineg();
    fn op_iadd_imm();
    fn op_ptr_add();
    fn op_ptr_mul();
    fn op_ptr_add_imm();
    fn op_dadd();
    fn op_dsub();
    fn op_dmul();
    fn op_ddiv();
    fn op_dpow();
    fn op_dneg();
    fn op_ieq();
    fn op_ine();
    fn op_ilt();
    fn op_ile();
    fn op_igt();
    fn op_ige();
    fn op_ult();
    fn op_ugt();
    fn op_deq();
    fn op_dlt();
    fn op_dle();
    fn op_and();
    fn op_or();
    fn op_xor();
    fn op_not();
    fn op_shl();
    fn op_shr();
    fn op_ushr();
    fn op_i32_to_f64();
    fn op_f64_to_i32();
    fn op_f32_to_f64();
    fn op_f64_to_f32();
    fn op_i32_to_i8();
    fn op_i8_to_i32();
    fn op_i64_to_u32();
    fn op_i64_to_i32();
    fn op_load8();
    fn op_load32();
    fn op_load64();
    fn op_load32_off();
    fn op_load64_off();
    fn op_store8();
    fn op_store32();
    fn op_store64();
    fn op_store8_off();
    fn op_store32_off();
    fn op_store64_off();
    fn op_memcopy();
    fn op_memzero();
    fn op_memeq();
    fn op_memne();
    fn op_slice_eq();
    fn op_slice_ne();
    fn op_slice_load32();
    fn op_slice_store32();
    fn op_slice_load32_f();
    fn op_slice_store32_f();
    fn op_jump();
    fn op_jump_if_zero();
    fn op_jump_if_not_zero();
    fn op_call();
    fn op_call_extern();
    fn op_call_closure();
    fn op_call_indirect();
    fn op_return();
    fn op_return_void();
    fn op_drop();
    fn op_sin_f64();
    fn op_cos_f64();
    fn op_tan_f64();
    fn op_asin_f64();
    fn op_acos_f64();
    fn op_atan_f64();
    fn op_sinh_f64();
    fn op_cosh_f64();
    fn op_tanh_f64();
    fn op_asinh_f64();
    fn op_acosh_f64();
    fn op_atanh_f64();
    fn op_ln_f64();
    fn op_exp_f64();
    fn op_exp2_f64();
    fn op_log10_f64();
    fn op_log2_f64();
    fn op_sqrt_f64();
    fn op_abs_f64();
    fn op_floor_f64();
    fn op_ceil_f64();
    fn op_isnan_f64();
    fn op_isinf_f64();
    fn op_atan2_f64();
    fn op_print_i32();
    fn op_putc();
    fn op_assert();
    fn op_check_require();
    fn op_check_divisor();
    fn op_checked_slice_load32();
    fn op_checked_slice_store32();
    fn op_checked_slice_load32_f();
    fn op_checked_slice_store32_f();
    fn op_checked_fused_addr_get_sload32();
    fn op_checked_fused_addr_get_sstore32();
    fn op_checked_fused_addr_get_sload32_f();
    fn op_checked_fused_addr_get_sstore32_f();
    fn op_checked_fused_tee_sstore32();
    fn op_checked_fused_tee_sstore32_f();
    fn op_checked_fused_local_array_load32();
    fn op_checked_fused_local_array_store32();
    fn op_checked_fused_local_array_load32_f();
    fn op_checked_fused_local_array_store32_f();
    fn op_checked_slice_index_addr();
    fn op_checked_array_index_addr();
    fn op_get_closure_ptr();
    fn op_fused_get_get_fadd_set();
    fn op_fused_get_get_fsub_set();
    fn op_fused_get_get_fmul_set();
    fn op_fused_get_get_fdiv_set();
    fn op_fused_get_get_iadd_set();
    fn op_fused_get_get_isub_set();
    fn op_fused_get_get_imul_set();
    fn op_fused_field_copy32();
    fn op_fused_addr_get_sstore32();
    fn op_fused_local_array_load32();
    fn op_fused_local_array_store32();
    fn op_fused_tee_sstore32();
    fn op_fused_get_set();
    fn op_fused_addr_load32off_set();
    fn op_fused_addr_imm_get_store32();
    fn op_fused_get_get_iadd();
    fn op_fused_get_get_ilt();
    fn op_fused_addr_load32off();
    fn op_fused_get_addimm_set();
    fn op_fused_get_get_ilt_jiz();
    fn op_fused_bounds_check1_jiz();
    fn op_fused_bounds_check2_jiz();
    fn op_fused_bounds_check3_jiz();
    fn op_fused_bounds_check4_jiz();
    fn op_fused_bounds_check5_jiz();
    fn op_fused_bounds_check6_jiz();
    fn op_fused_bounds_check7_jiz();
    fn op_fused_bounds_check8_jiz();
    fn op_fused_const_set();
    fn op_fused_f32const_set();
    fn op_fused_addr_get_sload32();
    fn op_halt();
    fn op_nop();

    // === Float-window handlers (Phase 1+) ===
    fn op_f32_const_f();
    fn op_local_get_f();
    fn op_local_set_f();
    fn op_local_tee_f();
    fn op_drop_f();
    fn op_fadd_f();
    fn op_fsub_f();
    fn op_fmul_f();
    fn op_fdiv_f();
    fn op_fpow_f();
    fn op_fneg_f();
    fn op_feq_f();
    fn op_fne_f();
    fn op_flt_f();
    fn op_fle_f();
    fn op_fgt_f();
    fn op_fge_f();
    fn op_f32_to_i32_f();
    fn op_i32_to_f32_f();
    fn op_to_bits_f();
    fn op_from_bits_f();
    fn op_load_f32_f();
    fn op_load_f32_off_f();
    fn op_store_f32_f();
    fn op_store_f32_off_f();
    fn op_sin_f32_f();
    fn op_cos_f32_f();
    fn op_tan_f32_f();
    fn op_asin_f32_f();
    fn op_acos_f32_f();
    fn op_atan_f32_f();
    fn op_sinh_f32_f();
    fn op_cosh_f32_f();
    fn op_tanh_f32_f();
    fn op_asinh_f32_f();
    fn op_acosh_f32_f();
    fn op_atanh_f32_f();
    fn op_ln_f32_f();
    fn op_exp_f32_f();
    fn op_exp2_f32_f();
    fn op_log10_f32_f();
    fn op_log2_f32_f();
    fn op_sqrt_f32_f();
    fn op_abs_f32_f();
    fn op_floor_f32_f();
    fn op_ceil_f32_f();
    fn op_atan2_f32_f();
    fn op_isnan_f32_f();
    fn op_isinf_f32_f();
    fn op_print_f32_f();
    fn op_fused_get_get_fadd_f();
    fn op_fused_get_get_fsub_f();
    fn op_fused_get_get_fmul_f();
    fn op_fused_get_fmul_f();
    fn op_fused_get_fadd_f();
    fn op_fused_get_fsub_f();
    fn op_fused_fmul_fadd_f();
    fn op_fused_fmul_fsub_f();
    fn op_fused_fmul_fadd_set_f();
    fn op_fused_fmul_fsub_set_f();
    fn op_fused_get_get_fmul_fadd_f();
    fn op_fused_get_get_fmul_fsub_f();
    fn op_fused_get_get_fmul_sum2_f();
    fn op_fused_get_get_fmul_sum3_f();
    fn op_fused_get_get_fmul_sum4_f();
    fn op_fused_get_get_fmul_sum5_f();
    fn op_fused_get_get_fmul_sum6_f();
    fn op_fused_get_get_fmul_sum7_f();
    fn op_fused_get_get_fmul_sum8_f();
    fn op_fused_get_addr_fmul_fadd_f();
    fn op_fused_get_addr_fmul_fsub_f();
    fn op_fused_addr_load32off_f();
    fn op_fused_addr_get_sload32_f();
    fn op_fused_addr_get_sstore32_f();
    fn op_fused_tee_sstore32_f();
    fn op_fused_local_array_load32_f();
    fn op_fused_local_array_store32_f();
    fn op_fused_get_set_f();
    fn op_fused_get_set2_f();
    fn op_fused_get_set3_f();
    fn op_fused_get_set4_f();
    fn op_fused_get_set5_f();
    fn op_fused_get_set6_f();
    fn op_fused_get_set7_f();
    fn op_fused_get_set8_f();
    fn op_fused_f32const_fgt_jiz_f();
    fn op_fused_get_f32const_fgt_jiz_f();

    // === Double-window (D) handlers ===
    fn op_f64_const_d();
    fn op_local_get_d();
    fn op_local_set_d();
    fn op_local_tee_d();
    fn op_drop_d();
    fn op_dadd_d();
    fn op_dsub_d();
    fn op_dmul_d();
    fn op_ddiv_d();
    fn op_dpow_d();
    fn op_dneg_d();
    fn op_deq_d();
    fn op_dne_d();
    fn op_dlt_d();
    fn op_dle_d();
    fn op_dgt_d();
    fn op_dge_d();
    fn op_f64_to_i32_d();
    fn op_i32_to_f64_d();
    fn op_to_bits_d();
    fn op_from_bits_d();
    fn op_f32_to_f64_d();
    fn op_f64_to_f32_d();
    fn op_load_f64_d();
    fn op_load_f64_off_d();
    fn op_store_f64_d();
    fn op_store_f64_off_d();
    fn op_sin_f64_d();
    fn op_cos_f64_d();
    fn op_tan_f64_d();
    fn op_asin_f64_d();
    fn op_acos_f64_d();
    fn op_atan_f64_d();
    fn op_sinh_f64_d();
    fn op_cosh_f64_d();
    fn op_tanh_f64_d();
    fn op_asinh_f64_d();
    fn op_acosh_f64_d();
    fn op_atanh_f64_d();
    fn op_ln_f64_d();
    fn op_exp_f64_d();
    fn op_exp2_f64_d();
    fn op_log10_f64_d();
    fn op_log2_f64_d();
    fn op_sqrt_f64_d();
    fn op_abs_f64_d();
    fn op_floor_f64_d();
    fn op_ceil_f64_d();
    fn op_atan2_f64_d();
    fn op_isnan_f64_d();
    fn op_isinf_f64_d();
    fn op_print_f64_d();

    // === Double-window fused handlers ===
    fn op_fused_get_get_dmul_d();
    fn op_fused_get_get_dmul_dadd_d();
    fn op_fused_get_get_dmul_dsub_d();
    fn op_fused_get_get_dmul_sum2_d();
    fn op_fused_get_get_dmul_sum3_d();
    fn op_fused_get_get_dmul_sum4_d();
    fn op_fused_get_get_dmul_sum5_d();
    fn op_fused_get_get_dmul_sum6_d();
    fn op_fused_get_get_dmul_sum7_d();
    fn op_fused_get_get_dmul_sum8_d();
    fn op_fused_get_set_d();
    fn op_fused_get_set2_d();
    fn op_fused_get_set3_d();
    fn op_fused_get_set4_d();
    fn op_fused_get_set5_d();
    fn op_fused_get_set6_d();
    fn op_fused_get_set7_d();
    fn op_fused_get_set8_d();
    fn op_fused_f64const_dgt_jiz_d();
    fn op_fused_get_f64const_dgt_jiz_d();
    fn op_f32x4_add();
    fn op_f32x4_sub();
    fn op_f32x4_mul();
    fn op_f32x4_div();
    fn op_f32x4_neg();
    fn op_f32x4_build();
    fn op_f32x4_splat();
    fn op_f32x4_add_store();
    fn op_f32x4_sub_store();
    fn op_f32x4_mul_store();
    fn op_f32x4_div_store();
    fn op_f32x4_neg_store();
    fn op_f32x4_build_store();
    fn op_f32x4_splat_store();
    fn op_f32x4_add3();
    fn op_f32x4_sub3();
    fn op_f32x4_mul3();
    fn op_f32x4_div3();
    fn op_f32x4_neg2();
    fn op_f32x4_muladd_set();
    fn op_f32x4_mulsub_set();
}

/// Get the C handler function pointer for a StackOp.
fn handler_for(op: &StackOp) -> *const () {
    match op {
        StackOp::I64Const(_) => op_i64_const as *const (),
        StackOp::F32Const(_) => op_f32_const as *const (),
        StackOp::F64Const(_) => op_f64_const as *const (),
        StackOp::LocalGet(_) => op_local_get as *const (),
        StackOp::LocalSet(_) => op_local_set as *const (),
        StackOp::LocalTee(_) => op_local_tee as *const (),
        StackOp::LocalAddr(_) => op_local_addr as *const (),
        StackOp::GlobalAddr(_) => op_global_addr as *const (),
        StackOp::IAdd => op_iadd as *const (),
        StackOp::ISub => op_isub as *const (),
        StackOp::IMul => op_imul as *const (),
        StackOp::IDiv => op_idiv as *const (),
        StackOp::UDiv => op_udiv as *const (),
        StackOp::IRem => op_irem as *const (),
        StackOp::IPow => op_ipow as *const (),
        StackOp::INeg => op_ineg as *const (),
        StackOp::IAddImm(_) => op_iadd_imm as *const (),
        StackOp::PtrAdd => op_ptr_add as *const (),
        StackOp::PtrMul => op_ptr_mul as *const (),
        StackOp::PtrAddImm(_) => op_ptr_add_imm as *const (),
        StackOp::DAdd => op_dadd as *const (),
        StackOp::DSub => op_dsub as *const (),
        StackOp::DMul => op_dmul as *const (),
        StackOp::DDiv => op_ddiv as *const (),
        StackOp::DPow => op_dpow as *const (),
        StackOp::DNeg => op_dneg as *const (),
        StackOp::IEq => op_ieq as *const (),
        StackOp::INe => op_ine as *const (),
        StackOp::ILt => op_ilt as *const (),
        StackOp::ILe => op_ile as *const (),
        StackOp::IGt => op_igt as *const (),
        StackOp::IGe => op_ige as *const (),
        StackOp::ULt => op_ult as *const (),
        StackOp::UGt => op_ugt as *const (),
        StackOp::DEq => op_deq as *const (),
        StackOp::DLt => op_dlt as *const (),
        StackOp::DLe => op_dle as *const (),
        StackOp::And => op_and as *const (),
        StackOp::Or => op_or as *const (),
        StackOp::Xor => op_xor as *const (),
        StackOp::Not => op_not as *const (),
        StackOp::Shl => op_shl as *const (),
        StackOp::Shr => op_shr as *const (),
        StackOp::UShr => op_ushr as *const (),
        StackOp::I32ToF64 => op_i32_to_f64 as *const (),
        StackOp::F64ToI32 => op_f64_to_i32 as *const (),
        StackOp::F32ToF64 => op_f32_to_f64 as *const (),
        StackOp::F64ToF32 => op_f64_to_f32 as *const (),
        StackOp::I32ToI8 => op_i32_to_i8 as *const (),
        StackOp::I8ToI32 => op_i8_to_i32 as *const (),
        StackOp::I64ToU32 => op_i64_to_u32 as *const (),
        StackOp::I64ToI32 => op_i64_to_i32 as *const (),
        StackOp::Load8 => op_load8 as *const (),
        StackOp::Load32 => op_load32 as *const (),
        StackOp::Load64 => op_load64 as *const (),
        StackOp::Load32Off(_) => op_load32_off as *const (),
        StackOp::Load64Off(_) => op_load64_off as *const (),
        StackOp::Store8 => op_store8 as *const (),
        StackOp::Store32 => op_store32 as *const (),
        StackOp::Store64 => op_store64 as *const (),
        StackOp::Store8Off(_) => op_store8_off as *const (),
        StackOp::Store32Off(_) => op_store32_off as *const (),
        StackOp::Store64Off(_) => op_store64_off as *const (),
        StackOp::MemCopy(_) => op_memcopy as *const (),
        StackOp::MemZero(_) => op_memzero as *const (),
        StackOp::MemEq(_) => op_memeq as *const (),
        StackOp::MemNe(_) => op_memne as *const (),
        StackOp::SliceEq(_) => op_slice_eq as *const (),
        StackOp::SliceNe(_) => op_slice_ne as *const (),
        StackOp::SliceLoad32 => op_slice_load32 as *const (),
        StackOp::SliceStore32 => op_slice_store32 as *const (),
        StackOp::Jump(_) => op_jump as *const (),
        StackOp::JumpIfZero(_) => op_jump_if_zero as *const (),
        StackOp::JumpIfNotZero(_) => op_jump_if_not_zero as *const (),
        StackOp::Call { .. } => op_call as *const (),
        StackOp::CallExtern { .. } => op_call_extern as *const (),
        StackOp::CallIndirect { .. } => op_call_indirect as *const (),
        StackOp::CallClosure { .. } => op_call_closure as *const (),
        StackOp::Return => op_return as *const (),
        StackOp::ReturnVoid => op_return_void as *const (),
        StackOp::Drop => op_drop as *const (),
        StackOp::SinF64 => op_sin_f64 as *const (),
        StackOp::CosF64 => op_cos_f64 as *const (),
        StackOp::TanF64 => op_tan_f64 as *const (),
        StackOp::AsinF64 => op_asin_f64 as *const (),
        StackOp::AcosF64 => op_acos_f64 as *const (),
        StackOp::AtanF64 => op_atan_f64 as *const (),
        StackOp::SinhF64 => op_sinh_f64 as *const (),
        StackOp::CoshF64 => op_cosh_f64 as *const (),
        StackOp::TanhF64 => op_tanh_f64 as *const (),
        StackOp::AsinhF64 => op_asinh_f64 as *const (),
        StackOp::AcoshF64 => op_acosh_f64 as *const (),
        StackOp::AtanhF64 => op_atanh_f64 as *const (),
        StackOp::LnF64 => op_ln_f64 as *const (),
        StackOp::ExpF64 => op_exp_f64 as *const (),
        StackOp::Exp2F64 => op_exp2_f64 as *const (),
        StackOp::Log10F64 => op_log10_f64 as *const (),
        StackOp::Log2F64 => op_log2_f64 as *const (),
        StackOp::SqrtF64 => op_sqrt_f64 as *const (),
        StackOp::AbsF64 => op_abs_f64 as *const (),
        StackOp::FloorF64 => op_floor_f64 as *const (),
        StackOp::CeilF64 => op_ceil_f64 as *const (),
        StackOp::IsnanF64 => op_isnan_f64 as *const (),
        StackOp::IsinfF64 => op_isinf_f64 as *const (),
        StackOp::Atan2F64 => op_atan2_f64 as *const (),
        StackOp::PrintI32 => op_print_i32 as *const (),
        StackOp::Putc => op_putc as *const (),
        StackOp::Assert => op_assert as *const (),
        StackOp::CheckRequire(_) => op_check_require as *const (),
        StackOp::CheckDivisor(_) => op_check_divisor as *const (),
        StackOp::CheckedSliceLoad32(_) => op_checked_slice_load32 as *const (),
        StackOp::CheckedSliceStore32(_) => op_checked_slice_store32 as *const (),
        StackOp::CheckedSliceLoad32F(_) => op_checked_slice_load32_f as *const (),
        StackOp::CheckedSliceStore32F(_) => op_checked_slice_store32_f as *const (),
        StackOp::CheckedFusedAddrGetSliceLoad32(_, _, _) => op_checked_fused_addr_get_sload32 as *const (),
        StackOp::CheckedFusedAddrGetSliceStore32(_, _, _) => {
            op_checked_fused_addr_get_sstore32 as *const ()
        }
        StackOp::CheckedFusedAddrGetSliceLoad32F(_, _, _) => {
            op_checked_fused_addr_get_sload32_f as *const ()
        }
        StackOp::CheckedFusedAddrGetSliceStore32F(_, _, _) => {
            op_checked_fused_addr_get_sstore32_f as *const ()
        }
        StackOp::CheckedFusedTeeSliceStore32(_, _, _, _) => op_checked_fused_tee_sstore32 as *const (),
        StackOp::CheckedFusedTeeSliceStore32F(_, _, _, _) => {
            op_checked_fused_tee_sstore32_f as *const ()
        }
        StackOp::CheckedFusedLocalArrayLoad32(_, _, _, _) => {
            op_checked_fused_local_array_load32 as *const ()
        }
        StackOp::CheckedFusedLocalArrayStore32(_, _, _, _) => {
            op_checked_fused_local_array_store32 as *const ()
        }
        StackOp::CheckedFusedLocalArrayLoad32F(_, _, _, _) => {
            op_checked_fused_local_array_load32_f as *const ()
        }
        StackOp::CheckedFusedLocalArrayStore32F(_, _, _, _) => {
            op_checked_fused_local_array_store32_f as *const ()
        }
        StackOp::CheckedSliceIndexAddr(_, _) => op_checked_slice_index_addr as *const (),
        StackOp::CheckedArrayIndexAddr(_, _, _) => op_checked_array_index_addr as *const (),
        StackOp::GetClosurePtr => op_get_closure_ptr as *const (),
        StackOp::FusedGetGetFAddSet(_, _, _) => op_fused_get_get_fadd_set as *const (),
        StackOp::FusedGetGetFSubSet(_, _, _) => op_fused_get_get_fsub_set as *const (),
        StackOp::FusedGetGetFMulSet(_, _, _) => op_fused_get_get_fmul_set as *const (),
        StackOp::FusedGetGetFDivSet(_, _, _) => op_fused_get_get_fdiv_set as *const (),
        StackOp::FusedGetGetIAddSet(_, _, _) => op_fused_get_get_iadd_set as *const (),
        StackOp::FusedGetGetISubSet(_, _, _) => op_fused_get_get_isub_set as *const (),
        StackOp::FusedGetGetIMulSet(_, _, _) => op_fused_get_get_imul_set as *const (),
        StackOp::FusedFieldCopy32(_, _, _) => op_fused_field_copy32 as *const (),
        StackOp::FusedAddrGetSliceStore32(_, _) => op_fused_addr_get_sstore32 as *const (),
        StackOp::FusedLocalArrayLoad32(_, _) => op_fused_local_array_load32 as *const (),
        StackOp::FusedLocalArrayStore32(_, _) => op_fused_local_array_store32 as *const (),
        StackOp::FusedTeeSliceStore32(_, _, _) => op_fused_tee_sstore32 as *const (),
        StackOp::FusedGetSet(_, _) => op_fused_get_set as *const (),
        StackOp::FusedAddrLoad32OffSet(_, _, _) => op_fused_addr_load32off_set as *const (),
        StackOp::FusedAddrImmGetStore32(_, _, _) => op_fused_addr_imm_get_store32 as *const (),
        StackOp::FusedGetGetIAdd(_, _) => op_fused_get_get_iadd as *const (),
        StackOp::FusedGetGetILt(_, _) => op_fused_get_get_ilt as *const (),
        StackOp::FusedAddrLoad32Off(_, _) => op_fused_addr_load32off as *const (),
        StackOp::FusedGetAddImmSet(_, _, _) => op_fused_get_addimm_set as *const (),
        StackOp::FusedGetGetILtJumpIfZero(_, _, _) => op_fused_get_get_ilt_jiz as *const (),
        StackOp::FusedBoundsCheck1JumpIfZero(_, _) => op_fused_bounds_check1_jiz as *const (),
        StackOp::FusedBoundsCheck2JumpIfZero(_, _) => op_fused_bounds_check2_jiz as *const (),
        StackOp::FusedBoundsCheck3JumpIfZero(_, _) => op_fused_bounds_check3_jiz as *const (),
        StackOp::FusedBoundsCheck4JumpIfZero(_, _) => op_fused_bounds_check4_jiz as *const (),
        StackOp::FusedBoundsCheck5JumpIfZero(_, _) => op_fused_bounds_check5_jiz as *const (),
        StackOp::FusedBoundsCheck6JumpIfZero(_, _) => op_fused_bounds_check6_jiz as *const (),
        StackOp::FusedBoundsCheck7JumpIfZero(_, _) => op_fused_bounds_check7_jiz as *const (),
        StackOp::FusedBoundsCheck8JumpIfZero(_, _) => op_fused_bounds_check8_jiz as *const (),
        StackOp::FusedConstSet(_, _) => op_fused_const_set as *const (),
        StackOp::FusedF32ConstSet(_, _) => op_fused_f32const_set as *const (),
        StackOp::FusedAddrGetSliceLoad32(_, _) => op_fused_addr_get_sload32 as *const (),
        StackOp::Halt => op_halt as *const (),
        StackOp::Nop => op_nop as *const (),

        // === Float-window ops ===
        StackOp::F32ConstF(_) => op_f32_const_f as *const (),
        StackOp::LocalGetF(_) => op_local_get_f as *const (),
        StackOp::LocalSetF(_) => op_local_set_f as *const (),
        StackOp::LocalTeeF(_) => op_local_tee_f as *const (),
        StackOp::DropF => op_drop_f as *const (),
        StackOp::FAddF => op_fadd_f as *const (),
        StackOp::FSubF => op_fsub_f as *const (),
        StackOp::FMulF => op_fmul_f as *const (),
        StackOp::FDivF => op_fdiv_f as *const (),
        StackOp::FPowF => op_fpow_f as *const (),
        StackOp::FNegF => op_fneg_f as *const (),
        StackOp::FEqF => op_feq_f as *const (),
        StackOp::FNeF => op_fne_f as *const (),
        StackOp::FLtF => op_flt_f as *const (),
        StackOp::FLeF => op_fle_f as *const (),
        StackOp::FGtF => op_fgt_f as *const (),
        StackOp::FGeF => op_fge_f as *const (),
        StackOp::F32ToI32F => op_f32_to_i32_f as *const (),
        StackOp::I32ToF32F => op_i32_to_f32_f as *const (),
        StackOp::FToBitsF => op_to_bits_f as *const (),
        StackOp::BitsToFF => op_from_bits_f as *const (),
        StackOp::SliceLoad32F => op_slice_load32_f as *const (),
        StackOp::SliceStore32F => op_slice_store32_f as *const (),
        StackOp::LoadF32F => op_load_f32_f as *const (),
        StackOp::LoadF32OffF(_) => op_load_f32_off_f as *const (),
        StackOp::StoreF32F => op_store_f32_f as *const (),
        StackOp::StoreF32OffF(_) => op_store_f32_off_f as *const (),
        StackOp::SinF32F => op_sin_f32_f as *const (),
        StackOp::CosF32F => op_cos_f32_f as *const (),
        StackOp::TanF32F => op_tan_f32_f as *const (),
        StackOp::AsinF32F => op_asin_f32_f as *const (),
        StackOp::AcosF32F => op_acos_f32_f as *const (),
        StackOp::AtanF32F => op_atan_f32_f as *const (),
        StackOp::SinhF32F => op_sinh_f32_f as *const (),
        StackOp::CoshF32F => op_cosh_f32_f as *const (),
        StackOp::TanhF32F => op_tanh_f32_f as *const (),
        StackOp::AsinhF32F => op_asinh_f32_f as *const (),
        StackOp::AcoshF32F => op_acosh_f32_f as *const (),
        StackOp::AtanhF32F => op_atanh_f32_f as *const (),
        StackOp::LnF32F => op_ln_f32_f as *const (),
        StackOp::ExpF32F => op_exp_f32_f as *const (),
        StackOp::Exp2F32F => op_exp2_f32_f as *const (),
        StackOp::Log10F32F => op_log10_f32_f as *const (),
        StackOp::Log2F32F => op_log2_f32_f as *const (),
        StackOp::SqrtF32F => op_sqrt_f32_f as *const (),
        StackOp::AbsF32F => op_abs_f32_f as *const (),
        StackOp::FloorF32F => op_floor_f32_f as *const (),
        StackOp::CeilF32F => op_ceil_f32_f as *const (),
        StackOp::Atan2F32F => op_atan2_f32_f as *const (),
        StackOp::IsnanF32F => op_isnan_f32_f as *const (),
        StackOp::IsinfF32F => op_isinf_f32_f as *const (),
        StackOp::PrintF32F => op_print_f32_f as *const (),
        StackOp::FusedGetGetFAddF(_, _) => op_fused_get_get_fadd_f as *const (),
        StackOp::FusedGetGetFSubF(_, _) => op_fused_get_get_fsub_f as *const (),
        StackOp::FusedGetGetFMulF(_, _) => op_fused_get_get_fmul_f as *const (),
        StackOp::FusedGetFMulF(_) => op_fused_get_fmul_f as *const (),
        StackOp::FusedGetFAddF(_) => op_fused_get_fadd_f as *const (),
        StackOp::FusedGetFSubF(_) => op_fused_get_fsub_f as *const (),
        StackOp::FusedFMulFAddF => op_fused_fmul_fadd_f as *const (),
        StackOp::FusedFMulFSubF => op_fused_fmul_fsub_f as *const (),
        StackOp::FusedFMulFAddSetF(_) => op_fused_fmul_fadd_set_f as *const (),
        StackOp::FusedFMulFSubSetF(_) => op_fused_fmul_fsub_set_f as *const (),
        StackOp::FusedGetGetFMulFAddF(_, _) => op_fused_get_get_fmul_fadd_f as *const (),
        StackOp::FusedGetGetFMulFSubF(_, _) => op_fused_get_get_fmul_fsub_f as *const (),
        StackOp::FusedGetGetFMulSum2F(_, _) => op_fused_get_get_fmul_sum2_f as *const (),
        StackOp::FusedGetGetFMulSum3F(_, _) => op_fused_get_get_fmul_sum3_f as *const (),
        StackOp::FusedGetGetFMulSum4F(_, _) => op_fused_get_get_fmul_sum4_f as *const (),
        StackOp::FusedGetGetFMulSum5F(_, _) => op_fused_get_get_fmul_sum5_f as *const (),
        StackOp::FusedGetGetFMulSum6F(_, _) => op_fused_get_get_fmul_sum6_f as *const (),
        StackOp::FusedGetGetFMulSum7F(_, _) => op_fused_get_get_fmul_sum7_f as *const (),
        StackOp::FusedGetGetFMulSum8F(_, _) => op_fused_get_get_fmul_sum8_f as *const (),
        StackOp::FusedGetAddrFMulFAddF(_, _, _) => op_fused_get_addr_fmul_fadd_f as *const (),
        StackOp::FusedGetAddrFMulFSubF(_, _, _) => op_fused_get_addr_fmul_fsub_f as *const (),
        StackOp::FusedAddrLoad32OffF(_, _) => op_fused_addr_load32off_f as *const (),
        StackOp::FusedAddrGetSliceLoad32F(_, _) => op_fused_addr_get_sload32_f as *const (),
        StackOp::FusedAddrGetSliceStore32F(_, _) => op_fused_addr_get_sstore32_f as *const (),
        StackOp::FusedTeeSliceStore32F(_, _, _) => op_fused_tee_sstore32_f as *const (),
        StackOp::FusedLocalArrayLoad32F(_, _) => op_fused_local_array_load32_f as *const (),
        StackOp::FusedLocalArrayStore32F(_, _) => op_fused_local_array_store32_f as *const (),
        StackOp::FusedGetSetF(_, _) => op_fused_get_set_f as *const (),
        StackOp::FusedGetSet2F(_) => op_fused_get_set2_f as *const (),
        StackOp::FusedGetSet3F(_) => op_fused_get_set3_f as *const (),
        StackOp::FusedGetSet4F(_) => op_fused_get_set4_f as *const (),
        StackOp::FusedGetSet5F(_) => op_fused_get_set5_f as *const (),
        StackOp::FusedGetSet6F(_) => op_fused_get_set6_f as *const (),
        StackOp::FusedGetSet7F(_) => op_fused_get_set7_f as *const (),
        StackOp::FusedGetSet8F(_) => op_fused_get_set8_f as *const (),
        StackOp::FusedF32ConstFGtJumpIfZeroF(_, _) => op_fused_f32const_fgt_jiz_f as *const (),
        StackOp::FusedGetF32ConstFGtJumpIfZeroF(_, _, _) => {
            op_fused_get_f32const_fgt_jiz_f as *const ()
        }

        // === Double-window (D) ops ===
        StackOp::F64ConstD(_) => op_f64_const_d as *const (),
        StackOp::LocalGetD(_) => op_local_get_d as *const (),
        StackOp::LocalSetD(_) => op_local_set_d as *const (),
        StackOp::LocalTeeD(_) => op_local_tee_d as *const (),
        StackOp::DropD => op_drop_d as *const (),
        StackOp::DAddD => op_dadd_d as *const (),
        StackOp::DSubD => op_dsub_d as *const (),
        StackOp::DMulD => op_dmul_d as *const (),
        StackOp::DDivD => op_ddiv_d as *const (),
        StackOp::DPowD => op_dpow_d as *const (),
        StackOp::DNegD => op_dneg_d as *const (),
        StackOp::DEqD => op_deq_d as *const (),
        StackOp::DNeD => op_dne_d as *const (),
        StackOp::DLtD => op_dlt_d as *const (),
        StackOp::DLeD => op_dle_d as *const (),
        StackOp::DGtD => op_dgt_d as *const (),
        StackOp::DGeD => op_dge_d as *const (),
        StackOp::F64ToI32D => op_f64_to_i32_d as *const (),
        StackOp::I32ToF64D => op_i32_to_f64_d as *const (),
        StackOp::DToBitsD => op_to_bits_d as *const (),
        StackOp::BitsToDD => op_from_bits_d as *const (),
        StackOp::F32ToF64D => op_f32_to_f64_d as *const (),
        StackOp::F64ToF32D => op_f64_to_f32_d as *const (),
        StackOp::LoadF64D => op_load_f64_d as *const (),
        StackOp::LoadF64OffD(_) => op_load_f64_off_d as *const (),
        StackOp::StoreF64D => op_store_f64_d as *const (),
        StackOp::StoreF64OffD(_) => op_store_f64_off_d as *const (),
        StackOp::SinF64D => op_sin_f64_d as *const (),
        StackOp::CosF64D => op_cos_f64_d as *const (),
        StackOp::TanF64D => op_tan_f64_d as *const (),
        StackOp::AsinF64D => op_asin_f64_d as *const (),
        StackOp::AcosF64D => op_acos_f64_d as *const (),
        StackOp::AtanF64D => op_atan_f64_d as *const (),
        StackOp::SinhF64D => op_sinh_f64_d as *const (),
        StackOp::CoshF64D => op_cosh_f64_d as *const (),
        StackOp::TanhF64D => op_tanh_f64_d as *const (),
        StackOp::AsinhF64D => op_asinh_f64_d as *const (),
        StackOp::AcoshF64D => op_acosh_f64_d as *const (),
        StackOp::AtanhF64D => op_atanh_f64_d as *const (),
        StackOp::LnF64D => op_ln_f64_d as *const (),
        StackOp::ExpF64D => op_exp_f64_d as *const (),
        StackOp::Exp2F64D => op_exp2_f64_d as *const (),
        StackOp::Log10F64D => op_log10_f64_d as *const (),
        StackOp::Log2F64D => op_log2_f64_d as *const (),
        StackOp::SqrtF64D => op_sqrt_f64_d as *const (),
        StackOp::AbsF64D => op_abs_f64_d as *const (),
        StackOp::FloorF64D => op_floor_f64_d as *const (),
        StackOp::CeilF64D => op_ceil_f64_d as *const (),
        StackOp::Atan2F64D => op_atan2_f64_d as *const (),
        StackOp::IsnanF64D => op_isnan_f64_d as *const (),
        StackOp::IsinfF64D => op_isinf_f64_d as *const (),
        StackOp::PrintF64D => op_print_f64_d as *const (),

        // === Double-window fused ops ===
        StackOp::FusedGetGetDMulD(_, _) => op_fused_get_get_dmul_d as *const (),
        StackOp::FusedGetGetDMulDAddD(_, _) => op_fused_get_get_dmul_dadd_d as *const (),
        StackOp::FusedGetGetDMulDSubD(_, _) => op_fused_get_get_dmul_dsub_d as *const (),
        StackOp::FusedGetGetDMulSum2D(_, _) => op_fused_get_get_dmul_sum2_d as *const (),
        StackOp::FusedGetGetDMulSum3D(_, _) => op_fused_get_get_dmul_sum3_d as *const (),
        StackOp::FusedGetGetDMulSum4D(_, _) => op_fused_get_get_dmul_sum4_d as *const (),
        StackOp::FusedGetGetDMulSum5D(_, _) => op_fused_get_get_dmul_sum5_d as *const (),
        StackOp::FusedGetGetDMulSum6D(_, _) => op_fused_get_get_dmul_sum6_d as *const (),
        StackOp::FusedGetGetDMulSum7D(_, _) => op_fused_get_get_dmul_sum7_d as *const (),
        StackOp::FusedGetGetDMulSum8D(_, _) => op_fused_get_get_dmul_sum8_d as *const (),
        StackOp::FusedGetSetD(_, _) => op_fused_get_set_d as *const (),
        StackOp::FusedGetSet2D(_) => op_fused_get_set2_d as *const (),
        StackOp::FusedGetSet3D(_) => op_fused_get_set3_d as *const (),
        StackOp::FusedGetSet4D(_) => op_fused_get_set4_d as *const (),
        StackOp::FusedGetSet5D(_) => op_fused_get_set5_d as *const (),
        StackOp::FusedGetSet6D(_) => op_fused_get_set6_d as *const (),
        StackOp::FusedGetSet7D(_) => op_fused_get_set7_d as *const (),
        StackOp::FusedGetSet8D(_) => op_fused_get_set8_d as *const (),
        StackOp::FusedF64ConstDGtJumpIfZeroD(_, _) => op_fused_f64const_dgt_jiz_d as *const (),
        StackOp::FusedGetF64ConstDGtJumpIfZeroD(_, _, _) => {
            op_fused_get_f64const_dgt_jiz_d as *const ()
        }

        // === f32x4 SIMD ops ===
        StackOp::F32x4Add(_) => op_f32x4_add as *const (),
        StackOp::F32x4Sub(_) => op_f32x4_sub as *const (),
        StackOp::F32x4Mul(_) => op_f32x4_mul as *const (),
        StackOp::F32x4Div(_) => op_f32x4_div as *const (),
        StackOp::F32x4Neg(_) => op_f32x4_neg as *const (),
        StackOp::F32x4Build(_) => op_f32x4_build as *const (),
        StackOp::F32x4Splat(_) => op_f32x4_splat as *const (),
        StackOp::F32x4AddStore => op_f32x4_add_store as *const (),
        StackOp::F32x4SubStore => op_f32x4_sub_store as *const (),
        StackOp::F32x4MulStore => op_f32x4_mul_store as *const (),
        StackOp::F32x4DivStore => op_f32x4_div_store as *const (),
        StackOp::F32x4NegStore => op_f32x4_neg_store as *const (),
        StackOp::F32x4BuildStore => op_f32x4_build_store as *const (),
        StackOp::F32x4SplatStore => op_f32x4_splat_store as *const (),
        StackOp::F32x4Add3(_, _, _) => op_f32x4_add3 as *const (),
        StackOp::F32x4Sub3(_, _, _) => op_f32x4_sub3 as *const (),
        StackOp::F32x4Mul3(_, _, _) => op_f32x4_mul3 as *const (),
        StackOp::F32x4Div3(_, _, _) => op_f32x4_div3 as *const (),
        StackOp::F32x4Neg2(_, _) => op_f32x4_neg2 as *const (),
        StackOp::F32x4MulAddSet(_, _, _, _) => op_f32x4_muladd_set as *const (),
        StackOp::F32x4MulSubSet(_, _, _, _) => op_f32x4_mulsub_set as *const (),
    }
}

fn pack_u8_imms(bytes: &[u8]) -> [u64; 3] {
    let mut out = [0u64; 3];
    for (i, byte) in bytes.iter().enumerate() {
        out[i / 8] |= (*byte as u64) << ((i % 8) * 8);
    }
    out
}

fn pack_u8_imms_with_tail(bytes: &[u8], tail: u8) -> [u64; 3] {
    let mut out = pack_u8_imms(bytes);
    out[2] = tail as u64;
    out
}

/// Encode a StackOp's immediates into the instruction's imm slots.
fn encode_imm(op: &StackOp, func_idx: u32) -> [u64; 3] {
    match op {
        StackOp::I64Const(v) => [*v as u64, 0, 0],
        StackOp::F32Const(v) => [f32::to_bits(*v) as u64, 0, 0],
        StackOp::F64Const(v) => [f64::to_bits(*v), 0, 0],
        StackOp::LocalGet(n)
        | StackOp::LocalSet(n)
        | StackOp::LocalTee(n)
        | StackOp::LocalAddr(n) => [*n as u64, 0, 0],
        StackOp::GlobalAddr(off) => [*off as u64, 0, 0],
        StackOp::IAddImm(v) | StackOp::PtrAddImm(v) => [*v as i64 as u64, 0, 0],
        StackOp::Load32Off(off) | StackOp::Load64Off(off) => [*off as u64, 0, 0],
        StackOp::Store8Off(off) | StackOp::Store32Off(off) | StackOp::Store64Off(off) => {
            [*off as u64, 0, 0]
        }
        StackOp::MemCopy(n) | StackOp::MemZero(n) | StackOp::MemEq(n) | StackOp::MemNe(n) => {
            [*n as u64, 0, 0]
        }
        StackOp::SliceEq(n) | StackOp::SliceNe(n) => [*n as u64, 0, 0],
        StackOp::CheckedFusedAddrGetSliceLoad32(a, b, _)
        | StackOp::CheckedFusedAddrGetSliceStore32(a, b, _)
        | StackOp::CheckedFusedAddrGetSliceLoad32F(a, b, _)
        | StackOp::CheckedFusedAddrGetSliceStore32F(a, b, _) => [*a as u64, *b as u64, 0],
        StackOp::CheckedFusedTeeSliceStore32(n, s, i, _) => [*n as u64, *s as u64, *i as u64],
        // The F tee target is a byte offset, as for FusedTeeSliceStore32F.
        StackOp::CheckedFusedTeeSliceStore32F(n, s, i, _) => [(*n as u64) * 8, *s as u64, *i as u64],
        StackOp::CheckedFusedLocalArrayLoad32(s, i, n, _)
        | StackOp::CheckedFusedLocalArrayStore32(s, i, n, _)
        | StackOp::CheckedFusedLocalArrayLoad32F(s, i, n, _)
        | StackOp::CheckedFusedLocalArrayStore32F(s, i, n, _) => [*s as u64, *i as u64, *n as u64],
        StackOp::CheckedSliceIndexAddr(size, _) => [*size as u64, 0, 0],
        StackOp::CheckedArrayIndexAddr(n, size, _) => [*n as u64, *size as u64, 0],
        StackOp::Jump(off) | StackOp::JumpIfZero(off) | StackOp::JumpIfNotZero(off) => {
            [*off as i64 as u64, 0, 0]
        }
        // Call: imm[0]=func_idx, imm[1]=(nargs | preserve<<8), imm[2]=current_func_idx
        StackOp::Call {
            func,
            args,
            preserve,
        } => {
            let packed = (*args as u64) | ((*preserve as u64) << 8);
            [*func as u64, packed, func_idx as u64]
        }
        StackOp::CallExtern {
            globals_offset,
            args,
            ret,
        } => [
            *globals_offset as i64 as u64,
            (*args as u64) | ((ret.encode() as u64) << 8),
            0,
        ],
        StackOp::CallIndirect { args } => [*args as u64, func_idx as u64, 0],
        StackOp::CallClosure { args } => [*args as u64, func_idx as u64, 0],
        // Fused instructions
        StackOp::FusedGetGetIAdd(a, b)
        | StackOp::FusedGetGetILt(a, b)
        | StackOp::FusedAddrGetSliceLoad32(a, b)
        | StackOp::FusedAddrGetSliceStore32(a, b)
        | StackOp::FusedLocalArrayLoad32(a, b)
        | StackOp::FusedLocalArrayStore32(a, b) => [*a as u64, *b as u64, 0],
        StackOp::FusedGetSet(a, b) => [*a as u64, *b as u64, 0],
        StackOp::FusedAddrLoad32Off(s, o) => [*s as u64, *o as i64 as u64, 0],
        StackOp::FusedAddrLoad32OffSet(s, o, d) => [*s as u64, *o as i64 as u64, *d as u64],
        StackOp::FusedAddrImmGetStore32(s, o, src) => [*s as u64, *o as i64 as u64, *src as u64],
        StackOp::FusedGetGetFAddSet(a, b, d)
        | StackOp::FusedGetGetFSubSet(a, b, d)
        | StackOp::FusedGetGetFMulSet(a, b, d)
        | StackOp::FusedGetGetFDivSet(a, b, d)
        | StackOp::FusedGetGetIAddSet(a, b, d)
        | StackOp::FusedGetGetISubSet(a, b, d)
        | StackOp::FusedGetGetIMulSet(a, b, d) => [*a as u64, *b as u64, *d as u64],
        StackOp::FusedFieldCopy32(s, src, dst) => {
            [*s as u64, *src as i64 as u64, *dst as i64 as u64]
        }
        StackOp::FusedTeeSliceStore32(n, s, idx) => [*n as u64, *s as u64, *idx as u64],
        StackOp::FusedGetAddImmSet(s, v, d) => [*s as u64, *v as i64 as u64, *d as u64],
        StackOp::FusedGetGetILtJumpIfZero(a, b, off) => [*a as u64, *b as u64, *off as i64 as u64],
        StackOp::FusedBoundsCheck1JumpIfZero(p, off) => {
            let mut out = pack_u8_imms(p);
            out[2] = *off as i64 as u64;
            out
        }
        StackOp::FusedBoundsCheck2JumpIfZero(p, off) => {
            let mut out = pack_u8_imms(p);
            out[2] = *off as i64 as u64;
            out
        }
        StackOp::FusedBoundsCheck3JumpIfZero(p, off) => {
            let mut out = pack_u8_imms(p);
            out[2] = *off as i64 as u64;
            out
        }
        StackOp::FusedBoundsCheck4JumpIfZero(p, off) => {
            let mut out = pack_u8_imms(p);
            out[2] = *off as i64 as u64;
            out
        }
        StackOp::FusedBoundsCheck5JumpIfZero(p, off) => {
            let mut out = pack_u8_imms(p);
            out[2] = *off as i64 as u64;
            out
        }
        StackOp::FusedBoundsCheck6JumpIfZero(p, off) => {
            let mut out = pack_u8_imms(p);
            out[2] = *off as i64 as u64;
            out
        }
        StackOp::FusedBoundsCheck7JumpIfZero(p, off) => {
            let mut out = pack_u8_imms(p);
            out[2] = *off as i64 as u64;
            out
        }
        StackOp::FusedBoundsCheck8JumpIfZero(p, off) => {
            let mut out = pack_u8_imms(p);
            out[2] = *off as i64 as u64;
            out
        }
        StackOp::FusedConstSet(v, n) => [*v as u64, *n as u64, 0],
        StackOp::FusedF32ConstSet(v, n) => [f32::to_bits(*v) as u64, *n as u64, 0],

        // === Float-window ops ===
        //
        // For F ops that load a 32-bit float out of a `locals[n]` slot, we
        // pre-multiply the local index by 8 (the u64 stride of locals[])
        // and store it as a byte offset in imm[0]. This lets the handler
        // emit a single `ldr s, [locals, byte_off]` with no scale —
        // aarch64's register-indexed `ldr s, [base, idx, lsl #SCALE]` form
        // requires SCALE=2 to match 4-byte strides, but we need stride 8
        // to reach the next u64 slot, so without pre-shifting the
        // compiler has to emit an extra `lsl x, x, #3`. Pre-shifting
        // eliminates one instruction per handler call on every f32
        // `locals[]` access in the hot loop.
        //
        // The shifted form only applies to F variants that dereference
        // `locals + imm` as `*(float*)`. F variants that reuse int-style
        // handlers (FusedAddrGetSliceLoad32F et al.) keep the plain
        // unshifted local-index encoding because their inner loads
        // already fold the lsl via u64 addressing.
        StackOp::F32ConstF(v) => [f32::to_bits(*v) as u64, 0, 0],
        StackOp::LocalGetF(n) | StackOp::LocalSetF(n) | StackOp::LocalTeeF(n) => {
            [(*n as u64) * 8, 0, 0]
        }
        StackOp::LoadF32OffF(o) | StackOp::StoreF32OffF(o) => [*o as i64 as u64, 0, 0],
        StackOp::FusedGetGetFAddF(a, b)
        | StackOp::FusedGetGetFSubF(a, b)
        | StackOp::FusedGetGetFMulF(a, b) => [(*a as u64) * 8, (*b as u64) * 8, 0],
        StackOp::FusedAddrGetSliceLoad32F(a, b)
        | StackOp::FusedAddrGetSliceStore32F(a, b)
        | StackOp::FusedLocalArrayLoad32F(a, b)
        | StackOp::FusedLocalArrayStore32F(a, b) => [*a as u64, *b as u64, 0],
        StackOp::FusedGetFMulF(a) | StackOp::FusedGetFAddF(a) | StackOp::FusedGetFSubF(a) => {
            [(*a as u64) * 8, 0, 0]
        }
        StackOp::FusedFMulFAddSetF(dst) | StackOp::FusedFMulFSubSetF(dst) => {
            [(*dst as u64) * 8, 0, 0]
        }
        StackOp::FusedGetGetFMulFAddF(a, b) | StackOp::FusedGetGetFMulFSubF(a, b) => {
            [(*a as u64) * 8, (*b as u64) * 8, 0]
        }
        StackOp::FusedGetGetFMulSum2F(p, mask) => pack_u8_imms_with_tail(p, *mask),
        StackOp::FusedGetGetFMulSum3F(p, mask) => pack_u8_imms_with_tail(p, *mask),
        StackOp::FusedGetGetFMulSum4F(p, mask) => pack_u8_imms_with_tail(p, *mask),
        StackOp::FusedGetGetFMulSum5F(p, mask) => pack_u8_imms_with_tail(p, *mask),
        StackOp::FusedGetGetFMulSum6F(p, mask) => pack_u8_imms_with_tail(p, *mask),
        StackOp::FusedGetGetFMulSum7F(p, mask) => pack_u8_imms_with_tail(p, *mask),
        StackOp::FusedGetGetFMulSum8F(p, mask) => pack_u8_imms_with_tail(p, *mask),
        StackOp::FusedGetAddrFMulFAddF(a, s, o) | StackOp::FusedGetAddrFMulFSubF(a, s, o) => {
            [(*a as u64) * 8, *s as u64, *o as i64 as u64]
        }
        StackOp::FusedAddrLoad32OffF(s, o) => [*s as u64, *o as i64 as u64, 0],
        StackOp::FusedGetSetF(src, dst) => pack_u8_imms(&[*src, *dst]),
        StackOp::FusedGetSet2F(p) => pack_u8_imms(p),
        StackOp::FusedGetSet3F(p) => pack_u8_imms(p),
        StackOp::FusedGetSet4F(p) => pack_u8_imms(p),
        StackOp::FusedGetSet5F(p) => pack_u8_imms(p),
        StackOp::FusedGetSet6F(p) => pack_u8_imms(p),
        StackOp::FusedGetSet7F(p) => pack_u8_imms(p),
        StackOp::FusedGetSet8F(p) => pack_u8_imms(p),
        // imm[0] is the byte offset into locals[] for the tee target
        // (pre-shifted — see the note on LocalGetF above). imm[1] is the
        // slot holding the slice fat pointer; still a u64 index because
        // the handler loads it via `locals[imm[1]]` which folds the lsl.
        // imm[2] is the local index of the element index, also u64.
        StackOp::FusedTeeSliceStore32F(n, s, i) => [(*n as u64) * 8, *s as u64, *i as u64],
        StackOp::FusedF32ConstFGtJumpIfZeroF(v, off) => {
            [f32::to_bits(*v) as u64, *off as i64 as u64, 0]
        }
        StackOp::FusedGetF32ConstFGtJumpIfZeroF(n, v, off) => {
            [(*n as u64) * 8, f32::to_bits(*v) as u64, *off as i64 as u64]
        }
        // === Double-window (D) ops ===
        // f64 const: imm[0] is the f64 bit pattern. Local indices are
        // pre-shifted to byte offsets so the handler emits `ldr d` with
        // no scale (locals[] has 8-byte stride, same as the f32 path).
        StackOp::F64ConstD(v) => [f64::to_bits(*v), 0, 0],
        StackOp::LocalGetD(n) | StackOp::LocalSetD(n) | StackOp::LocalTeeD(n) => {
            [(*n as u64) * 8, 0, 0]
        }
        StackOp::LoadF64OffD(o) | StackOp::StoreF64OffD(o) => [*o as i64 as u64, 0, 0],
        // Double-window fused ops. get_get_dmul* carry two pre-shifted byte
        // offsets; the sum/get-set chains carry raw u8 local indices (the
        // handler shifts them); the compare-jumps carry an f64 const + off.
        StackOp::FusedGetGetDMulD(a, b)
        | StackOp::FusedGetGetDMulDAddD(a, b)
        | StackOp::FusedGetGetDMulDSubD(a, b) => [(*a as u64) * 8, (*b as u64) * 8, 0],
        StackOp::FusedGetGetDMulSum2D(p, mask) => pack_u8_imms_with_tail(p, *mask),
        StackOp::FusedGetGetDMulSum3D(p, mask) => pack_u8_imms_with_tail(p, *mask),
        StackOp::FusedGetGetDMulSum4D(p, mask) => pack_u8_imms_with_tail(p, *mask),
        StackOp::FusedGetGetDMulSum5D(p, mask) => pack_u8_imms_with_tail(p, *mask),
        StackOp::FusedGetGetDMulSum6D(p, mask) => pack_u8_imms_with_tail(p, *mask),
        StackOp::FusedGetGetDMulSum7D(p, mask) => pack_u8_imms_with_tail(p, *mask),
        StackOp::FusedGetGetDMulSum8D(p, mask) => pack_u8_imms_with_tail(p, *mask),
        StackOp::FusedGetSetD(src, dst) => pack_u8_imms(&[*src, *dst]),
        StackOp::FusedGetSet2D(p) => pack_u8_imms(p),
        StackOp::FusedGetSet3D(p) => pack_u8_imms(p),
        StackOp::FusedGetSet4D(p) => pack_u8_imms(p),
        StackOp::FusedGetSet5D(p) => pack_u8_imms(p),
        StackOp::FusedGetSet6D(p) => pack_u8_imms(p),
        StackOp::FusedGetSet7D(p) => pack_u8_imms(p),
        StackOp::FusedGetSet8D(p) => pack_u8_imms(p),
        StackOp::FusedF64ConstDGtJumpIfZeroD(v, off) => {
            [f64::to_bits(*v), *off as i64 as u64, 0]
        }
        StackOp::FusedGetF64ConstDGtJumpIfZeroD(n, v, off) => {
            [(*n as u64) * 8, f64::to_bits(*v), *off as i64 as u64]
        }
        // f32x4 ops name their destination frame slot.
        StackOp::F32x4Add(d)
        | StackOp::F32x4Sub(d)
        | StackOp::F32x4Mul(d)
        | StackOp::F32x4Div(d)
        | StackOp::F32x4Neg(d)
        | StackOp::F32x4Build(d)
        | StackOp::F32x4Splat(d) => [*d as u64, 0, 0],
        StackOp::F32x4Add3(a, b, d)
        | StackOp::F32x4Sub3(a, b, d)
        | StackOp::F32x4Mul3(a, b, d)
        | StackOp::F32x4Div3(a, b, d) => [*a as u64, *b as u64, *d as u64],
        StackOp::F32x4Neg2(a, d) => [*a as u64, *d as u64, 0],
        // imm[2] packs c in the low 32 bits, dst in the high 32 bits.
        StackOp::F32x4MulAddSet(a, b, c, d) | StackOp::F32x4MulSubSet(a, b, c, d) => {
            [*a as u64, *b as u64, (*c as u64) | ((*d as u64) << 32)]
        }

        _ => [0, 0, 0],
    }
}

/// Convert a StackProgram to C instruction format and run it.
/// Like `run`, but returns what stopped the program, as the CLI prints it
/// after `trap: ` ("index out of bounds at file.lyte:3:5"), or `None`.
pub fn run_reporting_trap(program: &StackProgram) -> Option<String> {
    if !program.has_entry() {
        return None;
    }
    let mut backend = StackBackend::new(program);
    let mut owned_globals: Vec<u8> = vec![0u8; program.globals_size];
    backend.call_entry(program.entry, owned_globals.as_mut_ptr());
    if backend.ctx.error.is_null() {
        return None;
    }
    let msg = unsafe { std::ffi::CStr::from_ptr(backend.ctx.error) }.to_string_lossy();
    Some(crate::cancel::trap_text(&msg, backend.check_sites.get(backend.trap_site())))
}

pub fn run(program: &StackProgram) -> i64 {
    // Nothing to run: no entry point was resolved at compile time, so
    // program.entry is a meaningless default.
    if !program.has_entry() {
        return 0;
    }
    let mut backend = StackBackend::new(program);
    let mut owned_globals: Vec<u8> = vec![0u8; program.globals_size];
    backend.call_entry(program.entry, owned_globals.as_mut_ptr())
}

/// A persistent stack interpreter backend.
///
/// Holds the pre-built C instruction arrays, function metadata, and all
/// runtime stacks on the heap so the embedding host can call entry points
/// repeatedly without re-allocating. Globals are passed per-call so a
/// single backend can drive multiple independent globals buffers.
///
/// Pin-in-place semantics: once built, the struct must not move — `ctx`
/// holds raw pointers into the backend's own vectors. The FFI layer boxes
/// it (via `Box<LyteProgram>`) which keeps the address stable.
pub struct StackBackend {
    // Owned program data. The inner Vec<Instruction> never resizes after
    // construction, so the raw pointers stored in `func_metas` stay valid.
    _c_instructions: Vec<Vec<Instruction>>,
    /// Per function, each instruction's check site (see `trap_site`).
    op_sites: Vec<Vec<Option<u32>>>,
    check_sites: crate::cancel::CheckSites,
    func_metas: Vec<FuncMeta>,
    call_stack: Vec<CallFrame>,
    operand_stack: Vec<u64>,
    frame_stack: Vec<u64>,
    float_stack: Vec<f32>,
    double_stack: Vec<f64>,
    ctx: Ctx,
}

impl StackBackend {
    pub fn new(program: &StackProgram) -> Self {
        let mut c_instructions: Vec<Vec<Instruction>> = Vec::with_capacity(program.functions.len());
        for (fi, func) in program.functions.iter().enumerate() {
            let mut instrs: Vec<Instruction> = Vec::with_capacity(func.ops.len() + 1);
            for op in func.ops.iter() {
                instrs.push(Instruction {
                    handler: handler_for(op),
                    imm: encode_imm(op, fi as u32),
                });
            }
            instrs.push(Instruction {
                handler: op_halt as *const (),
                imm: [0, 0, 0],
            });
            c_instructions.push(instrs);
        }

        let mut func_metas: Vec<FuncMeta> = Vec::with_capacity(program.functions.len());
        for (i, func) in program.functions.iter().enumerate() {
            func_metas.push(FuncMeta {
                code: c_instructions[i].as_mut_ptr(),
                local_count: func.local_count as u32,
                local_memory: func.local_memory,
                param_count: func.param_count as u32,
            });
        }

        let mut call_stack: Vec<CallFrame> = (0..4096)
            .map(|_| CallFrame {
                return_pc: std::ptr::null_mut(),
                saved_locals: std::ptr::null_mut(),
                func_idx: 0,
                saved_frame_size: 0,
            })
            .collect();
        let mut operand_stack: Vec<u64> = vec![0u64; 64 * 1024];
        let frame_stack_cap: usize = FRAME_STACK_CAP;
        let mut frame_stack: Vec<u64> = vec![0u64; frame_stack_cap];
        let float_stack_cap: usize = 64 * 1024;
        let mut float_stack: Vec<f32> = vec![0.0f32; float_stack_cap];
        let double_stack_cap: usize = 64 * 1024;
        let mut double_stack: Vec<f64> = vec![0.0f64; double_stack_cap];

        let ctx = Ctx {
            call_stack: call_stack.as_mut_ptr(),
            call_depth: 0,
            call_stack_cap: 4096,
            functions: func_metas.as_mut_ptr(),
            func_count: func_metas.len() as u32,
            globals: std::ptr::null_mut(),
            frame_stack: frame_stack.as_mut_ptr(),
            frame_stack_size: 0,
            frame_stack_cap,
            stack_base: operand_stack.as_mut_ptr(),
            float_stack: float_stack.as_mut_ptr(),
            float_stack_cap,
            double_stack: double_stack.as_mut_ptr(),
            double_stack_cap,
            closure_ptr: 0,
            result: 0,
            done: 0,
            error: std::ptr::null(),
            cancel_callback: None,
            cancel_userdata: std::ptr::null_mut(),
            cancel_counter: crate::cancel::CANCEL_CHECK_INTERVAL,
            cancelled: false,
            trap_reason: crate::cancel::TRAP_NONE,
            trap_pc: std::ptr::null(),
        };

        // Each instruction's check site, if it's a runtime check (see
        // `StackOp::check_site`): instruction i is op i.
        let op_sites = program
            .functions
            .iter()
            .map(|f| f.ops.iter().map(|op| op.check_site()).collect())
            .collect();

        Self {
            _c_instructions: c_instructions,
            op_sites,
            check_sites: program.check_sites.clone(),
            func_metas,
            call_stack,
            operand_stack,
            frame_stack,
            float_stack,
            double_stack,
            ctx,
        }
    }

    /// Set a cancel callback that the C interp will poll at backward jumps.
    /// If it returns true, `call_entry` exits early and `cancelled()` is true.
    pub fn set_cancel_callback(
        &mut self,
        callback: Option<unsafe extern "C" fn(*mut u8) -> bool>,
        user_data: *mut u8,
    ) {
        self.ctx.cancel_callback = callback;
        self.ctx.cancel_userdata = user_data;
    }

    /// True if the most recent `call_entry` exited via cancellation.
    pub fn cancelled(&self) -> bool {
        self.ctx.cancelled
    }

    /// Structural trap reason from the most recent `call_entry`. Matches
    /// the TRAP_* constants in `crate::cancel` so the host can handle
    /// this value the same way as `read_trap_reason()` on JIT/LLVM.
    pub fn trap_reason(&self) -> u32 {
        self.ctx.trap_reason
    }

    /// For a failed bounds or `require` check in the most recent
    /// `call_entry`, the check's site: its index in the program's
    /// `check_sites`.
    pub fn trap_site(&self) -> Option<u32> {
        let pc = self.ctx.trap_pc;
        if pc.is_null() {
            return None;
        }
        self._c_instructions.iter().zip(&self.op_sites).find_map(|(instrs, sites)| {
            let range = instrs.as_ptr_range();
            if !range.contains(&pc) {
                return None;
            }
            let i = (pc as usize - range.start as usize) / std::mem::size_of::<Instruction>();
            sites.get(i).copied().flatten()
        })
    }

    /// The program's check locations, indexed by `trap_site`.
    pub fn check_sites(&self) -> &crate::cancel::CheckSites {
        &self.check_sites
    }

    /// Run `entry_func` with the given external globals buffer.
    /// The globals buffer must remain valid for the duration of the call.
    pub fn call_entry(&mut self, entry_func: u32, external_globals: *mut u8) -> i64 {
        self.ctx.globals = external_globals;
        let result = unsafe { stack_interp_run(&mut self.ctx, entry_func) };
        if !self.ctx.error.is_null() {
            let msg = unsafe { std::ffi::CStr::from_ptr(self.ctx.error) }.to_string_lossy();
            let loc = self.check_sites.get(self.trap_site());
            eprintln!("trap: {}", crate::cancel::trap_text(&msg, loc));
        }
        // Suppress unused warnings: these fields exist to keep the
        // buffers referenced by `ctx` alive.
        let _ = (
            &self.func_metas,
            &self.call_stack,
            &self.operand_stack,
            &self.frame_stack,
            &self.float_stack,
            &self.double_stack,
        );
        result
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::stack_ir::{StackFunction, StackOp};

    #[test]
    fn test_i32_ops_wrap() {
        for (program, expected) in crate::stack_ir::int_wrap_cases(true) {
            assert_eq!(run(&program), expected, "{:?}", program.functions[0].ops);
        }
    }

    #[test]
    fn test_infinite_loop_cancels() {
        // Tight backward jump — the C interp's POLL_CANCEL fires after
        // CANCEL_CHECK_INTERVAL iterations and the callback aborts.
        let mut func = StackFunction::new("entry");
        func.emit(StackOp::Jump(-1));

        let mut program = StackProgram::new();
        program.entry = program.add_function(func);

        let mut backend = StackBackend::new(&program);
        let mut globals: Vec<u8> = vec![0u8; program.globals_size.max(1)];

        unsafe extern "C" fn always_cancel(_user_data: *mut u8) -> bool {
            true
        }
        backend.set_cancel_callback(Some(always_cancel), std::ptr::null_mut());

        backend.call_entry(program.entry, globals.as_mut_ptr());
        assert!(
            backend.cancelled(),
            "expected the C interp's infinite loop to be cancelled"
        );
        assert_eq!(
            backend.trap_reason(),
            crate::cancel::TRAP_CANCELLED,
            "cancel callback should surface as TRAP_CANCELLED"
        );
    }

    #[test]
    fn test_assert_failure_surfaces_trap_reason() {
        // `0 debug.assert` fires the assertion trap. The bridge should
        // expose it as TRAP_ASSERTION_FAILED instead of only printing to
        // stderr — this is the iOS gap vs. the LLVM/JIT path.
        let mut func = StackFunction::new("entry");
        func.emit(StackOp::I64Const(0));
        func.emit(StackOp::Assert);
        func.local_count = 3; // min scalar slots used by enter_function

        let mut program = StackProgram::new();
        program.entry = program.add_function(func);

        let mut backend = StackBackend::new(&program);
        let mut globals: Vec<u8> = vec![0u8; program.globals_size.max(1)];
        backend.call_entry(program.entry, globals.as_mut_ptr());

        assert!(
            !backend.cancelled(),
            "assertion trap is not a cancellation"
        );
        assert_eq!(
            backend.trap_reason(),
            crate::cancel::TRAP_ASSERTION_FAILED,
            "failed debug.assert should surface as TRAP_ASSERTION_FAILED"
        );
    }
}
