#ifndef LYTE_H
#define LYTE_H

#include <stdbool.h>
#include <stddef.h>
#include <stdint.h>

#ifdef __cplusplus
extern "C" {
#endif

// ============ Opaque handles ============

typedef struct LyteCompiler LyteCompiler;
typedef struct LyteProgram LyteProgram;

/// Cancel callback type. Return true to cancel execution.
typedef bool (*lyte_cancel_fn)(void* user_data);

/// Print callback type. Called with the text to display.
/// text is NOT null-terminated; use length to determine the extent.
typedef void (*lyte_print_fn)(const char* text, size_t length, void* user_data);


// ============ Compiler ============

/// Create a new compiler instance with the given entry point names.
/// Pass NULL/0 to default to a single "main" entry point.
LyteCompiler* lyte_compiler_new(const char** entry_points, size_t count);

/// Free a compiler instance.
void lyte_compiler_free(LyteCompiler* compiler);

/// Returns true if an internal compiler error (panic) occurred.
bool lyte_compiler_had_ice(const LyteCompiler* compiler);

/// Get the last error message, or NULL if no error.
/// Error messages include file, line, column, and description
/// (e.g. "node.lyte:4:5: expected Rparen, got Lbrace").
/// Multiple errors are separated by newlines.
const char* lyte_compiler_get_error(const LyteCompiler* compiler);

/// Add source code to the compiler. May be called multiple times
/// to add multiple files. Returns true on success.
bool lyte_compiler_add_source(LyteCompiler* compiler, const char* source, const char* filename);

/// Add trusted prelude source code to the compiler.
/// The prelude is allowed to use `assume` statements (like the stdlib).
/// Line numbers in the prelude are independent of the main source.
/// Call before lyte_compiler_add_source. Returns true on success.
bool lyte_compiler_add_prelude(LyteCompiler* compiler, const char* source);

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
bool lyte_compiler_add_host_global(LyteCompiler* compiler, const char* name);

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
bool lyte_compiler_set_init_entry(LyteCompiler* compiler, const char* name);

/// Choose whether an array index the safety checker can't prove in bounds
/// gets a runtime bounds check (`enabled`) or is a compile error (the
/// default). A failed check stops the call like a failed assert. Proven
/// indices get no check. A `require` clause the checker can't prove at a
/// call is checked on entry to the function instead, and an integer divisor
/// it can't prove non-zero is checked before the division ("division by
/// zero"). Call before lyte_compiler_check or lyte_compiler_compile.
/// Returns true on success.
bool lyte_compiler_set_dynamic_checks(LyteCompiler* compiler, bool enabled);

/// Parse and type-check (including safety checks) all added source,
/// without specializing or invoking any backend. Useful for fast
/// validation in editors. Returns true on success; on failure, the
/// error message is available via lyte_compiler_get_error.
bool lyte_compiler_check(LyteCompiler* compiler);

/// Parse, type-check, specialize, and compile all added source into
/// a LyteProgram (auto-selects JIT or VM backend).
/// Returns NULL on error. Caller must free with lyte_program_free.
LyteProgram* lyte_compiler_compile(LyteCompiler* compiler);

// ============ Program ============

/// Free a compiled program.
void lyte_program_free(LyteProgram* program);

/// Get the size in bytes of the globals buffer. It includes space the
/// library reserves for cancellation and trap state, so it's never 0, even
/// for a program with no globals. Allocate buffers with lyte_globals_alloc.
size_t lyte_program_get_globals_size(const LyteProgram* program);

/// Get the number of global variables.
size_t lyte_program_get_globals_count(const LyteProgram* program);

/// Get the name of a global variable by index.
const char* lyte_program_get_global_name(const LyteProgram* program, size_t index);

/// Get the byte offset of a global variable within the globals buffer.
size_t lyte_program_get_global_offset(const LyteProgram* program, size_t index);

/// Get the size in bytes of a global variable.
size_t lyte_program_get_global_size(const LyteProgram* program, size_t index);

/// Get the type of a global variable as a string.
const char* lyte_program_get_global_type(const LyteProgram* program, size_t index);

/// Returns true if the global at this index is an extern function.
/// Extern functions are declared in lyte source with `extern fn name(params) -> ret`
/// and must be bound by the host before execution using lyte_globals_bind_extern.
bool lyte_program_get_global_is_extern(const LyteProgram* program, size_t index);

/// Set a cancel callback. Called approximately every 1024 backward jumps.
/// If it returns true, execution is cancelled. Pass NULL to disable.
void lyte_program_set_cancel_callback(LyteProgram* program, lyte_cancel_fn callback, void* user_data);

/// Set a print callback. When set, all print/println/putc output from
/// lyte scripts is routed through this callback instead of stdout.
/// Pass NULL to restore default stdout behavior.
void lyte_program_set_print_callback(LyteProgram* program, lyte_print_fn callback, void* user_data);

// ============ Entry point invocation ============

/// Returns true if the entry point at the given index was defined in the
/// compiled source. Entry points are optional: a requested name that the
/// source doesn't define is simply not compiled, and it's up to the caller
/// to decide whether that's an error.
bool lyte_program_has_entry_point(const LyteProgram* program, size_t entry_point);

/// Call an entry point by index with an external globals buffer.
/// The index corresponds to the order of entry points passed to lyte_compiler_new.
/// The buffer must be at least lyte_program_get_globals_size() bytes.
/// Returns true on success, false if cancelled, error, invalid index, or if
/// the entry point wasn't defined in the source.
/// On JIT backends, Lyte locals live on the calling thread's stack. The
/// compiler allows stack frames up to 1 MB, so call from a thread with a
/// stack larger than that, plus headroom for nested calls. A secondary
/// pthread's 512 KB default on macOS is not enough.
bool lyte_entry_point_call(LyteProgram* program, size_t entry_point, uint8_t* globals);

// ============ Globals helpers ============

/// After lyte_entry_point_call returns false: why the last call on
/// `globals` stopped, as a message ("cancelled", "index out of bounds",
/// "require clause failed", ...), or NULL if it didn't trap. For a failed
/// bounds or `require` check (with dynamic checks), *line and *column get
/// the check's source location; otherwise they're set to 0. `line` and
/// `column` may be NULL. The message is a static string: don't free it.
/// Call it after the call returns and before calling the program on
/// `globals` again, not while a call on `globals` is running.
const char* lyte_program_get_trap(const LyteProgram* program, const uint8_t* globals,
                                  uint32_t* line, uint32_t* column);

/// Bind an external buffer to a global slice variable.
/// Writes the data pointer and length into the globals buffer at the given offset.
/// The offset should come from lyte_program_get_global_offset for a slice-typed global.
/// The caller must ensure the buffer remains valid for the lifetime of the program execution.
void lyte_globals_bind_slice(uint8_t* globals, size_t offset, const void* data, int32_t len);

/// Bind a host function to an extern function slot in the globals buffer.
/// The offset should come from lyte_program_get_global_offset for an extern function.
/// The host function must use C calling conventions with a prepended void* context parameter.
/// For example, `extern fn foo(i32) -> f32` expects: float (*)(void* ctx, int32_t)
/// Parameters may be bool, i32, f32, f64, a slice or a reference (a thin pointer).
/// A slice parameter expands to a data pointer followed by an int32_t length:
/// `extern fn send(buf: [i8]) -> bool` expects: bool (*)(void* ctx, const int8_t* data, int32_t len)
/// Scalar results (bool, i32, f32, f64) are returned by value. Every other
/// result is written through a trailing output pointer and the function
/// returns void. The pointer is 16-byte aligned and the layout is the Lyte
/// layout with no padding:
///   tuple/struct/array: `extern fn pair() -> (i32, i32)` expects: void (*)(void* ctx, int32_t* out)
///   enum (i32 discriminant): `extern fn mode() -> Mode` expects: void (*)(void* ctx, int32_t* out)
///   f32x4 (four floats): `extern fn vec() -> f32x4` expects: void (*)(void* ctx, float* out)
/// This rule is identical on every backend (JIT, LLVM, VM, stack).
/// Pass NULL for context if the function doesn't need state.
void lyte_globals_bind_extern(uint8_t* globals, size_t offset, const void* func_ptr, void* context);

/// Allocate a zeroed globals buffer of the correct size.
/// Caller must free with lyte_globals_free().
uint8_t* lyte_globals_alloc(const LyteProgram* program);

/// Free a globals buffer allocated by lyte_globals_alloc.
void lyte_globals_free(uint8_t* globals, size_t size);

#ifdef __cplusplus
}
#endif

#endif // LYTE_H
