import CLyte
import Foundation

/// A Swift wrapper around the lyte compiler.
public final class LyteCompiler {
    private let handle: OpaquePointer
    private let entryPointNames: [String]

    /// Create a compiler with the given entry point names.
    /// Pass an empty array to default to ["main"].
    public init(entryPoints: [String] = []) {
        self.entryPointNames = entryPoints.isEmpty ? ["main"] : entryPoints
        if entryPoints.isEmpty {
            handle = lyte_compiler_new(nil, 0)
        } else {
            let cNames = entryPoints.map { strdup($0)! }
            defer { cNames.forEach { free($0) } }
            var ptrs = cNames.map { UnsafePointer($0) as UnsafePointer<CChar>? }
            handle = ptrs.withUnsafeMutableBufferPointer { buf in
                lyte_compiler_new(
                    buf.baseAddress!.withMemoryRebound(to: UnsafePointer<CChar>?.self, capacity: buf.count) { $0 },
                    buf.count
                )
            }
        }
    }

    deinit {
        lyte_compiler_free(handle)
    }

    /// The last error message, or nil.
    public var lastError: String? {
        guard let cStr = lyte_compiler_get_error(handle) else { return nil }
        return String(cString: cStr)
    }

    /// Whether an array index the safety checker can't prove in bounds gets a
    /// runtime bounds check (`true`) or is a compile error (`false`, the
    /// default). Proven indices get no check. With dynamic checks, a
    /// `require` clause the checker can't prove at a call is checked on entry
    /// to the function, and an integer divisor it can't prove non-zero is
    /// checked before the division. A failed check stops the call:
    /// `EntryPoint.call` returns false and `Program.lastTrap(globals:)` says
    /// why and where. Set before calling `compile`.
    public var dynamicChecks: Bool = false {
        didSet {
            _ = lyte_compiler_set_dynamic_checks(handle, dynamicChecks)
        }
    }

    /// Add source code to the compiler. May be called multiple times.
    @discardableResult
    public func addSource(_ source: String, filename: String = "<string>") throws -> Bool {
        let ok = source.withCString { src in
            filename.withCString { file in
                lyte_compiler_add_source(handle, src, file)
            }
        }
        if !ok { throw LyteError(message: lastError ?? "parse error") }
        return true
    }

    /// Parse, type-check, specialize, and compile all added source.
    /// Auto-selects JIT or VM backend.
    public func compile() throws -> Program {
        guard let ptr = lyte_compiler_compile(handle) else {
            throw LyteError(message: lastError ?? "compilation error")
        }
        return Program(handle: ptr, entryPointNames: entryPointNames)
    }

    /// Convenience: add source and compile in one call.
    public func compile(source: String, filename: String = "<string>") throws -> Program {
        try addSource(source, filename: filename)
        return try compile()
    }
}

/// Information about a global variable in a compiled program.
public struct GlobalVariable {
    public let name: String
    public let offset: Int
    public let size: Int
    public let type: String
}

/// Why a call on a globals buffer stopped, from `Program.lastTrap(globals:)`.
public struct Trap: Equatable, CustomStringConvertible {
    /// The reason: "cancelled", "call stack overflow", "assertion failed",
    /// "index out of bounds", "require clause failed", "division by zero", ...
    public let message: String
    /// For a failed bounds or `require` check (with dynamic checks), the
    /// check's source line and column; otherwise 0.
    public let line: Int
    public let column: Int

    public var description: String {
        line == 0 ? message : "\(message) at \(line):\(column)"
    }
}

/// A compiled lyte program, ready to execute.
public final class Program {
    let handle: OpaquePointer
    private let entryPointNames: [String]

    init(handle: OpaquePointer, entryPointNames: [String]) {
        self.handle = handle
        self.entryPointNames = entryPointNames
    }

    deinit {
        lyte_program_free(handle)
    }

    /// Size of the globals buffer in bytes. It includes space the library
    /// reserves for cancellation and trap state, so it's never 0.
    public var globalsSize: Int {
        lyte_program_get_globals_size(handle)
    }

    /// Global variable metadata.
    public var globals: [GlobalVariable] {
        let count = lyte_program_get_globals_count(handle)
        var result: [GlobalVariable] = []
        for i in 0..<count {
            guard let nameCStr = lyte_program_get_global_name(handle, i),
                  let typeCStr = lyte_program_get_global_type(handle, i) else { continue }
            result.append(GlobalVariable(
                name: String(cString: nameCStr),
                offset: lyte_program_get_global_offset(handle, i),
                size: lyte_program_get_global_size(handle, i),
                type: String(cString: typeCStr)
            ))
        }
        return result
    }

    /// Find a global variable by name.
    public func global(named name: String) -> GlobalVariable? {
        globals.first { $0.name == name }
    }

    /// Look up an entry point by name. Returns nil if it wasn't requested, or
    /// if the source doesn't define it — entry points are optional, so it's up
    /// to the caller to decide whether a missing one is an error.
    public func entryPoint(named name: String) -> EntryPoint? {
        guard let index = entryPointNames.firstIndex(of: name) else { return nil }
        return entryPoint(at: index)
    }

    /// Get an entry point by index (matching the order passed to LyteCompiler.init).
    /// Returns nil if the source doesn't define it.
    public func entryPoint(at index: Int) -> EntryPoint? {
        guard index >= 0 && index < entryPointNames.count else { return nil }
        guard lyte_program_has_entry_point(handle, index) else { return nil }
        return EntryPoint(program: self, index: index)
    }

    /// Set a cancel callback. Called periodically during execution.
    /// If it returns true, execution is cancelled.
    public func setCancelCallback(_ callback: @escaping @convention(c) (UnsafeMutableRawPointer?) -> Bool,
                                   userData: UnsafeMutableRawPointer? = nil) {
        lyte_program_set_cancel_callback(handle, callback, userData)
    }

    /// Set a print callback. When set, all print/println/putc output from
    /// lyte scripts is routed through this callback instead of stdout.
    /// Pass nil to restore default stdout behavior.
    public func setPrintCallback(_ callback: lyte_print_fn?,
                                  userData: UnsafeMutableRawPointer? = nil) {
        lyte_program_set_print_callback(handle, callback, userData)
    }

    /// After `EntryPoint.call` returns false: why the last call on `globals`
    /// stopped, or nil if it didn't trap. For a failed bounds or `require`
    /// check (with `LyteCompiler.dynamicChecks`), `line` and `column` give the
    /// check's source location; otherwise they're 0. The trap is kept in the
    /// globals buffer itself, so a call on another buffer doesn't change it,
    /// a new buffer starts with none, and the next call on `globals` replaces
    /// it. Neither the call nor this takes a lock. Read it on the thread that
    /// made the call, or on another thread once the call has returned: on
    /// most backends, reading it while a call on `globals` runs can report a
    /// torn or partial trap.
    public func lastTrap(globals: UnsafePointer<UInt8>) -> Trap? {
        var line: UInt32 = 0
        var column: UInt32 = 0
        // The message is a static string owned by the library: don't free it.
        guard let cStr = lyte_program_get_trap(handle, globals, &line, &column) else { return nil }
        return Trap(message: String(cString: cStr), line: Int(line), column: Int(column))
    }

    /// After `EntryPoint.call` returns false: why the last call on `globals`
    /// stopped, or nil if it didn't trap. See `lastTrap(globals:)` above.
    public func lastTrap(globals: Globals) -> Trap? {
        lastTrap(globals: UnsafePointer(globals.ptr))
    }

    /// Allocate a zeroed globals buffer.
    public func allocGlobals() -> Globals {
        // Never empty, even for a program with no globals: the buffer also
        // holds the trap state lastTrap(globals:) reads.
        guard let ptr = lyte_globals_alloc(handle) else {
            fatalError("lyte_globals_alloc failed")
        }
        return Globals(ptr: ptr, size: globalsSize)
    }
}

/// An entry point handle for calling compiled functions.
public struct EntryPoint {
    let program: Program
    let index: Int

    /// Call this entry point with the given globals buffer.
    /// Returns true on success, false if it trapped (cancelled, a failed
    /// assert or dynamic check, ...); `Program.lastTrap(globals:)` says why.
    @discardableResult
    public func call(globals: UnsafeMutablePointer<UInt8>) -> Bool {
        lyte_entry_point_call(program.handle, index, globals)
    }

    /// Call this entry point with a Globals object.
    /// Returns true on success, false if it trapped; see `Program.lastTrap(globals:)`.
    @discardableResult
    public func call(globals: Globals) -> Bool {
        lyte_entry_point_call(program.handle, index, globals.ptr)
    }
}

/// A globals buffer for a compiled program.
public final class Globals {
    let ptr: UnsafeMutablePointer<UInt8>
    let size: Int

    init(ptr: UnsafeMutablePointer<UInt8>, size: Int) {
        self.ptr = ptr
        self.size = size
    }

    deinit {
        lyte_globals_free(ptr, size)
    }

    /// Read a value from the globals buffer at the given byte offset.
    public func read<T>(at offset: Int, as type: T.Type) -> T {
        ptr.advanced(by: offset).withMemoryRebound(to: T.self, capacity: 1) { $0.pointee }
    }

    /// Write a value to the globals buffer at the given byte offset.
    public func write<T>(at offset: Int, value: T) {
        ptr.advanced(by: offset).withMemoryRebound(to: T.self, capacity: 1) { $0.pointee = value }
    }

    /// Bind an external buffer to a global slice variable.
    /// The buffer must remain valid for the lifetime of program execution.
    public func bindSlice<T>(at offset: Int, to buffer: UnsafeBufferPointer<T>) {
        lyte_globals_bind_slice(ptr, offset, buffer.baseAddress, Int32(buffer.count))
    }

    /// Bind a mutable buffer to a global slice variable.
    /// The buffer must remain valid for the lifetime of program execution.
    public func bindSlice<T>(at offset: Int, to buffer: UnsafeMutableBufferPointer<T>) {
        lyte_globals_bind_slice(ptr, offset, buffer.baseAddress, Int32(buffer.count))
    }
}

/// An error from the lyte compiler.
public struct LyteError: Error, CustomStringConvertible {
    public let message: String
    public var description: String { message }
}
