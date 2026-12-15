//! The Windows backend: stdin and stdout through kernel32
//! (`plan/terminal.md`, Platform backends). Zig's standard library declares
//! no console call, so the calls are declared here, as the runtime declares
//! its own (`src/runtime/win32.zig`).
//!
//! TODO: Phase 4 adds the console: its modes and code page, and input through
//! `ReadConsoleInputW`. Until then a console on either stream makes a session
//! `error.Unsupported`.

const std = @import("std");
const windows = std.os.windows;

const HANDLE = windows.HANDLE;
const DWORD = windows.DWORD;
const BOOL = windows.BOOL;

pub const Error = error{ Unsupported, ReadFailed, WriteFailed };

/// Where a session reads from, set by `open`.
var input: Input = .none;
/// Where a session writes to, set by `open`; null when the process has no
/// stdout.
var output: ?HANDLE = null;

const Input = union(enum) {
    /// No stdin: a read is the end of input.
    none,
    /// A pipe, ready once `PeekNamedPipe` sees bytes or a writer that has
    /// closed.
    pipe: HANDLE,
    /// A file, or a device such as NUL: always ready.
    file: HANDLE,
};

/// Takes stdin and stdout for a session.
pub fn open() Error!void {
    const in = handle(STD_INPUT_HANDLE);
    const out = handle(STD_OUTPUT_HANDLE);
    if (isConsole(in) or isConsole(out)) return error.Unsupported;
    input = if (in) |h| (if (GetFileType(h) == FILE_TYPE_PIPE) .{ .pipe = h } else .{ .file = h }) else .none;
    output = out;
}

/// Whether a read would return bytes, or the end of input, within `ms`
/// milliseconds; null waits however long it takes. A pipe has no handle to
/// wait on, so it is looked at every millisecond the system's timer allows.
pub fn wait(ms: ?u64) Error!bool {
    const pipe = switch (input) {
        .pipe => |h| h,
        .none, .file => return true,
    };
    const start = now();
    while (true) {
        var available: DWORD = 0;
        if (PeekNamedPipe(pipe, null, 0, null, &available, null) == .FALSE) {
            // A writer that has closed: the read returns the end of input.
            if (windows.GetLastError() == .BROKEN_PIPE) return true;
            return error.ReadFailed;
        }
        if (available != 0) return true;
        if (ms) |limit| if (now() - start >= limit) return false;
        Sleep(1);
    }
}

/// Reads what stdin has, at most `buffer.len` bytes; 0 is the end of input.
pub fn read(buffer: []u8) Error!usize {
    const h = switch (input) {
        .none => return 0,
        .pipe, .file => |h| h,
    };
    var count: DWORD = 0;
    const len: DWORD = @intCast(@min(buffer.len, std.math.maxInt(DWORD)));
    if (ReadFile(h, buffer.ptr, len, &count, null) == .FALSE) {
        return switch (windows.GetLastError()) {
            .BROKEN_PIPE, .HANDLE_EOF => 0,
            else => error.ReadFailed,
        };
    }
    return count;
}

/// A monotonic clock, in milliseconds.
pub fn now() u64 {
    return GetTickCount64();
}

pub fn write(bytes: []const u8) Error!void {
    const h = output orelse return error.WriteFailed;
    if (!writeAll(h, bytes)) return error.WriteFailed;
}

/// Writes `bytes` to stdout as an exit hook may: no allocation, no lock, and
/// nothing to report a failure to.
pub fn writeRaw(bytes: []const u8) void {
    const h = handle(STD_OUTPUT_HANDLE) orelse return;
    _ = writeAll(h, bytes);
}

fn writeAll(h: HANDLE, bytes: []const u8) bool {
    var rest = bytes;
    while (rest.len != 0) {
        var written: DWORD = 0;
        const len: DWORD = @intCast(@min(rest.len, std.math.maxInt(DWORD)));
        if (WriteFile(h, rest.ptr, len, &written, null) == .FALSE or written == 0) return false;
        rest = rest[written..];
    }
    return true;
}

/// A standard handle, or null when the process has none.
fn handle(which: DWORD) ?HANDLE {
    const h = GetStdHandle(which) orelse return null;
    return if (h == windows.INVALID_HANDLE_VALUE) null else h;
}

fn isConsole(h: ?HANDLE) bool {
    var mode: DWORD = 0;
    return if (h) |console| GetConsoleMode(console, &mode) != .FALSE else false;
}

const STD_INPUT_HANDLE: DWORD = @bitCast(@as(i32, -10));
const STD_OUTPUT_HANDLE: DWORD = @bitCast(@as(i32, -11));
const FILE_TYPE_PIPE: DWORD = 3;

extern "kernel32" fn GetStdHandle(nStdHandle: DWORD) callconv(.winapi) ?HANDLE;
extern "kernel32" fn GetConsoleMode(hConsoleHandle: HANDLE, lpMode: *DWORD) callconv(.winapi) BOOL;
extern "kernel32" fn GetFileType(hFile: HANDLE) callconv(.winapi) DWORD;
extern "kernel32" fn PeekNamedPipe(
    hNamedPipe: HANDLE,
    lpBuffer: ?*anyopaque,
    nBufferSize: DWORD,
    lpBytesRead: ?*DWORD,
    lpTotalBytesAvail: ?*DWORD,
    lpBytesLeftThisMessage: ?*DWORD,
) callconv(.winapi) BOOL;
extern "kernel32" fn ReadFile(
    hFile: HANDLE,
    lpBuffer: [*]u8,
    nNumberOfBytesToRead: DWORD,
    lpNumberOfBytesRead: ?*DWORD,
    lpOverlapped: ?*anyopaque,
) callconv(.winapi) BOOL;
extern "kernel32" fn WriteFile(
    hFile: HANDLE,
    lpBuffer: [*]const u8,
    nNumberOfBytesToWrite: DWORD,
    lpNumberOfBytesWritten: ?*DWORD,
    lpOverlapped: ?*anyopaque,
) callconv(.winapi) BOOL;
extern "kernel32" fn Sleep(dwMilliseconds: DWORD) callconv(.winapi) void;
extern "kernel32" fn GetTickCount64() callconv(.winapi) u64;
