//! The Linux and macOS backend: stdin and stdout as file descriptors 0 and 1
//! (`plan/terminal.md`, Platform backends). Every program links libc, so the
//! calls Zig's standard library no longer wraps are libc's.
//!
//! TODO: Phase 4 adds the terminal: termios, `TIOCGWINSZ`, and the wakeup
//! pipe `SIGWINCH` writes. Until then a terminal on either stream makes a
//! session `error.Unsupported`.

const std = @import("std");
const posix = std.posix;

pub const Error = error{ Unsupported, ReadFailed, WriteFailed };

const stdin = 0;
const stdout = 1;

/// Takes stdin and stdout for a session.
pub fn open() Error!void {
    if (std.c.isatty(stdin) != 0 or std.c.isatty(stdout) != 0) return error.Unsupported;
}

/// Whether a read would return bytes, or the end of input, within `ms`
/// milliseconds; null waits however long it takes.
pub fn wait(ms: ?u64) Error!bool {
    return ready(stdin, posix.POLL.IN, ms) catch error.ReadFailed;
}

/// Reads what stdin has, at most `buffer.len` bytes; 0 is the end of input.
pub fn read(buffer: []u8) Error!usize {
    while (true) {
        return posix.read(stdin, buffer) catch |err| switch (err) {
            // A stdin left non-blocking by the parent: `wait` said it is
            // ready, so the bytes are a wait away.
            error.WouldBlock => {
                _ = try wait(null);
                continue;
            },
            else => error.ReadFailed,
        };
    }
}

/// A monotonic clock, in milliseconds.
pub fn now() u64 {
    var time: std.c.timespec = undefined;
    _ = std.c.clock_gettime(.MONOTONIC, &time);
    return @as(u64, @intCast(time.sec)) * 1000 + @as(u64, @intCast(time.nsec)) / 1_000_000;
}

pub fn write(bytes: []const u8) Error!void {
    if (!writeAll(bytes)) return error.WriteFailed;
}

/// Writes `bytes` to stdout as an exit hook may: no allocation, no lock, and
/// nothing to report a failure to.
pub fn writeRaw(bytes: []const u8) void {
    _ = writeAll(bytes);
}

fn writeAll(bytes: []const u8) bool {
    var rest = bytes;
    while (rest.len != 0) {
        const written = std.c.write(stdout, rest.ptr, rest.len);
        if (written < 0) switch (std.c.errno(written)) {
            .INTR => continue,
            // A stdout left non-blocking by the parent: wait for room.
            .AGAIN => {
                _ = ready(stdout, posix.POLL.OUT, null) catch return false;
                continue;
            },
            else => return false,
        };
        if (written == 0) return false;
        rest = rest[@intCast(written)..];
    }
    return true;
}

/// Whether `fd` is ready for `events` within `ms` milliseconds; null waits
/// however long it takes. `poll` is async-signal-safe, so the exit hook's
/// write may wait as well.
fn ready(fd: posix.fd_t, events: i16, ms: ?u64) posix.PollError!bool {
    var fds = [1]posix.pollfd{.{ .fd = fd, .events = events, .revents = 0 }};
    const timeout: i32 = if (ms) |limit| @intCast(@min(limit, std.math.maxInt(i32))) else -1;
    return try posix.poll(&fds, timeout) != 0;
}
