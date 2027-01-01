//! Waiting for several things at once, over the system's `poll`.

const std = @import("std");
const builtin = @import("builtin");
const c = std.c;
const posix = std.posix;

const supported = switch (builtin.os.tag) {
    .windows, .wasi => false,
    else => true,
};

const gpa = std.heap.page_allocator;

const State = struct {
    var polled: std.ArrayList(posix.pollfd) = .empty;
    var ready: std.ArrayList(bool) = .empty;
    /// The pipe a stop signal is written to, once `stops` was called.
    var stop = [2]c.fd_t{ -1, -1 };
    var stopping = false;
};

fn nowMs() i64 {
    const io = std.Io.Threaded.global_single_threaded.io();
    return std.Io.Timestamp.now(io, .awake).toMilliseconds();
}

/// Which of `sources` can be read, have ended or have failed, once one has or
/// `timeout_ms` are over. Good until the next call.
pub fn any(sources: []const i64, timeout_ms: i64) error{ OperationUnsupported, InvalidHandle, OutOfMemory, Unexpected }![]const bool {
    if (!supported) return error.OperationUnsupported;
    State.polled.clearRetainingCapacity();
    State.ready.clearRetainingCapacity();
    try State.polled.ensureTotalCapacity(gpa, sources.len);
    try State.ready.ensureTotalCapacity(gpa, sources.len);
    for (sources) |source| State.polled.appendAssumeCapacity(.{
        // `poll` passes over a negative one.
        .fd = if (source < 0) -1 else std.math.cast(c.fd_t, source) orelse return error.InvalidHandle,
        .events = posix.POLL.IN,
        .revents = 0,
    });
    const until: ?i64 = if (timeout_ms < 0) null else nowMs() +| timeout_ms;
    while (true) {
        const left: c_int = if (until) |end| @intCast(std.math.clamp(end - nowMs(), 0, std.math.maxInt(c_int))) else -1;
        const found = c.poll(State.polled.items.ptr, @intCast(State.polled.items.len), left);
        if (found > 0) break;
        if (found == 0) {
            // A timeout of more than 24 days takes several of these.
            if (until == null or nowMs() < until.?) continue;
            break;
        }
        switch (c.errno(found)) {
            .INTR, .AGAIN => {},
            .NOMEM => return error.OutOfMemory,
            else => return error.Unexpected,
        }
    }
    for (State.polled.items) |polled| {
        if (polled.revents & posix.POLL.NVAL != 0) return error.InvalidHandle;
        State.ready.appendAssumeCapacity(polled.revents != 0);
    }
    return State.ready.items;
}

fn onStop(_: posix.SIG) callconv(.c) void {
    const kept = c._errno().*;
    _ = c.write(State.stop[1], "s", 1);
    c._errno().* = kept;
}

/// The source that is ready once the program is asked to stop.
///
/// A handler that writes to a pipe, rather than signals held back with a mask:
/// programs started later would inherit the mask, and one thread without it is
/// enough to lose a signal. What comes just before a wait is in the pipe by
/// then, so it ends the wait.
pub fn stops() error{ OperationUnsupported, ProcessFdQuotaExceeded, Unexpected }!i64 {
    if (!supported) return error.OperationUnsupported;
    if (State.stop[0] >= 0) return State.stop[0];
    var ends: [2]c.fd_t = undefined;
    if (c.pipe(&ends) != 0) return if (c.errno(@as(c_int, -1)) == .MFILE) error.ProcessFdQuotaExceeded else error.Unexpected;
    for (ends) |end| {
        _ = c.fcntl(end, c.F.SETFD, @as(c_int, c.FD_CLOEXEC));
        _ = c.fcntl(end, c.F.SETFL, @as(c_int, @bitCast(c.O{ .NONBLOCK = true })));
    }
    State.stop = ends;
    for ([_]posix.SIG{ .INT, .TERM, .HUP }) |signal| {
        var old: posix.Sigaction = undefined;
        posix.sigaction(signal, null, &old);
        // Whoever started the program with one ignored, as `nohup` does, means it.
        if (old.handler.handler == posix.SIG.IGN) continue;
        posix.sigaction(signal, &.{
            .handler = .{ .handler = &onStop },
            .mask = posix.sigemptyset(),
            .flags = posix.SA.RESTART,
        }, null);
    }
    return ends[0];
}

/// Whether the program has been asked to stop since `stops`. It stays true.
pub fn isStopping() bool {
    if (!supported or State.stop[0] < 0) return false;
    var bytes: [16]u8 = undefined;
    while (c.read(State.stop[0], &bytes, bytes.len) > 0) State.stopping = true;
    return State.stopping;
}
