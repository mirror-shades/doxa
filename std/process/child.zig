//! Programs that run beside this one: started without waiting for their end.

const std = @import("std");
const builtin = @import("builtin");
const c = std.c;
const posix = std.posix;

const supported = switch (builtin.os.tag) {
    .windows, .wasi => false,
    else => true,
};

/// Everything a start needs, put together before the fork: another thread may
/// hold an allocator's lock at that moment, for good in the child.
pub const Plan = struct {
    argv: [*:null]const ?[*:0]const u8,
    /// Where the program may lie, in the order to try.
    candidates: []const [*:0]const u8,
    env: [*:null]const ?[*:0]const u8,
    dir: ?[*:0]const u8 = null,
    /// A descriptor the program gets as its own number 3, or -1.
    lend: c.fd_t = -1,
    /// Not this program's child, and in a session of its own.
    alone: bool = false,
};

pub const Started = struct { process: i64, source: i64 };

const Running = struct { process: c.pid_t, source: c.fd_t };

const State = struct {
    /// Children that `ended` has not told the end of.
    var running: std.ArrayList(Running) = .empty;
};

const gpa = std.heap.page_allocator;

/// What a failed start sends back before it gives up.
const Report = extern struct { process: c.pid_t, errno: c_int };

/// Starts a program and returns its number. A descriptor that was lent is the
/// program's from here on, also if it does not start: with a copy left here,
/// this program would never see that the other end of it is gone.
pub fn start(plan: Plan) !Started {
    if (!supported) return error.OperationUnsupported;
    defer if (plan.lend >= 0) {
        _ = c.close(plan.lend);
    };
    if (!plan.alone) try State.running.ensureUnusedCapacity(gpa, 1);
    // It closes as the program begins; until then it carries what went wrong.
    var tells: [2]c.fd_t = undefined;
    if (c.pipe(&tells) != 0) return failure(c.errno(@as(c_int, -1)));
    defer _ = c.close(tells[0]);
    for (tells) |end| _ = c.fcntl(end, c.F.SETFD, @as(c_int, c.FD_CLOEXEC));

    const child = c.fork();
    if (child == 0) inChild(plan, tells[1]);
    const fork_error = c.errno(child);
    _ = c.close(tells[1]);
    if (child < 0) return failure(fork_error);

    var process = child;
    var failed: ?posix.E = null;
    while (true) {
        var report: Report = undefined;
        const n = c.read(tells[0], std.mem.asBytes(&report), @sizeOf(Report));
        if (n < 0 and c.errno(n) == .INTR) continue;
        if (n != @sizeOf(Report)) break;
        if (report.errno == 0) process = report.process else failed = @enumFromInt(report.errno);
    }
    // The one in between, which ends at once, or a child that did not start.
    if (plan.alone or failed != null) while (c.waitpid(child, null, 0) < 0 and c.errno(@as(c_int, -1)) == .INTR) {};
    if (failed) |err| return failure(err);
    if (plan.alone) return .{ .process = process, .source = -1 };
    const source = watch(process);
    State.running.appendAssumeCapacity(.{ .process = process, .source = source });
    return .{ .process = process, .source = source };
}

/// Only what is safe after a fork of a program with threads.
fn inChild(plan: Plan, tells: c.fd_t) noreturn {
    // Out of the way of the number 3.
    const report = c.fcntl(tells, c.F.DUPFD_CLOEXEC, @as(c_int, 10));
    if (report < 0) c._exit(127);
    if (plan.alone) {
        const own = c.fork();
        if (own < 0) giveUp(report);
        if (own > 0) {
            // Nobody has to wait for the program itself this way.
            tell(report, .{ .process = own, .errno = 0 });
            c._exit(0);
        }
        _ = c.setsid();
        const nowhere = c.open("/dev/null", .{ .ACCMODE = .RDONLY });
        if (nowhere > 0) _ = c.dup2(nowhere, 0);
    }
    if (plan.dir) |dir| if (c.chdir(dir) != 0) giveUp(report);
    if (plan.lend == 3) {
        _ = c.fcntl(3, c.F.SETFD, @as(c_int, 0));
    } else if (plan.lend >= 0) {
        if (c.dup2(plan.lend, 3) < 0) giveUp(report);
    }
    // Nothing else of this program's stays open in the other, whoever opened it.
    if (builtin.os.tag == .linux) {
        const first: c.fd_t = if (plan.lend >= 0) 4 else 3;
        // CLOSE_RANGE_CLOEXEC. Zig 0.16's `CLOSE_RANGE` has its flags one bit too
        // low, so that its `CLOEXEC` closes them at once.
        _ = std.os.linux.syscall3(.close_range, @intCast(first), std.math.maxInt(u32), 1 << 2);
    }
    var none = posix.sigemptyset();
    var old: posix.sigset_t = undefined;
    _ = c.pthread_sigmask(posix.SIG.SETMASK, &none, &old);
    var refused = false;
    for (plan.candidates) |path| {
        switch (c.errno(c.execve(path, plan.argv, plan.env))) {
            .NOENT, .NOTDIR => {},
            .ACCES => refused = true,
            else => giveUp(report),
        }
    }
    c._errno().* = @intFromEnum(if (refused) posix.E.ACCES else posix.E.NOENT);
    giveUp(report);
}

fn giveUp(report: c.fd_t) noreturn {
    tell(report, .{ .process = 0, .errno = c._errno().* });
    c._exit(127);
}

fn tell(report: c.fd_t, what: Report) void {
    _ = c.write(report, std.mem.asBytes(&what), @sizeOf(Report));
}

/// What can be waited for until a child ends, or -1 where the system has
/// nothing for it.
fn watch(process: c.pid_t) c.fd_t {
    switch (builtin.os.tag) {
        .linux => {
            const got: isize = @bitCast(std.os.linux.pidfd_open(process, 0));
            return if (got < 0) -1 else @intCast(got);
        },
        .macos => {
            const queue = c.kqueue();
            if (queue < 0) return -1;
            _ = c.fcntl(queue, c.F.SETFD, @as(c_int, c.FD_CLOEXEC));
            const change = [1]c.Kevent{.{
                .ident = @intCast(process),
                .filter = c.EVFILT.PROC,
                .flags = c.EV.ADD,
                .fflags = c.NOTE.EXIT,
                .data = 0,
                .udata = 0,
            }};
            // It fails for a child that has ended already, which has to be told
            // as well: a user's event that has happened stands in for it.
            if (c.kevent(queue, &change, 1, @constCast(&change), 0, null) != 0) {
                const now = [1]c.Kevent{.{ .ident = 0, .filter = c.EVFILT.USER, .flags = c.EV.ADD, .fflags = c.NOTE.TRIGGER, .data = 0, .udata = 0 }};
                _ = c.kevent(queue, &now, 1, @constCast(&now), 0, null);
            }
            return queue;
        },
        else => return -1,
    }
}

/// How a child has ended, or null if it runs. Waits for it if `patient`.
pub fn ended(process: i64, patient: bool) error{InvalidHandle}!?std.process.Child.Term {
    if (!supported) return error.InvalidHandle;
    const index = try indexOf(process);
    const child = State.running.items[index];
    var status: c_int = 0;
    while (true) {
        const got = c.waitpid(child.process, &status, if (patient) 0 else c.W.NOHANG);
        if (got == 0) return null;
        if (got > 0) break;
        if (c.errno(got) == .INTR) continue;
        // Something else in this program has waited for it.
        forget(index);
        return .{ .unknown = 0 };
    }
    forget(index);
    const bits: u32 = @bitCast(status);
    if (c.W.IFEXITED(bits)) return .{ .exited = c.W.EXITSTATUS(bits) };
    if (c.W.IFSIGNALED(bits)) return .{ .signal = c.W.TERMSIG(bits) };
    return .{ .unknown = bits };
}

fn forget(index: usize) void {
    const child = State.running.swapRemove(index);
    if (child.source >= 0) _ = c.close(child.source);
}

/// Asks a child to end, or ends it. Its number cannot be another program's: it
/// stays taken until `ended` has told its end.
pub fn stop(process: i64, by_force: bool) error{InvalidHandle}!void {
    if (!supported) return error.InvalidHandle;
    _ = c.kill(State.running.items[try indexOf(process)].process, if (by_force) .KILL else .TERM);
}

fn indexOf(process: i64) error{InvalidHandle}!usize {
    for (State.running.items, 0..) |child, i| if (child.process == process) return i;
    return error.InvalidHandle;
}

fn failure(err: posix.E) error{ FileNotFound, AccessDenied, NotDir, InvalidExe, NameTooLong, SymLinkLoop, SystemResources, ProcessFdQuotaExceeded, SystemFdQuotaExceeded, IsDir, Unexpected } {
    return switch (err) {
        .NOENT => error.FileNotFound,
        .ACCES, .PERM => error.AccessDenied,
        .NOTDIR => error.NotDir,
        .ISDIR => error.IsDir,
        .NOEXEC => error.InvalidExe,
        .NAMETOOLONG => error.NameTooLong,
        .LOOP => error.SymLinkLoop,
        .NOMEM, .AGAIN, .@"2BIG" => error.SystemResources,
        .MFILE => error.ProcessFdQuotaExceeded,
        .NFILE => error.SystemFdQuotaExceeded,
        else => error.Unexpected,
    };
}
