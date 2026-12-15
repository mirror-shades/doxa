//! Exit hooks on the endings whose status is the platform's: a crash and a
//! Zig panic in a `zig` block, and a termination signal. The endings with a
//! status of their own (the entry's return, `@exit`, a fault, a stack
//! overflow) are cases in `cases.zig`, and so is a fault in a `std.tui`
//! session; what that session's hook writes to stdout, which a case cannot
//! read, is here. These drive the binary, so they run with the program suites
//! (`suites.zig`).
//!
//! Windows' console control events are checked by hand (`plan/terminal.md`,
//! Validation): one raised here would reach every process on the console,
//! the test runner included.

const std = @import("std");
const builtin = @import("builtin");
const testing = std.testing;

const harness = @import("harness.zig");
const process = @import("process.zig");

/// The hooks a probe registers. `watch`'s marker is `exit hook` on its first
/// run and `exit hook again` on any other.
const hooks_zig = @embedFile("misc/exit_hooks/hooks.zig");

const Run = struct {
    stdout: []u8,
    stderr: []u8,
    end: @FieldType(process.Capture, "end"),

    fn deinit(run: Run, allocator: std.mem.Allocator) void {
        allocator.free(run.stdout);
        allocator.free(run.stderr);
    }
};

/// Runs `source`, beside the hooks, through `doxa run --strip` in the probe
/// cache. No backtrace follows a line, so a test can read stderr whole.
fn runProbe(allocator: std.mem.Allocator, tmp: *std.testing.TmpDir, source: []const u8) !Run {
    const io = testing.io;
    try tmp.dir.writeFile(io, .{ .sub_path = "hooks.zig", .data = hooks_zig });
    try tmp.dir.writeFile(io, .{ .sub_path = "probe.doxa", .data = source });
    const slot: harness.Slot = try .claim(allocator, io, "probe");
    defer slot.release(allocator, io);
    const cache_flag = try std.fmt.allocPrint(allocator, "--cache-dir={s}", .{slot.path});
    defer allocator.free(cache_flag);
    var cwd_buffer: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = cwd_buffer[0..try tmp.dir.realPath(io, &cwd_buffer)];
    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);
    const capture = try doxa.run(allocator, io, .{ .args = &.{ "run", "probe.doxa", "--strip", cache_flag }, .cwd = cwd });
    defer capture.deinit(allocator);
    const stdout = try allocator.dupe(u8, capture.stdout);
    errdefer allocator.free(stdout);
    return .{ .stdout = stdout, .stderr = try allocator.dupe(u8, capture.stderr), .end = capture.end };
}

test "exit hooks: a crash in a zig block runs them before its line" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;
    const run = try runProbe(allocator, &tmp,
        \\zig Probe {
        \\    const hooks = @import("hooks.zig");
        \\
        \\    pub fn watch() void {
        \\        hooks.watch();
        \\    }
        \\
        \\    pub fn crash() void {
        \\        const p: *volatile u8 = @ptrFromInt(0x10);
        \\        p.* = 1;
        \\    }
        \\}
        \\
        \\entry function main() {
        \\    Probe.watch()
        \\    Probe.crash()
        \\}
    );
    defer run.deinit(allocator);
    errdefer std.debug.print("{s}", .{run.stderr});
    // `doxa run` ends a crashed program with 1, after a line naming how.
    try testing.expect(run.end == .exited and run.end.exited == 1);
    try testing.expectStringStartsWith(run.stderr, "exit hook\nInvalid memory access at address 0x10\ndoxa: the program ");
}

test "exit hooks: a Zig panic in a zig block runs them before Zig's report" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;
    const run = try runProbe(allocator, &tmp,
        \\zig Probe {
        \\    const hooks = @import("hooks.zig");
        \\
        \\    pub fn watch() void {
        \\        hooks.watch();
        \\    }
        \\
        \\    pub fn fail() void {
        \\        @panic("zig boom");
        \\    }
        \\}
        \\
        \\entry function main() {
        \\    Probe.watch()
        \\    Probe.fail()
        \\}
    );
    defer run.deinit(allocator);
    errdefer std.debug.print("{s}", .{run.stderr});
    try testing.expectStringStartsWith(run.stderr, "exit hook\n");
    // `thread <id> panic: …`, then Zig's stack trace.
    const report = run.stderr["exit hook\n".len..];
    try testing.expectStringEndsWith(report[0 .. std.mem.indexOfScalar(u8, report, '\n') orelse report.len], "panic: zig boom");
    // Zig's panic ends a process with 3 on Windows and SIGABRT elsewhere,
    // which `doxa run` reports as a crash.
    if (builtin.os.tag == .windows) {
        try testing.expect(run.end == .exited and run.end.exited == 3);
    } else {
        try testing.expect(run.end == .exited and run.end.exited == 1);
        try testing.expectStringEndsWith(run.stderr, "doxa: the program was stopped by signal ABRT\n");
    }
}

test "exit hooks: a termination signal runs them, then ends the process as it would have" {
    if (builtin.os.tag == .windows) return error.SkipZigTest;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;
    const run = try runProbe(allocator, &tmp,
        \\zig Probe {
        \\    const std = @import("std");
        \\    const hooks = @import("hooks.zig");
        \\
        \\    pub fn watch() void {
        \\        hooks.watch();
        \\    }
        \\
        \\    pub fn terminate() void {
        \\        std.posix.raise(.TERM) catch {};
        \\    }
        \\}
        \\
        \\entry function main() {
        \\    Probe.watch()
        \\    Probe.terminate()
        \\    @print("still running\n")
        \\}
    );
    defer run.deinit(allocator);
    errdefer std.debug.print("{s}", .{run.stderr});
    try testing.expectEqualStrings("", run.stdout);
    try testing.expectEqualStrings("exit hook\ndoxa: the program was stopped by signal TERM\n", run.stderr);
    try testing.expect(run.end == .exited and run.end.exited == 1);
}

test "exit hooks: a signal the process ignores stays ignored" {
    if (builtin.os.tag == .windows) return error.SkipZigTest;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;
    const run = try runProbe(allocator, &tmp,
        \\zig Probe {
        \\    const std = @import("std");
        \\    const hooks = @import("hooks.zig");
        \\
        \\    pub fn ignoreTerminate() void {
        \\        const ignore: std.posix.Sigaction = .{
        \\            .handler = .{ .handler = std.posix.SIG.IGN },
        \\            .mask = std.posix.sigemptyset(),
        \\            .flags = 0,
        \\        };
        \\        std.posix.sigaction(.TERM, &ignore, null);
        \\    }
        \\
        \\    pub fn watch() void {
        \\        hooks.watch();
        \\    }
        \\
        \\    pub fn terminate() void {
        \\        std.posix.raise(.TERM) catch {};
        \\    }
        \\}
        \\
        \\entry function main() {
        \\    Probe.ignoreTerminate()
        \\    Probe.watch()
        \\    Probe.terminate()
        \\    @print("still running\n")
        \\}
    );
    defer run.deinit(allocator);
    errdefer std.debug.print("{s}", .{run.stderr});
    try testing.expectEqualStrings("still running\n", run.stdout);
    try testing.expectEqualStrings("exit hook\n", run.stderr);
    try testing.expect(run.end == .exited and run.end.exited == 0);
}

test "exit hooks: a fault in a std.tui session restores the screen, and its line follows" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;
    const run = try runProbe(allocator, &tmp,
        \\import tui from @std()
        \\
        \\entry function main() {
        \\    tui.enter()
        \\    var xs :: int[] is [1, 2, 3]
        \\    var i is 5
        \\    @print("{xs[i]}\n")
        \\}
    );
    defer run.deinit(allocator);
    errdefer std.debug.print("{s}", .{run.stderr});
    // What `enter` wrote, then the restore the session's exit hook wrote: the
    // fault runs the hooks before its line (`fault.report`).
    try testing.expectEqualStrings("\x1b[?1049h\x1b[?25l\x1b[?2004h" ++
        "\x18\x1b[?2026l\x1b[0m\x1b[?1006l\x1b[?1002l\x1b[?2004l\x1b[?25h\x1b[?1049l", run.stdout);
    try testing.expectEqualStrings("Index out of bounds at probe.doxa:7:14: index 5, length 3\n", run.stderr);
    try testing.expect(run.end == .exited and run.end.exited == 1);
}
