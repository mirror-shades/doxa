//! `std.tui` on a real terminal, which beta does not support: `enter` must
//! refuse it, name why, and leave it as it was. The cases in `cases.zig` run
//! under pipes, so a pseudo-terminal is opened here. Drives the installed
//! binary, so it runs with the program suites (`suites.zig`).

const builtin = @import("builtin");
const std = @import("std");
const testing = std.testing;

const harness = @import("harness.zig");

const source =
    \\import io, tui from @std()
    \\
    \\entry function main() {
    \\    io.eprintln("enter: {tui.enter()}")
    \\    const screen is tui.screen()
    \\    io.eprintln("screen: {screen.width}x{screen.height}")
    \\    io.eprintln("present: {tui.present()}")
    \\    io.eprintln("poll: {tui.poll(0)}")
    \\    io.eprintln("leave: {tui.leave()}")
    \\}
    \\
;

const refused =
    \\enter: { kind: .Unsupported, res: "Unsupported" }
    \\screen: 0x0
    \\present: { kind: .Other, res: "NotOpenForWriting" }
    \\poll: { kind: .Other, res: "NotOpenForReading" }
    \\leave: nothing
    \\
;

const Stream = enum { stdin, stdout };

test "tui: a terminal on stdin or stdout is Unsupported and is left alone" {
    // A Windows console belongs to a whole process group, the test's own
    // included, so none is opened there.
    if (builtin.os.tag == .windows) return error.SkipZigTest;
    const allocator = testing.allocator;
    const io = testing.io;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.writeFile(io, .{ .sub_path = "terminal.doxa", .data = source });
    var cwd_buffer: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = cwd_buffer[0..try tmp.dir.realPath(io, &cwd_buffer)];
    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);

    for ([_]Stream{ .stdin, .stdout }) |stream| {
        const terminal: Terminal = try .open(io);
        defer terminal.close(io);
        const capture = try doxa.run(allocator, io, .{
            .args = &.{ "run", "terminal.doxa" },
            .cwd = cwd,
            .stdin_file = if (stream == .stdin) terminal.program else null,
            .stdout_file = if (stream == .stdout) terminal.program else null,
        });
        defer capture.deinit(allocator);
        errdefer std.debug.print("a terminal on {t}:\n{s}{s}\n", .{ stream, capture.stdout, capture.stderr });
        try testing.expect(capture.succeeded());
        try testing.expectEqualStrings(refused, capture.stderr);
        try testing.expectEqualStrings("", capture.stdout);
        try testing.expect(!try terminal.wasWritten());
    }
}

/// A pseudo-terminal: `program` is the end a program sees as its terminal, and
/// what it writes there is read from `controller`.
const Terminal = struct {
    controller: std.Io.File,
    program: std.Io.File,

    const flags: std.posix.O = .{ .ACCMODE = .RDWR, .NOCTTY = true };

    fn open(io: std.Io) !Terminal {
        const controller = fileOf(try std.posix.openatZ(std.posix.AT.FDCWD, "/dev/ptmx", flags, 0));
        errdefer controller.close(io);
        var buffer: [32]u8 = undefined;
        const name = try unlock(controller.handle, &buffer);
        return .{ .controller = controller, .program = fileOf(try std.posix.openatZ(std.posix.AT.FDCWD, name, flags, 0)) };
    }

    /// Lets the program's end be opened, and returns its path. The suites link
    /// no libc on Linux, whose `grantpt`, `unlockpt` and `ptsname` are these.
    fn unlock(controller: std.posix.fd_t, buffer: *[32]u8) ![*:0]const u8 {
        if (builtin.os.tag == .linux) {
            const linux = std.os.linux;
            var locked: c_int = 0;
            var number: c_uint = 0;
            if (linux.errno(linux.ioctl(controller, linux.T.IOCSPTLCK, @intFromPtr(&locked))) != .SUCCESS) return error.NoPseudoTerminal;
            if (linux.errno(linux.ioctl(controller, linux.T.IOCGPTN, @intFromPtr(&number))) != .SUCCESS) return error.NoPseudoTerminal;
            return (try std.fmt.bufPrintZ(buffer, "/dev/pts/{d}", .{number})).ptr;
        }
        if (grantpt(controller) != 0 or unlockpt(controller) != 0) return error.NoPseudoTerminal;
        return ptsname(controller) orelse error.NoPseudoTerminal;
    }

    fn fileOf(fd: std.posix.fd_t) std.Io.File {
        return .{ .handle = fd, .flags = .{ .nonblocking = false } };
    }

    fn close(terminal: Terminal, io: std.Io) void {
        terminal.program.close(io);
        terminal.controller.close(io);
    }

    fn wasWritten(terminal: Terminal) !bool {
        var fds = [1]std.posix.pollfd{.{ .fd = terminal.controller.handle, .events = std.posix.POLL.IN, .revents = 0 }};
        return try std.posix.poll(&fds, 0) != 0;
    }
};

extern "c" fn grantpt(fd: c_int) c_int;
extern "c" fn unlockpt(fd: c_int) c_int;
extern "c" fn ptsname(fd: c_int) ?[*:0]const u8;
