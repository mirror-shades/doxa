//! Output redirected to a file. A program's stdout may be a seekable file that
//! child processes share; every write must append at the file's current
//! position rather than at an offset the writer tracks itself, or later writes
//! overwrite earlier ones. Drives the installed binary, so it runs with the
//! program suites (`suites.zig`).

const builtin = @import("builtin");
const std = @import("std");
const testing = std.testing;

const harness = @import("harness.zig");

/// Writes through both stdout paths (`std.io.println` and the runtime's
/// `@print`) on each side of a child process that inherits the same stdout.
const source =
    \\module std from @std()
    \\std.io.println("before child")
    \\@print("print before child\n")
    \\std.process.exec("echo child-output")
    \\std.io.println("after child")
    \\@print("print after child\n")
;

test "redirect: stdout to a file keeps output spanning a child process" {
    const allocator = testing.allocator;
    const io = testing.io;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.writeFile(io, .{ .sub_path = "probe.doxa", .data = source });

    var cwd_buffer: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = cwd_buffer[0..try tmp.dir.realPath(io, &cwd_buffer)];

    const slot: harness.Slot = try .claim(allocator, io, "redirect");
    defer slot.release(allocator, io);
    const cache_flag = try std.fmt.allocPrint(allocator, "--cache-dir={s}", .{slot.path});
    defer allocator.free(cache_flag);

    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);

    {
        const out = try tmp.dir.createFile(io, "out.txt", .{});
        defer out.close(io);
        const capture = try doxa.run(allocator, io, .{
            .args = &.{ "run", "probe.doxa", cache_flag },
            .cwd = cwd,
            .stdout_file = out,
        });
        defer capture.deinit(allocator);
        if (!capture.succeeded()) {
            std.debug.print("doxa run failed ({any}):\n{s}\n", .{ capture.end, capture.stderr });
            return error.ProbeFailed;
        }
    }

    const written = try tmp.dir.readFileAlloc(io, "out.txt", allocator, .unlimited);
    defer allocator.free(written);
    // `echo` ends its line with CRLF under cmd.exe.
    const normalized = try std.mem.replaceOwned(u8, allocator, written, "\r\n", "\n");
    defer allocator.free(normalized);
    try testing.expectEqualStrings(
        "before child\nprint before child\nchild-output\nafter child\nprint after child\n",
        normalized,
    );
}

test "redirect: a write that fails says why" {
    // Linux has a file that is always full.
    if (builtin.os.tag != .linux) return error.SkipZigTest;
    const allocator = testing.allocator;
    const io = testing.io;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    // The second text is longer than the writer's buffer, so the write that
    // fails is not the flush.
    try tmp.dir.writeFile(io, .{ .sub_path = "full.doxa", .data =
        \\import io from @std()
        \\var long is ""
        \\for i while i < 2000 do i += 1 { long += "x" }
        \\io.eprintln("short: {io.println("x")}")
        \\io.eprintln("long: {io.print(long)}")
        \\io.eprintln("prompt: {io.inputPrompt("> ")}")
        \\io.eprintln("the line it left: {io.input()}")
        \\
    });
    var cwd_buffer: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = cwd_buffer[0..try tmp.dir.realPath(io, &cwd_buffer)];
    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);
    const full = try std.Io.Dir.openFileAbsolute(io, "/dev/full", .{ .mode = .write_only });
    defer full.close(io);

    const capture = try doxa.run(allocator, io, .{ .args = &.{ "run", "full.doxa" }, .cwd = cwd, .stdin = "typed\n", .stdout_file = full });
    defer capture.deinit(allocator);
    try testing.expectEqualStrings(
        \\short: { kind: .Other, res: "NoSpaceLeft" }
        \\long: { kind: .Other, res: "NoSpaceLeft" }
        \\prompt: { kind: .Other, res: "NoSpaceLeft" }
        \\the line it left: typed
        \\
    , capture.stderr);
}

test "redirect: a write to stderr, or a read, that fails says why" {
    // Linux has a file that is always full, and lets a directory be stdin.
    if (builtin.os.tag != .linux) return error.SkipZigTest;
    const allocator = testing.allocator;
    const io = testing.io;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    // The program runs itself with the redirections, and passes on what the
    // child wrote to stdout.
    try tmp.dir.writeFile(io, .{ .sub_path = "streams.doxa", .data =
        \\import io, process from @std()
        \\entry function main() {
        \\    if process.argc() > 1 then {
        \\        io.println("eprint: {io.eprint("x")}")
        \\        io.println("eprintln: {io.eprintln("x")}")
        \\        io.println("input: {io.input()}")
        \\        io.println("inputByte: {io.inputByte()}")
        \\        return
        \\    }
        \\    const self is process.argv(0) as string else return
        \\    const child is process.execCapture("'{self}' child 2>/dev/full </") as process.Run else return
        \\    io.print(child.stdout)
        \\}
        \\
    });
    var cwd_buffer: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = cwd_buffer[0..try tmp.dir.realPath(io, &cwd_buffer)];
    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);

    const capture = try doxa.run(allocator, io, .{ .args = &.{ "run", "streams.doxa" }, .cwd = cwd });
    defer capture.deinit(allocator);
    try testing.expectEqualStrings(
        \\eprint: { kind: .Other, res: "NoSpaceLeft" }
        \\eprintln: { kind: .Other, res: "NoSpaceLeft" }
        \\input: { kind: .InvalidInput, res: "IsDir" }
        \\inputByte: { kind: .InvalidInput, res: "IsDir" }
        \\
    , capture.stdout);
}
