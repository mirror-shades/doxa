//! The command line's own endings. These drive the binary, so they run with
//! the program suites (`suites.zig`).

const std = @import("std");
const testing = std.testing;

const harness = @import("harness.zig");
const process = @import("process.zig");

fn expectExit(result: process.Capture, status: u8) !void {
    errdefer std.debug.print("{s}\n{s}\n{s}\n", .{ result.stdout, result.stderr, result.stuck });
    try testing.expectEqual(process.End{ .exited = status }, result.end);
}

test "cli: top-level help prints the usage alone and succeeds" {
    const allocator = testing.allocator;
    const doxa: harness.Doxa = try .init(allocator, testing.io);
    defer doxa.deinit(allocator);
    for ([_][]const u8{ "--help", "-h" }) |flag| {
        const capture = try doxa.run(allocator, testing.io, .{ .args = &.{flag} });
        defer capture.deinit(allocator);
        try testing.expect(capture.succeeded());
        try testing.expect(std.mem.startsWith(u8, capture.stderr, "Doxa Programming Language\n"));
    }
}

fn checkInit(doxa: harness.Doxa, cwd: []const u8, args: []const []const u8, input: ?[]const u8, status: u8, message: []const u8) !void {
    const result = try doxa.run(testing.allocator, testing.io, .{ .cwd = cwd, .args = args, .stdin = input });
    defer result.deinit(testing.allocator);
    try expectExit(result, status);
    try testing.expect(std.mem.indexOf(u8, result.stderr, message) != null);
}

test "cli: init rejects unsafe names, extra arguments and existing destinations" {
    const io = testing.io;
    const doxa: harness.Doxa = try .init(testing.allocator, io);
    defer doxa.deinit(testing.allocator);
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    var buf: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = buf[0..try tmp.dir.realPath(io, &buf)];
    try tmp.dir.createDir(io, "existing", .default_dir);
    for ([_][]const u8{ "", ".", "..", "existing/child", "a\\b", "C:foo", "-x", "Nul", "com1", "LPT9", "a" ** 256, "bad\nname" }) |name| {
        try checkInit(doxa, cwd, &.{ "init", name }, null, 1, "project name");
    }
    try checkInit(doxa, cwd, &.{ "init", "one", "two" }, null, 1, "at most one");
    try checkInit(doxa, cwd, &.{ "init", "existing" }, null, 1, "already exists");
}

test "cli: init requires consent in a non-empty directory and preserves existing files" {
    const io = testing.io;
    const doxa: harness.Doxa = try .init(testing.allocator, io);
    defer doxa.deinit(testing.allocator);
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    var buf: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = buf[0..try tmp.dir.realPath(io, &buf)];
    try checkInit(doxa, cwd, &.{"init"}, null, 0, "Initialized");
    try tmp.dir.deleteTree(io, "src");
    try tmp.dir.writeFile(io, .{ .sub_path = "build.doxa", .data = "original" });
    try checkInit(doxa, cwd, &.{"init"}, "yes\n", 1, "already exists");
    var data: [32]u8 = undefined;
    try testing.expectEqualStrings("original", try tmp.dir.readFile(io, "build.doxa", &data));
    try tmp.dir.rename("build.doxa", tmp.dir, "notes", io);
    for ([_]?[]const u8{ null, "\n", "no\n", "yesterday\n", "y" ++ " " ** 255 ++ "no\n" }) |answer| {
        try checkInit(doxa, cwd, &.{"init"}, answer, 1, "Aborted");
    }
    try checkInit(doxa, cwd, &.{"init"}, "YES\r\n", 0, "Initialized");
    try testing.expectEqualStrings("original", try tmp.dir.readFile(io, "notes", &data));
    try tmp.dir.deleteFile(io, "build.doxa");
    try checkInit(doxa, cwd, &.{"init"}, "y\n", 1, "already exists");
}

test "cli: init creates a project that builds and runs" {
    const io = testing.io;
    const allocator = testing.allocator;
    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    var buf: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = buf[0..try tmp.dir.realPath(io, &buf)];
    try checkInit(doxa, cwd, &.{ "init", "example-1_test" }, null, 0, "Initialized");
    const project = try tmp.dir.realPathFileAlloc(io, "example-1_test", allocator);
    defer allocator.free(project);
    const build = try doxa.run(allocator, io, .{ .cwd = project, .args = &.{ "run", "build.doxa" } });
    defer build.deinit(allocator);
    try expectExit(build, 0);
    const app = try std.fs.path.join(allocator, &.{ project, "bin", "app" ++ comptime @import("builtin").target.exeFileExt() });
    defer allocator.free(app);
    const output = try process.run(allocator, io, .{ .cwd = project, .argv = &.{app}, .timeout = harness.timeout() });
    defer output.deinit(allocator);
    try expectExit(output, 0);
    try testing.expectEqualStrings("Hello, World!", std.mem.trimEnd(u8, output.stdout, "\r\n"));
}
