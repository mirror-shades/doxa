//! The command line's own endings. These drive the binary, so they run with
//! the program suites (`suites.zig`).

const builtin = @import("builtin");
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

/// The usage block starts at this line in both the help and docs/cli.md.
const usage_start = "Usage:\n";

test "cli: the usage block in docs/cli.md is the help text" {
    const allocator = testing.allocator;
    const doxa: harness.Doxa = try .init(allocator, testing.io);
    defer doxa.deinit(allocator);
    const capture = try doxa.run(allocator, testing.io, .{ .args = &.{"--help"} });
    defer capture.deinit(allocator);
    const guide_bytes = try std.Io.Dir.cwd().readFileAlloc(testing.io, "docs/cli.md", allocator, .limited(1 << 20));
    defer allocator.free(guide_bytes);
    // A Windows checkout may have CRLF line endings.
    const guide = try std.mem.replaceOwned(u8, allocator, guide_bytes, "\r\n", "\n");
    defer allocator.free(guide);

    const help = capture.stderr[std.mem.indexOf(u8, capture.stderr, usage_start).?..];
    const start = std.mem.indexOf(u8, guide, "```bash\n" ++ usage_start).? + "```bash\n".len;
    const end = std.mem.indexOfPos(u8, guide, start, "```").?;
    try testing.expectEqualStrings(guide[start..end], help);
}

test "cli: invalid command lines are refused with a reason and exit 1" {
    const allocator = testing.allocator;
    const doxa: harness.Doxa = try .init(allocator, testing.io);
    defer doxa.deinit(allocator);
    const Case = struct { args: []const []const u8, message: []const u8 };
    // No case reads its source file, so none needs to exist.
    for ([_]Case{
        .{ .args = &.{}, .message = "No arguments provided" },
        .{ .args = &.{"bogus"}, .message = "unknown command 'bogus'" },
        .{ .args = &.{ "--version", "x" }, .message = "takes no arguments" },
        .{ .args = &.{ "--lsp", "--x" }, .message = "Unknown flag for --lsp" },
        .{ .args = &.{"--lsp-debug"}, .message = "Provide a .doxa file" },
        .{ .args = &.{"run"}, .message = "No file specified" },
        .{ .args = &.{ "run", "--bogus", "a.doxa" }, .message = "unknown option or not a .doxa file: '--bogus'" },
        .{ .args = &.{ "run", "a.doxa", "b.doxa" }, .message = "more than one source file" },
        .{ .args = &.{ "run", "a.doxa", "-o", "out" }, .message = "'-o' is only valid with `doxa compile`" },
        .{ .args = &.{ "run", "a.doxa", "--os=linux" }, .message = "'--os=linux' is only valid with `doxa compile`" },
        .{ .args = &.{ "run", "a.doxa", "--cache-dir=" }, .message = "--cache-dir= requires a value" },
        .{ .args = &.{ "run", "a.doxa", "--profile-out=" }, .message = "--profile-out= requires a value" },
        .{ .args = &.{ "run", "a.doxa", "--link=" }, .message = "--link= requires a value" },
        .{ .args = &.{ "run", "a.doxa", "--instrument=bogus" }, .message = "unknown --instrument member" },
        .{ .args = &.{ "run", "a.doxa", "--large-array-kib=" }, .message = "--large-array-kib= requires a value" },
        .{ .args = &.{ "run", "a.doxa", "--large-array-kib=0" }, .message = "invalid --large-array-kib" },
        .{ .args = &.{ "run", "a.doxa", "--large-array-kib=1M" }, .message = "invalid --large-array-kib" },
        .{ .args = &.{ "run", "a.doxa", "--large-array-kib=1048577" }, .message = "invalid --large-array-kib" },
        .{ .args = &.{ "run", "a.doxa", "-O9" }, .message = "invalid optimization level" },
        .{ .args = &.{ "run", "a.doxa", "--opt=-1" }, .message = "invalid optimization level" },
        .{ .args = &.{ "run", "a.doxa", "--opt-mode=bogus" }, .message = "invalid --opt-mode" },
        .{ .args = &.{ "compile", "a.doxa" }, .message = "requires -o/--output" },
        .{ .args = &.{ "compile", "a.doxa", "-o", "" }, .message = "-o/--output requires a path" },
        .{ .args = &.{ "compile", "a.doxa", "-o", "out", "-o" }, .message = "-o/--output requires a path" },
        .{ .args = &.{ "compile", "a.doxa", "-o", "out", "--output" }, .message = "-o/--output requires a path" },
        .{ .args = &.{ "compile", "a.doxa", "-o", "out", "--arch=x86_64", "--os=windows-gnu" }, .message = "unknown operating system" },
        .{ .args = &.{ "compile", "a.doxa", "-o", "out", "--arch=x86_64-windows", "--os=linux" }, .message = "--arch requires an architecture alone" },
        .{ .args = &.{ "compile", "a.doxa", "-o", "out", "--", "x" }, .message = "only valid with `doxa run`" },
        .{ .args = &.{ "compile", "a.doxa", "-o", "out", "--arch=x86_64" }, .message = "requires --os=" },
        .{ .args = &.{ "compile", "a.doxa", "-o", "out", "--os=linux" }, .message = "requires --arch=" },
        .{ .args = &.{ "compile", "a.doxa", "-o", "out", "--arch=bogus", "--os=linux" }, .message = "unknown architecture" },
        .{ .args = &.{ "compile", "a.doxa", "-o", "out", "--arch=x86_64", "--os=bogus" }, .message = "unknown operating system" },
        .{ .args = &.{ "compile", "a.doxa", "-o", "out", "--arch=x86_64", "--os=linux", "--abi=bogus" }, .message = "unknown ABI" },
        .{ .args = &.{"report"}, .message = "needs the instrumented binary" },
        .{ .args = &.{ "report", "--bogus" }, .message = "unexpected argument '--bogus'" },
        .{ .args = &.{ "report", "a", "--cache-dir=" }, .message = "--cache-dir= requires a value" },
    }) |case| {
        const capture = try doxa.run(allocator, testing.io, .{ .args = case.args });
        defer capture.deinit(allocator);
        errdefer std.debug.print("arguments: {f}\n", .{std.json.fmt(case.args, .{})});
        try expectExit(capture, 1);
        errdefer std.debug.print("expected \"{s}\" in:\n{s}\n", .{ case.message, capture.stderr });
        try testing.expect(std.mem.indexOf(u8, capture.stderr, case.message) != null);
    }
}

test "cli: each debug flag prints its stage" {
    const io = testing.io;
    const allocator = testing.allocator;
    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    var buf: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = buf[0..try tmp.dir.realPath(io, &buf)];
    try tmp.dir.writeFile(io, .{ .sub_path = "main.doxa", .data = "entry function main() {\n    @print(\"ok\\n\")\n}\n" });

    const stages = [_][]const u8{ "LEFT_PAREN (", "Stmt.FunctionDecl name=main", "Current scope ID:" };
    const Case = struct { flag: []const u8, shown: [stages.len]bool };
    for ([_]Case{
        .{ .flag = "--strip", .shown = .{ false, false, false } },
        .{ .flag = "--debug-lexer", .shown = .{ true, false, false } },
        .{ .flag = "--debug-parser", .shown = .{ false, true, false } },
        .{ .flag = "--debug-memory", .shown = .{ false, false, true } },
        .{ .flag = "--debug-verbose", .shown = .{ true, true, true } },
    }) |case| {
        const capture = try doxa.run(allocator, io, .{ .cwd = cwd, .args = &.{ "run", "main.doxa", case.flag } });
        defer capture.deinit(allocator);
        errdefer std.debug.print("flag: {s}\n", .{case.flag});
        try expectExit(capture, 0);
        try testing.expectEqualStrings("ok", std.mem.trimEnd(u8, capture.stdout, "\r\n"));
        for (stages, case.shown) |marker, shown| {
            errdefer std.debug.print("marker \"{s}\" in:\n{s}\n", .{ marker, capture.stderr });
            try testing.expectEqual(shown, std.mem.indexOf(u8, capture.stderr, marker) != null);
        }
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
    const direct = try doxa.run(allocator, io, .{ .cwd = project, .args = &.{ "run", "src/main.doxa" } });
    defer direct.deinit(allocator);
    try expectExit(direct, 0);
    try testing.expectEqualStrings("Hello, World!", std.mem.trimEnd(u8, direct.stdout, "\r\n"));
    const build = try doxa.run(allocator, io, .{ .cwd = cwd, .args = &.{ "run", "example-1_test/build.doxa" } });
    defer build.deinit(allocator);
    try expectExit(build, 0);
    try testing.expectError(error.FileNotFound, tmp.dir.access(io, "example-1_test/.doxa-cache", .{}));
    const app = try std.fs.path.join(allocator, &.{ project, "bin", "app" ++ comptime @import("builtin").target.exeFileExt() });
    defer allocator.free(app);
    const output = try process.run(allocator, io, .{ .cwd = project, .argv = &.{app}, .timeout = harness.timeout() });
    defer output.deinit(allocator);
    try expectExit(output, 0);
    try testing.expectEqualStrings("Hello, World!", std.mem.trimEnd(u8, output.stdout, "\r\n"));
}

test "cli: run finds build.doxa in a directory above, and report finds its cache" {
    const io = testing.io;
    const allocator = testing.allocator;
    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    var buf: [std.fs.max_path_bytes]u8 = undefined;
    const top = buf[0..try tmp.dir.realPath(io, &buf)];
    try tmp.dir.createDirPath(io, "app/src/deep");
    try tmp.dir.writeFile(io, .{ .sub_path = "app/other.doxa", .data = "" });
    try tmp.dir.writeFile(io, .{ .sub_path = "app/build.doxa", .data =
        \\import process from @std()
        \\
        \\entry function main() {
        \\    const args is process.args()
        \\    for i is 1 while i < @length(args) do i += 1 {
        \\        @print("[{args[i]}]")
        \\    }
        \\}
        \\
    });
    const deep = try std.fs.path.join(allocator, &.{ top, "app", "src", "deep" });
    defer allocator.free(deep);

    const Case = struct { cwd: []const u8, args: []const []const u8, stdout: []const u8 = "", stderr: []const u8 = "", status: u8 = 0 };
    for ([_]Case{
        .{ .cwd = deep, .args = &.{ "run", "build.doxa", "--", "test", "--flag" }, .stdout = "[test][--flag]" },
        // Only a build script is looked for, and none is made up.
        .{ .cwd = deep, .args = &.{ "run", "other.doxa" }, .stderr = "could not find script 'other.doxa'", .status = 1 },
        .{ .cwd = top, .args = &.{ "run", "build.doxa" }, .stderr = "could not find script 'build.doxa'", .status = 1 },
        // One build, the project's, whoever asks.
        .{ .cwd = top, .args = &.{ "run", "app/build.doxa", "--instrument=calls", "--", "one" }, .stdout = "[one]" },
        .{ .cwd = deep, .args = &.{ "report", "build" }, .stdout = "Calls" },
        .{ .cwd = top, .args = &.{ "report", "app/build.doxa" }, .stdout = "Calls" },
    }) |case| {
        const capture = try doxa.run(allocator, io, .{ .cwd = case.cwd, .args = case.args });
        defer capture.deinit(allocator);
        errdefer std.debug.print("arguments: {f}\n", .{std.json.fmt(case.args, .{})});
        try expectExit(capture, case.status);
        errdefer std.debug.print("stdout:\n{s}\nstderr:\n{s}\n", .{ capture.stdout, capture.stderr });
        try testing.expect(std.mem.indexOf(u8, capture.stdout, case.stdout) != null);
        try testing.expect(std.mem.indexOf(u8, capture.stderr, case.stderr) != null);
        for ([_][]const u8{ ".doxa-cache", "app/.doxa-cache", "app/src/deep/.doxa-cache" }) |stray| {
            try testing.expectError(error.FileNotFound, tmp.dir.access(io, stray, .{}));
        }
    }
}

test "cli: directories that cannot be used are named, without internal errors" {
    const io = testing.io;
    const allocator = testing.allocator;
    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    var buf: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = buf[0..try tmp.dir.realPath(io, &buf)];
    try tmp.dir.writeFile(io, .{ .sub_path = "main.doxa", .data = "entry function main() {}\n" });

    try tmp.dir.createDir(io, "unreadable.profmap", .default_dir);

    const Case = struct { args: []const []const u8, message: []const u8 };
    for ([_]Case{
        .{ .args = &.{ "run", "main.doxa", "--include=missing" }, .message = "--include=missing is not a directory" },
        .{ .args = &.{ "run", "main.doxa", "--cache-dir=main.doxa/cache" }, .message = "cannot create the build cache directory" },
        .{ .args = &.{ "compile", "main.doxa", "-o", "main.doxa/out" }, .message = "cannot create the output directory" },
        .{ .args = &.{ "report", "./unreadable" }, .message = "unreadable.profmap: a path names a directory where a file was expected" },
    }) |case| {
        const capture = try doxa.run(allocator, io, .{ .cwd = cwd, .args = case.args });
        defer capture.deinit(allocator);
        errdefer std.debug.print("expected \"{s}\" in:\n{s}\n", .{ case.message, capture.stderr });
        try expectExit(capture, 1);
        try testing.expect(std.mem.indexOf(u8, capture.stderr, case.message) != null);
        try testing.expect(std.mem.indexOf(u8, capture.stderr, "E8001") == null);
    }
}

test "cli: an executable moved without its lib says so" {
    const io = testing.io;
    const allocator = testing.allocator;
    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    var buf: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = buf[0..try tmp.dir.realPath(io, &buf)];
    try tmp.dir.createDir(io, "bin", .default_dir);
    try tmp.dir.writeFile(io, .{ .sub_path = "main.doxa", .data = "entry function main() {}\n" });
    const moved = try std.fs.path.join(allocator, &.{ cwd, "bin", std.fs.path.basename(doxa.exe) });
    defer allocator.free(moved);
    try std.Io.Dir.cwd().copyFile(doxa.exe, std.Io.Dir.cwd(), moved, io, .{});
    const capture = try process.run(allocator, io, .{ .cwd = cwd, .argv = &.{ moved, "run", "main.doxa" }, .timeout = harness.timeout() });
    defer capture.deinit(allocator);
    try expectExit(capture, 1);
    try testing.expect(std.mem.indexOf(u8, capture.stderr, "this doxa install is incomplete") != null);

    // With the rest of the install in place, the Zig it needs is still missing.
    try tmp.dir.createDirPath(io, "lib/std");
    try tmp.dir.createDirPath(io, "lib/runtime");
    try tmp.dir.writeFile(io, .{ .sub_path = "lib/std/std.doxa", .data = "" });
    try tmp.dir.writeFile(io, .{ .sub_path = "lib/runtime/doxa_rt.zig", .data = "" });
    const without_zig = try process.run(allocator, io, .{ .cwd = cwd, .argv = &.{ moved, "run", "main.doxa" }, .timeout = harness.timeout() });
    defer without_zig.deinit(allocator);
    errdefer std.debug.print("{s}\n", .{without_zig.stderr});
    try expectExit(without_zig, 1);
    try testing.expect(std.mem.indexOf(u8, without_zig.stderr, "the bundled Zig is missing") != null);
    try testing.expect(std.mem.indexOf(u8, without_zig.stderr, "FileNotFound") == null);
}

test "cli: a program builds with no home directory" {
    // Windows processes need more of their environment than this passes.
    if (@import("builtin").os.tag == .windows) return error.SkipZigTest;
    const io = testing.io;
    const allocator = testing.allocator;
    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    var buf: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = buf[0..try tmp.dir.realPath(io, &buf)];
    try tmp.dir.writeFile(io, .{ .sub_path = "main.doxa", .data = "zig Z { pub fn one() i64 { return 1; } }\nentry function main() {\n    @print(\"{Z.one()}\\n\")\n}\n" });

    var environ = try testing.environ.createMap(allocator);
    defer environ.deinit();
    for ([_][]const u8{ "HOME", "XDG_CACHE_HOME", "ZIG_GLOBAL_CACHE_DIR", "DOXA_SHARED_CACHE_DIR" }) |name| _ = environ.swapRemove(name);
    const capture = try doxa.run(allocator, io, .{ .cwd = cwd, .args = &.{ "run", "main.doxa" }, .environ_map = &environ });
    defer capture.deinit(allocator);
    try expectExit(capture, 0);
    try testing.expectEqualStrings("1", std.mem.trimEnd(u8, capture.stdout, "\r\n"));
    try tmp.dir.access(io, ".doxa-cache/zig-global", .{});
}

test "cli: unused declarations warn in source order, each by its kind" {
    const io = testing.io;
    const allocator = testing.allocator;
    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    var buf: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = buf[0..try tmp.dir.realPath(io, &buf)];
    try tmp.dir.writeFile(io, .{ .sub_path = "main.doxa", .data =
        \\struct Shape { public name :: string }
        \\const top is 3
        \\enum Color { Red, Blue }
        \\function idle() returns int { return 1 }
        \\struct Used { public n :: int }
        \\function take(first :: int, second :: Used) {}
        \\entry function main() {
        \\    const a is 4
        \\    const b is 5
        \\    const c is 6
        \\    take(1, $Used { n is 1 })
        \\}
        \\
    });
    const capture = try doxa.run(allocator, io, .{ .cwd = cwd, .args = &.{ "run", "main.doxa" } });
    defer capture.deinit(allocator);
    errdefer std.debug.print("{s}\n", .{capture.stderr});
    try expectExit(capture, 0);
    var from: usize = 0;
    for ([_][]const u8{
        "unused type 'Shape'",      "unused variable 'top'",     "unused type 'Color'", "unused function 'idle'",
        "unused parameter 'first'", "unused parameter 'second'", "unused variable 'a'", "unused variable 'b'",
        "unused variable 'c'",
    }) |warning| {
        errdefer std.debug.print("missing or out of order: {s}\n", .{warning});
        from = std.mem.indexOfPos(u8, capture.stderr, from, warning) orelse return error.TestUnexpectedResult;
    }
    try testing.expect(std.mem.indexOf(u8, capture.stderr, "'Used'") == null);
}

test "cli: the deepest file compiles whatever stack the system gives a program" {
    if (builtin.os.tag == .windows) return error.SkipZigTest;
    const allocator = testing.allocator;
    const io = testing.io;
    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    var buf: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = buf[0..try tmp.dir.realPath(io, &buf)];

    var arena: std.heap.ArenaAllocator = .init(allocator);
    defer arena.deinit();
    const tallest = try std.fs.path.join(arena.allocator(), &.{ doxa.root, "test/misc/tree_height_at_limit.doxa" });
    // Nested `each` takes the most stack of any statement.
    const levels = 250;
    var nested: std.Io.Writer.Allocating = .init(arena.allocator());
    try nested.writer.writeAll("const xs is [1]\n");
    for (0..levels) |level| try nested.writer.print("each x{d} in xs {{ ", .{level});
    try nested.writer.writeAll("@print(\"deep\\n\")" ++ " }" ** levels ++ "\n");
    try tmp.dir.writeFile(io, .{ .sub_path = "nested.doxa", .data = nested.written() });

    for ([_][]const u8{ tallest, "nested.doxa" }, [_][]const u8{ "766", "deep\n" }) |path, printed| {
        // Both limits, so that Zig's startup code cannot raise the soft one to
        // the 16 MiB it asks for on Linux. 8 MiB is what macOS gives.
        const capture = try process.run(allocator, io, .{
            .argv = &.{ "/bin/sh", "-c", "ulimit -s 8192 && exec \"$0\" run \"$1\"", doxa.exe, path },
            .cwd = cwd,
            .timeout = harness.timeout(),
        });
        defer capture.deinit(allocator);
        try expectExit(capture, 0);
        try testing.expectEqualStrings(printed, capture.stdout);
    }
}

test "peek displays source paths after folding and linking" {
    const allocator = testing.allocator;
    const doxa: harness.Doxa = try .init(allocator, testing.io);
    defer doxa.deinit(allocator);
    const capture = try doxa.run(allocator, testing.io, .{ .args = &.{ "run", "test/misc/peek_folded.doxa" } });
    defer capture.deinit(allocator);
    try expectExit(capture, 0);
    for ([_][]const u8{
        "] answer :: int is 42",
        "] limits.LIMIT :: int is 7",
        "] p.first :: int is 2",
        "] :: int is 3",
    }) |row| try testing.expect(std.mem.indexOf(u8, capture.stderr, row) != null);
}
