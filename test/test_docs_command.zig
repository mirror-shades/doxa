//! `doxa docs`, as a reader uses it. These drive the binary, so they run with
//! the program suites (`suites.zig`).

const std = @import("std");
const testing = std.testing;

const harness = @import("harness.zig");
const process = @import("process.zig");

fn expectEnd(capture: process.Capture, status: u8) !void {
    errdefer std.debug.print("{s}\n{s}\n", .{ capture.stdout, capture.stderr });
    try testing.expectEqual(process.End{ .exited = status }, capture.end);
}

test "doxa docs: each kind of name shows what it names" {
    const allocator = testing.allocator;
    const doxa: harness.Doxa = try .init(allocator, testing.io);
    defer doxa.deinit(allocator);
    const Case = struct { args: []const []const u8, shows: []const []const u8 };
    for ([_]Case{
        .{ .args = &.{}, .shows = &.{ "## Standard library\n", " http ", "## Intrinsics\n", "@slice", "## Guides\n", "\n  arrays ", "\n  math.md " } },
        .{ .args = &.{"std"}, .shows = &.{"## Standard library\n"} },
        .{ .args = &.{"http"}, .shows = &.{ "# std.http\n", "import http from @std()", "\n  readRequest ", "\n  Router.find ", "doxa docs stdlib#http" } },
        .{ .args = &.{"std.http"}, .shows = &.{"# std.http\n"} },
        .{ .args = &.{"http.readRequest"}, .shows = &.{ "# std.http.readRequest\n", "public function readRequest(connection :: int) returns ServerRequest | nothing | error.Err", "`nothing` when none has arrived" } },
        // Named without its module.
        .{ .args = &.{"readRequest"}, .shows = &.{"# std.http.readRequest\n"} },
        .{ .args = &.{"Request.new"}, .shows = &.{"# std.http.Request.new\n"} },
        // More than one is.
        .{ .args = &.{"delete"}, .shows = &.{ "\n  file.delete ", "\n  http.delete " } },
        // The fields a program may use, and no others.
        .{ .args = &.{"http.Route"}, .shows = &.{ "    public id :: int,\n        public pattern :: string,\n    }\n", "Route.param " } },
        .{ .args = &.{"http.WsOp"}, .shows = &.{"        Ping,\n"} },
        .{ .args = &.{"@slice"}, .shows = &.{ "@slice(collection: array | string, start: int, length: int)", "Panics on an" } },
        .{ .args = &.{"slice"}, .shows = &.{"# @slice\n"} },
        .{ .args = &.{"@"}, .shows = &.{ "\n  @length ", "\n  @floor " } },
        .{ .args = &.{"arrays"}, .shows = &.{"# Arrays\n"} },
        // A module and a guide of one name.
        .{ .args = &.{"math"}, .shows = &.{ "# std.math\n", "doxa docs math.md" } },
        .{ .args = &.{"math.md"}, .shows = &.{"division"} },
        .{ .args = &.{"control#defer"}, .shows = &.{"### defer\n"} },
        .{ .args = &.{"defer"}, .shows = &.{"### defer\n"} },
        .{ .args = &.{"if"}, .shows = &.{ "control#if--then--else", "control#if-vs-as" } },
        .{ .args = &.{ "--search", "READ", "request" }, .shows = &.{ "## Standard library\n", "  http.readRequest ", "## Guides\n", "  stdlib#http " } },
    }) |case| {
        const args = try std.mem.concat(allocator, []const u8, &.{ &.{"docs"}, case.args });
        defer allocator.free(args);
        const capture = try doxa.run(allocator, testing.io, .{ .args = args });
        defer capture.deinit(allocator);
        errdefer std.debug.print("arguments: {f}\n", .{std.json.fmt(case.args, .{})});
        try expectEnd(capture, 0);
        try testing.expectEqualStrings("", capture.stderr);
        for (case.shows) |text| {
            errdefer std.debug.print("expected \"{s}\" in:\n{s}\n", .{ text, capture.stdout });
            try testing.expect(std.mem.indexOf(u8, capture.stdout, text) != null);
        }
    }
}

test "doxa docs: a section ends where the next begins" {
    const allocator = testing.allocator;
    const doxa: harness.Doxa = try .init(allocator, testing.io);
    defer doxa.deinit(allocator);
    const capture = try doxa.run(allocator, testing.io, .{ .args = &.{ "docs", "control#defer" } });
    defer capture.deinit(allocator);
    try expectEnd(capture, 0);
    try testing.expect(std.mem.startsWith(u8, capture.stdout, "### defer\n"));
    try testing.expectEqual(1, std.mem.count(u8, capture.stdout, "### "));
}

test "doxa docs: what is not there is refused with a reason and exit 1" {
    const allocator = testing.allocator;
    const doxa: harness.Doxa = try .init(allocator, testing.io);
    defer doxa.deinit(allocator);
    const Case = struct { args: []const []const u8, message: []const u8 };
    for ([_]Case{
        .{ .args = &.{ "docs", "nowhere" }, .message = "nothing in the documentation is named 'nowhere'" },
        .{ .args = &.{ "docs", "http.nowhere" }, .message = "is named 'http.nowhere'" },
        .{ .args = &.{ "docs", "@nowhere" }, .message = "is named '@nowhere'" },
        .{ .args = &.{ "docs", "nowhere.md" }, .message = "is named 'nowhere.md'" },
        // Its pages are not files to be asked for by path.
        .{ .args = &.{ "docs", "../../LICENSE" }, .message = "is named '../../LICENSE'" },
        .{ .args = &.{ "docs", "control#nowhere" }, .message = "has no section 'nowhere'. It has:\n  control#control-flow\n" },
        .{ .args = &.{ "docs", "http", "get" }, .message = "takes one name" },
        .{ .args = &.{ "docs", "--bogus" }, .message = "unexpected argument '--bogus'" },
        .{ .args = &.{ "docs", "--search" }, .message = "needs a word" },
        .{ .args = &.{ "docs", "--search", " " }, .message = "needs a word" },
        .{ .args = &.{ "docs", "--search", "zzyzx" }, .message = "mentions 'zzyzx'" },
    }) |case| {
        const capture = try doxa.run(allocator, testing.io, .{ .args = case.args });
        defer capture.deinit(allocator);
        errdefer std.debug.print("arguments: {f}\n", .{std.json.fmt(case.args, .{})});
        try expectEnd(capture, 1);
        try testing.expectEqualStrings("", capture.stdout);
        errdefer std.debug.print("expected \"{s}\" in:\n{s}\n", .{ case.message, capture.stderr });
        try testing.expect(std.mem.indexOf(u8, capture.stderr, case.message) != null);
    }
}

test "doxa docs: every guide it lists opens, and every page is listed" {
    const allocator = testing.allocator;
    const io = testing.io;
    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);
    const listed = try doxa.run(allocator, io, .{ .args = &.{"docs"} });
    defer listed.deinit(allocator);
    try expectEnd(listed, 0);

    var opened: usize = 0;
    const list = listed.stdout[std.mem.indexOf(u8, listed.stdout, "## Guides\n").? + "## Guides\n".len ..];
    var lines = std.mem.tokenizeScalar(u8, list, '\n');
    while (lines.next()) |line| {
        // A summary's second line is indented further.
        if (line.len < 3 or line[2] == ' ') continue;
        const name = line[2 .. std.mem.indexOfScalarPos(u8, line, 2, ' ') orelse line.len];
        const guide = try doxa.run(allocator, io, .{ .args = &.{ "docs", name } });
        defer guide.deinit(allocator);
        errdefer std.debug.print("doxa docs {s}\n", .{name});
        try expectEnd(guide, 0);
        try testing.expect(std.mem.startsWith(u8, guide.stdout, "# "));
        // To a pipe, plain text.
        try testing.expect(std.mem.indexOfScalar(u8, guide.stdout, '\x1b') == null);
        opened += 1;
    }

    const index = try std.Io.Dir.cwd().readFileAlloc(io, "docs/index.md", allocator, .limited(1 << 20));
    defer allocator.free(index);
    const contributors = std.mem.indexOf(u8, index, "## For contributors").?;
    var pages: usize = 0;
    for ([_][]const u8{ "", "getstarted/" }) |under| {
        const path = try std.fmt.allocPrint(allocator, "docs/{s}", .{under});
        defer allocator.free(path);
        var dir = try std.Io.Dir.cwd().openDir(io, path, .{ .iterate = true });
        defer dir.close(io);
        var entries = dir.iterate();
        while (try entries.next(io)) |entry| {
            if (!std.mem.endsWith(u8, entry.name, ".md") or std.mem.eql(u8, entry.name, "index.md")) continue;
            const link = try std.fmt.allocPrint(allocator, "]({s}{s})", .{ under, entry.name });
            defer allocator.free(link);
            errdefer std.debug.print("docs/index.md does not list {s}{s}\n", .{ under, entry.name });
            const at = std.mem.indexOf(u8, index, link) orelse return error.PageNotListed;
            // The generated reference is what `lib/std` already says.
            if (at < contributors and !std.mem.eql(u8, entry.name, "stdlib-api.md")) pages += 1;
        }
    }
    try testing.expectEqual(pages, opened);
}
