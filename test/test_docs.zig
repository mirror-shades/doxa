//! The code in the documentation, held to the compiler.
//!
//! Every fence in README.md, demo/README.md and docs/ names its language, and
//! each `doxa` one is compiled as a file of its own. How a page marks one up:
//!
//! - A line commented `✗ E1015` reports that error, and no other line reports
//!   any. A line that only faults when it runs says so without a code.
//! - `<!-- given` … `-->` before a fence holds what the code needs and the page
//!   leaves out. `<!-- given geometry.doxa` holds a file beside it instead.
//! - `<!-- prints -->` before a `text` fence runs the `doxa` one before it and
//!   compares what both streams wrote. The program is `main.doxa`.
//!
//! What is not Doxa (a syntax sketch, output, a grammar) is a `text` fence.
//! Links inside docs/ are MkDocs' to check (`mkdocs build --strict` in CI).

const std = @import("std");
const testing = std.testing;
const Io = std.Io;
const Allocator = std.mem.Allocator;

const harness = @import("harness.zig");

/// Pages outside docs/, whose links MkDocs does not see.
const loose_pages = [_][]const u8{ "README.md", "demo/README.md" };

/// Generated from std/, and holding signatures rather than programs.
const generated_page = "stdlib-api.md";

const File = struct { path: []const u8, text: []const u8 };

const Snippet = struct {
    page: []const u8,
    /// The page's line its first line is on.
    line: usize,
    given: []const u8,
    files: []const File,
    code: []const u8,
    /// What running it writes, when the page says.
    prints: ?[]const u8 = null,
};

test "docs: every Doxa snippet does what its page says" {
    const gpa = testing.allocator;
    const io = testing.io;
    var arena_state: std.heap.ArenaAllocator = .init(gpa);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    const doxa: harness.Doxa = try .init(gpa, io);
    defer doxa.deinit(gpa);

    var problems: Io.Writer.Allocating = .init(arena);
    var snippets: std.ArrayList(Snippet) = .empty;
    for (try pages(arena, io)) |page| {
        const text = try Io.Dir.cwd().readFileAlloc(io, page, arena, .limited(1 << 22));
        try collect(arena, page, text, &snippets, &problems.writer);
    }
    try testing.expect(snippets.items.len > 100);

    var work: Work = .{ .gpa = gpa, .io = io, .doxa = doxa, .snippets = snippets.items, .results = try arena.alloc(Allocating, snippets.items.len) };
    for (work.results) |*result| result.* = .init(gpa);
    defer for (work.results) |*result| result.deinit();
    // Claimed here, one at a time: on macOS, creating a lock file that another
    // thread is creating can fail with `FileNotFound`.
    var slots: std.ArrayList(harness.Slot) = .empty;
    defer for (slots.items) |slot| slot.release(gpa, io);
    for (0..@min(4, try std.Thread.getCpuCount())) |_| try slots.append(arena, try .claim(gpa, io, "docs"));
    {
        var group: Io.Group = .init;
        defer group.cancel(io);
        for (slots.items) |slot| try group.concurrent(io, Work.run, .{ &work, slot.path });
        try group.await(io);
    }
    for (work.results) |*result| try problems.writer.writeAll(result.written());

    if (problems.written().len == 0) return;
    std.debug.print("\n{s}", .{problems.written()});
    return error.DocsDisagreeWithCompiler;
}

test "docs: the README's example is demo/bf.doxa, which runs" {
    const gpa = testing.allocator;
    const io = testing.io;
    const readme = try Io.Dir.cwd().readFileAlloc(io, "README.md", gpa, .limited(1 << 20));
    defer gpa.free(readme);
    const demo = try Io.Dir.cwd().readFileAlloc(io, "demo/bf.doxa", gpa, .limited(1 << 20));
    defer gpa.free(demo);
    const program = try Io.Dir.cwd().readFileAlloc(io, "demo/tests/hello.bf", gpa, .limited(1 << 20));
    defer gpa.free(program);
    try testing.expect(std.mem.indexOf(u8, readme, std.mem.trimEnd(u8, demo, "\n")) != null);

    const doxa: harness.Doxa = try .init(gpa, io);
    defer doxa.deinit(gpa);
    const capture = try doxa.run(gpa, io, .{ .args = &.{ "run", "demo/bf.doxa", "--", program } });
    defer capture.deinit(gpa);
    try testing.expectEqualStrings("Hello World!\n", capture.stdout);
}

test "docs: the WebSocket demo compiles" {
    const gpa = testing.allocator;
    const io = testing.io;
    const doxa: harness.Doxa = try .init(gpa, io);
    defer doxa.deinit(gpa);
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const output = try tmp.dir.realPathFileAlloc(io, ".", gpa);
    defer gpa.free(output);
    const binary = try std.fs.path.join(gpa, &.{ output, "echo" });
    defer gpa.free(binary);
    // It serves until it is stopped, so it is not run.
    const compiled = try doxa.run(gpa, io, .{ .args = &.{ "compile", "--strip", "demo/ws/echo.doxa", "-o", binary } });
    defer compiled.deinit(gpa);
    if (!compiled.succeeded()) std.debug.print("{s}\n", .{compiled.stderr});
    try testing.expect(compiled.succeeded());
}

test "docs: the README pages link to files that exist" {
    const gpa = testing.allocator;
    const io = testing.io;
    var missing = false;
    for (loose_pages) |page| {
        const text = try Io.Dir.cwd().readFileAlloc(io, page, gpa, .limited(1 << 20));
        defer gpa.free(text);
        var rest: []const u8 = text;
        while (std.mem.indexOf(u8, rest, "](")) |at| {
            rest = rest[at + 2 ..];
            const target = rest[0 .. std.mem.indexOfAny(u8, rest, ")\n") orelse rest.len];
            const path = target[0 .. std.mem.indexOfScalar(u8, target, '#') orelse target.len];
            if (path.len == 0 or std.mem.indexOf(u8, target, "://") != null) continue;
            const full = try std.fs.path.join(gpa, &.{ std.fs.path.dirname(page) orelse ".", path });
            defer gpa.free(full);
            Io.Dir.cwd().access(io, full, .{}) catch {
                std.debug.print("{s} links to {s}, which does not exist\n", .{ page, target });
                missing = true;
            };
        }
    }
    try testing.expect(!missing);
}

/// Every page whose code is checked. `docs/drafts` is not part of the site.
fn pages(arena: Allocator, io: Io) ![]const []const u8 {
    var found: std.ArrayList([]const u8) = .empty;
    try found.appendSlice(arena, &loose_pages);
    for ([_][]const u8{ "docs", "docs/getstarted" }) |directory| {
        var dir = try Io.Dir.cwd().openDir(io, directory, .{ .iterate = true });
        defer dir.close(io);
        var entries = dir.iterate();
        while (try entries.next(io)) |entry| {
            if (!std.mem.endsWith(u8, entry.name, ".md") or std.mem.eql(u8, entry.name, generated_page)) continue;
            try found.append(arena, try std.fmt.allocPrint(arena, "{s}/{s}", .{ directory, entry.name }));
        }
    }
    std.mem.sort([]const u8, found.items, {}, struct {
        fn before(_: void, a: []const u8, b: []const u8) bool {
            return std.mem.lessThan(u8, a, b);
        }
    }.before);
    return found.items;
}

/// Adds the `doxa` fences of `text`, with what the page says about each.
fn collect(arena: Allocator, page: []const u8, text: []const u8, snippets: *std.ArrayList(Snippet), problems: *Io.Writer) !void {
    var given: []const u8 = "";
    var files: std.ArrayList(File) = .empty;
    var prints = false;
    const first = snippets.items.len;

    var lines = std.mem.splitScalar(u8, text, '\n');
    var number: usize = 0;
    while (lines.next()) |raw| {
        number += 1;
        const line = std.mem.trim(u8, raw, " \r");
        if (std.mem.eql(u8, line, "<!-- prints -->")) {
            prints = true;
        } else if (std.mem.startsWith(u8, line, "<!-- given")) {
            const path = std.mem.trim(u8, line["<!-- given".len..], " ");
            const body = try block(arena, &lines, &number, 0, "-->");
            if (path.len == 0) given = body else try files.append(arena, .{ .path = path, .text = body });
        } else if (std.mem.startsWith(u8, line, "```")) {
            const opened = number;
            const language = line["```".len..];
            const indent = std.mem.indexOfScalar(u8, raw, '`').?;
            const body = block(arena, &lines, &number, indent, "```") catch |err| switch (err) {
                error.UnterminatedBlock => return problems.print("{s}:{d}: this fence is never closed\n", .{ page, opened }),
                else => |e| return e,
            };
            if (language.len == 0) {
                try problems.print("{s}:{d}: this fence names no language; use `text` for what is not code\n", .{ page, opened });
            } else if (std.mem.eql(u8, language, "doxa")) {
                try snippets.append(arena, .{ .page = page, .line = opened + 1, .given = given, .files = files.items, .code = body });
            } else if (prints) {
                if (snippets.items.len == first) {
                    try problems.print("{s}:{d}: `prints` follows no `doxa` fence\n", .{ page, opened });
                } else snippets.items[snippets.items.len - 1].prints = body;
            }
            given = "";
            files = .empty;
            prints = false;
        }
    }
}

/// The lines up to the one that is `end`, without `indent` leading spaces.
fn block(arena: Allocator, lines: *std.mem.SplitIterator(u8, .scalar), number: *usize, indent: usize, end: []const u8) ![]const u8 {
    var body: std.ArrayList(u8) = .empty;
    while (lines.next()) |raw| {
        number.* += 1;
        const line = std.mem.trimEnd(u8, raw, "\r");
        if (std.mem.eql(u8, std.mem.trim(u8, line, " "), end)) return body.items;
        const spaces = std.mem.indexOfNone(u8, line, " ") orelse line.len;
        try body.appendSlice(arena, line[@min(indent, spaces)..]);
        try body.append(arena, '\n');
    }
    return error.UnterminatedBlock;
}

const Allocating = Io.Writer.Allocating;

const Work = struct {
    gpa: Allocator,
    io: Io,
    doxa: harness.Doxa,
    snippets: []const Snippet,
    /// What is wrong with each, in page order.
    results: []Allocating,
    next: std.atomic.Value(usize) = .init(0),

    fn run(work: *Work, workspace: []const u8) void {
        while (true) {
            const index = work.next.fetchAdd(1, .monotonic);
            if (index >= work.snippets.len) return;
            const w = &work.results[index].writer;
            work.check(workspace, work.snippets[index], w) catch |err| w.print("{s}:{d}: {t}\n", .{ work.snippets[index].page, work.snippets[index].line, err }) catch {};
        }
    }

    fn check(work: *Work, workspace: []const u8, snippet: Snippet, w: *Io.Writer) !void {
        var arena_state: std.heap.ArenaAllocator = .init(work.gpa);
        defer arena_state.deinit();
        const arena = arena_state.allocator();
        const io = work.io;

        const project = try std.fs.path.join(arena, &.{ workspace, "project" });
        const cwd = Io.Dir.cwd();
        try cwd.deleteTree(io, project);
        var dir = try cwd.createDirPathOpen(io, project, .{});
        defer dir.close(io);
        try dir.writeFile(io, .{ .sub_path = "main.doxa", .data = try std.mem.concat(arena, u8, &.{ snippet.given, snippet.code }) });
        for (snippet.files) |file| {
            if (std.fs.path.dirname(file.path)) |parent| try dir.createDirPath(io, parent);
            try dir.writeFile(io, .{ .sub_path = file.path, .data = file.text });
        }

        const cache = try std.fmt.allocPrint(arena, "--cache-dir={s}", .{try std.fs.path.join(arena, &.{ workspace, "cache" })});
        const compiled = try work.doxa.run(arena, io, .{ .args = &.{ "compile", cache, "--strip", "main.doxa", "-o", "main" }, .cwd = project });
        const first = std.mem.count(u8, snippet.given, "\n");
        var lines = std.mem.splitScalar(u8, std.mem.trimEnd(u8, snippet.code, "\n"), '\n');
        const reported = try errors(arena, compiled.stderr);
        if (reported.items.len == 0 and !compiled.succeeded())
            try w.print("{s}:{d}: it does not compile: {any}\n{s}\n", .{ snippet.page, snippet.line, compiled.end, compiled.stderr });
        var number = first;
        while (lines.next()) |line| {
            number += 1;
            const expected = promised(line);
            var met = expected == null;
            for (reported.items) |*found| {
                if (found.line != number) continue;
                found.seen = true;
                if (expected != null and std.mem.eql(u8, found.code, expected.?)) {
                    met = true;
                } else try w.print("{s}:{d}: {s}\n", .{ snippet.page, snippet.line + number - first - 1, found.message });
            }
            if (!met) try w.print("{s}:{d}: no {s} is reported here\n", .{ snippet.page, snippet.line + number - first - 1, expected.? });
        }
        for (reported.items) |found| {
            if (!found.seen) try w.print("{s}:{d}: outside the snippet: {s}\n", .{ snippet.page, snippet.line, found.message });
        }

        const prints = snippet.prints orelse return;
        const ran = try work.doxa.run(arena, io, .{ .args = &.{ "run", cache, "main.doxa" }, .cwd = project });
        if (try interleaves(arena, prints, ran.stdout, try withoutDiagnostics(arena, ran.stderr))) return;
        try w.print("{s}:{d}: it prints something else\nstdout:\n{s}\nstderr:\n{s}\n", .{ snippet.page, snippet.line, ran.stdout, ran.stderr });
    }
};

/// The code a line's comment says it reports: the `E1015` of `✗ E1015`.
fn promised(line: []const u8) ?[]const u8 {
    const mark = "✗ E";
    const at = std.mem.indexOf(u8, line, mark) orelse return null;
    const code = line[at + mark.len - 1 ..];
    return code[0..@min(code.len, 5)];
}

const Reported = struct { line: usize, code: []const u8, message: []const u8, seen: bool = false };

/// The errors of main.doxa: `Doxa: [CompileTime][Error][E1003] <path>:1:5: …`.
fn errors(arena: Allocator, stderr: []const u8) !std.ArrayList(Reported) {
    const head = "Doxa: [CompileTime][Error][";
    var found: std.ArrayList(Reported) = .empty;
    var lines = std.mem.splitScalar(u8, stderr, '\n');
    while (lines.next()) |raw| {
        const line = std.mem.trimEnd(u8, raw, "\r");
        if (!std.mem.startsWith(u8, line, head)) continue;
        const file = "main.doxa:";
        const place = if (std.mem.indexOf(u8, line, file)) |at| line[at + file.len ..] else "";
        const digits = place[0 .. std.mem.indexOfNone(u8, place, "0123456789") orelse place.len];
        try found.append(arena, .{
            .line = std.fmt.parseInt(usize, digits, 10) catch 0,
            .code = line[head.len..][0..5],
            .message = line["Doxa: [CompileTime][Error]".len..],
        });
    }
    return found;
}

/// What the program wrote to stderr, without the compiler's warnings about it
/// and the source lines they quote (`  12 | text`, `     | ^ …`).
fn withoutDiagnostics(arena: Allocator, stderr: []const u8) ![]const u8 {
    var kept: std.ArrayList(u8) = .empty;
    var lines = std.mem.splitScalar(u8, stderr, '\n');
    while (lines.next()) |line| {
        const margin = std.mem.trimStart(u8, line, " 0123456789");
        if (std.mem.startsWith(u8, line, "Doxa: ") or (margin.len < line.len and std.mem.startsWith(u8, margin, "|"))) continue;
        try kept.appendSlice(arena, line);
        try kept.append(arena, '\n');
    }
    return kept.items;
}

/// Whether `page` is the lines of `out` and of `err`, each in order. Two pipes
/// do not say which line came first.
fn interleaves(arena: Allocator, page: []const u8, out: []const u8, err: []const u8) !bool {
    var streams = [_]std.mem.SplitIterator(u8, .scalar){
        std.mem.splitScalar(u8, try normalized(arena, out), '\n'),
        std.mem.splitScalar(u8, try normalized(arena, err), '\n'),
    };
    var lines = std.mem.splitScalar(u8, try normalized(arena, page), '\n');
    next: while (lines.next()) |line| {
        for (&streams) |*stream| {
            const wrote = stream.peek() orelse continue;
            if (stream.index == null or !std.mem.eql(u8, line, wrote)) continue;
            _ = stream.next();
            continue :next;
        }
        return line.len == 0 and lines.peek() == null;
    }
    for (&streams) |*stream| if (stream.peek()) |left| if (left.len != 0) return false;
    return true;
}

fn normalized(arena: Allocator, text: []const u8) ![]const u8 {
    const plain = try std.mem.replaceOwned(u8, arena, text, "\r\n", "\n");
    return std.mem.trimEnd(u8, plain, "\n");
}

test "docs: output from two streams is matched in order" {
    var arena_state: std.heap.ArenaAllocator = .init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();
    try testing.expect(try interleaves(arena, "a\nx\nb\n", "a\nb\n", "x\r\n"));
    try testing.expect(try interleaves(arena, "a\n", "a", ""));
    try testing.expect(!try interleaves(arena, "b\na\n", "a\nb\n", ""));
    try testing.expect(!try interleaves(arena, "a\n", "a\nb\n", ""));
    try testing.expect(!try interleaves(arena, "a\nb\n", "a\n", ""));
}

test "docs: a promised error is the code after the mark" {
    try testing.expectEqualStrings("E1015", promised("medals[0] is 1  # ✗ E1015: it is const").?);
    try testing.expect(promised("grow(^f)  # ✗ faults: it changed length") == null);
}
