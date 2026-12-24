//! The no-crash gate: an invalid program must end in a located diagnostic,
//! never in a crash, a hang, an internal error or a message naming the
//! compiler's own internals.
//!
//! - **The corpus** (`test/negative/*.doxa`): programs that once broke this.
//!   Each must be refused cleanly. A test, run with the program suites.
//! - **The fuzzer** (`zig build negative-fuzz -- [--seed N] [--cases N]`):
//!   mutates the programs in `test/misc`, compiles each mutant, and fails if any
//!   is not judged clean. Each case's mutation comes from the seed and its index
//!   alone, so a seed reproduces its cases on every machine and thread count.
//!   It works on a copy of `test/misc` under `.zig-cache`, never the checkout.

const std = @import("std");
const builtin = @import("builtin");
const Io = std.Io;
const Allocator = std.mem.Allocator;

const process = @import("process.zig");

/// Why a compile's ending was not clean, or null if it was: it compiled, or
/// it failed with nothing but located diagnostics written for the user.
/// `source` is the program and `public` the standard library's source: a
/// message may repeat the names either declares (`ZigError`).
pub fn judge(capture: process.Capture, source: []const u8, public: []const u8) ?[]const u8 {
    const status = switch (capture.end) {
        .timed_out => return "it timed out",
        .abnormal => return "it ended abnormally (a signal or crash)",
        .exited => |status| status,
    };
    if (status > 1) return "it exited with a status above 1";
    var errors: usize = 0;
    var lines = std.mem.splitScalar(u8, capture.stderr, '\n');
    while (lines.next()) |raw| {
        const line = std.mem.trimEnd(u8, raw, "\r");
        // A diagnostic quotes the program, which may spell anything.
        if (isSnippet(line)) continue;
        for ([_][]const u8{ "[Internal]", "E8001", "reached unreachable code", "Segmentation fault" }) |marker| {
            if (std.mem.indexOf(u8, line, marker) != null) return "it reported an internal error or panicked";
        }
        // Zig's own panic report, not a message about the `@panic` builtin.
        if (std.mem.startsWith(u8, line, "panic: ") or
            (std.mem.startsWith(u8, line, "thread ") and std.mem.indexOf(u8, line, " panic: ") != null))
            return "it reported an internal error or panicked";
        if (status == 0 or !std.mem.startsWith(u8, line, "Doxa: ")) continue;
        const diagnostic = parse(line) orelse return "it printed a diagnostic without a code and location";
        if (diagnostic.is_error) errors += 1;
        // E7015 relays Zig's own words about the program's inline Zig
        // (`'@EnumLiteral()'`), which are not the compiler's internals.
        if (!std.mem.eql(u8, diagnostic.code, "E7015") and leaks(diagnostic.message, source, public)) return "a message names the compiler's internals";
    }
    if (status == 1 and errors == 0) return "it failed without a located error";
    return null;
}

/// A line of the source a diagnostic shows: `  12 | text` or `     | ^ ...`.
fn isSnippet(line: []const u8) bool {
    const rest = std.mem.trimStart(u8, line, " ");
    const digits = std.mem.trimStart(u8, rest, "0123456789");
    return std.mem.startsWith(u8, std.mem.trimStart(u8, digits, " "), "|");
}

const Diagnostic = struct { is_error: bool, code: []const u8, message: []const u8 };

/// `Doxa: [CompileTime][Error][E2001] <path>:<line>:<col>: <message>`.
fn parse(line: []const u8) ?Diagnostic {
    var rest = line["Doxa: ".len..];
    const is_error = if (std.mem.startsWith(u8, rest, "[CompileTime][Error][")) true else if (std.mem.startsWith(u8, rest, "[CompileTime][Warning][")) false else return null;
    rest = rest[std.mem.indexOfScalar(u8, rest, ']').? + 1 ..];
    rest = rest[std.mem.indexOfScalar(u8, rest, ']').? + 1 ..];
    const close = std.mem.indexOfScalar(u8, rest, ']') orelse return null;
    if (!std.mem.startsWith(u8, rest, "[")) return null;
    const code = rest[1..close];
    if (code.len != 5 or (code[0] != 'E' and code[0] != 'W')) return null;
    for (code[1..]) |byte| if (!std.ascii.isDigit(byte)) return null;
    rest = rest[close + 1 ..];
    if (!std.mem.startsWith(u8, rest, " ")) return null;
    // A path may hold ':' (`C:\`), so take the first ": " after `:<line>:<col>`.
    var from: usize = 0;
    while (std.mem.indexOfPos(u8, rest, from, ": ")) |at| : (from = at + 1) {
        if (endsWithLocation(rest[0..at])) return .{ .is_error = is_error, .code = code, .message = rest[at + 2 ..] };
    }
    return null;
}

fn endsWithLocation(text: []const u8) bool {
    var end = text.len;
    for (0..2) |_| {
        var start = end;
        while (start > 0 and std.ascii.isDigit(text[start - 1])) start -= 1;
        if (start == end or start == 0 or text[start - 1] != ':') return false;
        end = start - 1;
    }
    return end > 0;
}

/// Whether `message` names something of the compiler's rather than the
/// program's: a Zig error (`ExpectedRightOperand`, `error.Foo`) or a token
/// kind (`NEWLINE`, `LEFT_PAREN`). A word the program itself spells is its own,
/// and so is code a message quotes in backticks (an inline-Zig type).
fn leaks(message: []const u8, source: []const u8, public: []const u8) bool {
    var index: usize = 0;
    while (index < message.len) {
        if (message[index] == '`') {
            const close = std.mem.indexOfScalarPos(u8, message, index + 1, '`') orelse message.len - 1;
            index = close + 1;
            continue;
        }
        if (!isWordByte(message[index])) {
            index += 1;
            continue;
        }
        const start = index;
        while (index < message.len and (isWordByte(message[index]) or message[index] == '.')) index += 1;
        const word = std.mem.trimEnd(u8, message[start..index], ".");
        if (internalName(word) and std.mem.indexOf(u8, source, word) == null and
            std.mem.indexOf(u8, public, word) == null) return true;
    }
    return false;
}

fn isWordByte(byte: u8) bool {
    return std.ascii.isAlphanumeric(byte) or byte == '_';
}

fn internalName(word: []const u8) bool {
    if (std.mem.startsWith(u8, word, "error.")) return true;
    if (std.mem.indexOfScalar(u8, word, '.') != null) return false;
    var upper: usize = 0;
    var lower: usize = 0;
    var other: usize = 0;
    for (word) |byte| {
        if (std.ascii.isUpper(byte)) upper += 1 else if (std.ascii.isLower(byte)) lower += 1 else if (byte != '_') other += 1;
    }
    if (other > 0) return false;
    // CamelCase with two humps or more.
    if (std.ascii.isUpper(word[0]) and lower > 0 and upper >= 2) return true;
    // A token kind: capitals of three letters or more, none lower case.
    if (lower == 0 and upper >= 3) {
        for ([_][]const u8{ "ASCII", "UTF", "LSP", "URI", "NOT", "AND", "XOR" }) |plain| {
            if (std.mem.eql(u8, word, plain)) return false;
        }
        return true;
    }
    return false;
}

// ---------------------------------------------------------------------------
// Mutation

const tokens = [_][]const u8{
    "{",     "}",      "(",      ")",       "[",        "]",      "is",       "::",      ",",     ".",
    "^",     "as",     "else",   "if",      "then",     "return", "function", "struct",  "enum",  "union",
    "group", "int",    "string", "nothing", "0",        "-1",     "\"",       "@print(", "each",  "in",
    "while", "match",  "const",  "var",     "|",        "and",    "or",       "not",     "zig",   "?",
    "$",     "#",      "\n",     "this",    "public",   "exists", "forall",   "where",   "entry", "returns",
    "{x}",   "\"\\u{", "...",    "to",      "@length(", "0x",     "1e",       "##",      "->",    "method",
};

/// The type names a `swap_type` replaces, and what it may put in their place.
const type_names = [_][]const u8{ "int", "float", "byte", "string", "tetra", "nothing" };
const type_spellings = type_names ++ [_][]const u8{ "int[]", "string[]", "float[]", "tetra[]" };

/// What a `swap_literal` may put in a literal's place: one of each kind.
const literals = [_][]const u8{ "42", "-7", "3.5", "0", "\"text\"", "\"\"", "true", "false", "both", "neither", "nothing", "[1, 2]", "[\"a\"]", "[]" };

const Op = enum {
    truncate,
    delete,
    duplicate,
    insert,
    swap_lines,
    replace_word,
    /// A type name becomes another type: `int` to `string[]`.
    swap_type,
    /// A literal becomes one of another type: `42` to `"text"`.
    swap_literal,
};

/// Edits of `text`, chosen by `random`. A third of cases only swap types and
/// literals: the program still parses, so the edit reaches the type checker
/// and code generation instead of stopping at a syntax error.
fn mutate(gpa: Allocator, random: std.Random, text: []const u8, ops: *std.ArrayList(Op)) ![]u8 {
    var current: std.ArrayList(u8) = .empty;
    errdefer current.deinit(gpa);
    try current.appendSlice(gpa, text);
    const typed_only = random.uintLessThan(u8, 3) == 0;
    const count = if (typed_only) random.intRangeAtMost(usize, 1, 2) else random.intRangeAtMost(usize, 1, 3);
    for (0..count) |_| {
        const items = current.items;
        if (items.len == 0) break;
        const op: Op = if (typed_only) (if (random.boolean()) .swap_type else .swap_literal) else random.enumValue(Op);
        try ops.append(gpa, op);
        const at = random.uintLessThan(usize, items.len);
        switch (op) {
            .truncate => current.shrinkRetainingCapacity(at),
            .delete => {
                const end = @min(items.len, at + random.intRangeAtMost(usize, 1, 40));
                try current.replaceRange(gpa, at, end - at, "");
            },
            .duplicate => {
                const end = @min(items.len, at + random.intRangeAtMost(usize, 1, 80));
                const copy = try gpa.dupe(u8, items[at..end]);
                defer gpa.free(copy);
                try current.insertSlice(gpa, end, copy);
            },
            .insert => {
                const word = tokens[random.uintLessThan(usize, tokens.len)];
                try current.insertSlice(gpa, at, " ");
                try current.insertSlice(gpa, at + 1, word);
                try current.insertSlice(gpa, at + 1 + word.len, " ");
            },
            .swap_lines => {
                var starts: std.ArrayList(usize) = .empty;
                defer starts.deinit(gpa);
                try starts.append(gpa, 0);
                for (items, 0..) |byte, i| if (byte == '\n') try starts.append(gpa, i + 1);
                if (starts.items.len < 3) continue;
                var first = random.uintLessThan(usize, starts.items.len);
                var second = random.uintLessThan(usize, starts.items.len);
                if (first == second) continue;
                if (first > second) std.mem.swap(usize, &first, &second);
                const line = struct {
                    fn of(all: []const u8, begins: []const usize, n: usize) []const u8 {
                        const begin = begins[n];
                        const end = if (n + 1 < begins.len) begins[n + 1] - 1 else all.len;
                        return all[begin..end];
                    }
                };
                const a = try gpa.dupe(u8, line.of(items, starts.items, first));
                defer gpa.free(a);
                const b = try gpa.dupe(u8, line.of(items, starts.items, second));
                defer gpa.free(b);
                const b_at = starts.items[second];
                try current.replaceRange(gpa, b_at, b.len, a);
                try current.replaceRange(gpa, starts.items[first], a.len, b);
            },
            .replace_word => {
                var begin = at;
                while (begin < items.len and !(std.ascii.isAlphabetic(items[begin]) or items[begin] == '_')) begin += 1;
                if (begin == items.len) continue;
                var end = begin;
                while (end < items.len and isWordByte(items[end])) end += 1;
                try current.replaceRange(gpa, begin, end - begin, tokens[random.uintLessThan(usize, tokens.len)]);
            },
            .swap_type => {
                const span = findFrom(items, at, typeNameAt) orelse continue;
                const was = items[span.begin..span.end];
                var with = type_spellings[random.uintLessThan(usize, type_spellings.len)];
                if (std.mem.eql(u8, with, was)) with = type_spellings[(indexOf(&type_spellings, with) + 1) % type_spellings.len];
                try current.replaceRange(gpa, span.begin, span.end - span.begin, with);
            },
            .swap_literal => {
                const span = findFrom(items, at, literalAt) orelse continue;
                const was = items[span.begin..span.end];
                var with = literals[random.uintLessThan(usize, literals.len)];
                if (std.mem.eql(u8, with, was)) with = literals[(indexOf(&literals, with) + 1) % literals.len];
                try current.replaceRange(gpa, span.begin, span.end - span.begin, with);
            },
        }
    }
    return current.toOwnedSlice(gpa);
}

const Span = struct { begin: usize, end: usize };

/// The first span `at_fn` finds at or after `from`, wrapping to the start.
fn findFrom(text: []const u8, from: usize, comptime at_fn: fn ([]const u8, usize) ?usize) ?Span {
    for ([_][2]usize{ .{ from, text.len }, .{ 0, from } }) |range| {
        var i = range[0];
        while (i < range[1]) : (i += 1) {
            if (at_fn(text, i)) |end| return .{ .begin = i, .end = end };
        }
    }
    return null;
}

fn startsWord(text: []const u8, i: usize) bool {
    return i == 0 or !(isWordByte(text[i - 1]) or text[i - 1] == '.' or text[i - 1] == '@');
}

fn wordEnd(text: []const u8, i: usize) usize {
    var end = i;
    while (end < text.len and isWordByte(text[end])) end += 1;
    return end;
}

/// The end of a whole-word type name starting at `i`.
fn typeNameAt(text: []const u8, i: usize) ?usize {
    if (!startsWord(text, i)) return null;
    const end = wordEnd(text, i);
    for (type_names) |name| if (std.mem.eql(u8, text[i..end], name)) return end;
    return null;
}

/// The end of a number, string, or tetra literal starting at `i`.
fn literalAt(text: []const u8, i: usize) ?usize {
    if (!startsWord(text, i)) return null;
    const byte = text[i];
    if (std.ascii.isDigit(byte)) {
        var end = i;
        while (end < text.len and (std.ascii.isAlphanumeric(text[end]) or text[end] == '.' or text[end] == '_')) end += 1;
        return end;
    }
    if (byte == '"') {
        var end = i + 1;
        while (end < text.len and text[end] != '"' and text[end] != '\n') : (end += 1) {
            if (text[end] == '\\') end += 1;
        }
        return if (end < text.len and text[end] == '"') end + 1 else null;
    }
    const end = wordEnd(text, i);
    for ([_][]const u8{ "true", "false", "both", "neither" }) |word| if (std.mem.eql(u8, text[i..end], word)) return end;
    return null;
}

fn indexOf(list: []const []const u8, item: []const u8) usize {
    for (list, 0..) |entry, i| if (std.mem.eql(u8, entry, item)) return i;
    unreachable;
}

// ---------------------------------------------------------------------------
// The fuzzer

const usage =
    \\usage: zig build negative-fuzz -- [--seed N] [--cases N] [--jobs N]
    \\Compiles N mutants of test/misc and test/syntax (default seed 1, 1000
    \\cases, one job per CPU) and fails if any ends in anything but located
    \\diagnostics.
    \\
;

const Fuzz = struct {
    gpa: Allocator,
    io: Io,
    doxa: []const u8,
    /// The copy of the repository's `test/misc` and `test/syntax`, and the
    /// directory every compile runs in.
    workspace: []const u8,
    sources: []const []const u8,
    texts: []const []const u8,
    /// Every `std/*.doxa` file, end to end: the names users may see.
    public: []const u8,
    seed: u64,
    next: std.atomic.Value(usize) = .init(0),
    results: []Result,

    const Result = struct {
        source: usize = 0,
        /// Null when clean.
        reason: ?[]const u8 = null,
        compiled: bool = false,
        ops: []const Op = &.{},
        mutant: []const u8 = "",
        stderr: []const u8 = "",
    };

    fn work(fuzz: *Fuzz, job: usize) void {
        while (true) {
            const index = fuzz.next.fetchAdd(1, .monotonic);
            if (index >= fuzz.results.len) return;
            fuzz.case(job, index) catch |err| {
                fuzz.results[index].reason = @errorName(err);
            };
        }
    }

    fn case(fuzz: *Fuzz, job: usize, index: usize) !void {
        const gpa = fuzz.gpa;
        const io = fuzz.io;
        var prng: std.Random.DefaultPrng = .init(fuzz.seed *% 0x9E3779B97F4A7C15 +% index);
        const random = prng.random();
        const result = &fuzz.results[index];
        result.source = random.uintLessThan(usize, fuzz.sources.len);
        var ops: std.ArrayList(Op) = .empty;
        defer ops.deinit(gpa);
        const mutant = try mutate(gpa, random, fuzz.texts[result.source], &ops);
        var keep = false;
        defer if (!keep) gpa.free(mutant);

        // Beside its source, so its relative imports still resolve.
        const dir = std.fs.path.dirname(fuzz.sources[result.source]) orelse ".";
        const name = try std.fmt.allocPrint(gpa, "{s}/.mutant-{d}.doxa", .{ dir, index });
        defer gpa.free(name);
        const ws = try Io.Dir.cwd().openDir(io, fuzz.workspace, .{});
        defer ws.close(io);
        try ws.writeFile(io, .{ .sub_path = name, .data = mutant });
        defer ws.deleteFile(io, name) catch {};

        const cache = try std.fmt.allocPrint(gpa, "--cache-dir=cache-{d}", .{job});
        defer gpa.free(cache);
        const output = try std.fmt.allocPrint(gpa, "out-{d}/program", .{job});
        defer gpa.free(output);
        const capture = try process.run(gpa, io, .{
            .argv = &.{ fuzz.doxa, "compile", name, "-o", output, cache, "--include=." },
            .cwd = fuzz.workspace,
            // `http_server.doxa` compiles its own inline Zig, which takes over
            // 30 seconds alone and several times that beside the other jobs.
            .timeout = .fromSeconds(240),
        });
        defer capture.deinit(gpa);
        result.compiled = capture.succeeded();
        result.reason = judge(capture, mutant, fuzz.public);
        if (result.reason != null) {
            keep = true;
            result.mutant = mutant;
            result.stderr = try gpa.dupe(u8, capture.stderr);
            result.ops = try gpa.dupe(Op, ops.items);
        }
    }
};

pub fn main(init: std.process.Init) !void {
    const io = init.io;
    const arena = init.arena.allocator();
    const gpa = std.heap.smp_allocator;
    const args = try init.minimal.args.toSlice(arena);

    var seed: u64 = 1;
    var count: usize = 1000;
    var jobs: usize = try std.Thread.getCpuCount();
    var i: usize = 1;
    while (i < args.len) : (i += 1) {
        const arg = args[i];
        if (i + 1 >= args.len) return fail(usage, .{});
        const value = std.fmt.parseInt(u64, args[i + 1], 10) catch return fail(usage, .{});
        if (std.mem.eql(u8, arg, "--seed")) seed = value else if (std.mem.eql(u8, arg, "--cases")) count = value else if (std.mem.eql(u8, arg, "--jobs") and value > 0) jobs = value else return fail(usage, .{});
        i += 1;
    }
    const doxa_bin = init.environ_map.get("DOXA_BIN") orelse return fail("DOXA_BIN must name the compiler under test\n", .{});
    const doxa = try Io.Dir.cwd().realPathFileAlloc(io, doxa_bin, arena);

    // A fresh copy of the sources, so a mutant never lands in the checkout.
    const workspace_rel = try std.fmt.allocPrint(arena, ".zig-cache/negative-fuzz/seed-{d}", .{seed});
    Io.Dir.cwd().deleteTree(io, workspace_rel) catch {};
    try Io.Dir.cwd().createDirPath(io, workspace_rel);
    const workspace = try Io.Dir.cwd().realPathFileAlloc(io, workspace_rel, arena);
    var ws = try Io.Dir.cwd().openDir(io, workspace, .{});
    defer ws.close(io);

    var sources: std.ArrayList([]const u8) = .empty;
    for ([_][]const u8{ "misc", "syntax" }) |corpus| {
        var root = try Io.Dir.cwd().openDir(io, try std.fs.path.join(arena, &.{ "test", corpus }), .{ .iterate = true });
        defer root.close(io);
        var walker = try root.walk(arena);
        defer walker.deinit();
        while (try walker.next(io)) |entry| {
            if (entry.kind != .file or std.mem.indexOf(u8, entry.path, ".doxa-cache") != null) continue;
            const target = try std.fs.path.join(arena, &.{ "test", corpus, entry.path });
            if (std.fs.path.dirname(target)) |parent| try ws.createDirPath(io, parent);
            try entry.dir.copyFile(entry.basename, ws, target, io, .{});
            if (std.mem.endsWith(u8, entry.basename, ".doxa")) try sources.append(arena, target);
        }
    }
    std.mem.sort([]const u8, sources.items, {}, struct {
        fn lessThan(_: void, a: []const u8, b: []const u8) bool {
            return std.mem.lessThan(u8, a, b);
        }
    }.lessThan);
    const texts = try arena.alloc([]const u8, sources.items.len);
    for (texts, sources.items) |*text, source| text.* = try ws.readFileAlloc(io, source, arena, .limited(1 << 24));

    var public: std.ArrayList(u8) = .empty;
    {
        var std_dir = try Io.Dir.cwd().openDir(io, "std", .{ .iterate = true });
        defer std_dir.close(io);
        var walker = try std_dir.walk(arena);
        defer walker.deinit();
        while (try walker.next(io)) |entry| {
            if (entry.kind != .file or !std.mem.endsWith(u8, entry.basename, ".doxa")) continue;
            try public.appendSlice(arena, try entry.dir.readFileAlloc(io, entry.basename, arena, .limited(1 << 24)));
            try public.append(arena, '\n');
        }
    }

    var fuzz: Fuzz = .{
        .gpa = gpa,
        .io = io,
        .doxa = doxa,
        .workspace = workspace,
        .sources = sources.items,
        .texts = texts,
        .public = public.items,
        .seed = seed,
        .results = try arena.alloc(Fuzz.Result, count),
    };
    for (fuzz.results) |*result| result.* = .{};

    std.debug.print("negative fuzz: seed {d}, {d} cases from {d} programs, {d} jobs\n", .{ seed, count, sources.items.len, jobs });
    const started = Io.Clock.awake.now(io);
    {
        var group: Io.Group = .init;
        defer group.cancel(io);
        for (0..jobs) |job| try group.concurrent(io, Fuzz.work, .{ &fuzz, job });
        try group.await(io);
    }
    const seconds = @as(f64, @floatFromInt(started.durationTo(Io.Clock.awake.now(io)).toNanoseconds())) / std.time.ns_per_s;

    var compiled: usize = 0;
    var failed: usize = 0;
    try ws.createDirPath(io, "failures");
    for (fuzz.results, 0..) |result, index| {
        if (result.compiled and result.reason == null) compiled += 1;
        const reason = result.reason orelse continue;
        failed += 1;
        const kept = try std.fmt.allocPrint(arena, "failures/{d}.doxa", .{index});
        try ws.writeFile(io, .{ .sub_path = kept, .data = result.mutant });
        std.debug.print("\ncase {d}, from {s} by {any}: {s}\n  mutant: {s}/{s}\n", .{ index, sources.items[result.source], result.ops, reason, workspace, kept });
        var lines = std.mem.splitScalar(u8, result.stderr, '\n');
        var shown: usize = 0;
        while (lines.next()) |line| : (shown += 1) {
            if (shown == 12) break;
            std.debug.print("  | {s}\n", .{line});
        }
    }
    std.debug.print("\nnegative fuzz: seed {d}: {d} refused cleanly, {d} compiled, {d} failed ({d:.0}s)\n", .{ seed, count - compiled - failed, compiled, failed, seconds });
    if (failed > 0) std.process.exit(1);
    ws.deleteTree(io, "failures") catch {};
}

fn fail(comptime fmt: []const u8, args: anytype) void {
    std.debug.print(fmt, args);
    std.process.exit(2);
}

// ---------------------------------------------------------------------------
// The corpus

const testing = std.testing;

test "negative corpus: every program is refused with located diagnostics" {
    const harness = @import("harness.zig");
    const gpa = testing.allocator;
    const io = testing.io;
    const doxa: harness.Doxa = try .init(gpa, io);
    defer doxa.deinit(gpa);
    const slot: harness.Slot = try .claim(gpa, io, "negative");
    defer slot.release(gpa, io);
    const cache = try std.fmt.allocPrint(gpa, "--cache-dir={s}", .{slot.path});
    defer gpa.free(cache);
    const output = try std.fs.path.join(gpa, &.{ slot.path, "program" });
    defer gpa.free(output);

    var dir = try Io.Dir.cwd().openDir(io, "test/negative", .{ .iterate = true });
    defer dir.close(io);
    var it = dir.iterate();
    var checked: usize = 0;
    while (try it.next(io)) |entry| {
        if (entry.kind != .file or !std.mem.endsWith(u8, entry.name, ".doxa")) continue;
        const path = try std.fs.path.join(gpa, &.{ "test", "negative", entry.name });
        defer gpa.free(path);
        const source = try dir.readFileAlloc(io, entry.name, gpa, .limited(1 << 20));
        defer gpa.free(source);
        const capture = try doxa.run(gpa, io, .{ .args = &.{ "compile", path, "-o", output, cache } });
        defer capture.deinit(gpa);
        errdefer std.debug.print("{s}:\n{s}\n", .{ path, capture.stderr });
        try testing.expectEqual(process.End{ .exited = 1 }, capture.end);
        if (judge(capture, source, "")) |reason| {
            std.debug.print("{s}: {s}\n", .{ path, reason });
            return error.TestUnexpectedResult;
        }
        checked += 1;
    }
    try testing.expect(checked > 0);
}

fn expectJudged(expected: ?[]const u8, status: u8, stderr: []const u8) !void {
    const capture: process.Capture = .{ .stdout = &.{}, .stderr = @constCast(stderr), .end = .{ .exited = status }, .stuck = &.{} };
    const found = judge(capture, "struct MyShape {}", "enum ZigError { FileNotFound }");
    if (expected) |text| {
        try testing.expectEqualStrings(text, found orelse return error.TestExpectedEqual);
    } else if (found) |reason| {
        std.debug.print("unexpected: {s}\n", .{reason});
        return error.TestUnexpectedResult;
    }
}

test "negative: the judge passes located diagnostics and catches the rest" {
    const located = "Doxa: [CompileTime][Error][E2001] C:\\a\\b.doxa:2:1: ";
    try expectJudged(null, 0, "");
    try expectJudged(null, 1, located ++ "expected right operand; found the end of the line\n");
    try expectJudged(null, 1, located ++ "unknown type 'MyShape'\r\nDoxa: [CompileTime][Warning][W2006] b.doxa:3:4: unused variable 'x'\r\n");
    try expectJudged("a message names the compiler's internals", 1, located ++ "parse error: ExpectedRightOperand; found NEWLINE\n");
    try expectJudged("a message names the compiler's internals", 1, located ++ "expected x; found LEFT_PAREN\n");
    try expectJudged("a message names the compiler's internals", 1, located ++ "failed: error.OutOfMemory\n");
    try expectJudged(null, 1, located ++ "return type `DoxaErr!i64` cannot cross: name its errors, as `DoxaError_<enum>!T`\n");
    // Zig's wording about inline Zig is relayed; the same words elsewhere leak.
    try expectJudged(null, 1, "Doxa: [CompileTime][Error][E7015] b.doxa:8:9: incompatible types: '@EnumLiteral()' and 'void'\n");
    try expectJudged("a message names the compiler's internals", 1, located ++ "incompatible types: '@EnumLiteral()' and 'void'\n");
    try expectJudged("it printed a diagnostic without a code and location", 1, "Doxa: compilation failed: Unexpected\n");
    try expectJudged("it failed without a located error", 1, "something went wrong\n");
    try expectJudged("it reported an internal error or panicked", 1, "thread 1 panic: invalid enum value\n");
    try expectJudged("it reported an internal error or panicked", 1, "panic: reached a bad state\n");
    // The `@panic` builtin named in a message is not a panic.
    try expectJudged(null, 1, located ++ "@panic: argument must be a string\n");
    // A standard library type is a public name.
    try expectJudged(null, 1, located ++ "'float' is not a member of 'string | ZigError'\n");
    try expectJudged("it reported an internal error or panicked", 0, "Doxa: [Internal][Internal] x.zig:3:0: oops\n");
    try expectJudged(null, 1, located ++ "expected an expression; found ','\n   5 | # (E8001) panic: in a comment\n     |     ^ Error: expected\n");
    try expectJudged("it exited with a status above 1", 3, "");
}

test "negative: type and literal swaps find whole names and whole literals" {
    const text = "var count :: int is 42\nvar name is \"a \\\"b\\\"\"\nprintln_int(x)\nvar t is both\n";
    try testing.expectEqualStrings("int", spanText(text, findFrom(text, 0, typeNameAt).?));
    // `int` inside `println_int` is not a type name.
    try testing.expectEqual(@as(usize, 13), findFrom(text, 30, typeNameAt).?.begin);
    try testing.expectEqualStrings("42", spanText(text, findFrom(text, 0, literalAt).?));
    try testing.expectEqualStrings("\"a \\\"b\\\"\"", spanText(text, findFrom(text, 23, literalAt).?));
    try testing.expectEqualStrings("both", spanText(text, findFrom(text, 50, literalAt).?));

    // Every mutant of a typed-only case still has the program's line count.
    var prng: std.Random.DefaultPrng = .init(7);
    var ops: std.ArrayList(Op) = .empty;
    defer ops.deinit(testing.allocator);
    for (0..200) |_| {
        ops.clearRetainingCapacity();
        const mutant = try mutate(testing.allocator, prng.random(), text, &ops);
        defer testing.allocator.free(mutant);
        const typed = for (ops.items) |op| {
            if (op != .swap_type and op != .swap_literal) break false;
        } else true;
        if (typed) try testing.expectEqual(std.mem.count(u8, text, "\n"), std.mem.count(u8, mutant, "\n"));
    }
}

fn spanText(text: []const u8, span: Span) []const u8 {
    return text[span.begin..span.end];
}
