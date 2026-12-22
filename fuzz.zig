const std = @import("std");
const builtin = @import("builtin");
const testing = std.testing;

const LexicalAnalyzer = @import("src/analysis/lexical.zig").LexicalAnalyzer;
const Parser = @import("src/parser/parser_types.zig").Parser;
const inline_zig = @import("src/parser/inline_zig.zig");
const Reporting = @import("src/utils/reporting.zig");
const TokenType = @import("src/types/token.zig").TokenType;

const max_input = 8 * 1024;

const corpus = [_][]const u8{
    "",
    "entry function main() {}\n",
    "struct Point {\n    x :: int\n    y :: int\n}\n",
    "entry function main() {\n    var total is 0\n    each i in 0 to 10 { total = total + i }\n}\n",
    "entry function main() { @print(\"hello {1 + 2}\") }\n",
    "function add(a :: int, b :: int) returns int {\n    return a + b\n}\n",
};

const zig_corpus = [_][]const u8{
    "",
    "export fn add(a: i32, b: i32) i32 { return a + b; }",
    "pub const S = struct { x: i32, y: i32 };",
    "extern fn puts(s: [*:0]const u8) c_int;",
};

fn onlyLinux(comptime fuzz: bool) void {
    if (comptime (fuzz and builtin.os.tag != .linux)) {
        @compileError("Zig's built-in fuzzer is only supported on Linux hosts; run `zig build test --fuzz` there");
    }
}

test "fuzz: lexer" {
    onlyLinux(builtin.fuzz);
    try testing.fuzz({}, fuzzLexer, .{ .corpus = &corpus });
}

test "fuzz: parser" {
    onlyLinux(builtin.fuzz);
    try testing.fuzz({}, fuzzParser, .{ .corpus = &corpus });
}

test "fuzz: inline zig sanitizer" {
    onlyLinux(builtin.fuzz);
    try testing.fuzz({}, fuzzInlineZig, .{ .corpus = &zig_corpus });
}

fn input(smith: *testing.Smith, buf: []u8) []const u8 {
    return buf[0..smith.slice(buf)];
}

fn fuzzLexer(_: void, smith: *testing.Smith) !void {
    var buf: [max_input]u8 = undefined;
    const source = input(smith, &buf);

    var arena_state = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    var reporter = Reporting.Reporter.init(testing.io, arena, .{ .log_to_stderr = false }, null);
    defer reporter.deinit();

    var lexer = LexicalAnalyzer.init(testing.io, arena, source, "fuzz/lexer.doxa", &reporter) catch return;
    defer lexer.deinit();
    lexer.initKeywords() catch return;
    const tokens = lexer.lexTokens() catch return;

    try testing.expect(tokens.items.len > 0);
    try testing.expectEqual(TokenType.EOF, tokens.items[tokens.items.len - 1].type);
}

fn fuzzParser(_: void, smith: *testing.Smith) !void {
    var buf: [max_input]u8 = undefined;
    const source = input(smith, &buf);

    var arena_state = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    var reporter = Reporting.Reporter.init(testing.io, arena, .{ .log_to_stderr = false }, null);
    defer reporter.deinit();

    var lexer = LexicalAnalyzer.init(testing.io, arena, source, "fuzz/parser.doxa", &reporter) catch return;
    defer lexer.deinit();
    lexer.initKeywords() catch return;
    const tokens = lexer.lexTokens() catch return;

    var parser = Parser.init(testing.io, arena, tokens.items, "fuzz/parser.doxa", "", &reporter);
    _ = parser.execute() catch return;
}

fn fuzzInlineZig(_: void, smith: *testing.Smith) !void {
    var buf: [max_input]u8 = undefined;
    const source = input(smith, &buf);
    const lenient = smith.value(bool);

    var arena_state = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();

    var problem: ?inline_zig.Problem = null;
    _ = inline_zig.sanitizeAndExtract(arena, source, lenient, &problem) catch return;
}
