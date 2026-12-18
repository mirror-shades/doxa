const std = @import("std");
const testing = std.testing;

const inline_zig = @import("../src/parser/inline_zig.zig");
const ast = @import("../src/ast/ast.zig");
const LexicalAnalyzer = @import("../src/analysis/lexical.zig").LexicalAnalyzer;
const Parser = @import("../src/parser/parser_types.zig").Parser;
const Reporting = @import("../src/utils/reporting.zig");
const MemoryManager = @import("../src/utils/memory.zig").MemoryManager;
const SemanticAnalyzer = @import("../src/analysis/semantic/semantic.zig").SemanticAnalyzer;
const inline_zig_compiler = @import("../src/inline_zig/compiler.zig");
const module_graph = @import("../src/module/graph.zig");
const ModuleLoader = @import("../src/module/loader.zig").ModuleLoader;

/// `src` is refused where `at` begins, with a message that starts `message`.
fn expectRefused(src: []const u8, at: []const u8, message: []const u8) !void {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    var problem: ?inline_zig.Problem = null;
    try testing.expectError(error.InlineZigNotValid, inline_zig.sanitizeAndExtract(arena.allocator(), src, false, &problem));
    try testing.expectEqual(std.mem.indexOf(u8, src, at).?, problem.?.at);
    try testing.expectStringStartsWith(problem.?.message, message);
}

test "inline zig: accepts import consts and function bodies" {
    const src =
        \\const std = @import("std");
        \\
        \\pub fn add(a: i64, b: i64) i64 {
        \\    return a + b;
        \\}
    ;

    const sigs = try inline_zig.sanitizeAndExtract(testing.allocator, src, false, null);
    defer {
        for (sigs) |sig| {
            testing.allocator.free(sig.name);
            testing.allocator.free(sig.param_types);
        }
        testing.allocator.free(sigs);
    }

    try testing.expectEqual(@as(usize, 1), sigs.len);
    try testing.expectEqualStrings("add", sigs[0].name);
    try testing.expectEqual(ast.Type.Int, sigs[0].return_type.base);
    try testing.expectEqual(@as(usize, 2), sigs[0].param_types.len);
    try testing.expectEqual(ast.Type.Int, sigs[0].param_types[0].base);
    try testing.expectEqual(ast.Type.Int, sigs[0].param_types[1].base);
}

test "inline zig: accepts multiline signatures" {
    const src =
        \\pub fn foo(
        \\    a: i64,
        \\    b: f64,
        \\) f64 {
        \\    _ = a;
        \\    return b;
        \\}
    ;

    const sigs = try inline_zig.sanitizeAndExtract(testing.allocator, src, false, null);
    defer {
        for (sigs) |sig| {
            testing.allocator.free(sig.name);
            testing.allocator.free(sig.param_types);
        }
        testing.allocator.free(sigs);
    }

    try testing.expectEqual(@as(usize, 1), sigs.len);
    try testing.expectEqualStrings("foo", sigs[0].name);
    try testing.expectEqual(ast.Type.Float, sigs[0].return_type.base);
    try testing.expectEqual(@as(usize, 2), sigs[0].param_types.len);
    try testing.expectEqual(ast.Type.Int, sigs[0].param_types[0].base);
    try testing.expectEqual(ast.Type.Float, sigs[0].param_types[1].base);
}

test "inline zig: rejects non-import const at top level" {
    const src = "const x = 123;";
    try testing.expectError(error.InlineZigNotValid, inline_zig.sanitizeAndExtract(testing.allocator, src, false, null));
}

test "inline zig: rejects invalid parameter type on pub fn" {
    const src = "pub fn bad(x: i32) i64 { _ = x; return 0; }";
    try expectRefused(src, "i32) i64", "parameter type `i32` cannot cross between Doxa and Zig: use `i64`");
}

test "inline zig: rejects invalid return type on pub fn" {
    const src = "pub fn bad(x: i64) i32 { _ = x; return 0; }";
    try expectRefused(src, "i32 {", "return type `i32` cannot cross between Doxa and Zig: use `i64`");
}

test "inline zig: rejects pub const struct at top level" {
    const src =
        \\pub const S = struct { x: i64 };
        \\pub fn f() i64 { return 1; }
    ;
    try testing.expectError(error.InlineZigNotValid, inline_zig.sanitizeAndExtract(testing.allocator, src, false, null));
}

test "inline zig: an extern declaration ends at its semicolon" {
    const src =
        \\extern fn puts(s: [*:0]const u8) callconv(.c) c_int;
        \\pub fn f() i64 { return 1; }
    ;
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const sigs = try inline_zig.sanitizeAndExtract(arena.allocator(), src, false, null);
    try testing.expectEqual(@as(usize, 1), sigs.len);
    try testing.expectEqualStrings("f", sigs[0].name);
}

test "inline zig: refuses other functions without bodies" {
    try expectRefused("fn f() i64;", ";", "only an `extern fn` can have no body");
    try expectRefused("pub extern fn f() i64;", ";", "an exported function needs a body");
}

test "inline zig: parses 1-D array parameter and return signatures" {
    const src =
        \\pub fn ints() []const i64 { return &[_]i64{}; }
        \\pub fn strs(xs: []const []const u8) i64 { return @intCast(xs.len); }
        \\pub fn flags(xs: []const bool) []const bool { return xs; }
    ;

    const sigs = try inline_zig.sanitizeAndExtract(testing.allocator, src, false, null);
    defer {
        for (sigs) |*sig| {
            testing.allocator.free(sig.name);
            for (sig.param_types) |*pt| pt.deinit(testing.allocator);
            sig.return_type.deinit(testing.allocator);
            testing.allocator.free(sig.param_types);
        }
        testing.allocator.free(sigs);
    }

    try testing.expectEqual(@as(usize, 3), sigs.len);

    try testing.expectEqual(ast.Type.Array, sigs[0].return_type.base);
    try testing.expectEqual(ast.Type.Int, sigs[0].return_type.array_type.?.base);

    try testing.expectEqual(@as(usize, 1), sigs[1].param_types.len);
    try testing.expectEqual(ast.Type.Array, sigs[1].param_types[0].base);
    try testing.expectEqual(ast.Type.String, sigs[1].param_types[0].array_type.?.base);
    try testing.expectEqual(ast.Type.Int, sigs[1].return_type.base);

    // tetra[], in both directions
    try testing.expectEqual(ast.Type.Array, sigs[2].param_types[0].base);
    try testing.expectEqual(ast.Type.Tetra, sigs[2].param_types[0].array_type.?.base);
    try testing.expectEqual(ast.Type.Array, sigs[2].return_type.base);
    try testing.expectEqual(ast.Type.Tetra, sigs[2].return_type.array_type.?.base);
}

test "inline zig: rejects unsupported array element types" {
    const src = "pub fn bad(xs: []const i32) void { _ = xs; }";
    try expectRefused(src, "[]const i32", "parameter type `[]const i32` cannot cross between Doxa and Zig");
}

test "inline zig: parses byte and nested array signatures" {
    const src =
        \\pub fn bytes() []const DoxaByte { return &[_]DoxaByte{}; }
        \\pub fn deep(xs: []const []const i64) []const []const []const u8 { return &[_][]const []const u8{}; }
    ;

    const sigs = try inline_zig.sanitizeAndExtract(testing.allocator, src, false, null);
    defer {
        for (sigs) |*sig| {
            testing.allocator.free(sig.name);
            for (sig.param_types) |*pt| pt.deinit(testing.allocator);
            sig.return_type.deinit(testing.allocator);
            testing.allocator.free(sig.param_types);
        }
        testing.allocator.free(sigs);
    }

    try testing.expectEqual(@as(usize, 2), sigs.len);

    // byte[]
    try testing.expectEqual(ast.Type.Array, sigs[0].return_type.base);
    try testing.expectEqual(ast.Type.Byte, sigs[0].return_type.array_type.?.base);

    // int[][]
    const param = sigs[1].param_types[0];
    try testing.expectEqual(ast.Type.Array, param.base);
    try testing.expectEqual(ast.Type.Array, param.array_type.?.base);
    try testing.expectEqual(ast.Type.Int, param.array_type.?.array_type.?.base);

    // string[][]
    const ret = sigs[1].return_type;
    try testing.expectEqual(ast.Type.Array, ret.base);
    try testing.expectEqual(ast.Type.Array, ret.array_type.?.base);
    try testing.expectEqual(ast.Type.String, ret.array_type.?.array_type.?.base);
}

test "inline zig: parses enum mirror signatures" {
    const src =
        \\pub fn is_dog(s: DoxaEnum_Species) i64 { _ = s; return 0; }
        \\pub fn total(xs: []const DoxaEnum_Species) DoxaEnum_Species { _ = xs; return 0; }
    ;

    const sigs = try inline_zig.sanitizeAndExtract(testing.allocator, src, false, null);
    defer {
        for (sigs) |*sig| {
            testing.allocator.free(sig.name);
            for (sig.param_types) |*pt| pt.deinit(testing.allocator);
            sig.return_type.deinit(testing.allocator);
            testing.allocator.free(sig.param_types);
        }
        testing.allocator.free(sigs);
    }

    try testing.expectEqual(@as(usize, 2), sigs.len);

    // Scalar enum: `.Enum` carries the name; it lowers to the enum id.
    try testing.expectEqual(ast.Type.Enum, sigs[0].param_types[0].base);
    try testing.expectEqualStrings("Species", sigs[0].param_types[0].custom_type.?.written);
    try testing.expectEqual(ast.Type.Int, sigs[0].return_type.base);

    // enum[] param and enum return.
    const param = sigs[1].param_types[0];
    try testing.expectEqual(ast.Type.Array, param.base);
    try testing.expectEqual(ast.Type.Enum, param.array_type.?.base);
    try testing.expectEqualStrings("Species", param.array_type.?.custom_type.?.written);
    try testing.expectEqual(ast.Type.Enum, sigs[1].return_type.base);
    try testing.expectEqualStrings("Species", sigs[1].return_type.custom_type.?.written);
}

test "inline zig: lenient mode tolerates arbitrary top-level and extracts only Doxa-compatible pub fns" {
    const src =
        \\const std = @import("std");
        \\const c = @cImport({
        \\    @cInclude("raylib.h");
        \\});
        \\
        \\pub const Color = extern struct { r: u8, g: u8, b: u8, a: u8 };
        \\
        \\fn helper(x: i64) i32 {
        \\    return @intCast(x);
        \\}
        \\
        \\pub fn initWindow(w: i64, h: i64, title: []const u8) void {
        \\    _ = w;
        \\    _ = h;
        \\    _ = title;
        \\}
        \\
        \\pub fn drawCircle(x: i64, y: i64, color: [4]u8) void {
        \\    _ = x;
        \\    _ = y;
        \\    _ = color;
        \\}
        \\
        \\pub fn windowShouldClose() bool {
        \\    return false;
        \\}
    ;

    const sigs = try inline_zig.sanitizeAndExtract(testing.allocator, src, true, null);
    defer {
        for (sigs) |sig| {
            testing.allocator.free(sig.name);
            testing.allocator.free(sig.param_types);
        }
        testing.allocator.free(sigs);
    }

    // `Color`, `c` (@cImport), `std`, `helper`, and `drawCircle` (unsupported
    // `[4]u8` param) are all skipped; only the two Doxa-compatible pub fns remain.
    try testing.expectEqual(@as(usize, 2), sigs.len);

    try testing.expectEqualStrings("initWindow", sigs[0].name);
    try testing.expectEqual(@as(usize, 3), sigs[0].param_types.len);
    try testing.expectEqual(ast.Type.Int, sigs[0].param_types[0].base);
    try testing.expectEqual(ast.Type.Int, sigs[0].param_types[1].base);
    try testing.expectEqual(ast.Type.String, sigs[0].param_types[2].base);
    try testing.expectEqual(ast.Type.Nothing, sigs[0].return_type.base);

    try testing.expectEqualStrings("windowShouldClose", sigs[1].name);
    try testing.expectEqual(@as(usize, 0), sigs[1].param_types.len);
    try testing.expectEqual(ast.Type.Tetra, sigs[1].return_type.base);
}

/// A unit is compiled iff analysis reached it, so the set is read off the
/// program's analyzed records.
fn unitOwnedBy(units: []const *module_graph.ModuleRecord, owner_suffix: []const u8) bool {
    for (units) |unit| {
        if (std.mem.endsWith(u8, unit.stable_module_key, owner_suffix)) return true;
    }
    return false;
}

test "inline zig: only the zig units a program reaches are compiled" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const allocator = arena.allocator();

    var reporter = Reporting.Reporter.init(testing.io, allocator, .{ .log_to_stderr = false }, null);
    defer reporter.deinit();

    // The entry's identity is an existing fixture no std file imports; its
    // contents are this source.
    const path = "test/misc/lazy/direct.doxa";
    const source = "module std from \"pkg//std/std.doxa\"\nconst count is std.process.argc()\n";
    var lexer = try LexicalAnalyzer.init(testing.io, allocator, source, path, &reporter);
    try lexer.initKeywords();
    const tokens = try lexer.lexTokens();
    const uri = try reporter.ensureFileUri(testing.io, path);
    var parser = Parser.init(testing.io, allocator, tokens.items, path, uri, &reporter);
    const statements = try parser.execute();

    var graph_store = try module_graph.ModuleGraph.init(testing.io, allocator, &.{
        .{ .tag = "pkg", .path = "." },
    });
    var loader = ModuleLoader.init(testing.io, allocator, &reporter, &graph_store);
    const entry = try loader.registerEntry(path, source, statements);

    var memory = try MemoryManager.init(allocator);
    defer memory.deinit();
    var semantic = SemanticAnalyzer.init(allocator, &reporter, &memory, &loader, entry.id, null);
    defer semantic.deinit();
    try semantic.analyzeProgram();

    // `std.process` was used, so its `zig Process` block is compiled; `std.http`
    // was not, so neither its file nor its `http.zig` engine was even read.
    const units = try inline_zig_compiler.programZigUnits(allocator, &graph_store);
    try testing.expect(unitOwnedBy(units, "std/process/process.doxa//zig/Process"));
    try testing.expect(!unitOwnedBy(units, "std/http/http.zig"));
    const http = graph_store.findStable("pkg//std/http/http.doxa").?;
    try testing.expect(!http.status.atLeast(.Parsed));
    try testing.expect(graph_store.findStable("pkg//std/http/http.zig") == null);

    // Reaching into `std.http` loads it. Its `zig HTTP` block imports the
    // engine, which is a build input of the block, never a module of its own.
    _ = try loader.ensureDeclarations(http);
    try testing.expect(graph_store.findStable("pkg//std/http/http.zig") == null);
    const block = graph_store.findStable("pkg//std/http/http.doxa//zig/HTTP").?;
    try testing.expectEqual(@as(usize, 1), block.zig.?.imports.len);
    try testing.expectEqualStrings("http.zig", block.zig.?.imports[0].spelling);
}
