const std = @import("std");
const reporting = @import("../src/utils/reporting.zig");
const stdlib = @import("../src/stdlib/catalog.zig");
const server_mod = @import("../src/lsp/server.zig");
const transport = @import("../src/lsp/transport.zig");
const model = @import("../src/lsp/model.zig");
const lsp_text = @import("../src/lsp/text.zig");
const lsp_completion = @import("../src/lsp/completion.zig");
const lsp_hover = @import("../src/lsp/hover.zig");
const lsp_signature = @import("../src/lsp/signature.zig");
const lsp_symbols = @import("../src/lsp/symbols.zig");
const render_mod = @import("../src/lsp/render.zig");

const Reporter = reporting.Reporter;
const CaptureSink = transport.CaptureSink;
const Inbox = @import("../src/lsp/inbox.zig").Inbox;
const CachedField = model.CachedField;
const CompletionEdit = model.CompletionEdit;
const CompletionKind = model.CompletionKind;
const JsonValue = model.JsonValue;

/// The repository's standard library; tests run from the repository root.
const test_std_dir = "std";

/// The document of a test that has only one. It is not on disk.
const test_uri = if (@import("builtin").os.tag == .windows) "file:///C:/test.doxa" else "file:///test.doxa";

/// The test document, opened empty if it is not open yet.
fn testDocument(server: *server_mod.Server) !*model.Document {
    if (server.documents.getPtr(test_uri)) |doc| return doc;
    try server.storeDocument(test_uri, "");
    return server.documents.getPtr(test_uri).?;
}

test "completion context captures a dotted object path" {
    const ctx = lsp_text.computeCompletionAtOffset("std.http.ge", "std.http.ge".len);
    try std.testing.expectEqualStrings("std.http", ctx.object_name.?);
    try std.testing.expectEqualStrings("ge", ctx.prefix);

    const plain = lsp_text.computeCompletionAtOffset("node.field", "node.field".len);
    try std.testing.expectEqualStrings("node", plain.object_name.?);
}

test "findDottedPathAtOffset expands both directions" {
    const source = "const r is std.http.get(\"x\")";
    const mid = std.mem.indexOf(u8, source, "http").? + 1;
    const path = lsp_text.findDottedPathAtOffset(source, mid).?;
    try std.testing.expectEqualStrings("std.http.get", path.text);

    const end = std.mem.indexOf(u8, source, "get").? + 3;
    const at_end = lsp_text.findDottedPathAtOffset(source, end).?;
    try std.testing.expectEqualStrings("std.http.get", at_end.text);
}

fn dummyEdit() CompletionEdit {
    return .{
        .start = .{ .line = 0, .character = 0 },
        .end = .{ .line = 0, .character = 0 },
    };
}

test "stdlib completions resolve modules, members, and methods" {
    var arena = std.heap.ArenaAllocator.init(std.testing.allocator);
    defer arena.deinit();
    const allocator = arena.allocator();

    const src =
        \\public function get(url :: string) returns Response {
        \\}
        \\public struct Response {
        \\    public method statusCode() returns int {
        \\    }
        \\}
        \\public enum Kind {
        \\    Ok,
        \\    Err,
        \\}
    ;
    const decls = try stdlib.parseSource(allocator, src);
    const modules = [_]stdlib.Module{.{ .name = "http", .decls = decls }};
    const cat = stdlib.Catalog{ .modules = &modules };

    var members = std.Io.Writer.Allocating.init(allocator);
    try std.testing.expect(try lsp_completion.writeStdlibCompletions(&cat, allocator, &members.writer, "std.http", "", dummyEdit()));
    try std.testing.expect(std.mem.indexOf(u8, members.written(), "\"label\":\"get\"") != null);
    try std.testing.expect(std.mem.indexOf(u8, members.written(), "get(url: string) -> Response") != null);
    try std.testing.expect(std.mem.indexOf(u8, members.written(), "\"newText\":\"get($1)\"") != null);
    try std.testing.expect(std.mem.indexOf(u8, members.written(), "\"label\":\"Response\"") != null);

    var roots = std.Io.Writer.Allocating.init(allocator);
    try std.testing.expect(try lsp_completion.writeStdlibCompletions(&cat, allocator, &roots.writer, "std", "", dummyEdit()));
    try std.testing.expect(std.mem.indexOf(u8, roots.written(), "\"label\":\"http\"") != null);

    var methods = std.Io.Writer.Allocating.init(allocator);
    try std.testing.expect(try lsp_completion.writeStdlibCompletions(&cat, allocator, &methods.writer, "std.http.Response", "", dummyEdit()));
    try std.testing.expect(std.mem.indexOf(u8, methods.written(), "\"label\":\"statusCode\"") != null);

    var variants = std.Io.Writer.Allocating.init(allocator);
    try std.testing.expect(try lsp_completion.writeStdlibCompletions(&cat, allocator, &variants.writer, "std.http.Kind", "", dummyEdit()));
    try std.testing.expect(std.mem.indexOf(u8, variants.written(), "\"label\":\"Ok\"") != null);
}

test "word completion context captures the identifier prefix and replacement range" {
    const source = "const foo is ba";
    const ctx = lsp_text.computeCompletionAtOffset(source, source.len);
    try std.testing.expectEqual(CompletionKind.Word, ctx.kind);
    try std.testing.expectEqualStrings("ba", ctx.prefix);
    try std.testing.expectEqual(@as(usize, "const foo is ".len), ctx.replace_start);
    try std.testing.expectEqual(@as(usize, source.len), ctx.replace_end);

    const intrinsic = lsp_text.computeCompletionAtOffset("@pu", 3);
    try std.testing.expectEqual(CompletionKind.Intrinsic, intrinsic.kind);
    try std.testing.expectEqualStrings("@pu", intrinsic.prefix);
    try std.testing.expectEqual(@as(usize, 0), intrinsic.replace_start);

    const dot = lsp_text.computeCompletionAtOffset("foo.", 4);
    try std.testing.expectEqual(CompletionKind.Dot, dot.kind);
    try std.testing.expectEqualStrings("foo", dot.object_name.?);
}

test "call context finds the enclosing call and active parameter" {
    const source = "@insert(arr, ";
    const call = lsp_text.computeCallAtOffset(source, source.len).?;
    try std.testing.expectEqualStrings("@insert", call.callee);
    try std.testing.expectEqual(@as(usize, 1), call.active_parameter);

    const nested = "f(g(1, 2), ";
    const outer = lsp_text.computeCallAtOffset(nested, nested.len).?;
    try std.testing.expectEqualStrings("f", outer.callee);
    try std.testing.expectEqual(@as(usize, 1), outer.active_parameter);

    const with_string = "f(\"a,b\", ";
    const str_call = lsp_text.computeCallAtOffset(with_string, with_string.len).?;
    try std.testing.expectEqualStrings("f", str_call.callee);
    try std.testing.expectEqual(@as(usize, 1), str_call.active_parameter);

    try std.testing.expect(lsp_text.computeCallAtOffset("no call here", "no call here".len) == null);
}

test "signature help describes an intrinsic in progress" {
    var reporter = Reporter.init(std.testing.io, std.testing.allocator, .{ .log_to_stderr = false }, null);
    defer reporter.deinit();
    var sink = CaptureSink.init(std.testing.allocator);
    defer sink.deinit();
    var server = server_mod.Server.init(std.testing.allocator, &reporter, test_std_dir, sink.asResponseSink(), false);
    defer server.deinit();

    const source = "@insert(arr, ";
    const call = lsp_text.computeCallAtOffset(source, source.len).?;

    var out = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer out.deinit();
    try std.testing.expect(try lsp_signature.writeSignatureHelp(server.features(test_uri), &out.writer, call));

    const rendered = out.written();
    try std.testing.expect(std.mem.indexOf(u8, rendered, "\"@insert(collection: array | string, index: int, value: any) -> nothing\"") != null);
    try std.testing.expect(std.mem.indexOf(u8, rendered, "\"label\":\"collection: array | string\"") != null);
    try std.testing.expect(std.mem.indexOf(u8, rendered, "\"activeParameter\":1") != null);
}

test "signature help resolves a stdlib call through the catalog" {
    var reporter = Reporter.init(std.testing.io, std.testing.allocator, .{ .log_to_stderr = false }, null);
    defer reporter.deinit();
    var sink = CaptureSink.init(std.testing.allocator);
    defer sink.deinit();
    var server = server_mod.Server.init(std.testing.allocator, &reporter, test_std_dir, sink.asResponseSink(), false);
    defer server.deinit();

    var arena = std.heap.ArenaAllocator.init(std.testing.allocator);
    defer arena.deinit();
    const decls = try stdlib.parseSource(arena.allocator(), "public function get(url :: string, timeout :: int) returns int {\n}\n");
    const modules = [_]stdlib.Module{.{ .name = "http", .decls = decls }};
    server.stdlib = .{ .modules = &modules };

    const source = "std.http.get(\"x\", ";
    const call = lsp_text.computeCallAtOffset(source, source.len).?;
    try std.testing.expectEqualStrings("std.http.get", call.callee);

    var out = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer out.deinit();
    try std.testing.expect(try lsp_signature.writeSignatureHelp(server.features(test_uri), &out.writer, call));

    const rendered = out.written();
    try std.testing.expect(std.mem.indexOf(u8, rendered, "get(url: string, timeout: int) -> int") != null);
    try std.testing.expect(std.mem.indexOf(u8, rendered, "\"label\":\"timeout: int\"") != null);
    try std.testing.expect(std.mem.indexOf(u8, rendered, "\"activeParameter\":1") != null);
}

test "intrinsic completion carries a typed signature and snippet" {
    var buf = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer buf.deinit();
    try lsp_completion.writeIntrinsicCompletions(std.testing.allocator, &buf.writer, "@pu", dummyEdit());

    const rendered = buf.written();
    try std.testing.expect(std.mem.indexOf(u8, rendered, "\"label\":\"@push\"") != null);
    try std.testing.expect(std.mem.indexOf(u8, rendered, "@push(collection: array | string, value: any) -> nothing") != null);
    try std.testing.expect(std.mem.indexOf(u8, rendered, "\"newText\":\"@push($1, $2)\"") != null);
    try std.testing.expect(std.mem.indexOf(u8, rendered, "\"insertTextFormat\":2") != null);
}

test "word completion offers in-scope symbols and collapses duplicates" {
    var reporter = Reporter.init(std.testing.io, std.testing.allocator, .{ .log_to_stderr = false }, null);
    defer reporter.deinit();
    var sink = CaptureSink.init(std.testing.allocator);
    defer sink.deinit();
    var server = server_mod.Server.init(std.testing.allocator, &reporter, test_std_dir, sink.asResponseSink(), false);
    defer server.deinit();

    const alloc = (try testDocument(&server)).index.arena.allocator();
    try (try testDocument(&server)).index.addVariable("count", "int");
    try (try testDocument(&server)).index.addModule("mymod");
    try (try testDocument(&server)).index.types.put(try alloc.dupe(u8, "Node"), .{
        .name = try alloc.dupe(u8, "Node"),
        .kind = .Struct,
        .fields = &.{},
        .methods = &.{},
        .enum_variants = &.{},
    });
    // A declaration entry with the same name as the variable must not duplicate.
    try (try testDocument(&server)).index.symbols.append(.{
        .name = try alloc.dupe(u8, "count"),
        .kind = 13,
        .start_line = 0,
        .start_character = 0,
        .end_line = 0,
        .end_character = 5,
    });

    var out = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer out.deinit();
    try lsp_completion.writeWordCompletions(server.features(test_uri), &out.writer, "", dummyEdit());

    const rendered = out.written();
    try std.testing.expect(std.mem.indexOf(u8, rendered, "\"label\":\"std\"") != null);
    try std.testing.expect(std.mem.indexOf(u8, rendered, "\"label\":\"count\"") != null);
    try std.testing.expect(std.mem.indexOf(u8, rendered, "\"label\":\"mymod\"") != null);
    try std.testing.expect(std.mem.indexOf(u8, rendered, "\"label\":\"Node\"") != null);
    try std.testing.expectEqual(@as(usize, 1), std.mem.count(u8, rendered, "\"label\":\"count\""));
}

const USER_SOURCE =
    \\public function add(a :: int, ^b :: string) returns int {
    \\    return a
    \\}
    \\
    \\public struct Node {
    \\    public method kind(level :: int) returns string {
    \\        return "x"
    \\    }
    \\}
;

/// Runs the real lexer/parser/analyzer over `src` so the symbol index is
/// populated exactly as it would be for an open document.
fn analyzeInto(server: *server_mod.Server, src: []const u8) !void {
    try server.storeDocument(test_uri, src);
    try server.performAnalysis(std.testing.io, server.documents.getPtr(test_uri).?, test_uri);
}

test "a missing standard library is reported on the document" {
    var reporter = Reporter.init(std.testing.io, std.testing.allocator, .{ .log_to_stderr = false }, null);
    defer reporter.deinit();
    var sink = CaptureSink.init(std.testing.allocator);
    defer sink.deinit();
    var server = server_mod.Server.init(std.testing.allocator, &reporter, "no-such-std", sink.asResponseSink(), false);
    defer server.deinit();

    try std.testing.expectError(error.ModuleRootUnknown, analyzeInto(&server, USER_SOURCE));
    try std.testing.expectEqual(@as(usize, 1), reporter.diagnostics.items.len);
    const diagnostic = reporter.diagnostics.items[0];
    try std.testing.expectEqualStrings("E7012", diagnostic.code.?);
    try std.testing.expect(std.mem.indexOf(u8, diagnostic.message, "'no-such-std'") != null);
    try std.testing.expectEqualStrings(test_uri, diagnostic.loc.?.file_uri.?);
}

test "AST collection captures user function and method signatures" {
    var reporter = Reporter.init(std.testing.io, std.testing.allocator, .{ .log_to_stderr = false }, null);
    defer reporter.deinit();
    var sink = CaptureSink.init(std.testing.allocator);
    defer sink.deinit();
    var server = server_mod.Server.init(std.testing.allocator, &reporter, test_std_dir, sink.asResponseSink(), false);
    defer server.deinit();

    try analyzeInto(&server, USER_SOURCE);

    const add = (try testDocument(&server)).index.findCallable("add") orelse return error.MissingCallable;
    try std.testing.expectEqual(@as(usize, 2), add.params.len);
    try std.testing.expectEqualStrings("a", add.params[0].name);
    try std.testing.expectEqualStrings("int", add.params[0].type_text);
    try std.testing.expect(!add.params[0].alias);
    try std.testing.expect(add.params[1].alias);
    try std.testing.expectEqualStrings("string", add.params[1].type_text);
    try std.testing.expectEqualStrings("int", add.return_type);

    const kind = (try testDocument(&server)).index.findMethod("Node", "kind") orelse return error.MissingMethod;
    try std.testing.expectEqual(@as(usize, 1), kind.params.len);
    try std.testing.expectEqualStrings("level", kind.params[0].name);
    try std.testing.expectEqualStrings("int", kind.params[0].type_text);
    try std.testing.expectEqualStrings("string", kind.return_type);
}

test "a signature spells array types with their dimensions (B083)" {
    var reporter = Reporter.init(std.testing.io, std.testing.allocator, .{ .log_to_stderr = false }, null);
    defer reporter.deinit();
    var sink = CaptureSink.init(std.testing.allocator);
    defer sink.deinit();
    var server = server_mod.Server.init(std.testing.allocator, &reporter, test_std_dir, sink.asResponseSink(), false);
    defer server.deinit();

    try analyzeInto(&server,
        \\function corner(m :: int[3][2], ^rows :: int[2][]) returns int[2] {
        \\    return m[0]
        \\}
        \\
    );

    const corner = (try testDocument(&server)).index.findCallable("corner") orelse return error.MissingCallable;
    try std.testing.expectEqualStrings("int[3][2]", corner.params[0].type_text);
    try std.testing.expectEqualStrings("int[2][]", corner.params[1].type_text);
    try std.testing.expectEqualStrings("int[2]", corner.return_type);
    const signature = try render_mod.callableSignature(std.testing.allocator, corner);
    defer std.testing.allocator.free(signature);
    try std.testing.expectEqualStrings("corner(m: int[3][2], ^rows: int[2][]) -> int[2]", signature);
}

test "word completion snippets user functions" {
    var reporter = Reporter.init(std.testing.io, std.testing.allocator, .{ .log_to_stderr = false }, null);
    defer reporter.deinit();
    var sink = CaptureSink.init(std.testing.allocator);
    defer sink.deinit();
    var server = server_mod.Server.init(std.testing.allocator, &reporter, test_std_dir, sink.asResponseSink(), false);
    defer server.deinit();

    try analyzeInto(&server, USER_SOURCE);

    var out = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer out.deinit();
    try lsp_completion.writeWordCompletions(server.features(test_uri), &out.writer, "", dummyEdit());

    const rendered = out.written();
    try std.testing.expect(std.mem.indexOf(u8, rendered, "\"label\":\"add\"") != null);
    try std.testing.expect(std.mem.indexOf(u8, rendered, "\"newText\":\"add($1, $2)\"") != null);
    try std.testing.expect(std.mem.indexOf(u8, rendered, "add(a: int, ^b: string) -> int") != null);
}

test "member completion offers user method signatures and snippets" {
    var reporter = Reporter.init(std.testing.io, std.testing.allocator, .{ .log_to_stderr = false }, null);
    defer reporter.deinit();
    var sink = CaptureSink.init(std.testing.allocator);
    defer sink.deinit();
    var server = server_mod.Server.init(std.testing.allocator, &reporter, test_std_dir, sink.asResponseSink(), false);
    defer server.deinit();

    try analyzeInto(&server, USER_SOURCE);

    const ctx = lsp_text.computeCompletionAtOffset("Node.", "Node.".len);
    var out = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer out.deinit();
    try lsp_completion.writeMemberCompletions(server.features(test_uri), &out.writer, ctx, dummyEdit());

    const rendered = out.written();
    try std.testing.expect(std.mem.indexOf(u8, rendered, "\"label\":\"kind\"") != null);
    try std.testing.expect(std.mem.indexOf(u8, rendered, "kind(level: int) -> string") != null);
    try std.testing.expect(std.mem.indexOf(u8, rendered, "\"newText\":\"kind($1)\"") != null);
}

test "signature help covers user functions" {
    var reporter = Reporter.init(std.testing.io, std.testing.allocator, .{ .log_to_stderr = false }, null);
    defer reporter.deinit();
    var sink = CaptureSink.init(std.testing.allocator);
    defer sink.deinit();
    var server = server_mod.Server.init(std.testing.allocator, &reporter, test_std_dir, sink.asResponseSink(), false);
    defer server.deinit();

    try analyzeInto(&server, USER_SOURCE);

    const source = "add(1, ";
    const call = lsp_text.computeCallAtOffset(source, source.len).?;
    try std.testing.expectEqualStrings("add", call.callee);

    var out = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer out.deinit();
    try std.testing.expect(try lsp_signature.writeSignatureHelp(server.features(test_uri), &out.writer, call));

    const rendered = out.written();
    try std.testing.expect(std.mem.indexOf(u8, rendered, "add(a: int, ^b: string) -> int") != null);
    try std.testing.expect(std.mem.indexOf(u8, rendered, "\"label\":\"^b: string\"") != null);
    try std.testing.expect(std.mem.indexOf(u8, rendered, "\"activeParameter\":1") != null);
}

const STDLIB_TYPE_SOURCE =
    \\public struct Response {
    \\    public method statusCode(code :: int) returns int {
    \\        return code
    \\    }
    \\}
;

test "std catalog-typed values get member completion and signature help" {
    var reporter = Reporter.init(std.testing.io, std.testing.allocator, .{ .log_to_stderr = false }, null);
    defer reporter.deinit();
    var sink = CaptureSink.init(std.testing.allocator);
    defer sink.deinit();
    var server = server_mod.Server.init(std.testing.allocator, &reporter, test_std_dir, sink.asResponseSink(), false);
    defer server.deinit();

    var arena = std.heap.ArenaAllocator.init(std.testing.allocator);
    defer arena.deinit();
    const decls = try stdlib.parseSource(arena.allocator(), STDLIB_TYPE_SOURCE);
    const modules = [_]stdlib.Module{.{ .name = "http", .decls = decls }};
    server.stdlib = .{ .modules = &modules };
    try (try testDocument(&server)).index.addVariable("resp", "Response");

    const ctx = lsp_text.computeCompletionAtOffset("resp.", "resp.".len);
    var completion = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer completion.deinit();
    try lsp_completion.writeMemberCompletions(server.features(test_uri), &completion.writer, ctx, dummyEdit());

    const rendered = completion.written();
    try std.testing.expect(std.mem.indexOf(u8, rendered, "\"label\":\"statusCode\"") != null);
    try std.testing.expect(std.mem.indexOf(u8, rendered, "statusCode(code: int) -> int") != null);
    try std.testing.expect(std.mem.indexOf(u8, rendered, "\"newText\":\"statusCode($1)\"") != null);

    const source = "resp.statusCode(";
    const call = lsp_text.computeCallAtOffset(source, source.len).?;
    try std.testing.expectEqualStrings("resp.statusCode", call.callee);

    var help = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer help.deinit();
    try std.testing.expect(try lsp_signature.writeSignatureHelp(server.features(test_uri), &help.writer, call));
    try std.testing.expect(std.mem.indexOf(u8, help.written(), "statusCode(code: int) -> int") != null);
    try std.testing.expect(std.mem.indexOf(u8, help.written(), "\"label\":\"code: int\"") != null);
}

fn expectValidHover(server: *server_mod.Server, uri: []const u8, character: usize) ![]u8 {
    const params_json = try std.fmt.allocPrint(
        std.testing.allocator,
        "{{\"textDocument\":{{\"uri\":\"{s}\"}},\"position\":{{\"line\":0,\"character\":{d}}}}}",
        .{ uri, character },
    );
    defer std.testing.allocator.free(params_json);
    var parsed_params = try std.json.parseFromSlice(JsonValue, std.testing.allocator, params_json, .{});
    defer parsed_params.deinit();

    const payload = try lsp_hover.buildHoverPayload(server.features(test_uri), .{ .integer = 1 }, parsed_params.value);
    errdefer std.testing.allocator.free(payload);

    // A malformed payload must fail here rather than silently reaching a client.
    var parsed = try std.json.parseFromSlice(JsonValue, std.testing.allocator, payload, .{});
    defer parsed.deinit();
    return payload;
}

test "hover payload stays valid JSON for intrinsics and user callables" {
    var reporter = Reporter.init(std.testing.io, std.testing.allocator, .{ .log_to_stderr = false }, null);
    defer reporter.deinit();
    var sink = CaptureSink.init(std.testing.allocator);
    defer sink.deinit();
    var server = server_mod.Server.init(std.testing.allocator, &reporter, test_std_dir, sink.asResponseSink(), false);
    defer server.deinit();

    try analyzeInto(&server, USER_SOURCE);

    try server.storeDocument("file:///hover.doxa", "@push(arr, 1)");
    const intrinsic = try expectValidHover(&server, "file:///hover.doxa", 2);
    defer std.testing.allocator.free(intrinsic);
    try std.testing.expect(std.mem.indexOf(u8, intrinsic, "@push(collection: array | string, value: any) -> nothing") != null);

    // `add` is a user function: hover must render its collected signature.
    try server.storeDocument("file:///hover.doxa", "const x is add(1, \"y\")");
    const user = try expectValidHover(&server, "file:///hover.doxa", 12);
    defer std.testing.allocator.free(user);
    try std.testing.expect(std.mem.indexOf(u8, user, "add(a: int, ^b: string) -> int") != null);

    // Standard-library hover shares the same payload shape.
    var arena = std.heap.ArenaAllocator.init(std.testing.allocator);
    defer arena.deinit();
    const decls = try stdlib.parseSource(arena.allocator(), "public function get(url :: string) returns int {\n    return 1\n}\n");
    const modules = [_]stdlib.Module{.{ .name = "http", .decls = decls }};
    server.stdlib = .{ .modules = &modules };
    try server.storeDocument("file:///hover.doxa", "std.http.get(\"x\")");
    const std_hover = try expectValidHover(&server, "file:///hover.doxa", 9);
    defer std.testing.allocator.free(std_hover);
    try std.testing.expect(std.mem.indexOf(u8, std_hover, "get(url :: string)") != null);
}

test "diagnostic payload is valid JSON for long union messages" {
    var reporter = Reporter.init(std.testing.io, std.testing.allocator, .{ .log_to_stderr = false }, null);
    defer reporter.deinit();

    const uri = "file:///c:/dev/doxa-projects/oord/src/main.doxa";
    const loc = reporting.Location{
        .file = "c:\\dev\\doxa-projects\\oord\\src\\main.doxa",
        .file_uri = uri,
        .range = .{ .start_line = 96, .start_col = 1, .end_line = 96, .end_col = 1 },
    };
    reporter.reportCompileError(loc, "E1003", "Type mismatch: expected union (String | Array | Array | Array | Array | Array), got Function", .{});
    reporter.reportCompileError(loc, "E1003", "Type mismatch: expected union (String | Int | Float | Byte | Tetra), got member of kind error.Method", .{});

    const payload = try reporter.buildPublishDiagnosticsPayload(std.testing.allocator, uri);
    defer std.testing.allocator.free(payload);

    var parsed = try std.json.parseFromSlice(JsonValue, std.testing.allocator, payload, .{});
    defer parsed.deinit();
    try std.testing.expect(std.mem.indexOf(u8, payload, "expected union") != null);
}

test "dot-field hover payload is valid JSON" {
    var reporter = Reporter.init(std.testing.io, std.testing.allocator, .{ .log_to_stderr = false }, null);
    defer reporter.deinit();
    var sink = CaptureSink.init(std.testing.allocator);
    defer sink.deinit();
    var server = server_mod.Server.init(std.testing.allocator, &reporter, test_std_dir, sink.asResponseSink(), false);
    defer server.deinit();

    const alloc = (try testDocument(&server)).index.arena.allocator();
    try (try testDocument(&server)).index.addVariable("node", "Node");
    const fields = try alloc.alloc(CachedField, 1);
    fields[0] = .{ .name = try alloc.dupe(u8, "x"), .type_name = "int", .is_public = true };
    try (try testDocument(&server)).index.types.put(try alloc.dupe(u8, "Node"), .{
        .name = try alloc.dupe(u8, "Node"),
        .kind = .Struct,
        .fields = fields,
        .methods = &.{},
        .enum_variants = &.{},
    });

    try server.storeDocument("file:///dot.doxa", "node.x");
    const params = "{\"textDocument\":{\"uri\":\"file:///dot.doxa\"},\"position\":{\"line\":0,\"character\":6}}";
    var parsed_params = try std.json.parseFromSlice(JsonValue, std.testing.allocator, params, .{});
    defer parsed_params.deinit();

    const payload = try lsp_hover.buildHoverPayload(server.features(test_uri), .{ .integer = 1 }, parsed_params.value);
    defer std.testing.allocator.free(payload);

    var parsed = try std.json.parseFromSlice(JsonValue, std.testing.allocator, payload, .{});
    defer parsed.deinit();
    try std.testing.expect(parsed.value.object.get("result").?.object.get("contents") != null);
}

test "document symbol ranges are well-formed and selection is contained" {
    var reporter = Reporter.init(std.testing.io, std.testing.allocator, .{ .log_to_stderr = false }, null);
    defer reporter.deinit();
    var sink = CaptureSink.init(std.testing.allocator);
    defer sink.deinit();
    var server = server_mod.Server.init(std.testing.allocator, &reporter, test_std_dir, sink.asResponseSink(), false);
    defer server.deinit();

    try analyzeInto(&server, USER_SOURCE);

    const payload = try lsp_symbols.buildDocumentSymbolsPayload(server.features(test_uri), .{ .integer = 1 });
    defer std.testing.allocator.free(payload);

    var parsed = try std.json.parseFromSlice(JsonValue, std.testing.allocator, payload, .{});
    defer parsed.deinit();

    const result = parsed.value.object.get("result").?;
    try std.testing.expect(result.array.items.len > 0);

    for (result.array.items) |item| {
        const full = item.object.get("range").?.object;
        const sel = item.object.get("selectionRange").?.object;
        const fsl = full.get("start").?.object.get("line").?.integer;
        const fsc = full.get("start").?.object.get("character").?.integer;
        const fel = full.get("end").?.object.get("line").?.integer;
        const fec = full.get("end").?.object.get("character").?.integer;
        const ssl = sel.get("start").?.object.get("line").?.integer;
        const ssc = sel.get("start").?.object.get("character").?.integer;
        const sel_line = sel.get("end").?.object.get("line").?.integer;
        const sec = sel.get("end").?.object.get("character").?.integer;

        try std.testing.expect(fsl < fel or (fsl == fel and fsc <= fec));
        try std.testing.expect(fsl < ssl or (fsl == ssl and fsc <= ssc));
        try std.testing.expect(sel_line < fel or (sel_line == fel and sec <= fec));
    }

    // The first statement is `add`, so its zero-based start line is 0.
    try std.testing.expectEqual(@as(i64, 0), result.array.items[0].object.get("range").?.object.get("start").?.object.get("line").?.integer);
}

const INLAY_SOURCE =
    \\const inferred is 1 + 2
    \\var explicit :: int is 5
    \\public function f() returns int {
    \\    const local is 3
    \\    return local
    \\}
;

test "inlay hints describe inferred variable types only" {
    var reporter = Reporter.init(std.testing.io, std.testing.allocator, .{ .log_to_stderr = false }, null);
    defer reporter.deinit();
    var sink = CaptureSink.init(std.testing.allocator);
    defer sink.deinit();
    var server = server_mod.Server.init(std.testing.allocator, &reporter, test_std_dir, sink.asResponseSink(), false);
    defer server.deinit();

    try analyzeInto(&server, INLAY_SOURCE);

    const hints = (try testDocument(&server)).index.inlay_hints.items;
    try std.testing.expectEqual(@as(usize, 2), hints.len);

    try std.testing.expectEqual(@as(usize, 0), hints[0].line);
    try std.testing.expectEqual(@as(usize, "const ".len + "inferred".len), hints[0].character);
    try std.testing.expectEqualStrings(":: int", hints[0].label);

    try std.testing.expectEqual(@as(usize, 3), hints[1].line);
    try std.testing.expectEqualStrings(":: int", hints[1].label);
}

test "inlay hint payload is valid JSON and honors the requested range" {
    var reporter = Reporter.init(std.testing.io, std.testing.allocator, .{ .log_to_stderr = false }, null);
    defer reporter.deinit();
    var sink = CaptureSink.init(std.testing.allocator);
    defer sink.deinit();
    var server = server_mod.Server.init(std.testing.allocator, &reporter, test_std_dir, sink.asResponseSink(), false);
    defer server.deinit();

    try analyzeInto(&server, INLAY_SOURCE);

    const params_json =
        "{\"textDocument\":{\"uri\":\"file:///inlay.doxa\"},\"range\":{\"start\":{\"line\":0,\"character\":0},\"end\":{\"line\":0,\"character\":100}}}";
    var parsed_params = try std.json.parseFromSlice(JsonValue, std.testing.allocator, params_json, .{});
    defer parsed_params.deinit();

    const payload = try lsp_symbols.buildInlayHintPayload(server.features(test_uri), .{ .integer = 1 }, parsed_params.value);
    defer std.testing.allocator.free(payload);

    var parsed = try std.json.parseFromSlice(JsonValue, std.testing.allocator, payload, .{});
    defer parsed.deinit();

    const result = parsed.value.object.get("result").?;
    try std.testing.expectEqual(@as(usize, 1), result.array.items.len);
    const hint = result.array.items[0].object;
    try std.testing.expectEqual(@as(i64, 0), hint.get("position").?.object.get("line").?.integer);
    try std.testing.expectEqualStrings(":: int", hint.get("label").?.string);
    try std.testing.expectEqual(@as(i64, 1), hint.get("kind").?.integer);
}

test "transport reads frames across short reads and ignores content-type" {
    const input = "Content-Type: application/vscode-jsonrpc; charset=utf-8\r\nContent-Length: 5\r\n\r\nhelloContent-Length: 5\r\n\r\nworld";
    var source = std.Io.Reader.fixed(input);
    var tiny: [2]u8 = undefined;
    var indirect = std.testing.ReaderIndirect.init(&source, &tiny);
    const reader = &indirect.interface;

    const first = try transport.readMessage(std.testing.allocator, false, reader);
    defer std.testing.allocator.free(first);
    try std.testing.expectEqualStrings("hello", first);

    const second = try transport.readMessage(std.testing.allocator, false, reader);
    defer std.testing.allocator.free(second);
    try std.testing.expectEqualStrings("world", second);

    try std.testing.expectError(error.EndOfStream, transport.readMessage(std.testing.allocator, false, reader));
}

test "transport rejects malformed, oversized, and truncated frames" {
    var bad_length = std.Io.Reader.fixed("Content-Length: nope\r\n\r\n");
    try std.testing.expectError(error.InvalidMessage, transport.readMessage(std.testing.allocator, false, &bad_length));

    var missing_length = std.Io.Reader.fixed("Content-Type: application/json\r\n\r\n");
    try std.testing.expectError(error.InvalidMessage, transport.readMessage(std.testing.allocator, false, &missing_length));

    var duplicate_length = std.Io.Reader.fixed("Content-Length: 1\r\nContent-Length: 2\r\n\r\n");
    try std.testing.expectError(error.InvalidMessage, transport.readMessage(std.testing.allocator, false, &duplicate_length));

    var long_header_buffer = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer long_header_buffer.deinit();
    try long_header_buffer.writer.writeAll("X-Long: ");
    try long_header_buffer.writer.splatByteAll('a', transport.max_header_line_bytes + 1);
    try long_header_buffer.writer.writeAll("\r\n\r\n");
    var long_header = std.Io.Reader.fixed(long_header_buffer.written());
    try std.testing.expectError(error.HeaderTooLarge, transport.readMessage(std.testing.allocator, false, &long_header));

    var many_headers_buffer = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer many_headers_buffer.deinit();
    var header_index: usize = 0;
    while (header_index <= transport.default_max_header_count) : (header_index += 1) {
        try many_headers_buffer.writer.writeAll("X-A: 1\r\n");
    }
    try many_headers_buffer.writer.writeAll("\r\n");
    var many_headers = std.Io.Reader.fixed(many_headers_buffer.written());
    try std.testing.expectError(error.HeaderTooLarge, transport.readMessage(std.testing.allocator, false, &many_headers));

    var too_large = std.Io.Reader.fixed("Content-Length: 100\r\n\r\n");
    try std.testing.expectError(
        error.MessageTooLarge,
        transport.readMessageWithLimits(std.testing.allocator, false, &too_large, .{ .max_message_bytes = 8 }),
    );

    // An oversized payload is skipped, so the next frame is still read.
    var skipped = std.Io.Reader.fixed("Content-Length: 20\r\n\r\n01234567890123456789Content-Length: 2\r\n\r\nok");
    try std.testing.expectError(
        error.MessageTooLarge,
        transport.readMessageWithLimits(std.testing.allocator, false, &skipped, .{ .max_message_bytes = 8 }),
    );
    const next = try transport.readMessage(std.testing.allocator, false, &skipped);
    defer std.testing.allocator.free(next);
    try std.testing.expectEqualStrings("ok", next);

    // No client sends this length: the header is broken, not the payload big.
    var absurd = std.Io.Reader.fixed("Content-Length: 1099511627776\r\n\r\n");
    try std.testing.expectError(error.InvalidMessage, transport.readMessage(std.testing.allocator, false, &absurd));

    var truncated = std.Io.Reader.fixed("Content-Length: 5\r\n\r\nabc");
    try std.testing.expectError(error.EndOfStream, transport.readMessage(std.testing.allocator, false, &truncated));

    var header_bytes_buffer = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer header_bytes_buffer.deinit();
    try header_bytes_buffer.writer.writeAll("X-A: 1234567890\r\nX-B: 1234567890\r\n\r\n");
    var too_many_bytes = std.Io.Reader.fixed(header_bytes_buffer.written());
    try std.testing.expectError(
        error.HeaderTooLarge,
        transport.readMessageWithLimits(std.testing.allocator, false, &too_many_bytes, .{ .max_header_bytes = 16 }),
    );
}

fn stringifyJson(allocator: std.mem.Allocator, value: anytype) ![]u8 {
    var out = std.Io.Writer.Allocating.init(allocator);
    errdefer out.deinit();
    try std.json.Stringify.value(value, .{}, &out.writer);
    return out.toOwnedSlice();
}

fn tmpDocumentUri(allocator: std.mem.Allocator, io: std.Io, tmp: *std.testing.TmpDir, name: []const u8) ![]u8 {
    try tmp.dir.writeFile(io, .{ .sub_path = name, .data = "" });
    var dir_buffer: [std.fs.max_path_bytes]u8 = undefined;
    const dir = dir_buffer[0..try tmp.dir.realPath(io, &dir_buffer)];
    const path = try std.fs.path.join(allocator, &.{ dir, name });
    defer allocator.free(path);
    return reporting.convertPathToUri(allocator, path);
}

test "handlePayload recovers from parse and semantic errors and keeps the session" {
    const io = std.testing.io;
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const uri = try tmpDocumentUri(allocator, io, &tmp, "recovery.doxa");
    defer allocator.free(uri);

    var reporter = Reporter.init(io, allocator, .{ .log_to_stderr = false }, null);
    defer reporter.deinit();
    var sink = CaptureSink.init(allocator);
    defer sink.deinit();
    var server = server_mod.Server.init(allocator, &reporter, test_std_dir, sink.asResponseSink(), false);
    defer server.deinit();

    const Change = struct { text: []const u8 };

    const broken = "public function broken( returns int {\n";
    const open_payload = try stringifyJson(allocator, .{
        .jsonrpc = "2.0",
        .method = "textDocument/didOpen",
        .params = .{ .textDocument = .{
            .uri = uri,
            .languageId = "doxa",
            .version = @as(i64, 1),
            .text = broken,
        } },
    });
    defer allocator.free(open_payload);
    try server.handlePayload(io, open_payload);

    const broken_diag = sink.responses.items[sink.responses.items.len - 1];
    try std.testing.expect(std.mem.indexOf(u8, broken_diag, "textDocument/publishDiagnostics") != null);
    try std.testing.expect(std.mem.indexOf(u8, broken_diag, "\"diagnostics\":[]") == null);

    const symbols_payload = try stringifyJson(allocator, .{
        .jsonrpc = "2.0",
        .id = @as(i64, 1),
        .method = "textDocument/documentSymbol",
        .params = .{ .textDocument = .{ .uri = uri } },
    });
    defer allocator.free(symbols_payload);
    try server.handlePayload(io, symbols_payload);
    try std.testing.expect(std.mem.indexOf(u8, sink.responses.items[sink.responses.items.len - 1], "\"result\":[]") != null);

    const valid = "public function recovered() returns int {\n    return 1\n}\n";
    const change_payload = try stringifyJson(allocator, .{
        .jsonrpc = "2.0",
        .method = "textDocument/didChange",
        .params = .{
            .textDocument = .{ .uri = uri, .version = @as(i64, 2) },
            .contentChanges = &[_]Change{.{ .text = valid }},
        },
    });
    defer allocator.free(change_payload);
    try server.handlePayload(io, change_payload);

    const fixed_diag = sink.responses.items[sink.responses.items.len - 1];
    try std.testing.expect(std.mem.indexOf(u8, fixed_diag, "\"severity\":1") == null);

    try server.handlePayload(io, symbols_payload);
    const recovered_symbols = sink.responses.items[sink.responses.items.len - 1];
    try std.testing.expect(std.mem.indexOf(u8, recovered_symbols, "\"name\":\"recovered\"") != null);

    const semantic_error = "public function bad() returns int {\n    return \"x\"\n}\n";
    const semantic_payload = try stringifyJson(allocator, .{
        .jsonrpc = "2.0",
        .method = "textDocument/didChange",
        .params = .{
            .textDocument = .{ .uri = uri, .version = @as(i64, 3) },
            .contentChanges = &[_]Change{.{ .text = semantic_error }},
        },
    });
    defer allocator.free(semantic_payload);
    try server.handlePayload(io, semantic_payload);
    const semantic_diag = sink.responses.items[sink.responses.items.len - 1];
    try std.testing.expect(std.mem.indexOf(u8, semantic_diag, "\"severity\":1") != null);

    const final_source = "public function finalName() returns int {\n    return 1\n}\n";
    const final_payload = try stringifyJson(allocator, .{
        .jsonrpc = "2.0",
        .method = "textDocument/didChange",
        .params = .{
            .textDocument = .{ .uri = uri, .version = @as(i64, 4) },
            .contentChanges = &[_]Change{.{ .text = final_source }},
        },
    });
    defer allocator.free(final_payload);
    try server.handlePayload(io, final_payload);

    try server.handlePayload(io, symbols_payload);
    const final_symbols = sink.responses.items[sink.responses.items.len - 1];
    try std.testing.expect(std.mem.indexOf(u8, final_symbols, "\"name\":\"finalName\"") != null);
    try std.testing.expect(std.mem.indexOf(u8, final_symbols, "\"name\":\"recovered\"") == null);
}

test "oversized documents are rejected with a diagnostic and session stays responsive" {
    const io = std.testing.io;
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const uri = try tmpDocumentUri(allocator, io, &tmp, "oversized.doxa");
    defer allocator.free(uri);

    var reporter = Reporter.init(io, allocator, .{ .log_to_stderr = false }, null);
    defer reporter.deinit();
    var sink = CaptureSink.init(allocator);
    defer sink.deinit();
    var server = server_mod.Server.init(allocator, &reporter, test_std_dir, sink.asResponseSink(), false);
    defer server.deinit();

    const big = try allocator.alloc(u8, server_mod.max_document_bytes + 1);
    defer allocator.free(big);
    @memset(big, '#');
    try std.testing.expectError(error.DocumentTooLarge, server.storeDocument(uri, big));

    const open_payload = try stringifyJson(allocator, .{
        .jsonrpc = "2.0",
        .method = "textDocument/didOpen",
        .params = .{ .textDocument = .{
            .uri = uri,
            .languageId = "doxa",
            .version = @as(i64, 1),
            .text = big,
        } },
    });
    defer allocator.free(open_payload);
    try server.handlePayload(io, open_payload);
    const diagnostic = sink.responses.items[sink.responses.items.len - 1];
    try std.testing.expect(std.mem.indexOf(u8, diagnostic, "exceeding the language server limit") != null);

    const init_payload = "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}";
    try server.handlePayload(io, init_payload);
    try std.testing.expect(std.mem.indexOf(u8, sink.responses.items[sink.responses.items.len - 1], "\"capabilities\"") != null);
}

test "initialize advertises beta capabilities and rejects post-beta methods" {
    const io = std.testing.io;
    const allocator = std.testing.allocator;
    var reporter = Reporter.init(io, allocator, .{ .log_to_stderr = false }, null);
    defer reporter.deinit();
    var sink = CaptureSink.init(allocator);
    defer sink.deinit();
    var server = server_mod.Server.init(allocator, &reporter, test_std_dir, sink.asResponseSink(), false);
    defer server.deinit();

    try server.handlePayload(io, "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}");
    const init_body = sink.responses.items[sink.responses.items.len - 1];
    var parsed = try std.json.parseFromSlice(JsonValue, allocator, init_body, .{});
    defer parsed.deinit();
    const capabilities = parsed.value.object.get("result").?.object.get("capabilities").?.object;
    try std.testing.expect(capabilities.get("textDocumentSync").?.object.get("openClose").?.bool);
    try std.testing.expectEqual(@as(i64, 1), capabilities.get("textDocumentSync").?.object.get("change").?.integer);
    try std.testing.expect(capabilities.get("completionProvider") != null);
    try std.testing.expect(capabilities.get("hoverProvider").?.bool);
    try std.testing.expect(capabilities.get("signatureHelpProvider") != null);
    try std.testing.expect(capabilities.get("inlayHintProvider").?.bool);
    try std.testing.expect(capabilities.get("documentSymbolProvider").?.bool);
    try std.testing.expect(capabilities.get("definitionProvider") == null);
    try std.testing.expect(capabilities.get("referencesProvider") == null);
    try std.testing.expect(capabilities.get("renameProvider") == null);
    try std.testing.expect(capabilities.get("codeActionProvider") == null);

    try std.testing.expectEqual(@as(usize, 5), server_mod.post_beta_methods.len);
    for (server_mod.post_beta_methods, 0..) |method, index| {
        const request = try std.fmt.allocPrint(
            allocator,
            "{{\"jsonrpc\":\"2.0\",\"id\":{d},\"method\":\"{s}\",\"params\":{{}}}}",
            .{ index + 2, method },
        );
        defer allocator.free(request);
        try server.handlePayload(io, request);
        const body = sink.responses.items[sink.responses.items.len - 1];
        var response = try std.json.parseFromSlice(JsonValue, allocator, body, .{});
        defer response.deinit();
        try std.testing.expectEqual(@as(i64, -32601), response.value.object.get("error").?.object.get("code").?.integer);
    }
}

test "missing stdlib reports E7012 and still handles requests" {
    const io = std.testing.io;
    const allocator = std.testing.allocator;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const uri = try tmpDocumentUri(allocator, io, &tmp, "nostd.doxa");
    defer allocator.free(uri);

    var reporter = Reporter.init(io, allocator, .{ .log_to_stderr = false }, null);
    defer reporter.deinit();
    var sink = CaptureSink.init(allocator);
    defer sink.deinit();
    var server = server_mod.Server.init(allocator, &reporter, "no-such-std", sink.asResponseSink(), false);
    defer server.deinit();

    const payload = try stringifyJson(allocator, .{
        .jsonrpc = "2.0",
        .method = "textDocument/didOpen",
        .params = .{ .textDocument = .{
            .uri = uri,
            .languageId = "doxa",
            .version = @as(i64, 1),
            .text = "public function kept() returns int {\n    return 1\n}\n",
        } },
    });
    defer allocator.free(payload);
    try server.handlePayload(io, payload);
    try std.testing.expect(std.mem.indexOf(u8, sink.responses.items[sink.responses.items.len - 1], "E7012") != null);

    const symbols_payload = try stringifyJson(allocator, .{
        .jsonrpc = "2.0",
        .id = @as(i64, 1),
        .method = "textDocument/documentSymbol",
        .params = .{ .textDocument = .{ .uri = uri } },
    });
    defer allocator.free(symbols_payload);
    try server.handlePayload(io, symbols_payload);
    try std.testing.expect(std.mem.indexOf(u8, sink.responses.items[sink.responses.items.len - 1], "\"result\":[]") != null);

    try server.handlePayload(io, "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"shutdown\"}");
    try std.testing.expect(std.mem.indexOf(u8, sink.responses.items[sink.responses.items.len - 1], "\"result\":null") != null);
}

/// A server whose replies are captured, and the messages a client sends it.
const Session = struct {
    allocator: std.mem.Allocator = std.testing.allocator,
    io: std.Io = std.testing.io,
    reporter: Reporter,
    sink: CaptureSink,
    server: server_mod.Server,

    fn start(session: *Session) void {
        session.* = .{ .reporter = undefined, .sink = undefined, .server = undefined };
        session.reporter = Reporter.init(session.io, session.allocator, .{ .log_to_stderr = false }, null);
        session.sink = CaptureSink.init(session.allocator);
        session.server = server_mod.Server.init(session.allocator, &session.reporter, test_std_dir, session.sink.asResponseSink(), false);
    }

    fn stop(session: *Session) void {
        session.server.deinit();
        session.sink.deinit();
        session.reporter.deinit();
    }

    fn send(session: *Session, value: anytype) !void {
        const payload = try stringifyJson(session.allocator, value);
        defer session.allocator.free(payload);
        try session.server.handlePayload(session.io, payload);
    }

    fn open(session: *Session, uri: []const u8, text: []const u8) !void {
        try session.send(didOpen(uri, text));
    }

    fn symbols(session: *Session, uri: []const u8) ![]const u8 {
        try session.send(askAbout(1, "textDocument/documentSymbol", uri));
        return session.last();
    }

    fn last(session: *Session) []const u8 {
        return session.sink.responses.items[session.sink.responses.items.len - 1];
    }

    fn expectLast(session: *Session, needle: []const u8) !void {
        if (std.mem.indexOf(u8, session.last(), needle) != null) return;
        std.debug.print("expected `{s}` in: {s}\n", .{ needle, session.last() });
        return error.UnexpectedReply;
    }
};

const Identifier = struct { uri: []const u8, languageId: []const u8 = "doxa", version: i64 = 1, text: []const u8 = "" };

fn didOpen(uri: []const u8, text: []const u8) struct { jsonrpc: []const u8 = "2.0", method: []const u8 = "textDocument/didOpen", params: struct { textDocument: Identifier } } {
    return .{ .params = .{ .textDocument = .{ .uri = uri, .text = text } } };
}

fn askAbout(id: i64, method: []const u8, uri: []const u8) struct { jsonrpc: []const u8 = "2.0", id: i64, method: []const u8, params: struct { textDocument: Identifier } } {
    return .{ .id = id, .method = method, .params = .{ .textDocument = .{ .uri = uri } } };
}

test "each open document keeps its own symbols" {
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const first = try tmpDocumentUri(std.testing.allocator, std.testing.io, &tmp, "first.doxa");
    defer std.testing.allocator.free(first);
    const second = try tmpDocumentUri(std.testing.allocator, std.testing.io, &tmp, "second.doxa");
    defer std.testing.allocator.free(second);

    var session: Session = undefined;
    session.start();
    defer session.stop();
    try session.open(first, "const alpha is 1\n");
    try session.open(second, "const beta is 2\n");

    try std.testing.expect(std.mem.indexOf(u8, try session.symbols(first), "\"name\":\"alpha\"") != null);
    try std.testing.expect(std.mem.indexOf(u8, try session.symbols(first), "beta") == null);
    try std.testing.expect(std.mem.indexOf(u8, try session.symbols(second), "\"name\":\"beta\"") != null);

    try session.send(.{ .jsonrpc = "2.0", .method = "textDocument/didClose", .params = .{ .textDocument = .{ .uri = second } } });
    try std.testing.expect(std.mem.indexOf(u8, try session.symbols(second), "\"result\":[]") != null);
    try std.testing.expect(std.mem.indexOf(u8, try session.symbols(first), "\"name\":\"alpha\"") != null);
}

test "enum variant hover payload is valid JSON" {
    var session: Session = undefined;
    session.start();
    defer session.stop();
    try session.open(test_uri, "enum Color {\n    Red,\n    Blue,\n}\nconst c is Color.Red\n");
    try session.send(.{
        .jsonrpc = "2.0",
        .id = @as(i64, 1),
        .method = "textDocument/hover",
        .params = .{ .textDocument = .{ .uri = test_uri }, .position = .{ .line = @as(i64, 4), .character = @as(i64, 20) } },
    });
    const parsed = try std.json.parseFromSlice(JsonValue, session.allocator, session.last(), .{});
    defer parsed.deinit();
    const contents = parsed.value.object.get("result").?.object.get("contents").?.object;
    try std.testing.expectEqualStrings("`enum Color.Red`", contents.get("value").?.string);
}

test "documents with imports survive others opening and closing" {
    var session: Session = undefined;
    session.start();
    defer session.stop();
    var buffer: [64]u8 = undefined;
    // Enough documents for the table that holds them to move them.
    for (0..40) |i| {
        const uri = try std.fmt.bufPrint(&buffer, "{s}{d}", .{ test_uri, i });
        try session.open(uri, "module std from @std()\nconst now is std.time.monotonic()\n");
        try std.testing.expect(session.server.documents.getPtr(uri).?.index.module_members.count() > 0);
    }
    for (0..20) |i| {
        const uri = try std.fmt.bufPrint(&buffer, "{s}{d}", .{ test_uri, i });
        try session.send(.{ .jsonrpc = "2.0", .method = "textDocument/didClose", .params = .{ .textDocument = .{ .uri = uri } } });
    }
    const kept = try std.fmt.bufPrint(&buffer, "{s}{d}", .{ test_uri, 39 });
    try std.testing.expect(std.mem.indexOf(u8, try session.symbols(kept), "\"name\":\"now\"") != null);
}

test "a syntax error the parser only returns is published where it is" {
    var session: Session = undefined;
    session.start();
    defer session.stop();
    try session.open(test_uri, "const a is 1\nfunction f( {\n}\n");
    try session.expectLast("\"code\":\"E2001\"");
    try session.expectLast("\"start\":{\"line\":1,");
}

test "an error in an imported file is published at the import" {
    const io = std.testing.io;
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const uri = try tmpDocumentUri(std.testing.allocator, io, &tmp, "main.doxa");
    defer std.testing.allocator.free(uri);
    try tmp.dir.writeFile(io, .{ .sub_path = "typed.doxa", .data = "public const n :: int is \"x\"\n" });
    try tmp.dir.writeFile(io, .{ .sub_path = "broken.doxa", .data = "public const n is (\n" });

    var session: Session = undefined;
    session.start();
    defer session.stop();
    // Repeated, as edits are: errors in other files must not pile up.
    for (0..3) |_| {
        try session.open(uri, "\nmodule m from \"typed.doxa\"\nconst k is m.n\n");
        try session.expectLast("\"code\":\"E1003\"");
        try session.expectLast("Error in the imported file 'typed.doxa', line 1: ");
        try session.expectLast("\"start\":{\"line\":1,");
        try session.expectLast("\"relatedInformation\"");
        try session.expectLast("/typed.doxa\"");
        try std.testing.expectEqual(@as(usize, 1), session.reporter.diagnostics.items.len);
    }
    try session.open(uri, "module m from \"broken.doxa\"\nconst k is m.n\n");
    try session.expectLast("Error in the imported file 'broken.doxa'");
}

test "documents that are not saved files are answered" {
    var tmp = std.testing.tmpDir(.{});
    defer tmp.cleanup();
    const saved = try tmpDocumentUri(std.testing.allocator, std.testing.io, &tmp, "saved.doxa");
    defer std.testing.allocator.free(saved);
    const unsaved = try std.mem.replaceOwned(u8, std.testing.allocator, saved, "saved.doxa", "not-yet.doxa");
    defer std.testing.allocator.free(unsaved);

    var session: Session = undefined;
    session.start();
    defer session.stop();
    // Its directory exists, so it is analyzed.
    try session.open(unsaved, "const x :: int is \"s\"\n");
    try session.expectLast("\"code\":\"E1003\"");
    // It has no directory, so it is not.
    try session.open("untitled:Untitled-1", "const x :: int is \"s\"\n");
    try session.expectLast("\"uri\":\"untitled:Untitled-1\"");
    try session.expectLast("This document is not a file");
    try std.testing.expect(std.mem.indexOf(u8, try session.symbols("untitled:Untitled-1"), "\"result\":[]") != null);
}

test "requests that are invalid, or sent after shutdown, are refused" {
    var session: Session = undefined;
    session.start();
    defer session.stop();
    const invalid = [_][]const u8{
        "{\"jsonrpc\":\"2.0\",\"id\":1}",
        "{\"jsonrpc\":\"2.0\",\"id\":[[1]],\"method\":\"shutdown\"}",
        "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":7}",
    };
    for (invalid) |payload| {
        try session.server.handlePayload(session.io, payload);
        try session.expectLast("\"code\":-32600");
    }
    // Deeper than any message nests: refused before it is built.
    try session.server.handlePayload(session.io, "[" ** 4096);
    try session.expectLast("\"code\":-32700");

    try session.server.handlePayload(session.io, "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"shutdown\"}");
    try session.expectLast("\"result\":null");
    try std.testing.expect(std.mem.indexOf(u8, try session.symbols(test_uri), "-32600") != null);
}

/// Serve `messages` as a client that sent them all before the server looked.
fn serveAll(session: *Session, messages: []const []const u8) !void {
    var stream = std.Io.Writer.Allocating.init(session.allocator);
    defer stream.deinit();
    for (messages) |payload| try stream.writer.print("Content-Length: {d}\r\n\r\n{s}", .{ payload.len, payload });
    var reader = std.Io.Reader.fixed(stream.written());
    var inbox = Inbox.init(session.io, session.allocator);
    defer inbox.deinit();
    inbox.fill(&reader, false);
    session.server.serve(session.io, &inbox);
}

test "a burst of edits is analyzed once, and a request sees the latest" {
    var arena_state = std.heap.ArenaAllocator.init(std.testing.allocator);
    defer arena_state.deinit();
    const arena = arena_state.allocator();
    var session: Session = undefined;
    session.start();
    defer session.stop();

    var messages = std.array_list.Managed([]const u8).init(arena);
    for (0..40) |i| {
        try messages.append(try stringifyJson(arena, didOpen(test_uri, try std.fmt.allocPrint(arena, "const edit{d} is 1\n", .{i}))));
        // A request in the middle is answered from the text before it.
        if (i == 19) try messages.append(try stringifyJson(arena, askAbout(7, "textDocument/documentSymbol", test_uri)));
    }
    try serveAll(&session, messages.items);

    // One publish for the request, its answer, and one for the final text.
    const replies = session.sink.responses.items;
    try std.testing.expectEqual(@as(usize, 3), replies.len);
    try std.testing.expect(std.mem.indexOf(u8, replies[1], "\"name\":\"edit19\"") != null);
    try std.testing.expect(std.mem.indexOf(u8, replies[2], "publishDiagnostics") != null);
    try std.testing.expect(std.mem.indexOf(u8, try session.symbols(test_uri), "\"name\":\"edit39\"") != null);
}

test "shutdown publishes the edits that were waiting" {
    var session: Session = undefined;
    session.start();
    defer session.stop();
    const open = try stringifyJson(session.allocator, didOpen(test_uri, "const x :: int is \"s\"\n"));
    defer session.allocator.free(open);
    try serveAll(&session, &.{
        open,
        "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"shutdown\"}",
        "{\"jsonrpc\":\"2.0\",\"method\":\"exit\"}",
    });
    const replies = session.sink.responses.items;
    try std.testing.expectEqual(@as(usize, 2), replies.len);
    try std.testing.expect(std.mem.indexOf(u8, replies[0], "\"code\":\"E1003\"") != null);
    try std.testing.expect(std.mem.indexOf(u8, replies[1], "\"result\":null") != null);
}

test "a request cancelled before its turn is not computed" {
    var session: Session = undefined;
    session.start();
    defer session.stop();
    try serveAll(&session, &.{
        "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"textDocument/documentSymbol\",\"params\":{}}",
        "{\"jsonrpc\":\"2.0\",\"id\":\"b\",\"method\":\"textDocument/documentSymbol\",\"params\":{}}",
        "{\"jsonrpc\":\"2.0\",\"method\":\"$/cancelRequest\",\"params\":{\"id\":\"b\"}}",
    });
    const replies = session.sink.responses.items;
    try std.testing.expectEqual(@as(usize, 2), replies.len);
    try std.testing.expect(std.mem.indexOf(u8, replies[0], "\"result\":[]") != null);
    try std.testing.expect(std.mem.indexOf(u8, replies[1], "\"code\":-32800") != null);
}
