//! The language server end to end: a scripted `doxa --lsp` session against the
//! installed binary. It drives the binary, so it runs with the program suites
//! (`suites.zig`), never in a unit root whose result is cached on its own
//! executable.

const std = @import("std");
const builtin = @import("builtin");
const testing = std.testing;
const reporting = @import("reporting");

const harness = @import("harness.zig");

/// One `Content-Length`-framed LSP message.
fn frame(writer: *std.Io.Writer, payload: []const u8) !void {
    try writer.print("Content-Length: {d}\r\n\r\n{s}", .{ payload.len, payload });
}

fn appendJsonFrame(allocator: std.mem.Allocator, writer: *std.Io.Writer, value: anytype) !void {
    var buffer = std.Io.Writer.Allocating.init(allocator);
    defer buffer.deinit();
    try std.json.Stringify.value(value, .{}, &buffer.writer);
    try frame(writer, buffer.written());
}

fn collectFrameBodies(allocator: std.mem.Allocator, stdout: []const u8) !std.array_list.Managed([]const u8) {
    var frames = std.array_list.Managed([]const u8).init(allocator);
    errdefer frames.deinit();

    var index: usize = 0;
    while (index < stdout.len) {
        const header_end = std.mem.indexOfPos(u8, stdout, index, "\r\n\r\n") orelse break;
        const headers = stdout[index..header_end];
        var content_length: ?usize = null;
        var lines = std.mem.splitSequence(u8, headers, "\r\n");
        while (lines.next()) |line| {
            if (std.ascii.startsWithIgnoreCase(line, "content-length:")) {
                const raw = std.mem.trim(u8, line["content-length:".len..], " \t");
                content_length = std.fmt.parseInt(usize, raw, 10) catch null;
            }
        }
        const length = content_length orelse break;
        const body_start = header_end + 4;
        const body_end = body_start + length;
        if (body_end > stdout.len) break;
        try frames.append(stdout[body_start..body_end]);
        index = body_end;
    }
    return frames;
}

fn responseForId(allocator: std.mem.Allocator, stdout: []const u8, id: i64) !?[]u8 {
    var frames = try collectFrameBodies(allocator, stdout);
    defer frames.deinit();
    for (frames.items) |body| {
        const parsed = std.json.parseFromSlice(std.json.Value, allocator, body, .{ .ignore_unknown_fields = true }) catch continue;
        defer parsed.deinit();
        if (parsed.value != .object) continue;
        const id_value = parsed.value.object.get("id") orelse continue;
        if (id_value != .integer or id_value.integer != id) continue;
        return try allocator.dupe(u8, body);
    }
    return null;
}

fn lastMessageWithMethod(allocator: std.mem.Allocator, stdout: []const u8, method: []const u8) !?[]u8 {
    var frames = try collectFrameBodies(allocator, stdout);
    defer frames.deinit();
    var found: ?[]u8 = null;
    for (frames.items) |body| {
        const parsed = std.json.parseFromSlice(std.json.Value, allocator, body, .{ .ignore_unknown_fields = true }) catch continue;
        defer parsed.deinit();
        if (parsed.value != .object) continue;
        const method_value = parsed.value.object.get("method") orelse continue;
        if (method_value != .string or !std.mem.eql(u8, method_value.string, method)) continue;
        if (found) |old| allocator.free(old);
        found = try allocator.dupe(u8, body);
    }
    return found;
}

fn countMessagesWithMethod(allocator: std.mem.Allocator, stdout: []const u8, method: []const u8) !usize {
    var frames = try collectFrameBodies(allocator, stdout);
    defer frames.deinit();
    var count: usize = 0;
    for (frames.items) |body| {
        const parsed = std.json.parseFromSlice(std.json.Value, allocator, body, .{ .ignore_unknown_fields = true }) catch continue;
        defer parsed.deinit();
        if (parsed.value != .object) continue;
        const method_value = parsed.value.object.get("method") orelse continue;
        if (method_value == .string and std.mem.eql(u8, method_value.string, method)) count += 1;
    }
    return count;
}

fn writeTempDocument(allocator: std.mem.Allocator, io: std.Io, tmp: *std.testing.TmpDir, name: []const u8, source: []const u8) ![]u8 {
    try tmp.dir.writeFile(io, .{ .sub_path = name, .data = source });
    var dir_buffer: [std.fs.max_path_bytes]u8 = undefined;
    const dir = dir_buffer[0..try tmp.dir.realPath(io, &dir_buffer)];
    const path = try std.fs.path.join(allocator, &.{ dir, name });
    defer allocator.free(path);
    return reporting.convertPathToUri(allocator, path);
}

// The language server declares the same roots as a compilation, so a document
// that imports from `@std()` is analyzed against the installed std instead of
// failing with E7012 (outside every root). The probe's only diagnostic is a
// type error that needs `time.monotonic`'s declared return type to find.
test "lsp session: the server resolves @std()" {
    const allocator = testing.allocator;
    const io = testing.io;

    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const source =
        \\import time from @std()
        \\
        \\const t :: string is time.monotonic()
        \\
    ;
    try tmp.dir.writeFile(io, .{ .sub_path = "main.doxa", .data = source });

    var dir_buffer: [std.fs.max_path_bytes]u8 = undefined;
    const dir = dir_buffer[0..try tmp.dir.realPath(io, &dir_buffer)];
    const path = try std.fs.path.join(allocator, &.{ dir, "main.doxa" });
    defer allocator.free(path);
    const uri = try reporting.convertPathToUri(allocator, path);
    defer allocator.free(uri);

    var did_open = std.Io.Writer.Allocating.init(allocator);
    defer did_open.deinit();
    try std.json.Stringify.value(.{
        .jsonrpc = "2.0",
        .method = "textDocument/didOpen",
        .params = .{ .textDocument = .{ .uri = uri, .languageId = "doxa", .version = 1, .text = source } },
    }, .{}, &did_open.writer);

    var input = std.Io.Writer.Allocating.init(allocator);
    defer input.deinit();
    try frame(&input.writer, "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{\"capabilities\":{}}}");
    try frame(&input.writer, "{\"jsonrpc\":\"2.0\",\"method\":\"initialized\",\"params\":{}}");
    try frame(&input.writer, did_open.written());
    try frame(&input.writer, "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"shutdown\"}");
    try frame(&input.writer, "{\"jsonrpc\":\"2.0\",\"method\":\"exit\"}");

    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);
    const capture = try doxa.run(allocator, io, .{ .args = &.{"--lsp"}, .cwd = dir, .stdin = input.written() });
    defer capture.deinit(allocator);
    if (!capture.succeeded()) {
        std.debug.print("doxa --lsp ended {any}:\n{s}\n{s}", .{ capture.end, capture.stderr, capture.stuck });
        return error.ServerFailed;
    }

    const Diagnostic = struct { code: []const u8 };
    const Publish = struct { method: []const u8, params: struct { diagnostics: []const Diagnostic } };

    // The last publish for the document is its settled state.
    var published: ?std.json.Parsed(Publish) = null;
    defer if (published) |parsed| parsed.deinit();
    var messages = std.mem.splitSequence(u8, capture.stdout, "Content-Length: ");
    while (messages.next()) |message| {
        const body_start = std.mem.indexOf(u8, message, "\r\n\r\n") orelse continue;
        const body = message[body_start + 4 ..];
        if (std.mem.indexOf(u8, body, "\"textDocument/publishDiagnostics\"") == null) continue;
        if (published) |parsed| parsed.deinit();
        published = null;
        published = try std.json.parseFromSlice(Publish, allocator, body, .{ .ignore_unknown_fields = true });
    }

    const diagnostics = (published orelse return error.NoDiagnosticsPublished).value.params.diagnostics;
    try testing.expectEqual(@as(usize, 1), diagnostics.len);
    try testing.expectEqualStrings("E1003", diagnostics[0].code);
}

// A client that closes the stream without `shutdown` is gone: the server
// stops at once with the protocol's failure status instead of waiting on a
// stream that will never deliver another message.
test "lsp session: a closed stream ends the server with status 1" {
    const allocator = testing.allocator;
    const io = testing.io;

    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);
    const capture = try doxa.run(allocator, io, .{ .args = &.{"--lsp"}, .stdin = "" });
    defer capture.deinit(allocator);
    try testing.expectEqual(@as(u8, 1), switch (capture.end) {
        .exited => |status| status,
        else => return error.ServerDidNotExit,
    });
}

test "lsp session: capabilities, features, and post-beta methods" {
    const allocator = testing.allocator;
    const io = testing.io;

    const source =
        \\public function add(a :: int, b :: int) returns int {
        \\    return a
        \\}
        \\
        \\const value is add(1, 2)
        \\
    ;

    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const uri = try writeTempDocument(allocator, io, &tmp, "main.doxa", source);
    defer allocator.free(uri);

    var input = std.Io.Writer.Allocating.init(allocator);
    defer input.deinit();
    try frame(&input.writer, "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{\"capabilities\":{}}}");
    try appendJsonFrame(allocator, &input.writer, .{
        .jsonrpc = "2.0",
        .method = "textDocument/didOpen",
        .params = .{ .textDocument = .{
            .uri = uri,
            .languageId = "doxa",
            .version = @as(i64, 1),
            .text = source,
        } },
    });
    try appendJsonFrame(allocator, &input.writer, .{
        .jsonrpc = "2.0",
        .id = @as(i64, 2),
        .method = "textDocument/completion",
        .params = .{
            .textDocument = .{ .uri = uri },
            .position = .{ .line = @as(i64, 4), .character = @as(i64, 22) },
        },
    });
    try appendJsonFrame(allocator, &input.writer, .{
        .jsonrpc = "2.0",
        .id = @as(i64, 3),
        .method = "textDocument/hover",
        .params = .{
            .textDocument = .{ .uri = uri },
            .position = .{ .line = @as(i64, 4), .character = @as(i64, 16) },
        },
    });
    try appendJsonFrame(allocator, &input.writer, .{
        .jsonrpc = "2.0",
        .id = @as(i64, 4),
        .method = "textDocument/signatureHelp",
        .params = .{
            .textDocument = .{ .uri = uri },
            .position = .{ .line = @as(i64, 4), .character = @as(i64, 22) },
        },
    });
    try appendJsonFrame(allocator, &input.writer, .{
        .jsonrpc = "2.0",
        .id = @as(i64, 5),
        .method = "textDocument/inlayHint",
        .params = .{
            .textDocument = .{ .uri = uri },
            .range = .{
                .start = .{ .line = @as(i64, 0), .character = @as(i64, 0) },
                .end = .{ .line = @as(i64, 5), .character = @as(i64, 0) },
            },
        },
    });
    try appendJsonFrame(allocator, &input.writer, .{
        .jsonrpc = "2.0",
        .id = @as(i64, 6),
        .method = "textDocument/documentSymbol",
        .params = .{ .textDocument = .{ .uri = uri } },
    });
    try frame(&input.writer, "{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"textDocument/definition\",\"params\":{}}");
    try frame(&input.writer, "{\"jsonrpc\":\"2.0\",\"id\":8,\"method\":\"textDocument/references\",\"params\":{}}");
    try frame(&input.writer, "{\"jsonrpc\":\"2.0\",\"id\":9,\"method\":\"textDocument/rename\",\"params\":{}}");
    try frame(&input.writer, "{\"jsonrpc\":\"2.0\",\"id\":10,\"method\":\"textDocument/codeAction\",\"params\":{}}");
    try frame(&input.writer, "{\"jsonrpc\":\"2.0\",\"id\":11,\"method\":\"shutdown\"}");
    try frame(&input.writer, "{\"jsonrpc\":\"2.0\",\"method\":\"exit\"}");

    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);
    const capture = try doxa.run(allocator, io, .{ .args = &.{"--lsp"}, .stdin = input.written() });
    defer capture.deinit(allocator);
    try testing.expectEqualStrings("", capture.stderr);
    try testing.expect(capture.succeeded());

    const init_body = (try responseForId(allocator, capture.stdout, 1)) orelse return error.MissingResponses;
    defer allocator.free(init_body);
    var init_parsed = try std.json.parseFromSlice(std.json.Value, allocator, init_body, .{ .ignore_unknown_fields = true });
    defer init_parsed.deinit();
    const capabilities = init_parsed.value.object.get("result").?.object.get("capabilities").?.object;
    try testing.expect(capabilities.get("textDocumentSync").?.object.get("openClose").?.bool);
    try testing.expectEqual(@as(i64, 1), capabilities.get("textDocumentSync").?.object.get("change").?.integer);
    try testing.expect(capabilities.get("completionProvider") != null);
    try testing.expect(capabilities.get("hoverProvider").?.bool);
    try testing.expect(capabilities.get("signatureHelpProvider") != null);
    try testing.expect(capabilities.get("inlayHintProvider").?.bool);
    try testing.expect(capabilities.get("documentSymbolProvider").?.bool);
    try testing.expect(capabilities.get("definitionProvider") == null);
    try testing.expect(capabilities.get("referencesProvider") == null);
    try testing.expect(capabilities.get("renameProvider") == null);
    try testing.expect(capabilities.get("codeActionProvider") == null);

    const completion_body = (try responseForId(allocator, capture.stdout, 2)) orelse return error.MissingResponses;
    defer allocator.free(completion_body);
    try testing.expect(std.mem.indexOf(u8, completion_body, "\"label\":\"add\"") != null);

    const hover_body = (try responseForId(allocator, capture.stdout, 3)) orelse return error.MissingResponses;
    defer allocator.free(hover_body);
    try testing.expect(std.mem.indexOf(u8, hover_body, "add(a: int, b: int) -> int") != null);

    const signature_body = (try responseForId(allocator, capture.stdout, 4)) orelse return error.MissingResponses;
    defer allocator.free(signature_body);
    try testing.expect(std.mem.indexOf(u8, signature_body, "add(a: int, b: int) -> int") != null);
    try testing.expect(std.mem.indexOf(u8, signature_body, "\"activeParameter\":1") != null);

    const inlay_body = (try responseForId(allocator, capture.stdout, 5)) orelse return error.MissingResponses;
    defer allocator.free(inlay_body);
    var inlay_parsed = try std.json.parseFromSlice(std.json.Value, allocator, inlay_body, .{ .ignore_unknown_fields = true });
    defer inlay_parsed.deinit();
    try testing.expect(inlay_parsed.value.object.get("result").?.array.items.len > 0);

    const symbols_body = (try responseForId(allocator, capture.stdout, 6)) orelse return error.MissingResponses;
    defer allocator.free(symbols_body);
    try testing.expect(std.mem.indexOf(u8, symbols_body, "\"name\":\"add\"") != null);
    try testing.expect(std.mem.indexOf(u8, symbols_body, "\"name\":\"value\"") != null);

    for (7..11) |request_id| {
        const body = (try responseForId(allocator, capture.stdout, @intCast(request_id))) orelse return error.MissingResponses;
        defer allocator.free(body);
        var parsed = try std.json.parseFromSlice(std.json.Value, allocator, body, .{ .ignore_unknown_fields = true });
        defer parsed.deinit();
        try testing.expectEqual(@as(i64, -32601), parsed.value.object.get("error").?.object.get("code").?.integer);
    }

    const shutdown_body = (try responseForId(allocator, capture.stdout, 11)) orelse return error.MissingResponses;
    defer allocator.free(shutdown_body);
    try testing.expect(std.mem.indexOf(u8, shutdown_body, "\"result\":null") != null);
}

test "lsp session: malformed JSON and invalid requests do not end the session" {
    const allocator = testing.allocator;
    const io = testing.io;

    var input = std.Io.Writer.Allocating.init(allocator);
    defer input.deinit();
    try frame(&input.writer, "not json");
    try frame(&input.writer, "[]");
    try frame(&input.writer, "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}");
    try frame(&input.writer, "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"shutdown\"}");
    try frame(&input.writer, "{\"jsonrpc\":\"2.0\",\"method\":\"exit\"}");

    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);
    const capture = try doxa.run(allocator, io, .{ .args = &.{"--lsp"}, .stdin = input.written() });
    defer capture.deinit(allocator);
    try testing.expectEqualStrings("", capture.stderr);
    try testing.expect(capture.succeeded());

    var saw_parse_error = false;
    var saw_invalid_request = false;
    var frames = try collectFrameBodies(allocator, capture.stdout);
    defer frames.deinit();
    for (frames.items) |body| {
        const parsed = std.json.parseFromSlice(std.json.Value, allocator, body, .{ .ignore_unknown_fields = true }) catch continue;
        defer parsed.deinit();
        if (parsed.value != .object) continue;
        const error_value = parsed.value.object.get("error") orelse continue;
        const code = error_value.object.get("code").?.integer;
        if (code == -32700) saw_parse_error = true;
        if (code == -32600) saw_invalid_request = true;
    }
    try testing.expect(saw_parse_error);
    try testing.expect(saw_invalid_request);

    const init_body = (try responseForId(allocator, capture.stdout, 1)) orelse return error.MissingResponses;
    defer allocator.free(init_body);
    const shutdown_body = (try responseForId(allocator, capture.stdout, 2)) orelse return error.MissingResponses;
    defer allocator.free(shutdown_body);
    try testing.expect(std.mem.indexOf(u8, shutdown_body, "\"result\":null") != null);
}

// One session is given every program of the negative corpus, which holds what
// once crashed the compiler. Each must get an error, and none may end it.
test "lsp session: the negative corpus is diagnosed in one session" {
    const allocator = testing.allocator;
    const io = testing.io;

    var dir = try std.Io.Dir.cwd().openDir(io, "test/negative", .{ .iterate = true });
    defer dir.close(io);
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();

    var uris = std.array_list.Managed([]u8).init(allocator);
    defer {
        for (uris.items) |uri| allocator.free(uri);
        uris.deinit();
    }
    var input = std.Io.Writer.Allocating.init(allocator);
    defer input.deinit();
    var files = dir.iterate();
    while (try files.next(io)) |file| {
        if (!std.mem.endsWith(u8, file.name, ".doxa")) continue;
        const source = try dir.readFileAlloc(io, file.name, allocator, .limited(1024 * 1024));
        defer allocator.free(source);
        // A client sends text, so a file that is not UTF-8 cannot reach here.
        if (!std.unicode.utf8ValidateSlice(source)) continue;
        try uris.append(try writeTempDocument(allocator, io, &tmp, file.name, source));
        const uri = uris.items[uris.items.len - 1];
        try appendJsonFrame(allocator, &input.writer, .{
            .jsonrpc = "2.0",
            .method = "textDocument/didOpen",
            .params = .{ .textDocument = .{ .uri = uri, .languageId = "doxa", .version = @as(i64, 1), .text = source } },
        });
        // A request forces the analysis before the next document arrives.
        try appendJsonFrame(allocator, &input.writer, .{
            .jsonrpc = "2.0",
            .id = @as(i64, @intCast(uris.items.len)),
            .method = "textDocument/hover",
            .params = .{ .textDocument = .{ .uri = uri }, .position = .{ .line = @as(i64, 0), .character = @as(i64, 1) } },
        });
    }
    try testing.expect(uris.items.len >= 20);
    try frame(&input.writer, "{\"jsonrpc\":\"2.0\",\"id\":0,\"method\":\"shutdown\"}");
    try frame(&input.writer, "{\"jsonrpc\":\"2.0\",\"method\":\"exit\"}");

    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);
    const capture = try doxa.run(allocator, io, .{ .args = &.{"--lsp"}, .stdin = input.written() });
    defer capture.deinit(allocator);
    try testing.expectEqualStrings("", capture.stderr);
    try testing.expect(capture.succeeded());

    var frames = try collectFrameBodies(allocator, capture.stdout);
    defer frames.deinit();
    for (uris.items) |uri| {
        const has_error = for (frames.items) |body| {
            if (std.mem.indexOf(u8, body, uri) != null and std.mem.indexOf(u8, body, "\"severity\":1") != null) break true;
        } else false;
        if (!has_error) {
            std.debug.print("no error was published for {s}\n", .{uri});
            return error.NoDiagnosticsPublished;
        }
    }
}

test "lsp session: malformed framing exits cleanly without crashing" {
    const allocator = testing.allocator;
    const io = testing.io;

    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);
    const capture = try doxa.run(allocator, io, .{
        .args = &.{"--lsp"},
        .stdin = "Content-Length: nope\r\n\r\n",
    });
    defer capture.deinit(allocator);
    try testing.expectEqualStrings("", capture.stderr);
    try testing.expectEqual(@as(u8, 1), switch (capture.end) {
        .exited => |status| status,
        else => return error.ServerDidNotExit,
    });
    try testing.expect(std.mem.indexOf(u8, capture.stdout, "-32700") != null);
}

test "lsp session: repeated edits stay bounded and the session recovers" {
    const allocator = testing.allocator;
    const io = testing.io;

    const initial = "const value is 1 + 2\n";
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const uri = try writeTempDocument(allocator, io, &tmp, "edits.doxa", initial);
    defer allocator.free(uri);

    const Change = struct { text: []const u8 };
    var input = std.Io.Writer.Allocating.init(allocator);
    defer input.deinit();
    try appendJsonFrame(allocator, &input.writer, .{
        .jsonrpc = "2.0",
        .method = "textDocument/didOpen",
        .params = .{ .textDocument = .{
            .uri = uri,
            .languageId = "doxa",
            .version = @as(i64, 1),
            .text = initial,
        } },
    });

    const broken = "public function broken( returns int {\n";
    var version: i64 = 2;
    var edit_index: usize = 0;
    while (edit_index < 20) : (edit_index += 1) {
        var line_buffer: [128]u8 = undefined;
        const text = if (edit_index % 2 == 0)
            broken
        else
            try std.fmt.bufPrint(&line_buffer, "public function edit{d}() returns int {{\n    return 1\n}}\n", .{edit_index});
        try appendJsonFrame(allocator, &input.writer, .{
            .jsonrpc = "2.0",
            .method = "textDocument/didChange",
            .params = .{
                .textDocument = .{ .uri = uri, .version = version },
                .contentChanges = &[_]Change{.{ .text = text }},
            },
        });
        version += 1;
    }

    const final_text = "public function finalEdit() returns int {\n    return 1\n}\n";
    try appendJsonFrame(allocator, &input.writer, .{
        .jsonrpc = "2.0",
        .method = "textDocument/didChange",
        .params = .{
            .textDocument = .{ .uri = uri, .version = version },
            .contentChanges = &[_]Change{.{ .text = final_text }},
        },
    });
    try appendJsonFrame(allocator, &input.writer, .{
        .jsonrpc = "2.0",
        .id = @as(i64, 1),
        .method = "textDocument/documentSymbol",
        .params = .{ .textDocument = .{ .uri = uri } },
    });
    try frame(&input.writer, "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"shutdown\"}");
    try frame(&input.writer, "{\"jsonrpc\":\"2.0\",\"method\":\"exit\"}");

    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);
    const capture = try doxa.run(allocator, io, .{ .args = &.{"--lsp"}, .stdin = input.written() });
    defer capture.deinit(allocator);
    try testing.expectEqualStrings("", capture.stderr);
    try testing.expect(capture.succeeded());

    const symbols_body = (try responseForId(allocator, capture.stdout, 1)) orelse return error.MissingResponses;
    defer allocator.free(symbols_body);
    try testing.expect(std.mem.indexOf(u8, symbols_body, "\"name\":\"finalEdit\"") != null);

    const last_publish = (try lastMessageWithMethod(allocator, capture.stdout, "textDocument/publishDiagnostics")) orelse return error.NoDiagnosticsPublished;
    defer allocator.free(last_publish);
    try testing.expect(std.mem.indexOf(u8, last_publish, "\"severity\":1") == null);
    // Edits that wait behind one another share an analysis, so how many are
    // published depends on timing; the last always is.
    try testing.expect((try countMessagesWithMethod(allocator, capture.stdout, "textDocument/publishDiagnostics")) <= 22);
}

test "lsp session: large documents are analyzed" {
    const allocator = testing.allocator;
    const io = testing.io;

    var source_buffer = std.Io.Writer.Allocating.init(allocator);
    defer source_buffer.deinit();
    var line_index: usize = 0;
    while (source_buffer.written().len < 1024 * 1024) : (line_index += 1) {
        try source_buffer.writer.print("# padding {d} abcdefghijklmnopqrstuvwxyz0123456789abcdefghijklmnopqrstuvwxyz\n", .{line_index});
    }
    try source_buffer.writer.writeAll("public function largeDoc() returns int {\n    return 1\n}\n");
    const source = source_buffer.written();

    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const uri = try writeTempDocument(allocator, io, &tmp, "large.doxa", source);
    defer allocator.free(uri);

    var input = std.Io.Writer.Allocating.init(allocator);
    defer input.deinit();
    try appendJsonFrame(allocator, &input.writer, .{
        .jsonrpc = "2.0",
        .method = "textDocument/didOpen",
        .params = .{ .textDocument = .{
            .uri = uri,
            .languageId = "doxa",
            .version = @as(i64, 1),
            .text = source,
        } },
    });
    try appendJsonFrame(allocator, &input.writer, .{
        .jsonrpc = "2.0",
        .id = @as(i64, 1),
        .method = "textDocument/documentSymbol",
        .params = .{ .textDocument = .{ .uri = uri } },
    });
    try frame(&input.writer, "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"shutdown\"}");
    try frame(&input.writer, "{\"jsonrpc\":\"2.0\",\"method\":\"exit\"}");

    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);
    const capture = try doxa.run(allocator, io, .{ .args = &.{"--lsp"}, .stdin = input.written() });
    defer capture.deinit(allocator);
    try testing.expectEqualStrings("", capture.stderr);
    try testing.expect(capture.succeeded());

    const symbols_body = (try responseForId(allocator, capture.stdout, 1)) orelse return error.MissingResponses;
    defer allocator.free(symbols_body);
    try testing.expect(std.mem.indexOf(u8, symbols_body, "\"name\":\"largeDoc\"") != null);
}

test "lsp session: missing stdlib is reported without dropping the session" {
    const allocator = testing.allocator;
    const io = testing.io;

    const source = "public function kept() returns int {\n    return 1\n}\n";
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const uri = try writeTempDocument(allocator, io, &tmp, "nostd.doxa", source);
    defer allocator.free(uri);

    var dir_buffer: [std.fs.max_path_bytes]u8 = undefined;
    const tmp_path = try allocator.dupe(u8, dir_buffer[0..try tmp.dir.realPath(io, &dir_buffer)]);
    defer allocator.free(tmp_path);

    const exe_name = if (builtin.os.tag == .windows) "doxa.exe" else "doxa";
    try tmp.dir.createDirPath(io, "bin");
    const copied_exe = try std.fs.path.join(allocator, &.{ tmp_path, "bin", exe_name });
    defer allocator.free(copied_exe);

    const base_doxa: harness.Doxa = try .init(allocator, io);
    defer base_doxa.deinit(allocator);
    try std.Io.Dir.copyFileAbsolute(base_doxa.exe, copied_exe, io, .{ .replace = true });

    const exe_z = try allocator.dupeZ(u8, copied_exe);
    defer allocator.free(exe_z);
    const root_z = try allocator.dupeZ(u8, tmp_path);
    defer allocator.free(root_z);
    const include = try std.fmt.allocPrint(allocator, "--include={s}", .{tmp_path});
    defer allocator.free(include);
    const isolated = harness.Doxa{ .exe = exe_z, .root = root_z, .include = include };

    var input = std.Io.Writer.Allocating.init(allocator);
    defer input.deinit();
    try appendJsonFrame(allocator, &input.writer, .{
        .jsonrpc = "2.0",
        .method = "textDocument/didOpen",
        .params = .{ .textDocument = .{
            .uri = uri,
            .languageId = "doxa",
            .version = @as(i64, 1),
            .text = source,
        } },
    });
    try appendJsonFrame(allocator, &input.writer, .{
        .jsonrpc = "2.0",
        .id = @as(i64, 1),
        .method = "textDocument/documentSymbol",
        .params = .{ .textDocument = .{ .uri = uri } },
    });
    try frame(&input.writer, "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"shutdown\"}");
    try frame(&input.writer, "{\"jsonrpc\":\"2.0\",\"method\":\"exit\"}");

    const capture = try isolated.run(allocator, io, .{ .args = &.{"--lsp"}, .cwd = tmp_path, .stdin = input.written() });
    defer capture.deinit(allocator);
    if (!capture.succeeded()) {
        std.debug.print("isolated doxa --lsp ended {any}:\n{s}\n{s}", .{ capture.end, capture.stderr, capture.stuck });
        return error.ServerFailed;
    }
    try testing.expectEqualStrings("", capture.stderr);

    const diagnostic = (try lastMessageWithMethod(allocator, capture.stdout, "textDocument/publishDiagnostics")) orelse return error.NoDiagnosticsPublished;
    defer allocator.free(diagnostic);
    try testing.expect(std.mem.indexOf(u8, diagnostic, "E7012") != null);
    try testing.expect(std.mem.indexOf(u8, diagnostic, "standard library was not found") != null);

    const symbols_body = (try responseForId(allocator, capture.stdout, 1)) orelse return error.MissingResponses;
    defer allocator.free(symbols_body);
    try testing.expect(std.mem.indexOf(u8, symbols_body, "\"result\":[]") != null);

    const shutdown_body = (try responseForId(allocator, capture.stdout, 2)) orelse return error.MissingResponses;
    defer allocator.free(shutdown_body);
    try testing.expect(std.mem.indexOf(u8, shutdown_body, "\"result\":null") != null);
}
