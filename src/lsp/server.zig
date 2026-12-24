//! The language server session: protocol loop, document store, analysis, and
//! request dispatch. Feature-specific payloads live in sibling modules.

const std = @import("std");
const source_cache = @import("../utils/source_cache.zig");
const reporting = @import("../utils/reporting.zig");
const constants = @import("../common/constants.zig");
const Reporter = reporting.Reporter;
const ReporterOptions = reporting.ReporterOptions;
const MemoryImport = @import("../utils/memory.zig");
const MemoryManager = MemoryImport.MemoryManager;
const LexicalAnalyzer = @import("../analysis/lexical.zig").LexicalAnalyzer;
const Parser = @import("../parser/parser_types.zig").Parser;
const module_graph = @import("../module/graph.zig");
const install = @import("../install.zig");
const ModuleLoader = @import("../module/loader.zig").ModuleLoader;
const SemanticAnalyzer = @import("../analysis/semantic/semantic.zig").SemanticAnalyzer;
const Errors = @import("../utils/errors.zig");
const stdlib = @import("../stdlib/catalog.zig");
const completion = @import("completion.zig");
const hover = @import("hover.zig");
const inbox_mod = @import("inbox.zig");
const index = @import("index.zig");
const model = @import("model.zig");
const signature = @import("signature.zig");
const symbols = @import("symbols.zig");
const text_util = @import("text.zig");
const transport = @import("transport.zig");

const JsonValue = model.JsonValue;
const Document = model.Document;
const ResponseSink = transport.ResponseSink;
const Inbox = inbox_mod.Inbox;
const Message = inbox_mod.Message;

pub const RunOptions = struct {
    reporter_options: ReporterOptions,
    trace_io: bool = false,
};

/// Beta LSP surface (advertised in `initialize`):
///   - full-document synchronization (`textDocument/didOpen`, `didChange`,
///     `didClose`)
///   - completion, hover, signature help, inlay hints, document symbols
///   - `$/cancelRequest`, for a request that is still waiting its turn
///
/// Post-beta (deliberately not advertised; requests receive JSON-RPC
/// `Method not found` -32601):
///   - textDocument/definition
///   - textDocument/references
///   - textDocument/rename
///   - textDocument/codeAction
///   - textDocument/semanticTokens/full
///
/// The language server is a beta/preview surface: this subset is intentional
/// and covered by end-to-end tests.
pub const supported_methods = [_][]const u8{
    "initialize",
    "initialized",
    "shutdown",
    "exit",
    "textDocument/didOpen",
    "textDocument/didChange",
    "textDocument/didClose",
    "textDocument/completion",
    "textDocument/hover",
    "textDocument/signatureHelp",
    "textDocument/inlayHint",
    "textDocument/documentSymbol",
    "$/cancelRequest",
};

/// Methods explicitly deferred to post-beta. Requests are answered with
/// -32601 (`Method not found`) rather than advertised in capabilities.
pub const post_beta_methods = [_][]const u8{
    "textDocument/definition",
    "textDocument/references",
    "textDocument/rename",
    "textDocument/codeAction",
    "textDocument/semanticTokens/full",
};

const initialize_result_json =
    \\{"capabilities":{"textDocumentSync":{"openClose":true,"change":1},"completionProvider":{"triggerCharacters":["@","."]},"signatureHelpProvider":{"triggerCharacters":["(",","]},"inlayHintProvider":true,"hoverProvider":true,"documentSymbolProvider":true},"serverInfo":{"name":"Doxa"}}
;

/// Maximum document text held in memory. Larger documents are not analyzed
/// and get a single diagnostic instead of unbounded memory/work.
pub const max_document_bytes: usize = constants.MAX_LSP_FILE_BYTES;

/// Serve the protocol over stdio until the client sends `exit` or closes the
/// stream. Returns the exit status the protocol prescribes: 0 when the client
/// sent `shutdown` first, 1 otherwise (an `exit` without `shutdown`, or a
/// client that went away).
pub fn run(io: std.Io, allocator: std.mem.Allocator, options: RunOptions) !u8 {
    var cache = source_cache.SourceCache.init(allocator);
    defer cache.deinit();
    // Protocol mode never writes human diagnostics to stderr; the client reads
    // diagnostics from textDocument/publishDiagnostics.
    var reporter_options = options.reporter_options;
    reporter_options.log_to_stderr = false;
    var reporter = Reporter.init(io, allocator, reporter_options, &cache);
    defer reporter.deinit();

    const std_dir = try install.stdDir(io, allocator);
    defer allocator.free(std_dir);

    var sink = transport.StdIoSink.init(io, options.trace_io);
    var server = Server.init(allocator, &reporter, std_dir, sink.asResponseSink(), options.trace_io);
    defer server.deinit();

    try server.loop(io);
    return if (server.shutdown_requested) 0 else 1;
}

pub const Server = struct {
    allocator: std.mem.Allocator,
    reporter: *Reporter,
    /// The standard library: the `std` root of every document's module graph,
    /// and the directory the completion catalog is read from. Borrowed.
    std_dir: []const u8,
    documents: std.StringHashMap(Document),
    /// The index of a request that names no open document. Always empty.
    no_symbols: model.SymbolIndex,
    stdlib_arena: std.heap.ArenaAllocator,
    /// The loaded standard-library catalog; `null` until the first completion
    /// or hover. On load failure it is set to an empty catalog so the (failed)
    /// filesystem lookup happens at most once per session.
    stdlib: ?stdlib.Catalog,
    shutdown_requested: bool,
    should_exit: bool,
    sink: ResponseSink,
    trace_io: bool,

    pub fn init(allocator: std.mem.Allocator, reporter: *Reporter, std_dir: []const u8, sink: ResponseSink, trace_io: bool) Server {
        return .{
            .allocator = allocator,
            .reporter = reporter,
            .std_dir = std_dir,
            .documents = std.StringHashMap(Document).init(allocator),
            .no_symbols = model.SymbolIndex.init(allocator),
            .stdlib_arena = std.heap.ArenaAllocator.init(allocator),
            .stdlib = null,
            .shutdown_requested = false,
            .should_exit = false,
            .sink = sink,
            .trace_io = trace_io,
        };
    }

    pub fn deinit(self: *Server) void {
        var it = self.documents.iterator();
        while (it.next()) |entry| {
            self.freeDocument(entry.key_ptr.*, entry.value_ptr.*);
        }
        self.documents.deinit();
        self.no_symbols.deinit();
        self.stdlib_arena.deinit();
    }

    /// What a feature may read to answer a request about the document `uri`.
    pub fn features(self: *Server, uri: ?[]const u8) model.FeatureContext {
        const document = if (uri) |name| self.documents.getPtr(name) else null;
        return .{
            .allocator = self.allocator,
            .documents = &self.documents,
            .index = if (document) |doc| &doc.index else &self.no_symbols,
            .stdlib = if (self.stdlib) |*cat| cat else null,
        };
    }

    /// Loads the standard-library catalog from `std_dir` once. Failure is
    /// non-fatal: completion degrades to imported symbols.
    fn ensureStdlib(self: *Server, io: std.Io) void {
        if (self.stdlib != null) return;

        self.stdlib = stdlib.load(self.stdlib_arena.allocator(), io, self.std_dir) catch blk: {
            break :blk .{ .modules = &.{} };
        };
    }

    fn loop(self: *Server, io: std.Io) !void {
        var stdin_buffer: [4096]u8 = undefined;
        var stdin_reader = std.Io.File.stdin().reader(io, &stdin_buffer);

        var inbox = Inbox.init(io, self.allocator);
        defer inbox.deinit();
        var reading = try io.concurrent(Inbox.fill, .{ &inbox, &stdin_reader.interface, self.trace_io });
        defer reading.cancel(io);
        self.serve(io, &inbox);
    }

    /// Serve `inbox` until the client sends `exit`, closes the stream, or stops
    /// reading.
    ///
    /// Analysis is the only slow work, and it waits until no message does: a
    /// burst of edits costs one analysis, of the text it ends with. A request
    /// about a document analyzes its latest text first, and `shutdown` analyzes
    /// whatever is left.
    pub fn serve(self: *Server, io: std.Io, inbox: *Inbox) void {
        while (!self.should_exit) {
            if (inbox.isEmpty()) {
                if (self.staleDocument()) |uri| {
                    self.analyzeAndPublish(io, uri) catch |err| switch (err) {
                        error.ClientGone => return,
                        else => {},
                    };
                    continue;
                }
            }
            var message = inbox.take() orelse return;
            defer message.deinit(self.allocator);
            self.handleMessage(io, &message, inbox) catch |err| switch (err) {
                error.ClientGone => return,
            };
        }
    }

    /// Handle one payload and settle every document it changed.
    pub fn handlePayload(self: *Server, io: std.Io, payload: []const u8) !void {
        var message: Message = .parse(self.allocator, try self.allocator.dupe(u8, payload));
        defer message.deinit(self.allocator);
        try self.handleMessage(io, &message, null);
        while (self.staleDocument()) |uri| try self.analyzeAndPublish(io, uri);
    }

    fn staleDocument(self: *Server) ?[]const u8 {
        var it = self.documents.iterator();
        while (it.next()) |entry| {
            if (entry.value_ptr.stale) return entry.key_ptr.*;
        }
        return null;
    }

    /// Answer `message`. Only a client that stopped reading ends the session:
    /// any other failure is the answer to the request that met it.
    fn handleMessage(self: *Server, io: std.Io, message: *const Message, inbox: ?*Inbox) error{ClientGone}!void {
        const root = switch (message.body) {
            .json => |parsed| parsed.value,
            .not_json, .bad_framing => return self.sendErrorResponse(null, -32700, "Parse error"),
            .too_large => return self.sendErrorResponse(null, -32600, std.fmt.comptimePrint(
                "Message skipped: it is over the {d} MiB limit",
                .{transport.default_max_message_bytes / (1024 * 1024)},
            )),
        };
        if (root != .object) return self.sendErrorResponse(null, -32600, "Invalid request");
        const obj = root.object;

        const id = obj.get("id");
        if (id) |value| switch (value) {
            .integer, .float, .number_string, .string, .null => {},
            else => return self.sendErrorResponse(null, -32600, "Invalid request"),
        };
        const method_value = obj.get("method") orelse {
            // The server sends no requests, so a response answers nothing.
            if (obj.contains("result") or obj.contains("error")) return;
            return self.sendErrorResponse(id, -32600, "Invalid request");
        };
        if (method_value != .string) return self.sendErrorResponse(id, -32600, "Invalid request");
        const method = method_value.string;

        if (std.mem.eql(u8, method, "exit")) {
            self.should_exit = true;
            return;
        }
        if (self.shutdown_requested) {
            if (id != null) try self.sendErrorResponse(id, -32600, "The server is shutting down");
            return;
        }
        if (id) |request| if (inbox) |waiting| {
            if (waiting.cancels(request)) return self.sendErrorResponse(id, -32800, "Request cancelled");
        };
        self.dispatch(io, method, id, obj.get("params")) catch |err| {
            if (err == error.ClientGone) return error.ClientGone;
            if (id != null) try self.sendErrorResponse(id, -32603, Errors.describeSystemError(err) orelse "Internal error");
        };
    }

    const Request = enum { initialize, shutdown, completion, signatureHelp, inlayHint, hover, documentSymbol };
    const requests = std.StaticStringMap(Request).initComptime(.{
        .{ "initialize", .initialize },
        .{ "shutdown", .shutdown },
        .{ "textDocument/completion", .completion },
        .{ "textDocument/signatureHelp", .signatureHelp },
        .{ "textDocument/inlayHint", .inlayHint },
        .{ "textDocument/hover", .hover },
        .{ "textDocument/documentSymbol", .documentSymbol },
    });

    fn dispatch(self: *Server, io: std.Io, method: []const u8, maybe_id: ?JsonValue, params: ?JsonValue) !void {
        if (requests.get(method)) |request| {
            const id = maybe_id orelse return self.sendErrorResponse(null, -32600, "Invalid request");
            // A request about a document is answered from its latest text.
            if (documentUri(params)) |uri| {
                if (self.documents.getPtr(uri)) |doc| {
                    if (doc.stale) try self.analyzeAndPublish(io, uri);
                }
            }
            switch (request) {
                .initialize => try self.handleInitialize(id, params),
                .shutdown => {
                    // The answer promises that everything before it is done,
                    // and `exit` may already be waiting behind it.
                    while (self.staleDocument()) |uri| try self.analyzeAndPublish(io, uri);
                    try self.handleShutdown(id);
                },
                .completion => try self.handleCompletion(io, id, params),
                .signatureHelp => try self.handleSignatureHelp(io, id, params),
                .inlayHint => try self.handleInlayHint(id, params),
                .hover => try self.handleHover(io, id, params),
                .documentSymbol => try self.handleDocumentSymbol(id, params),
            }
        } else if (std.mem.eql(u8, method, "textDocument/didOpen")) {
            try self.handleDidOpen(io, params);
        } else if (std.mem.eql(u8, method, "textDocument/didChange")) {
            try self.handleDidChange(io, params);
        } else if (std.mem.eql(u8, method, "textDocument/didClose")) {
            try self.handleDidClose(io, params);
        } else if (maybe_id != null) {
            // The post-beta methods are among these: never advertised.
            try self.sendErrorResponse(maybe_id, -32601, "Method not found");
        }
        // `initialized` and `$/cancelRequest` need nothing here, and an unknown
        // notification is ignored.
    }

    fn documentUri(params: ?JsonValue) ?[]const u8 {
        const value = params orelse return null;
        if (value != .object) return null;
        const doc = value.object.get("textDocument") orelse return null;
        if (doc != .object) return null;
        const uri = doc.object.get("uri") orelse return null;
        return if (uri == .string and uri.string.len > 0) uri.string else null;
    }

    fn handleInitialize(
        self: *Server,
        id: JsonValue,
        params: ?JsonValue,
    ) !void {
        _ = params;

        var buffer: std.Io.Writer.Allocating = .init(self.allocator);
        errdefer buffer.deinit();

        const writer = &buffer.writer;

        try writer.writeAll("{\"jsonrpc\":\"2.0\",\"id\":");
        try transport.writeJsonValue(writer, id);
        try writer.writeAll(",\"result\":");
        try writer.writeAll(initialize_result_json);
        try writer.writeAll("}");

        const payload = try buffer.toOwnedSlice();
        defer self.allocator.free(payload);

        try self.sendMessage(payload);
    }

    fn handleShutdown(self: *Server, id: JsonValue) !void {
        self.shutdown_requested = true;

        var buffer: std.Io.Writer.Allocating = .init(self.allocator);
        errdefer buffer.deinit();

        const writer = &buffer.writer;

        try writer.writeAll("{\"jsonrpc\":\"2.0\",\"id\":");
        try transport.writeJsonValue(writer, id);
        try writer.writeAll(",\"result\":null}");

        const payload = try buffer.toOwnedSlice();
        defer self.allocator.free(payload);

        try self.sendMessage(payload);
    }

    fn handleDidOpen(self: *Server, io: std.Io, params: ?JsonValue) !void {
        const uri = documentUri(params) orelse return;
        const text = params.?.object.get("textDocument").?.object.get("text") orelse return;
        if (text != .string) return;
        try self.updateDocument(io, uri, text.string);
    }

    fn handleDidChange(self: *Server, io: std.Io, params: ?JsonValue) !void {
        const uri = documentUri(params) orelse return;
        const changes = params.?.object.get("contentChanges") orelse return;
        if (changes != .array or changes.array.items.len == 0) return;
        // Each change holds the whole document, so only the last one counts.
        const change = changes.array.items[changes.array.items.len - 1];
        if (change != .object) return;
        const text = change.object.get("text") orelse return;
        if (text != .string) return;

        if (self.documents.getPtr(uri)) |existing| {
            if (std.mem.eql(u8, existing.text, text.string)) return;
        }
        try self.updateDocument(io, uri, text.string);
    }

    fn updateDocument(self: *Server, io: std.Io, uri: []const u8, text: []const u8) !void {
        if (text.len > max_document_bytes) return self.reportOversizedDocument(io, uri, text.len);
        try self.storeDocument(uri, text);
    }

    fn handleDidClose(self: *Server, io: std.Io, params: ?JsonValue) !void {
        const uri = documentUri(params) orelse return;
        self.reporter.clear();
        self.removeDocument(uri);
        self.reporter.dropPublishedDiagnostics(uri);
        try self.publishDiagnostics(io, uri);
    }

    fn handleCompletion(self: *Server, io: std.Io, id: JsonValue, params: ?JsonValue) !void {
        self.ensureStdlib(io);
        const env = self.features(documentUri(params));
        const ctx = text_util.computeCompletionContext(env, params);
        const payload = try completion.buildCompletionPayload(env, id, ctx);
        defer self.allocator.free(payload);
        try self.sendMessage(payload);
    }

    fn handleHover(self: *Server, io: std.Io, id: JsonValue, params: ?JsonValue) !void {
        self.ensureStdlib(io);
        const payload = try hover.buildHoverPayload(self.features(documentUri(params)), id, params);
        defer self.allocator.free(payload);
        try self.sendMessage(payload);
    }

    fn handleSignatureHelp(self: *Server, io: std.Io, id: JsonValue, params: ?JsonValue) !void {
        self.ensureStdlib(io);
        const payload = try signature.buildSignatureHelpPayload(self.features(documentUri(params)), id, params);
        defer self.allocator.free(payload);
        try self.sendMessage(payload);
    }

    fn handleInlayHint(self: *Server, id: JsonValue, params: ?JsonValue) !void {
        const payload = try symbols.buildInlayHintPayload(self.features(documentUri(params)), id, params);
        defer self.allocator.free(payload);
        try self.sendMessage(payload);
    }

    fn handleDocumentSymbol(self: *Server, id: JsonValue, params: ?JsonValue) !void {
        const payload = try symbols.buildDocumentSymbolsPayload(self.features(documentUri(params)), id);
        defer self.allocator.free(payload);
        try self.sendMessage(payload);
    }

    /// Hold `text` as the document `uri`, to be analyzed.
    pub fn storeDocument(self: *Server, uri: []const u8, text: []const u8) !void {
        if (text.len > max_document_bytes) return error.DocumentTooLarge;
        const text_copy = try self.allocator.dupe(u8, text);
        errdefer self.allocator.free(text_copy);

        if (self.documents.getPtr(uri)) |existing| {
            self.allocator.free(existing.text);
            existing.text = text_copy;
            existing.stale = true;
            return;
        }

        const path: ?[]u8 = reporting.convertUriToPath(self.allocator, uri) catch |err| switch (err) {
            error.OutOfMemory, error.WriteFailed => return error.OutOfMemory,
            else => null,
        };
        errdefer if (path) |owned| self.allocator.free(owned);
        const key = try self.allocator.dupe(u8, uri);
        errdefer self.allocator.free(key);

        try self.documents.put(key, .{
            .path = path,
            .text = text_copy,
            .index = model.SymbolIndex.init(self.allocator),
        });
    }

    fn removeDocument(self: *Server, uri: []const u8) void {
        if (self.documents.fetchRemove(uri)) |entry| {
            self.freeDocument(entry.key, entry.value);
        }
    }

    fn freeDocument(self: *Server, key: []const u8, doc: Document) void {
        self.allocator.free(key);
        if (doc.path) |path| self.allocator.free(path);
        self.allocator.free(doc.text);
        var symbols_found = doc.index;
        symbols_found.deinit();
    }

    fn analyzeAndPublish(self: *Server, io: std.Io, uri: []const u8) !void {
        const doc = self.documents.getPtr(uri) orelse return;
        doc.stale = false;
        self.performAnalysis(io, doc, uri) catch |err| {
            // Never publish a failure as a clean document.
            if (self.reporter.firstErrorSince(0) == null) {
                const at = startOf(doc.path orelse "", uri);
                if (Errors.describeSystemError(err)) |words| {
                    self.reporter.reportCompileError(at, Errors.ErrorCode.SYSTEM_ERROR, "Analysis stopped: {s}", .{words});
                } else {
                    self.reporter.reportCompileError(at, Errors.ErrorCode.INTERNAL_ERROR, "Analysis stopped by an internal compiler error (`{s}`). This is a compiler bug, not an error in the program", .{@errorName(err)});
                }
            }
        };
        try self.publishDiagnostics(io, uri);
    }

    fn startOf(path: []const u8, uri: []const u8) reporting.Location {
        return .{
            .file = path,
            .file_uri = uri,
            .range = .{ .start_line = 1, .start_col = 1, .end_line = 1, .end_col = 1 },
        };
    }

    /// A document over the session limit is not stored or analyzed. Publish a
    /// bounded diagnostic so the client still sees why the document is inert,
    /// and keep the session alive.
    fn reportOversizedDocument(self: *Server, io: std.Io, uri: []const u8, text_len: usize) !void {
        self.reporter.clear();
        self.removeDocument(uri);
        self.reporter.dropPublishedDiagnostics(uri);
        self.reporter.reportCompileError(startOf("", uri), null, "document is {d} bytes, exceeding the language server limit of {d} bytes; analysis skipped", .{ text_len, max_document_bytes });
        defer self.reporter.clear();
        try self.publishDiagnostics(io, uri);
    }

    /// Analyze `doc`, leaving its diagnostics in the reporter and, if it has no
    /// errors, its symbols in its index.
    pub fn performAnalysis(self: *Server, io: std.Io, doc: *Document, uri: []const u8) Errors.ErrorList!void {
        self.reporter.clear();
        // Never leave symbols from a previous successful analysis behind when
        // this edit fails to lex, parse, or analyze.
        doc.index.clear();
        const path = doc.path orelse {
            self.reporter.reportWarning(startOf("", uri), null, "This document is not a file, so it is not analyzed. Save it to see its errors.", .{});
            return;
        };

        var memory_manager = try MemoryManager.init(self.allocator);
        defer memory_manager.deinit();

        var graph_store = module_graph.ModuleGraph.initForEntry(io, self.allocator, path, self.std_dir, &.{}) catch |err| switch (err) {
            error.OutOfMemory => return error.OutOfMemory,
            else => {
                self.reportUnresolvableRoot(io, path, uri);
                return error.ModuleRootUnknown;
            },
        };
        defer graph_store.deinit();

        // Diagnostics borrow names from the memory and graph above, so they
        // are settled before either goes.
        var entry: ?module_graph.ModuleId = null;
        defer self.settleDiagnostics(&graph_store, entry, path, uri);

        try self.analyzeText(io, doc, path, uri, &memory_manager, &graph_store, &entry);
    }

    fn analyzeText(
        self: *Server,
        io: std.Io,
        doc: *Document,
        path: []const u8,
        uri: []const u8,
        memory_manager: *MemoryManager,
        graph_store: *module_graph.ModuleGraph,
        entry_id: *?module_graph.ModuleId,
    ) Errors.ErrorList!void {
        const allocator = memory_manager.getAnalysisAllocator();
        var lexer = try LexicalAnalyzer.init(io, allocator, doc.text, path, self.reporter);
        defer lexer.deinit();
        try lexer.initKeywords();

        var tokens = try lexer.lexTokens();
        defer tokens.deinit();

        var parser = Parser.init(io, allocator, tokens.items, path, uri, self.reporter);
        const statements = parser.execute() catch |err| {
            // The parser reports most errors where it finds them; one it only
            // returned is reported here.
            if (self.reporter.firstErrorSince(0) == null) parser.reportParseError(err);
            return err;
        };

        var loader = ModuleLoader.init(io, allocator, self.reporter, graph_store);
        const entry = try loader.registerEntry(path, doc.text, statements);
        entry_id.* = entry.id;

        var semantic = SemanticAnalyzer.init(allocator, self.reporter, memory_manager, &loader, entry.id, parser.entry_point_name);
        defer semantic.deinit();
        try semantic.analyzeProgram();

        index.populate(&doc.index, &semantic, memory_manager, statements);
    }

    /// Leave only diagnostics the document can show. When all that is wrong is
    /// somewhere else, say so where the document brings it in.
    fn settleDiagnostics(self: *Server, graph_store: *module_graph.ModuleGraph, entry: ?module_graph.ModuleId, path: []const u8, uri: []const u8) void {
        if (!self.reporter.hasErrorIn(uri)) {
            if (self.reporter.firstErrorOutside(uri)) |outside| self.reportOutsideError(graph_store, entry, path, uri, outside);
        }
        self.reporter.keepDocument(path, uri);
    }

    fn reportOutsideError(
        self: *Server,
        graph_store: *module_graph.ModuleGraph,
        entry: ?module_graph.ModuleId,
        path: []const u8,
        uri: []const u8,
        outside: reporting.Diagnostic,
    ) void {
        var at = startOf(path, uri);
        const loc = outside.loc orelse {
            self.reporter.reportCompileError(at, outside.code, "{s}", .{outside.message});
            return;
        };
        if (outside.phase == .Internal) {
            self.reporter.reportCompileError(at, Errors.ErrorCode.INTERNAL_ERROR, "Internal compiler error: {s}", .{outside.message});
            return;
        }
        if (entry) |id| {
            // The document's own import of the file, if it is a direct one.
            var bindings = graph_store.record(id).bindings.valueIterator();
            while (bindings.next()) |bound| {
                const module = switch (bound.binding) {
                    .namespace => |module| module,
                    .symbol => |symbol| symbol.module,
                };
                if (module == id or !std.mem.eql(u8, graph_store.filePath(module), loc.file)) continue;
                const span = bound.span orelse continue;
                at.range = span.location.range;
                break;
            }
        }
        self.reporter.reportWithRelated(
            .CompileTime,
            .Error,
            at,
            outside.code,
            &.{.{ .message = "the error is here", .location = loc }},
            "Error in the imported file '{s}', line {d}: {s}",
            .{ std.fs.path.basename(loc.file), loc.range.start_line, outside.message },
        );
    }

    /// A document's roots are its own directory and the standard library; one
    /// that does not exist leaves nothing to analyze. Say which, at the top of
    /// the document, so the client shows why it has no other diagnostics.
    fn reportUnresolvableRoot(self: *Server, io: std.Io, path: []const u8, uri: []const u8) void {
        const location = startOf(path, uri);
        const std_exists = if (module_graph.physicalPath(io, self.allocator, self.std_dir)) |real| blk: {
            self.allocator.free(real);
            break :blk true;
        } else |_| false;
        if (std_exists) {
            self.reporter.reportCompileError(location, Errors.ErrorCode.MODULE_ROOT_UNKNOWN, "This document's directory could not be resolved as a module root", .{});
        } else {
            self.reporter.reportCompileError(location, Errors.ErrorCode.MODULE_ROOT_UNKNOWN, "The standard library was not found at '{s}'; the language server cannot resolve this document's modules", .{self.std_dir});
        }
    }

    fn publishDiagnostics(self: *Server, io: std.Io, uri: []const u8) !void {
        const payload = try self.reporter.buildPublishDiagnosticsPayload(self.allocator, uri);
        defer self.allocator.free(payload);
        try self.sendMessage(payload);
        try self.reporter.markDiagnosticsPublished(uri, std.Io.Timestamp.now(io, .real).toNanoseconds());
    }

    fn sendMessage(self: *Server, payload: []const u8) error{ClientGone}!void {
        self.sink.sendFn(self.sink.context, payload) catch return error.ClientGone;
    }

    /// A failure to build the response, for want of memory, drops it.
    fn sendErrorResponse(self: *Server, id: ?JsonValue, code: i64, message: []const u8) error{ClientGone}!void {
        const payload = transport.jsonStringifyAlloc(self.allocator, .{
            .jsonrpc = "2.0",
            .id = id orelse .null,
            .@"error" = .{ .code = code, .message = message },
        }, .{}) catch return;
        defer self.allocator.free(payload);
        try self.sendMessage(payload);
    }
};
