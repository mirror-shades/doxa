const std = @import("std");
const ast = @import("../ast/ast.zig");
const errors = @import("../utils/errors.zig");
const ErrorList = errors.ErrorList;
const Location = @import("../utils/reporting.zig").Location;

const TokenKind = enum {
    ident,
    string_lit,
    symbol,
};

const Token = struct {
    kind: TokenKind,
    lexeme: []const u8,
};

/// Why a block was refused: `at` is the offset in its source.
pub const Problem = struct { at: usize, message: []const u8 };

/// The file location of `source[at..][0..len]`, where `source` begins at
/// `origin`.
pub fn locate(origin: Location, source: []const u8, at: usize, len: usize) Location {
    const before = source[0..at];
    const line = origin.range.start_line + std.mem.count(u8, before, "\n");
    const col = if (std.mem.lastIndexOfScalar(u8, before, '\n')) |newline| at - newline else origin.range.start_col + at;
    var location = origin;
    location.range = .{ .start_line = line, .start_col = col, .end_line = line, .end_col = col + len };
    return location;
}

const Tokenizer = struct {
    input: []const u8,
    allocator: std.mem.Allocator,
    /// Filled by `fail`; null when the caller only needs to know it failed.
    problem: ?*?Problem,
    i: usize = 0,
    block_comment_depth: usize = 0,
    peeked: ?Token = null,

    fn init(allocator: std.mem.Allocator, input: []const u8, problem: ?*?Problem) Tokenizer {
        return .{ .input = input, .allocator = allocator, .problem = problem };
    }

    /// Refuse the block at `at`, a slice of the input.
    fn fail(self: *Tokenizer, at: []const u8, comptime fmt: []const u8, args: anytype) ErrorList {
        if (self.problem) |problem| problem.* = .{
            .at = @intFromPtr(at.ptr) - @intFromPtr(self.input.ptr),
            .message = try std.fmt.allocPrint(self.allocator, fmt, args),
        };
        return error.InlineZigNotValid;
    }

    /// The next token, where the block may not end.
    fn require(self: *Tokenizer, comptime expected: []const u8) ErrorList!Token {
        return (try self.next()) orelse self.fail(self.input[self.input.len..], "expected {s}, but the block ends here", .{expected});
    }

    fn expect(self: *Tokenizer, kind: TokenKind, lexeme: []const u8) ErrorList!void {
        const tok = (try self.next()) orelse return self.fail(self.input[self.input.len..], "expected `{s}`, but the block ends here", .{lexeme});
        if (!tokenIs(tok, kind, lexeme)) return self.fail(tok.lexeme, "expected `{s}`, found `{s}`", .{ lexeme, tok.lexeme });
    }

    fn expectName(self: *Tokenizer, comptime what: []const u8) ErrorList!Token {
        const tok = try self.require(what);
        if (tok.kind != .ident) return self.fail(tok.lexeme, "expected " ++ what ++ ", found `{s}`", .{tok.lexeme});
        return tok;
    }

    const Snapshot = struct { i: usize, block_comment_depth: usize, peeked: ?Token };

    fn save(self: *Tokenizer) Snapshot {
        return .{ .i = self.i, .block_comment_depth = self.block_comment_depth, .peeked = self.peeked };
    }

    fn restore(self: *Tokenizer, snap: Snapshot) void {
        self.i = snap.i;
        self.block_comment_depth = snap.block_comment_depth;
        self.peeked = snap.peeked;
    }

    fn peek(self: *Tokenizer) ErrorList!?Token {
        if (self.peeked == null) {
            self.peeked = try self.nextInternal();
        }
        return self.peeked;
    }

    fn next(self: *Tokenizer) ErrorList!?Token {
        if (self.peeked) |t| {
            self.peeked = null;
            return t;
        }
        return try self.nextInternal();
    }

    fn nextInternal(self: *Tokenizer) ErrorList!?Token {
        const s = self.input;
        while (true) {
            if (self.i >= s.len) return null;

            const ch = s[self.i];
            const next_ch = if (self.i + 1 < s.len) s[self.i + 1] else 0;

            // Whitespace
            if (std.ascii.isWhitespace(ch)) {
                self.i += 1;
                continue;
            }

            // Line comments
            if (ch == '/' and next_ch == '/') {
                self.i += 2;
                while (self.i < s.len and s[self.i] != '\n') : (self.i += 1) {}
                continue;
            }

            // Block comments (nested)
            if (ch == '/' and next_ch == '*') {
                const start = self.i;
                self.i += 2;
                self.block_comment_depth += 1;
                while (self.block_comment_depth > 0) {
                    if (self.i >= s.len) return self.fail(s[start..], "this comment never ends", .{});
                    const a = s[self.i];
                    const b = if (self.i + 1 < s.len) s[self.i + 1] else 0;
                    if (a == '/' and b == '*') {
                        self.block_comment_depth += 1;
                        self.i += 2;
                        continue;
                    }
                    if (a == '*' and b == '/') {
                        self.block_comment_depth -= 1;
                        self.i += 2;
                        continue;
                    }
                    self.i += 1;
                }
                continue;
            }

            // A multi-line string's line: everything after `\\` is text.
            if (ch == '\\' and next_ch == '\\') {
                const start = self.i;
                while (self.i < s.len and s[self.i] != '\n') : (self.i += 1) {}
                return Token{ .kind = .string_lit, .lexeme = s[start..self.i] };
            }

            // String literal
            if (ch == '"') {
                const start = self.i;
                self.i += 1;
                var escaped = false;
                while (self.i < s.len) : (self.i += 1) {
                    const c = s[self.i];
                    if (escaped) {
                        escaped = false;
                        continue;
                    }
                    if (c == '\\') {
                        escaped = true;
                        continue;
                    }
                    if (c == '"') {
                        self.i += 1;
                        return Token{ .kind = .string_lit, .lexeme = s[start..self.i] };
                    }
                }
                return self.fail(s[start..], "this string never ends", .{});
            }

            // Character literal (ignore as a single token)
            if (ch == '\'') {
                const start = self.i;
                self.i += 1;
                var escaped = false;
                while (self.i < s.len) : (self.i += 1) {
                    const c = s[self.i];
                    if (escaped) {
                        escaped = false;
                        continue;
                    }
                    if (c == '\\') {
                        escaped = true;
                        continue;
                    }
                    if (c == '\'') {
                        self.i += 1;
                        return Token{ .kind = .string_lit, .lexeme = s[start..self.i] };
                    }
                }
                return self.fail(s[start..], "this character literal never ends", .{});
            }

            // Two-char symbol
            if (ch == '-' and next_ch == '>') {
                const start = self.i;
                self.i += 2;
                return Token{ .kind = .symbol, .lexeme = s[start..self.i] };
            }

            // Single-char symbols
            if (ch == '(' or ch == ')' or ch == '{' or ch == '}' or ch == '[' or ch == ']' or ch == ',' or ch == ':' or ch == ';' or ch == '=') {
                const start = self.i;
                self.i += 1;
                return Token{ .kind = .symbol, .lexeme = s[start..self.i] };
            }

            // Quoted identifier: `@"name"` is the identifier `name`, which
            // lets a Doxa path be spelled (`@"DoxaEnum_error.Method"`).
            if (ch == '@' and next_ch == '"') {
                const start = self.i + 2;
                self.i = start;
                while (self.i < s.len and s[self.i] != '"') : (self.i += 1) {
                    if (s[self.i] == '\\' or s[self.i] == '\n') return self.fail(s[start..], "a quoted name cannot hold an escape or a line break", .{});
                }
                if (self.i >= s.len) return self.fail(s[start..], "this quoted name never ends", .{});
                const name = s[start..self.i];
                self.i += 1;
                return Token{ .kind = .ident, .lexeme = name };
            }

            // Identifier (including builtins like @import)
            if (ch == '@' or ch == '_' or std.ascii.isAlphabetic(ch)) {
                const start = self.i;
                self.i += 1;
                while (self.i < s.len) : (self.i += 1) {
                    const c = s[self.i];
                    if (c == '_' or std.ascii.isAlphanumeric(c)) continue;
                    break;
                }
                return Token{ .kind = .ident, .lexeme = s[start..self.i] };
            }

            // Number literal (only needed so function bodies can be lexed permissively)
            if (std.ascii.isDigit(ch)) {
                const start = self.i;
                self.i += 1;
                while (self.i < s.len) : (self.i += 1) {
                    const c = s[self.i];
                    if (std.ascii.isAlphanumeric(c) or c == '_' or c == '.') continue;
                    break;
                }
                return Token{ .kind = .ident, .lexeme = s[start..self.i] };
            }

            // Fallback: return a single-byte symbol token so we can skip over arbitrary Zig bodies.
            const start = self.i;
            self.i += 1;
            return Token{ .kind = .symbol, .lexeme = s[start..self.i] };
        }
    }
};

fn tokenIs(tok: Token, kind: TokenKind, lexeme: []const u8) bool {
    return tok.kind == kind and std.mem.eql(u8, tok.lexeme, lexeme);
}

fn makeArrayType(allocator: std.mem.Allocator, element: ast.TypeInfo) ErrorList!ast.TypeInfo {
    const element_ptr = try allocator.create(ast.TypeInfo);
    element_ptr.* = element;
    return .{ .base = .Array, .is_mutable = false, .array_type = element_ptr };
}

/// Build the Doxa type a `DoxaError_<path>!<payload>` signature lowers to:
/// `<payload> | <enum>`, with the enum member unresolved (its `written` path is
/// resolved in analysis through the declaring file's bindings, exactly as a
/// `DoxaEnum_<path>` spelling is). `!void` gives the payload `nothing`, so the
/// union is `nothing | <enum>`.
fn makeErrorUnionType(allocator: std.mem.Allocator, enum_path: []const u8, payload: ast.TypeInfo) ErrorList!ast.TypeInfo {
    const members = try allocator.alloc(*ast.TypeInfo, 2);
    errdefer allocator.free(members);

    members[0] = try allocator.create(ast.TypeInfo);
    errdefer allocator.destroy(members[0]);
    members[0].* = payload;

    members[1] = try allocator.create(ast.TypeInfo);
    errdefer allocator.destroy(members[1]);
    members[1].* = .{ .base = .Enum, .is_mutable = false, .custom_type = .{ .written = enum_path } };

    const union_type = try allocator.create(ast.UnionType);
    union_type.* = .{ .types = members };
    return .{ .base = .Union, .union_type = union_type, .is_mutable = false };
}

/// Which side of an inline-Zig signature a type is being parsed for.
const TypeWhich = enum { param, ret };

/// Parse the remainder of a `[]const <element>` type. The opening `[` has
/// already been consumed by the caller (or by a recursive invocation for a
/// nested level). `string` stays the spelling for `[]const u8`; `byte[]` uses
/// the injected `DoxaByte` marker so the two are unambiguous; `tetra[]` is
/// `[]const bool`, and nesting is unbounded (`int[][]` is
/// `[]const []const i64`).
fn parseSliceAfterOpen(allocator: std.mem.Allocator, ts: *Tokenizer) ErrorList!ast.TypeInfo {
    const close = (try ts.next()) orelse return error.UnsupportedType;
    if (!tokenIs(close, .symbol, "]")) return error.UnsupportedType;
    const kw_const = (try ts.next()) orelse return error.UnsupportedType;
    if (!tokenIs(kw_const, .ident, "const")) return error.UnsupportedType;

    const elem = (try ts.next()) orelse return error.UnsupportedType;
    if (elem.kind == .ident) {
        if (std.mem.eql(u8, elem.lexeme, "u8")) return .{ .base = .String, .is_mutable = false };
        if (std.mem.eql(u8, elem.lexeme, "DoxaByte")) return makeArrayType(allocator, .{ .base = .Byte, .is_mutable = false });
        if (std.mem.eql(u8, elem.lexeme, "i64")) return makeArrayType(allocator, .{ .base = .Int, .is_mutable = false });
        if (std.mem.eql(u8, elem.lexeme, "f64")) return makeArrayType(allocator, .{ .base = .Float, .is_mutable = false });
        if (std.mem.eql(u8, elem.lexeme, "bool")) return makeArrayType(allocator, .{ .base = .Tetra, .is_mutable = false });
        // `[]const DoxaEnum_<name>` is a Doxa `enum[]`; the discriminant is i64.
        if (std.mem.startsWith(u8, elem.lexeme, "DoxaEnum_")) {
            return makeArrayType(allocator, .{ .base = .Enum, .is_mutable = false, .custom_type = .{ .written = elem.lexeme["DoxaEnum_".len..] } });
        }
    }
    if (elem.kind == .symbol and std.mem.eql(u8, elem.lexeme, "[")) {
        const inner = try parseSliceAfterOpen(allocator, ts);
        return makeArrayType(allocator, inner);
    }

    return error.UnsupportedType;
}

/// `error.UnsupportedType` when the type cannot cross, which `parseType`
/// reports.
fn parseAllowedType(allocator: std.mem.Allocator, ts: *Tokenizer, which: TypeWhich) ErrorList!ast.TypeInfo {
    const tok = (try ts.next()) orelse return error.UnsupportedType;

    if (tok.kind == .ident) {
        // `DoxaEnum_` and its like, naming nothing.
        for ([_][]const u8{ "DoxaEnum_", "DoxaStruct_", "DoxaError_" }) |marker| {
            if (std.mem.eql(u8, tok.lexeme, marker)) return error.UnsupportedType;
        }
        if (std.mem.eql(u8, tok.lexeme, "i64")) return .{ .base = .Int, .is_mutable = false };
        if (std.mem.eql(u8, tok.lexeme, "f64")) return .{ .base = .Float, .is_mutable = false };
        if (std.mem.eql(u8, tok.lexeme, "u8")) return .{ .base = .Byte, .is_mutable = false };
        if (std.mem.eql(u8, tok.lexeme, "bool")) return .{ .base = .Tetra, .is_mutable = false };
        if (std.mem.eql(u8, tok.lexeme, "void") and which == .ret) return .{ .base = .Nothing, .is_mutable = false };
        // A Doxa enum crosses as its `i64` discriminant. The spelling
        // `DoxaEnum_<name>` carries the enum identity; the wrapper injects a
        // matching `const DoxaEnum_<name> = i64;`. The type is `.Enum` (not
        // `.Custom`) so the wrapper can tell it apart from a struct spelling,
        // which would otherwise be lowered as an `i64` discriminant.
        if (std.mem.startsWith(u8, tok.lexeme, "DoxaEnum_")) {
            return .{ .base = .Enum, .is_mutable = false, .custom_type = .{ .written = tok.lexeme["DoxaEnum_".len..] } };
        }
        // `DoxaStruct_<path>` names a Doxa struct, typed as Doxa types a
        // declared struct (`.Custom`, resolved in analysis through the
        // declaring file's bindings). It parses in either position so analysis
        // can say why a parameter is refused (`plan/inline-zig-structs.md`).
        if (std.mem.startsWith(u8, tok.lexeme, "DoxaStruct_")) {
            return .{ .base = .Custom, .is_mutable = false, .custom_type = .{ .written = tok.lexeme["DoxaStruct_".len..] } };
        }
        // `DoxaError_<path>!<payload>` is a fallible return: the function yields
        // either the payload or a variant of the named Doxa enum. It lowers to
        // `<payload> | <enum>`, so a call site is typed exactly as if Doxa had
        // written that union, and the generated wrapper synthesizes a Zig error
        // set named after the enum so the body returns `error.<Variant>`. Only a
        // return may be fallible.
        if (std.mem.startsWith(u8, tok.lexeme, "DoxaError_")) {
            if (which != .ret) return error.UnsupportedType;
            const bang = (try ts.next()) orelse return error.UnsupportedType;
            if (!tokenIs(bang, .symbol, "!")) return error.UnsupportedType;
            const payload = try parseAllowedType(allocator, ts, .ret);
            if (payload.base == .Union) return error.UnsupportedType;
            return try makeErrorUnionType(allocator, tok.lexeme["DoxaError_".len..], payload);
        }
    }

    // Slice types: `string` (`[]const u8`), `byte[]` (`[]const DoxaByte`),
    // `int[]`/`float[]`/`tetra[]`/`string[]`, and nested forms like `int[][]`.
    if (tok.kind == .symbol and std.mem.eql(u8, tok.lexeme, "[")) {
        return parseSliceAfterOpen(allocator, ts);
    }

    return error.UnsupportedType;
}

/// A signature's type, or a report of why the one written cannot cross. No
/// token is peeked: the type follows a `:` or the `)` of the parameters.
fn parseType(allocator: std.mem.Allocator, ts: *Tokenizer, which: TypeWhich) ErrorList!ast.TypeInfo {
    const start = ts.save();
    return parseAllowedType(allocator, ts, which) catch |err| switch (err) {
        error.UnsupportedType => {
            ts.restore(start);
            return refuseType(ts, which);
        },
        else => return err,
    };
}

fn refuseType(ts: *Tokenizer, which: TypeWhich) ErrorList {
    const from = ts.i;
    var end = ts.i;
    var depth: usize = 0;
    var first: ?Token = null;
    var after_error = false;
    while (try ts.next()) |tok| {
        if (tok.kind == .symbol and tok.lexeme.len == 1) switch (tok.lexeme[0]) {
            // An error set's or a struct's braces are part of a result's
            // type; any other `{` opens the body.
            '{' => if (depth == 0 and which == .ret and !after_error) break else {
                depth += 1;
            },
            '(', '[' => depth += 1,
            ')', ']', '}' => if (depth == 0) break else {
                depth -= 1;
            },
            ',', '=', ';' => if (depth == 0) break,
            else => {},
        };
        after_error = tokenIs(tok, .ident, "error") or tokenIs(tok, .ident, "struct");
        if (first == null) first = tok;
        end = ts.i;
    }
    const text = std.mem.trim(u8, ts.input[from..end], &std.ascii.whitespace);
    const side = if (which == .param) "parameter" else "return";
    if (text.len == 0) return ts.fail(text, "expected a {s} type", .{side});
    if (which == .ret) for ([_][]const u8{ "callconv", "align", "linksection", "addrspace" }) |modifier| {
        if (tokenIs(first.?, .ident, modifier)) return ts.fail(text, "an exported function cannot have `{s}`", .{modifier});
    };
    return ts.fail(text, "{s} type `{s}` cannot cross between Doxa and Zig{s}", .{ side, text, typeHint(text, which) });
}

/// What to write instead of a type that cannot cross, where that is known.
fn typeHint(text: []const u8, which: TypeWhich) []const u8 {
    if (std.mem.indexOfScalar(u8, text, '!') != null) {
        if (which == .param) return ": only a result can fail";
        return if (std.mem.startsWith(u8, text, "DoxaError_")) "" else ": name its errors with a Doxa enum, as `DoxaError_<enum>!T`";
    }
    if (text[0] == '[') return ": an array is `[]const T`, where T is `i64`, `f64`, `bool`, `DoxaByte`, `[]const u8`, a `DoxaEnum_<name>` or another such array";
    for ([_][]const u8{ "i8", "i16", "i32", "u16", "u32", "u64", "isize", "usize", "c_int", "c_uint", "c_long" }) |int| {
        if (std.mem.eql(u8, text, int)) return ": use `i64`";
    }
    for ([_][]const u8{ "f16", "f32", "f80", "f128" }) |float| {
        if (std.mem.eql(u8, text, float)) return ": use `f64`";
    }
    return "";
}

const identifier_chars = std.ascii.letters ++ "0123456789_";

fn isFnQualifier(tok: Token) bool {
    return tok.kind == .ident and (std.mem.eql(u8, tok.lexeme, "pub") or
        std.mem.eql(u8, tok.lexeme, "public") or
        std.mem.eql(u8, tok.lexeme, "export") or
        std.mem.eql(u8, tok.lexeme, "inline") or
        std.mem.eql(u8, tok.lexeme, "noinline") or
        std.mem.eql(u8, tok.lexeme, "extern"));
}

fn parseTopLevelImportConst(ts: *Tokenizer) ErrorList!void {
    // Grammar (strict):
    //   const IDENT = @import("...") ;
    //   const IDENT = @cImport( ... ) ;
    try ts.expect(.ident, "const");
    const name = try ts.expectName("a name");
    try ts.expect(.symbol, "=");

    const builtin = try ts.require("`@import`");
    if (tokenIs(builtin, .ident, "@cImport")) return parseCImportRest(ts);
    if (!tokenIs(builtin, .ident, "@import")) return refuseTopLevel(ts, name);
    try ts.expect(.symbol, "(");
    const path = try ts.require("a path string");
    if (path.kind != .string_lit or !std.mem.startsWith(u8, path.lexeme, "\"")) {
        return ts.fail(path.lexeme, "expected a path string, found `{s}`", .{path.lexeme});
    }
    try ts.expect(.symbol, ")");
    try ts.expect(.symbol, ";");
}

fn refuseTopLevel(ts: *Tokenizer, at: Token) ErrorList {
    return ts.fail(at.lexeme, "a `zig` block's top level holds only functions and `const X = @import(...)` or `@cImport(...)`; put other declarations in a function or an imported `.zig` file", .{});
}

/// The rest of `const IDENT = @cImport( ... );` after `@cImport`: a C import
/// (`docs/zig.md`), whose body Zig checks. Its parentheses and braces balance
/// in valid Zig, and a `)` or `}` inside a string literal is a single token.
fn parseCImportRest(ts: *Tokenizer) ErrorList!void {
    try ts.expect(.symbol, "(");
    var depth: usize = 1;
    while (depth > 0) {
        const t = try ts.require("`)`");
        if (t.kind != .symbol or t.lexeme.len != 1) continue;
        switch (t.lexeme[0]) {
            '(', '{' => depth += 1,
            ')', '}' => depth -= 1,
            else => {},
        }
    }
    try ts.expect(.symbol, ";");
}

fn parseTopLevelFnSig(allocator: std.mem.Allocator, ts: *Tokenizer) ErrorList!ast.ZigFnSig {
    // Grammar (restricted):
    //   (pub|export|inline|noinline|extern)* fn IDENT "(" (IDENT ":" AllowedType ("," IDENT ":" AllowedType)*)? ")" AllowedType "{"
    // Note: requires a body (`{ ... }`) per docs/inline.md.
    _ = try skipFnQualifiers(ts);
    const name = try ts.expectName("a function name");
    if (std.mem.indexOfNone(u8, name.lexeme, identifier_chars) != null) {
        return ts.fail(name.lexeme, "an exported function's name must be one Doxa can write: letters, digits and `_`", .{});
    }
    try ts.expect(.symbol, "(");

    var param_types = std.array_list.Managed(ast.TypeInfo).init(allocator);
    errdefer {
        for (param_types.items) |*pt| pt.deinit(allocator);
        param_types.deinit();
    }

    while (true) {
        const param_name = try ts.require("a parameter name or `)`");
        if (tokenIs(param_name, .symbol, ")")) break; // none, or a trailing comma
        if (param_name.kind != .ident) return ts.fail(param_name.lexeme, "expected a parameter name, found `{s}`", .{param_name.lexeme});
        for ([_][]const u8{ "comptime", "noalias" }) |modifier| {
            if (tokenIs(param_name, .ident, modifier)) {
                return ts.fail(param_name.lexeme, "an exported function cannot have a `{s}` parameter: Doxa passes its arguments at run time", .{modifier});
            }
        }
        try ts.expect(.symbol, ":");
        try param_types.append(try parseType(allocator, ts, .param));

        const after = try ts.require("`,` or `)`");
        if (tokenIs(after, .symbol, ",")) continue;
        if (tokenIs(after, .symbol, ")")) break;
        if (tokenIs(after, .symbol, "=")) return ts.fail(after.lexeme, "a Zig parameter cannot have a default value: a Doxa call passes every argument", .{});
        return ts.fail(after.lexeme, "expected `,` or `)`, found `{s}`", .{after.lexeme});
    }

    var ret_ti = try parseType(allocator, ts, .ret);
    errdefer ret_ti.deinit(allocator);

    const body = try ts.require("the function's body");
    if (tokenIs(body, .symbol, ";")) return ts.fail(body.lexeme, "an exported function needs a body", .{});
    if (!tokenIs(body, .symbol, "{")) return ts.fail(body.lexeme, "expected the function's body, found `{s}`", .{body.lexeme});

    return ast.ZigFnSig{
        .name = try allocator.dupe(u8, name.lexeme),
        .name_at = @intFromPtr(name.lexeme.ptr) - @intFromPtr(ts.input.ptr),
        .param_types = try param_types.toOwnedSlice(),
        .return_type = ret_ti,
    };
}

/// Past a function's qualifiers and its `fn`. True when one is `extern`.
fn skipFnQualifiers(ts: *Tokenizer) ErrorList!bool {
    var is_extern = false;
    while (true) {
        const t = try ts.require("`fn`");
        if (tokenIs(t, .ident, "fn")) return is_extern;
        if (!isFnQualifier(t)) return refuseTopLevel(ts, t);
        if (tokenIs(t, .ident, "extern")) is_extern = true;
    }
}

/// Past a helper function's header, through the `{` that opens its body.
/// False when it has none: an `extern fn` declaration, which its `;` ends.
fn skipTopLevelFnHeader(ts: *Tokenizer) ErrorList!bool {
    const is_extern = try skipFnQualifiers(ts);
    _ = try ts.expectName("a function name");
    try ts.expect(.symbol, "(");

    // skip parameter list
    var parens: usize = 1;
    while (parens > 0) {
        const t = try ts.require("`)`");
        if (t.kind == .symbol) {
            if (std.mem.eql(u8, t.lexeme, "(")) parens += 1;
            if (std.mem.eql(u8, t.lexeme, ")")) parens -= 1;
        }
    }

    // Consume return-type tokens up to the function body's `{`. An error-set
    // return type (`error{A,B}!T`) carries its own braces, which must not be
    // mistaken for the body opening, or the header skip desyncs and the block
    // fails validation with `InlineZigNotValid`.
    var prev_is_error = false;
    while (true) {
        const t = try ts.require("the function's body");
        if (tokenIs(t, .symbol, ";")) {
            if (is_extern) return false;
            return ts.fail(t.lexeme, "only an `extern fn` can have no body", .{});
        }
        if (tokenIs(t, .symbol, "{")) {
            if (prev_is_error) {
                var inner: usize = 1;
                while (inner > 0) {
                    const it = try ts.require("`}`");
                    if (tokenIs(it, .symbol, "{")) inner += 1;
                    if (tokenIs(it, .symbol, "}")) inner -= 1;
                }
                prev_is_error = false;
                continue;
            }
            return true;
        }
        prev_is_error = tokenIs(t, .ident, "error");
    }
}

const TopLevelKind = enum { other, fn_exported, fn_plain };

// Classify the upcoming top-level declaration without consuming input.
fn classifyTopLevel(ts: *Tokenizer) ErrorList!TopLevelKind {
    const snap = ts.save();
    defer ts.restore(snap);
    var exported = false;
    while (try ts.peek()) |t| {
        if (isFnQualifier(t)) {
            if (std.mem.eql(u8, t.lexeme, "pub") or std.mem.eql(u8, t.lexeme, "public") or std.mem.eql(u8, t.lexeme, "export")) {
                exported = true;
            }
            _ = try ts.next();
            continue;
        }
        if (tokenIs(t, .ident, "fn")) return if (exported) .fn_exported else .fn_plain;
        return .other;
    }
    return .other;
}

// Skip a single top-level declaration of any form: a brace-bodied block
// (`fn ... {}`, `comptime {}`, `pub const S = struct {}`, ...) or a
// `;`-terminated declaration (`const x = ...;`, `extern fn f(...) T;`).
// Braces always balance in valid Zig, so terminating at a depth-0 close or a
// depth-0 `;` never desyncs; any leftover tokens are absorbed by the next call.
fn skipDeclLenient(ts: *Tokenizer) ErrorList!void {
    var brace: usize = 0;
    var saw_brace = false;
    var prev_is_error = false;
    while (try ts.next()) |t| {
        if (t.kind == .symbol and t.lexeme.len == 1) {
            switch (t.lexeme[0]) {
                '{' => {
                    // An `error{A,B}` set in a return type is a brace group that is
                    // not the declaration's body; skip it rather than treating its
                    // close as the end of the declaration.
                    if (prev_is_error) {
                        var inner: usize = 1;
                        while (inner > 0) {
                            const it = try ts.require("`}`");
                            if (it.kind == .symbol and std.mem.eql(u8, it.lexeme, "{")) inner += 1;
                            if (it.kind == .symbol and std.mem.eql(u8, it.lexeme, "}")) inner -= 1;
                        }
                        prev_is_error = false;
                        continue;
                    }
                    brace += 1;
                    saw_brace = true;
                },
                '}' => {
                    if (brace > 0) brace -= 1;
                    if (brace == 0 and saw_brace) return;
                },
                ';' => {
                    if (brace == 0) return;
                },
                else => {},
            }
        }
        prev_is_error = t.kind == .ident and std.mem.eql(u8, t.lexeme, "error");
    }
}

fn validateAndExtract(allocator: std.mem.Allocator, input: []const u8, lenient: bool, problem: ?*?Problem) ErrorList![]ast.ZigFnSig {
    var ts = Tokenizer.init(allocator, input, problem);
    if (std.mem.trim(u8, input, &std.ascii.whitespace).len == 0) return ts.fail(input, "a `zig` block cannot be empty", .{});

    // Strict (inline blocks, docs/zig.md):
    // - Top-level: only `const X = @import("...");` and `fn ... { ... }` (plus comments/blank lines).
    // - Function param/return types must be from the allowed scalar set.
    //
    // Lenient (file imports): tolerate any valid Zig top-level (`@cImport`, helper
    // consts/structs, non-Doxa functions); extract only the exported functions whose
    // signatures are Doxa-compatible, and skip everything else. `zig build-lib`
    // validates the remainder of the file.
    var depth: usize = 0;

    var out = std.array_list.Managed(ast.ZigFnSig).init(allocator);
    errdefer {
        for (out.items) |*sig| {
            allocator.free(sig.name);
            for (sig.param_types) |*pt| pt.deinit(allocator);
            sig.return_type.deinit(allocator);
            allocator.free(sig.param_types);
        }
        out.deinit();
    }

    while (try ts.peek()) |tok| {
        if (tok.kind == .symbol and std.mem.eql(u8, tok.lexeme, "{")) {
            depth += 1;
            _ = try ts.next();
            continue;
        }
        if (tok.kind == .symbol and std.mem.eql(u8, tok.lexeme, "}")) {
            if (depth == 0) {
                if (lenient) {
                    _ = try ts.next();
                    continue;
                }
                return ts.fail(tok.lexeme, "this `}}` closes nothing", .{});
            }
            depth -= 1;
            _ = try ts.next();
            continue;
        }

        if (depth != 0) {
            _ = try ts.next();
            continue;
        }

        // depth == 0
        if (lenient) {
            switch (try classifyTopLevel(&ts)) {
                .fn_exported => {
                    const snap = ts.save();
                    if (parseTopLevelFnSig(allocator, &ts)) |sig| {
                        try out.append(sig);
                        depth = 1; // opening `{` of the body was consumed
                    } else |_| {
                        // Signature isn't Doxa-compatible: skip the whole function.
                        ts.restore(snap);
                        try skipDeclLenient(&ts);
                    }
                },
                .fn_plain, .other => try skipDeclLenient(&ts),
            }
            continue;
        }

        // strict: enforce the restricted top-level set.
        if (tokenIs(tok, .ident, "const")) {
            try parseTopLevelImportConst(&ts);
            continue;
        }

        if (tokenIs(tok, .ident, "fn") or isFnQualifier(tok)) {
            if (std.mem.eql(u8, tok.lexeme, "pub") or std.mem.eql(u8, tok.lexeme, "public") or std.mem.eql(u8, tok.lexeme, "export")) {
                const sig = try parseTopLevelFnSig(allocator, &ts);
                try out.append(sig);
            } else {
                if (!try skipTopLevelFnHeader(&ts)) continue;
            }
            depth = 1;
            continue;
        }

        return refuseTopLevel(&ts, tok);
    }

    if (depth != 0 and !lenient) return ts.fail(input[input.len..], "expected `}}`, but the block ends here", .{});

    return try out.toOwnedSlice();
}

/// The offset in `source`, a block's, of the name its top-level function `name`
/// is declared with. Null when the block declares no such function.
pub fn functionOffset(allocator: std.mem.Allocator, source: []const u8, name: []const u8) ErrorList!?usize {
    var ts = Tokenizer.init(allocator, source, null);
    var depth: usize = 0;
    while (try ts.next()) |tok| {
        if (tokenIs(tok, .symbol, "{")) depth += 1;
        if (tokenIs(tok, .symbol, "}")) depth -|= 1;
        if (depth != 0 or !tokenIs(tok, .ident, "fn")) continue;
        const declared = (try ts.next()) orelse return null;
        if (tokenIs(declared, .ident, name)) return @intFromPtr(declared.lexeme.ptr) - @intFromPtr(source.ptr);
    }
    return null;
}

/// Every `DoxaEnum_<path>` identifier `source` spells, plain or quoted, once
/// each, in order of first appearance. The wrapper declares each as `i64`.
pub fn doxaEnumSpellings(allocator: std.mem.Allocator, source: []const u8) ErrorList![]const []const u8 {
    return spellingsWithPrefix(allocator, source, "DoxaEnum_");
}

/// The `.zig` and `.zon` files `source` imports (`@import("engine.zig")`), each
/// spelling once, in order of first appearance, as written: relative to the
/// importing file. `@import("std")` and other module names are not files. A
/// path with an escape in it is kept as written.
pub fn fileImports(allocator: std.mem.Allocator, source: []const u8) ErrorList![]const []const u8 {
    var spellings = std.array_list.Managed([]const u8).init(allocator);
    errdefer spellings.deinit();
    var ts = Tokenizer.init(allocator, source, null);
    while (try ts.next()) |tok| {
        if (!tokenIs(tok, .ident, "@import")) continue;
        const open = (try ts.next()) orelse break;
        if (!tokenIs(open, .symbol, "(")) continue;
        const path = (try ts.next()) orelse break;
        if (path.kind != .string_lit or path.lexeme.len < 2 or path.lexeme[0] != '"') continue;
        const spelling = path.lexeme[1 .. path.lexeme.len - 1];
        if (!std.mem.endsWith(u8, spelling, ".zig") and !std.mem.endsWith(u8, spelling, ".zon")) continue;
        for (spellings.items) |seen| {
            if (std.mem.eql(u8, seen, spelling)) break;
        } else try spellings.append(spelling);
    }
    return spellings.toOwnedSlice();
}

/// The qualifiers of `source` its wrapper is built without, in order: a
/// `public` before a declaration, which is Doxa's word and not Zig's, and an
/// `export` before `fn`, as the wrapper exports the function by its link name.
/// Each is a slice of `source`. The same word in a string, a comment or a name
/// is left alone.
pub fn strippedQualifiers(allocator: std.mem.Allocator, source: []const u8) ErrorList![]const []const u8 {
    var qualifiers = std.array_list.Managed([]const u8).init(allocator);
    errdefer qualifiers.deinit();
    var ts = Tokenizer.init(allocator, source, null);
    while (try ts.next()) |tok| {
        const is_public = tokenIs(tok, .ident, "public");
        if (!is_public and !tokenIs(tok, .ident, "export")) continue;
        // `@"public"` is a name.
        const start = @intFromPtr(tok.lexeme.ptr) - @intFromPtr(source.ptr);
        if (start > 0 and source[start - 1] == '"') continue;
        const after = (try ts.peek()) orelse break;
        if (tokenIs(after, .ident, "fn") or (is_public and opensDeclaration(after))) try qualifiers.append(tok.lexeme);
    }
    return qualifiers.toOwnedSlice();
}

/// Whether `tok` may follow `pub` in Zig. None of these can follow a value, so
/// a `public` before one is not a variable of that name.
fn opensDeclaration(tok: Token) bool {
    if (tok.kind != .ident) return false;
    for ([_][]const u8{ "fn", "const", "var", "threadlocal", "extern", "export", "inline", "noinline" }) |word| {
        if (std.mem.eql(u8, tok.lexeme, word)) return true;
    }
    return false;
}

fn spellingsWithPrefix(allocator: std.mem.Allocator, source: []const u8, prefix: []const u8) ErrorList![]const []const u8 {
    var spellings = std.array_list.Managed([]const u8).init(allocator);
    errdefer spellings.deinit();
    var ts = Tokenizer.init(allocator, source, null);
    while (try ts.next()) |tok| {
        if (tok.kind != .ident or !std.mem.startsWith(u8, tok.lexeme, prefix)) continue;
        for (spellings.items) |seen| {
            if (std.mem.eql(u8, seen, tok.lexeme)) break;
        } else try spellings.append(tok.lexeme);
    }
    return spellings.toOwnedSlice();
}

/// The signatures `input` exports. On `error.InlineZigNotValid`, `problem`
/// says why and where, when given.
pub fn sanitizeAndExtract(allocator: std.mem.Allocator, input: []const u8, lenient: bool, problem: ?*?Problem) ErrorList![]ast.ZigFnSig {
    return try validateAndExtract(allocator, input, lenient, problem);
}
