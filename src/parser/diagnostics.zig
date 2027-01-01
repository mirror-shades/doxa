//! Located syntax errors and diagnostics for reserved names.

const std = @import("std");
const token = @import("../types/token.zig");
const reporting = @import("../utils/reporting.zig");
const Location = reporting.Location;
const errors = @import("../utils/errors.zig");
const ErrorList = errors.ErrorList;
const ErrorCode = errors.ErrorCode;
const Parser = @import("parser.zig").Parser;

fn parserErrorHint(err: anyerror) []const u8 {
    return switch (err) {
        error.ExpectedComma => "expected a ',' between arguments or list elements",
        error.ExpectedCommaOrBrace => "expected ',' or '}'",
        error.ExpectedCommaOrParen => "expected ',' or ')'",
        error.ExpectedCommaOrBracket => "expected ',' or ']'",
        error.ExpectedCommaOrClosingBracket => "expected ',' or a closing bracket",
        error.ExpectedCommaOrClosingParenthesis => "expected ',' or a closing parenthesis",
        error.ExpectedRightParen, error.ExpectedClosingParen, error.ExpectedClosingParenthesis => "expected a closing parenthesis ')'",
        error.ExpectedLeftParen => "expected an opening parenthesis '('",
        error.ExpectedRightBrace => "expected a closing brace '}'",
        error.ExpectedLeftBrace => "expected an opening brace '{'",
        error.ExpectedRightBracket => "expected a closing bracket ']'",
        error.ExpectedLeftBracket => "expected an opening bracket '['",
        error.ExpectedExpression => "expected an expression",
        error.ExpectedIdentifier => "expected an identifier",
        error.ExpectedType => "expected a type",
        error.ExpectedThen => "expected 'then' after the condition",
        error.ExpectedElse => "expected 'else'",
        error.ExpectedColon => "expected ':'",
        error.ExpectedAssignmentOperator => "expected an assignment operator",
        error.ExpectedReturnsKeyword => "expected 'returns'",
        error.ExpectedLeftBraceOrReturnsKeyword => "expected '{' or 'returns'",
        error.ExpectedFunctionName => "expected a function name",
        error.ExpectedFunctionParams => "expected function parameters",
        error.ExpectedFunctionBody => "expected a function body",
        error.ExpectedFunctionReturnType => "expected a function return type",
        error.ExpectedString, error.ExpectedStringLiteral => "expected a string literal",
        error.ExpectedInKeyword => "expected 'in'",
        error.ExpectedWhereKeyword => "expected 'where'",
        error.FieldDeclaredWithVarOrConst => "a struct field is declared without 'var' or 'const'",
        error.ExpectedPattern => "expected a pattern",
        error.ExpectedEnumVariant => "expected an enum variant",
        error.ExpectedModuleName => "expected a module name",
        error.ExpectedImportName => "expected an import name",
        error.UnexpectedToken => "unexpected token",
        error.ParserDidNotAdvance => "parser could not make progress",
        error.InternalParserError => "internal parser error",
        else => "",
    };
}

/// An error with no hint, in words: `ExpectedRightOperand` reads "expected
/// right operand". Never the name itself, which is the compiler's own.
fn spellError(buf: []u8, err: anyerror) []const u8 {
    const name = @errorName(err);
    var len: usize = 0;
    for (name, 0..) |byte, i| {
        if (len + 2 > buf.len) break;
        if (std.ascii.isUpper(byte) and i > 0) {
            buf[len] = ' ';
            len += 1;
        }
        buf[len] = std.ascii.toLower(byte);
        len += 1;
    }
    return buf[0..len];
}

/// What the parser stopped on, as it was written.
fn describeToken(buf: []u8, tok: token.Token) []const u8 {
    switch (tok.type) {
        .NEWLINE => return "the end of the line",
        .EOF => return "the end of the file",
        else => {},
    }
    if (tok.lexeme.len == 0 or tok.lexeme.len + 2 > buf.len or !isPrintableAscii(tok.lexeme)) return "this token";
    return std.fmt.bufPrint(buf, "'{s}'", .{tok.lexeme}) catch unreachable;
}

/// Whether `text` is spelled as a word (a keyword or an identifier).
fn isWord(text: []const u8) bool {
    if (text.len == 0 or !(std.ascii.isAlphabetic(text[0]) or text[0] == '_')) return false;
    for (text) |byte| {
        if (!(std.ascii.isAlphanumeric(byte) or byte == '_')) return false;
    }
    return true;
}

fn isPrintableAscii(text: []const u8) bool {
    for (text) |byte| {
        if (byte < 0x20 or byte > 0x7e) return false;
    }
    return true;
}

/// The location of `tok`, for a diagnostic at it.
pub fn locationOf(self: *const Parser, tok: token.Token) Location {
    return .{
        .file = if (tok.file.len > 0) tok.file else self.current_file,
        .file_uri = if (tok.file_uri.len > 0) tok.file_uri else self.current_file_uri,
        .range = .{
            .start_line = tok.line,
            .start_col = tok.column,
            .end_line = tok.line,
            .end_col = tok.column + tok.lexeme.len,
        },
    };
}

/// Whether a token may name a declaration: only an identifier. The
/// expression parser reads only an identifier as a name, so whatever may
/// be declared may be referred to.
pub fn isBindableName(token_type: token.TokenType) bool {
    return token_type == .IDENTIFIER;
}

/// The name a declaration binds, consumed. `what` names the declaration
/// (`"a parameter"`). A keyword is refused by name (E2032), the same way
/// at every declaration site.
pub fn bindableName(self: *Parser, comptime what: []const u8) ErrorList!token.Token {
    const name = self.peek();
    if (isBindableName(name.type)) {
        self.advance();
        return name;
    }
    if (isWord(name.lexeme)) {
        self.reporter.reportCompileError(self.locationOf(name), ErrorCode.KEYWORD_AS_NAME, "'{s}' is a keyword, so it cannot name " ++ what, .{name.lexeme});
    }
    return error.ExpectedIdentifier;
}

/// `pub` is an ordinary name, so one written as a modifier would fail at
/// the token after it. A word following it on its line can only mean that.
pub fn rejectPubModifier(self: *Parser) ErrorList!void {
    const name = self.peek();
    if (name.type != .IDENTIFIER or !std.mem.eql(u8, name.lexeme, "pub")) return;
    if (self.current + 1 >= self.tokens.len) return;
    switch (self.tokens[self.current + 1].type) {
        .IDENTIFIER, .FUNCTION, .METHOD, .CONST, .VAR, .STRUCT_KEYWORD, .ENUM_KEYWORD, .GROUP_KEYWORD, .ENTRY, .IMPORT, .MODULE => {},
        else => return,
    }
    self.reporter.reportCompileError(self.locationOf(name), ErrorCode.SYNTAX_ERROR, "'pub' is not a modifier; write 'public'", .{});
    return error.UnexpectedToken;
}

/// Report a parser-phase failure at the token the parser stopped on.
/// `execute` returns errors without emitting a diagnostic — the caller owns
/// presentation — so every caller must route through here: the root file in
/// `driver/pipeline.zig` and each lazily parsed imported module in
/// `module/loader.zig`.
/// Otherwise a parse failure in an imported module surfaces as an unlocated
/// internal compiler error instead of a syntax error at the offending line.
pub fn reportParseError(self: *Parser, err: anyerror) void {
    const tok = self.peek();

    const loc = self.locationOf(tok);

    if (tok.type == .RESERVED) {
        self.reporter.reportCompileError(loc, ErrorCode.SYNTAX_ERROR, "'{s}' is reserved for a later version of Doxa and has no meaning yet", .{tok.lexeme});
        return;
    }

    var found_buf: [80]u8 = undefined;
    var hint_buf: [80]u8 = undefined;
    const hint = parserErrorHint(err);
    self.reporter.reportCompileError(
        loc,
        ErrorCode.SYNTAX_ERROR,
        "{s}; found {s}",
        .{ if (hint.len > 0) hint else spellError(&hint_buf, err), describeToken(&found_buf, tok) },
    );
}
