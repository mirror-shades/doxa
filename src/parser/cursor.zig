//! Token navigation, source spans and progress checks.

const std = @import("std");
const token = @import("../types/token.zig");
const ast = @import("../ast/ast.zig");
const errors = @import("../utils/errors.zig");
const ErrorList = errors.ErrorList;
const ErrorCode = errors.ErrorCode;
const Parser = @import("parser.zig").Parser;

pub fn peek(self: *Parser) token.Token {
    var i = self.current;
    while (i < self.tokens.len and self.tokens[i].type == .SEMICOLON) {
        i += 1;
    }
    if (i >= self.tokens.len) {
        return self.tokens[self.tokens.len - 1];
    }
    return self.tokens[i];
}

pub fn peekAhead(self: *Parser, offset: usize) token.Token {
    var i: usize = self.current;
    var remaining = offset;
    while (i < self.tokens.len and self.tokens[i].type == .SEMICOLON) {
        i += 1;
    }
    while (remaining > 0 and i < self.tokens.len) {
        i += 1;
        if (i >= self.tokens.len) break;
        if (self.tokens[i].type == .SEMICOLON) continue;
        remaining -= 1;
    }
    if (i >= self.tokens.len) {
        return self.tokens[self.tokens.len - 1];
    }
    while (i < self.tokens.len and self.tokens[i].type == .SEMICOLON) {
        i += 1;
    }
    if (i >= self.tokens.len) {
        return self.tokens[self.tokens.len - 1];
    }
    return self.tokens[i];
}

pub fn advance(self: *Parser) void {
    if (self.current < self.tokens.len - 1) {
        self.current += 1;
        while (self.current < self.tokens.len - 1 and self.tokens[self.current].type == .SEMICOLON) {
            self.current += 1;
        }
    }
}

pub fn previous(self: *Parser) token.Token {
    if (self.current == 0) {
        return self.tokens[0];
    }
    return self.tokens[self.current - 1];
}

/// The span of a node that began at `start` and ends at the last token
/// consumed, the separators after it aside.
pub fn spanFrom(self: *Parser, start: token.Token) ast.SourceSpan {
    var i = self.current;
    while (i > 0) : (i -= 1) {
        switch (self.tokens[i - 1].type) {
            .NEWLINE, .SEMICOLON => {},
            else => break,
        }
    }
    const last = if (i == 0) start else self.tokens[i - 1];
    return .merge(.fromToken(start), .fromToken(last));
}

/// The statement-ending tokens: a newline (consumed with any that follow),
/// a closing brace, or the end of input.
pub const statement_end = [_]token.TokenType{ .NEWLINE, .RIGHT_BRACE, .EOF };

/// After the one expression `what` holds: the next token must be one of
/// `ends`, or the parse stopped short of its terminator and what follows
/// would be silently dropped or misread. Reports E2023 at the first extra
/// token. A newline in `ends` is consumed, with any newlines after it.
/// A statement nested at the end of the expression (`as T else continue`)
/// already ended the line, which ends this too.
pub fn expectEnd(self: *Parser, comptime what: []const u8, ends: []const token.TokenType) ErrorList!void {
    const next = self.peek();
    for (ends) |end| {
        if (next.type != end) continue;
        if (end == .NEWLINE) {
            while (self.peek().type == .NEWLINE) self.advance();
        }
        return;
    }
    const line_ended = self.current > 0 and self.previous().type == .NEWLINE;
    if (line_ended and std.mem.indexOfScalar(token.TokenType, ends, .NEWLINE) != null) return;
    self.reporter.reportCompileError(self.locationOf(next), ErrorCode.EXPECTED_NEWLINE, "Expected the end of " ++ what ++ ", found '{s}'", .{next.lexeme});
    return error.ExpectedNewline;
}

/// Every statement loop's backstop: one pass, begun at token `start`, must
/// consume a token. A pass that ends where it began would repeat forever,
/// appending what it parsed each time, so it is reported (E8003) at the
/// token that stalled it. The end of input is not a stall.
pub fn expectProgress(self: *Parser, start: usize) ErrorList!void {
    if (self.current != start or self.peek().type == .EOF) return;
    self.reporter.reportCompileError(self.locationOf(self.peek()), ErrorCode.PARSER_DID_NOT_ADVANCE, "Parser did not advance at '{s}'", .{self.peek().lexeme});
    return error.ParserDidNotAdvance;
}
