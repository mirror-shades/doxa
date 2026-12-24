//! Match expressions, arm bodies and patterns.

const std = @import("std");
const token = @import("../types/token.zig");
const Precedence = @import("precedence.zig").Precedence;
const precedence = @import("precedence.zig");
const ast = @import("../ast/ast.zig");
const errors = @import("../utils/errors.zig");
const ErrorList = errors.ErrorList;
const ErrorCode = errors.ErrorCode;
const Parser = @import("parser.zig").Parser;

pub fn parseMatchExpr(self: *Parser, _: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    self.advance();

    // The subject is any expression with its full postfix chain
    // (`x`, `x[i]`, `x.field`, `x[i][j].field`). `{` has no infix rule, so
    // precedence parsing stops exactly at the match body.
    const value = try precedence.parsePrecedence(self, Precedence.NONE) orelse return error.ExpectedExpression;

    if (self.peek().type != .LEFT_BRACE) {
        return error.ExpectedLeftBrace;
    }
    self.advance();

    var cases = std.array_list.Managed(ast.MatchCase).init(self.allocator);
    errdefer cases.deinit();

    var has_else_case = false;

    while (self.peek().type != .RIGHT_BRACE) {
        while (self.peek().type == .NEWLINE) self.advance();
        while (self.peek().type == .COMMA) self.advance();
        if (self.peek().type == .RIGHT_BRACE) break;
        if (self.peek().type == .ELSE) {
            self.advance();
            const else_token = self.previous();

            const body = try matchArmBody(self);

            try cases.append(.{
                .patterns = try self.allocator.dupe(token.Token, &[_]token.Token{else_token}),
                .body = body,
            });

            has_else_case = true;

            if (self.peek().type == .COMMA) {
                self.advance();
            }
            continue;
        }

        if (self.peek().type == .COMMA) {
            self.advance();
        }

        var patterns = std.array_list.Managed(token.Token).init(self.allocator);
        errdefer patterns.deinit();

        var path_patterns = std.array_list.Managed(ast.MatchCase.PathPattern).init(self.allocator);
        errdefer path_patterns.deinit();

        // Parse the first pattern
        const first_pattern = try parseMatchPattern(self) orelse return error.ExpectedPattern;
        try patterns.append(first_pattern);
        if (self.current_path_pattern_tokens) |path_tokens| {
            try path_patterns.append(.{
                .tokens = path_tokens,
                .is_wildcard = self.current_path_pattern_is_wildcard,
                .field_names = self.current_path_pattern_field_names orelse &[_]token.Token{},
                .pattern = 0,
            });
            self.current_path_pattern_tokens = null;
            self.current_path_pattern_is_wildcard = false;
            self.current_path_pattern_field_names = null;
        }

        // Parse additional patterns separated by commas
        while (self.peek().type == .COMMA) {
            self.advance();
            const next_pattern = try parseMatchPattern(self) orelse return error.ExpectedPattern;
            try patterns.append(next_pattern);
            if (self.current_path_pattern_tokens) |path_tokens| {
                try path_patterns.append(.{
                    .tokens = path_tokens,
                    .is_wildcard = self.current_path_pattern_is_wildcard,
                    .field_names = self.current_path_pattern_field_names orelse &[_]token.Token{},
                    .pattern = @intCast(patterns.items.len - 1),
                });
                self.current_path_pattern_tokens = null;
                self.current_path_pattern_is_wildcard = false;
                self.current_path_pattern_field_names = null;
            }
        }

        if (self.peek().type != .THEN) {
            return error.ExpectedThen;
        }
        self.advance();

        const body = try matchArmBody(self);

        try cases.append(.{
            .patterns = try patterns.toOwnedSlice(),
            .path_patterns = try path_patterns.toOwnedSlice(),
            .body = body,
        });
    }
    self.advance();

    if (!has_else_case) {
        if (cases.items.len == 0) {
            return error.EmptyMatch;
        }
    }

    const match_expr = try self.allocator.create(ast.Expr);
    match_expr.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(self.previous()),
        },
        .data = .{
            .Match = .{
                .value = value,
                .cases = try cases.toOwnedSlice(),
            },
        },
    };
    return match_expr;
}

/// Parses one `match` arm body and consumes whatever separates it from the next
/// arm. A braced body may be followed by a comma or by whatever comes next; an
/// expression or a bare control statement ends at a comma, a newline, or the
/// closing brace (a `...` line never ends it: the lexer folds it into this one).
fn matchArmBody(self: *Parser) ErrorList!*ast.Expr {
    var form: Parser.BranchForm = undefined;
    const body = (try self.branchBody(
        .{ .allow_implicit_value = true, .lowest_precedence = false },
        &form,
    )) orelse return error.ExpectedExpression;

    switch (form) {
        .block => if (self.peek().type == .COMMA) self.advance(),
        .expression, .diverging => switch (self.peek().type) {
            .COMMA, .NEWLINE => self.advance(),
            .RIGHT_BRACE => {},
            else => return error.ExpectedCommaOrBrace,
        },
    }

    return body;
}

fn parseMatchPattern(self: *Parser) ErrorList!?token.Token {
    while (self.peek().type == .NEWLINE or self.peek().type == .COMMA) self.advance();
    const current = self.peek();

    switch (current.type) {
        .FIELD_ACCESS => {
            const fa = self.peek();
            self.advance();
            return fa;
        },
        .DOT => {
            self.advance();
            if (self.peek().type != .IDENTIFIER) {
                return error.ExpectedIdentifier;
            }
            const variant = self.peek();
            self.advance();
            return variant;
        },
        .INT => {
            const int_token = self.peek();
            self.advance();
            return int_token;
        },
        .STRING, .FLOAT, .BYTE, .TETRA, .LOGIC => {
            const lit_token = self.peek();
            // A pattern is a constant: a string pattern holds no placeholder.
            if (lit_token.literal == .template) {
                self.reporter.reportCompileError(self.locationOf(lit_token), ErrorCode.INVALID_PLACEHOLDER_EXPRESSION, "a match pattern is a constant string, so it cannot hold a placeholder; write \\{{ for a literal brace", .{});
                return error.InvalidExpression;
            }
            self.advance();
            return lit_token;
        },
        .INT_TYPE, .FLOAT_TYPE, .STRING_TYPE, .BYTE_TYPE, .TETRA_TYPE, .NOTHING_TYPE, .NOTHING => {
            const type_token = self.peek();
            self.advance();
            return try parseArraySuffixForMatchPattern(self, type_token);
        },
        .IDENTIFIER => {
            if (std.mem.eql(u8, current.lexeme, "else")) {
                self.advance();
                return current;
            }
            // Collect the full dotted path: Error.IOError.NotFound -> [Error, IOError, NotFound]
            var is_path = false;
            if (self.peekAhead(1).type == .DOT) {
                var path_tokens = std.ArrayListUnmanaged(token.Token).empty;
                errdefer path_tokens.deinit(self.allocator);
                try path_tokens.append(self.allocator, current);
                self.advance();

                while (self.peek().type == .DOT) {
                    self.advance(); // consume '.'
                    if (self.peek().type == .ASTERISK) {
                        // Domain wildcard: Error.IOError.*
                        try path_tokens.append(self.allocator, self.peek());
                        self.advance();
                        if (path_tokens.items.len > 1) {
                            self.current_path_pattern_tokens = try path_tokens.toOwnedSlice(self.allocator);
                            self.current_path_pattern_is_wildcard = true;
                        }
                        path_tokens.deinit(self.allocator);
                        if (self.current_path_pattern_tokens) |tp| {
                            return tp[tp.len - 1];
                        }
                        return self.previous();
                    }
                    if (self.peek().type != .IDENTIFIER) {
                        return error.ExpectedIdentifier;
                    }
                    try path_tokens.append(self.allocator, self.peek());
                    self.advance();
                }

                // Store path tokens for later retrieval
                if (path_tokens.items.len > 1) {
                    self.current_path_pattern_tokens = try path_tokens.toOwnedSlice(self.allocator);
                    is_path = true;
                }
                path_tokens.deinit(self.allocator);
            }

            // Check for struct destructuring: { field1, field2 }
            // The identifier is consumed here unless a dotted path already
            // moved past it, so the brace check sees the token that follows.
            const ident_tok = current;
            if (!is_path) self.advance();

            if (self.peek().type == .LEFT_BRACE) {
                self.advance();
                var fields = std.ArrayListUnmanaged(token.Token).empty;
                errdefer fields.deinit(self.allocator);

                while (self.peek().type != .RIGHT_BRACE) {
                    while (self.peek().type == .NEWLINE or self.peek().type == .COMMA) self.advance();
                    if (self.peek().type == .RIGHT_BRACE) break;
                    try fields.append(self.allocator, try self.bindableName("a destructured field"));
                    if (self.peek().type == .COMMA) self.advance();
                }
                self.advance(); // consume '}'

                self.current_path_pattern_field_names = try fields.toOwnedSlice(self.allocator);

                // If no path was already stored (bare identifier), create one
                if (!is_path and self.current_path_pattern_tokens == null) {
                    self.current_path_pattern_tokens = try self.allocator.dupe(token.Token, &[_]token.Token{current});
                }

                // Return the last path token (or the ident) for backward compat
                if (self.current_path_pattern_tokens) |tp| {
                    return tp[tp.len - 1];
                }
                return current;
            }

            // If a path was stored but no destructuring, return last token
            if (is_path) {
                if (self.current_path_pattern_tokens) |tp| {
                    return tp[tp.len - 1];
                }
            }

            return try parseArraySuffixForMatchPattern(self, ident_tok);
        },
        else => {
            if (current.type == .THEN or current.type == .RIGHT_BRACE or current.type == .COMMA or current.type == .NEWLINE) {
                return null;
            }
            const tok = self.peek();
            self.advance();
            return tok;
        },
    }
}

fn parseArraySuffixForMatchPattern(self: *Parser, base_token: token.Token) ErrorList!token.Token {
    if (self.peek().type != .LEFT_BRACKET) {
        return base_token;
    }

    var bracket_count: usize = 0;
    while (self.peek().type == .LEFT_BRACKET) {
        self.advance();
        if (self.peek().type != .RIGHT_BRACKET) return error.ExpectedRightBracket;
        self.advance();
        bracket_count += 1;
    }

    const base_len = base_token.lexeme.len;
    const total_len = base_len + (2 * bracket_count);
    const composite_lexeme = try self.allocator.alloc(u8, total_len);
    @memcpy(composite_lexeme[0..base_len], base_token.lexeme);
    for (0..bracket_count) |i| {
        composite_lexeme[base_len + (2 * i)] = '[';
        composite_lexeme[base_len + (2 * i) + 1] = ']';
    }
    return .{
        .type = base_token.type,
        .lexeme = composite_lexeme,
        .literal = .{ .nothing = {} },
        .line = base_token.line,
        .column = base_token.column,
        .file = base_token.file,
        .file_uri = base_token.file_uri,
    };
}
