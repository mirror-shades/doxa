//! Type expressions, qualified type names, array dimensions and unions.

const std = @import("std");
const token = @import("../types/token.zig");
const ast = @import("../ast/ast.zig");
const errors = @import("../utils/errors.zig");
const ErrorList = errors.ErrorList;
const Parser = @import("parser.zig").Parser;
const parseExpression = @import("expression_parser.zig").parseExpression;

pub fn parseTypeExpr(self: *Parser) ErrorList!?*ast.TypeExpr {
    try self.enterNesting();
    defer self.leaveNesting();
    const outer = self.beginTree();
    defer self.endTree(outer);
    const type_token = self.peek();
    const type_name = type_token.lexeme;

    var base_type_expr: ?*ast.TypeExpr = null;
    var consumed_token = false;

    if (resolveBasicTypeName(type_token.type, type_name)) |basic| {
        self.advance();
        consumed_token = true;
        base_type_expr = try self.allocator.create(ast.TypeExpr);
        base_type_expr.?.* = .{
            .base = .{
                .id = ast.generateNodeId(),
                .span = ast.SourceSpan.fromToken(self.peek()),
            },
            .data = .{
                .Basic = basic,
            },
        };
    } else if (type_token.type == .STRUCT_KEYWORD) {
        self.advance();
        consumed_token = true;

        if (self.peek().type != .LEFT_BRACE) return error.ExpectedLeftBrace;
        self.advance();

        var fields = std.array_list.Managed(*ast.StructField).init(self.allocator);
        errdefer {
            for (fields.items) |field| {
                field.deinit(self.allocator);
                self.allocator.destroy(field);
            }
            fields.deinit();
        }

        while (self.peek().type != .RIGHT_BRACE) {
            if (self.peek().type != .IDENTIFIER) return error.ExpectedIdentifier;
            const field_name = self.peek();
            self.advance();
            if (self.peek().type != .WHERE) return error.ExpectedColon;
            self.advance();
            const field_type = try parseTypeExpr(self) orelse return error.ExpectedType;
            const field = try self.allocator.create(ast.StructField);
            field.* = .{ .name = field_name, .type_expr = field_type };
            try fields.append(field);
            if (self.peek().type == .COMMA) {
                self.advance();
                if (self.peek().type == .RIGHT_BRACE) break;
            } else if (self.peek().type != .RIGHT_BRACE) {
                return error.ExpectedCommaOrBrace;
            }
        }

        if (self.peek().type != .RIGHT_BRACE) return error.ExpectedRightBrace;
        self.advance();

        base_type_expr = try self.allocator.create(ast.TypeExpr);
        base_type_expr.?.* = .{
            .base = .{
                .id = ast.generateNodeId(),
                .span = ast.SourceSpan.fromToken(self.peek()),
            },
            .data = .{
                .Struct = try fields.toOwnedSlice(),
            },
        };
    } else if (type_token.type == .IDENTIFIER) {
        // Treat identifiers (including module-qualified forms like A.B) as custom types.
        self.advance();
        consumed_token = true;
        var custom_type_token = type_token;
        if (self.peek().type == .DOT) {
            custom_type_token = try parseQualifiedCustomTypeToken(self, type_token);
        }
        base_type_expr = try self.allocator.create(ast.TypeExpr);
        base_type_expr.?.* = .{
            .base = .{
                .id = ast.generateNodeId(),
                .span = ast.SourceSpan.fromToken(type_token),
            },
            .data = .{
                .Custom = .{ .name = custom_type_token },
            },
        };
    } else {
        return error.ExpectedType;
    }

    if (!consumed_token and base_type_expr != null) {
        return error.InternalParserError;
    }
    if (base_type_expr == null) return error.ExpectedType;

    {
        var array_brackets = std.array_list.Managed(struct { size: ?*ast.Expr, span: ast.SourceSpan }).init(self.allocator);
        defer array_brackets.deinit();

        while (self.peek().type == .LEFT_BRACKET) {
            self.advance();

            var size: ?*ast.Expr = null;
            if (self.peek().type != .RIGHT_BRACKET) {
                size = try parseExpression(self) orelse return error.ExpectedExpression;
            }

            if (self.peek().type != .RIGHT_BRACKET) {
                if (size) |s| {
                    s.deinit(self.allocator);
                    self.allocator.destroy(s);
                }
                for (array_brackets.items) |b| {
                    if (b.size) |bs| {
                        bs.deinit(self.allocator);
                        self.allocator.destroy(bs);
                    }
                }
                base_type_expr.?.deinit(self.allocator);
                self.allocator.destroy(base_type_expr.?);
                return error.ExpectedRightBracket;
            }
            self.advance();

            try array_brackets.append(.{ .size = size, .span = ast.SourceSpan.fromToken(self.peek()) });
        }

        try self.growTree(1 + array_brackets.items.len);
        var i: usize = array_brackets.items.len;
        while (i > 0) {
            i -= 1;
            const bracket = array_brackets.items[i];
            const array_type_expr = try self.allocator.create(ast.TypeExpr);
            array_type_expr.* = .{
                .base = .{
                    .id = ast.generateNodeId(),
                    .span = bracket.span,
                },
                .data = .{
                    .Array = .{
                        .element_type = base_type_expr.?,
                        .size = bracket.size,
                    },
                },
            };
            base_type_expr = array_type_expr;
        }
    }

    if (self.peek().type == .PIPE) {
        var types = std.array_list.Managed(*ast.TypeExpr).init(self.allocator);
        errdefer {
            for (types.items) |type_expr| {
                type_expr.deinit(self.allocator);
                self.allocator.destroy(type_expr);
            }
            types.deinit();
        }

        try types.append(base_type_expr.?);

        while (self.peek().type == .PIPE) {
            self.advance();
            const next_type = try parseNonUnionTypeExpr(self) orelse return error.ExpectedType;
            try types.append(next_type);
        }

        const union_type_expr = try self.allocator.create(ast.TypeExpr);
        union_type_expr.* = .{
            .base = .{
                .id = ast.generateNodeId(),
                .span = ast.SourceSpan.fromToken(self.peek()),
            },
            .data = .{
                .Union = try types.toOwnedSlice(),
            },
        };
        base_type_expr = union_type_expr;
    }

    return base_type_expr;
}

fn parseQualifiedCustomTypeToken(self: *Parser, first_token: token.Token) !token.Token {
    var builder = std.array_list.Managed(u8).init(self.allocator);
    errdefer builder.deinit();

    try builder.appendSlice(first_token.lexeme);

    while (self.peek().type == .DOT) {
        self.advance();
        if (self.peek().type != .IDENTIFIER) return error.ExpectedIdentifier;

        try builder.append('.');
        try builder.appendSlice(self.peek().lexeme);
        self.advance();
    }

    const qualified_lexeme = try builder.toOwnedSlice();
    return token.Token{
        .type = .IDENTIFIER,
        .lexeme = qualified_lexeme,
        .literal = .nothing,
        .line = first_token.line,
        .column = first_token.column,
        .file = first_token.file,
        .file_uri = first_token.file_uri,
    };
}

fn parseNonUnionTypeExpr(self: *Parser) ErrorList!?*ast.TypeExpr {
    const outer = self.beginTree();
    defer self.endTree(outer);
    const type_token = self.peek();
    const type_name = type_token.lexeme;

    var base_type_expr: ?*ast.TypeExpr = null;
    var consumed_token = false;

    if (resolveBasicTypeName(type_token.type, type_name)) |basic_type| {
        self.advance();
        consumed_token = true;

        const type_expr = try self.allocator.create(ast.TypeExpr);
        type_expr.* = .{
            .base = .{
                .id = ast.generateNodeId(),
                .span = ast.SourceSpan.fromToken(type_token),
            },
            .data = .{
                .Basic = basic_type,
            },
        };
        base_type_expr = type_expr;
    } else {
        if (type_token.type == .IDENTIFIER) {
            self.advance();
            consumed_token = true;
            var custom_type_token = type_token;
            if (self.peek().type == .DOT) {
                custom_type_token = try parseQualifiedCustomTypeToken(self, type_token);
            }

            const type_expr = try self.allocator.create(ast.TypeExpr);
            type_expr.* = .{
                .base = .{
                    .id = ast.generateNodeId(),
                    .span = ast.SourceSpan.fromToken(type_token),
                },
                .data = .{
                    .Custom = .{ .name = custom_type_token },
                },
            };
            base_type_expr = type_expr;
        }
    }

    if (base_type_expr == null) {
        return null;
    }

    {
        var array_brackets = std.array_list.Managed(struct { size: ?*ast.Expr, span: ast.SourceSpan }).init(self.allocator);
        defer array_brackets.deinit();

        while (self.peek().type == .LEFT_BRACKET) {
            self.advance();

            var array_size: ?*ast.Expr = null;
            if (self.peek().type != .RIGHT_BRACKET) {
                array_size = try parseExpression(self) orelse return error.ExpectedExpression;
            }

            if (self.peek().type != .RIGHT_BRACKET) {
                if (array_size) |s| {
                    s.deinit(self.allocator);
                    self.allocator.destroy(s);
                }
                for (array_brackets.items) |b| {
                    if (b.size) |bs| {
                        bs.deinit(self.allocator);
                        self.allocator.destroy(bs);
                    }
                }
                return error.ExpectedRightBracket;
            }
            self.advance();

            try array_brackets.append(.{ .size = array_size, .span = ast.SourceSpan.fromToken(type_token) });
        }

        try self.growTree(1 + array_brackets.items.len);
        var i: usize = array_brackets.items.len;
        while (i > 0) {
            i -= 1;
            const bracket = array_brackets.items[i];
            const array_type_expr = try self.allocator.create(ast.TypeExpr);
            array_type_expr.* = .{
                .base = .{
                    .id = ast.generateNodeId(),
                    .span = bracket.span,
                },
                .data = .{
                    .Array = ast.ArrayType{
                        .element_type = base_type_expr.?,
                        .size = bracket.size,
                    },
                },
            };
            base_type_expr = array_type_expr;
        }
    }

    return base_type_expr;
}

fn resolveBasicTypeName(token_type: token.TokenType, type_name: []const u8) ?ast.BasicType {
    return switch (token_type) {
        .INT_TYPE => ast.BasicType.Integer,
        .BYTE_TYPE => ast.BasicType.Byte,
        .FLOAT_TYPE => ast.BasicType.Float,
        .STRING_TYPE => ast.BasicType.String,
        .TETRA_TYPE => ast.BasicType.Tetra,
        .NOTHING_TYPE => ast.BasicType.Nothing,
        else => {
            if (std.mem.eql(u8, type_name, "int")) return ast.BasicType.Integer;
            if (std.mem.eql(u8, type_name, "Int")) return ast.BasicType.Integer;
            if (std.mem.eql(u8, type_name, "byte")) return ast.BasicType.Byte;
            if (std.mem.eql(u8, type_name, "Byte")) return ast.BasicType.Byte;
            if (std.mem.eql(u8, type_name, "float")) return ast.BasicType.Float;
            if (std.mem.eql(u8, type_name, "Float")) return ast.BasicType.Float;
            if (std.mem.eql(u8, type_name, "string")) return ast.BasicType.String;
            if (std.mem.eql(u8, type_name, "String")) return ast.BasicType.String;
            if (std.mem.eql(u8, type_name, "tetra")) return ast.BasicType.Tetra;
            if (std.mem.eql(u8, type_name, "Tetra")) return ast.BasicType.Tetra;
            if (std.mem.eql(u8, type_name, "nothing")) return ast.BasicType.Nothing;
            if (std.mem.eql(u8, type_name, "Nothing")) return ast.BasicType.Nothing;
            return null;
        },
    };
}
