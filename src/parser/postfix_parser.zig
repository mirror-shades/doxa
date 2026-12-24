//! Calls, indexing, assignment, field access and peek expressions.

const std = @import("std");
const token = @import("../types/token.zig");
const expression_parser = @import("expression_parser.zig");
const Precedence = @import("precedence.zig").Precedence;
const internal_call_parser = @import("internal_call_parser.zig");
const ast = @import("../ast/ast.zig");
const errors = @import("../utils/errors.zig");
const ErrorList = errors.ErrorList;
const Parser = @import("parser.zig").Parser;

pub fn call(self: *Parser, callee: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    self.advance();

    var arguments = std.array_list.Managed(ast.CallArgument).init(self.allocator);
    errdefer {
        for (arguments.items) |arg| {
            arg.expr.deinit(self.allocator);
            self.allocator.destroy(arg.expr);
        }
        arguments.deinit();
    }

    if (self.peek().type != .RIGHT_PAREN) {
        while (true) {
            var arg_expr: *ast.Expr = undefined;
            var is_alias = false;
            if (self.peek().type == .TILDE) {
                self.advance();
                const placeholder = try self.allocator.create(ast.Expr);
                placeholder.* = .{
                    .base = .{
                        .id = ast.generateNodeId(),
                        .span = ast.SourceSpan.fromToken(self.peek()),
                    },
                    .data = .DefaultArgPlaceholder,
                };
                arg_expr = placeholder;
            } else if (self.peek().type == .CARET) {
                self.advance();
                arg_expr = try expression_parser.parseExpression(self) orelse return error.ExpectedExpression;
                is_alias = true;
            } else {
                arg_expr = try expression_parser.parseExpression(self) orelse return error.ExpectedExpression;
            }
            try arguments.append(.{ .expr = arg_expr, .is_alias = is_alias });

            if (self.peek().type == .RIGHT_PAREN) break;
            if (self.peek().type != .COMMA) return error.ExpectedComma;
            self.advance();
        }
    }
    if (self.peek().type != .RIGHT_PAREN) {
        return error.ExpectedRightParen;
    }
    self.advance();

    const call_expr = try self.allocator.create(ast.Expr);
    call_expr.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(self.peek()),
        },
        .data = .{
            .FunctionCall = .{
                .callee = callee.?,
                .arguments = try arguments.toOwnedSlice(),
            },
        },
    };

    return call_expr;
}

pub fn index(self: *Parser, array_expr: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    if (self.peek().type == .LEFT_BRACKET) {
        self.advance();
    }

    const index_expr = try expression_parser.parseExpression(self) orelse return error.ExpectedExpression;

    if (self.peek().type != .RIGHT_BRACKET) {
        index_expr.deinit(self.allocator);
        self.allocator.destroy(index_expr);
        return error.ExpectedRightBracket;
    }
    self.advance();

    if (self.peek().type == .ASSIGN) {
        self.advance();
        const value = try expression_parser.parseExpression(self) orelse return error.ExpectedExpression;

        const expr = try self.allocator.create(ast.Expr);
        expr.* = .{
            .base = .{
                .id = ast.generateNodeId(),
                .span = ast.SourceSpan.fromToken(self.peek()),
            },
            .data = .{
                .IndexAssign = .{
                    .array = array_expr.?,
                    .index = index_expr,
                    .value = value,
                },
            },
        };
        return expr;
    }

    const expr = try self.allocator.create(ast.Expr);
    expr.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(self.peek()),
        },
        .data = .{
            .Index = .{
                .array = array_expr.?,
                .index = index_expr,
            },
        },
    };

    if (self.peek().type == .LEFT_BRACKET) {
        self.advance();
        try self.chainNode();
        return self.index(expr, .NONE);
    }

    return expr;
}

pub fn assignment(self: *Parser, left: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    if (left == null) return error.ExpectedExpression;

    if (self.previous().type != .ASSIGN) {
        return error.UseIsForAssignment;
    }

    const value = try expression_parser.parseExpression(self) orelse return error.ExpectedExpression;

    switch (left.?.data) {
        .Variable => |name| {
            const assign = try self.allocator.create(ast.Expr);
            assign.* = .{
                .base = .{
                    .id = ast.generateNodeId(),
                    .span = ast.SourceSpan.fromToken(self.peek()),
                },
                .data = .{
                    .Assignment = .{
                        .name = name,
                        .value = value,
                    },
                },
            };
            return assign;
        },
        .FieldAccess => |field_access| {
            const assign = try self.allocator.create(ast.Expr);
            assign.* = .{
                .base = .{
                    .id = ast.generateNodeId(),
                    .span = ast.SourceSpan.fromToken(self.peek()),
                },
                .data = .{
                    .FieldAssignment = .{
                        .object = field_access.object,
                        .field = field_access.field,
                        .value = value,
                    },
                },
            };
            return assign;
        },
        .Index => |index_expr| {
            const assign = try self.allocator.create(ast.Expr);
            assign.* = .{
                .base = .{
                    .id = ast.generateNodeId(),
                    .span = ast.SourceSpan.fromToken(self.peek()),
                },
                .data = .{
                    .IndexAssign = .{
                        .array = index_expr.array,
                        .index = index_expr.index,
                        .value = value,
                    },
                },
            };
            return assign;
        },
        else => return error.InvalidAssignmentTarget,
    }
}

pub fn fieldAccess(self: *Parser, left: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    if (self.peek().type == .DOT) {
        self.advance();
    }

    const current_token = self.peek();

    // `value.@push(1)` is `@push(value, 1)`.
    if (internal_call_parser.isPostfixIntrinsic(current_token.type)) {
        return try internal_call_parser.postfixInternalCall(self, left.?);
    }
    if (current_token.type != .IDENTIFIER) {
        return error.ExpectedIdentifier;
    }

    self.advance();

    const field_access = try self.allocator.create(ast.Expr);
    field_access.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(self.peek()),
        },
        .data = .{
            .FieldAccess = .{
                .object = left.?,
                .field = current_token,
            },
        },
    };

    if (self.peek().type == .LEFT_BRACKET) {
        self.advance();
        try self.chainNode();
        return try self.index(field_access, .NONE);
    }

    // Check if this field access is followed by parentheses - treat as function call
    if (self.peek().type == .LEFT_PAREN) {
        try self.chainNode();
        return try self.call(field_access, .CALL);
    }

    return field_access;
}

pub fn print(self: *Parser, left: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    if (left == null) return error.ExpectedExpression;

    var name_token: ?token.Token = null;
    if (left.?.data == .Variable) {
        name_token = left.?.data.Variable;
    }

    const peek_expr = try self.allocator.create(ast.Expr);
    peek_expr.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(self.peek()),
        },
        .data = .{
            .Peek = .{
                .expr = left.?,
                .location = .{
                    .file = self.current_file,
                    .file_uri = self.current_file_uri,
                    .range = .{
                        .start_line = @intCast(self.peek().line),
                        .start_col = self.peek().column - 1,
                        .end_line = @intCast(self.peek().line),
                        .end_col = self.peek().column + self.peek().lexeme.len - 1,
                    },
                },
                .variable_name = if (name_token) |token_name| token_name.lexeme else null,
            },
        },
    };

    return peek_expr;
}
