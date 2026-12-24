//! Pratt expression entry point, operators, names and literal expressions.

const std = @import("std");
const Precedence = @import("precedence.zig").Precedence;
const precedence = @import("precedence.zig");
const ast = @import("../ast/ast.zig");
const errors = @import("../utils/errors.zig");
const ErrorList = errors.ErrorList;
const Parser = @import("parser.zig").Parser;
const string_interpolation = @import("string_interpolation.zig");

const type_parser = @import("type_parser.zig");

pub fn parseExpression(self: *Parser) ErrorList!?*ast.Expr {
    return try precedence.parsePrecedence(self, Precedence.ASSIGNMENT);
}

pub fn binary(self: *Parser, left: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    if (left == null) return error.ExpectedLeftOperand;
    const operator = self.tokens[self.current - 1];
    const rule = precedence.getRule(operator.type);

    const precedence_level = if (rule.associativity == .RIGHT)
        rule.precedence
    else if (rule.precedence == .PRIMARY)
        .PRIMARY
    else
        @as(Precedence, @enumFromInt(@intFromEnum(rule.precedence) + 2));

    const right = try precedence.parsePrecedence(self, precedence_level) orelse
        return error.ExpectedRightOperand;

    const binary_expr = try self.allocator.create(ast.Expr);
    binary_expr.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(operator),
        },
        .data = .{
            .Binary = .{
                .left = left,
                .operator = operator,
                .right = right,
            },
        },
    };
    return binary_expr;
}

pub fn braceExpr(self: *Parser, _: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    return Parser.block(self, null, .NONE);
}

pub fn typeofExpr(self: *Parser, _: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    self.advance();

    if (self.peek().type != .LEFT_PAREN) {
        return error.ExpectedLeftParen;
    }
    self.advance();

    const expr = try parseExpression(self) orelse return error.ExpectedExpression;

    if (self.peek().type != .RIGHT_PAREN) {
        expr.deinit(self.allocator);
        self.allocator.destroy(expr);
        return error.ExpectedRightParen;
    }
    self.advance();

    const typeof_expr = try self.allocator.create(ast.Expr);
    typeof_expr.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(self.peek()),
        },
        .data = .{
            .TypeOf = expr,
        },
    };
    return typeof_expr;
}

pub fn lengthofExpr(self: *Parser, _: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    self.advance();

    const has_parens = self.peek().type == .LEFT_PAREN;
    if (has_parens) {
        self.advance();
    }

    const expr = try precedence.parsePrecedence(self, .UNARY) orelse return error.ExpectedExpression;

    if (has_parens) {
        if (self.peek().type != .RIGHT_PAREN) {
            expr.deinit(self.allocator);
            self.allocator.destroy(expr);
            return error.ExpectedRightParen;
        }
        self.advance();
    }

    const lengthof_expr = try self.allocator.create(ast.Expr);
    lengthof_expr.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(self.peek()),
        },
        .data = .{
            .LengthOf = expr,
        },
    };
    return lengthof_expr;
}

pub fn literal(self: *Parser, _: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    const current = self.peek();
    const expr = switch (current.type) {
        .INT, .FLOAT, .LOGIC, .NOTHING, .TETRA, .BYTE => blk: {
            const new_expr = try self.allocator.create(ast.Expr);
            new_expr.* = .{
                .base = .{
                    .id = ast.generateNodeId(),
                    .span = ast.SourceSpan.fromToken(current),
                },
                .data = .{
                    .Literal = current.literal,
                },
            };
            self.advance();
            break :blk new_expr;
        },
        .STRING => blk: {
            self.advance();
            break :blk try string_interpolation.buildStringLiteralExpr(self, current);
        },
        else => {
            return null;
        },
    };

    return expr;
}

pub fn castExpr(self: *Parser, left: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    if (left == null) return error.ExpectedLeftOperand;

    const target_type = try type_parser.parseTypeExpr(self) orelse return error.ExpectedType;

    var then_branch: ?*ast.Expr = null;
    if (self.peek().type == .THEN) {
        self.advance();
        var then_form: Parser.BranchForm = undefined;
        then_branch = try self.branchBody(
            .{ .allow_implicit_value = false, .lowest_precedence = false },
            &then_form,
        ) orelse return error.ExpectedExpression;
    }

    var else_branch: ?*ast.Expr = null;

    while (self.peek().type == .NEWLINE) self.advance();

    if (self.peek().type == .ELSE) {
        self.advance();

        while (self.peek().type == .NEWLINE) self.advance();

        var else_form: Parser.BranchForm = undefined;
        else_branch = try self.branchBody(
            .{ .allow_implicit_value = false, .lowest_precedence = false },
            &else_form,
        ) orelse return error.ExpectedExpression;
    }

    const cast_expr = try self.allocator.create(ast.Expr);
    cast_expr.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(self.previous()),
        },
        .data = .{
            .Cast = .{
                .value = left.?,
                .target_type = target_type,
                .then_branch = then_branch,
                .else_branch = else_branch,
            },
        },
    };
    return cast_expr;
}

pub fn grouping(self: *Parser, left: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    self.advance();

    if (left != null) {
        return self.call(left, .NONE);
    }

    while (self.peek().type == .NEWLINE) self.advance();

    const expr = try parseExpression(self) orelse return error.ExpectedExpression;

    while (self.peek().type == .NEWLINE) self.advance();

    if (self.peek().type != .RIGHT_PAREN) {
        return error.ExpectedRightParen;
    }
    self.advance();

    const grouping_expr = try self.allocator.create(ast.Expr);
    grouping_expr.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(self.peek()),
        },
        .data = .{
            .Grouping = expr,
        },
    };
    return grouping_expr;
}

pub fn unary(self: *Parser, _: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    var operator = self.peek();
    self.advance();
    // `!x` is spelling sugar for `not x`: one operator past the parser.
    if (operator.type == .BANG) operator.type = .NOT;

    const right = try precedence.parsePrecedence(self, .UNARY) orelse return error.ExpectedExpression;

    const unary_expr = try self.allocator.create(ast.Expr);
    unary_expr.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(operator),
        },
        .data = .{
            .Unary = .{
                .operator = operator,
                .right = right,
            },
        },
    };
    return unary_expr;
}

pub fn variable(self: *Parser, _: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    const name = self.peek();
    self.advance();

    if (name.type == .UNREACHABLE) {
        const unreachable_expr = try self.allocator.create(ast.Expr);
        unreachable_expr.* = .{
            .base = .{
                .id = ast.generateNodeId(),
                .span = ast.SourceSpan.fromToken(name),
            },
            .data = .{
                .Unreachable = .{
                    .keyword = name,
                },
            },
        };
        return unreachable_expr;
    }

    if (name.type == .THIS) {
        const this_expr = try self.allocator.create(ast.Expr);
        this_expr.* = .{
            .base = .{
                .id = ast.generateNodeId(),
                .span = ast.SourceSpan.fromToken(name),
            },
            .data = .{ .This = {} },
        };
        return this_expr;
    }

    const var_expr = try self.allocator.create(ast.Expr);
    var_expr.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(name),
        },
        .data = .{
            .Variable = name,
        },
    };

    if (self.peek().type == .LEFT_BRACKET) {
        self.advance();
        return self.index(var_expr, .NONE);
    }

    return var_expr;
}

pub fn parseArrayLiteral(self: *Parser, _: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    self.advance();

    while (self.peek().type == .NEWLINE) self.advance();

    var elements = std.array_list.Managed(*ast.Expr).init(self.allocator);
    errdefer {
        for (elements.items) |element| {
            element.deinit(self.allocator);
            self.allocator.destroy(element);
        }
        elements.deinit();
    }

    if (self.peek().type != .RIGHT_BRACKET) {
        const first_element = try parseExpression(self) orelse return error.ExpectedExpression;
        try elements.append(first_element);

        while (self.peek().type == .COMMA) {
            self.advance();
            while (self.peek().type == .NEWLINE) self.advance();
            if (self.peek().type == .RIGHT_BRACKET) break;

            const element = try parseExpression(self) orelse return error.ExpectedExpression;
            try elements.append(element);
        }
    }

    while (self.peek().type == .NEWLINE) self.advance();

    if (self.peek().type != .RIGHT_BRACKET) {
        return error.ExpectedRightBracket;
    }
    self.advance();

    const array_expr = try self.allocator.create(ast.Expr);
    array_expr.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(self.peek()),
        },
        .data = .{
            .Array = try elements.toOwnedSlice(),
        },
    };
    return array_expr;
}

pub fn inferType(expr: *ast.Expr) !ast.TypeInfo {
    switch (expr.data) {
        .Literal => |lit| {
            switch (lit) {
                .int => return .{ .base = .Int, .is_mutable = false },
                .byte => return .{ .base = .Byte, .is_mutable = false },
                .float => return .{ .base = .Float, .is_mutable = false },
                .string => return .{ .base = .String, .is_mutable = false },
                .tetra => return .{ .base = .Tetra, .is_mutable = false },
                .nothing => return .{ .base = .Nothing, .is_mutable = false },
                .array => return .{ .base = .Array, .is_mutable = false },
                .template => unreachable, // the parser makes it an InterpolatedString
            }
        },
        .Array => return .{ .base = .Array, .is_mutable = false },
        .StructLiteral => |struct_lit| return .{
            .base = .Custom,
            .custom_type = .{ .written = struct_lit.name.lexeme },
            .is_mutable = false,
        },
        .Cast => return .{ .base = .Nothing, .is_mutable = false },
        .InterpolatedString => return .{ .base = .String, .is_mutable = false },
        else => return .{ .base = .Nothing, .is_mutable = false },
    }
}

pub fn structLiteralExpr(self: *Parser, _: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    return Parser.parseStructInit(self);
}
