const std = @import("std");
const Parser = @import("./parser_types.zig").Parser;
const ast = @import("../ast/ast.zig");
const token = @import("../types/token.zig");
const Errors = @import("../utils/errors.zig");
const ErrorList = Errors.ErrorList;
const ErrorCode = Errors.ErrorCode;
const Precedence = @import("./precedence.zig").Precedence;
const expression_parser = @import("./expression_parser.zig");
const precedence = @import("./precedence.zig");

const QuantifierKind = enum { exists, forall };

pub fn existentialQuantifier(self: *Parser, _: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    return parseQuantifier(self, .exists);
}

pub fn universalQuantifier(self: *Parser, _: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    return parseQuantifier(self, .forall);
}

fn parseQuantifier(self: *Parser, kind: QuantifierKind) ErrorList!?*ast.Expr {
    self.advance();

    const bound_variable = try self.bindableName("a quantified variable");

    if (self.peek().type != .IN) {
        return error.ExpectedInKeyword;
    }
    self.advance();

    const array_expr = if (self.peek().type == .ARRAY_KEYWORD) blk: {
        self.advance();
        break :blk try syntheticArrayExpr(self, bound_variable);
    } else try expression_parser.parseExpression(self) orelse return error.ExpectedExpression;

    if (self.peek().type != .WHERE) {
        array_expr.deinit(self.allocator);
        self.allocator.destroy(array_expr);
        return error.ExpectedWhereKeyword;
    }
    self.advance();

    const condition = try expression_parser.parseExpression(self) orelse {
        array_expr.deinit(self.allocator);
        self.allocator.destroy(array_expr);
        return error.ExpectedExpression;
    };

    const quantifier_expr = try self.allocator.create(ast.Expr);
    quantifier_expr.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(bound_variable),
        },
        .data = switch (kind) {
            .exists => .{ .Exists = .{
                .variable = bound_variable,
                .array = array_expr,
                .condition = condition,
            } },
            .forall => .{ .ForAll = .{
                .variable = bound_variable,
                .array = array_expr,
                .condition = condition,
            } },
        },
    };
    return quantifier_expr;
}

fn syntheticArrayExpr(self: *Parser, bound_variable: token.Token) ErrorList!*ast.Expr {
    const array_expr = try self.allocator.create(ast.Expr);
    array_expr.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(bound_variable),
        },
        .data = .{
            .Variable = token.Token{
                .type = .IDENTIFIER,
                .lexeme = "array",
                .literal = .{ .nothing = {} },
                .line = 0,
                .column = 0,
                .file = "",
                .file_uri = "",
            },
        },
    };
    return array_expr;
}

/// `in` belongs to `each`, `exists` and `forall`, which parse it themselves.
/// Anywhere else it is an error: there is no membership operator.
pub fn inOperator(self: *Parser, _: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    const in_token = self.tokens[self.current - 1];
    self.reporter.reportCompileError(
        self.locationOf(in_token),
        ErrorCode.SYNTAX_ERROR,
        "'in' is only used by 'each', 'exists' and 'forall'; there is no membership operator",
        .{},
    );
    return error.UnexpectedToken;
}
