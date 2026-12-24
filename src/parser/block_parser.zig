//! Braced blocks, implicit block values and branch bodies.

const std = @import("std");
const expression_parser = @import("expression_parser.zig");
const statement_parser = @import("statement_parser.zig");
const Precedence = @import("precedence.zig").Precedence;
const precedence = @import("precedence.zig");
const ast = @import("../ast/ast.zig");
const errors = @import("../utils/errors.zig");
const ErrorList = errors.ErrorList;
const Parser = @import("parser.zig").Parser;

pub fn block(self: *Parser, _: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    return parseBlockBody(self, true);
}

pub fn liftBlock(self: *Parser) ErrorList!?*ast.Expr {
    return parseBlockBody(self, false);
}

/// The three forms a branch body may take, reported so a caller can apply
/// its own terminator rules to the ones that need them.
pub const BranchForm = enum {
    /// A bare `return`/`break`/`continue`.
    diverging,
    /// A braced `{ ... }` body.
    block,
    /// A trailing expression.
    expression,
};

pub const BranchBody = struct {
    /// `match` arms keep a block's implicit last-expression return; `if`
    /// and `as` branches require an explicit `lift`.
    allow_implicit_value: bool,
    /// The `else` of an `if` reads its expression at the lowest precedence
    /// level; every other slot reads a full expression.
    lowest_precedence: bool,
};

/// Parses the body of a `then`/`else` branch or a `match` arm.
///
/// A bare `return`/`break`/`continue` is wrapped into the single-statement
/// block it abbreviates, so the rest of the compiler only ever sees one
/// shape and divergence analysis is unchanged by the surface syntax.
pub fn branchBody(self: *Parser, opts: BranchBody, form: *BranchForm) ErrorList!?*ast.Expr {
    switch (self.peek().type) {
        .CONTINUE, .BREAK, .RETURN => {
            const stmt: ast.Stmt = switch (self.peek().type) {
                .CONTINUE => try statement_parser.parseContinueStmt(self),
                .BREAK => try statement_parser.parseBreakStmt(self),
                .RETURN => try statement_parser.parseReturnStmt(self),
                else => unreachable,
            };

            const statements = try self.allocator.alloc(ast.Stmt, 1);
            statements[0] = stmt;

            const block_expr = try self.allocator.create(ast.Expr);
            block_expr.* = .{
                .base = .{
                    .id = ast.generateNodeId(),
                    .span = ast.SourceSpan.fromToken(self.previous()),
                },
                .data = .{ .Block = .{ .statements = statements, .value = null, .braced = false } },
            };

            form.* = .diverging;
            return block_expr;
        },
        .LEFT_BRACE => {
            form.* = .block;
            return parseBlockBody(self, opts.allow_implicit_value);
        },
        else => {
            form.* = .expression;
            if (opts.lowest_precedence) {
                return precedence.parsePrecedence(self, .NONE);
            }
            return expression_parser.parseExpression(self);
        },
    }
}

fn parseBlockBody(self: *Parser, allow_implicit_value: bool) ErrorList!?*ast.Expr {
    if (self.peek().type != .LEFT_BRACE) {
        return error.ExpectedLeftBrace;
    }
    try self.enterNesting();
    defer self.leaveNesting();
    const outer = self.beginTree();
    defer self.endTree(outer);
    const open = self.peek();
    self.advance();

    var statements = std.array_list.Managed(ast.Stmt).init(self.allocator);
    errdefer {
        for (statements.items) |*stmt| {
            stmt.deinit(self.allocator);
        }
        statements.deinit();
    }

    var block_value: ?*ast.Expr = null;

    while (self.peek().type != .RIGHT_BRACE and self.peek().type != .EOF) {
        const pass_start = self.current;
        const stmt = try statement_parser.parseStatement(self);

        if (stmt.data == .Lift) {
            block_value = stmt.data.Lift.value;
            break;
        }

        try statements.append(stmt);
        try self.expectProgress(pass_start);

        if (stmt.data == .Return) break;

        if (self.peek().type == .RIGHT_BRACE) {
            break;
        }
    }

    if (self.peek().type != .RIGHT_BRACE) {
        return error.ExpectedRightBrace;
    }
    self.advance();

    if (allow_implicit_value and block_value == null and statements.items.len > 0) {
        const last_idx = statements.items.len - 1;
        const last_stmt = statements.items[last_idx];
        switch (last_stmt.data) {
            .Expression => |maybe_expr| {
                if (maybe_expr) |e| {
                    block_value = e;
                }
                statements.items.len = last_idx;
            },
            else => {},
        }
    }

    try self.growTree(1);
    const block_expr = try self.allocator.create(ast.Expr);
    block_expr.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = self.spanFrom(open),
        },
        .data = .{
            .Block = .{
                .statements = try statements.toOwnedSlice(),
                .value = block_value,
            },
        },
    };

    return block_expr;
}
