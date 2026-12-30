//! Loop and conditional expressions and control transfers.

const statement_parser = @import("statement_parser.zig");
const Precedence = @import("precedence.zig").Precedence;
const ast = @import("../ast/ast.zig");
const reporting = @import("../utils/reporting.zig");
const errors = @import("../utils/errors.zig");
const ErrorList = errors.ErrorList;
const ErrorCode = errors.ErrorCode;
const Parser = @import("parser.zig").Parser;
const parseExpression = @import("expression_parser.zig").parseExpression;

pub fn doExpr(self: *Parser, _: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    self.advance();

    var step_expr: ?*ast.Expr = null;
    var condition: ?*ast.Expr = null;
    var body: *ast.Expr = undefined;

    if (self.peek().type == .LEFT_BRACE) {
        const first_block = try Parser.block(self, null, .NONE) orelse return error.ExpectedLeftBrace;

        if (self.peek().type == .WHILE) {
            step_expr = first_block;
            self.advance();

            const has_parens = self.peek().type == .LEFT_PAREN;
            if (has_parens) self.advance();

            condition = try parseExpression(self);
            if (has_parens) {
                if (self.peek().type != .RIGHT_PAREN) return error.ExpectedRightParen;
                self.advance();
            }

            if (self.peek().type == .LEFT_BRACE) {
                body = (try Parser.block(self, null, .NONE)) orelse return error.ExpectedLeftBrace;
            } else {
                body = (try parseExpression(self)) orelse return error.ExpectedExpression;
            }
        } else if (self.peek().type == .LEFT_BRACE) {
            step_expr = first_block;
            body = (try Parser.block(self, null, .NONE)) orelse return error.ExpectedLeftBrace;
        } else {
            body = first_block;
        }
    } else if (self.peek().type == .WHILE) {
        self.advance();

        const has_parens = self.peek().type == .LEFT_PAREN;
        if (has_parens) self.advance();

        condition = try parseExpression(self);
        if (has_parens) {
            if (self.peek().type != .RIGHT_PAREN) return error.ExpectedRightParen;
            self.advance();
        }

        if (self.peek().type == .LEFT_BRACE) {
            body = (try Parser.block(self, null, .NONE)) orelse return error.ExpectedLeftBrace;
        } else {
            body = (try parseExpression(self)) orelse return error.ExpectedExpression;
        }
    } else {
        step_expr = try parseExpression(self) orelse return error.ExpectedExpression;

        if (self.peek().type == .WHILE) {
            self.advance();

            const has_parens = self.peek().type == .LEFT_PAREN;
            if (has_parens) self.advance();

            condition = try parseExpression(self);
            if (has_parens) {
                if (self.peek().type != .RIGHT_PAREN) return error.ExpectedRightParen;
                self.advance();
            }
        }

        if (self.peek().type == .LEFT_BRACE) {
            body = (try Parser.block(self, null, .NONE)) orelse return error.ExpectedLeftBrace;
        } else {
            body = (try parseExpression(self)) orelse return error.ExpectedExpression;
        }
    }

    const loop_expr = try self.allocator.create(ast.Expr);
    loop_expr.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(self.previous()),
        },
        .data = .{ .Loop = .{
            .var_decl = null,
            .condition = condition,
            .step = step_expr,
            .body = body,
        } },
    };
    return loop_expr;
}

pub fn whileExpr(self: *Parser, _: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    self.advance();
    const has_parens = self.peek().type == .LEFT_PAREN;
    if (has_parens) {
        self.advance();
    }

    const condition = (try parseExpression(self)) orelse return error.ExpectedExpression;

    if (has_parens) {
        if (self.peek().type != .RIGHT_PAREN) {
            condition.deinit(self.allocator);
            self.allocator.destroy(condition);
            return error.ExpectedRightParen;
        }
        self.advance();
    }

    var step_expr: ?*ast.Expr = null;
    var body: *ast.Expr = undefined;

    if (self.peek().type == .DO) {
        self.advance();

        if (self.peek().type == .LEFT_BRACE) {
            step_expr = (try Parser.block(self, null, .NONE)) orelse return error.ExpectedLeftBrace;
        } else {
            step_expr = (try parseExpression(self)) orelse return error.ExpectedExpression;
        }

        if (self.peek().type == .LEFT_BRACE) {
            const block_stmts = try statement_parser.parseBlockStmt(self);
            const block_expr = try self.allocator.create(ast.Expr);
            block_expr.* = .{
                .base = .{
                    .id = ast.generateNodeId(),
                    .span = ast.SourceSpan.fromToken(self.previous()),
                },
                .data = .{
                    .Block = .{
                        .statements = block_stmts,
                        .value = null,
                    },
                },
            };
            body = block_expr;
        } else {
            body = (try parseExpression(self)) orelse {
                condition.deinit(self.allocator);
                self.allocator.destroy(condition);
                if (step_expr) |step| {
                    step.deinit(self.allocator);
                    self.allocator.destroy(step);
                }
                return error.ExpectedExpression;
            };
        }
    } else {
        if (self.peek().type == .LEFT_BRACE) {
            const block_stmts = try statement_parser.parseBlockStmt(self);
            const block_expr = try self.allocator.create(ast.Expr);
            block_expr.* = .{
                .base = .{
                    .id = ast.generateNodeId(),
                    .span = ast.SourceSpan.fromToken(self.previous()),
                },
                .data = .{
                    .Block = .{
                        .statements = block_stmts,
                        .value = null,
                    },
                },
            };
            body = block_expr;
        } else {
            body = (try parseExpression(self)) orelse {
                condition.deinit(self.allocator);
                self.allocator.destroy(condition);
                return error.ExpectedExpression;
            };
        }
    }

    const loop_expr = try self.allocator.create(ast.Expr);
    loop_expr.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(self.previous()),
        },
        .data = .{ .Loop = .{
            .var_decl = null,
            .condition = condition,
            .step = step_expr,
            .body = body,
        } },
    };
    return loop_expr;
}

pub fn forExpr(self: *Parser, _: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    self.advance();

    var var_decl: ?*ast.Stmt = null;
    var condition: ?*ast.Expr = null;
    var step_expr: ?*ast.Expr = null;
    var body: *ast.Expr = undefined;

    const var_name = try self.bindableName("a loop variable");

    if (self.peek().type == .ASSIGN) {
        self.advance();
        const initializer = (try parseExpression(self)) orelse return error.ExpectedExpression;

        const var_decl_stmt = try self.allocator.create(ast.Stmt);
        var_decl_stmt.* = .{
            .base = .{
                .id = ast.generateNodeId(),
                .span = ast.SourceSpan.fromToken(var_name),
            },
            .data = .{
                .VarDecl = .{
                    .name = var_name,
                    .type_info = ast.TypeInfo{ .base = .Int, .is_mutable = true },
                    .initializer = initializer,
                    .is_public = false,
                },
            },
        };
        var_decl = var_decl_stmt;
    } else {
        const zero_expr = try self.allocator.create(ast.Expr);
        zero_expr.* = .{
            .base = .{
                .id = ast.generateNodeId(),
                .span = ast.SourceSpan.fromToken(var_name),
            },
            .data = .{ .Literal = .{ .int = 0 } },
        };

        const var_decl_stmt = try self.allocator.create(ast.Stmt);
        var_decl_stmt.* = .{
            .base = .{
                .id = ast.generateNodeId(),
                .span = ast.SourceSpan.fromToken(var_name),
            },
            .data = .{
                .VarDecl = .{
                    .name = var_name,
                    .type_info = ast.TypeInfo{ .base = .Int, .is_mutable = true },
                    .initializer = zero_expr,
                    .is_public = false,
                },
            },
        };
        var_decl = var_decl_stmt;
    }

    if (self.peek().type == .WHILE) {
        self.advance();
        condition = (try parseExpression(self)) orelse return error.ExpectedExpression;
    }

    if (self.peek().type == .DO) {
        self.advance();
        if (self.peek().type == .LEFT_BRACE) {
            step_expr = (try Parser.block(self, null, .NONE)) orelse return error.ExpectedLeftBrace;
        } else {
            step_expr = (try parseExpression(self)) orelse return error.ExpectedExpression;
        }
    }

    if (self.peek().type == .LEFT_BRACE) {
        const block_stmts = try statement_parser.parseBlockStmt(self);
        const block_expr = try self.allocator.create(ast.Expr);
        block_expr.* = .{
            .base = .{
                .id = ast.generateNodeId(),
                .span = ast.SourceSpan.fromToken(self.previous()),
            },
            .data = .{
                .Block = .{
                    .statements = block_stmts,
                    .value = null,
                },
            },
        };
        body = block_expr;
    } else {
        body = (try parseExpression(self)) orelse return error.ExpectedExpression;
    }

    const loop_expr = try self.allocator.create(ast.Expr);
    loop_expr.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(self.previous()),
        },
        .data = .{ .Loop = .{
            .var_decl = var_decl,
            .condition = condition,
            .step = step_expr,
            .body = body,
        } },
    };
    return loop_expr;
}

pub fn parseIfExpr(self: *Parser, _: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    self.advance();

    const condition = (try parseExpression(self)) orelse return error.ExpectedExpression;

    var then_expr: *ast.Expr = undefined;

    if (self.peek().type == .THEN) {
        self.advance();

        var then_form: Parser.BranchForm = undefined;
        then_expr = (try self.branchBody(
            .{ .allow_implicit_value = false, .lowest_precedence = false },
            &then_form,
        )) orelse {
            condition.deinit(self.allocator);
            self.allocator.destroy(condition);
            return error.ExpectedExpression;
        };
    } else if (self.peek().type == .LEFT_BRACE) {
        then_expr = (try self.liftBlock()) orelse {
            condition.deinit(self.allocator);
            self.allocator.destroy(condition);
            return error.ExpectedExpression;
        };
    } else {
        condition.deinit(self.allocator);
        self.allocator.destroy(condition);
        const location: reporting.Location = .{
            .file = self.current_file,
            .range = .{
                .start_line = self.peek().line,
                .start_col = self.peek().column,
                .end_line = self.peek().line,
                .end_col = self.peek().column,
            },
        };
        self.reporter.reportCompileError(location, ErrorCode.EXPECTED_THEN, "Expected then", .{});
        return error.ExpectedThen;
    }

    var else_expr: ?*ast.Expr = null;
    var implicit_else = false;

    if (self.peek().type == .NEWLINE and self.peekAhead(1).type == .ELSE) {
        self.advance();
    }

    if (self.peek().type == .ELSE) {
        self.advance();
        if (self.peek().type == .IF) {
            // A ladder of `else if` is a chain: each `if` holds the next.
            try self.chainNode();
            else_expr = try parseIfExpr(self, null, .NONE);
        } else {
            var else_form: Parser.BranchForm = undefined;
            else_expr = try self.branchBody(
                .{ .allow_implicit_value = false, .lowest_precedence = true },
                &else_form,
            );
        }

        if (else_expr == null) {
            condition.deinit(self.allocator);
            self.allocator.destroy(condition);
            then_expr.deinit(self.allocator);
            self.allocator.destroy(then_expr);
            return error.ExpectedExpression;
        }
    } else {
        implicit_else = true;
        else_expr = try self.allocator.create(ast.Expr);
        else_expr.?.* = .{
            .base = .{
                .id = ast.generateNodeId(),
                .span = ast.SourceSpan.fromToken(self.peek()),
            },
            .data = .{
                .Literal = .{ .nothing = {} },
            },
        };
    }

    const if_expr = try self.allocator.create(ast.Expr);
    if_expr.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(self.peek()),
        },
        .data = .{
            .If = .{
                .condition = condition,
                .then_branch = then_expr,
                .else_branch = else_expr,
                .implicit_else = implicit_else,
            },
        },
    };
    return if_expr;
}

pub fn returnExpr(self: *Parser, _: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    self.advance();

    var value: ?*ast.Expr = null;

    if (self.peek().type != .NEWLINE and
        self.peek().type != .ELSE and
        self.peek().type != .RIGHT_BRACE and
        self.peek().type != .EOF)
    {
        value = try parseExpression(self);
    }

    const return_expr = try self.allocator.create(ast.Expr);
    return_expr.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(self.previous()),
        },
        .data = .{
            .ReturnExpr = .{
                .value = value,
            },
        },
    };
    return return_expr;
}

pub fn unreachableExpr(self: *Parser, _: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    const keyword = self.peek();
    self.advance();

    const expr = try self.allocator.create(ast.Expr);
    expr.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(keyword),
        },
        .data = .{
            .Unreachable = .{
                .keyword = keyword,
            },
        },
    };
    return expr;
}

pub fn parseBreakExpr(self: *Parser, _: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    self.advance();

    const break_expr = try self.allocator.create(ast.Expr);
    break_expr.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(self.previous()),
        },
        .data = .{
            .Break = {},
        },
    };
    return break_expr;
}
