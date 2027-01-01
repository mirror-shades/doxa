const std = @import("std");
const ast = @import("../ast/ast.zig");
const Parser = @import("./parser.zig").Parser;
const reporting = @import("../utils/reporting.zig");
const Location = reporting.Location;
const errors = @import("../utils/errors.zig");
const ErrorList = errors.ErrorList;
const ErrorCode = errors.ErrorCode;
const token = @import("../types/token.zig");
const declaration_parser = @import("./declaration_parser.zig");
const expression_parser = @import("./expression_parser.zig");
const import_parser = @import("./import_parser.zig");

pub fn parseExpressionStmt(self: *Parser) ErrorList!ast.Stmt {
    const start = self.peek();
    var stmt = try parseExpressionStmtBody(self);
    stmt.base.span = self.spanFrom(start);
    return stmt;
}

fn parseExpressionStmtBody(self: *Parser) ErrorList!ast.Stmt {
    if (self.peek().type == .VAR) {
        return declaration_parser.parseVarDecl(self);
    }

    const start = self.current;
    const expr = try expression_parser.parseExpression(self);

    // A token no expression can start leaves nothing parsed and nothing
    // consumed. Only a blank line or the block's end is an empty statement;
    // anything else is refused here, before `expectEnd`, which accepts any
    // token once the line before it has ended.
    if (expr == null and self.current == start and
        std.mem.indexOfScalar(token.TokenType, &Parser.statement_end, self.peek().type) == null)
    {
        // `reportParseError` says what a reserved word is.
        if (self.peek().type == .RESERVED) return error.ExpectedExpression;
        self.reporter.reportCompileError(self.locationOf(self.peek()), ErrorCode.EXPECTED_EXPRESSION, "Expected a statement, found '{s}'", .{self.peek().lexeme});
        return error.ExpectedExpression;
    }

    try endStatement(self, expr, "the statement");

    return ast.Stmt{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(self.previous()),
        },
        .data = .{
            .Expression = expr,
        },
    };
}

/// An expression that ends at a closing brace: a block, `if`, loop, `match` or
/// peek, or an `as` with a block branch. As a statement it needs no terminator.
fn isBlockLike(e: *const ast.Expr) bool {
    return switch (e.data) {
        .Block, .If, .Loop, .Peek, .Match => true,
        .Cast => |c| (c.then_branch != null and c.then_branch.?.data == .Block) or
            (c.else_branch != null and c.else_branch.?.data == .Block),
        else => false,
    };
}

/// Ends the statement `expr` began, freeing `expr` when it does not end. A
/// block-like statement needs no terminator but takes the line end that
/// follows it, as `expectEnd` does for every other statement. Left behind, that
/// newline would read as an empty statement of its own, and a block whose value
/// is its last statement would find the empty one.
fn endStatement(self: *Parser, expr: ?*ast.Expr, comptime what: []const u8) ErrorList!void {
    if (expr) |e| {
        if (isBlockLike(e)) {
            while (self.peek().type == .NEWLINE) self.advance();
            return;
        }
    }
    self.expectEnd(what, &Parser.statement_end) catch |err| {
        if (expr) |e| {
            e.deinit(self.allocator);
            self.allocator.destroy(e);
        }
        return err;
    };
}

pub fn parseBlockStmt(self: *Parser) ErrorList![]ast.Stmt {
    if (self.peek().type != .LEFT_BRACE) {
        return error.ExpectedLeftBrace;
    }
    try self.enterNesting();
    defer self.leaveNesting();
    const outer = self.beginTree();
    defer self.endTree(outer);
    self.advance();

    var statements = std.array_list.Managed(ast.Stmt).init(self.allocator);
    errdefer {
        for (statements.items) |*stmt| {
            stmt.deinit(self.allocator);
        }
        statements.deinit();
    }

    while (self.peek().type != .RIGHT_BRACE and self.peek().type != .EOF) {
        const pass_start = self.current;
        const stmt = try parseStatement(self);
        try statements.append(stmt);
        try self.expectProgress(pass_start);
    }

    if (self.peek().type != .RIGHT_BRACE) {
        return error.ExpectedRightBrace;
    }
    self.advance();

    try self.growTree(1);
    return statements.toOwnedSlice();
}

pub fn parseReturnStmt(self: *Parser) ErrorList!ast.Stmt {
    if (self.peek().type != .RETURN) {
        return error.UnexpectedToken;
    }
    const return_token = self.peek();
    self.advance();

    var value: ?*ast.Expr = null;
    const type_info = ast.TypeInfo{ .base = .Nothing };

    if (self.peek().type != .NEWLINE and
        self.peek().type != .ELSE and
        self.peek().type != .RIGHT_BRACE and
        self.peek().type != .EOF)
    {
        value = try expression_parser.parseExpression(self);
    }

    // A bare `return` may end a branch or a `match` arm.
    try self.expectEnd("the return", &(Parser.statement_end ++ [_]token.TokenType{ .ELSE, .COMMA }));

    return ast.Stmt{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(return_token),
        },
        .data = .{
            .Return = .{
                .value = value,
                .type_info = type_info,
            },
        },
    };
}

pub fn parseLiftStmt(self: *Parser) ErrorList!ast.Stmt {
    if (self.peek().type != .LIFT) {
        return error.UnexpectedToken;
    }
    self.advance();

    const value = try expression_parser.parseExpression(self) orelse return error.ExpectedExpression;

    try self.expectEnd("the lift", &Parser.statement_end);

    return ast.Stmt{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(self.peek()),
        },
        .data = .{
            .Lift = .{
                .value = value,
            },
        },
    };
}

/// Parse one statement. Every statement spans its own source, first token to
/// last; the forms below build it around one token, and the span is set here.
pub fn parseStatement(self: *Parser) ErrorList!ast.Stmt {
    const start = self.peek();
    var stmt = try parseStatementBody(self);
    stmt.base.span = self.spanFrom(start);
    return stmt;
}

fn parseStatementBody(self: *Parser) ErrorList!ast.Stmt {
    return switch (self.peek().type) {
        .ZIG => declaration_parser.parseZigDecl(self),
        .VAR, .CONST => declaration_parser.parseVarDecl(self),
        .FUNCTION => blk: {
            // Refused later (E2029), but its body may hold another.
            try self.enterNesting();
            defer self.leaveNesting();
            break :blk try declaration_parser.parseFunctionDecl(self);
        },
        .RETURN => parseReturnStmt(self),
        .LIFT => parseLiftStmt(self),
        .CONTINUE => parseContinueStmt(self),
        .BREAK => parseBreakStmt(self),
        .EACH => parseEachStmt(self),
        .DEFER => blk: {
            const defer_token = self.peek();
            self.advance();
            const expr = try expression_parser.parseExpression(self);

            if (expr) |e| {
                try endStatement(self, e, "the defer");

                break :blk ast.Stmt{
                    .base = .{ .id = ast.generateNodeId(), .span = ast.SourceSpan.fromToken(defer_token) },
                    .data = .{ .Defer = e },
                };
            }
            break :blk ast.Stmt{
                .base = .{ .id = ast.generateNodeId(), .span = ast.SourceSpan.fromToken(defer_token) },
                .data = .{ .Expression = null },
            };
        },
        .IMPORT => blk: {
            _ = try import_parser.parseImportStmt(self, false);
            break :blk ast.Stmt{ .base = .{ .id = ast.generateNodeId(), .span = ast.SourceSpan.fromToken(self.peek()) }, .data = .{ .Expression = null } };
        },
        .MODULE => blk: {
            _ = try import_parser.parseModuleStmt(self, false);
            break :blk ast.Stmt{ .base = .{ .id = ast.generateNodeId(), .span = ast.SourceSpan.fromToken(self.peek()) }, .data = .{ .Expression = null } };
        },
        .LEFT_BRACE => blk: {
            const block_expr = if (try Parser.block(self, null, .NONE)) |expr|
                ast.Stmt{ .base = .{
                    .id = ast.generateNodeId(),
                    .span = ast.SourceSpan.fromToken(self.peek()),
                }, .data = .{ .Expression = expr } }
            else
                ast.Stmt{ .base = .{
                    .id = ast.generateNodeId(),
                    .span = ast.SourceSpan.fromToken(self.peek()),
                }, .data = .{ .Expression = null } };
            break :blk block_expr;
        },
        .STRUCT_KEYWORD => if (self.peekAhead(1).type == .LEFT_BRACE)
            try parseStructDeclStmt(self)
        else
            try parseExpressionStmt(self),
        .ENUM_KEYWORD => declaration_parser.parseEnumDecl(self),
        else => try parseExpressionStmt(self),
    };
}

pub fn parseStructDeclStmt(self: *Parser) ErrorList!ast.Stmt {
    try self.enterNesting();
    defer self.leaveNesting();
    const expr = try declaration_parser.parseStructDecl(self, null, .NONE) orelse return error.InvalidExpression;
    return ast.Stmt{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(self.previous()),
        },
        .data = .{
            .Expression = expr,
        },
    };
}

pub fn parseContinueStmt(self: *Parser) ErrorList!ast.Stmt {
    return parseJumpStmt(self, .CONTINUE);
}

pub fn parseBreakStmt(self: *Parser) ErrorList!ast.Stmt {
    return parseJumpStmt(self, .BREAK);
}

/// `break` and `continue` differ only in the statement they build. Either may
/// stand alone as a branch body or a `match` arm, so a following `else` belongs
/// to the enclosing branch, and a following `,` to the next arm, rather than
/// either being a stray token.
fn parseJumpStmt(self: *Parser, comptime kind: token.TokenType) ErrorList!ast.Stmt {
    self.advance();

    if (self.peek().type == .SEMICOLON) {
        self.advance();
    }
    if (self.peek().type != .NEWLINE and
        self.peek().type != .ELSE and
        self.peek().type != .COMMA and
        self.peek().type != .RIGHT_BRACE and
        self.peek().type != .EOF)
    {
        const location = reporting.Location{
            .file = self.current_file,
            .file_uri = self.current_file_uri,
            .range = .{
                .start_line = @intCast(self.peek().line),
                .start_col = self.peek().column,
                .end_line = @intCast(self.peek().line),
                .end_col = self.peek().column + self.peek().lexeme.len,
            },
        };
        self.reporter.reportCompileError(location, ErrorCode.EXPECTED_NEWLINE, "Expected newline", .{});
        return error.ExpectedNewline;
    }
    if (self.peek().type == .NEWLINE) {
        self.advance();
    }

    return ast.Stmt{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(self.peek()),
        },
        .data = switch (kind) {
            .BREAK => .{ .Break = {} },
            .CONTINUE => .{ .Continue = {} },
            else => unreachable,
        },
    };
}

/// A read of the value the loop `loop_id` holds, spanning `of`, its source.
fn held(self: *Parser, loop_id: ast.NodeId, of: *const ast.Expr) ErrorList!*ast.Expr {
    const e = try self.allocator.create(ast.Expr);
    e.* = .{ .base = .{ .id = ast.generateNodeId(), .span = of.base.span }, .data = .{ .Held = loop_id } };
    return e;
}

fn node(self: *Parser, span: ast.SourceSpan, data: ast.Expr.Data) ErrorList!*ast.Expr {
    const e = try self.allocator.create(ast.Expr);
    e.* = .{ .base = .{ .id = ast.generateNodeId(), .span = span }, .data = data };
    return e;
}

fn variableOf(self: *Parser, name: token.Token, span: ast.SourceSpan) ErrorList!*ast.Expr {
    return node(self, span, .{ .Variable = name });
}

fn binary(self: *Parser, span: ast.SourceSpan, op: token.TokenType, spelling: []const u8, left: *ast.Expr, right: *ast.Expr) ErrorList!*ast.Expr {
    const at = span.location.range;
    const operator = token.Token.init(op, spelling, .{ .nothing = {} }, at.start_line, at.start_col, self.current_file, self.current_file_uri);
    return node(self, span, .{ .Binary = .{ .left = left, .operator = operator, .right = right } });
}

/// The declaration `name :: type_info is value`.
fn declare(name: token.Token, type_info: ast.TypeInfo, value: *ast.Expr, span: ast.SourceSpan) ast.Stmt {
    return .{
        .base = .{ .id = ast.generateNodeId(), .span = span },
        .data = .{ .VarDecl = .{ .name = name, .type_info = type_info, .initializer = value, .is_public = false } },
    };
}

pub fn parseEachStmt(self: *Parser) ErrorList!ast.Stmt {
    self.advance();

    const item_name = try self.bindableName("an element");

    var index_name: ?token.Token = null;
    if (self.peek().type == .AT) {
        self.advance();
        index_name = try self.bindableName("an index");
    }

    if (self.peek().type != .IN) {
        return error.ExpectedInKeyword;
    }
    self.advance();
    // `^path`: the body changes the elements through the binding.
    const lent = self.peek().type == .CARET;
    if (lent) self.advance();
    // The loop's own machinery (an unnamed index, its test and step) is
    // placed at what it iterates.
    const iterated = self.peek();

    var array_expr: ?*ast.Expr = null;
    if (self.peek().type == .IDENTIFIER and self.peekAhead(1).type == .LEFT_BRACE) {
        const name = self.peek();
        self.advance();

        const var_expr = try self.allocator.create(ast.Expr);
        var_expr.* = .{
            .base = .{
                .id = ast.generateNodeId(),
                .span = ast.SourceSpan.fromToken(name),
            },
            .data = .{ .Variable = name },
        };
        array_expr = var_expr;
    } else {
        array_expr = try expression_parser.parseExpression(self);
        if (array_expr == null) {
            return error.ExpectedExpression;
        }
    }

    if (self.peek().type != .LEFT_BRACE) {
        return error.ExpectedLeftBrace;
    }
    const body = try parseBlockStmt(self);
    // The loop evaluates what it iterates once (`Loop.over`); its header and
    // body read that value through a `Held` of the loop.
    const loop_id = ast.generateNodeId();

    // The counter is the loop's own: the names the program gave are copies of
    // what it counts, made as each iteration begins, so nothing the body does
    // to them changes which elements it visits.
    var idx_name = token.Token.init(.IDENTIFIER, "__idx", .{ .nothing = {} }, iterated.line, iterated.column, self.current_file, self.current_file_uri);
    idx_name.synthetic = true;

    if (array_expr.?.data == .Range and !lent) {
        const range = array_expr.?.data.Range;
        const span = ast.SourceSpan.fromToken(item_name);
        // for idx is start while idx <= end do idx += 1 { var item is idx; <body> }
        // The step runs only below the end (`Loop.range`), which may be the
        // last `int` there is.
        var first = range.start;
        var start_name = token.Token.init(.IDENTIFIER, "__start", .{ .nothing = {} }, iterated.line, iterated.column, self.current_file, self.current_file_uri);
        start_name.synthetic = true;
        if (index_name != null) first = try variableOf(self, start_name, span);

        const counter = try self.allocator.create(ast.Stmt);
        counter.* = declare(idx_name, .{ .base = .Int }, first, ast.SourceSpan.fromToken(idx_name));
        const one = try node(self, span, .{ .Literal = .{ .int = 1 } });
        const next = try binary(self, span, .PLUS, "+", try variableOf(self, idx_name, span), one);

        var statements: std.ArrayListUnmanaged(ast.Stmt) = .empty;
        try statements.append(self.allocator, declare(item_name, .{ .base = .Int }, try variableOf(self, idx_name, span), span));
        if (index_name) |name| {
            const place = ast.SourceSpan.fromToken(name);
            const index = try binary(self, place, .MINUS, "-", try variableOf(self, idx_name, place), try variableOf(self, start_name, place));
            try statements.append(self.allocator, declare(name, .{ .base = .Int, .is_mutable = false }, index, place));
        }
        try statements.appendSlice(self.allocator, body);

        const loop_expr = try self.allocator.create(ast.Expr);
        loop_expr.* = .{ .base = .{ .id = loop_id, .span = span }, .data = .{ .Loop = .{
            .var_decl = counter,
            .condition = try binary(self, span, .LESS_EQUAL, "<=", try variableOf(self, idx_name, span), try held(self, loop_id, range.end)),
            .step = try node(self, span, .{ .Assignment = .{ .name = idx_name, .value = next } }),
            .body = try node(self, span, .{ .Block = .{ .statements = try statements.toOwnedSlice(self.allocator), .value = null } }),
            .over = range.end,
            .range = true,
        } } };
        const loop: ast.Stmt = .{ .base = .{ .id = ast.generateNodeId(), .span = span }, .data = .{ .Expression = loop_expr } };
        if (index_name == null) return loop;
        // The index counts from the start, which is evaluated once.
        const around = try self.allocator.alloc(ast.Stmt, 2);
        around[0] = declare(start_name, .{ .base = .Int, .is_mutable = false }, range.start, span);
        around[1] = loop;
        return .{ .base = .{ .id = ast.generateNodeId(), .span = span }, .data = .{ .Expression = try node(self, span, .{ .Block = .{ .statements = around, .value = null } }) } };
    }

    // Create ForEach expression
    // Desugar foreach into Loop (init; cond; body; step)
    // for idx is 0; while idx < length(array); step idx += 1 { item is array[idx]; <body> }
    const idx_type = ast.TypeInfo{ .base = .Int };
    const zero_expr = try self.allocator.create(ast.Expr);
    zero_expr.* = .{ .base = .{ .id = ast.generateNodeId(), .span = ast.SourceSpan.fromToken(idx_name) }, .data = .{ .Literal = .{ .int = 0 } } };
    const init_stmt = try self.allocator.create(ast.Stmt);
    init_stmt.* = .{ .base = .{ .id = ast.generateNodeId(), .span = ast.SourceSpan.fromToken(idx_name) }, .data = .{ .VarDecl = .{ .name = idx_name, .type_info = idx_type, .initializer = zero_expr, .is_public = false } } };

    const load_idx = try self.allocator.create(ast.Expr);
    load_idx.* = .{ .base = .{ .id = ast.generateNodeId(), .span = ast.SourceSpan.fromToken(idx_name) }, .data = .{ .Variable = idx_name } };

    const length_method = token.Token.init(.LENGTH, "length", .{ .nothing = {} }, idx_name.line, idx_name.column, self.current_file, self.current_file_uri);
    const len_expr = try self.allocator.create(ast.Expr);
    len_expr.* = .{ .base = .{ .id = ast.generateNodeId(), .span = ast.SourceSpan.fromToken(idx_name) }, .data = .{ .InternalCall = .{ .receiver = try held(self, loop_id, array_expr.?), .method = length_method, .arguments = &[_]*ast.Expr{} } } };

    const cond_expr = try self.allocator.create(ast.Expr);
    cond_expr.* = .{ .base = .{ .id = ast.generateNodeId(), .span = ast.SourceSpan.fromToken(idx_name) }, .data = .{ .Binary = .{ .left = load_idx, .operator = token.Token.init(.LESS, "<", .{ .nothing = {} }, idx_name.line, idx_name.column, self.current_file, self.current_file_uri), .right = len_expr } } };

    const one_expr = try self.allocator.create(ast.Expr);
    one_expr.* = .{ .base = .{ .id = ast.generateNodeId(), .span = ast.SourceSpan.fromToken(idx_name) }, .data = .{ .Literal = .{ .int = 1 } } };
    const left_idx2 = try self.allocator.create(ast.Expr);
    left_idx2.* = .{ .base = .{ .id = ast.generateNodeId(), .span = ast.SourceSpan.fromToken(idx_name) }, .data = .{ .Variable = idx_name } };
    const add_expr = try self.allocator.create(ast.Expr);
    add_expr.* = .{ .base = .{ .id = ast.generateNodeId(), .span = ast.SourceSpan.fromToken(idx_name) }, .data = .{ .Binary = .{ .left = left_idx2, .operator = token.Token.init(.PLUS, "+", .{ .nothing = {} }, idx_name.line, idx_name.column, self.current_file, self.current_file_uri), .right = one_expr } } };
    const step_expr = try self.allocator.create(ast.Expr);
    step_expr.* = .{ .base = .{ .id = ast.generateNodeId(), .span = ast.SourceSpan.fromToken(idx_name) }, .data = .{ .Assignment = .{ .name = idx_name, .value = add_expr } } };

    const element_idx = try self.allocator.create(ast.Expr);
    element_idx.* = .{ .base = .{ .id = ast.generateNodeId(), .span = ast.SourceSpan.fromToken(idx_name) }, .data = .{ .Variable = idx_name } };
    const arr_index_left = try self.allocator.create(ast.Expr);
    arr_index_left.* = .{ .base = .{ .id = ast.generateNodeId(), .span = ast.SourceSpan.fromToken(item_name) }, .data = .{ .Index = .{ .array = try held(self, loop_id, array_expr.?), .index = element_idx } } };
    const item_assign = try self.allocator.create(ast.Stmt);

    const item_type = ast.TypeInfo{ .base = .Nothing, .is_mutable = true };

    item_assign.* = .{ .base = .{ .id = ast.generateNodeId(), .span = ast.SourceSpan.fromToken(item_name) }, .data = .{ .VarDecl = .{ .name = item_name, .type_info = item_type, .initializer = arr_index_left, .is_public = false, .place = lent } } };

    var statements: std.ArrayListUnmanaged(ast.Stmt) = .empty;
    try statements.append(self.allocator, item_assign.*);
    if (index_name) |name| {
        const place = ast.SourceSpan.fromToken(name);
        try statements.append(self.allocator, declare(name, .{ .base = .Int, .is_mutable = false }, try variableOf(self, idx_name, place), place));
    }
    try statements.appendSlice(self.allocator, body);
    const new_body = try statements.toOwnedSlice(self.allocator);

    const block_expr = try self.allocator.create(ast.Expr);
    block_expr.* = .{ .base = .{ .id = ast.generateNodeId(), .span = ast.SourceSpan.fromToken(item_name) }, .data = .{ .Block = .{ .statements = new_body, .value = null } } };

    const loop_expr = try self.allocator.create(ast.Expr);
    loop_expr.* = .{ .base = .{ .id = loop_id, .span = ast.SourceSpan.fromToken(item_name) }, .data = .{ .Loop = .{ .var_decl = init_stmt, .condition = cond_expr, .step = step_expr, .body = block_expr, .over = array_expr.?, .lent = lent } } };

    return ast.Stmt{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(self.previous()),
        },
        .data = .{
            .Expression = loop_expr,
        },
    };
}
