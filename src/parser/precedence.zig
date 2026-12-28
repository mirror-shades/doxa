const match_parser = @import("match_parser.zig");
const control_parser = @import("control_parser.zig");
const std = @import("std");
const token = @import("../types/token.zig");
const Parser = @import("./parser.zig").Parser;
const expr_parser = @import("./expression_parser.zig");
const decl_parser = @import("./declaration_parser.zig");
const quantifier_parser = @import("./quantifier_parser.zig");
const ast = @import("../ast/ast.zig");
const errors = @import("../utils/errors.zig");
const ErrorList = errors.ErrorList;

const unary = expr_parser.unary;
const binary = expr_parser.binary;
const literal = expr_parser.literal;
const grouping = expr_parser.grouping;
const parseArrayLiteral = expr_parser.parseArrayLiteral;
const call = Parser.call;
const index = Parser.index;
const variable = expr_parser.variable;
const assignment = Parser.assignment;
const fieldAccess = Parser.fieldAccess;
const print = Parser.print;
const braceExpr = expr_parser.braceExpr;
const structLiteralExpr = expr_parser.structLiteralExpr;

const parseStructDecl = decl_parser.parseStructDecl;
const enumDeclPrefix = decl_parser.enumDeclPrefix;
const enumMember = Parser.enumMember;

const parseIfExpr = control_parser.parseIfExpr;
const whileExpr = control_parser.whileExpr;
const forExpr = control_parser.forExpr;
const parseMatchExpr = match_parser.parseMatchExpr;
const returnExpr = control_parser.returnExpr;
const parseBreakExpr = control_parser.parseBreakExpr;
const unreachableExpr = control_parser.unreachableExpr;

const typeofExpr = expr_parser.typeofExpr;
const lengthofExpr = expr_parser.lengthofExpr;
const internalCallExpr = Parser.internalCallExpr;

const existentialQuantifier = quantifier_parser.existentialQuantifier;
const universalQuantifier = quantifier_parser.universalQuantifier;
const inOperator = quantifier_parser.inOperator;

pub const ParseFn = *const fn (*Parser, ?*ast.Expr, Precedence) ErrorList!?*ast.Expr;

pub const Associativity = enum {
    LEFT,
    RIGHT,
    NONE,
};

pub const Precedence = enum(u8) {
    NONE = 0,
    ASSIGNMENT = 2, // =
    OR = 4, // or
    AND = 6, // and
    XOR = 8, // xor
    NAND = 10, // ↑
    NOR = 12, // ↓
    IFF = 14, // iff
    IMPLIES = 16, // →
    EQUALITY = 18, // == !=
    COMPARISON = 20, // < > <= >=
    QUANTIFIER = 22, // ∃ ∀
    TERM = 24, // + -
    FACTOR = 26, // * / % (higher than TERM)
    EXPONENT = 28, // ** (higher than FACTOR)
    UNARY = 30, // ! -
    CALL = 32, // . () []
    PRIMARY = 34,
};

pub const ParseRule = struct {
    prefix: ?ParseFn = null,
    infix: ?ParseFn = null,
    precedence: Precedence = .NONE,
    associativity: ?Associativity = .LEFT,
};

pub const rules = blk: {
    var r = std.EnumArray(token.TokenType, ParseRule).initFill(ParseRule{});

    // Binary operators
    r.set(.PLUS, .{ .prefix = unary, .infix = binary, .precedence = .TERM });
    r.set(.MINUS, .{ .prefix = unary, .infix = binary, .precedence = .TERM });
    r.set(.ASTERISK, .{ .infix = binary, .precedence = .FACTOR });
    // Wrapping arithmetic (`docs/math.md`): `-%x` negates with wrapping.
    r.set(.PLUS_WRAP, .{ .infix = binary, .precedence = .TERM });
    r.set(.MINUS_WRAP, .{ .prefix = unary, .infix = binary, .precedence = .TERM });
    r.set(.ASTERISK_WRAP, .{ .infix = binary, .precedence = .FACTOR });
    r.set(.SLASH, .{ .infix = binary, .precedence = .FACTOR });
    r.set(.DOUBLE_SLASH, .{ .infix = binary, .precedence = .FACTOR });
    r.set(.MODULO, .{ .infix = binary, .precedence = .FACTOR });
    r.set(.POWER, .{ .infix = binary, .precedence = .EXPONENT, .associativity = .RIGHT }); // Right associative for exponentiation

    // Add compound assignment operators
    r.set(.PLUS_EQUAL, .{ .infix = compoundAssignment, .precedence = .ASSIGNMENT, .associativity = .RIGHT });
    r.set(.MINUS_EQUAL, .{ .infix = compoundAssignment, .precedence = .ASSIGNMENT, .associativity = .RIGHT });
    r.set(.POWER_EQUAL, .{ .infix = compoundAssignment, .precedence = .ASSIGNMENT, .associativity = .RIGHT });
    r.set(.ASTERISK_EQUAL, .{ .infix = compoundAssignment, .precedence = .ASSIGNMENT, .associativity = .RIGHT });
    r.set(.PLUS_WRAP_EQUAL, .{ .infix = compoundAssignment, .precedence = .ASSIGNMENT, .associativity = .RIGHT });
    r.set(.MINUS_WRAP_EQUAL, .{ .infix = compoundAssignment, .precedence = .ASSIGNMENT, .associativity = .RIGHT });
    r.set(.ASTERISK_WRAP_EQUAL, .{ .infix = compoundAssignment, .precedence = .ASSIGNMENT, .associativity = .RIGHT });
    r.set(.SLASH_EQUAL, .{ .infix = compoundAssignment, .precedence = .ASSIGNMENT, .associativity = .RIGHT });
    r.set(.DOUBLE_SLASH_EQUAL, .{ .infix = compoundAssignment, .precedence = .ASSIGNMENT, .associativity = .RIGHT });
    r.set(.MODULO_EQUAL, .{ .infix = compoundAssignment, .precedence = .ASSIGNMENT, .associativity = .RIGHT });

    // Comparison operators
    r.set(.EQUALITY, .{ .infix = binary, .precedence = .EQUALITY });
    r.set(.BANG_EQUAL, .{ .infix = binary, .precedence = .EQUALITY });
    r.set(.LESS, .{ .infix = binary, .precedence = .COMPARISON });
    r.set(.LESS_EQUAL, .{ .infix = binary, .precedence = .COMPARISON });
    r.set(.GREATER, .{ .infix = binary, .precedence = .COMPARISON });
    r.set(.GREATER_EQUAL, .{ .infix = binary, .precedence = .COMPARISON });

    // Logical operators
    r.set(.AND, .{ .infix = logical, .precedence = .AND });
    r.set(.OR, .{ .infix = logical, .precedence = .OR });
    r.set(.NAND, .{ .infix = logical, .precedence = .NAND });
    r.set(.NOR, .{ .infix = logical, .precedence = .NOR });
    r.set(.XOR, .{ .infix = logical, .precedence = .XOR });
    r.set(.IFF, .{ .infix = logical, .precedence = .IFF });
    r.set(.NOT, .{ .prefix = unary, .precedence = .UNARY });
    r.set(.NOT_PARADOXICAL, .{ .prefix = unary, .precedence = .UNARY });
    r.set(.BANG, .{ .prefix = unary, .precedence = .UNARY });
    r.set(.IMPLIES, .{ .infix = logical, .precedence = .IMPLIES });

    // Literals
    r.set(.INT, .{ .prefix = literal });
    r.set(.BYTE, .{ .prefix = literal });
    r.set(.FLOAT, .{ .prefix = literal });
    r.set(.STRING, .{ .prefix = literal });
    r.set(.LOGIC, .{ .prefix = literal });
    r.set(.NOTHING, .{ .prefix = literal });

    // Grouping
    r.set(.LEFT_PAREN, .{ .prefix = grouping, .infix = call, .precedence = .CALL });
    r.set(.LEFT_BRACKET, .{ .prefix = parseArrayLiteral, .infix = index, .precedence = .CALL });

    // Variables and assignment
    r.set(.VAR, .{ .prefix = variable });
    r.set(.CONST, .{ .prefix = variable });
    r.set(.IDENTIFIER, .{ .prefix = variable });
    r.set(.STRUCT_INSTANCE, .{ .prefix = structLiteralExpr });
    r.set(.THIS, .{ .prefix = variable });
    r.set(.ASSIGN, .{ .infix = assignment, .precedence = .ASSIGNMENT, .associativity = .RIGHT });

    // Control flow
    r.set(.IF, .{ .prefix = parseIfExpr });
    r.set(.RETURN, .{ .prefix = returnExpr });
    r.set(.UNREACHABLE, .{ .prefix = unreachableExpr });
    r.set(.BREAK, .{ .prefix = parseBreakExpr });

    // Blocks
    r.set(.LEFT_BRACE, .{
        .prefix = braceExpr,
        .precedence = .NONE,
    });

    // Add function declaration support
    r.set(.FUNCTION, .{ .prefix = null }); // Function declarations are handled as statements, not expressions

    r.set(.PEEK, .{ .infix = peekValue, .precedence = .CALL });

    // Add loop support (unified Loop is produced by these parsers)
    r.set(.WHILE, .{ .prefix = whileExpr });
    r.set(.DO, .{ .prefix = control_parser.doExpr });
    r.set(.FOR, .{ .prefix = forExpr });

    // Add struct declaration rule in the rules block
    r.set(.STRUCT_KEYWORD, .{ .prefix = parseStructDecl });

    // Add quantifier operators
    r.set(.EXISTS, .{ .prefix = existentialQuantifier, .precedence = .QUANTIFIER });
    r.set(.FORALL, .{ .prefix = universalQuantifier, .precedence = .QUANTIFIER });

    // Add 'in' keyword support for quantifiers
    r.set(.IN, .{ .infix = inOperator, .precedence = .TERM });

    // Add range operator support
    r.set(.RANGE, .{ .infix = rangeExpr, .precedence = .TERM });

    // Add enum declaration support using the wrapper
    r.set(.ENUM_KEYWORD, .{ .prefix = enumDeclPrefix });

    // Add dot prefix rule for enum member access
    r.set(.DOT, .{ .prefix = enumMember, .infix = fieldAccess, .precedence = .CALL });

    // Add match expression support
    r.set(.MATCH, .{ .prefix = parseMatchExpr });

    // Add @methods generic handler
    r.set(.TYPE, .{ .prefix = internalCallExpr, .precedence = .CALL });
    r.set(.LENGTH, .{ .prefix = internalCallExpr, .precedence = .CALL });
    r.set(.SLICE, .{ .prefix = internalCallExpr, .precedence = .CALL });

    // Array / collection ops
    r.set(.PUSH, .{ .prefix = internalCallExpr, .precedence = .CALL });
    r.set(.POP, .{ .prefix = internalCallExpr, .precedence = .CALL });
    r.set(.INSERT, .{ .prefix = internalCallExpr, .precedence = .CALL });
    r.set(.REMOVE, .{ .prefix = internalCallExpr, .precedence = .CALL });
    r.set(.CLEAR, .{ .prefix = internalCallExpr, .precedence = .CALL });
    r.set(.FIND, .{ .prefix = internalCallExpr, .precedence = .CALL });

    // Type conversions
    r.set(.TOSTRING, .{ .prefix = internalCallExpr, .precedence = .CALL });
    r.set(.TOINT, .{ .prefix = internalCallExpr, .precedence = .CALL });
    r.set(.TOFLOAT, .{ .prefix = internalCallExpr, .precedence = .CALL });
    r.set(.TOBYTE, .{ .prefix = internalCallExpr, .precedence = .CALL });
    r.set(.PACK, .{ .prefix = internalCallExpr, .precedence = .CALL });
    r.set(.UNPACK, .{ .prefix = internalCallExpr, .precedence = .CALL });

    // Numbers
    r.set(.MIN, .{ .prefix = internalCallExpr, .precedence = .CALL });
    r.set(.MAX, .{ .prefix = internalCallExpr, .precedence = .CALL });
    r.set(.FLOOR, .{ .prefix = internalCallExpr, .precedence = .CALL });

    // I/O
    r.set(.PRINT, .{ .prefix = internalCallExpr, .precedence = .CALL });

    // Control flow
    r.set(.ASSERT, .{ .prefix = internalCallExpr, .precedence = .CALL });
    r.set(.PANIC, .{ .prefix = internalCallExpr, .precedence = .CALL });
    r.set(.EXIT, .{ .prefix = internalCallExpr, .precedence = .CALL });
    r.set(.STD, .{ .prefix = internalCallExpr, .precedence = .CALL });

    // Add cast operator support
    r.set(.AS, .{ .infix = expr_parser.castExpr, .precedence = .CALL });

    // Add field access support
    r.set(.FIELD_ACCESS, .{ .prefix = variable, .precedence = .PRIMARY });

    // Add field access support
    r.set(.FIELD_ACCESS, .{ .prefix = variable, .precedence = .PRIMARY });

    break :blk r;
};

pub fn getRule(token_type: token.TokenType) ParseRule {
    return rules.get(token_type);
}

/// Parse an expression of at least `precedence_level`. Every node it returns
/// spans its own source, first token to last: the rules build a node around
/// one token (an operator, a keyword), and the span is set here, once.
pub fn parsePrecedence(self: *Parser, precedence_level: Precedence) ErrorList!?*ast.Expr {
    try self.enterNesting();
    defer self.leaveNesting();
    const outer = self.beginTree();
    defer self.endTree(outer);
    const current_token = self.peek();
    const prefix_rule = getRule(current_token.type).prefix;

    if (prefix_rule == null) {
        return null;
    }

    var left = try prefix_rule.?(self, null, precedence_level) orelse return null;
    left.base.span = self.spanFrom(current_token);
    errdefer {
        left.deinit(self.allocator);
        self.allocator.destroy(left);
    }
    try self.growTree(1 + self.chained);

    while (true) {
        const next_rule = getRule(self.peek().type);

        if (next_rule.infix == null) {
            break;
        }

        const rule_precedence = next_rule.precedence;

        if (@intFromEnum(rule_precedence) < @intFromEnum(precedence_level)) {
            break;
        }

        if (self.peek().type != .LEFT_PAREN and self.peek().type != .LEFT_BRACKET) {
            self.advance();
        }

        var new_precedence = rule_precedence;
        if (next_rule.associativity != .RIGHT and rule_precedence != .PRIMARY) {
            const current_level = @intFromEnum(rule_precedence);
            const next_level = current_level + 2;
            if (next_level > @intFromEnum(Precedence.PRIMARY)) {
                new_precedence = Precedence.PRIMARY;
            } else {
                new_precedence = @as(Precedence, @enumFromInt(next_level));
            }
        }

        // The operands sit side by side under the new node.
        const left_height = self.height;
        self.height = 0;
        self.chained = 0;
        left = try next_rule.infix.?(self, left, new_precedence) orelse {
            left.deinit(self.allocator);
            self.allocator.destroy(left);
            return null;
        };
        left.base.span = self.spanFrom(current_token);
        self.height = @max(self.height, left_height);
        try self.growTree(1 + self.chained);
    }

    return left;
}

/// `target op= value`: a `CompoundAssign` that evaluates the target's place
/// once, then stores `target op value` into it. The operation's left operand
/// is a `Held` of the node, the target's current value, so a target with an
/// effect (`a[k()] += 1`) runs it once, and the operation is typed and lowered
/// as the `Binary` it spells.
fn compoundAssignment(self: *Parser, left: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    const target = left orelse return error.InvalidAssignmentTarget;
    switch (target.data) {
        .Variable, .Index, .FieldAccess => {},
        else => return error.InvalidAssignmentTarget,
    }
    const operator = self.tokens[self.current - 1];
    const value = try parsePrecedence(self, .ASSIGNMENT) orelse return error.ExpectedExpression;

    // `parsePrecedence` gives both operands their spans: the operation, and
    // the store of it, run from the target to the value.
    const span = ast.SourceSpan.merge(target.base.span.?, value.base.span.?);
    const id = ast.generateNodeId();

    const current = try self.allocator.create(ast.Expr);
    current.* = .{ .base = .{ .id = ast.generateNodeId(), .span = target.base.span }, .data = .{ .Held = id } };

    const operation = try self.allocator.create(ast.Expr);
    operation.* = .{
        .base = .{ .id = ast.generateNodeId(), .span = span },
        .data = .{
            .Binary = .{
                .left = current,
                .operator = .{
                    .type = switch (operator.type) {
                        .PLUS_EQUAL => .PLUS,
                        .MINUS_EQUAL => .MINUS,
                        .POWER_EQUAL => .POWER,
                        .ASTERISK_EQUAL => .ASTERISK,
                        .PLUS_WRAP_EQUAL => .PLUS_WRAP,
                        .MINUS_WRAP_EQUAL => .MINUS_WRAP,
                        .ASTERISK_WRAP_EQUAL => .ASTERISK_WRAP,
                        .SLASH_EQUAL => .SLASH,
                        .DOUBLE_SLASH_EQUAL => .DOUBLE_SLASH,
                        .MODULO_EQUAL => .MODULO,
                        else => unreachable, // only these tokens dispatch here
                    },
                    .lexeme = operator.lexeme,
                    .literal = operator.literal,
                    .line = operator.line,
                    .column = operator.column,
                    .file = operator.file,
                    .file_uri = operator.file_uri,
                },
                .right = value,
            },
        },
    };

    const store = try self.allocator.create(ast.Expr);
    store.* = .{ .base = .{ .id = id, .span = span }, .data = .{ .CompoundAssign = .{ .target = target, .operation = operation } } };
    return store;
}

fn logical(self: *Parser, left: ?*ast.Expr, precedence: Precedence) ErrorList!?*ast.Expr {
    const operator = self.tokens[self.current - 1];
    const right = try parsePrecedence(self, precedence) orelse return error.ExpectedExpression;
    const logical_expr = try self.allocator.create(ast.Expr);
    logical_expr.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(operator),
        },
        .data = .{
            .Logical = .{
                .left = left.?,
                .operator = operator,
                .right = right,
            },
        },
    };
    return logical_expr;
}

fn peekValue(self: *Parser, left: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    if (left == null) return error.ExpectedLeftOperand;

    var name_token: ?[]const u8 = null;
    if (left.?.data == .Variable) {
        name_token = left.?.data.Variable.lexeme;
    }

    const qm_token = self.previous();

    const peek_expr = try self.allocator.create(ast.Expr);
    peek_expr.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = .{
                .location = .{
                    .file = qm_token.file,
                    .range = .{
                        .start_line = @intCast(qm_token.line),
                        .start_col = qm_token.column,
                        .end_line = @intCast(qm_token.line),
                        .end_col = qm_token.column + qm_token.lexeme.len,
                    },
                },
            },
        },
        .data = .{
            .Peek = .{
                .expr = left.?,
                .location = .{
                    .file = qm_token.file,
                    .range = .{
                        .start_line = @intCast(qm_token.line),
                        .start_col = qm_token.column,
                        .end_line = @intCast(qm_token.line),
                        .end_col = qm_token.column + qm_token.lexeme.len,
                    },
                },
                .variable_name = name_token,
            },
        },
    };

    return peek_expr;
}

fn rangeExpr(self: *Parser, left: ?*ast.Expr, _: Precedence) ErrorList!?*ast.Expr {
    if (left == null) return error.ExpectedLeftOperand;

    const operator = self.tokens[self.current - 1];
    const right = try parsePrecedence(self, .TERM) orelse return error.ExpectedRightOperand;

    const range_expr = try self.allocator.create(ast.Expr);
    range_expr.* = .{
        .base = .{
            .id = ast.generateNodeId(),
            .span = ast.SourceSpan.fromToken(operator),
        },
        .data = .{
            .Range = .{
                .start = left.?,
                .end = right,
            },
        },
    };

    return range_expr;
}
