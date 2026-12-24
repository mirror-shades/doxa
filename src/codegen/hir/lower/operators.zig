//! Arithmetic, comparisons and short-circuit control flow.

const ast = @import("../../../ast/ast.zig");
const errors = @import("../../../utils/errors.zig");
const ErrorCode = errors.ErrorCode;
const ErrorList = errors.ErrorList;
const generator = @import("../generator.zig");
const ir = @import("../register/ir.zig");
const Lowering = generator.Lowering;
const Error = generator.Error;
const HIRType = ir.HIRType;
const ValueId = ir.ValueId;
const lower_expr = @import("../lower_expr.zig");
const strings = @import("strings.zig");

pub fn compareOp(t: anytype) ?ir.CompareOp {
    return switch (t) {
        .EQUALITY => .Eq,
        .BANG_EQUAL => .Ne,
        .LESS => .Lt,
        .GREATER => .Gt,
        .LESS_EQUAL => .Le,
        .GREATER_EQUAL => .Ge,
        else => null,
    };
}

fn arithOp(t: anytype) ?ir.ArithOp {
    return switch (t) {
        .PLUS => .Add,
        .MINUS => .Sub,
        .ASTERISK => .Mul,
        .SLASH => .Div,
        .DOUBLE_SLASH => .IntDiv,
        .MODULO => .Mod,
        .POWER => .Pow,
        .PLUS_WRAP => .WrapAdd,
        .MINUS_WRAP => .WrapSub,
        .ASTERISK_WRAP => .WrapMul,
        else => null,
    };
}

pub fn binary(l: *Lowering, e: *ast.Expr) Error!?ValueId {
    const bin = e.data.Binary;
    if (compareOp(bin.operator.type)) |op| {
        const c = try compare(l, bin, op) orelse return null;
        return try l.define(.{ .tetra_from_cond = .{ .operand = c } }, .Tetra);
    }
    const op = arithOp(bin.operator.type) orelse {
        l.g.report(bin.left.?.base.location(), ErrorCode.UNSUPPORTED_OPERATOR, "Unsupported binary operator: {}", .{bin.operator.type});
        return ErrorList.UnsupportedOperator;
    };
    // Arithmetic computes in the type analysis gave the expression: the
    // operands' common type, or `float` for `/`. `+` of strings and of
    // arrays concatenates; a chain of string `+`s is one concatenation.
    const ty = try l.g.typeOf(e);
    if (op == .Add and ty == .String) return strings.textIn(l, e, try l.arena());
    const lhs = try l.exprAs(bin.left.?, ty) orelse return null;
    const rhs = try l.exprAs(bin.right.?, ty) orelse return null;
    if (op == .Add and ty == .Array) return try l.define(.{ .array_concat = .{ .arena = try l.arena(), .lhs = lhs, .rhs = rhs } }, ty);
    return try l.define(.{ .arith = .{ .op = op, .lhs = lhs, .rhs = rhs } }, ty);
}

/// A comparison, as a `cond`. Numbers compare in their common type; a box
/// compares against a value of one of its members by member and payload.
pub fn compare(l: *Lowering, bin: ast.Binary, op: ir.CompareOp) Error!?ValueId {
    const left = try l.g.typeOf(bin.left.?);
    const right = try l.g.typeOf(bin.right.?);
    if (left.isBoxed() or right.isBoxed()) return boxedCompare(l, bin, op, left, right);
    const common: HIRType = if (left == .Float or right == .Float)
        .Float
    else if (left.isNumeric() and right.isNumeric() and (left == .Int or right == .Int))
        .Int
    else
        left;
    const lhs = try l.exprAs(bin.left.?, common) orelse return null;
    const rhs = try l.exprAs(bin.right.?, common) orelse return null;
    return try l.b.define(.{ .cmp = .{ .op = op, .lhs = lhs, .rhs = rhs } }, .cond);
}

/// `box == value` for a value of an enum or an `int` member of the box: equal
/// when the box holds that member and its payload is the value. A box holding
/// another member is unequal whatever its payload, so `IOError.Denied` never
/// equals `ParseError.Eof` though both are variant 1.
fn boxedCompare(l: *Lowering, bin: ast.Binary, op: ir.CompareOp, left: HIRType, right: HIRType) Error!?ValueId {
    const boxed_on_left = left.isBoxed();
    const boxed = if (boxed_on_left) left else right;
    const member = if (boxed_on_left) right else left;
    const location = bin.left.?.base.location();
    if (member.isBoxed()) {
        l.g.report(location, ErrorCode.TYPE_MISMATCH, "Cannot compare two {s} values directly; narrow one side with 'as' or match first", .{@tagName(left)});
        return ErrorList.TypeMismatch;
    }
    if (op != .Eq and op != .Ne) {
        l.g.report(location, ErrorCode.TYPE_MISMATCH, "Cannot order a {s} value; narrow it with 'as' or match first", .{@tagName(boxed)});
        return ErrorList.TypeMismatch;
    }
    if (member != .Enum and member != .Int) {
        l.g.report(location, ErrorCode.TYPE_MISMATCH, "Cannot compare a union or group value with a {s} directly; narrow it with 'as' or match first", .{@tagName(member)});
        return ErrorList.TypeMismatch;
    }
    const members = try l.g.membersNamed(boxed, member);
    if (members.len == 0) {
        l.g.report(location, ErrorCode.TYPE_MISMATCH, "Cannot compare {s} with {s}: the {s} can never hold that type", .{ @tagName(left), @tagName(right), @tagName(boxed) });
        return ErrorList.TypeMismatch;
    }

    const lhs = try l.expr(bin.left.?) orelse return null;
    const rhs = try l.expr(bin.right.?) orelse return null;
    const box_value = if (boxed_on_left) lhs else rhs;
    const member_value = if (boxed_on_left) rhs else lhs;

    // Another member decides the answer without the payload.
    const holds_block = try l.b.createBlock();
    const join = try l.b.createBlock();
    const answer = try l.b.blockParam(join, .cond);
    const holds = try l.b.define(.{ .member_test = .{ .operand = box_value, .members = members[0..1] } }, .cond);
    const decided = try l.constant(.{ .tetra = if (op == .Eq) .false else .true }, .Tetra);
    const other = try l.b.define(.{ .tetra_holds = .{ .operand = decided } }, .cond);
    try l.b.branch(holds, .{ .block = holds_block }, .{ .block = join, .args = &.{other} });
    try l.b.seal(holds_block);
    l.b.switchTo(holds_block);
    const payload = try l.define(.{ .unbox = .{ .operand = box_value } }, member);
    const equal = try l.b.define(.{ .cmp = .{ .op = op, .lhs = payload, .rhs = member_value } }, .cond);
    try l.b.jump(.{ .block = join, .args = &.{equal} });
    try l.b.seal(join);
    l.b.switchTo(join);
    return answer;
}

pub fn logical(l: *Lowering, e: *ast.Expr, log: ast.Logical) Error!?ValueId {
    const op: ir.TetraOp = switch (log.operator.type) {
        .AND => return shortCircuit(l, log, .@"and"),
        .OR => return shortCircuit(l, log, .@"or"),
        .IFF => .iff,
        .XOR => .xor,
        .NAND => .nand,
        .NOR => .nor,
        .IMPLIES => .implies,
        else => {
            l.g.report(log.left.base.location(), ErrorCode.UNSUPPORTED_OPERATOR, "Unsupported logical operator: {}", .{log.operator.type});
            return ErrorList.UnsupportedOperator;
        },
    };
    _ = e;
    const lhs = try l.expr(log.left) orelse return null;
    const rhs = try l.expr(log.right) orelse return null;
    return try l.define(.{ .tetra_binary = .{ .op = op, .lhs = lhs, .rhs = rhs } }, .Tetra);
}

/// `a and b`: whether `b` holds when `a` does, else `false`; `a or b`:
/// `true` when `a` holds, else whether `b` does. Like every binary tetra
/// operator it reads whether each side holds and answers `true` or `false`
/// (`docs/tetras.md`). The right side runs only when it decides the answer;
/// otherwise the left side's own answer is the result.
fn shortCircuit(l: *Lowering, log: ast.Logical, op: ir.CondOp) Error!?ValueId {
    const left = try lower_expr.cond(l, log.left) orelse return null;
    const rhs_block = try l.b.createBlock();
    const join = try l.b.createBlock();
    const answer = try l.b.blockParam(join, .cond);
    if (op == .@"and") {
        try l.b.branch(left, .{ .block = rhs_block }, .{ .block = join, .args = &.{left} });
    } else {
        try l.b.branch(left, .{ .block = join, .args = &.{left} }, .{ .block = rhs_block });
    }
    try l.b.seal(rhs_block);
    l.b.switchTo(rhs_block);
    if (try lower_expr.cond(l, log.right)) |right| try l.b.jump(.{ .block = join, .args = &.{right} });
    try l.b.seal(join);
    l.b.switchTo(join);
    return try l.define(.{ .tetra_from_cond = .{ .operand = answer } }, .Tetra);
}

pub fn unary(l: *Lowering, e: *ast.Expr, u: ast.Unary) Error!?ValueId {
    const ty = try l.g.typeOf(e);
    switch (u.operator.type) {
        .NOT => {
            const v = try l.expr(u.right.?) orelse return null;
            return try l.define(.{ .tetra_not = .{ .operand = v } }, .Tetra);
        },
        .MINUS => {
            const v = try l.exprAs(u.right.?, ty) orelse return null;
            return try l.define(.{ .neg = .{ .operand = v } }, ty);
        },
        // `-%x` is `0 -% x`.
        .MINUS_WRAP => {
            const v = try l.exprAs(u.right.?, ty) orelse return null;
            const zero = try l.constant(if (ty == .Byte) .{ .byte = 0 } else .{ .int = 0 }, ty);
            return try l.define(.{ .arith = .{ .op = .WrapSub, .lhs = zero, .rhs = v } }, ty);
        },
        .PLUS => return l.exprAs(u.right.?, ty),
        else => {
            l.g.report(ast.SourceSpan.fromToken(u.operator).location, ErrorCode.UNSUPPORTED_OPERATOR, "Unsupported unary operator: {}", .{u.operator.type});
            return ErrorList.UnsupportedOperator;
        },
    }
}
