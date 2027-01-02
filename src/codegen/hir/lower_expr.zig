//! Expression dispatch and leaf values. A null result means control left the expression.

const std = @import("std");
const ast = @import("../../ast/ast.zig");
const errors = @import("../../utils/errors.zig");
const ErrorCode = errors.ErrorCode;
const ErrorList = errors.ErrorList;
const generator = @import("generator.zig");
const lower_control = @import("lower_control.zig");
const ir = @import("register/ir.zig");
const Lowering = generator.Lowering;
const Error = generator.Error;
const HIRType = ir.HIRType;
const ValueId = ir.ValueId;
const strings = @import("lower/strings.zig");
const operators = @import("lower/operators.zig");
const assignments = @import("lower/assignments.zig");
const arrays = @import("lower/arrays.zig");
const structs = @import("lower/structs.zig");
const calls = @import("lower/calls.zig");
const intrinsics = @import("lower/intrinsics.zig");
const reflection = @import("lower/reflection.zig");
const patterns = @import("lower/patterns.zig");

pub const textIn = strings.textIn;
pub const isStringSum = strings.isStringSum;
pub const arrayLiteralIn = arrays.arrayLiteralIn;
pub const FieldSlot = structs.FieldSlot;
pub const fieldSlot = structs.fieldSlot;
pub const structLiteralIn = structs.structLiteralIn;
pub const callDoxa = calls.callDoxa;
pub const displayName = reflection.displayName;

/// Lower `e`; null when control leaves it.
pub fn expr(l: *Lowering, e: *ast.Expr) Error!?ValueId {
    if (l.pinned.get(e.base.id)) |value| return value;
    const saved = try l.enter(e.base.location());
    defer l.leave(saved);

    return switch (e.data) {
        .Literal => |lit| literal(l, e, lit),
        .InterpolatedString => strings.interpolated(l, e),
        .Variable => readName(l, e),
        .Grouping => |inner| if (inner) |g| expr(l, g) else try l.nothing(),
        .EnumMember => |member| enumConstant(l, e, member),
        .This => l.this.?,

        .Binary => operators.binary(l, e),
        .Logical => |log| operators.logical(l, e, log),
        .Unary => |u| operators.unary(l, e, u),

        .If => lower_control.ifExpr(l, e, true),
        .Match => lower_control.matchExpr(l, e, true),
        .Loop => lower_control.loop(l, e),
        .Block => lower_control.blockExpr(l, e, true),
        .ReturnExpr => |r| lower_control.returnFrom(l, r.value),
        .Unreachable => lower_control.unreachableAt(l),
        .Cast => lower_control.cast(l, e, true),
        .ForAll => |q| lower_control.quantifier(l, q.variable, q.array, q.condition, q.storage, .forall),
        .Exists => |q| lower_control.quantifier(l, q.variable, q.array, q.condition, q.storage, .exists),
        .Break => lower_control.breakLoop(l),
        .Assert => |a| lower_control.assert(l, a.condition, a.message, a.location),

        .Array => arrays.arrayLiteral(l, e),
        .Index => arrays.index(l, e),
        .IndexAssign => |a| arrays.indexAssign(l, a.array, a.index, a.value),
        .Range => |r| arrays.range(l, e, r.start, r.end),

        .FunctionCall => calls.functionCall(l, e),
        .InternalCall => intrinsics.internalCall(l, e),

        .StructLiteral => structs.structLiteral(l, e),
        .FieldAccess => |fa| structs.fieldAccess(l, e, fa),
        .FieldAssignment => |fa| structs.fieldAssignment(l, fa.object, fa.field, fa.value),
        // Type declarations are compile time only: analysis registered them.
        .StructDecl, .EnumDecl, .GroupDecl => try l.nothing(),

        .Assignment => assignments.assignment(l, e),
        .CompoundAssign => assignments.compoundAssign(l, e),
        .Held => |owner| l.held.get(owner).?,
        .Peek => |p| reflection.peek(l, e.base.id, p.expr, p.location),
        // A default argument is replaced at its call; type-position
        // expressions never reach a value context the analyzer accepts.
        .DefaultArgPlaceholder, .TypeExpr => unexpected(l, e),
    };
}

pub fn unexpected(l: *Lowering, e: *ast.Expr) Error!?ValueId {
    const location = e.base.location();
    l.g.reporter.reportInternal(
        "the {s} expression at {s}:{d}:{d} reached lowering. This is a compiler bug, not an error in the program",
        .{ @tagName(std.meta.activeTag(e.data)), location.file, location.range.start_line, location.range.start_col },
        @src(),
    );
    return ErrorList.UnsupportedFunctionCallType;
}

/// Lower `e` as a branch condition: a comparison yields its `cond` directly;
/// any other tetra holds when it is `true` or `both` (`docs/tetras.md`).
pub fn cond(l: *Lowering, e: *ast.Expr) Error!?ValueId {
    const saved = try l.enter(e.base.location());
    defer l.leave(saved);
    switch (e.data) {
        .Binary => |bin| if (operators.compareOp(bin.operator.type)) |op| return operators.compare(l, bin, op),
        .Grouping => |inner| if (inner) |g| return cond(l, g),
        else => {},
    }
    const v = try expr(l, e) orelse return null;
    return try l.b.define(.{ .tetra_holds = .{ .operand = v } }, .cond);
}

/// The value of an expression whose analyzed type is `nothing`, or `v`
/// brought to the analyzed type.
pub fn result(l: *Lowering, e: *ast.Expr, v: ValueId, ty: HIRType) Error!ValueId {
    const want = try l.g.typeOf(e);
    if (want == .Nothing) return l.nothing();
    return l.convert(v, ty, want);
}

// ── Leaves ──

fn literal(l: *Lowering, e: *ast.Expr, lit: ast.TokenLiteral) Error!?ValueId {
    const c = literalConstant(lit) orelse return unexpected(l, e);
    const v = try l.constant(c.c, c.ty);
    return try l.convert(v, c.ty, try l.g.typeOf(e));
}

pub fn tetra(t: @import("../../types/types.zig").Tetra) ir.Tetra {
    return switch (t) {
        .false => .false,
        .true => .true,
        .both => .both,
        .neither => .neither,
    };
}

/// A literal pattern or quantifier comparand: its constant and type.
pub fn literalConstant(lit: ast.TokenLiteral) ?struct { c: ir.Constant, ty: HIRType } {
    return switch (lit) {
        .int => |v| .{ .c = .{ .int = v }, .ty = .Int },
        .float => |v| .{ .c = .{ .float = v }, .ty = .Float },
        .byte => |v| .{ .c = .{ .byte = v }, .ty = .Byte },
        .string => |v| .{ .c = .{ .string = v }, .ty = .String },
        .tetra => |v| .{ .c = .{ .tetra = tetra(v) }, .ty = .Tetra },
        .nothing => .{ .c = .nothing, .ty = .Nothing },
        .array => null,
        .template => unreachable, // the parser makes it an InterpolatedString
    };
}

/// Read the name at `e`: its storage, read as what the name denotes there —
/// the member a narrowing view proved, or the storage itself.
pub fn readName(l: *Lowering, e: *ast.Expr) Error!?ValueId {
    const target = try l.g.storeTarget(&e.base);
    // A function's own name, or a `const` bound to it, is that function:
    // the declaration stores nothing to read.
    const named = l.g.semantic.resolutionOf(e) orelse l.g.semantic.functionAliasOf(target.storage);
    if (named) |r| if (r == .function) {
        const id = l.g.functionId(.{ .module = r.function.module, .name = r.function.name });
        return try l.constant(.{ .function = id }, try l.g.lowerType(target.read));
    };
    const v = try l.readStorage(target, e.data.Variable.lexeme);
    const slot = try l.g.lowerType(target.slot);
    const read = try l.g.lowerType(target.read);
    if (!try l.mayChangeUnseen(target)) return try l.convert(v, slot, read);
    return try patterns.readNarrowed(l, v, slot, read, target.read);
}

fn enumConstant(l: *Lowering, e: *ast.Expr, member: ast.Token) Error!?ValueId {
    const ty = try l.g.typeOf(e);
    // Analysis rejects a shorthand its context left untyped.
    const id = ty.Enum;
    return try l.constant(.{ .enum_variant = try variantIndex(l, id, member) }, ty);
}

/// The index of the variant `token` names in enum `id`.
pub fn variantIndex(l: *Lowering, id: ir.EnumId, token: ast.Token) Error!u32 {
    const table = &l.g.semantic.enum_table;
    for (table.variants(id) orelse &.{}) |variant| {
        if (std.mem.eql(u8, variant.name, token.lexeme)) return variant.index;
    }
    l.g.report(ast.SourceSpan.fromToken(token).location, ErrorCode.VARIABLE_NOT_FOUND, "Unknown enum variant '{s}' for enum '{s}'", .{ token.lexeme, table.displayName(id).? });
    return ErrorList.InvalidEnumVariant;
}
