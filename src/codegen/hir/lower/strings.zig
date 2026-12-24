//! String interpolation and concatenation in a destination arena.

const std = @import("std");
const ast = @import("../../../ast/ast.zig");
const generator = @import("../generator.zig");
const ir = @import("../register/ir.zig");
const Lowering = generator.Lowering;
const Error = generator.Error;
const ValueId = ir.ValueId;
const conversions = @import("conversions.zig");

pub fn interpolated(l: *Lowering, e: *ast.Expr) Error!?ValueId {
    return textIn(l, e, try l.arena());
}

/// The text of `e`, a template or a `+` of strings, built in `arena` with one
/// allocation (`plan/strings.md`, Phase 3).
pub fn textIn(l: *Lowering, e: *ast.Expr, arena: ValueId) Error!?ValueId {
    var parts: Parts = .empty;
    defer parts.deinit(l.g.alloc);
    const complete = switch (e.data) {
        .InterpolatedString => |template| try templateParts(l, template.parts, &parts),
        else => try sumParts(l, e, false, &parts),
    };
    if (!complete) return null;
    return try joinIn(l, parts.items, arena);
}

pub const Parts = std.ArrayListUnmanaged(ValueId);

/// One string of `parts`, in `arena`: `""` for none, the part itself, placed
/// there, for a single string, else one `str_concat`.
pub fn joinIn(l: *Lowering, parts: []const ValueId, arena: ValueId) Error!ValueId {
    if (parts.len == 0) return l.constant(.{ .string = "" }, .String);
    if (parts.len == 1 and l.b.values.items[@intFromEnum(parts[0])].ty.doxa == .String) return l.rehome(arena, parts[0], .String);
    return l.define(.{ .str_concat = .{ .arena = arena, .parts = try l.g.alloc.dupe(ValueId, parts) } }, .String);
}

/// Append a template's parts to `out`: each piece of text, and each
/// placeholder's value (`part`). False when control leaves a placeholder.
pub fn templateParts(l: *Lowering, pieces: []const ast.FormatPart, out: *Parts) Error!bool {
    for (pieces) |piece| switch (piece) {
        .String => |text| if (text.len != 0) try out.append(l.g.alloc, try l.constant(.{ .string = text }, .String)),
        .Expression => |inner| try out.append(l.g.alloc, try part(l, inner) orelse return false),
    };
    return true;
}

/// Append the operands of the `+` chain `sum` to `out`, left to right,
/// leaving out its leftmost when `after_first`. False when control leaves.
pub fn sumParts(l: *Lowering, sum: *ast.Expr, after_first: bool, out: *Parts) Error!bool {
    var chain: std.ArrayListUnmanaged(*ast.Expr) = .empty;
    defer chain.deinit(l.g.alloc);
    var at = sum;
    while (isStringSum(l, at)) : (at = at.data.Binary.left.?) try chain.append(l.g.alloc, at);
    if (!after_first) try out.append(l.g.alloc, try l.exprAs(at, .String) orelse return false);
    var i = chain.items.len;
    while (i > 0) {
        i -= 1;
        try out.append(l.g.alloc, try l.exprAs(chain.items[i].data.Binary.right.?, .String) orelse return false);
    }
    return true;
}

/// `e` as a part of a concatenation: a string or a scalar as it is, which the
/// concatenation writes as `to_string` would; anything else, its text.
fn part(l: *Lowering, e: *ast.Expr) Error!?ValueId {
    const ty = try l.g.typeOf(e);
    return switch (ty) {
        .String, .Int, .Float, .Byte, .Tetra => l.exprAs(e, ty),
        else => toString(l, e),
    };
}

/// `e` as a string: itself, or its text (`@string`, interpolation).
pub fn toString(l: *Lowering, e: *ast.Expr) Error!?ValueId {
    const ty = try l.g.typeOf(e);
    try l.g.markReflected(ty);
    const v = try conversions.runtimeValue(l, e, ty) orelse return null;
    if (ty == .String) return v;
    return try l.define(.{ .to_string = .{ .arena = try l.arena(), .operand = v } }, .String);
}

/// Whether `e` is a `+` of strings.
pub fn isStringSum(l: *Lowering, e: *ast.Expr) bool {
    if (e.data != .Binary or e.data.Binary.operator.type != .PLUS) return false;
    return (l.g.typeOf(e) catch return false) == .String;
}
