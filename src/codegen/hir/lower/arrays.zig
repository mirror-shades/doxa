//! Array literals, indexing, element stores and ranges.

const ast = @import("../../../ast/ast.zig");
const generator = @import("../generator.zig");
const lower_control = @import("../lower_control.zig");
const ir = @import("../register/ir.zig");
const Lowering = generator.Lowering;
const Error = generator.Error;
const HIRType = ir.HIRType;
const ValueId = ir.ValueId;
const lower_expr = @import("../lower_expr.zig");
const conversions = @import("conversions.zig");
const overwrite = @import("overwrite.zig");
const places = @import("places.zig");

pub fn arrayLiteral(l: *Lowering, e: *ast.Expr) Error!?ValueId {
    return arrayLiteralIn(l, e, try l.g.typeOf(e), try l.arena());
}

/// An array literal built as an array of type `ty` in `arena`, its elements
/// living there too.
pub fn arrayLiteralIn(l: *Lowering, e: *ast.Expr, ty: HIRType, arena: ValueId) Error!?ValueId {
    // Reached from `placedAs` as well as `expr`: the literal is its own span.
    const saved = try l.enter(e.base.location());
    defer l.leave(saved);
    const elements = e.data.Array;
    const element = ty.Array.element.*;
    const length: ?ValueId = if (ty.Array.size == null) try l.constant(.{ .int = @intCast(elements.len) }, .Int) else null;
    // The elements a shorter literal leaves out hold their default.
    const fill: ?ValueId = if (ty.Array.size) |size| (if (elements.len < size) try lower_control.fixedFill(l, ty) else null) else null;
    const array = try l.define(.{ .array_new = .{ .arena = arena, .length = length, .fill = fill } }, ty);
    for (elements, 0..) |element_expr, i| {
        const v = try l.placedAs(element_expr, element, arena) orelse return null;
        const at = try l.constant(.{ .int = @intCast(i) }, .Int);
        try l.effect(.{ .array_set = .{ .array = array, .index = at, .value = v, .in_bounds = true } });
    }
    return array;
}

pub fn index(l: *Lowering, e: *ast.Expr) Error!?ValueId {
    const idx = e.data.Index;
    const container_type = try l.g.typeOf(idx.array);
    const container = try l.expr(idx.array) orelse return null;
    switch (container_type) {
        .Array => |a| {
            const at = try l.exprAs(idx.index, .Int) orelse return null;
            const v = try l.define(.{ .array_get = .{ .array = container, .index = at } }, a.element.*);
            return try l.convert(v, a.element.*, try l.g.typeOf(e));
        },
        .String => {
            const at = try l.exprAs(idx.index, .Int) orelse return null;
            return try l.define(.{ .str_char = .{ .string = container, .index = at } }, .String);
        },
        else => return lower_expr.unexpected(l, e),
    }
}

/// `a[i] is v`: an in-place element store, of a value first placed in the
/// array's arena. A struct is written over the one there
/// (`overwrite.zig`). The array is the one the path names once `v` is
/// evaluated (`places.zig`).
pub fn indexAssign(l: *Lowering, array: *ast.Expr, at: *ast.Expr, value: *ast.Expr) Error!?ValueId {
    const container_type = try l.g.typeOf(array);
    const place = try places.find(l, array, null, &.{ at, value }) orelse return null;
    const container = place.before;
    switch (container_type) {
        .Array => |a| {
            const i = try l.exprAs(at, .Int) orelse return null;
            if (a.element.* == .Struct) {
                const parts = try overwrite.partsOf(l, value, a.element.*, try l.arenaOf(container)) orelse return null;
                const held = try l.define(.{ .array_get = .{ .array = try place.now(l), .index = i } }, a.element.*);
                try overwrite.write(l, held, a.element.*, parts);
                return try l.nothing();
            }
            const row = (try l.g.typeInfoOf(array)).array_type;
            const fixed = if (row) |info| try conversions.checkedForm(l, value, a.element.*, info) else null;
            const v = if (fixed) |form|
                try conversions.writtenAs(l, value, a.element.*, form, try l.arenaOf(container)) orelse return null
            else
                try l.stored(container, value, a.element.*) orelse return null;
            const now = try place.now(l);
            try l.effect(.{ .array_set = .{ .array = now, .index = i, .value = try place.moved(l, now, v, a.element.*) } });
        },
        else => return lower_expr.unexpected(l, array),
    }
    return try l.nothing();
}

pub fn range(l: *Lowering, e: *ast.Expr, start: *ast.Expr, end: *ast.Expr) Error!?ValueId {
    const s = try l.exprAs(start, .Int) orelse return null;
    const t = try l.exprAs(end, .Int) orelse return null;
    return try l.define(.{ .array_range = .{ .arena = try l.arena(), .start = s, .end = t } }, try l.g.typeOf(e));
}
