//! Stores that write over the struct a place already holds.
//!
//! A struct stored into an element, a field or a variable could be a new
//! struct in the arena that place lives in, which may be reclaimed only when
//! the program ends: each store would then leave the struct it replaced
//! there. So the store writes each field into the struct the place holds,
//! and into the structs nested in it, and allocates none.
//!
//! No plain binding can show the write, since each holds a copy; what may
//! bind or pass a struct uncopied (`elements.zig`, `effects.zig`) counts such
//! a store as a write. A value lowering holds while more of the program runs
//! is copied by who holds it: a call's argument (`calls.zig`), a `return` or a
//! block's value before its `defer`s (`lower_control.zig`).
//!
//! What a field itself held is not reused: a string's old bytes, an array, or
//! what a union held stay in the arena.

const ast = @import("../../../ast/ast.zig");
const generator = @import("../generator.zig");
const ir = @import("../register/ir.zig");
const Lowering = generator.Lowering;
const Error = generator.Error;
const HIRType = ir.HIRType;
const ValueId = ir.ValueId;
const conversions = @import("conversions.zig");
const structs = @import("structs.zig");

/// One field's new value, or, for a struct field, the values of its own fields.
pub const Part = union(enum) {
    value: ValueId,
    fields: []const Part,
};

/// The new value of each field of a struct `ty`, from `source`: every one is
/// evaluated, and what it builds or copies made in `into`, before any is written, since `source` may
/// read what the store writes over. Null when control leaves it.
pub fn partsOf(l: *Lowering, source: *ast.Expr, ty: HIRType, into: ValueId) Error!?[]const Part {
    var e = source;
    while (e.data == .Grouping) e = e.data.Grouping orelse break;
    if (e.data != .StructLiteral or !(try l.g.typeOf(e)).eql(ty)) {
        const v = try l.exprAs(source, ty) orelse return null;
        return try partsIn(l, v, ty, into, l.mustCopy(source, ty));
    }
    const saved = try l.enter(e.base.location());
    defer l.leave(saved);
    const plan = try structs.literalPlan(l, e);
    const declared = l.g.semantic.struct_table.fields(plan.id).?;
    const parts = try l.g.alloc.alloc(Part, declared.len);
    for (declared, plan.written_indices, parts) |field, written_index, *part| {
        const written = e.data.StructLiteral.fields[written_index].value;
        part.* = if (field.hir_type == .Struct)
            .{ .fields = try partsOf(l, written, field.hir_type, into) orelse return null }
        else if (try conversions.checkedForm(l, written, field.hir_type, field.type_info)) |fixed|
            .{ .value = try conversions.writtenAs(l, written, field.hir_type, fixed, into) orelse return null }
        else
            .{ .value = try l.placedAs(written, field.hir_type, into) orelse return null };
    }
    return parts;
}

/// The fields of `v`, a struct `ty`. When `copy`, what can be changed in place
/// is copied into `into`; the store re-homes anything else.
pub fn partsIn(l: *Lowering, v: ValueId, ty: HIRType, into: ValueId, copy: bool) Error![]const Part {
    const fields = l.g.semantic.struct_table.fields(ty.Struct).?;
    const parts = try l.g.alloc.alloc(Part, fields.len);
    for (fields, parts, 0..) |field, *part, i| {
        const t = field.hir_type;
        const held = try l.define(.{ .field_get = .{ .object = v, .index = @intCast(i) } }, t);
        part.* = if (t == .Struct)
            .{ .fields = try partsIn(l, held, t, into, copy) }
        else if (copy and l.g.isMutable(t))
            .{ .value = try l.place(into, held, t, true) }
        else
            .{ .value = held };
    }
    return parts;
}

/// Write `parts` over the fields of `object`, a struct `ty`. Each heap value
/// is re-homed to the arena `object` lives in, which keeps it as it is where
/// that is the arena it was placed in.
pub fn write(l: *Lowering, object: ValueId, ty: HIRType, parts: []const Part) Error!void {
    const fields = l.g.semantic.struct_table.fields(ty.Struct).?;
    var home: ?ValueId = null;
    for (fields, parts, 0..) |field, part, i| switch (part) {
        .value => |v| {
            const t = field.hir_type;
            if (ir.isHeapType(t) and home == null) home = try l.arenaOf(object);
            const placed = if (ir.isHeapType(t)) try l.rehome(home.?, v, t) else v;
            try l.effect(.{ .field_set = .{ .object = object, .index = @intCast(i), .value = placed } });
        },
        .fields => |nested| {
            const inner = try l.define(.{ .field_get = .{ .object = object, .index = @intCast(i) } }, field.hir_type);
            try write(l, inner, field.hir_type, nested);
        },
    };
}

/// A new struct `ty` of `parts` in `into`.
pub fn make(l: *Lowering, into: ValueId, ty: HIRType, parts: []const Part) Error!ValueId {
    const fields = l.g.semantic.struct_table.fields(ty.Struct).?;
    const values = try l.g.alloc.alloc(ValueId, parts.len);
    for (fields, parts, values) |field, part, *v| v.* = switch (part) {
        .value => |value| try l.rehome(into, value, field.hir_type),
        .fields => |nested| try make(l, into, field.hir_type, nested),
    };
    return l.define(.{ .struct_new = .{ .arena = into, .fields = values } }, ty);
}
