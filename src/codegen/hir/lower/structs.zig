//! Struct construction, field access and field stores.

const std = @import("std");
const ast = @import("../../../ast/ast.zig");
const errors = @import("../../../utils/errors.zig");
const ErrorList = errors.ErrorList;
const generator = @import("../generator.zig");
const ir = @import("../register/ir.zig");
const Lowering = generator.Lowering;
const Error = generator.Error;
const HIRType = ir.HIRType;
const ValueId = ir.ValueId;
const lower_expr = @import("../lower_expr.zig");
const conversions = @import("conversions.zig");
const overwrite = @import("overwrite.zig");
const patterns = @import("patterns.zig");
const places = @import("places.zig");

/// `info`: the field's type as written.
pub const FieldSlot = struct { struct_id: ir.StructId, index: u32, ty: HIRType, info: *const ast.TypeInfo };

/// The field `object.field` names. The object's type is the analyzer's: a
/// struct, or a group whose single struct member declaring the field is the
/// one read.
pub fn fieldSlot(l: *Lowering, object: *ast.Expr, field: ast.Token) Error!FieldSlot {
    const struct_id = switch (try l.g.typeOf(object)) {
        .Struct => |id| id,
        .Group => |group_id| l.g.type_system.groupMemberStructForField(group_id, field.lexeme) orelse return unresolvedField(l, field),
        else => return unresolvedField(l, field),
    };
    for (l.g.semantic.struct_table.fields(struct_id).?) |declared| {
        if (std.mem.eql(u8, declared.name, field.lexeme)) return .{ .struct_id = struct_id, .index = declared.index, .ty = declared.hir_type, .info = declared.type_info };
    }
    return unresolvedField(l, field);
}

fn unresolvedField(l: *Lowering, field: ast.Token) Error {
    const location = ast.SourceSpan.fromToken(field).location;
    l.g.reporter.reportInternal(
        "no analyzed struct declares the field '{s}' at {s}:{d}:{d}. This is a compiler bug, not an error in the program",
        .{ field.lexeme, location.file, location.range.start_line, location.range.start_col },
        @src(),
    );
    return ErrorList.MissingExpressionType;
}

/// The struct `object` is, read as struct `struct_id`: a group value is the
/// member a narrowing proved.
pub fn objectOf(l: *Lowering, object: *ast.Expr, struct_id: ir.StructId) Error!?ValueId {
    const v = try l.expr(object) orelse return null;
    return try l.convert(v, try l.g.typeOf(object), .{ .Struct = struct_id });
}

pub fn fieldAccess(l: *Lowering, e: *ast.Expr, fa: ast.FieldAccess) Error!?ValueId {
    // `Error.IOError.NotFound`, `Error.NotFound`: the member's variant,
    // widened to the group.
    if (l.g.resolutionOf(e)) |resolved| {
        if (resolved == .group_variant) {
            const id = l.g.semantic.enum_table.idOf(resolved.group_variant).?;
            const variant = try l.constant(.{ .enum_variant = try lower_expr.variantIndex(l, id, fa.field) }, .{ .Enum = id });
            return try l.convert(variant, .{ .Enum = id }, try l.g.typeOf(e));
        }
    }
    // `Color.Red`, however `Color` is reached, is a variant constant.
    if (l.g.resolutionOf(fa.object)) |resolved| {
        if (resolved == .type) {
            if (l.g.semantic.enum_table.idOf(resolved.type)) |id| {
                return try l.constant(.{ .enum_variant = try lower_expr.variantIndex(l, id, fa.field) }, .{ .Enum = id });
            }
        }
    }
    const field = try fieldSlot(l, fa.object, fa.field);
    const object = try objectOf(l, fa.object, field.struct_id) orelse return null;
    const v = try l.define(.{ .field_get = .{ .object = object, .index = field.index } }, field.ty);
    return try patterns.readNarrowed(l, v, field.ty, try l.g.typeOf(e), try l.g.typeInfoOf(e));
}

/// `o.f is v`: an in-place field store, which the runtime re-homes into the
/// struct's arena. A nested object (`a.b.c is v`) is reached through the
/// field that holds it, which is the struct itself, not a copy. The struct is
/// the one the path names once `v` is evaluated (`places.zig`).
pub fn fieldAssignment(l: *Lowering, object: *ast.Expr, field_token: ast.Token, value: *ast.Expr) Error!?ValueId {
    const field = try fieldSlot(l, object, field_token);
    const place = try places.find(l, object, field.struct_id, &.{value}) orelse return null;
    if (field.ty == .Struct) {
        const parts = try overwrite.partsOf(l, value, field.ty, try l.arenaOf(place.before)) orelse return null;
        const held = try l.define(.{ .field_get = .{ .object = try place.now(l), .index = field.index } }, field.ty);
        try overwrite.write(l, held, field.ty, parts);
        return try l.nothing();
    }
    const v = if (try conversions.checkedForm(l, value, field.ty, field.info)) |fixed|
        try conversions.writtenAs(l, value, field.ty, fixed, try l.arenaOf(place.before)) orelse return null
    else
        try l.stored(place.before, value, field.ty) orelse return null;
    const o = try place.now(l);
    try l.effect(.{ .field_set = .{ .object = o, .index = field.index, .value = try place.moved(l, o, v, field.ty) } });
    return try l.nothing();
}

/// The struct the literal `e` makes, and which written field each declared
/// one is.
pub fn literalPlan(l: *Lowering, e: *ast.Expr) Error!@TypeOf(l.g.semantic.struct_literals.get(0).?) {
    return l.g.semantic.struct_literals.get(e.base.id) orelse {
        l.g.reporter.reportInternal("missing analyzed struct literal field mapping", .{}, @src());
        return ErrorList.MissingFieldTypes;
    };
}

pub fn structLiteral(l: *Lowering, e: *ast.Expr) Error!?ValueId {
    return structLiteralIn(l, e, try l.arena());
}

/// A struct literal built in `arena`, its fields living there too.
pub fn structLiteralIn(l: *Lowering, e: *ast.Expr, arena: ValueId) Error!?ValueId {
    const saved = try l.enter(e.base.location());
    defer l.leave(saved);
    const literal_data = e.data.StructLiteral;
    const plan = try literalPlan(l, e);
    const struct_id = plan.id;
    const declared = l.g.semantic.struct_table.fields(struct_id).?;

    // Fields are laid out in declared order, whatever order the literal
    // writes them in, and evaluated in that order.
    const values = try l.g.alloc.alloc(ValueId, declared.len);
    for (declared, plan.written_indices, values) |field, written_index, *out| {
        const written = literal_data.fields[written_index];
        out.* = if (try conversions.checkedForm(l, written.value, field.hir_type, field.type_info)) |fixed|
            try conversions.writtenAs(l, written.value, field.hir_type, fixed, arena) orelse return null
        else
            try l.placedAs(written.value, field.hir_type, arena) orelse return null;
    }
    return try l.define(.{ .struct_new = .{ .arena = arena, .fields = values } }, .{ .Struct = struct_id });
}
