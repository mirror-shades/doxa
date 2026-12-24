//! Default values and fixed-array initialization.

const ast = @import("../../../ast/ast.zig");
const errors = @import("../../../utils/errors.zig");
const ErrorList = errors.ErrorList;
const generator = @import("../generator.zig");
const ir = @import("../register/ir.zig");
const Lowering = generator.Lowering;
const Error = generator.Error;
const HIRType = ir.HIRType;
const ValueId = ir.ValueId;

/// A dynamic array's default, which is empty unless it is a struct field
/// written with a length, or a fixed array whose elements hold their default.
pub fn defaultArray(l: *Lowering, ty: HIRType, info: ?*const ast.TypeInfo) Error!ValueId {
    const arena = try l.arena();
    if (ty.Array.size == null) {
        const fixed = if (info) |written| try writtenForm(l, ty, written) else ty;
        if (fixed.Array.size != null) return l.convert(try defaultArray(l, fixed, info), fixed, ty);
        const length = try l.constant(.{ .int = 0 }, .Int);
        return l.define(.{ .array_new = .{ .arena = arena, .length = length } }, ty);
    }
    return l.define(.{ .array_new = .{ .arena = arena, .length = null, .fill = try fixedFill(l, ty) } }, ty);
}

/// What each innermost element of the fixed array `ty` starts as, or null
/// where zeroed storage already is that, or where a length of zero leaves no
/// element to fill, whose type then needs no default.
pub fn fixedFill(l: *Lowering, ty: HIRType) Error!?ValueId {
    var element = ty;
    while (element == .Array) : (element = element.Array.element.*) {
        const size = element.Array.size orelse break;
        if (size == 0) return null;
    }
    return if (zeroIsDefault(l, element)) null else try defaultValue(l, element, null);
}

/// The array type `ty` of a struct field with the lengths it was written with,
/// outermost first: `int[2][3]` for a field stored as `int[][]`.
pub fn writtenForm(l: *Lowering, ty: HIRType, info: *const ast.TypeInfo) Error!HIRType {
    if (ty != .Array or ty.Array.size != null) return ty;
    const size = info.declared_size orelse return ty;
    if (size == 0) return ty;
    const element = try l.g.alloc.create(HIRType);
    element.* = try writtenForm(l, ty.Array.element.*, info.array_type.?);
    return .{ .Array = .{ .element = element, .size = @intCast(size) } };
}

/// Whether zeroed storage is already the default of a fixed array's element.
fn zeroIsDefault(l: *Lowering, ty: HIRType) bool {
    return switch (ty) {
        .Int, .Float, .Byte, .String, .Tetra, .Nothing => true,
        .Struct => |id| for (l.g.semantic.struct_table.fields(id).?) |field| {
            switch (field.hir_type) {
                .Int, .Float, .Byte, .String, .Tetra, .Nothing => {},
                else => break false,
            }
        } else true,
        else => false,
    };
}

/// The value a declaration without an initializer holds. Semantic analysis
/// rejects one whose type has no default (`type_ops.requireDefault`). `info` is
/// the type as written, which orders a union's members and gives a field's
/// array its length; null for the element of a fixed array, which is neither.
pub fn defaultValue(l: *Lowering, ty: HIRType, info: ?*const ast.TypeInfo) Error!ValueId {
    return switch (ty) {
        .Int => l.constant(.{ .int = 0 }, .Int),
        .Float => l.constant(.{ .float = 0.0 }, .Float),
        .Byte => l.constant(.{ .byte = 0 }, .Byte),
        .String => l.constant(.{ .string = "" }, .String),
        .Tetra => l.constant(.{ .tetra = .false }, .Tetra),
        .Nothing => l.nothing(),
        .Array => defaultArray(l, ty, info),
        .Struct => |id| {
            const declared = l.g.semantic.struct_table.fields(id).?;
            const values = try l.g.alloc.alloc(ValueId, declared.len);
            for (declared, values) |field, *out| out.* = try defaultValue(l, field.hir_type, field.type_info);
            return l.define(.{ .struct_new = .{ .arena = try l.arena(), .fields = values } }, ty);
        },
        // A union holds the default of its first member as written
        // (docs/unions.md); the HIR type keeps its members in canonical order.
        .Union => {
            const first = info.?.union_type.?.types[0];
            const member = try l.g.lowerType(first);
            return l.convert(try defaultValue(l, member, first), member, ty);
        },
        .Enum, .Group, .Function, .Unknown, .Poison => {
            l.g.reporter.reportInternal("a {s} declaration without an initializer has no default value", .{@tagName(ty)}, @src());
            return ErrorList.TypeMismatch;
        },
    };
}
