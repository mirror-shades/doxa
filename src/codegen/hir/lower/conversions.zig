//! Value conversions, fixed-array checks and construction in a destination arena.

const std = @import("std");
const ast = @import("../../../ast/ast.zig");
const Location = @import("../../../utils/reporting.zig").Location;
const errors = @import("../../../utils/errors.zig");
const ErrorCode = errors.ErrorCode;
const ErrorList = errors.ErrorList;
const generator = @import("../generator.zig");
const lower_control = @import("../lower_control.zig");
const ir = @import("../register/ir.zig");
const Lowering = generator.Lowering;
const Error = generator.Error;
const HIRType = ir.HIRType;
const ValueId = ir.ValueId;
const hir_print = @import("../register/print.zig");
const strings = @import("strings.zig");
const arrays = @import("arrays.zig");
const structs = @import("structs.zig");

/// Runtime array helpers expect an ArrayHeader. A fixed array is a flat
/// buffer, so materialize a fresh dynamic array before calling them.
pub fn runtimeValue(l: *Lowering, e: *ast.Expr, ty: HIRType) Error!?ValueId {
    const v = try l.expr(e) orelse return null;
    if (ty != .Array or ty.Array.size == null) return v;
    return try l.convert(v, ty, try l.dynamicOf(ty));
}

/// The fixed array `e` must be checked as to be stored where `info`, an array
/// field's type or one of its rows, was written with a length; null when
/// nothing was, or when `e` reads such a field and so already has the length.
/// The storage itself is the dynamic array `ty`.
pub fn checkedForm(l: *Lowering, e: *ast.Expr, ty: HIRType, info: *const ast.TypeInfo) Error!?HIRType {
    const fixed = try lower_control.writtenForm(l, ty, info);
    if (fixed.eql(ty)) return null;
    var want: ?*const ast.TypeInfo = info;
    var have: ?*const ast.TypeInfo = try l.g.typeInfoOf(e);
    while (want) |w| : ({
        want = w.array_type;
        have = have.?.array_type;
    }) {
        if (w.base != .Array) return null;
        const h = have orelse return fixed;
        if (h.base != .Array or w.declared_size != h.declared_size) return fixed;
    }
    return null;
}

/// `e` stored as `ty` in `into`, through the fixed array `fixed`: a literal is
/// filled to its length, and any other value must have it.
pub fn writtenAs(l: *Lowering, e: *ast.Expr, ty: HIRType, fixed: HIRType, into: ValueId) Error!?ValueId {
    const v = try l.exprAs(e, fixed) orelse return null;
    return try l.place(into, try l.convert(v, fixed, ty), ty, false);
}

/// Bring `value`, of type `from`, to `to`: the type of the storage it
/// lands in or of the expression it becomes. A member becoming a union or
/// a group is boxed, a box of another box type is re-packed, a box a check
/// proved is read as its member, a number is converted, and a fixed array
/// admitted as a dynamic one is copied into a header (`array.from_fixed`).
/// `nothing` becoming a value is the program's error (a value with no
/// value on some path), reported as one. Anything else reaching here is
/// a compiler bug.
pub fn convert(self: *Lowering, value: ValueId, from: HIRType, to: HIRType) Error!ValueId {
    if (from.eql(to)) return value;
    if (from == .Nothing and !holdsNothing(to)) {
        const no_names = ir.Program{ .functions = &.{}, .function_names = &.{}, .zig_functions = &.{}, .zig_function_names = &.{}, .globals = &.{}, .struct_fields = &.{}, .group_members = &.{} };
        var to_text = std.Io.Writer.Allocating.init(self.g.alloc);
        hir_print.writeHIRType(&to_text.writer, &no_names, to) catch {};
        const at = self.location orelse Location{ .file = "?", .file_uri = null, .range = .{ .start_line = 0, .start_col = 0, .end_line = 0, .end_col = 0 } };
        self.g.report(at, ErrorCode.TYPE_MISMATCH, "a `nothing` value cannot be used as {s}", .{to_text.written()});
        return ErrorList.TypeMismatch;
    }
    if (to.isBoxed()) {
        // Array payloads are always headers, including when a fixed
        // array supplies a dynamic member of a union.
        if (from == .Array and from.Array.size != null) {
            const dynamic = try self.dynamicOf(from);
            return self.convert(try self.convert(value, from, dynamic), dynamic, to);
        }
        const op: ir.Op = if (from.isBoxed()) .{ .repack = .{ .operand = value } } else .{ .box = .{ .operand = value } };
        return self.define(op, to);
    }
    if (from.isBoxed()) return self.define(.{ .unbox = .{ .operand = value } }, to);
    if (from.isNumeric() and to.isNumeric()) return self.define(.{ .convert = .{ .operand = value } }, to);
    if (from.hasDynamicForm(to)) {
        return self.define(.{ .array_from_fixed = .{ .arena = try self.arena(), .operand = value } }, to);
    }
    if (to.hasDynamicForm(from)) {
        const home = try self.arena();
        const fixed = try self.define(.{ .array_new = .{ .arena = home, .length = null } }, to);
        try self.effect(.{ .array_copy_to_fixed = .{ .fixed = fixed, .array = value, .arena = home, .mode = .exact } });
        return fixed;
    }
    // A fixed array whose rows change storage goes through the common
    // dynamic representation. Each fixed destination row is checked.
    if (from == .Array and from.Array.size != null and to == .Array and to.Array.size != null) {
        const dynamic = try self.dynamicOf(from);
        if (to.hasDynamicForm(dynamic)) return self.convert(try self.convert(value, from, dynamic), dynamic, to);
    }
    const no_names = ir.Program{ .functions = &.{}, .function_names = &.{}, .zig_functions = &.{}, .zig_function_names = &.{}, .globals = &.{}, .struct_fields = &.{}, .group_members = &.{} };
    var from_text = std.Io.Writer.Allocating.init(self.g.alloc);
    var to_text = std.Io.Writer.Allocating.init(self.g.alloc);
    hir_print.writeHIRType(&from_text.writer, &no_names, from) catch {};
    hir_print.writeHIRType(&to_text.writer, &no_names, to) catch {};
    const at = self.location orelse Location{ .file = "?", .file_uri = null, .range = .{ .start_line = 0, .start_col = 0, .end_line = 0, .end_col = 0 } };
    self.g.reporter.reportInternal("cannot convert a {s} to a {s} at {s}:{d}:{d}. This is a compiler bug, not an error in the program", .{ from_text.written(), to_text.written(), at.file, at.range.start_line, at.range.start_col }, @src());
    return ErrorList.TypeMismatch;
}

/// Whether a value of type `t` may be `nothing`. A group never holds it.
fn holdsNothing(t: HIRType) bool {
    if (t != .Union) return false;
    for (t.Union.members) |member| if (member.* == .Nothing) return true;
    return false;
}

/// Lower `e` and bring it to `to`; null when control leaves it. An array
/// literal is built as the array its context expects.
pub fn exprAs(self: *Lowering, e: *ast.Expr, to: HIRType) Error!?ValueId {
    if (try literalAs(self, e, to)) |ty| return arrays.arrayLiteralIn(self, e, ty, try self.arena());
    const v = try self.expr(e) orelse return null;
    return try self.convert(v, try self.g.typeOf(e), to);
}

/// The type an array literal `e` is built as where `to` is expected:
/// `to` itself, or a fixed array at least the literal's length. Null for any
/// other expression, or a literal that converts.
fn literalAs(self: *Lowering, e: *ast.Expr, to: HIRType) Error!?HIRType {
    if (e.data != .Array or to != .Array) return null;
    const literal = try self.g.typeOf(e);
    if (literal.eql(to)) return to;
    if (literal == .Array and literal.Array.size == null and to.Array.size != null and to.Array.size.? >= e.data.Array.len) return to;
    return null;
}

/// Whether `e` is a literal `placedAs` builds in place as `to`, or as the
/// member of `to` it becomes.
pub fn builtInPlace(self: *Lowering, e: *ast.Expr, to: HIRType) Error!bool {
    if (to.isBoxed()) return switch (e.data) {
        .Grouping => |inner| if (inner) |x| self.builtInPlace(x, to) else false,
        .StructLiteral, .Array, .InterpolatedString, .Binary => blk: {
            const member = try self.g.typeOf(e);
            // A fixed array becomes a dynamic one first (`convert`).
            if (member.isBoxed() or (member == .Array and member.Array.size != null)) break :blk false;
            break :blk self.builtInPlace(e, member);
        },
        else => false,
    };
    return switch (e.data) {
        .Grouping => |inner| if (inner) |x| self.builtInPlace(x, to) else false,
        .StructLiteral => (try self.g.typeOf(e)).eql(to),
        .Array => try literalAs(self, e, to) != null,
        // A template or a `+` of strings is one allocation, made where
        // its value goes.
        .InterpolatedString => to == .String,
        .Binary => to == .String and strings.isStringSum(self, e),
        else => false,
    };
}

/// Lower `e` as `to`, living in `into`. A struct or array literal is
/// built there, and so are the literals nested in it, so it needs no
/// copy, and so is a string concatenation; any other value is placed
/// there (`place`), a copy when it is one a binding holds.
pub fn placedAs(self: *Lowering, e: *ast.Expr, to: HIRType, into: ValueId) Error!?ValueId {
    if (try self.builtInPlace(e, to)) {
        var at = e;
        while (at.data == .Grouping) at = at.data.Grouping.?;
        if (to.isBoxed()) {
            const member = try self.g.typeOf(at);
            return try self.convert(try self.placedAs(at, member, into) orelse return null, member, to);
        }
        return switch (at.data) {
            .StructLiteral => structs.structLiteralIn(self, at, into),
            .Array => arrays.arrayLiteralIn(self, at, (try literalAs(self, at, to)).?, into),
            .InterpolatedString, .Binary => strings.textIn(self, at, into),
            else => unreachable,
        };
    }
    const v = try self.exprAs(e, to) orelse return null;
    return try self.place(into, v, to, self.mustCopy(e, to));
}

/// `t` with every fixed size dropped: the dynamic array a fixed one
/// converts to.
pub fn dynamicOf(self: *Lowering, t: HIRType) Error!HIRType {
    if (t != .Array) return t;
    const element = try self.g.alloc.create(HIRType);
    element.* = try self.dynamicOf(t.Array.element.*);
    return .{ .Array = .{ .element = element } };
}
