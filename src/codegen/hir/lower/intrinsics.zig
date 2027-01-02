//! Lower the intrinsic selected by semantic analysis.

const ast = @import("../../../ast/ast.zig");
const errors = @import("../../../utils/errors.zig");
const ErrorList = errors.ErrorList;
const module_graph = @import("../../../module/graph.zig");
const generator = @import("../generator.zig");
const ir = @import("../register/ir.zig");
const Lowering = generator.Lowering;
const Error = generator.Error;
const HIRType = ir.HIRType;
const ValueId = ir.ValueId;
const lower_expr = @import("../lower_expr.zig");
const strings = @import("strings.zig");
const assignments = @import("assignments.zig");
const conversions = @import("conversions.zig");
const places = @import("places.zig");

pub fn internalCall(l: *Lowering, e: *ast.Expr) Error!?ValueId {
    const call_data = e.data.InternalCall;
    const subject = call_data.receiver;
    const args = call_data.arguments;
    const which = l.g.semantic.intrinsics.get(e.base.id) orelse {
        l.g.reporter.reportInternal("missing analyzed intrinsic", .{}, @src());
        return ErrorList.NotImplemented;
    };
    const subject_type: HIRType = if (which == .std) .Nothing else try l.g.typeOf(subject);
    switch (which) {
        // `@std()` is the standard library's specifier; it names no install
        // location.
        .std => return try l.constant(.{ .string = module_graph.std_specifier }, .String),
        .type => return try l.constant(.{ .string = typeName(try l.g.typeInfoOf(subject)) }, .String),
        .length => {
            const v = try l.expr(subject) orelse return null;
            const op: ir.Op = if (subject_type == .String) .{ .str_len = .{ .operand = v } } else .{ .array_len = .{ .operand = v } };
            return try l.define(op, .Int);
        },
        .int, .float, .byte => {
            const want: HIRType = switch (which) {
                .int => .Int,
                .float => .Float,
                else => .Byte,
            };
            const v = try l.expr(subject) orelse return null;
            if (subject_type != .String) return try l.convert(v, subject_type, want);
            const op: ir.Op = switch (which) {
                .int => .{ .str_to_int = .{ .operand = v } },
                .float => .{ .str_to_float = .{ .operand = v } },
                else => .{ .str_to_byte = .{ .operand = v } },
            };
            return try l.define(op, want);
        },
        .min, .max => {
            // Both in their common type, as `+` computes.
            const ty = try l.g.typeOf(e);
            const lhs = try l.exprAs(subject, ty) orelse return null;
            const rhs = try l.exprAs(args[0], ty) orelse return null;
            return try l.define(.{ .arith = .{ .op = if (which == .min) .Min else .Max, .lhs = lhs, .rhs = rhs } }, ty);
        },
        .floor => {
            const v = try l.exprAs(subject, .Float) orelse return null;
            return try l.define(.{ .floor = .{ .operand = v } }, .Float);
        },
        .string => return strings.toString(l, subject),
        .pack => {
            const v = try conversions.runtimeValue(l, subject, subject_type) orelse return null;
            // A fresh byte array is moved, as any fresh value is stored: the
            // string takes its bytes. One a binding holds is copied, since the
            // binding could still write them.
            if (subject_type.Array.size != null or !generator.readsStorage(subject)) {
                return try l.define(.{ .str_pack_move = .{ .bytes = v } }, .String);
            }
            return try l.define(.{ .str_pack = .{ .arena = try l.arena(), .bytes = v } }, .String);
        },
        .unpack => {
            const v = try l.expr(subject) orelse return null;
            return try l.define(.{ .str_unpack = .{ .arena = try l.arena(), .string = v } }, try l.g.typeOf(e));
        },
        .push, .pop, .insert, .remove, .clear => {
            if (subject_type == .String) {
                const m = try assignments.mutation(l, subject, args) orelse return null;
                const target = m.current;
                switch (which) {
                    .push => {
                        const tail = try l.exprAs(args[0], .String) orelse return null;
                        if (try m.buffer(l)) |buffer| {
                            try assignments.appendParts(l, buffer, target, &.{tail});
                        } else {
                            try m.write(l, try strings.joinIn(l, &.{ target, tail }, try l.arena()));
                        }
                    },
                    .pop => {
                        // The last byte, and the bytes before it, as every string
                        // operation addresses bytes.
                        const len = try l.define(.{ .str_len = .{ .operand = target } }, .Int);
                        const one = try l.constant(.{ .int = 1 }, .Int);
                        const at = try l.define(.{ .arith = .{ .op = .Sub, .lhs = len, .rhs = one } }, .Int);
                        const zero = try l.constant(.{ .int = 0 }, .Int);
                        const last = try l.define(.{ .str_char = .{ .string = target, .index = at, .pop = true } }, .String);
                        const rest = try l.define(.{ .str_substring = .{ .string = target, .start = zero, .length = at, .pop = true } }, .String);
                        try m.write(l, rest);
                        return try lower_expr.result(l, e, last, .String);
                    },
                    .insert => {
                        const at = try l.exprAs(args[0], .Int) orelse return null;
                        const piece = try l.exprAs(args[1], .String) orelse return null;
                        const joined = try l.define(.{ .str_insert = .{ .arena = try l.arena(), .string = target, .index = at, .insert = piece } }, .String);
                        try m.write(l, joined);
                    },
                    .remove => {
                        const at = try l.exprAs(args[0], .Int) orelse return null;
                        const removed = try l.define(.{ .str_char = .{ .string = target, .index = at } }, .String);
                        const rest = try l.define(.{ .str_remove = .{ .arena = try l.arena(), .string = target, .index = at } }, .String);
                        try m.write(l, rest);
                        return try lower_expr.result(l, e, removed, .String);
                    },
                    .clear => try m.write(l, try l.constant(.{ .string = "" }, .String)),
                    else => unreachable,
                }
                return try l.nothing();
            }
            const place = try places.find(l, subject, null, args) orelse return null;
            const target = place.before;
            const element = subject_type.Array.element.*;
            switch (which) {
                .push => {
                    const v = try l.stored(target, args[0], element) orelse return null;
                    const now = try place.now(l);
                    try l.effect(.{ .array_push = .{ .array = now, .value = try place.moved(l, now, v, element) } });
                },
                .pop => {
                    const v = try taken(l, e, try l.define(.{ .array_pop = .{ .operand = target } }, element), element);
                    return try lower_expr.result(l, e, v, element);
                },
                .insert => {
                    const at = try l.exprAs(args[0], .Int) orelse return null;
                    const v = try l.stored(target, args[1], element) orelse return null;
                    const now = try place.now(l);
                    try l.effect(.{ .array_insert = .{ .array = now, .index = at, .value = try place.moved(l, now, v, element) } });
                },
                .remove => {
                    const at = try l.exprAs(args[0], .Int) orelse return null;
                    const v = try taken(l, e, try l.define(.{ .array_remove = .{ .array = try place.now(l), .index = at } }, element), element);
                    return try lower_expr.result(l, e, v, element);
                },
                .clear => try l.effect(.{ .array_clear = .{ .operand = target } }),
                else => unreachable,
            }
            return try l.nothing();
        },
        .slice => {
            const target = try l.expr(subject) orelse return null;
            const start = try l.exprAs(args[0], .Int) orelse return null;
            const length = try l.exprAs(args[1], .Int) orelse return null;
            if (subject_type == .String) {
                return try l.define(.{ .str_substring = .{ .string = target, .start = start, .length = length } }, .String);
            }
            return try l.define(.{ .array_slice = .{ .arena = try l.arena(), .array = target, .start = start, .length = length } }, try l.g.typeOf(e));
        },
        .find => {
            const haystack = try conversions.runtimeValue(l, subject, subject_type) orelse return null;
            if (subject_type == .String) {
                const needle = try l.exprAs(args[0], .String) orelse return null;
                return try l.define(.{ .str_find = .{ .string = haystack, .needle = needle } }, .Int);
            }
            // An array of `nothing` holds no element.
            if (subject_type.Array.element.* == .Nothing) {
                if (try l.expr(args[0]) == null) return null;
                return try l.constant(.{ .int = -1 }, .Int);
            }
            const array = l.b.values.items[@intFromEnum(haystack)].ty.doxa.Array;
            const needle = try l.exprAs(args[0], array.element.*) orelse return null;
            return try l.define(.{ .array_find = .{ .array = haystack, .value = needle } }, .Int);
        },
        .exit => {
            const code = try l.exprAs(subject, .Int) orelse return null;
            try l.b.exit(code);
            return null;
        },
        .panic => {
            const message = try l.exprAs(subject, .String) orelse return null;
            try l.b.panic(message);
            return null;
        },
        .print => {
            const text = try l.exprAs(subject, .String) orelse return null;
            try l.effect(.{ .print = .{ .operand = text } });
            return try l.nothing();
        },
    }
}

/// What `@type` shows for a value of the analyzed type `info`.
fn typeName(info: *const ast.TypeInfo) []const u8 {
    if (info.custom_type) |custom| return custom.displayName();
    return switch (info.base) {
        .Int => "int",
        .Float => "float",
        .String => "string",
        .Tetra => "tetra",
        .Byte => "byte",
        .Nothing => "nothing",
        .Array => "array",
        .Union => "union",
        .Function => "function",
        .Struct => "struct",
        .Enum => "enum",
        .Custom => "custom",
        .Error => unreachable, // a program with an error is never lowered
    };
}

/// The element `v`, an `element`, that `e` took out of an array: moved, or
/// copied where a method's `this` may be it, or be inside it (`changes.zig`).
fn taken(l: *Lowering, e: *const ast.Expr, v: ValueId, element: HIRType) Error!ValueId {
    if (!l.g.isMutable(element) or !l.g.semantic.changes.copied.contains(e.base.id)) return v;
    return l.place(try l.arena(), v, element, true);
}
