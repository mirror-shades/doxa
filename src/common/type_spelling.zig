//! A type as a program spells it: `int`, `Point[]`, `int[3][2]`,
//! `(int | string)[]`. Diagnostics and the language server both show types
//! this way, so a message names a type exactly as the declaration wrote it.

const std = @import("std");
const ast = @import("../ast/ast.zig");

/// The keyword a type of `base` is spelled with when it has no name.
pub fn baseKeyword(base: ast.Type) []const u8 {
    return switch (base) {
        .Int => "int",
        .Byte => "byte",
        .Float => "float",
        .String => "string",
        .Tetra => "tetra",
        .Array => "array",
        .Function => "function",
        .Struct => "struct",
        .Enum => "enum",
        .Custom => "custom",
        .Nothing => "nothing",
        .Union => "union",
        .Error => "error",
    };
}

fn isArray(type_info: *const ast.TypeInfo) bool {
    return type_info.base == .Array and type_info.custom_type == null;
}

/// Write `type_info` as a program spells it. An array is its element, then
/// each dimension from the outer array inward: `int[3][2]` is three rows of
/// two, and a dynamic dimension is `[]`.
pub fn write(w: *std.Io.Writer, type_info: *const ast.TypeInfo) std.Io.Writer.Error!void {
    if (type_info.custom_type) |custom| return w.writeAll(custom.displayName());
    switch (type_info.base) {
        .Array => {
            var element = type_info;
            while (isArray(element)) element = element.array_type orelse break;
            if (isArray(element)) {
                // An empty literal's element type is not known yet.
                try w.writeAll("nothing");
            } else if (element.base == .Union and element.custom_type == null) {
                try w.writeAll("(");
                try write(w, element);
                try w.writeAll(")");
            } else {
                try write(w, element);
            }
            var level = type_info;
            while (isArray(level)) {
                if (level.array_storage == .fixed) {
                    if (level.array_size) |size| try w.print("[{d}]", .{size}) else try w.writeAll("[]");
                } else try w.writeAll("[]");
                level = level.array_type orelse break;
            }
        },
        .Union => {
            const union_type = type_info.union_type orelse return w.writeAll("union");
            for (union_type.types, 0..) |member, i| {
                if (i > 0) try w.writeAll(" | ");
                try write(w, member);
            }
        },
        else => try w.writeAll(baseKeyword(type_info.base)),
    }
}

/// `type_info` as a program spells it, allocated in `allocator`.
pub fn alloc(allocator: std.mem.Allocator, type_info: *const ast.TypeInfo) std.mem.Allocator.Error![]u8 {
    var out = std.Io.Writer.Allocating.init(allocator);
    errdefer out.deinit();
    write(&out.writer, type_info) catch return error.OutOfMemory;
    return out.toOwnedSlice();
}

test "a type is spelled as a program writes it" {
    const a = std.testing.allocator;
    var int: ast.TypeInfo = .{ .base = .Int };
    var string: ast.TypeInfo = .{ .base = .String };
    var row: ast.TypeInfo = .{ .base = .Array, .array_type = &int, .array_size = 2, .array_storage = .fixed };
    var grid: ast.TypeInfo = .{ .base = .Array, .array_type = &row, .array_size = 3, .array_storage = .fixed };
    var rows: ast.TypeInfo = .{ .base = .Array, .array_type = &row };
    var members = [_]*ast.TypeInfo{ &int, &string };
    var union_type: ast.UnionType = .{ .types = &members };
    var either: ast.TypeInfo = .{ .base = .Union, .union_type = &union_type };
    var eithers: ast.TypeInfo = .{ .base = .Array, .array_type = &either, .array_size = 5, .array_storage = .fixed };
    const cases = [_]struct { *const ast.TypeInfo, []const u8 }{
        .{ &int, "int" },
        .{ &grid, "int[3][2]" },
        .{ &rows, "int[][2]" },
        .{ &either, "int | string" },
        .{ &eithers, "(int | string)[5]" },
    };
    for (cases) |case| {
        const text = try alloc(a, case[0]);
        defer a.free(text);
        try std.testing.expectEqualStrings(case[1], text);
    }
}
