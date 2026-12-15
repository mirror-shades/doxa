//! Rendering Doxa types, signatures, and snippets as editor text.

const std = @import("std");
const ast = @import("../ast/ast.zig");
const model = @import("model.zig");
const snippet = @import("../common/snippet.zig");
const type_spelling = @import("../common/type_spelling.zig");

/// A type as a program spells it (`int[3][2]`, `int | string`), allocated in
/// `allocator`: what hover, field lists, inlay hints and signatures show.
pub fn renderType(allocator: std.mem.Allocator, type_info: *const ast.TypeInfo) ![]u8 {
    return type_spelling.alloc(allocator, type_info);
}

pub fn typeBaseLabel(base: ast.Type) []const u8 {
    return type_spelling.baseKeyword(base);
}

fn basicTypeLabel(basic: ast.BasicType) []const u8 {
    return switch (basic) {
        .Integer => "int",
        .Byte => "byte",
        .Float => "float",
        .String => "string",
        .Tetra => "tetra",
        .Nothing => "nothing",
    };
}

/// Renders a syntactic parameter type (`^name :: string | error.Foo`) the way
/// it is written in source. Falls back to `any` for an untyped parameter.
fn writeTypeExpr(writer: *std.Io.Writer, type_expr: ?*const ast.TypeExpr) !void {
    const expr = type_expr orelse {
        try writer.writeAll("any");
        return;
    };
    switch (expr.data) {
        .Basic => |basic| try writer.writeAll(basicTypeLabel(basic)),
        .Custom => |custom| try writer.writeAll(custom.name.lexeme),
        .Array => {
            // The element, then each dimension from the outer array inward,
            // as `int[3][2]` is written.
            var element = expr;
            while (element.data == .Array) element = element.data.Array.element_type;
            if (element.data == .Union) {
                try writer.writeAll("(");
                try writeTypeExpr(writer, element);
                try writer.writeAll(")");
            } else try writeTypeExpr(writer, element);
            var level = expr;
            while (level.data == .Array) : (level = level.data.Array.element_type) {
                try writeArraySize(writer, level.data.Array.size);
            }
        },
        .Struct => try writer.writeAll("struct"),
        .Union => |types| {
            for (types, 0..) |t, i| {
                if (i > 0) try writer.writeAll(" | ");
                try writeTypeExpr(writer, t);
            }
        },
    }
}

/// A dimension as written: `[]`, `[3]`, or `[N]` for a named length.
fn writeArraySize(writer: *std.Io.Writer, size: ?*const ast.Expr) !void {
    const expr = size orelse return writer.writeAll("[]");
    switch (expr.data) {
        .Literal => |literal| switch (literal) {
            .int => |n| return writer.print("[{d}]", .{n}),
            else => {},
        },
        .Variable => |name| return writer.print("[{s}]", .{name.lexeme}),
        else => {},
    }
    // A computed length (`byte[2 + 2]`) is fixed, whatever it computes to.
    try writer.writeAll("[_]");
}

pub fn renderTypeExpr(allocator: std.mem.Allocator, type_expr: ?*const ast.TypeExpr) ![]u8 {
    var out = std.Io.Writer.Allocating.init(allocator);
    errdefer out.deinit();
    try writeTypeExpr(&out.writer, type_expr);
    return out.toOwnedSlice();
}

pub fn renderTypeInfo(allocator: std.mem.Allocator, type_info: ast.TypeInfo) ![]u8 {
    return renderType(allocator, &type_info);
}

/// A one-line signature for a user callable: `foo(a: int, ^b: string) -> bool`.
pub fn callableSignature(allocator: std.mem.Allocator, callable: *const model.CachedCallable) ![]u8 {
    return signatureFor(allocator, callable.name, callable.params, callable.return_type);
}

fn signatureFor(
    allocator: std.mem.Allocator,
    name: []const u8,
    params: []const model.CachedParam,
    return_type: []const u8,
) ![]u8 {
    var out = std.Io.Writer.Allocating.init(allocator);
    errdefer out.deinit();
    const w = &out.writer;

    try w.print("{s}(", .{name});
    for (params, 0..) |param, i| {
        if (i > 0) try w.writeAll(", ");
        try writeCachedParam(w, param);
    }
    try w.writeAll(")");
    if (return_type.len > 0) {
        try w.print(" -> {s}", .{return_type});
    }
    return out.toOwnedSlice();
}

fn writeCachedParam(writer: *std.Io.Writer, param: model.CachedParam) !void {
    if (param.alias) try writer.writeAll("^");
    if (param.name.len > 0) {
        try writer.print("{s}: ", .{param.name});
    }
    try writer.writeAll(param.type_text);
}

pub fn cachedParamLabel(allocator: std.mem.Allocator, param: model.CachedParam) ![]u8 {
    var out = std.Io.Writer.Allocating.init(allocator);
    errdefer out.deinit();
    try writeCachedParam(&out.writer, param);
    return out.toOwnedSlice();
}

pub fn callableSnippet(allocator: std.mem.Allocator, callable: *const model.CachedCallable) ![]u8 {
    return snippetFor(allocator, callable.name, callable.params.len);
}

fn snippetFor(allocator: std.mem.Allocator, name: []const u8, param_count: usize) ![]u8 {
    var out = std.Io.Writer.Allocating.init(allocator);
    errdefer out.deinit();
    try snippet.write(&out.writer, name, param_count);
    return out.toOwnedSlice();
}

pub fn methodSignature(allocator: std.mem.Allocator, method: model.CachedMethod) ![]u8 {
    return signatureFor(allocator, method.name, method.params, method.return_type);
}

pub fn methodSnippet(allocator: std.mem.Allocator, method: model.CachedMethod) ![]u8 {
    return snippetFor(allocator, method.name, method.params.len);
}
