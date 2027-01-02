//! Type utilities: deep copies, array sizes, annotations, and constant initializers.

const std = @import("std");
const ast = @import("../../ast/ast.zig");
const TypeInfo = ast.TypeInfo;
const memory = @import("../../utils/memory.zig");
const Variable = memory.Variable;
const reporting = @import("../../utils/reporting.zig");
const Location = reporting.Location;
const errors = @import("../../utils/errors.zig");
const ErrorList = errors.ErrorList;
const ErrorCode = errors.ErrorCode;
const completeness = @import("types/completeness.zig");
const formatting = @import("types/formatting.zig");
const names = @import("names.zig");
const consteval = @import("../consteval.zig");
const resolution = @import("resolution.zig");
const types_mod = @import("../../types/types.zig");
const TokenLiteral = types_mod.TokenLiteral;
const SemanticAnalyzer = @import("semantic.zig").SemanticAnalyzer;

pub fn deepCopyTypeInfo(self: *SemanticAnalyzer, type_info: ast.TypeInfo) !ast.TypeInfo {
    var copied = type_info;

    // Clear pointer fields; we'll rebuild them freshly as needed
    copied.array_type = null;
    copied.struct_fields = null;
    copied.function_type = null;
    copied.variants = null;
    copied.union_type = null;

    switch (type_info.base) {
        .Array => {
            if (type_info.array_type) |elem| {
                const elem_copy = try ast.TypeInfo.createDefault(self.allocator);
                elem_copy.* = try deepCopyTypeInfo(self, elem.*);
                copied.array_type = elem_copy;
            }
        },
        .Struct, .Custom => {
            if (type_info.struct_fields) |fields| {
                const new_fields = try self.allocator.alloc(ast.StructFieldType, fields.len);
                for (fields, 0..) |field, i| {
                    const ti_copy = try ast.TypeInfo.createDefault(self.allocator);
                    ti_copy.* = try deepCopyTypeInfo(self, field.type_info.*);
                    new_fields[i] = .{ .name = field.name, .type_info = ti_copy };
                }
                copied.struct_fields = new_fields;
            }
        },
        .Function => {
            if (type_info.function_type) |fn_type| {
                const params_copy = try self.allocator.alloc(ast.TypeInfo, fn_type.params.len);
                for (fn_type.params, 0..) |p, i| {
                    params_copy[i] = try deepCopyTypeInfo(self, p);
                }
                const ret_copy = try ast.TypeInfo.createDefault(self.allocator);
                ret_copy.* = try deepCopyTypeInfo(self, fn_type.return_type.*);
                const fn_copy = try self.allocator.create(ast.FunctionType);
                fn_copy.* = .{
                    .params = params_copy,
                    .return_type = ret_copy,
                    .param_aliases = if (fn_type.param_aliases) |pa| try self.allocator.dupe(bool, pa) else null,
                };
                copied.function_type = fn_copy;
            }
        },
        .Union => {
            if (type_info.union_type) |u| {
                const new_types = try self.allocator.alloc(*ast.TypeInfo, u.types.len);
                for (u.types, 0..) |member, i| {
                    const m_copy = try ast.TypeInfo.createDefault(self.allocator);
                    m_copy.* = try deepCopyTypeInfo(self, member.*);
                    new_types[i] = m_copy;
                }
                const u_copy = try self.allocator.create(ast.UnionType);
                u_copy.* = .{ .types = new_types };
                copied.union_type = u_copy;
            }
        },
        .Enum => {
            if (type_info.variants) |v| {
                // Duplicate outer slice only; inner strings are not owned here
                copied.variants = try self.allocator.dupe([]const u8, v);
            }
        },
        else => {},
    }

    return copied;
}

/// Best-effort resolution of fixed-array sizes from their declared size
/// expressions (literals, constant expressions, or references to bound
/// consts), persisting the result into `type_info`. Unlike resolveArraySizes
/// this never reports: if a size cannot be evaluated yet (e.g. during an
/// early inference pass, before the referenced consts are bound) it is left
/// unresolved for a later pass to fill in.
pub fn tryResolveArraySizes(self: *SemanticAnalyzer, type_info: *ast.TypeInfo, type_expr: *ast.TypeExpr) void {
    if (type_expr.data != .Array) return;
    const array_type = type_expr.data.Array;
    if (type_info.base == .Array and type_info.array_size == null) {
        if (array_type.size) |size_expr| switch (consteval.evaluate(size_expr, ConstantNames{ .analyzer = self })) {
            .value => |size| if (size == .int and size.int >= 0) {
                type_info.array_size = @intCast(size.int);
                type_info.array_storage = .fixed;
            },
            .not_constant, .fault => {},
        };
    }
    if (type_info.base == .Array) {
        if (type_info.array_type) |child| {
            tryResolveArraySizes(self, child, array_type.element_type);
        }
    }
}

pub fn resolveArraySizes(self: *SemanticAnalyzer, type_info: *ast.TypeInfo, type_expr: *ast.TypeExpr) ErrorList!void {
    switch (type_expr.data) {
        .Array => |*array_type| {
            if (array_type.size) |size_expr| {
                if (type_info.base == .Array and type_info.array_size == null) {
                    const location = size_expr.base.location();
                    switch (consteval.evaluate(size_expr, ConstantNames{ .analyzer = self })) {
                        .value => |size| if (size == .int and size.int >= 0) {
                            type_info.array_size = @intCast(size.int);
                            type_info.array_storage = .fixed;
                        } else {
                            self.reporter.reportCompileError(location, ErrorCode.INVALID_ARRAY_TYPE, "array size must be a non-negative integer", .{});
                            self.fatal_error = true;
                        },
                        .not_constant => {
                            self.reporter.reportCompileError(location, ErrorCode.INVALID_ARRAY_TYPE, "array size must be a compile-time constant integer", .{});
                            self.fatal_error = true;
                        },
                        .fault => |fault| {
                            consteval.report(self.reporter, fault.site.base.location(), fault.fault);
                            self.fatal_error = true;
                        },
                    }
                }
            }
            if (type_info.base == .Array) {
                if (type_info.array_type) |child_type_info| {
                    try resolveArraySizes(self, child_type_info, array_type.element_type);
                }
            }
        },
        .Struct => |fields| {
            if (type_info.base == .Struct or type_info.base == .Custom) {
                if (type_info.struct_fields) |struct_fields| {
                    for (fields, struct_fields) |field, *sf| {
                        try resolveArraySizes(self, sf.type_info, field.type_expr);
                    }
                }
            }
        },
        .Union => |types| {
            if (type_info.base == .Union) {
                if (type_info.union_type) |union_type| {
                    for (types, union_type.types) |ut, ut_info| {
                        try resolveArraySizes(self, ut_info, ut);
                    }
                }
            }
        },
        else => {},
    }
}

/// A mutable binding initialized from a const literal array owns a fresh
/// copy: dynamic storage, so `@push` and friends apply.
pub fn promoteMutableConstLiteralArray(type_info: *ast.TypeInfo) void {
    if (type_info.base != .Array or !type_info.is_mutable) return;
    if (type_info.array_storage != .const_literal) return;
    type_info.array_storage = .dynamic;
    type_info.array_size = null;
}

pub fn tryTagConstLiteralArray(self: *SemanticAnalyzer, type_info: *ast.TypeInfo, initializer: *ast.Expr) void {
    if (type_info.base != .Array) return;
    if (type_info.is_mutable) return;
    if (type_info.array_storage == .fixed) return;
    if (!isCompileTimeArrayLiteral(self, initializer)) return;

    type_info.array_storage = .const_literal;
    if (type_info.array_size == null) {
        type_info.array_size = literalArrayLength(initializer);
    }
}

pub fn isCompileTimeArrayLiteral(self: *SemanticAnalyzer, expr: *ast.Expr) bool {
    return switch (expr.data) {
        .Array => |elements| blk: {
            for (elements) |element| {
                switch (element.data) {
                    .Literal => {},
                    .Array => if (!isCompileTimeArrayLiteral(self, element)) return false,
                    else => return false,
                }
            }
            break :blk true;
        },
        else => false,
    };
}

fn literalArrayLength(expr: *ast.Expr) usize {
    return switch (expr.data) {
        .Array => |elements| elements.len,
        else => 0,
    };
}

pub fn ensureDynamicArrayStorage(self: *SemanticAnalyzer, array_type: *const ast.TypeInfo, location: Location, usage: []const u8) bool {
    if (array_type.array_storage == .dynamic and !array_type.declared_fixed) return true;

    const storage_desc = if (array_type.array_storage == .const_literal) "const literal" else "fixed-size";

    self.reporter.reportCompileError(
        location,
        ErrorCode.ARRAY_REQUIRES_DYNAMIC_STORAGE,
        "{s} arrays cannot be used with {s}; dynamic storage is required",
        .{ storage_desc, usage },
    );
    self.fatal_error = true;
    return false;
}

/// The type an annotation names, resolved against the current record. The
/// identity is also recorded on the annotation itself, so every later
/// reader of the syntax sees the resolved type.
pub fn typeExprToTypeInfo(self: *SemanticAnalyzer, type_expr: *ast.TypeExpr) ErrorList!*ast.TypeInfo {
    try names.resolveTypeExpr(self, type_expr, self.current_module);
    const info = try ast.typeInfoFromExpr(self.allocator, type_expr);
    try completeness.checkArrayStorage(self, info, type_expr.base.location());
    return info;
}

/// The value of a `const` initializer that is a constant expression;
/// null for a `var`, whose value is never known at compile time, and for
/// any other initializer. A fault is reported here and makes `type_info`,
/// the declaration's type, poison: the name is still declared, so its uses
/// report nothing more.
pub fn constantInitializer(self: *SemanticAnalyzer, init_expr: *const ast.Expr, is_const: bool, type_info: *ast.TypeInfo) ?TokenLiteral {
    if (!is_const) return null;
    return switch (consteval.evaluate(init_expr, ConstantNames{ .analyzer = self })) {
        .value => |value| value,
        .not_constant => null,
        .fault => |fault| {
            consteval.report(self.reporter, fault.site.base.location(), fault.fault);
            self.fatal_error = true;
            type_info.* = .{ .base = .Error, .is_mutable = type_info.is_mutable };
            return null;
        },
    };
}

/// Whether `expr`, of the current module, is a constant expression with a value.
pub fn isConstantExpression(self: *SemanticAnalyzer, expr: *const ast.Expr) bool {
    return consteval.evaluate(expr, ConstantNames{ .analyzer = self }) == .value;
}

/// What `consteval` asks of analysis: the constant a name holds, and the
/// length of a fixed-size array.
const ConstantNames = struct {
    analyzer: *SemanticAnalyzer,

    fn storageOf(self: ConstantNames, expr: *const ast.Expr) ?*memory.ValueStorage {
        if (expr.data != .Variable) return null;
        const variable = (names.lookupVariable(self.analyzer, expr.data.Variable.lexeme) catch return null) orelse return null;
        return self.analyzer.memory.scope_manager.value_storage.get(variable.storage_id);
    }

    pub fn constantOf(self: ConstantNames, expr: *const ast.Expr) ?TokenLiteral {
        if (expr.data != .Variable) return null;
        const variable = (names.lookupVariable(self.analyzer, expr.data.Variable.lexeme) catch return null) orelse return null;
        return self.analyzer.constants.get(variable.storage_id);
    }

    pub fn fixedLengthOf(self: ConstantNames, expr: *const ast.Expr) ?i64 {
        const storage = self.storageOf(expr) orelse return null;
        return consteval.fixedArrayLength(storage.type_info);
    }
};

/// The part of a type that has no default value, and what kind of type it is.
const NoDefault = struct { type_info: *const ast.TypeInfo, kind: []const u8 };

/// What keeps `type_info` from having a default value, or null when it has
/// one. An enum or group has none. A struct has one when every field does, a
/// fixed array when its element does, and a union takes its first member's
/// (docs/unions.md). `open` holds the structs being walked: reaching one again
/// is E2034, reported where the struct is declared.
fn withoutDefault(self: *SemanticAnalyzer, type_info: *const ast.TypeInfo, open: *std.ArrayListUnmanaged(ast.TypeRef)) ErrorList!?NoDefault {
    switch (type_info.base) {
        .Enum => return .{ .type_info = type_info, .kind = "enum" },
        .Function => return .{ .type_info = type_info, .kind = "function" },
        .Struct, .Custom => {
            const ref = (type_info.custom_type orelse return null).resolved();
            const custom = (try self.customType(ref)) orelse return null;
            switch (custom.kind) {
                .Enum => return .{ .type_info = type_info, .kind = "enum" },
                .Group => return .{ .type_info = type_info, .kind = "group" },
                .Struct => {},
            }
            for (open.items) |outer| if (outer.eql(ref)) return null;
            try open.append(self.allocator, ref);
            defer _ = open.pop();
            for (custom.struct_fields orelse &.{}) |field| {
                if (try withoutDefault(self, field.field_type_info, open)) |missing| return missing;
            }
            return null;
        },
        .Array => {
            if (!defaultHasElements(type_info)) return null;
            return withoutDefault(self, type_info.array_type orelse return null, open);
        },
        .Union => {
            const members = (type_info.union_type orelse return null).types;
            return if (members.len == 0) null else withoutDefault(self, members[0], open);
        },
        else => return null,
    }
}

/// Whether the default of the array type `type_info` has elements: it is a
/// fixed array, or a struct field written with a length. A length still
/// waiting for its constant is taken not to be zero.
pub fn defaultHasElements(type_info: *const ast.TypeInfo) bool {
    if (type_info.array_storage == .fixed) return (type_info.array_size orelse 1) != 0;
    return type_info.declared_fixed and (type_info.declared_size orelse 1) != 0;
}

/// The type an array field written with a length is checked and stored as: the
/// fixed array it names. Any other type is itself, as is a field whose length
/// still waits for its constant.
pub fn writtenForm(self: *SemanticAnalyzer, type_info: *const ast.TypeInfo) ErrorList!*const ast.TypeInfo {
    if (type_info.base != .Array) return type_info;
    const element = type_info.array_type orelse return type_info;
    const written_element = try writtenForm(self, element);
    const fixed = type_info.declared_fixed and type_info.declared_size != null;
    if (!fixed and written_element == element) return type_info;
    const out = try self.allocator.create(ast.TypeInfo);
    out.* = type_info.*;
    out.array_type = @constCast(written_element);
    if (fixed) {
        out.array_storage = .fixed;
        out.array_size = type_info.declared_size;
        out.declared_fixed = false;
        out.declared_size = null;
    }
    return out;
}

/// The length every value of the array type `type_info` has, or null when it
/// may vary.
pub fn knownLength(type_info: *const ast.TypeInfo) ?usize {
    return if (type_info.array_storage == .fixed) type_info.array_size else type_info.declared_size;
}

/// Check an array literal of `count` elements against the fixed array it
/// makes: it has no more than the length, and the elements it leaves out have
/// a default. False after reporting an error.
pub fn checkLiteralLength(self: *SemanticAnalyzer, expected: *const ast.TypeInfo, count: usize, location: ?Location) ErrorList!bool {
    if (expected.base != .Array or expected.array_storage != .fixed) return true;
    const length = expected.array_size orelse return true;
    if (count == length) return true;
    if (count > length) {
        self.reporter.reportCompileError(location, ErrorCode.TYPE_MISMATCH, "Array length mismatch: expected {d}, got {d}", .{ length, count });
        self.fatal_error = true;
        return false;
    }
    var open: std.ArrayListUnmanaged(ast.TypeRef) = .empty;
    defer open.deinit(self.allocator);
    const missing = (try withoutDefault(self, expected.array_type orelse return true, &open)) orelse return true;
    self.reporter.reportCompileError(
        location,
        ErrorCode.REQUIRES_INITIALIZER,
        "array literal gives {d} of {d} elements, and {s} {s} has no default value for the rest",
        .{ count, length, missing.kind, try formatting.typeSpelling(self, missing.type_info) },
    );
    self.fatal_error = true;
    return false;
}

/// Check that `name`, declared as `type_info` without an initializer, has a
/// default to start from. A type that has none is reported and poisoned: the name is still
/// declared, so its uses report nothing more.
pub fn requireDefault(self: *SemanticAnalyzer, type_info: *ast.TypeInfo, name: ast.Token, location: ?Location) ErrorList!void {
    var open: std.ArrayListUnmanaged(ast.TypeRef) = .empty;
    defer open.deinit(self.allocator);
    const missing = (try withoutDefault(self, type_info, &open)) orelse return;
    self.reporter.reportCompileError(
        location,
        ErrorCode.REQUIRES_INITIALIZER,
        "'{s}' must be initialized: {s} {s} has no default value",
        .{ name.lexeme, missing.kind, try formatting.typeSpelling(self, missing.type_info) },
    );
    self.fatal_error = true;
    type_info.* = .{ .base = .Error, .is_mutable = type_info.is_mutable };
}
