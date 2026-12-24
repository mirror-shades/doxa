//! Check assignability after contextualizing literals and enum shorthands.

const std = @import("std");
const ast = @import("../../../ast/ast.zig");
const SemanticAnalyzer = @import("../semantic.zig").SemanticAnalyzer;
const ErrorCode = @import("../../../utils/errors.zig").ErrorCode;
const type_ops = @import("../type_ops.zig");
const infer_type = @import("../infer_type.zig");
const conversions = @import("conversions.zig");
const enum_context = @import("enum_context.zig");
const equality = @import("equality.zig");
const formatting = @import("formatting.zig");
const unions = @import("unions.zig");

/// The array a literal in a position of type `expected` is typed by: `expected`
/// itself, or the one array member of a union. Null when there is none, or when
/// a union has several, since the literal then has to say which it is.
pub fn arrayContext(expected: *const ast.TypeInfo) ?*const ast.TypeInfo {
    if (expected.base == .Array) return expected;
    if (expected.base != .Union) return null;
    var found: ?*const ast.TypeInfo = null;
    for ((expected.union_type orelse return null).types) |member| {
        if (member.base != .Array) continue;
        if (found != null) return null;
        found = member;
    }
    return found;
}

/// An array literal is typed by the array its context expects, as an integer
/// literal is by the number type: each element is checked against the
/// expected element type (a nested literal in turn), and the literal takes
/// that element type and storage. So `[]` under `int[]` is an `int[]`,
/// `[65, 66]` under `byte[]` holds bytes, and a literal initializing an
/// `int[3]` is laid out fixed — codegen reads all of it from the literal.
fn contextualizeArrayLiteral(self: *SemanticAnalyzer, expected: *const ast.TypeInfo, actual: *ast.TypeInfo, elements: []const *ast.Expr, span: ast.SourceSpan) infer_type.SemanticError!void {
    if (!try type_ops.checkLiteralLength(self, expected, elements.len, span.location)) return;
    if (expected.array_type) |element_type| {
        for (elements) |element| {
            const element_actual = try infer_type.inferTypeFromExpr(self, element);
            if (!conversions.adoptByteLiteral(self, element, element_actual, element_type)) return;
            try unifyTypesExpr(self, element_type, element_actual, element, span);
        }
    }
    actual.array_type = expected.array_type orelse actual.array_type;
    actual.array_storage = expected.array_storage;
    actual.array_size = expected.array_size;
}

/// Check a value stored into an array element (`xs[i] is v`, `@push`,
/// `@insert`) against the element type. An element store is an operator
/// position, where a runtime number widens; an array literal stored there is
/// still typed by the element type it lands in.
pub fn unifyElement(self: *SemanticAnalyzer, element_type: *const ast.TypeInfo, value_type: *ast.TypeInfo, value: *ast.Expr, span: ast.SourceSpan) !void {
    enum_context.contextualizeEnumMember(self, value, value_type, element_type);
    try unifyTypesExpr(self, element_type, value_type, if (value.data == .Array) value else null, span);
}

pub fn unifyTypes(self: *SemanticAnalyzer, expected: *const ast.TypeInfo, actual: *ast.TypeInfo, span: ast.SourceSpan) !void {
    return unifyTypesExpr(self, expected, actual, null, span);
}

pub fn unifyTypesExpr(self: *SemanticAnalyzer, expected: *const ast.TypeInfo, actual: *ast.TypeInfo, actual_expr: ?*ast.Expr, span: ast.SourceSpan) !void {
    // A failed expression already has its error.
    if (expected.base == .Error or actual.base == .Error) return;
    if (actual_expr) |expr| enum_context.contextualizeEnumMember(self, expr, actual, expected);

    // Two shorthands with no context yet agree; their context types both.
    if (enum_context.isUntypedVariant(expected) and enum_context.isUntypedVariant(actual)) return;
    if (actual_expr) |expr| if (enum_context.reportUndeclaredVariant(self, expr, actual, expected, span)) return;
    if (actual_expr) |expr| if (expr.data == .Array) if (arrayContext(expected)) |context| {
        return contextualizeArrayLiteral(self, context, actual, expr.data.Array, span);
    };

    if (unions.widensToGroup(self, expected, actual)) return;
    if (expected.base == .Union) {
        if (expected.union_type) |expected_union| {
            if (actual.base != .Union or actual.union_type != null) {
                return checkUnion(self, expected_union, actual, span);
            }
        }
    }
    // Unions must be narrowed with 'as' or 'match' before assignment to a non-union type.
    if (actual.base == .Union) {
        self.reporter.reportCompileError(
            span.location,
            ErrorCode.TYPE_MISMATCH,
            "{s} is not assignable to type {s}; use 'as' or 'match' to narrow the union",
            try formatting.typeLabels(self, actual, expected),
        );
        self.fatal_error = true;
        return;
    }

    if (expected.base == .Array and actual.base == .Array) {
        if (type_ops.knownLength(expected)) |want| if (type_ops.knownLength(actual)) |got| if (want != got) {
            self.reporter.reportCompileError(span.location, ErrorCode.TYPE_MISMATCH, "Array length mismatch: expected {d}, got {d}", .{ want, got });
            self.fatal_error = true;
            return;
        };
    }

    if (equality.typesEqual(self, expected, actual)) return checkStructure(self, expected, actual, span);
    if (conversions.checkNumeric(self, expected, actual, actual_expr, span)) return;

    if (expected.base == .Array and actual.base == .Array) {
        if (expected.array_type) |e| if (actual.array_type) |a| {
            // An array literal was typed by its context above; an array
            // value keeps its elements' type. Converting each would be a
            // new array, so `int[]` is no more a `float[]` than an `int`
            // variable is a `float`, and an array of a group's member is
            // not an array of the group. Nested arrays recurse to the
            // elements that differ.
            if (e.base != .Array or a.base != .Array) {
                self.reporter.reportCompileError(
                    span.location,
                    ErrorCode.TYPE_MISMATCH,
                    "{s} is not assignable to type {s}; an array's elements are not converted",
                    try formatting.typeLabels(self, actual, expected),
                );
                self.fatal_error = true;
                return;
            }
            try unifyTypesExpr(self, e, a, null, span);
        };
        return;
    }

    // A named type is the same type however it is spelled: an enum
    // reference or value can arrive as `.Enum` or `.Custom` with the same
    // identity, and the inline-Zig signature parser spells enums as
    // `.Enum`. Identity decides.
    const expected_named = expected.base == .Enum or expected.base == .Custom;
    const actual_named = actual.base == .Enum or actual.base == .Custom;
    if (expected_named and actual_named) {
        if (equality.refOf(expected)) |er| if (equality.refOf(actual)) |ar| if (er.eql(ar)) return;
    }

    self.reporter.reportCompileError(
        span.location,
        ErrorCode.TYPE_MISMATCH,
        "{s} is not assignable to type {s}",
        try formatting.typeLabels(self, actual, expected),
    );
    self.fatal_error = true;
}

/// Check all members when both sides are unions, otherwise just the
/// single value entering the destination union.
fn checkUnion(self: *SemanticAnalyzer, expected: *const ast.UnionType, actual: *const ast.TypeInfo, span: ast.SourceSpan) !void {
    if (actual.base == .Union) {
        for (actual.union_type.?.types) |member| {
            if (!try checkUnionMember(self, expected, member, true, span)) return;
        }
    } else {
        _ = try checkUnionMember(self, expected, actual, false, span);
    }
}

fn checkUnionMember(self: *SemanticAnalyzer, expected: *const ast.UnionType, member: *const ast.TypeInfo, from_union: bool, span: ast.SourceSpan) !bool {
    for (expected.types) |candidate| {
        if (unions.typeMatchesUnionMember(self, candidate, member)) return true;
    }
    const listed = try formatting.unionLabel(self, expected);
    defer self.allocator.free(listed);
    self.reporter.reportCompileError(
        span.location,
        ErrorCode.TYPE_MISMATCH,
        "Type mismatch: expected union ({s}), got {s}{s}",
        .{ listed, if (from_union) "member of kind " else "", try formatting.typeSpelling(self, member) },
    );
    self.fatal_error = true;
    return false;
}

/// Recurse through matching containers to check their nested storage.
fn checkStructure(self: *SemanticAnalyzer, expected: *const ast.TypeInfo, actual: *ast.TypeInfo, span: ast.SourceSpan) infer_type.SemanticError!void {
    switch (expected.base) {
        .Array => {
            if (expected.array_type) |e|
                if (actual.array_type) |a|
                    try unifyTypesExpr(self, e, a, null, span);
        },
        .Struct, .Custom => {
            if (expected.struct_fields) |efs| {
                if (actual.struct_fields) |afs| {
                    if (efs.len != afs.len) {
                        self.reporter.reportCompileError(
                            span.location,
                            ErrorCode.STRUCT_FIELD_COUNT_MISMATCH,
                            "Struct field count mismatch: expected {}, got {}",
                            .{ efs.len, afs.len },
                        );
                        self.fatal_error = true;
                        return;
                    }
                    for (efs, afs) |ef, af| {
                        if (!std.mem.eql(u8, ef.name, af.name)) {
                            self.reporter.reportCompileError(
                                span.location,
                                ErrorCode.STRUCT_FIELD_NAME_MISMATCH,
                                "Struct field name mismatch: expected '{s}', got '{s}'",
                                .{ ef.name, af.name },
                            );
                            self.fatal_error = true;
                            return;
                        }
                        try unifyTypesExpr(self, ef.type_info, af.type_info, null, span);
                    }
                }
            }
        },
        else => {},
    }
}
