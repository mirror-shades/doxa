//! Resolve shorthand enum variants from the expected type of their position.

const std = @import("std");
const ast = @import("../../../ast/ast.zig");
const TypeRef = ast.TypeRef;
const SemanticAnalyzer = @import("../semantic.zig").SemanticAnalyzer;
const ErrorCode = @import("../../../utils/errors.zig").ErrorCode;
const types_mod = @import("../../../types/types.zig");
const CustomTypeInfo = types_mod.CustomTypeInfo;
const equality = @import("equality.zig");

/// `.Red` names a variant of the enum its context expects, and nothing else
/// types it. Retype the shorthand `expr`, inferred as `actual`, by the
/// `expected` type of its position. A branching expression yields one of its
/// branches and an array literal holds its elements, so each sits in the same
/// position, and the enclosing expression takes the enum they agree on.
pub fn contextualizeEnumMember(self: *const SemanticAnalyzer, expr: *const ast.Expr, actual: *ast.TypeInfo, expected: *const ast.TypeInfo) void {
    if (expr.data == .Array) {
        const element_expected = expected.array_type orelse return;
        const element_actual = actual.array_type orelse return;
        const ref = contextualizeAll(self, expr.data.Array, element_expected) orelse return;
        retype(element_actual, ref);
        return;
    }
    const ref = contextualize(self, expr, expected) orelse return;
    retype(actual, ref);
}

/// Type every shorthand `expr` yields from `expected`, and return the enum
/// `expr` then yields, or null when it yields none or its branches disagree.
fn contextualize(self: *const SemanticAnalyzer, expr: *const ast.Expr, expected: *const ast.TypeInfo) ?TypeRef {
    const ref = switch (expr.data) {
        .EnumMember => |member| contextualEnum(self, expected, member.lexeme),
        .If => |if_expr| agree(contextualizeBranch(self, if_expr.then_branch, expected), contextualizeBranch(self, if_expr.else_branch, expected)),
        .Match => |match_expr| blk: {
            var ref: ?TypeRef = null;
            for (match_expr.cases, 0..) |case, i| {
                const arm = contextualizeBranch(self, case.body, expected);
                ref = if (i == 0) arm else agree(ref, arm);
            }
            break :blk ref;
        },
        .Block => |block| contextualizeBranch(self, block.value, expected),
        .Grouping => |inner| contextualizeBranch(self, inner, expected),
        else => null,
    } orelse return null;
    if (self.type_cache.get(expr.base.id)) |cached| retype(cached, ref);
    return ref;
}

/// The enum a branch yields once contextualized: what its shorthands take,
/// or the named type it already has.
fn contextualizeBranch(self: *const SemanticAnalyzer, branch: ?*const ast.Expr, expected: *const ast.TypeInfo) ?TypeRef {
    const expr = branch orelse return null;
    if (contextualize(self, expr, expected)) |ref| return ref;
    const inferred = self.type_cache.get(expr.base.id) orelse return null;
    return equality.refOf(inferred);
}

/// The enum every element of an array literal takes in `expected`'s element
/// position, or null when they do not all agree.
fn contextualizeAll(self: *const SemanticAnalyzer, elements: []const *ast.Expr, expected: *const ast.TypeInfo) ?TypeRef {
    var ref: ?TypeRef = null;
    for (elements, 0..) |element, i| {
        const element_ref = contextualizeBranch(self, element, expected);
        ref = if (i == 0) element_ref else agree(ref, element_ref);
    }
    return ref;
}

fn agree(a: ?TypeRef, b: ?TypeRef) ?TypeRef {
    const left = a orelse return null;
    const right = b orelse return null;
    return if (left.eql(right)) left else null;
}

/// Report a shorthand `expr` whose `expected` enum does not declare it, and
/// type it as that enum so it is not also reported as untyped. Returns whether
/// it reported.
pub fn reportUndeclaredVariant(self: *SemanticAnalyzer, expr: *const ast.Expr, actual: *ast.TypeInfo, expected: *const ast.TypeInfo, span: ast.SourceSpan) bool {
    if (expr.data != .EnumMember or !isUntypedVariant(actual)) return false;
    const ref = equality.refOf(expected) orelse return false;
    const custom = self.custom_types.get(ref) orelse return false;
    if (custom.kind != .Enum) return false;
    self.reporter.reportCompileError(
        span.location,
        ErrorCode.TYPE_MISMATCH,
        "'{s}' has no variant '{s}'",
        .{ ref.name, expr.data.EnumMember.lexeme },
    );
    self.fatal_error = true;
    retype(actual, ref);
    return true;
}

/// Give an untyped shorthand's type the enum its context chose. A type that
/// is already named keeps its identity.
fn retype(type_info: *ast.TypeInfo, ref: TypeRef) void {
    if (!isUntypedVariant(type_info)) return;
    type_info.* = .{ .base = .Custom, .custom_type = .{ .ref = ref } };
}

/// The type of a `.Variant` shorthand its context has not typed yet.
pub fn isUntypedVariant(type_info: *const ast.TypeInfo) bool {
    return type_info.base == .Enum and type_info.custom_type == null;
}

/// The enum a `.variant` shorthand denotes where `expected` is wanted: the
/// expected enum itself, or the single enum member of an expected group that
/// declares the variant.
fn contextualEnum(self: *const SemanticAnalyzer, expected: *const ast.TypeInfo, variant: []const u8) ?TypeRef {
    const ref = equality.refOf(expected) orelse return null;
    const custom = self.custom_types.get(ref) orelse return null;
    switch (custom.kind) {
        .Enum => return if (declaresVariant(custom, variant)) ref else null,
        .Group => {
            const group_id = self.group_table.idOf(ref) orelse return null;
            var found: ?TypeRef = null;
            for (self.group_table.members(group_id) orelse &.{}) |member| {
                if (member.kind != .Enum) continue;
                const member_type = self.custom_types.get(member.ref) orelse continue;
                if (!declaresVariant(member_type, variant)) continue;
                if (found != null) return null; // two members declare it: ambiguous
                found = member.ref;
            }
            return found;
        },
        .Struct => return null,
    }
}

fn declaresVariant(custom: CustomTypeInfo, variant: []const u8) bool {
    for (custom.enum_variants orelse &.{}) |declared| {
        if (std.mem.eql(u8, declared.name, variant)) return true;
    }
    return false;
}
