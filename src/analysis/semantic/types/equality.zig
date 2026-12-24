//! Named identity, structural equality and fixed lengths for borrowed storage.

const ast = @import("../../../ast/ast.zig");
const TypeRef = ast.TypeRef;
const SemanticAnalyzer = @import("../semantic.zig").SemanticAnalyzer;
const enum_context = @import("enum_context.zig");

/// The resolved identity of a named type, or null for an anonymous one.
pub fn refOf(type_info: *const ast.TypeInfo) ?TypeRef {
    const custom = type_info.custom_type orelse return null;
    return custom.resolved();
}

/// Whether `base` spells a named type: an enum, a struct, or a group or type
/// written by name.
fn isNamedBase(base: ast.Type) bool {
    return base == .Enum or base == .Struct or base == .Custom;
}

/// Structural equality for TypeInfo. Named types are equal exactly when they
/// are the same declaration: two modules' `Node` are different types. A
/// resolved named type is the same type however it is spelled (`.Enum`,
/// `.Struct` or `.Custom`).
pub fn typesEqual(self: *const SemanticAnalyzer, a: *const ast.TypeInfo, b: *const ast.TypeInfo) bool {
    if (isNamedBase(a.base) and isNamedBase(b.base)) {
        // A `.Blue` shorthand its context has not typed yet carries no type of
        // its own and is compatible with any named type; otherwise identities
        // must agree.
        const ra = refOf(a) orelse return enum_context.isUntypedVariant(a) or a.base == .Custom;
        const rb = refOf(b) orelse return enum_context.isUntypedVariant(b) or b.base == .Custom;
        return ra.eql(rb);
    }
    if (a.base != b.base) return false;

    switch (a.base) {
        .Int, .Byte, .Float, .String, .Tetra, .Nothing, .Error => return true,

        .Enum, .Struct, .Custom => unreachable,

        .Array => {
            // An array literal without element type info is compatible with any array.
            if (a.array_type != null and b.array_type != null) {
                return typesEqual(self, a.array_type.?, b.array_type.?);
            }
            return true;
        },

        .Function => {
            if (a.function_type == null or b.function_type == null) return false;
            const af = a.function_type.?;
            const bf = b.function_type.?;
            if (af.params.len != bf.params.len) return false;
            for (af.params, bf.params) |ap, bp| {
                if (!typesEqual(self, &ap, &bp)) return false;
            }
            return typesEqual(self, af.return_type, bf.return_type);
        },

        .Union => {
            // Flattened before compare; compared as sets (order-independent).
            if (a.union_type == null or b.union_type == null) return false;
            const au = a.union_type.?;
            const bu = b.union_type.?;
            if (au.types.len != bu.types.len) return false;
            for (au.types) |amt| {
                for (bu.types) |bmt| {
                    if (typesEqual(self, amt, bmt)) break;
                } else return false;
            }
            return true;
        },
    }
}

/// The length of a fixed array dimension, or null for a dynamic one, as the
/// storage is laid out (`type_lowering`).
fn fixedLength(type_info: *const ast.TypeInfo) ?usize {
    return if (type_info.array_storage == .fixed) type_info.array_size else null;
}

/// Whether storage of type `a` can be lent to a `^` parameter of type `b`,
/// two types `typesEqual` already matched: no array dimension is fixed in
/// both with two lengths. `typesEqual` compares only elements. A fixed array
/// may be lent to a dynamic parameter, and comes back with its length
/// checked; two fixed lengths that differ are known now (docs/alias.md).
pub fn fixedLengthsAgree(self: *const SemanticAnalyzer, a: *const ast.TypeInfo, b: *const ast.TypeInfo) bool {
    switch (a.base) {
        .Array => {
            if (b.base != .Array) return true;
            if (fixedLength(a)) |la| if (fixedLength(b)) |lb| if (la != lb) return false;
            const ea = a.array_type orelse return true;
            const eb = b.array_type orelse return true;
            return fixedLengthsAgree(self, ea, eb);
        },
        .Union => {
            const ua = a.union_type orelse return true;
            const ub = b.union_type orelse return true;
            for (ua.types) |am| {
                for (ub.types) |bm| {
                    if (typesEqual(self, am, bm) and fixedLengthsAgree(self, am, bm)) break;
                } else return false;
            }
            return true;
        },
        else => return true,
    }
}
