//! Type spellings and disambiguated diagnostic labels.

const std = @import("std");
const ast = @import("../../../ast/ast.zig");
const TypeRef = ast.TypeRef;
const SemanticAnalyzer = @import("../semantic.zig").SemanticAnalyzer;
const type_spelling = @import("../../../common/type_spelling.zig");
const equality = @import("equality.zig");

/// `type_info` as a program writes it: `int`, `Point[]`, `int[3][2]`,
/// `int | string` (`type_spelling`). Allocated in the analysis allocator,
/// which outlives every diagnostic.
pub fn typeSpelling(self: *const SemanticAnalyzer, type_info: *const ast.TypeInfo) ![]const u8 {
    return type_spelling.alloc(self.allocator, type_info);
}

/// `typeSpelling`, for a report that cannot fail: out of memory, the type's
/// keyword alone.
pub fn typeName(self: *const SemanticAnalyzer, type_info: *const ast.TypeInfo) []const u8 {
    return typeSpelling(self, type_info) catch type_spelling.baseKeyword(type_info.base);
}

/// The names a diagnostic shows for two types it compares, as a program
/// spells them. Two distinct types that share a declared name (`a.Node`,
/// `b.Node`) are told apart by the stable names of the modules that declare
/// them.
pub fn typeLabels(self: *const SemanticAnalyzer, a: *const ast.TypeInfo, b: *const ast.TypeInfo) !struct { []const u8, []const u8 } {
    const ref_a = equality.refOf(a);
    const ref_b = equality.refOf(b);
    if (ref_a != null and ref_b != null and !ref_a.?.eql(ref_b.?) and std.mem.eql(u8, ref_a.?.name, ref_b.?.name)) {
        return .{ try qualifiedLabel(self, ref_a.?), try qualifiedLabel(self, ref_b.?) };
    }
    return .{ try typeSpelling(self, a), try typeSpelling(self, b) };
}

fn qualifiedLabel(self: *const SemanticAnalyzer, ref: TypeRef) ![]const u8 {
    return std.fmt.allocPrint(self.allocator, "{s} (from {s})", .{ ref.name, self.graph.moduleName(ref.module) });
}

pub fn unionLabel(self: *SemanticAnalyzer, union_type: *const ast.UnionType) ![]u8 {
    var list: std.ArrayListUnmanaged(u8) = .empty;
    for (union_type.types, 0..) |m, i| {
        if (i > 0) try list.appendSlice(self.allocator, " | ");
        try list.appendSlice(self.allocator, try typeSpelling(self, m));
    }
    return list.toOwnedSlice(self.allocator);
}
