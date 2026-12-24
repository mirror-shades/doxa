//! Group widening, union membership and canonical union construction.

const std = @import("std");
const ast = @import("../../../ast/ast.zig");
const TypeRef = ast.TypeRef;
const SemanticAnalyzer = @import("../semantic.zig").SemanticAnalyzer;
const equality = @import("equality.zig");

/// The group a type names, when it names one.
pub fn groupOf(self: *const SemanticAnalyzer, type_info: *const ast.TypeInfo) ?TypeRef {
    if (type_info.base != .Custom) return null;
    const ref = equality.refOf(type_info) orelse return null;
    const custom = self.custom_types.get(ref) orelse return null;
    return if (custom.kind == .Group) ref else null;
}

/// Whether `actual_member` is a value of the union member `exp_member`: the same
/// type, or a member of the group it is.
pub fn typeMatchesUnionMember(self: *const SemanticAnalyzer, exp_member: *const ast.TypeInfo, actual_member: *const ast.TypeInfo) bool {
    if (equality.typesEqual(self, exp_member, actual_member)) return true;
    // A group accepts each of its members.
    if (groupOf(self, exp_member)) |group| return typeWidensToGroup(self, group, actual_member);
    return false;
}

fn typeIsGroupMember(self: *const SemanticAnalyzer, group: TypeRef, actual: *const ast.TypeInfo) bool {
    const actual_ref = equality.refOf(actual) orelse return false;
    const group_id = self.group_table.idOf(group) orelse return false;
    for (self.group_table.members(group_id) orelse return false) |member| {
        if (member.ref.eql(actual_ref)) return true;
    }
    return false;
}

/// True when `actual` is assignable to `group` on its own: it is one of the
/// group's members, it is the group itself, or it is a group whose every member
/// is one of `group`'s. A group is the union of its members (`docs/groups.md`
/// 3.1), so a group fits wherever all of its members do, and `nothing`, which
/// no group holds, fits none.
fn typeWidensToGroup(self: *const SemanticAnalyzer, group: TypeRef, actual: *const ast.TypeInfo) bool {
    if (actual.base == .Custom) {
        if (equality.refOf(actual)) |ref| if (ref.eql(group)) return true;
    }
    if (groupOf(self, actual)) |inner| return groupWithin(self, inner, group);
    return typeIsGroupMember(self, group, actual);
}

/// Whether every flattened member of `inner` is a member of `outer`.
fn groupWithin(self: *const SemanticAnalyzer, inner: TypeRef, outer: TypeRef) bool {
    const inner_id = self.group_table.idOf(inner) orelse return false;
    const outer_id = self.group_table.idOf(outer) orelse return false;
    const outer_members = self.group_table.members(outer_id) orelse return false;
    for (self.group_table.members(inner_id) orelse return false) |member| {
        for (outer_members) |candidate| {
            if (candidate.ref.eql(member.ref)) break;
        } else return false;
    }
    return true;
}

/// A group accepts a union if it accepts each of its members.
pub fn widensToGroup(self: *const SemanticAnalyzer, expected: *const ast.TypeInfo, actual: *const ast.TypeInfo) bool {
    const group = groupOf(self, expected) orelse return false;
    if (actual.base != .Union) return typeWidensToGroup(self, group, actual);
    const actual_union = actual.union_type orelse return false;
    for (actual_union.types) |member| {
        if (!typeWidensToGroup(self, group, member)) return false;
    }
    return true;
}

/// Order two named types deterministically: by defining record, then name.
fn refOrder(a: TypeRef, b: TypeRef) std.math.Order {
    if (a.module != b.module) return std.math.order(a.module, b.module);
    return std.mem.order(u8, a.name, b.name);
}

/// The canonical order of union members: by base, then by what tells two
/// members of one base apart — a named type's identity, an array's element
/// and size. A part that is missing (an untyped `.Variant`, an array with
/// no element yet) orders first. Members it calls equal are equal types or
/// ones it cannot tell apart (functions), and a stable sort keeps those in
/// written order, so the result is a function of the program alone.
pub fn unionMemberOrder(a: *const ast.TypeInfo, b: *const ast.TypeInfo) std.math.Order {
    const by_base = std.math.order(@intFromEnum(a.base), @intFromEnum(b.base));
    if (by_base != .eq) return by_base;
    switch (a.base) {
        .Enum, .Struct, .Custom => {
            const ra = equality.refOf(a);
            const rb = equality.refOf(b);
            if (ra == null or rb == null) return std.math.order(@intFromBool(ra != null), @intFromBool(rb != null));
            return refOrder(ra.?, rb.?);
        },
        .Array => {
            const ea = a.array_type;
            const eb = b.array_type;
            if (ea == null or eb == null) return std.math.order(@intFromBool(ea != null), @intFromBool(eb != null));
            const by_element = unionMemberOrder(ea.?, eb.?);
            if (by_element != .eq) return by_element;
            // A dynamic array orders before every fixed size.
            const sa = a.array_size;
            const sb = b.array_size;
            if (sa == null or sb == null) return std.math.order(@intFromBool(sa != null), @intFromBool(sb != null));
            return std.math.order(sa.?, sb.?);
        },
        else => return .eq,
    }
}

/// Canonicalize a slice of *TypeInfo (dedup + stable order).
fn canonicalizeUnion(
    self: *const SemanticAnalyzer,
    allocator: std.mem.Allocator,
    members: []const *ast.TypeInfo,
) ![]*ast.TypeInfo {
    var list: std.ArrayListUnmanaged(*ast.TypeInfo) = .empty;
    defer list.deinit(allocator);

    outer: for (members) |m| {
        for (list.items) |e| if (equality.typesEqual(self, e, m)) continue :outer;
        try list.append(allocator, m);
    }

    std.sort.block(*ast.TypeInfo, list.items, {}, struct {
        fn lessThan(_: void, a: *ast.TypeInfo, b: *ast.TypeInfo) bool {
            return unionMemberOrder(a, b) == .lt;
        }
    }.lessThan);

    return try list.toOwnedSlice(allocator);
}

pub fn flattenUnionType(self: *SemanticAnalyzer, union_type: *ast.UnionType) !*ast.UnionType {
    var scratch: std.ArrayListUnmanaged(*ast.TypeInfo) = .empty;
    defer scratch.deinit(self.allocator);

    for (union_type.types) |member_type| {
        if (member_type.base == .Union) {
            if (member_type.union_type) |nested_union| {
                const nested_flat = try flattenUnionType(self, nested_union);
                for (nested_flat.types) |nm| try scratch.append(self.allocator, nm);
            } else {
                try scratch.append(self.allocator, member_type);
            }
        } else {
            try scratch.append(self.allocator, member_type);
        }
    }

    const unique = try canonicalizeUnion(self, self.allocator, scratch.items);

    const flattened = try self.allocator.create(ast.UnionType);
    flattened.* = .{
        .types = unique,
    };
    return flattened;
}

pub fn createUnionType(self: *SemanticAnalyzer, types: []*ast.TypeInfo) !*ast.TypeInfo {
    var flat: std.ArrayListUnmanaged(*ast.TypeInfo) = .empty;
    defer flat.deinit(self.allocator);

    for (types) |ti| {
        if (ti.base == .Union) {
            if (ti.union_type) |u| {
                const f = try flattenUnionType(self, u);
                for (f.types) |m| try flat.append(self.allocator, m);
            } else {
                try flat.append(self.allocator, ti);
            }
        } else {
            try flat.append(self.allocator, ti);
        }
    }

    const unique = try canonicalizeUnion(self, self.allocator, flat.items);
    if (unique.len == 1) return unique[0];

    const ut = try self.allocator.create(ast.UnionType);
    ut.* = .{ .types = unique };

    const out = try ast.TypeInfo.createDefault(self.allocator);
    out.* = .{ .base = .Union, .union_type = ut, .is_mutable = false };
    return out;
}

pub fn subtractTypeFromUnion(self: *SemanticAnalyzer, union_type_info: *const ast.TypeInfo, target: *const ast.TypeInfo) !*ast.TypeInfo {
    if (union_type_info.base != .Union or union_type_info.union_type == null) {
        const copy = try ast.TypeInfo.createDefault(self.allocator);
        copy.* = union_type_info.*;
        return copy;
    }
    const u = union_type_info.union_type.?;
    var remaining: std.ArrayListUnmanaged(*ast.TypeInfo) = .empty;
    defer remaining.deinit(self.allocator);
    for (u.types) |member| {
        if (!equality.typesEqual(self, target, member)) try remaining.append(self.allocator, member);
    }
    if (remaining.items.len == 0) {
        const nothing = try ast.TypeInfo.createDefault(self.allocator);
        nothing.* = .{ .base = .Nothing };
        return nothing;
    }
    if (remaining.items.len == 1) return remaining.items[0];
    return try createUnionType(self, remaining.items);
}

test "union members order totally, whatever order they are written in" {
    var int_t = ast.TypeInfo{ .base = .Int };
    var float_t = ast.TypeInfo{ .base = .Float };
    var string_t = ast.TypeInfo{ .base = .String };
    var ints = ast.TypeInfo{ .base = .Array, .array_type = &int_t };
    var floats = ast.TypeInfo{ .base = .Array, .array_type = &float_t };
    var strings = ast.TypeInfo{ .base = .Array, .array_type = &string_t };
    var fixed_ints = ast.TypeInfo{ .base = .Array, .array_type = &int_t, .array_size = 3 };
    var no_element = ast.TypeInfo{ .base = .Array };
    const expected = [_]*ast.TypeInfo{ &no_element, &ints, &fixed_ints, &floats, &strings };

    // Every rotation of the members sorts to one order.
    var members = [_]*ast.TypeInfo{ &strings, &fixed_ints, &no_element, &floats, &ints };
    for (0..members.len) |_| {
        std.mem.rotate(*ast.TypeInfo, &members, 1);
        var sorted = members;
        std.sort.block(*ast.TypeInfo, &sorted, {}, struct {
            fn lessThan(_: void, a: *ast.TypeInfo, b: *ast.TypeInfo) bool {
                return unionMemberOrder(a, b) == .lt;
            }
        }.lessThan);
        try std.testing.expectEqualSlices(*ast.TypeInfo, &expected, &sorted);
    }
    try std.testing.expectEqual(std.math.Order.lt, unionMemberOrder(&string_t, &ints));
    try std.testing.expectEqual(std.math.Order.gt, unionMemberOrder(&float_t, &int_t));
}
