//! Peek displays and reflected names for boxed types.

const std = @import("std");
const ast = @import("../../../ast/ast.zig");
const Location = @import("../../../utils/reporting.zig").Location;
const generator = @import("../generator.zig");
const ir = @import("../register/ir.zig");
const Lowering = generator.Lowering;
const Error = generator.Error;
const HIRType = ir.HIRType;
const ValueId = ir.ValueId;

pub fn peek(l: *Lowering, node: ast.NodeId, e: *ast.Expr, location: Location) Error!?ValueId {
    const ty = try l.g.typeOf(e);
    try l.g.markReflected(ty);
    const v = try l.expr(e) orelse return null;
    const shown_type = if (ty == .Array and ty.Array.size != null) try l.dynamicOf(ty) else ty;
    const shown = try l.convert(v, ty, shown_type);

    // A variant read through its enum (`Color.Red`) or its group
    // (`Error.IOError.NotFound`) names no variable.
    const through_group = if (l.g.resolutionOf(e)) |resolved| resolved == .group_variant else false;
    const through_enum = e.data == .FieldAccess and
        if (l.g.resolutionOf(e.data.FieldAccess.object)) |resolved| resolved == .type else false;
    const names_variant = through_group or through_enum;
    var display: ir.PeekDisplay = .{
        .path = if (names_variant) null else l.g.semantic.peek_paths.get(node),
    };
    if (ty.isBoxed()) {
        const names = try memberNames(l, ty);
        display.members = names;
        if (ty == .Union) {
            if (try collapseWrittenGroups(l, e, ty, names)) |collapsed| {
                display.members = collapsed.names;
                display.member_slots = collapsed.slots;
            }
        }
    }
    const saved = try l.enter(location);
    defer l.leave(saved);
    try l.effect(.{ .peek = .{ .operand = shown, .display = display } });
    return v;
}

/// The names a peek lists for a box's members.
fn memberNames(l: *Lowering, boxed: HIRType) Error![]const []const u8 {
    if (boxed == .Group) {
        const members = l.g.semantic.group_table.members(boxed.Group) orelse &.{};
        const names = try l.g.alloc.alloc([]const u8, members.len);
        for (members, names) |member, *name| name.* = member.qualifier;
        return names;
    }
    const names = try l.g.alloc.alloc([]const u8, boxed.Union.members.len);
    for (boxed.Union.members, names) |member, *name| name.* = try displayName(l, member.*);
    return names;
}

/// How a type is shown to the user.
pub fn displayName(l: *Lowering, ty: HIRType) Error![]const u8 {
    const s = l.g.semantic;
    return switch (ty) {
        .Int => "int",
        .Float => "float",
        .String => "string",
        .Tetra => "tetra",
        .Byte => "byte",
        .Nothing => "nothing",
        .Array => |a| try std.fmt.allocPrint(l.g.alloc, "{s}[]", .{try displayName(l, a.element.*)}),
        .Struct => |id| s.struct_table.displayName(id) orelse try std.fmt.allocPrint(l.g.alloc, "(struct#{})", .{id}),
        .Enum => |id| s.enum_table.displayName(id) orelse try std.fmt.allocPrint(l.g.alloc, "(enum#{})", .{id}),
        .Group => |id| s.group_table.displayName(id) orelse try std.fmt.allocPrint(l.g.alloc, "(group#{})", .{id}),
        .Function => "function",
        .Union => |u| blk: {
            var list: std.ArrayListUnmanaged(u8) = .empty;
            for (u.members, 0..) |m, i| {
                if (i > 0) try list.appendSlice(l.g.alloc, " | ");
                try list.appendSlice(l.g.alloc, try displayName(l, m.*));
            }
            break :blk list.items;
        },
        .Unknown => "unknown",
        .Poison => "poison",
    };
}

const CollapsedMembers = struct { names: []const []const u8, slots: []const u32 };

/// The display list of a union whose written type names groups: each member
/// flattened from a written group is shown as that group, once, at the place
/// of its first member. Null when the written type names no group.
fn collapseWrittenGroups(l: *Lowering, e: *ast.Expr, union_type: HIRType, member_names: []const []const u8) Error!?CollapsedMembers {
    const written = try l.g.typeInfoOf(e);
    if (written.base != .Union) return null;
    var groups: std.ArrayListUnmanaged(u32) = .empty;
    try collectWrittenGroups(l, written, &groups);
    if (groups.items.len == 0) return null;

    const members = union_type.Union.members;
    var names: std.ArrayListUnmanaged([]const u8) = .empty;
    const slots = try l.g.alloc.alloc(u32, members.len);
    var slot_groups: std.ArrayListUnmanaged(?u32) = .empty;
    for (members, member_names, slots) |member, member_name, *slot| {
        const group = writtenGroupOf(l, member.*, groups.items);
        const existing = if (group) |gid| for (slot_groups.items, 0..) |slot_group, idx| {
            if (slot_group == gid) break idx;
        } else null else null;
        if (existing) |idx| {
            slot.* = @intCast(idx);
            continue;
        }
        slot.* = @intCast(names.items.len);
        try names.append(l.g.alloc, if (group) |gid| l.g.semantic.group_table.displayName(gid).? else member_name);
        try slot_groups.append(l.g.alloc, group);
    }
    return .{ .names = names.items, .slots = slots };
}

fn collectWrittenGroups(l: *Lowering, written: *const ast.TypeInfo, groups: *std.ArrayListUnmanaged(u32)) Error!void {
    const ut = written.union_type orelse return;
    for (ut.types) |member| {
        if (member.base == .Union) {
            try collectWrittenGroups(l, member, groups);
            continue;
        }
        const custom = member.custom_type orelse continue;
        const gid = l.g.semantic.group_table.idOf(custom.resolved()) orelse continue;
        try groups.append(l.g.alloc, gid);
    }
}

/// The first of `groups` that flattened into the union member `member`.
fn writtenGroupOf(l: *Lowering, member: HIRType, groups: []const u32) ?u32 {
    for (groups) |gid| {
        for (l.g.semantic.group_table.members(gid) orelse &.{}) |group_member| {
            if (member.eql(generator.groupMemberType(group_member))) return gid;
        }
    }
    return null;
}
