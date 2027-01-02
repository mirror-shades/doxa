//! Where a store goes, when evaluating what it stores can change that.
//!
//! `items[0].v is reset()` stores into the element `items` has once `reset`
//! has run, which may have replaced the array. So the path to the place is
//! walked again after the value: its indexes, and any call it goes through,
//! are evaluated once, before the value, and only the names, fields and
//! elements are read again. A value that cannot change what the path names,
//! which is nearly every one, costs nothing.

const std = @import("std");
const ast = @import("../../../ast/ast.zig");
const generator = @import("../generator.zig");
const ir = @import("../register/ir.zig");
const structs = @import("structs.zig");
const Lowering = generator.Lowering;
const Error = generator.Error;
const ValueId = ir.ValueId;

const Pin = struct { node: ast.NodeId, value: ValueId };

/// An array or a struct a store goes into, named by a path.
pub const Place = struct {
    path: *ast.Expr,
    /// The struct the path is read as; null for an array.
    struct_id: ?ir.StructId,
    /// What the path named before the value was evaluated.
    before: ValueId,
    /// What the path evaluates once. Null when the value cannot move it.
    pins: ?[]const Pin,

    /// What the path names now, once the value is evaluated.
    pub fn now(self: Place, l: *Lowering) Error!ValueId {
        const pins = self.pins orelse return self.before;
        // A path whose calls and indexes are pinned cannot diverge.
        return (try walk(l, self.path, self.struct_id, pins)).?;
    }

    /// `value`, of `ty`, evaluated for what the path named before, as it is
    /// stored into `container`, what the path names now.
    pub fn moved(self: Place, l: *Lowering, container: ValueId, value: ValueId, ty: ir.HIRType) Error!ValueId {
        return if (self.pins == null) value else l.placeIn(container, value, ty, false);
    }
};

/// Find the place `path` names, before `values` are evaluated and stored into
/// it. Null when control leaves the path.
pub fn find(l: *Lowering, path: *ast.Expr, struct_id: ?ir.StructId, values: []const *const ast.Expr) Error!?Place {
    const moves = generator.readsStorage(path) and for (values) |value| {
        if (try changes(l, value, try rootOf(l, path))) break true;
    } else false;
    if (!moves) return .{ .path = path, .struct_id = struct_id, .before = try walk(l, path, struct_id, &.{}) orelse return null, .pins = null };
    var pins: std.ArrayListUnmanaged(Pin) = .empty;
    if (!try pin(l, path, &pins)) return null;
    return .{ .path = path, .struct_id = struct_id, .before = (try walk(l, path, struct_id, pins.items)).?, .pins = pins.items };
}

fn walk(l: *Lowering, path: *ast.Expr, struct_id: ?ir.StructId, pins: []const Pin) Error!?ValueId {
    for (pins) |p| try l.pinned.put(l.g.alloc, p.node, p.value);
    defer for (pins) |p| {
        _ = l.pinned.remove(p.node);
    };
    return if (struct_id) |id| structs.objectOf(l, path, id) else l.expr(path);
}

/// Evaluate what `path` must evaluate only once, in order. False when control
/// leaves it.
fn pin(l: *Lowering, path: *ast.Expr, pins: *std.ArrayListUnmanaged(Pin)) Error!bool {
    var once = path;
    switch (path.data) {
        .Variable, .This, .Held => return true,
        .Grouping => |inner| return if (inner) |x| pin(l, x, pins) else true,
        .FieldAccess => |fa| return pin(l, fa.object, pins),
        .Index => |idx| {
            if (!try pin(l, idx.array, pins)) return false;
            if (idx.index.data == .Literal) return true;
            once = idx.index;
        },
        else => {},
    }
    try pins.append(l.g.alloc, .{ .node = once.base.id, .value = try l.expr(once) orelse return false });
    return true;
}

/// The variable a path is rooted at.
const Root = union(enum) {
    /// A local, or a by-value parameter: only this body names it.
    own: u32,
    global: u32,
    /// A `^` parameter, the receiver, or a view: storage others may name.
    shared,
};

fn rootOf(l: *Lowering, path: *const ast.Expr) Error!Root {
    var at = path;
    while (true) at = switch (at.data) {
        .Variable => {
            const target = try l.g.storeTarget(&at.base);
            if (target.global) return .{ .global = target.storage };
            if (l.g.semantic.elements.views.contains(target.storage)) return .shared;
            return switch (l.local(target.storage)) {
                .ssa, .slot => .{ .own = target.storage },
                .alias, .element => .shared,
            };
        },
        .Grouping => |inner| inner orelse return .shared,
        .FieldAccess => |fa| fa.object,
        .Index => |idx| idx.array,
        else => return .shared,
    };
}

/// Whether evaluating `e` may change what a path rooted at `root` names: a
/// call in it changes that variable, or `e` is a form not looked into.
fn changes(l: *Lowering, e: *const ast.Expr, root: Root) Error!bool {
    switch (e.data) {
        .Literal, .Variable, .This, .EnumMember, .Held, .DefaultArgPlaceholder => return false,
        .Grouping => |inner| return if (inner) |x| changes(l, x, root) else false,
        .FieldAccess => |fa| return changes(l, fa.object, root),
        .Index => |idx| return try changes(l, idx.array, root) or try changes(l, idx.index, root),
        .Range => |r| return try changes(l, r.start, root) or try changes(l, r.end, root),
        .Unary => |u| return if (u.right) |x| changes(l, x, root) else false,
        .Binary => |b| return (if (b.left) |x| try changes(l, x, root) else false) or (if (b.right) |x| try changes(l, x, root) else false),
        .Logical => |b| return try changes(l, b.left, root) or try changes(l, b.right, root),
        .If => |i| return (if (i.condition) |x| try changes(l, x, root) else false) or
            (if (i.then_branch) |x| try changes(l, x, root) else false) or
            (if (i.else_branch) |x| try changes(l, x, root) else false),
        .Cast => |c| return try changes(l, c.value, root) or
            (if (c.then_branch) |x| try changes(l, x, root) else false) or
            (if (c.else_branch) |x| try changes(l, x, root) else false),
        .InterpolatedString => |template| {
            for (template.parts) |part| if (part == .Expression and try changes(l, part.Expression, root)) return true;
            return false;
        },
        .StructLiteral => |literal| {
            for (literal.fields) |field| if (try changes(l, field.value, root)) return true;
            return false;
        },
        .Array => |items| {
            for (items) |item| if (try changes(l, item, root)) return true;
            return false;
        },
        .InternalCall => |c| {
            switch (l.g.semantic.intrinsics.get(e.base.id) orelse return true) {
                .push, .pop, .insert, .remove, .clear => return true,
                .std, .type => return false,
                else => {},
            }
            if (try changes(l, c.receiver, root)) return true;
            for (c.arguments) |arg| if (try changes(l, arg, root)) return true;
            return false;
        },
        .FunctionCall => |c| {
            for (c.arguments) |arg| if (try changes(l, arg.expr, root)) return true;
            const id = switch (l.g.resolutionOf(c.callee) orelse return true) {
                .function => |symbol| l.g.functionId(.{ .module = symbol.module, .name = symbol.name }),
                .static_method, .method => |method| try l.g.methodId(method),
                // Zig names no Doxa storage.
                .zig_function => return false,
                else => return true,
            };
            const signature = l.g.functionDecl(id).type;
            const effects = &l.g.semantic.changes;
            switch (root) {
                .own => {},
                .global => |global| if (effects.global(signature, global)) return true,
                .shared => if (effects.global(signature, null)) return true,
            }
            if (l.g.resolutionOf(c.callee).? == .method) {
                const receiver = c.callee.data.FieldAccess.object;
                if (try changes(l, receiver, root)) return true;
                if (mayBe(root, try rootOf(l, receiver)) and effects.param(signature, null)) return true;
            }
            for (c.arguments, 0..) |arg, i| {
                if (arg.is_alias and mayBe(root, try rootOf(l, arg.expr)) and effects.param(signature, @intCast(i))) return true;
            }
            return false;
        },
        else => return true,
    }
}

fn mayBe(a: Root, b: Root) bool {
    if (a == .shared) return b != .own;
    if (b == .shared) return a != .own;
    return std.meta.eql(a, b);
}
