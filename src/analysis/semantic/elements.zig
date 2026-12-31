//! Which plain `each` loops may bind the element itself instead of a copy, and
//! which fields a `match` arm destructures may be bound uncopied.
//!
//! `each p in items` means `p` is a copy (`docs/loops.md`). The copy can only
//! be observed if, while the loop runs, something writes the element through
//! `p`, or writes the collection some other way. Analysis visits every write,
//! loan and call in the body while the loop is live, and each one that may do
//! either makes the loop copy. Nothing here is an error: where it cannot
//! tell, the loop copies.
//!
//! `N { p } then …` binds `p` to a copy of the subject's field by the same
//! rule: the arm is the loop's body, and the field its collection.
//!
//! Places are compared by the storage of their root, then by field path up to
//! the first index. Two roots never share storage, except:
//!
//! - A **view**, the name an `as` declares for a branch or the element a
//!   quantifier binds, is under its subject. A write through one may reach
//!   any loop, and a loop over one copies.
//! - The element of an `each ... in ^path` is under `path`. Two places are
//!   compared at the innermost root both are under.
//! - A `^` parameter and `this` may be a global's storage, so a write to
//!   either may reach the other. Two of them are distinct, a loan being
//!   exclusive (E3006), unless some call hands the body two places that may
//!   overlap (`Effects.overlapping`): E3006 does not see that a view is its
//!   subject, nor a method that reaches its receiver as a global.
//!
//! A by-value parameter is its own storage: a call that could change it
//! through another route is given a copy (`effects.hand`).
//!
//! What a callee writes is known once every body is analyzed, so a call only
//! records what would make the loop copy (`settle`).

const std = @import("std");
const ast = @import("../../ast/ast.zig");
const Effects = @import("effects.zig").Effects;
const Param = @import("effects.zig").Param;
const globals_index = @import("effects.zig").globals_index;
const SemanticAnalyzer = @import("semantic.zig").SemanticAnalyzer;

pub const Root = union(enum) {
    /// A call's or a literal's value, which nothing else names.
    fresh,
    this,
    /// A binding's storage.
    storage: struct { id: u32, kind: enum { own, global, lent, view } },
    /// A path this analysis does not follow.
    unknown,

    pub fn eql(a: Root, b: Root) bool {
        return switch (a) {
            .this => b == .this,
            .storage => |s| b == .storage and b.storage.id == s.id,
            .fresh, .unknown => false,
        };
    }

    fn isGlobal(self: Root) bool {
        return self == .storage and self.storage.kind == .global;
    }

    /// Storage the body was handed, which may be a global's.
    fn isHanded(self: Root) bool {
        return self == .this or (self == .storage and self.storage.kind == .lent);
    }
};

pub const Place = struct {
    root: Root,
    /// The fields from the root to the first index, innermost first.
    fields: []const []const u8,

    /// Whether one place is the other, or holds it, by their fields from the
    /// root both have.
    fn fieldsOverlap(a: Place, b: Place) bool {
        const n = @min(a.fields.len, b.fields.len);
        for (0..n) |i| {
            if (!std.mem.eql(u8, a.fields[a.fields.len - 1 - i], b.fields[b.fields.len - 1 - i])) return false;
        }
        return true;
    }
};

/// A binding that is a copy unless nothing could tell.
pub const Binding = union(enum) {
    /// A plain `each`'s element, by its declaration.
    element: ast.NodeId,
    /// A field a `match` arm destructures, by its storage.
    field: u32,
};

/// A plain `each` or a destructuring arm whose body is being analyzed.
const Live = struct {
    binding: Binding,
    /// The collection, or the field.
    source: Place,
};

pub const Elements = struct {
    /// The loops the analysis is inside, innermost last.
    live: std.ArrayListUnmanaged(Live) = .empty,
    /// The bindings that need no copy; final once settled.
    shared: std.AutoHashMapUnmanaged(Binding, void) = .empty,
    /// `binding` must be copied if a callee writes `to` (null: a write in the
    /// loop's own body), and, when `within` is given, some call hands that
    /// body two places that may overlap.
    pending: std.ArrayListUnmanaged(struct { binding: Binding, to: ?Param, within: ?*const ast.FunctionType }) = .empty,
    /// The storages that are views, and each one's subject.
    views: std.AutoHashMapUnmanaged(u32, *const ast.Expr) = .empty,
    /// The storages of `each ... in ^path` elements, and each one's `path`.
    lent: std.AutoHashMapUnmanaged(u32, *const ast.Expr) = .empty,

    /// The `path` of each `each ... in ^path`, by its loop.
    paths: std.AutoHashMapUnmanaged(ast.NodeId, *const ast.Expr) = .empty,

    pub fn deinit(self: *Elements, alloc: std.mem.Allocator) void {
        for (self.live.items) |l| alloc.free(l.source.fields);
        self.live.deinit(alloc);
        self.shared.deinit(alloc);
        self.pending.deinit(alloc);
        self.views.deinit(alloc);
        self.lent.deinit(alloc);
        self.paths.deinit(alloc);
    }

    /// The effects are settled, so what every callee writes is known. One
    /// whose body analysis never saw is taken to write.
    pub fn settle(self: *Elements, effects: *const Effects, analyzed: *const std.AutoHashMap(*const ast.FunctionType, void)) void {
        for (self.pending.items) |p| {
            if (p.within) |body| if (!effects.overlapping.contains(body)) continue;
            if (p.to) |to| if (analyzed.contains(to.signature) and !effects.written.contains(to)) continue;
            _ = self.shared.remove(p.binding);
        }
    }

    /// Whether `binding` is bound uncopied.
    pub fn isShared(self: *const Elements, binding: Binding) bool {
        return self.shared.contains(binding);
    }
};

/// The place an analyzed path names. The caller frees its fields.
pub fn placeOf(self: *SemanticAnalyzer, path: *const ast.Expr) !Place {
    var fields: std.ArrayListUnmanaged([]const u8) = .empty;
    errdefer fields.deinit(self.allocator);
    var at = path;
    const root: Root = while (true) {
        // A name, or a namespace's global, which is itself a root.
        if (self.getStoreTarget(at.base.id)) |target| {
            break .{ .storage = .{
                .id = target.storage,
                .kind = if (target.global)
                    .global
                else if (self.elements.views.contains(target.storage))
                    .view
                else if (isAliasParam(self, target.storage))
                    .lent
                else
                    .own,
            } };
        }
        switch (at.data) {
            .FieldAccess => |fa| {
                try fields.append(self.allocator, fa.field.lexeme);
                at = fa.object;
            },
            .Index => |idx| {
                fields.clearRetainingCapacity();
                at = idx.array;
            },
            .Grouping => |g| at = g orelse break .unknown,
            // `x as T else ...` is `x` in place, or the `else`'s value.
            .Cast => |c| {
                const other = c.else_branch;
                if (c.then_branch != null or (other != null and !diverges(other.?))) break .unknown;
                at = c.value;
            },
            .This => break .this,
            .FunctionCall, .Array, .StructLiteral => break .fresh,
            else => break .unknown,
        }
    };
    return .{ .root = root, .fields = try fields.toOwnedSlice(self.allocator) };
}

/// The place a write to `path`, or to its `field`, reaches. The caller frees
/// its fields.
pub fn writtenPlace(self: *SemanticAnalyzer, path: *const ast.Expr, field: ?[]const u8) !Place {
    const object = try placeOf(self, path);
    const name = field orelse return object;
    // Under an index, the array is as far as a place goes.
    if (indexed(self, path)) return object;
    defer self.allocator.free(object.fields);
    return .{ .root = object.root, .fields = try std.mem.concat(self.allocator, []const u8, &.{ &.{name}, object.fields }) };
}

/// Whether an analyzed path goes through an index.
pub fn indexed(self: *const SemanticAnalyzer, path: *const ast.Expr) bool {
    var at = path;
    while (self.getStoreTarget(at.base.id) == null) at = switch (at.data) {
        .FieldAccess => |fa| fa.object,
        .Grouping => |g| g orelse return false,
        .Cast => |c| c.value,
        .Index => return true,
        else => return false,
    };
    return false;
}

/// What `place` is under, when it is rooted at the element of an `each ... in
/// ^path` or at a view: that collection, or the view's subject. The caller
/// frees its fields.
pub fn outward(self: *SemanticAnalyzer, place: Place) !?Place {
    if (place.root != .storage) return null;
    const id = place.root.storage.id;
    return try placeOf(self, self.elements.lent.get(id) orelse self.elements.views.get(id) orelse return null);
}

/// Whether `place` is a view's, or is under one.
fn viewed(self: *SemanticAnalyzer, place: Place) !bool {
    if (place.root == .storage and place.root.storage.kind == .view) return true;
    const next = try outward(self, place) orelse return false;
    defer self.allocator.free(next.fields);
    return viewed(self, next);
}

/// What `place` is rooted at beneath every `^` element and view.
pub fn outermost(self: *SemanticAnalyzer, place: Place) !Root {
    const next = try outward(self, place) orelse return place.root;
    defer self.allocator.free(next.fields);
    return outermost(self, next);
}

/// Whether one place is the other, or holds it, judged at the innermost root
/// both are under.
pub fn overlap(self: *SemanticAnalyzer, a: Place, b: Place) !bool {
    return try overlapUnder(self, a, b) orelse {
        const next = try outward(self, a) orelse return false;
        defer self.allocator.free(next.fields);
        return overlap(self, next, b);
    };
}

/// `overlap` at `a`'s own root; null when `b` is not under it.
fn overlapUnder(self: *SemanticAnalyzer, a: Place, b: Place) !?bool {
    if (a.root.eql(b.root)) return a.fieldsOverlap(b);
    const next = try outward(self, b) orelse return null;
    defer self.allocator.free(next.fields);
    return overlapUnder(self, a, next);
}

fn diverges(e: *ast.Expr) bool {
    return @import("infer/cast.zig").expressionDiverges(e);
}

fn isAliasParam(self: *const SemanticAnalyzer, storage: u32) bool {
    const param = self.effects.params.get(storage) orelse return false;
    const aliases = param.signature.param_aliases orelse return false;
    return aliases[param.index.?];
}

/// Begin the body of the plain `each` that binds `element` to each element of
/// the analyzed `source`. End it with `end`.
pub fn begin(self: *SemanticAnalyzer, element: ast.NodeId, source: *const ast.Expr) !void {
    try beginAt(self, .{ .element = element }, try placeOf(self, source));
}

/// Begin the body of the `match` arm that binds `storage` to `field` of the
/// analyzed `subject`. End it with `end`.
pub fn beginField(self: *SemanticAnalyzer, storage: u32, subject: *const ast.Expr, field: []const u8) !void {
    try beginAt(self, .{ .field = storage }, try writtenPlace(self, subject, field));
}

fn beginAt(self: *SemanticAnalyzer, binding: Binding, place: Place) !void {
    errdefer self.allocator.free(place.fields);
    try self.elements.live.append(self.allocator, .{ .binding = binding, .source = place });
    const followed = try outermost(self, place) != .unknown and !try viewed(self, place);
    if (followed) try self.elements.shared.put(self.allocator, binding, {});
}

pub fn end(self: *SemanticAnalyzer) void {
    self.allocator.free(self.elements.live.pop().?.source.fields);
}

/// `storage` is a view: the name an `as` gives the analyzed `subject`, or a
/// quantifier gives each element of it.
pub fn view(self: *SemanticAnalyzer, storage: u32, subject: *const ast.Expr) !void {
    try self.elements.views.put(self.allocator, storage, subject);
}

/// `storage` is the element `at` names, an `Index` of the path an enclosing
/// `each ... in ^path` holds.
pub fn lend(self: *SemanticAnalyzer, storage: u32, at: *const ast.Expr) !void {
    const path = self.elements.paths.get(at.data.Index.array.data.Held) orelse return;
    try self.elements.lent.put(self.allocator, storage, path);
}

/// The body writes through the analyzed `path`, or only its `field`; when
/// `callee` is given, only if that parameter or receiver is written.
pub fn write(self: *SemanticAnalyzer, path: *const ast.Expr, field: ?[]const u8, callee: ?Param) !void {
    if (self.elements.live.items.len == 0) return;
    const place = try writtenPlace(self, path, field);
    defer self.allocator.free(place.fields);
    if (place.root == .fresh) return;
    const root = try outermost(self, place);
    const anywhere = root == .unknown or try viewed(self, place);
    for (self.elements.live.items) |loop| {
        const source = try outermost(self, loop.source);
        if (anywhere or isElement(self, loop, root) or try overlap(self, place, loop.source) or
            (root.isGlobal() and source.isHanded()) or
            (root.isHanded() and source.isGlobal()))
        {
            try copy(self, loop, callee);
        } else if (root.isHanded() and source.isHanded() and !root.eql(source)) {
            try self.elements.pending.append(self.allocator, .{ .binding = loop.binding, .to = callee, .within = self.effects.current });
        }
    }
}

/// The body stores into the name `node`'s store target is, or lends it: what
/// the name held is no longer what it holds.
pub fn replace(self: *SemanticAnalyzer, node: ast.NodeId) !void {
    const target = self.getStoreTarget(node) orelse return;
    for (self.elements.live.items) |loop| {
        const source = loop.source.root;
        if (isStorage(source, target.storage) or isElementStorage(self, loop, target.storage) or
            // A store into a `^` element writes its collection in place.
            self.elements.lent.contains(target.storage))
            try copy(self, loop, null);
    }
}

/// The body calls `signature`, which may write globals.
pub fn call(self: *SemanticAnalyzer, signature: *const ast.FunctionType) !void {
    for (self.elements.live.items) |loop| {
        const source = try outermost(self, loop.source);
        if (!source.isGlobal() and !source.isHanded()) continue;
        try copy(self, loop, .{ .signature = signature, .index = globals_index });
    }
}

fn copy(self: *SemanticAnalyzer, loop: Live, callee: ?Param) !void {
    if (callee) |to| {
        try self.elements.pending.append(self.allocator, .{ .binding = loop.binding, .to = to, .within = null });
    } else {
        _ = self.elements.shared.remove(loop.binding);
    }
}

fn isElement(self: *const SemanticAnalyzer, loop: Live, root: Root) bool {
    return root == .storage and isElementStorage(self, loop, root.storage.id);
}

fn isElementStorage(self: *const SemanticAnalyzer, loop: Live, storage: u32) bool {
    return switch (loop.binding) {
        .element => |node| if (self.getStoreTarget(node)) |element| element.storage == storage else false,
        .field => |field| field == storage,
    };
}

fn isStorage(root: Root, storage: u32) bool {
    return root == .storage and root.storage.id == storage;
}
