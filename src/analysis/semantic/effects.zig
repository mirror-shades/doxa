//! What a function's body does to the storage it is handed, decided once by
//! analysis and read by codegen (docs/architecture.md, "Type authority").
//!
//! - **Written parameters.** A by-value heap parameter is copied on entry when
//!   its body writes through it. A body writes through a parameter, or
//!   through its method's receiver, when a path rooted at it is assigned into (`p.f is …`, `p[i] is …`), handed to
//!   an in-place intrinsic (`@push(p, …)`), borrowed (`each … in ^p`), lent
//!   to a `^` parameter its callee writes through, or the receiver of a
//!   method that writes its own receiver. A path rooted at a view (the name
//!   an `as` gives its subject, or a quantifier each element) is rooted at
//!   the subject. Rebinding a parameter (`p is other`) replaces what its slot
//!   holds and writes no object, so it is not a write, except of a struct
//!   through a `^` parameter, which is written over the lender's (`assign`).
//!   The last
//!   two routes are edges between bodies, possibly in two records, so they
//!   are settled once every body is analyzed: the least fixpoint, so a cycle
//!   of bodies that only hand the storage to each other writes nothing. A
//!   callee whose body analysis never saw (a function value, a Zig function)
//!   is taken to write.
//! - **Written globals.** Which globals a body writes, itself or through the
//!   bodies it calls: those a written path is rooted at, and
//!   those holding a struct that are assigned (`assign`). They are the pseudo
//!   parameter `globals_index`. A string's bytes are written once, so a
//!   string global never changes a value already read from it. A Zig function
//!   cannot reach a Doxa global, so it writes none; a function value's body is
//!   unknown, so it is taken to write any.
//! - **Copied arguments.** A by-value argument the callee only reads can still
//!   be the storage the call changes some other way: through a `^` argument,
//!   the receiver, or a global. The call copies it then (`hand`), and only
//!   then: whether the argument can overlap what the callee writes is a
//!   question about the caller's names, which only the call can answer. So
//!   nothing but a body's own writes can change its by-value parameters, and
//!   each is its own storage when the body hands it on in turn.
//! - **Lent locals.** A local lent as `^` is addressable storage (a slot);
//!   every other local is an SSA variable. Storage ids are unique per binding,
//!   so the set is the program's, not a body's.
//!
//! Every root is identified by its storage (`StoreTarget.storage`, the binding
//! beneath any narrowing view) or by `this`, never by its spelling.

const std = @import("std");
const ast = @import("../../ast/ast.zig");
const elements = @import("elements.zig");
const changes = @import("changes.zig");
const SemanticAnalyzer = @import("semantic.zig").SemanticAnalyzer;

/// A parameter of an analyzed signature, or (`index` null) its method's
/// receiver, or (`index` `globals_index`) the globals its body writes.
pub const Param = struct {
    signature: *const ast.FunctionType,
    index: ?u32,
};

/// The `Param.index` that stands for the program's heap globals.
pub const globals_index = std.math.maxInt(u32);

/// Storage outside a body that a path in it is rooted at: a parameter or the
/// receiver, or the global `global` (`param.index` is `globals_index`).
const Outside = struct { param: Param, global: u32 = 0 };

/// A set of globals, by storage.
const Globals = struct {
    /// One of them is not known, so it may be any.
    all: bool = false,
    ids: std.AutoArrayHashMapUnmanaged(u32, void) = .empty,

    fn has(self: Globals, id: u32) bool {
        return self.all or self.ids.contains(id);
    }

    fn meets(self: Globals, other: Globals) bool {
        if (self.all) return other.all or other.ids.count() != 0;
        for (self.ids.keys()) |id| if (other.has(id)) return true;
        return false;
    }
};

/// When two places a body names can be, or hold, the same storage.
const Overlap = union(enum) {
    never,
    always,
    /// This parameter or receiver of the body is the global.
    lent_global: Outside,
    /// The body is handed two places that overlap.
    handed_twice: *const ast.FunctionType,
};

/// A write a call makes to storage its by-value argument may be.
const Change = union(enum) {
    /// Through this `^` parameter or receiver, whose argument `overlap`s it.
    handed: struct { to: Param, overlap: Overlap },
    /// To the global the argument is rooted at.
    global: struct { callee: *const ast.FunctionType, id: u32 },
    /// To a global that is the caller's parameter the argument is rooted at.
    lent: struct { callee: *const ast.FunctionType, param: Param },
    /// To any: the argument's root is not known.
    any: *const ast.FunctionType,
};

pub const Effects = struct {
    /// The parameters and receivers some body writes through.
    written: std.AutoHashMapUnmanaged(Param, void) = .empty,
    /// `to` writes its storage, so `from` does: `from` is a path rooted at
    /// the receiver of a call to the method whose receiver is `to`, or the
    /// root of an argument lent to the `^` parameter `to`.
    relays: std.ArrayListUnmanaged(struct { from: Outside, to: Param }) = .empty,
    /// The globals each body writes, itself or through the bodies it calls.
    globals: std.AutoHashMapUnmanaged(*const ast.FunctionType, Globals) = .empty,
    /// The bodies each body calls.
    calls: std.ArrayListUnmanaged(struct { from: *const ast.FunctionType, to: *const ast.FunctionType }) = .empty,
    /// The globals some call lends each `^` parameter or receiver, and the
    /// parameters lent on (`from` to `to`).
    lent_globals: std.AutoHashMapUnmanaged(Param, Globals) = .empty,
    lent_on: std.ArrayListUnmanaged(struct { from: Param, to: Param }) = .empty,
    /// The bodies some call hands, as `^` arguments or a receiver, two places
    /// that overlap; and the calls that do so if an `Overlap` holds.
    overlapping: std.AutoHashMapUnmanaged(*const ast.FunctionType, void) = .empty,
    overlaps: std.ArrayListUnmanaged(struct { to: *const ast.FunctionType, when: Overlap }) = .empty,
    /// Every by-value argument analysis weighed, and whether its call copies
    /// it; false until settled. What may change each one.
    arguments: std.AutoHashMapUnmanaged(ast.NodeId, bool) = .empty,
    changes: std.ArrayListUnmanaged(struct { argument: ast.NodeId, change: Change }) = .empty,
    /// The local storages lent as `^`.
    lent: std.AutoHashMapUnmanaged(u32, void) = .empty,
    /// The body being analyzed: its parameters (by value and `^`) by storage,
    /// and its receiver.
    params: std.AutoHashMapUnmanaged(u32, Param) = .empty,
    receiver: ?Param = null,
    /// The signature of the body being analyzed; null at the top level.
    current: ?*const ast.FunctionType = null,
    /// The signatures of Zig functions, which reach no Doxa global.
    zig: std.AutoHashMapUnmanaged(*const ast.FunctionType, void) = .empty,

    const Analyzed = std.AutoHashMap(*const ast.FunctionType, void);

    pub fn deinit(self: *Effects, alloc: std.mem.Allocator) void {
        self.written.deinit(alloc);
        self.relays.deinit(alloc);
        var globals = self.globals.valueIterator();
        while (globals.next()) |set| set.ids.deinit(alloc);
        self.globals.deinit(alloc);
        self.calls.deinit(alloc);
        var lent_globals = self.lent_globals.valueIterator();
        while (lent_globals.next()) |set| set.ids.deinit(alloc);
        self.lent_globals.deinit(alloc);
        self.lent_on.deinit(alloc);
        self.overlapping.deinit(alloc);
        self.overlaps.deinit(alloc);
        self.arguments.deinit(alloc);
        self.changes.deinit(alloc);
        self.lent.deinit(alloc);
        self.params.deinit(alloc);
        self.zig.deinit(alloc);
    }

    /// Every body is analyzed: a call whose callee writes its receiver or a
    /// `^` parameter writes the path handed to it, and one whose callee writes
    /// a global writes it too. A callee in no `analyzed` signature has no body
    /// analysis saw, so it is taken to write. Then which arguments a call
    /// changes is known, and copies.
    pub fn settle(self: *Effects, alloc: std.mem.Allocator, analyzed: *const Analyzed) !void {
        var changed = true;
        while (changed) {
            changed = false;
            for (self.relays.items) |r| {
                if (analyzed.contains(r.to.signature) and !self.written.contains(r.to)) continue;
                if (try self.mark(alloc, r.from)) changed = true;
            }
            for (self.calls.items) |c| {
                const grew = if (analyzed.contains(c.to))
                    try merge(*const ast.FunctionType, alloc, &self.globals, c.to, c.from)
                else
                    try addAll(*const ast.FunctionType, alloc, &self.globals, c.from);
                if (!grew) continue;
                try self.written.put(alloc, .{ .signature = c.from, .index = globals_index }, {});
                changed = true;
            }
        }

        changed = true;
        while (changed) {
            changed = false;
            for (self.lent_on.items) |on| {
                if (try merge(Param, alloc, &self.lent_globals, on.from, on.to)) changed = true;
            }
        }
        changed = true;
        while (changed) {
            changed = false;
            for (self.overlaps.items) |o| {
                if (self.overlapping.contains(o.to) or !self.holds(o.when)) continue;
                try self.overlapping.put(alloc, o.to, {});
                changed = true;
            }
        }

        for (self.changes.items) |c| {
            if (self.happens(c.change, analyzed)) try self.arguments.put(alloc, c.argument, true);
        }
    }

    fn holds(self: *const Effects, when: Overlap) bool {
        return switch (when) {
            .never => false,
            .always => true,
            .lent_global => |g| if (self.lent_globals.get(g.param)) |set| set.has(g.global) else false,
            .handed_twice => |body| self.overlapping.contains(body),
        };
    }

    fn happens(self: *const Effects, change: Change, analyzed: *const Analyzed) bool {
        switch (change) {
            .handed => |h| return (self.written.contains(h.to) or !analyzed.contains(h.to.signature)) and self.holds(h.overlap),
            .global => |g| {
                if (!analyzed.contains(g.callee)) return true;
                return if (self.globals.get(g.callee)) |set| set.has(g.id) else false;
            },
            .lent => |l| {
                const lent_globals = self.lent_globals.get(l.param) orelse return false;
                if (!analyzed.contains(l.callee)) return true;
                return if (self.globals.get(l.callee)) |set| set.meets(lent_globals) else false;
            },
            .any => |callee| return !analyzed.contains(callee) or self.writesShared(callee),
        }
    }

    /// Record that `outside` is written. False when it already was.
    fn mark(self: *Effects, alloc: std.mem.Allocator, outside: Outside) !bool {
        if (outside.param.index != globals_index) return !(try self.written.getOrPut(alloc, outside.param)).found_existing;
        try self.written.put(alloc, outside.param, {});
        return add(*const ast.FunctionType, alloc, &self.globals, outside.param.signature, outside.global);
    }

    pub fn paramWritten(self: *const Effects, signature: *const ast.FunctionType, index: u32) bool {
        return self.written.contains(.{ .signature = signature, .index = index });
    }

    /// Whether a call of `signature` copies the by-value `argument`, which the
    /// callee only reads. One analysis did not weigh, such as a parameter's
    /// default value, is copied if the call writes anything it was handed.
    pub fn copiesArgument(self: *const Effects, signature: *const ast.FunctionType, argument: ast.NodeId) bool {
        return self.arguments.get(argument) orelse self.writesShared(signature);
    }

    /// A call to `signature` can change storage a by-value argument was read
    /// from without writing through its parameter: the body writes a heap
    /// global, its receiver, or through a `^` parameter.
    pub fn writesShared(self: *const Effects, signature: *const ast.FunctionType) bool {
        if (self.written.contains(.{ .signature = signature, .index = globals_index })) return true;
        if (self.written.contains(.{ .signature = signature, .index = null })) return true;
        const aliases = signature.param_aliases orelse return false;
        for (aliases, 0..) |is_alias, i| {
            if (is_alias and self.paramWritten(signature, @intCast(i))) return true;
        }
        return false;
    }

    pub fn isLent(self: *const Effects, storage: u32) bool {
        return self.lent.contains(storage);
    }
};

fn Sets(comptime Key: type) type {
    return std.AutoHashMapUnmanaged(Key, Globals);
}

/// Each of these grows the set of `key` or `to`; false when it did not grow.
fn add(comptime Key: type, alloc: std.mem.Allocator, sets: *Sets(Key), key: Key, id: u32) !bool {
    const set = try sets.getOrPutValue(alloc, key, .{});
    return !(try set.value_ptr.ids.getOrPut(alloc, id)).found_existing;
}

fn addAll(comptime Key: type, alloc: std.mem.Allocator, sets: *Sets(Key), key: Key) !bool {
    const set = try sets.getOrPutValue(alloc, key, .{});
    defer set.value_ptr.all = true;
    return !set.value_ptr.all;
}

fn merge(comptime Key: type, alloc: std.mem.Allocator, sets: *Sets(Key), from: Key, to: Key) !bool {
    if (std.meta.eql(from, to)) return false;
    // `to`'s entry may move `from`'s.
    _ = try sets.getOrPutValue(alloc, to, .{});
    const source = sets.get(from) orelse return false;
    const target = sets.getPtr(to).?;
    var grew = source.all and !target.all;
    if (source.all) target.all = true;
    for (source.ids.keys()) |id| {
        if (!(try target.ids.getOrPut(alloc, id)).found_existing) grew = true;
    }
    return grew;
}

pub const Outsides = std.ArrayListUnmanaged(Outside);

/// Add what is outside the body being analyzed that `path` may be rooted at:
/// the variable or `this` beneath its fields, elements and groupings, beneath
/// a view its subject, and of an `as`, `if`, `match` or block each value it
/// can have. A path rooted anywhere else, such as a call's fresh result, adds
/// nothing, and so do a string global and a global path at the top level,
/// which no parameter can hold.
pub fn outsideOf(self: *SemanticAnalyzer, path: *const ast.Expr, out: *Outsides) !void {
    var at = path;
    while (true) {
        // A name, or a namespace's global, which is itself a root.
        if (self.getStoreTarget(at.base.id)) |target| {
            if (target.global) {
                if (target.slot.base == .String) return;
                const current = self.effects.current orelse return;
                try out.append(self.allocator, .{ .param = .{ .signature = current, .index = globals_index }, .global = target.storage });
            } else if (self.effects.params.get(target.storage)) |param| {
                try out.append(self.allocator, .{ .param = param });
            } else if (self.elements.views.get(target.storage)) |subject| {
                at = subject;
                continue;
            }
            return;
        }
        switch (at.data) {
            .FieldAccess => |fa| at = fa.object,
            .Index => |idx| at = idx.array,
            .Grouping => |g| at = g orelse return,
            .This => {
                if (self.effects.receiver) |receiver| try out.append(self.allocator, .{ .param = receiver });
                return;
            },
            .Cast => |c| {
                if (c.then_branch) |b| try outsideOf(self, b, out);
                if (c.else_branch) |b| try outsideOf(self, b, out);
                at = c.value;
            },
            .If => |i| {
                if (i.then_branch) |b| try outsideOf(self, b, out);
                at = i.else_branch orelse return;
            },
            .Match => |m| {
                for (m.cases) |case| try outsideOf(self, case.body, out);
                return;
            },
            .Block => |b| at = b.value orelse return,
            else => return,
        }
    }
}

/// The body writes through `path`. Call once `path` is analyzed, so its root
/// has a store target.
pub fn write(self: *SemanticAnalyzer, path: *const ast.Expr) !void {
    try elements.write(self, path, null, null);
    try changes.write(self, path, null);
    try writeRoot(self, path);
}

/// The body stores into the variable the store target of `node` is. A struct
/// is written over in place (`lower/overwrite.zig`), so when the variable is a
/// global or a `^` parameter, that writes storage others may be reading.
pub fn assign(self: *SemanticAnalyzer, node: *const ast.Expr) !void {
    const target = self.getStoreTarget(node.base.id) orelse return;
    try changes.write(self, node, null);
    if (target.slot.base != .Struct and target.slot.base != .Custom) return;
    const outside: Outside = if (target.global)
        .{ .param = .{ .signature = self.effects.current orelse return, .index = globals_index }, .global = target.storage }
    else blk: {
        const param = self.effects.params.get(target.storage) orelse return;
        const aliases = param.signature.param_aliases orelse return;
        if (!aliases[param.index.?]) return;
        break :blk .{ .param = param };
    };
    try elements.write(self, node, null, null);
    _ = try self.effects.mark(self.allocator, outside);
}

/// The body writes `field` of the struct the analyzed `object` names.
pub fn writeField(self: *SemanticAnalyzer, object: *const ast.Expr, field: []const u8) !void {
    try elements.write(self, object, field, null);
    try changes.write(self, object, field);
    try writeRoot(self, object);
}

fn writeRoot(self: *SemanticAnalyzer, path: *const ast.Expr) !void {
    var outsides: Outsides = .empty;
    defer outsides.deinit(self.allocator);
    try outsideOf(self, path, &outsides);
    for (outsides.items) |outside| _ = try self.effects.mark(self.allocator, outside);
}

/// `path` is handed to `to`, which writes it if its body does.
fn relay(self: *SemanticAnalyzer, path: *const ast.Expr, to: Param) !void {
    var outsides: Outsides = .empty;
    defer outsides.deinit(self.allocator);
    try outsideOf(self, path, &outsides);
    for (outsides.items) |from| try self.effects.relays.append(self.allocator, .{ .from = from, .to = to });
}

/// The body lends the analyzed `arg` to the `^` parameter `index` of
/// `signature`: a write if the callee writes through it, and a local the
/// lowering makes addressable.
pub fn lend(self: *SemanticAnalyzer, arg: *const ast.Expr, signature: *const ast.FunctionType, index: u32) !void {
    try elements.replace(self, arg.base.id);
    try elements.write(self, arg, null, .{ .signature = signature, .index = index });
    try relay(self, arg, .{ .signature = signature, .index = index });
    try changes.hand(self, arg, .{ .signature = signature, .index = index });
    if (arg.data != .Variable) return;
    const target = self.getStoreTarget(arg.base.id) orelse return;
    if (!target.global) try self.effects.lent.put(self.allocator, target.storage, {});
}

/// The body calls the method `signature` on the analyzed `receiver`, which it
/// writes if the method writes its own receiver.
pub fn receiverCall(self: *SemanticAnalyzer, receiver: *const ast.Expr, signature: *const ast.FunctionType) !void {
    try elements.write(self, receiver, null, .{ .signature = signature, .index = null });
    try relay(self, receiver, .{ .signature = signature, .index = null });
    try changes.hand(self, receiver, .{ .signature = signature, .index = null });
}

/// The body calls `signature`, so it writes every global that body writes.
pub fn call(self: *SemanticAnalyzer, signature: *const ast.FunctionType) !void {
    if (self.effects.zig.contains(signature)) return;
    try elements.call(self, signature);
    const current = self.effects.current orelse return;
    try self.effects.calls.append(self.allocator, .{ .from = current, .to = signature });
}

/// A call hands `signature` its analyzed arguments: which of them may be the
/// same storage, and so which by-value ones a write by the callee can change.
/// `handReceiver` does the same for what a method is called on.
///
/// Two places a body names are the same storage only if one root is under
/// both, or one is a global and the other a parameter lent it, or both are
/// parameters lent one place: a plain store copies, and a by-value parameter
/// is its own storage, by this same rule at the call that passed it.
pub fn hand(self: *SemanticAnalyzer, signature: *const ast.FunctionType, arguments: []const ast.CallArgument) !void {
    if (self.effects.zig.contains(signature)) return;
    for (arguments, 0..) |arg, i| {
        if (arg.is_alias) {
            try handOne(self, arg.expr, .{ .signature = signature, .index = @intCast(i) }, arguments, i);
        } else if (namesPlace(arg.expr)) {
            try weigh(self, arg.expr, signature);
        }
    }
}

/// A method `signature` is called on the analyzed `receiver`.
pub fn handReceiver(self: *SemanticAnalyzer, signature: *const ast.FunctionType, receiver: *const ast.Expr, arguments: []const ast.CallArgument) !void {
    try handOne(self, receiver, .{ .signature = signature, .index = null }, arguments, arguments.len);
}

/// `place` is handed to `to`, beside the `arguments` of the same call: it is
/// compared with the by-value ones, and with the lent ones among the first
/// `before`.
fn handOne(self: *SemanticAnalyzer, place: *const ast.Expr, to: Param, arguments: []const ast.CallArgument, before: usize) !void {
    const effects = &self.effects;
    for (arguments, 0..) |arg, i| {
        if (arg.is_alias) {
            if (i >= before) continue;
            const when = try overlapOf(self, place, arg.expr);
            if (when != .never) try effects.overlaps.append(self.allocator, .{ .to = to.signature, .when = when });
        } else if (namesPlace(arg.expr)) {
            const when = try overlapOf(self, place, arg.expr);
            if (when != .never) try effects.changes.append(self.allocator, .{ .argument = arg.expr.base.id, .change = .{ .handed = .{ .to = to, .overlap = when } } });
        }
    }
    switch (try rootOf(self, place)) {
        .own => {},
        .param => |from| try effects.lent_on.append(self.allocator, .{ .from = from, .to = to }),
        .global => |id| _ = try add(Param, self.allocator, &effects.lent_globals, to, id),
        .unknown => _ = try addAll(Param, self.allocator, &effects.lent_globals, to),
    }
}

/// The by-value `argument` of a call of `signature`: the globals it may be.
fn weigh(self: *SemanticAnalyzer, argument: *const ast.Expr, signature: *const ast.FunctionType) !void {
    const effects = &self.effects;
    const id = argument.base.id;
    try effects.arguments.put(self.allocator, id, false);
    const change: Change = switch (try rootOf(self, argument)) {
        .own => return,
        .param => |param| .{ .lent = .{ .callee = signature, .param = param } },
        .global => |global| .{ .global = .{ .callee = signature, .id = global } },
        .unknown => .{ .any = signature },
    };
    try effects.changes.append(self.allocator, .{ .argument = id, .change = change });
}

/// Whether a by-value argument can name a place: a placeholder stands for
/// the parameter's default, which this call does not name.
fn namesPlace(argument: *const ast.Expr) bool {
    return switch (argument.data) {
        .Literal, .EnumMember, .DefaultArgPlaceholder => false,
        else => true,
    };
}

/// What a path is rooted at beneath every `^` element and view.
const Root = union(enum) {
    /// A fresh value, a local, or a by-value parameter: storage no other root
    /// of the body reaches.
    own,
    /// A `^` parameter or the receiver.
    param: Param,
    global: u32,
    unknown,
};

fn rootOf(self: *SemanticAnalyzer, path: *const ast.Expr) !Root {
    const place = try elements.placeOf(self, path);
    defer self.allocator.free(place.fields);
    return rootUnder(self, try elements.outermost(self, place));
}

fn rootUnder(self: *const SemanticAnalyzer, root: elements.Root) Root {
    return switch (root) {
        .fresh => .own,
        .unknown => .unknown,
        .this => if (self.effects.receiver) |receiver| .{ .param = receiver } else .unknown,
        .storage => |s| switch (s.kind) {
            .own => .own,
            .global => .{ .global = s.id },
            .lent => .{ .param = self.effects.params.get(s.id).? },
            .view => .unknown,
        },
    };
}

/// When the storage `a` names can be, hold, or be held by `b`'s.
fn overlapOf(self: *SemanticAnalyzer, a: *const ast.Expr, b: *const ast.Expr) !Overlap {
    const place_a = try elements.placeOf(self, a);
    defer self.allocator.free(place_a.fields);
    const place_b = try elements.placeOf(self, b);
    defer self.allocator.free(place_b.fields);
    const root_a = try elements.outermost(self, place_a);
    const root_b = try elements.outermost(self, place_b);
    if (root_a == .fresh or root_b == .fresh) return .never;
    const under_a = rootUnder(self, root_a);
    const under_b = rootUnder(self, root_b);
    if (under_a == .unknown or under_b == .unknown) return .always;
    if (root_a.eql(root_b)) return if (try elements.overlap(self, place_a, place_b)) .always else .never;
    return switch (under_a) {
        .param => |p| switch (under_b) {
            .param => .{ .handed_twice = p.signature },
            .global => |g| .{ .lent_global = .{ .param = p, .global = g } },
            else => .never,
        },
        .global => |g| switch (under_b) {
            .param => |p| .{ .lent_global = .{ .param = p, .global = g } },
            else => .never,
        },
        else => .never,
    };
}
