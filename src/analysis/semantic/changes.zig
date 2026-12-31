//! Which places each body changes, itself or through the bodies it calls, and
//! the loans such a change breaks (E3006, `docs/alias.md`).
//!
//! A place is a global, a `^` parameter or the receiver, then struct fields up
//! to the first index: `game.players[0].name` is under `game.players`. Every
//! store counts, whatever its type: `effects.zig` asks what a store can show
//! through a value already read, which one that replaces an array, a union or
//! a number cannot, while a loan of the name itself sees them all.
//!
//! `borrows.zig` compares the names one body spells. What it cannot see is
//! settled here, once every body is analyzed: a callee that changes a global
//! by its own name while a `^` loan or an `each ... in ^path` holds it, and a
//! `^` parameter that is itself a global.
//!
//! It also decides which `@pop` and `@remove` copy what they take out. An array
//! holds its structs by pointer, so the value taken out is the element itself,
//! and that is a move unless something still reads or writes the element. Only
//! a method's `this` can: it is its receiver in place, while every other name
//! for an element is a copy, or is copied by the rules of `effects.zig` and
//! `elements.zig` when the array changes. So the value is copied where a method
//! may be running, in this body or in one that led to it, on something inside
//! the array (`settleTaken`).

const std = @import("std");
const ast = @import("../../ast/ast.zig");
const Location = @import("../../utils/reporting.zig").Location;
const ErrorCode = @import("../../utils/errors.zig").ErrorCode;
const elements = @import("elements.zig");
const effects = @import("effects.zig");
const Param = effects.Param;
const SemanticAnalyzer = @import("semantic.zig").SemanticAnalyzer;

const Root = union(enum) {
    /// A parameter of the body, or (null) its receiver.
    param: ?u32,
    global: u32,
};

/// A place, by its root and the fields after it, outermost first.
pub const Place = struct {
    root: Root,
    fields: []const []const u8 = &.{},
    /// The path goes on through an index, or a view: anything under `fields`.
    cut: bool = false,

    /// Fields a place keeps; one deeper is taken to be anything under them,
    /// so a method recursing into a field of its receiver settles.
    const max_fields = 8;

    /// The place `fields` leads to from this one.
    fn at(self: Place, alloc: std.mem.Allocator, fields: []const []const u8, cut: bool) !Place {
        if (self.cut or (fields.len == 0 and !cut)) return self;
        const all = try std.mem.concat(alloc, []const u8, &.{ self.fields, fields });
        const kept = @min(all.len, max_fields);
        return .{ .root = self.root, .fields = all[0..kept], .cut = cut or kept < all.len };
    }

    /// Whether one is the other, or holds it.
    fn overlaps(a: Place, b: Place) bool {
        if (!std.meta.eql(a.root, b.root)) return false;
        const n = @min(a.fields.len, b.fields.len);
        for (a.fields[0..n], b.fields[0..n]) |x, y| if (!std.mem.eql(u8, x, y)) return false;
        return true;
    }

    const Context = struct {
        pub fn hash(_: Context, place: Place) u32 {
            var h = std.hash.Wyhash.init(@intFromBool(place.cut));
            std.hash.autoHash(&h, place.root);
            for (place.fields) |field| {
                h.update(field);
                h.update(".");
            }
            return @truncate(h.final());
        }

        pub fn eql(_: Context, a: Place, b: Place, _: usize) bool {
            return a.cut == b.cut and a.fields.len == b.fields.len and a.overlaps(b);
        }
    };
};

const Places = std.ArrayHashMapUnmanaged(Place, void, Place.Context, true);
const Signature = *const ast.FunctionType;

/// A loan that lives while `callee` runs.
const Loan = struct {
    callee: Signature,
    /// The body that made it; null at the top level.
    from: ?Signature,
    place: Place,
    location: Location,
    kind: union(enum) {
        /// An enclosing `each ... in ^path`, by its `path`.
        each: []const u8,
        /// The `^` argument of this name.
        argument: []const u8,
    },
};

/// Two loans of one call, of a global and of what a caller may have lent.
const Pair = struct { from: Signature, param: Place, global: Place, location: Location };

pub const Changes = struct {
    /// Holds every place and set below.
    arena: std.heap.ArenaAllocator,
    /// The places each body changes.
    sets: std.AutoHashMapUnmanaged(Signature, Places) = .empty,
    calls: std.ArrayListUnmanaged(struct { from: Signature, to: Signature }) = .empty,
    /// The places each call hands a `^` parameter or a receiver.
    handed: std.ArrayListUnmanaged(struct { from: ?Signature, place: Place, to: Param }) = .empty,
    /// The globals, or places in them, each `^` parameter or receiver may be.
    lent: std.AutoHashMapUnmanaged(Param, Places) = .empty,
    loans: std.ArrayListUnmanaged(Loan) = .empty,
    pairs: std.ArrayListUnmanaged(Pair) = .empty,
    /// Each `@pop` and `@remove` in a body, and the array it takes from.
    taken: std.ArrayListUnmanaged(struct { node: ast.NodeId, from: Signature, array: Place }) = .empty,
    /// Those that copy what they take.
    copied: std.AutoHashMapUnmanaged(ast.NodeId, void) = .empty,

    pub fn init(alloc: std.mem.Allocator) Changes {
        return .{ .arena = .init(alloc) };
    }

    pub fn deinit(self: *Changes) void {
        self.arena.deinit();
    }

    /// Whether a call of `signature` may change the global `id`, or, for null,
    /// any. A body analysis never saw is taken to.
    pub fn global(self: *const Changes, signature: Signature, id: ?u32) bool {
        const set = self.sets.get(signature) orelse return true;
        for (set.keys()) |place| {
            if (place.root == .global and (id == null or place.root.global == id.?)) return true;
        }
        return false;
    }

    /// Whether a call of `signature` may change its parameter `index`, or, for
    /// null, its receiver.
    pub fn param(self: *const Changes, signature: Signature, index: ?u32) bool {
        const set = self.sets.get(signature) orelse return true;
        for (set.keys()) |place| {
            if (place.root == .param and std.meta.eql(place.root.param, index)) return true;
        }
        return false;
    }

    fn add(self: *Changes, comptime Key: type, sets: *std.AutoHashMapUnmanaged(Key, Places), key: Key, place: Place) !bool {
        const alloc = self.arena.allocator();
        const set = try sets.getOrPutValue(alloc, key, .empty);
        return !(try set.value_ptr.getOrPut(alloc, place)).found_existing;
    }

    /// Every body is analyzed: a call changes the globals its callee does, and
    /// what it hands the callee to change.
    pub fn settle(self: *Changes) !void {
        const alloc = self.arena.allocator();
        var changed = true;
        while (changed) {
            changed = false;
            for (self.calls.items) |c| {
                if (c.from == c.to) continue;
                const reached = try self.copyOf(Signature, &self.sets, c.to);
                for (reached) |place| {
                    if (place.root == .global and try self.add(Signature, &self.sets, c.from, place)) changed = true;
                }
            }
            for (self.handed.items) |h| {
                const reached = try self.copyOf(Signature, &self.sets, h.to.signature);
                if (h.from) |from| for (reached) |place| {
                    if (place.root != .param or !std.meta.eql(place.root.param, h.to.index)) continue;
                    if (try self.add(Signature, &self.sets, from, try h.place.at(alloc, place.fields, place.cut))) changed = true;
                };
                for (try self.globalsOf(h.from, h.place)) |place| {
                    if (try self.add(Param, &self.lent, h.to, place)) changed = true;
                }
            }
        }
    }

    /// The changes are settled: which values taken out of an array a method's
    /// receiver may still be, or be inside.
    pub fn settleTaken(self: *Changes, overlapping: *const std.AutoHashMapUnmanaged(Signature, void)) !void {
        if (self.taken.items.len == 0) return;
        const alloc = self.arena.allocator();
        // The places inside an array that are the receiver of each body, or
        // of one that led to it.
        var live: std.AutoHashMapUnmanaged(Signature, Places) = .empty;
        var lent = self.lent.iterator();
        while (lent.next()) |entry| {
            if (entry.key_ptr.index != null) continue;
            for (entry.value_ptr.keys()) |place| {
                if (place.cut) _ = try self.add(Signature, &live, entry.key_ptr.signature, place);
            }
        }
        // The `^` parameters that may hold a receiver no global does: a call
        // handed a method both, or a body one led to handed it on.
        var holders: std.AutoHashMapUnmanaged(Param, void) = .empty;
        var changed = true;
        while (changed) {
            changed = false;
            for (self.calls.items) |c| {
                if (c.from == c.to) continue;
                for (try self.copyOf(Signature, &live, c.from)) |place| {
                    if (try self.add(Signature, &live, c.to, place)) changed = true;
                }
            }
            for (self.handed.items) |h| {
                const from = h.from orelse continue;
                if (h.place.root != .param) continue;
                if (!overlapping.contains(from) and !holders.contains(.{ .signature = from, .index = h.place.root.param })) continue;
                if (!(try holders.getOrPut(alloc, h.to)).found_existing) changed = true;
            }
        }
        for (self.taken.items) |t| {
            const copies = overlaps: {
                if (t.array.root == .param and (overlapping.contains(t.from) or
                    holders.contains(.{ .signature = t.from, .index = t.array.root.param }))) break :overlaps true;
                const receivers = live.get(t.from) orelse break :overlaps false;
                for (try self.globalsOf(t.from, t.array)) |array| {
                    for (receivers.keys()) |receiver| if (receiver.overlaps(array)) break :overlaps true;
                }
                break :overlaps false;
            };
            if (copies) try self.copied.put(alloc, t.node, {});
        }
    }

    /// The places of `key`, safe to read while the sets grow.
    fn copyOf(self: *Changes, comptime Key: type, sets: *const std.AutoHashMapUnmanaged(Key, Places), key: Key) ![]const Place {
        const set = sets.get(key) orelse return &.{};
        return self.arena.allocator().dupe(Place, set.keys());
    }

    /// The places in globals `place`, of the body `from`, may be.
    fn globalsOf(self: *Changes, from: ?Signature, place: Place) ![]const Place {
        const alloc = self.arena.allocator();
        const index = switch (place.root) {
            .global => return alloc.dupe(Place, &.{place}),
            .param => |index| index,
        };
        const lent = try alloc.dupe(Place, try self.copyOf(Param, &self.lent, .{ .signature = from.?, .index = index }));
        for (lent) |*p| p.* = try p.at(alloc, place.fields, place.cut);
        return lent;
    }

    /// The place in a global that is `place`, of the body `from`, and that a
    /// call of `callee` changes by the global's own name.
    fn broken(self: *Changes, callee: Signature, from: ?Signature, place: Place) !?Place {
        const set = self.sets.get(callee) orelse return null;
        for (try self.globalsOf(from, place)) |held| {
            for (set.keys()) |change| if (change.overlaps(held)) return held;
        }
        return null;
    }
};

// ── What analysis records ──

/// The place outside the body being analyzed that `path` is, or its `field`;
/// empty for one no other body can name.
fn placesOf(self: *SemanticAnalyzer, path: *const ast.Expr, field: ?[]const u8) ![]const Place {
    const alloc = self.changes.arena.allocator();
    var cut = elements.indexed(self, path);
    var place = try elements.writtenPlace(self, path, field);
    while (try elements.outward(self, place)) |next| {
        self.allocator.free(place.fields);
        place = next;
        cut = true;
    }
    defer self.allocator.free(place.fields);
    const root: Root = switch (place.root) {
        .fresh => return &.{},
        .this => .{ .param = null },
        .storage => |s| switch (s.kind) {
            .global => .{ .global = s.id },
            .lent => .{ .param = self.effects.params.get(s.id).?.index },
            .own, .view => return &.{},
        },
        // One of several paths, of which only the roots are known.
        .unknown => {
            var outsides: effects.Outsides = .empty;
            defer outsides.deinit(self.allocator);
            try effects.outsideOf(self, path, &outsides);
            const out = try alloc.alloc(Place, outsides.items.len);
            for (outsides.items, out) |o, *p| p.* = .{
                .root = if (o.param.index == effects.globals_index) .{ .global = o.global } else .{ .param = o.param.index },
                .cut = true,
            };
            return out;
        },
    };
    const fields = try alloc.alloc([]const u8, place.fields.len);
    for (fields, 0..) |*f, i| f.* = place.fields[place.fields.len - 1 - i];
    const rooted: Place = .{ .root = root };
    return alloc.dupe(Place, &.{try rooted.at(alloc, fields, cut)});
}

/// The body being analyzed has a set, so its verdicts are known.
pub fn begin(self: *SemanticAnalyzer, signature: Signature) !void {
    _ = try self.changes.sets.getOrPutValue(self.changes.arena.allocator(), signature, .empty);
}

/// The body stores into the analyzed `path`, or only its `field`.
pub fn write(self: *SemanticAnalyzer, path: *const ast.Expr, field: ?[]const u8) !void {
    const current = self.effects.current orelse return;
    for (try placesOf(self, path, field)) |place| _ = try self.changes.add(Signature, &self.changes.sets, current, place);
}

/// The body hands the analyzed `path` to a `^` parameter or a receiver.
pub fn hand(self: *SemanticAnalyzer, path: *const ast.Expr, to: Param) !void {
    for (try placesOf(self, path, null)) |place| {
        try self.changes.handed.append(self.changes.arena.allocator(), .{ .from = self.effects.current, .place = place, .to = to });
    }
}

/// The body takes an element out of the analyzed `array` at `node`.
pub fn take(self: *SemanticAnalyzer, node: ast.NodeId, array: *const ast.Expr) !void {
    const current = self.effects.current orelse return;
    for (try placesOf(self, array, null)) |place| {
        try self.changes.taken.append(self.changes.arena.allocator(), .{ .node = node, .from = current, .array = place });
    }
}

/// The body calls `signature` at `at`, while the `each` borrows around it live.
pub fn call(self: *SemanticAnalyzer, signature: Signature, at: *const ast.Expr) !void {
    if (self.effects.zig.contains(signature)) return;
    const alloc = self.changes.arena.allocator();
    if (self.effects.current) |from| try self.changes.calls.append(alloc, .{ .from = from, .to = signature });
    for (self.borrows.items) |borrow| for (try placesOf(self, borrow.source, null)) |place| {
        try self.changes.loans.append(alloc, .{
            .callee = signature,
            .from = self.effects.current,
            .place = place,
            .location = at.base.location(),
            .kind = .{ .each = try std.mem.join(alloc, ".", borrow.path) },
        });
    };
}

/// A call of `signature` lends its analyzed `^` `arguments` beside `receiver`,
/// what a method is called on.
pub fn lend(self: *SemanticAnalyzer, signature: Signature, receiver: ?*const ast.Expr, arguments: []const ast.CallArgument) !void {
    const alloc = self.changes.arena.allocator();
    for (arguments, 0..) |arg, i| {
        if (!arg.is_alias or arg.expr.data != .Variable) continue;
        const places = try placesOf(self, arg.expr, null);
        // A method's call is weighed once its receiver is known.
        if (receiver) |r| {
            try pair(self, places, try placesOf(self, r, null), arg.expr);
            continue;
        }
        for (arguments[0..i]) |earlier| {
            if (earlier.is_alias) try pair(self, places, try placesOf(self, earlier.expr, null), arg.expr);
        }
        for (places) |place| try self.changes.loans.append(alloc, .{
            .callee = signature,
            .from = self.effects.current,
            .place = place,
            .location = arg.expr.base.location(),
            .kind = .{ .argument = arg.expr.data.Variable.lexeme },
        });
    }
}

/// One call lends `a` and `b`. Two parameters that may be one place are the
/// caller's error, reported where it lends that place to both.
fn pair(self: *SemanticAnalyzer, a: []const Place, b: []const Place, at: *const ast.Expr) !void {
    const from = self.effects.current orelse return;
    for (a) |x| for (b) |y| {
        if ((x.root == .param) == (y.root == .param)) continue;
        try self.changes.pairs.append(self.changes.arena.allocator(), .{
            .from = from,
            .param = if (x.root == .param) x else y,
            .global = if (x.root == .param) y else x,
            .location = at.base.location(),
        });
    };
}

// ── Reports ──

/// Every body is analyzed and settled: report each loan a call breaks.
pub fn report(self: *SemanticAnalyzer) !void {
    const changes = &self.changes;
    // One error for a call that breaks several loans.
    var reported: ?Location = null;
    for (changes.loans.items) |loan| {
        if (reported) |last| if (std.meta.eql(last.range, loan.location.range) and std.mem.eql(u8, last.file, loan.location.file)) continue;
        const held = try changes.broken(loan.callee, loan.from, loan.place) orelse continue;
        reported = loan.location;
        self.fatal_error = true;
        const name = try spelling(self, held);
        switch (loan.kind) {
            .each => |path| self.reporter.reportCompileError(
                loan.location,
                ErrorCode.BORROW_CONFLICT,
                "this call changes the global '{s}', which an enclosing 'each' borrows as '^{s}': change the elements through the loop's binding",
                .{ name, path },
            ),
            .argument => |arg| self.reporter.reportCompileError(
                loan.location,
                ErrorCode.BORROW_CONFLICT,
                "this lends '{s}' to a call that also changes it as the global '{s}': change it through the ^ parameter",
                .{ arg, name },
            ),
        }
    }
    for (changes.pairs.items) |p| {
        const held = for (try changes.globalsOf(p.from, p.param)) |place| {
            if (place.overlaps(p.global)) break place;
        } else continue;
        self.fatal_error = true;
        self.reporter.reportCompileError(
            p.location,
            ErrorCode.BORROW_CONFLICT,
            "this call lends the global '{s}' twice: a caller already lent it to this function",
            .{try spelling(self, held)},
        );
    }
}

/// `place`, of a global, as a program spells it.
fn spelling(self: *SemanticAnalyzer, place: Place) ![]const u8 {
    const alloc = self.changes.arena.allocator();
    return std.mem.join(alloc, ".", try std.mem.concat(alloc, []const u8, &.{ &.{globalName(self, place.root.global)}, place.fields }));
}

fn globalName(self: *SemanticAnalyzer, storage: u32) []const u8 {
    var scopes = self.module_scopes.valueIterator();
    while (scopes.next()) |scope| {
        var names = scope.*.name_map.iterator();
        while (names.next()) |entry| if (entry.value_ptr.*.storage_id == storage) return entry.key_ptr.*;
    }
    return "?";
}
