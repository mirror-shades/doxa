//! What a function's body does to the storage it is handed, decided once by
//! analysis and read by codegen (docs/architecture.md, "Type authority").
//!
//! Three facts:
//!
//! - **Written parameters.** A by-value heap parameter is copied on entry
//!   unless no call can change it: its body never writes through it, and
//!   `writesShared` is false (B080). A body
//!   writes through a parameter, or through its method's receiver, when a
//!   path rooted at it is assigned into (`p.f is …`, `p[i] is …`), handed to
//!   an in-place intrinsic (`@push(p, …)`), borrowed (`each … in ^p`), lent
//!   to a `^` parameter its callee writes through, or the receiver of a
//!   method that writes its own receiver. Rebinding a parameter (`p is
//!   other`) replaces what its slot holds and writes no object, so it is not
//!   a write: not for a by-value parameter, and not for a `^` one, whose
//!   rebinding changes the lender's slot but not the object it held. The last
//!   two routes are edges between bodies, possibly in two records, so they
//!   are settled once every body is analyzed: the least fixpoint, so a cycle
//!   of bodies that only hand the storage to each other writes nothing. A
//!   callee whose body analysis never saw (a function value, a Zig function)
//!   is taken to write.
//! - **Shared writes.** A by-value argument the body only reads can still be
//!   the storage the call changes some other way: a global it was read from,
//!   the storage behind one of the call's `^` arguments, or the receiver it
//!   was read from. So a body that writes any of those copies its by-value
//!   heap parameters too (`writesShared`). Its globals are the pseudo
//!   parameter `globals_index`: written when a path rooted at a global array,
//!   struct or union is written (a string's bytes are written once, so a
//!   string global never changes a value already read from it), and relayed
//!   like a parameter when a global path is lent or is a method's receiver,
//!   and from every body the body calls. A Zig function cannot reach a Doxa
//!   global, so it writes none; a function value's body is unknown, so it is
//!   taken to.
//! - **Lent locals.** A local lent as `^` is addressable storage (a slot);
//!   every other local is an SSA variable. Storage ids are unique per binding,
//!   so the set is the program's, not a body's.
//!
//! Every root is identified by its storage (`StoreTarget.storage`, the binding
//! beneath any narrowing view) or by `this`, never by its spelling.

const std = @import("std");
const ast = @import("../../ast/ast.zig");
const elements = @import("elements.zig");
const SemanticAnalyzer = @import("semantic.zig").SemanticAnalyzer;

/// A parameter of an analyzed signature, or (`index` null) its method's
/// receiver, or (`index` `globals_index`) the globals its body writes.
pub const Param = struct {
    signature: *const ast.FunctionType,
    index: ?u32,
};

/// The `Param.index` that stands for the program's heap globals.
pub const globals_index = std.math.maxInt(u32);

pub const Effects = struct {
    /// The parameters and receivers some body writes through.
    written: std.AutoHashMapUnmanaged(Param, void) = .empty,
    /// `to` writes its storage, so `from` does: `from` is a path rooted at
    /// the receiver of a call to the method whose receiver is `to`, or the
    /// root of an argument lent to the `^` parameter `to`.
    relays: std.ArrayListUnmanaged(struct { from: Param, to: Param }) = .empty,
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

    pub fn deinit(self: *Effects, alloc: std.mem.Allocator) void {
        self.written.deinit(alloc);
        self.relays.deinit(alloc);
        self.lent.deinit(alloc);
        self.params.deinit(alloc);
        self.zig.deinit(alloc);
    }

    /// Every body is analyzed: a call whose callee writes its receiver or a
    /// `^` parameter writes the path handed to it. A callee in no `analyzed`
    /// signature has no body analysis saw, so it is taken to write.
    pub fn settle(self: *Effects, alloc: std.mem.Allocator, analyzed: *const std.AutoHashMap(*const ast.FunctionType, void)) !void {
        var changed = true;
        while (changed) {
            changed = false;
            for (self.relays.items) |relay| {
                if (self.written.contains(relay.from)) continue;
                if (analyzed.contains(relay.to.signature) and !self.written.contains(relay.to)) continue;
                try self.written.put(alloc, relay.from, {});
                changed = true;
            }
        }
    }

    pub fn paramWritten(self: *const Effects, signature: *const ast.FunctionType, index: u32) bool {
        return self.written.contains(.{ .signature = signature, .index = index });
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

/// The parameter or receiver of the body being analyzed that a path is rooted
/// at: the variable or `this` beneath its fields, elements and groupings; or
/// the body's globals, for a path rooted at a global that is not a string.
/// Null for a path rooted anywhere else, such as a call's fresh result, and
/// for a global path at the top level, which no parameter can hold.
fn rootParam(self: *SemanticAnalyzer, path: *const ast.Expr) ?Param {
    var at = path;
    while (true) switch (at.data) {
        .FieldAccess => |fa| at = fa.object,
        .Index => |idx| at = idx.array,
        .Grouping => |g| at = g orelse return null,
        .This => return self.effects.receiver,
        .Variable => {
            const target = self.getStoreTarget(at.base.id) orelse return null;
            if (target.global) {
                if (target.slot.base == .String) return null;
                const current = self.effects.current orelse return null;
                return .{ .signature = current, .index = globals_index };
            }
            return self.effects.params.get(target.storage);
        },
        else => return null,
    };
}

/// The body writes through `path`. Call once `path` is analyzed, so its root
/// has a store target.
pub fn write(self: *SemanticAnalyzer, path: *const ast.Expr) !void {
    try elements.write(self, path, null, null);
    try writeRoot(self, path);
}

/// The body writes `field` of the struct the analyzed `object` names.
pub fn writeField(self: *SemanticAnalyzer, object: *const ast.Expr, field: []const u8) !void {
    try elements.write(self, object, field, null);
    try writeRoot(self, object);
}

fn writeRoot(self: *SemanticAnalyzer, path: *const ast.Expr) !void {
    const param = rootParam(self, path) orelse return;
    try self.effects.written.put(self.allocator, param, {});
}

/// The body lends the analyzed `arg` to the `^` parameter `index` of
/// `signature`: a write if the callee writes through it, and a local the
/// lowering makes addressable.
pub fn lend(self: *SemanticAnalyzer, arg: *const ast.Expr, signature: *const ast.FunctionType, index: u32) !void {
    try elements.replace(self, arg.base.id);
    try elements.write(self, arg, null, .{ .signature = signature, .index = index });
    if (rootParam(self, arg)) |from| {
        try self.effects.relays.append(self.allocator, .{ .from = from, .to = .{ .signature = signature, .index = index } });
    }
    if (arg.data != .Variable) return;
    const target = self.getStoreTarget(arg.base.id) orelse return;
    if (!target.global) try self.effects.lent.put(self.allocator, target.storage, {});
}

/// The body calls the method `signature` on the analyzed `receiver`, which it
/// writes if the method writes its own receiver.
pub fn receiverCall(self: *SemanticAnalyzer, receiver: *const ast.Expr, signature: *const ast.FunctionType) !void {
    try elements.write(self, receiver, null, .{ .signature = signature, .index = null });
    const from = rootParam(self, receiver) orelse return;
    try self.effects.relays.append(self.allocator, .{ .from = from, .to = .{ .signature = signature, .index = null } });
}

/// The body calls `signature`, so it writes every global that body writes.
pub fn call(self: *SemanticAnalyzer, signature: *const ast.FunctionType) !void {
    if (self.effects.zig.contains(signature)) return;
    try elements.call(self, signature);
    const current = self.effects.current orelse return;
    try self.effects.relays.append(self.allocator, .{
        .from = .{ .signature = current, .index = globals_index },
        .to = .{ .signature = signature, .index = globals_index },
    });
}
