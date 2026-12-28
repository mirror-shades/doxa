//! Arenas opened late. A function that may allocate usually does so on some of
//! its paths only: `check` builds a message when something is wrong, and
//! returns at once otherwise. The generator opens the arena of a body, a loop
//! or a block where that starts. This moves the `scope.enter` down to the
//! blocks that use the arena, so that a path which allocates nothing opens
//! none. The arena pass (`arenas.zig`) runs it last, once every arena left is
//! needed somewhere.
//!
//! An arena moves from the block that opens it to a set of blocks further down
//! the dominator tree, and is opened in each instead. For each of them:
//!
//! - the block dominates every block that can be reached from it before the
//!   arena is closed. No path then arrives where the arena is open with it
//!   closed, or opens it twice, as one around a loop would;
//! - none of those blocks resets the arena.
//!
//! Together the blocks dominate every use of the arena. Its `scope.exit`s stay
//! on the paths that open it and go from the others. An arena whose uses allow
//! no such set, as when a path that allocates meets one that does not before
//! the arena is closed, stays where it is.
//!
//! Arenas still open and close innermost first: opening one inside another is
//! a use of the outer one, and so is lending it to a call.

const std = @import("std");
const ir = @import("ir.zig");
const verify = @import("verify.zig");
const arenas = @import("arenas.zig");

const Alloc = std.mem.Allocator;
const ValueId = ir.ValueId;
const BlockId = ir.BlockId;
const Blocks = std.ArrayListUnmanaged(BlockId);

/// `f` with its arenas opened as late as can be, or null when none moves.
pub fn run(alloc: Alloc, scratch: Alloc, program: *const ir.Program, f: *const ir.Function) Alloc.Error!?ir.Function {
    if (f.blocks.len == 1) return null;
    var moved: ?ir.Function = null;
    // Each move takes an arena further down the dominator tree, so this ends.
    // Moving one may let the arena it was opened in follow.
    search: while (true) {
        const at = if (moved) |*m| m else f;
        if (!opensAny(at)) return moved;
        // A function that does not verify is left for the verifier to report.
        const facts = try verify.facts(scratch, program, at) orelse return moved;
        const families = try arenas.Families.init(scratch, at);
        const children = try scratch.alloc(Blocks, at.blocks.len);
        @memset(children, .empty);
        for (1..at.blocks.len) |b| try children[@intFromEnum(facts.immediateDominator(@enumFromInt(b)))].append(scratch, @enumFromInt(b));
        for (at.blocks, 0..) |block, b| {
            for (block.insts) |inst| {
                if (inst.op != .scope_enter) continue;
                const sink = try Sink.init(scratch, at, &facts, &families, children, inst, @enumFromInt(b)) orelse continue;
                const next = try sink.apply(alloc) orelse continue;
                if (try verify.verify(scratch, program, &next) != null) continue;
                moved = next;
                continue :search;
            }
        }
        return moved;
    }
}

fn opensAny(f: *const ir.Function) bool {
    for (f.blocks) |block| for (block.insts) |inst| if (inst.op == .scope_enter) return true;
    return false;
}

/// One arena on its way down.
const Sink = struct {
    alloc: Alloc,
    f: *const ir.Function,
    facts: *const verify.Facts,
    families: *const arenas.Families,
    /// The dominator tree.
    children: []const Blocks,
    /// The instruction that opens the arena, and its block.
    enter: ir.Inst,
    home: BlockId,
    family: u32,
    /// By block: the first instruction that uses the arena other than to open,
    /// close or reset it.
    first_use: []?usize,
    closes: []bool,
    resets: []bool,
    /// Each slot's arena once this one has moved.
    slots: []?ValueId,

    fn init(alloc: Alloc, f: *const ir.Function, facts: *const verify.Facts, families: *const arenas.Families, children: []const Blocks, enter: ir.Inst, home: BlockId) Alloc.Error!?Sink {
        const self = Sink{
            .alloc = alloc,
            .f = f,
            .facts = facts,
            .families = families,
            .children = children,
            .enter = enter,
            .home = home,
            .family = families.of(enter.result.?),
            .first_use = try alloc.alloc(?usize, f.blocks.len),
            .closes = try alloc.alloc(bool, f.blocks.len),
            .resets = try alloc.alloc(bool, f.blocks.len),
            .slots = try alloc.alloc(?ValueId, f.slots.len),
        };
        @memset(self.first_use, null);
        @memset(self.closes, false);
        @memset(self.resets, false);
        for (f.slots, self.slots) |slot, *arena| arena.* = slot.arena;
        self.freeSlots();
        for (f.blocks, 0..) |block, b| {
            for (block.insts, 0..) |inst, i| switch (inst.op) {
                .scope_exit => |s| if (self.isArena(s.arena)) {
                    self.closes[b] = true;
                },
                .scope_reset => |s| if (self.isArena(s.arena)) {
                    self.resets[b] = true;
                },
                else => if (self.first_use[b] == null and self.uses(&inst.op)) {
                    self.first_use[b] = i;
                },
            };
        }
        // Used where it is opened: every path needs it.
        return if (self.first_use[@intFromEnum(home)] == null) self else null;
    }

    fn isArena(self: *const Sink, arena: ?ValueId) bool {
        const a = arena orelse return false;
        return self.families.of(a) == self.family;
    }

    fn uses(self: *const Sink, op: *const ir.Op) bool {
        if (op.* == .slot_addr) return self.isArena(self.slots[@intFromEnum(op.slot_addr)]);
        ir.forEachOperand(op, self, useOf) catch return true;
        return false;
    }

    fn useOf(self: *const Sink, v: ValueId) error{Uses}!void {
        if (self.f.typeOf(v) == .arena and self.isArena(v)) return error.Uses;
    }

    /// Take this arena off the string slots that can do without it: a variable
    /// that only holds strings made elsewhere needs none (`ir.SlotInfo`).
    fn freeSlots(self: *const Sink) void {
        // A slot has none only if no arena opened here could free what it
        // holds, and an outer one could.
        if (self.facts.parentOf(self.enter.op.scope_enter.parent) != null) return;
        for (self.f.slots, self.slots) |slot, *arena| {
            if (slot.ty == .String and self.isArena(slot.arena)) arena.* = null;
        }
        // Freeing one may rest on another being free, so start with them all.
        var changed = true;
        while (changed) {
            changed = false;
            for (self.f.blocks) |block| for (block.insts) |inst| switch (inst.op) {
                .str_view, .debug_value => {},
                .str_set => |s| if (self.freedSlot(s.buffer)) |slot| {
                    if (self.outlivesFunction(s.value)) continue;
                    self.slots[slot] = self.f.slots[slot].arena;
                    changed = true;
                },
                // Lent, or appended to.
                else => ir.forEachOperand(&inst.op, KeepSlot{ .sink = self, .changed = &changed }, KeepSlot.visit) catch unreachable,
            };
        }
    }

    const KeepSlot = struct {
        sink: *const Sink,
        changed: *bool,

        fn visit(ctx: KeepSlot, v: ValueId) error{}!void {
            const slot = ctx.sink.freedSlot(v) orelse return;
            ctx.sink.slots[slot] = ctx.sink.f.slots[slot].arena;
            ctx.changed.* = true;
        }
    };

    /// The slot `v` addresses, if this arena has been taken off it.
    fn freedSlot(self: *const Sink, v: ValueId) ?usize {
        const op = self.definition(v) orelse return null;
        if (op != .slot_addr) return null;
        const slot = @intFromEnum(op.slot_addr);
        return if (self.slots[slot] == null and self.f.slots[slot].arena != null) slot else null;
    }

    fn definition(self: *const Sink, v: ValueId) ?ir.Op {
        return switch (self.f.values[@intFromEnum(v)].def) {
            .param => null,
            .inst => |at| self.f.blocks[@intFromEnum(at.block)].insts[at.index].op,
        };
    }

    /// Whether the string `v` outlives every arena opened here, given the slots
    /// freed so far.
    fn outlivesFunction(self: *const Sink, v: ValueId) bool {
        var string = v;
        while (true) {
            if (self.facts.outlivesFunction(self.facts.region(string) orelse return false)) return true;
            string = switch (self.definition(string) orelse return false) {
                .str_view => |s| return self.freedSlot(s.buffer) != null,
                .str_substring => |s| s.string,
                .str_char => |s| s.string,
                else => return false,
            };
        }
    }

    /// Find where to open the arena in the part of the dominator tree under
    /// `b`, and add it to `places`. False when only a block above `b` will do.
    fn find(self: *const Sink, b: BlockId, places: *Blocks) Alloc.Error!bool {
        if (self.first_use[@intFromEnum(b)] == null) {
            const before = places.items.len;
            for (self.children[@intFromEnum(b)].items) |child| {
                if (!try self.find(child, places)) break;
            } else return true;
            // One of them needs it opened here or above, which covers all.
            places.shrinkRetainingCapacity(before);
        }
        try places.append(self.alloc, b);
        return self.canOpen(b);
    }

    /// Whether the arena can be opened in `from`: `from` dominates every block
    /// reached from it with the arena open, and none of them resets it.
    fn canOpen(self: *const Sink, from: BlockId) Alloc.Error!bool {
        const seen = try self.alloc.alloc(bool, self.f.blocks.len);
        @memset(seen, false);
        var work: Blocks = .empty;
        try work.append(self.alloc, from);
        const Next = struct {
            alloc: Alloc,
            work: *Blocks,
            fn visit(ctx: @This(), call: ir.BlockCall) Alloc.Error!void {
                try ctx.work.append(ctx.alloc, call.block);
            }
        };
        var first = true;
        while (work.pop()) |b| : (first = false) {
            if (seen[@intFromEnum(b)]) continue;
            // `from` itself again would open it twice.
            if (!first and (b == from or !self.facts.dominates(from, b))) return false;
            if (!first) seen[@intFromEnum(b)] = true;
            if (self.resets[@intFromEnum(b)]) return false;
            if (self.closes[@intFromEnum(b)]) continue;
            try self.f.blocks[@intFromEnum(b)].term.forEachSuccessor(Next{ .alloc = self.alloc, .work = &work }, Next.visit);
        }
        return true;
    }

    /// The function with the arena opened further down, or null when it has to
    /// stay.
    fn apply(self: *const Sink, alloc: Alloc) Alloc.Error!?ir.Function {
        var places: Blocks = .empty;
        if (!try self.find(self.home, &places)) return null;
        if (std.mem.indexOfScalar(BlockId, places.items, self.home) != null) return null;
        // A slot names one arena.
        if (places.items.len > 1) for (self.slots) |arena| if (self.isArena(arena)) return null;

        // First open it in each place and name that arena in the blocks the
        // place dominates, then drop what is left of the old one.
        var values: std.ArrayListUnmanaged(ir.ValueInfo) = .empty;
        try values.appendSlice(self.alloc, self.f.values);
        const blocks = try self.alloc.dupe(ir.Block, self.f.blocks);
        const slots = try self.alloc.dupe(ir.SlotInfo, self.f.slots);
        for (slots, self.slots) |*slot, arena| slot.arena = arena;
        for (places.items) |place| {
            const opened: ValueId = @enumFromInt(values.items.len);
            try values.append(self.alloc, .{ .ty = .arena, .def = undefined });
            for (slots) |*slot| if (self.isArena(slot.arena)) {
                slot.arena = opened;
            };
            for (blocks, 0..) |*block, b| {
                if (!self.facts.dominates(place, @enumFromInt(b))) continue;
                var insts: std.ArrayListUnmanaged(ir.Inst) = .empty;
                const rename = Rename{ .sink = self, .to = opened };
                const at = if (b == @intFromEnum(place)) self.first_use[b] orelse block.insts.len else null;
                for (block.insts, 0..) |inst, i| {
                    if (at == i) try insts.append(self.alloc, self.opening(opened, inst.span));
                    var named = inst;
                    named.op = try ir.mapOperands(self.alloc, inst.op, rename, Rename.value);
                    try insts.append(self.alloc, named);
                }
                if (at == block.insts.len) try insts.append(self.alloc, self.opening(opened, block.term_span));
                block.insts = insts.items;
                for (block.insts, 0..) |inst, i| if (inst.result) |r| {
                    values.items[@intFromEnum(r)].def = .{ .inst = .{ .block = @enumFromInt(b), .index = @intCast(i) } };
                };
            }
        }
        var open = self.f.*;
        open.values = values.items;
        open.blocks = blocks;
        open.slots = slots;

        var edit = try arenas.Edit.init(self.alloc, &open);
        for (blocks, 0..) |block, b| {
            for (block.params, 0..) |p, k| edit.drop_param[b][k] = self.isOld(p);
            for (block.insts, 0..) |inst, i| edit.drop_inst[b][i] = switch (inst.op) {
                .scope_enter => self.isOld(inst.result.?),
                .scope_exit => |s| self.isOld(s.arena),
                .scope_reset => |s| self.isOld(s.arena),
                else => false,
            };
        }
        return try edit.apply(alloc, &open);
    }

    /// Whether `v` is the arena as it was, not one of those opened instead.
    fn isOld(self: *const Sink, v: ValueId) bool {
        return @intFromEnum(v) < self.f.values.len and self.isArena(v);
    }

    /// The arena opened before an instruction at `before`, and as part of it.
    fn opening(self: *const Sink, opened: ValueId, before: ir.SrcSpan) ir.Inst {
        var inst = ir.Inst{ .op = self.enter.op, .result = opened, .span = before };
        inst.span.is_stmt = false;
        return inst;
    }

    const Rename = struct {
        sink: *const Sink,
        to: ValueId,

        fn value(ctx: Rename, v: ValueId) error{}!ValueId {
            return if (ctx.sink.isOld(v)) ctx.to else v;
        }
    };
};
