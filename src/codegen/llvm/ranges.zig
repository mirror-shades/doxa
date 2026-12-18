//! Integer value ranges over the register HIR (`plan/register-hir.md`,
//! "The emitter"): a forward pass over a function's values. A block
//! parameter's range is the hull of what every jump passes it, iterated to a
//! fixpoint and widened so a loop-carried accumulator settles on a one-sided
//! bound. A call's range is its callee's return range under the caller's
//! argument ranges, memoized and depth-limited. A branch on a comparison
//! bounds its operands further in the blocks only that edge leads to
//! (`Guards`), so a range is read at a block. After the fixpoint, loop counters
//! (`counters.zig`) bound a header parameter's value at a block from its entry
//! range, its per-iteration change and the number of iterations allowed by
//! an advancing index or a shrinking local string. Only `Facts.at` applies
//! these facts. The counter pass starts from `Facts.guardsAt`. A runtime
//! length guard applies only to the fast loop copy (`versioning.zig`) and
//! never narrows the shared facts. The emitter uses ranges to pick
//! floored-arithmetic shapes and skip proven overflow checks (`int_range.zig`).
//!
//! Every transfer is sound: a value the pass proves nothing about is the whole
//! of `i64`, which only costs a cheaper lowering, never correctness.

const std = @import("std");
const ir = @import("../hir/register/ir.zig");
const int_range = @import("int_range.zig");
const counters_mod = @import("counters.zig");

const IntRange = int_range.IntRange;
const ValueId = ir.ValueId;

/// How deep a call chain is followed for a return range.
const max_depth: usize = 6;
/// Iterations before a block parameter's moving bound is widened away.
const widen_after: usize = 2;

pub const Ranges = struct {
    alloc: std.mem.Allocator,
    module: *const ir.Module,
    /// Return ranges by callee and argument ranges.
    summaries: std.ArrayListUnmanaged(Summary) = .empty,
    /// Callees being analyzed, for recursion.
    active: std.ArrayListUnmanaged(ir.FunctionId) = .empty,
    /// Each analyzed function's guards, which no argument changes.
    guards: std.AutoHashMapUnmanaged(ir.FunctionId, *const Guards) = .empty,

    const Summary = struct { callee: ir.FunctionId, args: []const IntRange, ret: IntRange };

    pub fn init(alloc: std.mem.Allocator, module: *const ir.Module) Ranges {
        return .{ .alloc = alloc, .module = module };
    }

    /// The ranges of `id`, its parameters unknown.
    pub fn function(self: *Ranges, id: ir.FunctionId) !Facts {
        const f = &self.module.functions[@intFromEnum(id)];
        const params = try self.alloc.alloc(IntRange, f.params().len);
        @memset(params, .unknown());
        const result = try self.analyze(id, params, 0);
        const guards = try self.guardsOf(id);
        const base: Facts = .{ .values = result.values, .guards = guards };
        return .{ .values = result.values, .guards = guards, .counters = try counters_mod.analyze(self.alloc, f, base) };
    }

    fn guardsOf(self: *Ranges, id: ir.FunctionId) !*const Guards {
        if (self.guards.get(id)) |g| return g;
        const g = try self.alloc.create(Guards);
        g.* = try Guards.init(self.alloc, &self.module.functions[@intFromEnum(id)]);
        try self.guards.put(self.alloc, id, g);
        return g;
    }

    const Result = struct { values: []IntRange, ret: IntRange };

    fn analyze(self: *Ranges, id: ir.FunctionId, params: []const IntRange, depth: usize) std.mem.Allocator.Error!Result {
        const f = &self.module.functions[@intFromEnum(id)];
        const values = try self.alloc.alloc(IntRange, f.values.len);
        @memset(values, .unknown());
        // Null until some jump reaches the parameter.
        const seen = try self.alloc.alloc(?IntRange, f.values.len);
        @memset(seen, null);
        const visits = try self.alloc.alloc(usize, f.values.len);
        @memset(visits, 0);
        for (f.params(), params) |p, r| {
            values[@intFromEnum(p)] = r;
            seen[@intFromEnum(p)] = r;
        }

        try self.active.append(self.alloc, id);
        defer _ = self.active.pop();

        const guards = try self.guardsOf(id);
        const facts: Facts = .{ .values = values, .guards = guards };
        const order = guards.order;
        var ret: ?IntRange = null;
        var changed = true;
        while (changed) {
            changed = false;
            for (order) |b| {
                const block = f.blocks[@intFromEnum(b)];
                // A block whose parameters no jump has reached yet waits for
                // one; reverse postorder reaches it after its forward edges.
                if (b != .entry and block.params.len != 0 and seen[@intFromEnum(block.params[0])] == null) continue;
                for (block.params) |p| {
                    if (seen[@intFromEnum(p)]) |r| values[@intFromEnum(p)] = r;
                }
                for (block.insts) |inst| {
                    const r = inst.result orelse continue;
                    values[@intFromEnum(r)] = try self.transfer(f, inst.op, facts, b, depth);
                }
                switch (block.term) {
                    .@"return" => |v| if (v) |value| {
                        const r = facts.guardsAt(b, value);
                        ret = if (ret) |prev| IntRange.hull(prev, r) else r;
                    },
                    else => {},
                }
                const Ctx = struct {
                    f: *const ir.Function,
                    facts: Facts,
                    from: ir.BlockId,
                    seen: []?IntRange,
                    visits: []usize,
                    changed: *bool,

                    fn edge(ctx: @This(), call: ir.BlockCall) error{}!void {
                        const target = ctx.f.blocks[@intFromEnum(call.block)];
                        for (target.params, call.args) |p, arg| {
                            const slot = &ctx.seen[@intFromEnum(p)];
                            const incoming = ctx.facts.guardsAt(ctx.from, arg);
                            const next = if (slot.*) |old| widen(old, IntRange.hull(old, incoming), ctx.visits[@intFromEnum(p)]) else incoming;
                            if (slot.* == null or !slot.*.?.eql(next)) {
                                slot.* = next;
                                ctx.visits[@intFromEnum(p)] += 1;
                                ctx.changed.* = true;
                            }
                        }
                    }
                };
                block.term.forEachSuccessor(Ctx{ .f = f, .facts = facts, .from = b, .seen = seen, .visits = visits, .changed = &changed }, Ctx.edge) catch unreachable;
            }
        }
        return .{ .values = values, .ret = ret orelse .unknown() };
    }

    fn transfer(self: *Ranges, f: *const ir.Function, op: ir.Op, facts: Facts, b: ir.BlockId, depth: usize) std.mem.Allocator.Error!IntRange {
        return switch (op) {
            .constant => |c| switch (c) {
                .int => |v| .exact(v),
                .byte => |v| .exact(v),
                .enum_variant => |v| .exact(v),
                else => .unknown(),
            },
            .arith => |a| switch (f.typeOf(a.lhs).doxa) {
                .Int => int_range.arithRange(a.op, .Int, facts.guardsAt(b, a.lhs), facts.guardsAt(b, a.rhs)),
                .Byte => int_range.arithRange(a.op, .Byte, facts.guardsAt(b, a.lhs), facts.guardsAt(b, a.rhs)),
                else => .unknown(),
            },
            .neg => |u| if (f.typeOf(u.operand).doxa == .Int) IntRange.negate(facts.guardsAt(b, u.operand)) else .unknown(),
            // A byte widened to an int holds `[0, 256)`.
            .convert => |u| if (f.typeOf(u.operand).eql(.of(.Byte))) IntRange.below(256) else .unknown(),
            .array_len, .str_len, .member_index => .{ .lo = 0, .lo_known = true },
            .call => |c| try self.callRange(c.callee, c.args, facts, b, depth),
            else => .unknown(),
        };
    }

    fn callRange(self: *Ranges, callee: ir.FunctionId, args: []const ValueId, facts: Facts, b: ir.BlockId, depth: usize) std.mem.Allocator.Error!IntRange {
        const f = &self.module.functions[@intFromEnum(callee)];
        if (f.ret != .Int) return .unknown();
        if (depth >= max_depth) return .unknown();
        for (self.active.items) |a| {
            if (a == callee) return .unknown();
        }
        const arg_ranges = try self.alloc.alloc(IntRange, args.len);
        for (args, arg_ranges) |a, *r| r.* = facts.guardsAt(b, a);
        for (self.summaries.items) |s| {
            if (s.callee != callee or s.args.len != arg_ranges.len) continue;
            const same = for (s.args, arg_ranges) |x, y| {
                if (!x.eql(y)) break false;
            } else true;
            if (same) return s.ret;
        }
        const result = try self.analyze(callee, arg_ranges, depth + 1);
        try self.summaries.append(self.alloc, .{ .callee = callee, .args = arg_ranges, .ret = result.ret });
        return result.ret;
    }
};

/// A function's ranges: what each value holds wherever it is defined, and what
/// the branches taken to reach a block add.
pub const Facts = struct {
    values: []const IntRange,
    guards: *const Guards,
    counters: ?*const counters_mod.Counters = null,

    /// The range of `v` in `block`.
    pub fn at(self: Facts, block: ir.BlockId, v: ValueId) IntRange {
        var r = self.guardsAt(block, v);
        if (self.counters) |c| r = c.tighten(self, block, v, r);
        return r;
    }

    /// The range `v` holds in `block` from the value ranges and branch guards
    /// alone, without the iteration counters the loop pass adds.
    pub fn guardsAt(self: Facts, block: ir.BlockId, v: ValueId) IntRange {
        var r = self.values[@intFromEnum(v)];
        for (self.guards.by_value[@intFromEnum(v)].items) |g| {
            if (!self.guards.dominates(g.block, block)) continue;
            const bound = int_range.compareBound(g.op, g.ty, self.values[@intFromEnum(g.other)]) orelse continue;
            r = r.clip(bound);
        }
        return r;
    }
};

/// The comparisons that hold in each block of a function: `v op other`
/// throughout the blocks `block` dominates, when the only edge into `block` is
/// the side of a branch on which it is true. Values are immutable and a
/// compared value's definition dominates the branch, so every path from that
/// definition to such a block takes the edge: the fact is about the same
/// `v`, in a loop too.
pub const Guards = struct {
    pub const Guard = struct { block: ir.BlockId, op: ir.CompareOp, ty: ir.HIRType, other: ValueId };

    order: []const ir.BlockId,
    /// The dominator tree numbered in preorder: `a` dominates `b` when `b`'s
    /// number is among the `size[a]` from `a`'s.
    pre: []u32,
    size: []u32,
    /// Each block's immediate predecessors, by block number.
    preds: []std.ArrayListUnmanaged(u32),
    by_value: []std.ArrayListUnmanaged(Guard),

    fn init(alloc: std.mem.Allocator, f: *const ir.Function) !Guards {
        const n = f.blocks.len;
        var self: Guards = .{
            .order = try reversePostorder(alloc, f),
            .pre = try alloc.alloc(u32, n),
            .size = try alloc.alloc(u32, n),
            .preds = try alloc.alloc(std.ArrayListUnmanaged(u32), n),
            .by_value = try alloc.alloc(std.ArrayListUnmanaged(Guard), f.values.len),
        };
        @memset(self.by_value, .empty);
        @memset(self.preds, .empty);
        for (self.order) |b| {
            for (try successors(alloc, f, b)) |s| try self.preds[@intFromEnum(s)].append(alloc, @intFromEnum(b));
        }
        try self.number(alloc, self.preds);

        for (self.order) |b| {
            const branch = switch (f.blocks[@intFromEnum(b)].term) {
                .branch => |t| t,
                else => continue,
            };
            const def = switch (f.values[@intFromEnum(branch.cond)].def) {
                .inst => |d| d,
                .param => continue,
            };
            const cmp = switch (f.blocks[@intFromEnum(def.block)].insts[def.index].op) {
                .cmp => |c| c,
                else => continue,
            };
            const ty = f.typeOf(cmp.lhs).doxa;
            if (ty != .Int and ty != .Byte) continue;
            for ([_]ir.BlockId{ branch.then.block, branch.@"else".block }, [_]ir.CompareOp{ cmp.op, negated(cmp.op) }) |target, op| {
                // Both sides of one branch into a block are two edges.
                if (target == .entry or self.preds[@intFromEnum(target)].items.len != 1) continue;
                try self.by_value[@intFromEnum(cmp.lhs)].append(alloc, .{ .block = target, .op = op, .ty = ty, .other = cmp.rhs });
                try self.by_value[@intFromEnum(cmp.rhs)].append(alloc, .{ .block = target, .op = swapped(op), .ty = ty, .other = cmp.lhs });
            }
        }
        return self;
    }

    /// Number the dominator tree, found as the verifier finds it (Cooper,
    /// Harvey, Kennedy: "A Simple, Fast Dominance Algorithm").
    fn number(self: *Guards, alloc: std.mem.Allocator, preds: []const std.ArrayListUnmanaged(u32)) !void {
        const none = std.math.maxInt(u32);
        const n = self.pre.len;
        const rank = try alloc.alloc(u32, n);
        for (self.order, 0..) |b, i| rank[@intFromEnum(b)] = @intCast(i);
        const idom = try alloc.alloc(u32, n);
        @memset(idom, none);
        idom[0] = 0;
        var changed = true;
        while (changed) {
            changed = false;
            for (self.order[1..]) |b| {
                var new: u32 = none;
                for (preds[@intFromEnum(b)].items) |p| {
                    if (idom[p] == none) continue;
                    if (new == none) {
                        new = p;
                        continue;
                    }
                    var x = p;
                    while (x != new) {
                        while (rank[x] > rank[new]) x = idom[x];
                        while (rank[new] > rank[x]) new = idom[new];
                    }
                }
                if (idom[@intFromEnum(b)] != new) {
                    idom[@intFromEnum(b)] = new;
                    changed = true;
                }
            }
        }

        // A block's dominator precedes it in `order`, so sizes sum backward
        // and numbers are handed out forward.
        @memset(self.size, 1);
        var i = self.order.len;
        while (i > 1) {
            i -= 1;
            const b = @intFromEnum(self.order[i]);
            self.size[idom[b]] += self.size[b];
        }
        const next = try alloc.alloc(u32, n);
        self.pre[0] = 0;
        next[0] = 1;
        for (self.order[1..]) |block| {
            const b = @intFromEnum(block);
            self.pre[b] = next[idom[b]];
            next[idom[b]] += self.size[b];
            next[b] = self.pre[b] + 1;
        }
    }

    pub fn dominates(self: *const Guards, a: ir.BlockId, b: ir.BlockId) bool {
        const first = self.pre[@intFromEnum(a)];
        const at = self.pre[@intFromEnum(b)];
        return first <= at and at < first + self.size[@intFromEnum(a)];
    }

    /// What holds where `op` does not.
    fn negated(op: ir.CompareOp) ir.CompareOp {
        return switch (op) {
            .Eq => .Ne,
            .Ne => .Eq,
            .Lt => .Ge,
            .Le => .Gt,
            .Gt => .Le,
            .Ge => .Lt,
        };
    }

    /// `op` with its operands exchanged.
    fn swapped(op: ir.CompareOp) ir.CompareOp {
        return switch (op) {
            .Eq, .Ne => op,
            .Lt => .Gt,
            .Le => .Ge,
            .Gt => .Lt,
            .Ge => .Le,
        };
    }
};

/// The blocks of `f` in reverse postorder from the entry.
pub fn reversePostorder(alloc: std.mem.Allocator, f: *const ir.Function) ![]const ir.BlockId {
    const visited = try alloc.alloc(bool, f.blocks.len);
    @memset(visited, false);
    var post: std.ArrayListUnmanaged(ir.BlockId) = .empty;
    const Frame = struct { block: ir.BlockId, succ: []const ir.BlockId, next: usize };
    var stack: std.ArrayListUnmanaged(Frame) = .empty;
    visited[0] = true;
    try stack.append(alloc, .{ .block = .entry, .succ = try successors(alloc, f, .entry), .next = 0 });
    while (stack.items.len > 0) {
        const top = &stack.items[stack.items.len - 1];
        if (top.next < top.succ.len) {
            const s = top.succ[top.next];
            top.next += 1;
            if (!visited[@intFromEnum(s)]) {
                visited[@intFromEnum(s)] = true;
                try stack.append(alloc, .{ .block = s, .succ = try successors(alloc, f, s), .next = 0 });
            }
            continue;
        }
        try post.append(alloc, top.block);
        _ = stack.pop();
    }
    std.mem.reverse(ir.BlockId, post.items);
    return post.items;
}

fn successors(alloc: std.mem.Allocator, f: *const ir.Function, b: ir.BlockId) ![]const ir.BlockId {
    var out: std.ArrayListUnmanaged(ir.BlockId) = .empty;
    const Collect = struct {
        list: *std.ArrayListUnmanaged(ir.BlockId),
        alloc: std.mem.Allocator,
        fn add(ctx: @This(), call: ir.BlockCall) std.mem.Allocator.Error!void {
            try ctx.list.append(ctx.alloc, call.block);
        }
    };
    try f.blocks[@intFromEnum(b)].term.forEachSuccessor(Collect{ .list = &out, .alloc = alloc }, Collect.add);
    return out.items;
}

/// The join of a parameter's old range with a new incoming one, widened once
/// it has moved `widen_after` times: an end that moved outward is unbounded.
/// Each end widens at most once, so the fixpoint terminates.
fn widen(old: IntRange, joined: IntRange, visits: usize) IntRange {
    if (visits < widen_after) return joined;
    var out = joined;
    if (old.lo_known and joined.lo_known and joined.lo < old.lo) out.lo_known = false;
    if (old.hi_known and joined.hi_known and joined.hi > old.hi) out.hi_known = false;
    if (!out.lo_known) out.lo = std.math.minInt(i64);
    if (!out.hi_known) out.hi = std.math.maxInt(i64);
    if (!(old.konst != null and joined.konst == old.konst)) out.konst = null;
    return out;
}
