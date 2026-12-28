//! Loop counters: what a loop-carried variable changes by each iteration and
//! how many iterations can complete before a block runs. A header parameter
//! whose net change per iteration is a constant interval is a counter; one
//! that always advances by at least a fixed step is an index, which bounds the
//! completed iterations at a block. Those bounds feed `Facts.at` and let the
//! existing overflow predicate drop checks on counters derived from a bounded
//! index.
//! A local string shortened on every back edge also bounds the iterations.
//! When only its runtime length is tight enough, record a guarded version
//! for the emitter without changing the facts used by the checked loop.
//!
//! The analysis works innermost loop out (an outer loop's change through an
//! inner loop needs the inner loop's own per-iteration change and iteration
//! bound), then outermost loop in (an inner loop's entry values may be bounded
//! by an outer loop's counters). Every step is conservative: an irregular
//! function, an unmodeled expression, an overflow in the arithmetic, or the
//! work budget running out drops the extra facts, leaving the guards-only
//! ranges and every check in place.

const std = @import("std");
const ir = @import("../hir/register/ir.zig");
const ranges = @import("ranges.zig");
const int_range = @import("int_range.zig");
const versioning = @import("versioning.zig");

const IntRange = int_range.IntRange;
const ValueId = ir.ValueId;
const BlockId = ir.BlockId;
const Allocator = std.mem.Allocator;

const max_work: usize = 200_000;
const min_i64: i128 = std.math.minInt(i64);
const max_i64: i128 = std.math.maxInt(i64);

const AnalysisError = Allocator.Error || error{SkipCounters};

// One budget for discovery and both analysis passes. Reserve whole scans
// before allocating their scratch space. Charge variable-length walks as
// they go, so even a long chain of lexical parents can stop early.
const Budget = struct {
    remaining: usize = max_work,

    fn spend(self: *Budget, units: usize) error{SkipCounters}!void {
        if (units > self.remaining) return error.SkipCounters;
        self.remaining -= units;
    }
};

const Sym = union(enum) {
    unknown,
    abs: struct { lo: i128, hi: i128 },
    rel: struct { param: u32, lo: i128, hi: i128 },
};

const Delta = struct { known: bool = false, lo: i128 = 0, hi: i128 = 0 };
const Index = struct { param: u32, increasing: bool, step: i128 };

const AllEdge = struct { from: BlockId, call: ir.BlockCall };

const Drain = struct {
    slot: ir.SlotId,
    limit: i128,
    blocks: []const BlockId,
};

const Loop = struct {
    header: BlockId,
    body: []bool,
    body_size: usize,
    body_entry: BlockId,
    latch: BlockId,
    drain: ?Drain = null,
    parent: ?u32 = null,
    children: std.ArrayListUnmanaged(u32) = .empty,
    params: []const ValueId,
    deltas: []Delta,
    indices: []Index,
    nmax: ?i128 = null,
    start: []IntRange,
    entry: AllEdge,
    exit_edges: []AllEdge,
    sym: std.AutoHashMapUnmanaged(ValueId, Sym) = .empty,
    entry_syms: []Sym = &.{},
};

const Fact = struct {
    loop: u32,
    param: u32,
    lo: i128,
    hi: i128,
    from: BlockId,
};

pub const Counters = struct {
    alloc: Allocator,
    loops: []Loop,
    by_value: []std.ArrayListUnmanaged(Fact),
    versions: std.ArrayListUnmanaged(versioning.Plan) = .empty,

    /// Narrow `base`, the range at `block` from values and guards, with every
    /// counter fact that applies to `v` there.
    pub fn tighten(self: *const Counters, facts: ranges.Facts, block: BlockId, v: ValueId, base: IntRange) IntRange {
        const list = self.by_value[@intFromEnum(v)];
        if (list.items.len == 0) return base;
        var out = base;
        for (list.items) |fact| {
            if (!facts.guards.dominates(fact.from, block)) continue;
            const loop = &self.loops[fact.loop];
            if (!loop.deltas[fact.param].known) continue;
            const k = boundAt(loop, facts, block) orelse continue;
            const r = counterRange(loop.start[fact.param], loop.deltas[fact.param], k, fact.lo, fact.hi) orelse continue;
            out = out.clip(r);
        }
        return out;
    }

    fn boundAt(loop: *const Loop, facts: ranges.Facts, block: BlockId) ?i128 {
        const b = @intFromEnum(block);
        if (loop.body[b] and block != loop.header) {
            // A nonempty string still has at least one iteration left.
            var best: ?i128 = if (loop.drain) |d| @max(0, d.limit - 1) else null;
            for (loop.indices) |idx| {
                const k = computeK(loop, idx, facts, block) orelse continue;
                if (best == null or k < best.?) best = k;
            }
            return best;
        }
        return loop.nmax;
    }
};

/// Return no counter facts for loop-free or irregular functions, or when the
/// work cap runs out. Allocation failures still propagate to the caller.
pub fn analyze(alloc: Allocator, f: *const ir.Function, base: ranges.Facts) Allocator.Error!?*const Counters {
    return analyzeBounded(alloc, f, base) catch |err| switch (err) {
        error.SkipCounters => null,
        error.OutOfMemory => error.OutOfMemory,
    };
}

fn analyzeBounded(alloc: Allocator, f: *const ir.Function, base: ranges.Facts) AnalysisError!?*const Counters {
    var budget = Budget{};
    const n = f.blocks.len;
    try budget.spend(n);

    var edges: std.ArrayListUnmanaged(AllEdge) = .empty;
    var outgoing = try alloc.alloc(std.ArrayListUnmanaged(usize), n);
    @memset(outgoing, .empty);
    for (f.blocks, 0..) |block, bi| {
        const Collect = struct {
            alloc: Allocator,
            budget: *Budget,
            list: *std.ArrayListUnmanaged(AllEdge),
            out: *std.ArrayListUnmanaged(usize),
            from: BlockId,

            fn add(c: @This(), call: ir.BlockCall) AnalysisError!void {
                try c.budget.spend(1);
                const index = c.list.items.len;
                try c.list.append(c.alloc, .{ .from = c.from, .call = call });
                try c.out.append(c.alloc, index);
            }
        };
        try block.term.forEachSuccessor(Collect{
            .alloc = alloc,
            .budget = &budget,
            .list = &edges,
            .out = &outgoing[bi],
            .from = @enumFromInt(bi),
        }, Collect.add);
    }

    var backs = try alloc.alloc(std.ArrayListUnmanaged(usize), n);
    @memset(backs, .empty);
    for (edges.items, 0..) |e, ei| {
        if (base.guards.dominates(e.call.block, e.from)) {
            try backs[@intFromEnum(e.call.block)].append(alloc, ei);
        }
    }

    var loops: std.ArrayListUnmanaged(Loop) = .empty;
    for (0..n) |hi| {
        const header: BlockId = @enumFromInt(hi);
        if (backs[hi].items.len == 0) continue;
        // A header with more than one back edge is not a loop shape lowering
        // produces; leave the whole function to the guards-only ranges.
        if (backs[hi].items.len != 1 or header == .entry) return null;
        const back_edge = edges.items[backs[hi].items[0]];
        if (back_edge.from == header) return null;

        // Bound the total number of bitmap entries across all loops.
        try budget.spend(n);
        try budget.spend(edges.items.len);
        const loop_id = f.blocks[hi].term_span.loop;
        const body = try alloc.alloc(bool, n);
        @memset(body, false);
        body[hi] = true;
        body[@intFromEnum(back_edge.from)] = true;
        if (loop_id != .none) {
            for (0..n) |bi| {
                if (try lexicallyIn(f, @enumFromInt(bi), loop_id, &budget)) body[bi] = true;
            }
        }
        // Also take every block that can reach the latch without passing the
        // header: the natural loop.
        var work: std.ArrayListUnmanaged(BlockId) = .empty;
        try work.append(alloc, back_edge.from);
        while (work.pop()) |b| {
            const preds = base.guards.preds[@intFromEnum(b)].items;
            try budget.spend(preds.len);
            for (preds) |p| {
                const pb: BlockId = @enumFromInt(p);
                if (pb == header or body[p]) continue;
                body[p] = true;
                try work.append(alloc, pb);
            }
        }

        // One preheader edge and one back edge; every loop body block is
        // dominated by its header; nothing enters the body elsewhere.
        var body_size: usize = 0;
        for (body, 0..) |inside, bi| {
            if (!inside) continue;
            if (!base.guards.dominates(header, @enumFromInt(bi))) return null;
            body_size += 1;
        }
        var entry: ?AllEdge = null;
        var exits: std.ArrayListUnmanaged(AllEdge) = .empty;
        for (edges.items) |e| {
            const from_in = body[@intFromEnum(e.from)];
            const to_in = body[@intFromEnum(e.call.block)];
            if (from_in and !to_in) {
                try exits.append(alloc, e);
            } else if (!from_in and to_in) {
                if (entry != null or e.call.block != header) return null;
                entry = e;
            }
        }
        const preheader = entry orelse return null;

        const term = f.blocks[hi].term;
        const branch = switch (term) {
            .branch => |b| b,
            else => return null,
        };
        var body_entry: ?BlockId = null;
        for ([_]ir.BlockCall{ branch.then, branch.@"else" }) |target| {
            if (body[@intFromEnum(target.block)]) {
                if (body_entry != null or target.block == header) return null;
                body_entry = target.block;
            }
        }
        const entry_block = body_entry orelse return null;

        const params = f.blocks[hi].params;
        try budget.spend(params.len);
        if (preheader.call.args.len != params.len) return null;
        const deltas = try alloc.alloc(Delta, params.len);
        @memset(deltas, .{});
        const start = try alloc.alloc(IntRange, params.len);
        @memset(start, .unknown());

        try loops.append(alloc, .{
            .header = header,
            .latch = back_edge.from,
            .body = body,
            .body_size = body_size,
            .body_entry = entry_block,
            .params = params,
            .deltas = deltas,
            .indices = &.{},
            .start = start,
            .entry = preheader,
            .exit_edges = exits.items,
        });
    }

    if (loops.items.len == 0) return null;

    // Nesting: a loop's parent is the smallest other loop whose body holds
    // its header.
    for (loops.items, 0..) |*loop, i| {
        try budget.spend(loops.items.len);
        var best: ?usize = null;
        for (loops.items, 0..) |*other, j| {
            if (i == j or !other.body[@intFromEnum(loop.header)]) continue;
            if (loop.body[@intFromEnum(other.header)]) return null;
            if (best == null or other.body_size < loops.items[best.?].body_size) best = j;
        }
        if (best) |p| {
            loop.parent = @intCast(p);
            try loops.items[p].children.append(alloc, @intCast(i));
        }
    }

    try budget.spend(f.values.len);
    const self = try alloc.create(Counters);
    self.* = .{
        .alloc = alloc,
        .loops = loops.items,
        .by_value = try alloc.alloc(std.ArrayListUnmanaged(Fact), f.values.len),
    };
    @memset(self.by_value, .empty);

    var rank = try alloc.alloc(u32, n);
    @memset(rank, 0);
    for (base.guards.order, 0..) |b, i| rank[@intFromEnum(b)] = @intCast(i);

    var ctx = Ctx{
        .alloc = alloc,
        .f = f,
        .base = base,
        .counters = self,
        .edges = edges.items,
        .outgoing = outgoing,
        .rank = rank,
        .budget = &budget,
    };

    // Innermost loop out: deltas, indices and total iteration bounds.
    var done = try alloc.alloc(bool, self.loops.len);
    @memset(done, false);
    var remaining = self.loops.len;
    while (remaining > 0) {
        try budget.spend(self.loops.len);
        var progressed = false;
        for (0..self.loops.len) |i| {
            if (done[i]) continue;
            var children_done = true;
            for (self.loops[i].children.items) |c| {
                if (!done[c]) {
                    children_done = false;
                    break;
                }
            }
            if (!children_done) continue;
            try ctx.analyzeLoop(@intCast(i));
            done[i] = true;
            remaining -= 1;
            progressed = true;
        }
        if (!progressed) return null;
    }

    // Outermost loop in: entry values (under the outer loops' counter facts),
    // then the loop's facts.
    var outer_done = try alloc.alloc(bool, self.loops.len);
    @memset(outer_done, false);
    remaining = self.loops.len;
    while (remaining > 0) {
        try budget.spend(self.loops.len);
        var progressed = false;
        for (0..self.loops.len) |i| {
            if (outer_done[i]) continue;
            const parent = self.loops[i].parent;
            if (parent) |p| {
                if (!outer_done[p]) continue;
            }
            ctx.measureStart(@intCast(i), self);
            try ctx.addFacts(@intCast(i));
            try ctx.planVersion(&self.loops[i]);
            outer_done[i] = true;
            remaining -= 1;
            progressed = true;
        }
        if (!progressed) return null;
    }

    return self;
}

fn lexicallyIn(f: *const ir.Function, block: BlockId, loop_id: ir.LoopId, budget: *Budget) AnalysisError!bool {
    var at = f.blocks[@intFromEnum(block)].term_span.loop;
    while (at != .none) {
        try budget.spend(1);
        if (at == loop_id) return true;
        const info = f.loop(at) orelse return false;
        at = info.parent;
    }
    return false;
}

const Ctx = struct {
    alloc: Allocator,
    f: *const ir.Function,
    base: ranges.Facts,
    counters: *Counters,
    edges: []const AllEdge,
    outgoing: []const std.ArrayListUnmanaged(usize),
    rank: []const u32,
    budget: *Budget,

    pending: []?[]Sym = &.{},
    reached: []bool = &.{},
    processed: []bool = &.{},
    back_syms: ?[]Sym = null,

    fn analyzeLoop(self: *Ctx, li: u32) AnalysisError!void {
        const n = self.f.blocks.len;
        try self.budget.spend(n);
        self.pending = try self.alloc.alloc(?[]Sym, n);
        @memset(self.pending, null);
        self.reached = try self.alloc.alloc(bool, n);
        @memset(self.reached, false);
        self.processed = try self.alloc.alloc(bool, n);
        @memset(self.processed, false);
        self.back_syms = null;

        const loop = &self.counters.loops[li];
        loop.sym.clearRetainingCapacity();

        const header = loop.header;
        for (loop.params, 0..) |p, i| {
            if (isInt(self.f, p)) try loop.sym.put(self.alloc, p, .{ .rel = .{ .param = @intCast(i), .lo = 0, .hi = 0 } });
        }
        // Header instructions run each iteration before the branch.
        const hb = self.f.blocks[@intFromEnum(header)];
        for (hb.insts) |inst| {
            try self.budget.spend(1);
            try self.processInst(li, header, inst);
        }
        for (self.outgoing[@intFromEnum(header)].items) |ei| {
            try self.budget.spend(1);
            const e = self.edges[ei];
            try self.processEdge(li, header, e.call);
        }

        const order = self.base.guards.order;
        for (order) |block_id| {
            const b = @intFromEnum(block_id);
            const loop_now = &self.counters.loops[li];
            if (block_id == loop_now.header or !loop_now.body[b]) continue;
            try self.budget.spend(loop_now.children.items.len);
            if (inChildBody(self.counters, loop_now, block_id)) continue;
            if (!self.reached[b]) continue;
            if (self.processed[b]) return error.SkipCounters;
            self.processed[b] = true;
            const block = self.f.blocks[b];
            if (block.params.len > 0) {
                const ps = self.pending[b] orelse return error.SkipCounters;
                for (block.params, 0..) |p, pi| {
                    if (isInt(self.f, p)) try loop_now.sym.put(self.alloc, p, ps[pi]);
                }
            }
            for (block.insts) |inst| {
                try self.budget.spend(1);
                try self.processInst(li, block_id, inst);
            }
            for (self.outgoing[b].items) |ei| {
                try self.budget.spend(1);
                const e = self.edges[ei];
                try self.processEdge(li, block_id, e.call);
            }
        }

        const lp = &self.counters.loops[li];
        if (self.back_syms) |bs| {
            for (lp.params, 0..) |p, i| {
                if (!isInt(self.f, p) or i >= bs.len) continue;
                switch (bs[i]) {
                    .rel => |r| if (r.param == i) {
                        lp.deltas[i] = .{ .known = true, .lo = r.lo, .hi = r.hi };
                    },
                    else => {},
                }
            }
        }

        var indices: std.ArrayListUnmanaged(Index) = .empty;
        for (lp.params, 0..) |p, i| {
            if (!isInt(self.f, p) or !lp.deltas[i].known) continue;
            const d = lp.deltas[i];
            if (d.lo > 0) {
                try indices.append(self.alloc, .{ .param = @intCast(i), .increasing = true, .step = d.lo });
            } else if (d.hi < 0) {
                const neg = std.math.sub(i128, 0, d.hi) catch return error.SkipCounters;
                try indices.append(self.alloc, .{ .param = @intCast(i), .increasing = false, .step = neg });
            }
        }
        lp.indices = indices.items;
        lp.drain = try self.decreasingString(lp);
        // First pass: only the independent guard facts are available.
        self.measureStart(li, null);
    }

    fn processInst(self: *Ctx, li: u32, block: BlockId, inst: ir.Inst) AnalysisError!void {
        const result = inst.result orelse return;
        if (!isInt(self.f, result)) return;
        const sym = try self.transfer(li, block, inst.op, result);
        try self.counters.loops[li].sym.put(self.alloc, result, sym);
    }

    fn transfer(self: *Ctx, li: u32, block: BlockId, op: ir.Op, result: ValueId) AnalysisError!Sym {
        switch (op) {
            .constant => |c| switch (c) {
                .int => |v| return .{ .abs = .{ .lo = v, .hi = v } },
                else => return self.fallback(block, result),
            },
            .arith => |a| {
                // A modular step can reverse direction at the signed boundary.
                // Prove it exact independently of the counters it would justify.
                const exact = switch (a.op) {
                    .WrapAdd, .WrapSub, .WrapMul => int_range.exactWrappingOp(
                        a.op,
                        .Int,
                        self.base.guardsAt(block, a.lhs),
                        self.base.guardsAt(block, a.rhs),
                    ) orelse return self.fallback(block, result),
                    .Add, .Sub, .Mul => a.op,
                    else => return self.fallback(block, result),
                };
                const l = try self.resolve(li, a.lhs);
                const r = try self.resolve(li, a.rhs);
                return (switch (exact) {
                    .Add => addSym(l, r),
                    .Sub => subSym(l, r),
                    .Mul => mulSym(l, r),
                    else => unreachable,
                }) orelse self.fallback(block, result);
            },
            else => return self.fallback(block, result),
        }
    }

    fn fallback(self: *Ctx, block: BlockId, v: ValueId) Sym {
        return absSym(self.base.guardsAt(block, v));
    }

    fn resolve(self: *Ctx, li: u32, v: ValueId) AnalysisError!Sym {
        try self.budget.spend(1);
        const loop = &self.counters.loops[li];
        if (loop.sym.get(v)) |s| return s;

        const db = defBlock(self.f, v) orelse return if (isInt(self.f, v)) self.fallback(loop.header, v) else .unknown;
        try self.budget.spend(loop.children.items.len);
        for (loop.children.items) |ci| {
            const child = &self.counters.loops[ci];
            if (!child.body[@intFromEnum(db)]) continue;
            if (child.sym.get(v)) |cs| {
                if (child.entry_syms.len == 0) return .unknown;
                const tr = self.translateChild(ci, cs);
                try loop.sym.put(self.alloc, v, tr);
                return tr;
            }
            return .unknown;
        }
        if (isInt(self.f, v)) return self.fallback(loop.header, v);
        return .unknown;
    }

    fn translateChild(self: *Ctx, ci: u32, sym: Sym) Sym {
        const child = &self.counters.loops[ci];
        switch (sym) {
            .rel => |r| {
                if (r.param >= child.entry_syms.len) return .unknown;
                const start = child.entry_syms[r.param];
                const tc = totalChange(child, r.param) orelse return .unknown;
                const dlo = std.math.add(i128, tc.lo, r.lo) catch return .unknown;
                const dhi = std.math.add(i128, tc.hi, r.hi) catch return .unknown;
                return addInterval(start, dlo, dhi);
            },
            .abs => return sym,
            .unknown => return .unknown,
        }
    }

    fn processEdge(self: *Ctx, li: u32, from: BlockId, call: ir.BlockCall) AnalysisError!void {
        try self.budget.spend(call.args.len);
        // Resolve arguments in this loop's context.
        const args = try self.alloc.alloc(Sym, call.args.len);
        for (call.args, 0..) |arg, i| args[i] = try self.resolve(li, arg);
        try self.routeSyms(li, from, call.block, args);
    }

    fn routeSyms(self: *Ctx, li: u32, from: BlockId, target: BlockId, syms: []const Sym) AnalysisError!void {
        try self.budget.spend(1);
        const loop = &self.counters.loops[li];
        if (target == loop.header) {
            if (self.back_syms != null) return error.SkipCounters;
            self.back_syms = try self.alloc.dupe(Sym, syms);
            return;
        }
        if (self.rank[@intFromEnum(target)] <= self.rank[@intFromEnum(from)]) return error.SkipCounters;
        try self.budget.spend(loop.children.items.len);
        for (loop.children.items) |ci| {
            const child = &self.counters.loops[ci];
            if (!child.body[@intFromEnum(target)]) continue;
            if (target != child.header) return error.SkipCounters;
            try self.collapseChild(li, ci, syms);
            return;
        }
        if (!loop.body[@intFromEnum(target)]) return;
        try self.addIncoming(target, syms);
    }

    fn collapseChild(self: *Ctx, parent_li: u32, ci: u32, entry: []const Sym) AnalysisError!void {
        try self.budget.spend(1);
        const child = &self.counters.loops[ci];
        if (child.entry_syms.len != 0) return error.SkipCounters;
        child.entry_syms = try self.alloc.dupe(Sym, entry);
        for (child.exit_edges) |e| {
            try self.budget.spend(e.call.args.len);
            const syms = try self.alloc.alloc(Sym, e.call.args.len);
            for (e.call.args, 0..) |arg, j| {
                if (child.sym.get(arg)) |cs| {
                    syms[j] = self.translateChild(ci, cs);
                } else {
                    syms[j] = try self.resolve(parent_li, arg);
                }
            }
            try self.routeSyms(parent_li, e.from, e.call.block, syms);
        }
    }

    fn addIncoming(self: *Ctx, target: BlockId, syms: []const Sym) AnalysisError!void {
        const ti = @intFromEnum(target);
        const params = self.f.blocks[ti].params;
        if (syms.len != params.len) return error.SkipCounters;
        self.reached[ti] = true;
        if (syms.len == 0) return;
        if (self.pending[ti]) |old| {
            for (old, syms) |*slot, s| slot.* = mergeSym(slot.*, s);
        } else {
            self.pending[ti] = try self.alloc.dupe(Sym, syms);
        }
    }

    /// Prove a bound from a local buffer, whose address can be spelled by
    /// several slot_addr instructions. The header must read it afresh. The
    /// sole write must shorten that same iteration's view on every back edge.
    fn decreasingString(self: *Ctx, loop: *const Loop) AnalysisError!?Drain {
        if (loop.children.items.len != 0 or loop.exit_edges.len != 1 or
            loop.exit_edges[0].from != loop.header) return null;
        const f = self.f;
        const h = f.blocks[@intFromEnum(loop.header)];
        const branch = h.term.branch;
        if (branch.then.block != loop.body_entry) return null;
        const cmp = definedIn(f, branch.cond, loop.header) orelse return null;
        if (cmp != .cmp) return null;
        const c = cmp.cmp;
        const len = if ((c.op == .Gt or c.op == .Ne) and intConstant(f, c.rhs) == 0)
            c.lhs
        else if ((c.op == .Lt or c.op == .Ne) and intConstant(f, c.lhs) == 0)
            c.rhs
        else if (c.op == .Ge and intConstant(f, c.rhs) == 1)
            c.lhs
        else
            return null;
        const read = definedIn(f, len, loop.header) orelse return null;
        if (read != .str_len) return null;
        const view = definedIn(f, read.str_len.operand, loop.header) orelse return null;
        if (view != .str_view) return null;
        const slot = localSlot(f, view.str_view.buffer) orelse return null;

        try self.budget.spend(loop.body.len);
        var blocks: std.ArrayListUnmanaged(BlockId) = .empty;
        var shortened = false;
        for (loop.body, 0..) |inside, bi| {
            if (!inside) continue;
            const id: BlockId = @enumFromInt(bi);
            const block = f.blocks[bi];
            if (block.term != .jump and block.term != .branch) return null;
            try blocks.append(self.alloc, id);
            try self.budget.spend(block.insts.len);
            for (block.insts) |inst| {
                // Only a pure header can be re-tested after the fast loop.
                // Exclude calls, indirect writes and appends, including loans
                // that could replace the string or restore a previous view.
                switch (inst.op) {
                    .debug_value, .constant, .slot_addr, .str_view, .str_len, .cmp => {},
                    .arith, .str_substring, .str_char, .cond_not, .cond_binary, .convert, .neg, .floor => {
                        if (id == loop.header) return null;
                    },
                    .str_set => |set| {
                        if (id == loop.header or shortened or localSlot(f, set.buffer) != slot) return null;
                        if (!self.base.guards.dominates(id, loop.latch)) return null;
                        if (!shortens(f, loop, slot, set.value)) return null;
                        shortened = true;
                    },
                    else => return null,
                }
            }
        }
        if (!shortened) return null;

        // Even with an unknown initializer there are at most maxInt(i64)
        // bytes. A literal immediately stored before entry is tighter.
        var limit: i128 = max_i64;
        const setup = f.blocks[@intFromEnum(loop.entry.from)].insts;
        var i = setup.len;
        while (i > 0) {
            try self.budget.spend(1);
            i -= 1;
            switch (setup[i].op) {
                .debug_value, .constant, .slot_addr, .str_view, .str_len, .cmp, .arith => continue,
                .str_set => |set| {
                    if (localSlot(f, set.buffer) != slot) break;
                    const value = definition(f, set.value) orelse break;
                    if (value == .constant and value.constant == .string) limit = value.constant.string.len;
                },
                else => {},
            }
            break;
        }
        return .{ .slot = slot, .limit = limit, .blocks = blocks.items };
    }

    /// With at most L trips and a net change in [0,1], p+1 in the body
    /// is at most start+L. The symmetric proof holds for [-1,0] and p-1.
    /// Guard only these exact operations, never an intermediate overshoot.
    fn planVersion(self: *Ctx, loop: *const Loop) AnalysisError!void {
        const drain = loop.drain orelse return;
        if (self.f.blocks[@intFromEnum(loop.entry.from)].term != .jump) return;
        // Keep code growth bounded even for a function with many counters.
        if (drain.blocks.len > 16 or self.counters.versions.items.len >= 8) return;
        var remaining: usize = 128;
        var facts = self.base;
        facts.counters = self.counters;
        var checks: std.ArrayListUnmanaged(versioning.Check) = .empty;
        for (drain.blocks) |id| {
            const block = self.f.blocks[@intFromEnum(id)];
            if (block.insts.len > remaining) return;
            remaining -= block.insts.len;
            try self.budget.spend(block.insts.len);
            for (block.insts) |inst| {
                if (inst.op != .arith) continue;
                const a = inst.op.arith;
                if (a.op != .Add and a.op != .Sub) continue;
                if (intConstant(self.f, a.rhs) != 1) continue;
                const def = self.f.values[@intFromEnum(a.lhs)].def;
                if (def != .param or def.param.block != loop.header) continue;
                const pi = def.param.index;
                const d = loop.deltas[pi];
                if (!d.known) continue;
                const up = a.op == .Add;
                if (up and (d.lo < 0 or d.hi > 1)) continue;
                if (!up and (d.lo < -1 or d.hi > 0)) continue;
                if (int_range.arithCannotOverflow(a.op, .Int, facts.at(id, a.lhs), .exact(1))) continue;
                if (checks.items.len == 4) return;
                try checks.append(self.alloc, .{
                    .start = loop.entry.call.args[pi],
                    .up = up,
                    .result = inst.result.?,
                });
            }
        }
        if (checks.items.len == 0) return;
        try self.counters.versions.append(self.alloc, .{
            .preheader = loop.entry.from,
            .slot = drain.slot,
            .blocks = drain.blocks,
            .checks = checks.items,
        });
    }

    fn computeNmax(self: *Ctx, li: u32, facts: ranges.Facts) ?i128 {
        const loop = &self.counters.loops[li];
        var best: ?i128 = if (loop.drain) |d| d.limit else null;
        for (loop.indices) |idx| {
            const k = computeK(loop, idx, facts, loop.body_entry) orelse continue;
            const total = std.math.add(i128, k, 1) catch return null;
            if (best == null or total < best.?) best = total;
        }
        return best;
    }

    fn measureStart(self: *Ctx, li: u32, counters: ?*const Counters) void {
        const loop = &self.counters.loops[li];
        var facts = self.base;
        facts.counters = counters;
        for (loop.params, loop.entry.call.args, loop.start) |p, arg, *start| {
            if (isInt(self.f, p)) start.* = facts.at(loop.entry.from, arg);
        }
        loop.nmax = self.computeNmax(li, self.base);
    }

    fn addFacts(self: *Ctx, li: u32) AnalysisError!void {
        const loop = &self.counters.loops[li];
        var it = loop.sym.iterator();
        while (it.next()) |entry| {
            try self.budget.spend(1);
            switch (entry.value_ptr.*) {
                .rel => |r| {
                    if (r.param >= loop.deltas.len or !loop.deltas[r.param].known) continue;
                    const v = entry.key_ptr.*;
                    if (!isInt(self.f, v)) continue;
                    const from = defBlock(self.f, v) orelse loop.header;
                    try self.counters.by_value[@intFromEnum(v)].append(self.alloc, .{
                        .loop = li,
                        .param = r.param,
                        .lo = r.lo,
                        .hi = r.hi,
                        .from = from,
                    });
                },
                else => {},
            }
        }
    }
};

fn definition(f: *const ir.Function, v: ValueId) ?ir.Op {
    const def = f.values[@intFromEnum(v)].def;
    if (def != .inst) return null;
    return f.blocks[@intFromEnum(def.inst.block)].insts[def.inst.index].op;
}

fn definedIn(f: *const ir.Function, v: ValueId, block: BlockId) ?ir.Op {
    return if (defBlock(f, v) == block) definition(f, v) else null;
}

fn intConstant(f: *const ir.Function, v: ValueId) ?i64 {
    const op = definition(f, v) orelse return null;
    return if (op == .constant and op.constant == .int) op.constant.int else null;
}

fn localSlot(f: *const ir.Function, buffer: ValueId) ?ir.SlotId {
    const op = definition(f, buffer) orelse return null;
    return if (op == .slot_addr) op.slot_addr else null;
}

/// A fresh read of this slot. All such reads feeding the sole write see
/// the same string, even if lowering emitted separate str_view instructions.
fn currentView(f: *const ir.Function, loop: *const Loop, slot: ir.SlotId, v: ValueId) bool {
    const block = defBlock(f, v) orelse return false;
    if (!loop.body[@intFromEnum(block)]) return false;
    const op = definition(f, v) orelse return false;
    return op == .str_view and localSlot(f, op.str_view.buffer) == slot;
}

/// The prefix write made by @pop, or a slice dropping leading bytes.
/// A stale view from outside the loop cannot establish progress.
fn shortens(f: *const ir.Function, loop: *const Loop, slot: ir.SlotId, value: ValueId) bool {
    const op = definition(f, value) orelse return false;
    if (op != .str_substring) return false;
    const slice = op.str_substring;
    if (!currentView(f, loop, slot, slice.string)) return false;
    // A slice lies in its string. With a positive start it always discards
    // at least one byte, regardless of the requested length.
    if ((intConstant(f, slice.start) orelse 0) > 0) return true;
    const size = definition(f, slice.length) orelse return false;
    if (size != .arith or size.arith.op != .Sub or (intConstant(f, size.arith.rhs) orelse 0) <= 0) return false;
    const len = definition(f, size.arith.lhs) orelse return false;
    return len == .str_len and currentView(f, loop, slot, len.str_len.operand);
}

fn inChildBody(counters: *const Counters, loop: *const Loop, block: BlockId) bool {
    const b = @intFromEnum(block);
    for (loop.children.items) |ci| {
        if (counters.loops[ci].body[b]) return true;
    }
    return false;
}

fn defBlock(f: *const ir.Function, v: ValueId) ?BlockId {
    return switch (f.values[@intFromEnum(v)].def) {
        .param => |p| p.block,
        .inst => |d| d.block,
    };
}

fn isInt(f: *const ir.Function, v: ValueId) bool {
    return switch (f.typeOf(v)) {
        .doxa => |t| t == .Int,
        else => false,
    };
}

fn absSym(r: IntRange) Sym {
    const b = intBounds(r);
    return .{ .abs = .{ .lo = b.lo, .hi = b.hi } };
}

fn intBounds(r: IntRange) struct { lo: i128, hi: i128 } {
    if (r.konst) |k| return .{ .lo = k, .hi = k };
    return .{
        .lo = if (r.lo_known) r.lo else min_i64,
        .hi = if (r.hi_known) r.hi else max_i64,
    };
}

fn addSym(a: Sym, b: Sym) ?Sym {
    return combineAdd(a, b, false);
}

fn subSym(a: Sym, b: Sym) ?Sym {
    return combineAdd(a, b, true);
}

fn combineAdd(a: Sym, b: Sym, subtract: bool) ?Sym {
    if (subtract) return switch (a) {
        .rel => |x| switch (b) {
            .abs => |y| blk: {
                const lo = std.math.sub(i128, x.lo, y.hi) catch break :blk null;
                const hi = std.math.sub(i128, x.hi, y.lo) catch break :blk null;
                break :blk .{ .rel = .{ .param = x.param, .lo = lo, .hi = hi } };
            },
            else => null,
        },
        .abs => |x| switch (b) {
            .abs => |y| blk: {
                const lo = std.math.sub(i128, x.lo, y.hi) catch break :blk null;
                const hi = std.math.sub(i128, x.hi, y.lo) catch break :blk null;
                break :blk .{ .abs = .{ .lo = lo, .hi = hi } };
            },
            else => null,
        },
        else => null,
    };
    return switch (a) {
        .rel => |x| switch (b) {
            .abs => |y| blk: {
                const lo = std.math.add(i128, x.lo, y.lo) catch break :blk null;
                const hi = std.math.add(i128, x.hi, y.hi) catch break :blk null;
                break :blk .{ .rel = .{ .param = x.param, .lo = lo, .hi = hi } };
            },
            else => null,
        },
        .abs => |x| switch (b) {
            .rel => |y| blk: {
                const lo = std.math.add(i128, x.lo, y.lo) catch break :blk null;
                const hi = std.math.add(i128, x.hi, y.hi) catch break :blk null;
                break :blk .{ .rel = .{ .param = y.param, .lo = lo, .hi = hi } };
            },
            .abs => |y| blk: {
                const lo = std.math.add(i128, x.lo, y.lo) catch break :blk null;
                const hi = std.math.add(i128, x.hi, y.hi) catch break :blk null;
                break :blk .{ .abs = .{ .lo = lo, .hi = hi } };
            },
            else => null,
        },
        else => null,
    };
}

fn mulSym(a: Sym, b: Sym) ?Sym {
    const x = switch (a) {
        .abs => |v| v,
        else => return null,
    };
    const y = switch (b) {
        .abs => |v| v,
        else => return null,
    };
    const p0 = std.math.mul(i128, x.lo, y.lo) catch return null;
    const p1 = std.math.mul(i128, x.lo, y.hi) catch return null;
    const p2 = std.math.mul(i128, x.hi, y.lo) catch return null;
    const p3 = std.math.mul(i128, x.hi, y.hi) catch return null;
    return .{ .abs = .{ .lo = @min(@min(p0, p1), @min(p2, p3)), .hi = @max(@max(p0, p1), @max(p2, p3)) } };
}

fn addInterval(sym: Sym, dlo: i128, dhi: i128) Sym {
    switch (sym) {
        .rel => |r| {
            const lo = std.math.add(i128, r.lo, dlo) catch return .unknown;
            const hi = std.math.add(i128, r.hi, dhi) catch return .unknown;
            return .{ .rel = .{ .param = r.param, .lo = lo, .hi = hi } };
        },
        .abs => |a| {
            const lo = std.math.add(i128, a.lo, dlo) catch return .unknown;
            const hi = std.math.add(i128, a.hi, dhi) catch return .unknown;
            return .{ .abs = .{ .lo = lo, .hi = hi } };
        },
        .unknown => return .unknown,
    }
}

fn mergeSym(a: Sym, b: Sym) Sym {
    if (a == .unknown or b == .unknown) return .unknown;
    switch (a) {
        .rel => |x| switch (b) {
            .rel => |y| if (x.param == y.param) return .{ .rel = .{ .param = x.param, .lo = @min(x.lo, y.lo), .hi = @max(x.hi, y.hi) } },
            else => return .unknown,
        },
        .abs => |x| switch (b) {
            .abs => |y| return .{ .abs = .{ .lo = @min(x.lo, y.lo), .hi = @max(x.hi, y.hi) } },
            else => return .unknown,
        },
        .unknown => return .unknown,
    }
    return .unknown;
}

fn totalChange(loop: *const Loop, param: u32) ?struct { lo: i128, hi: i128 } {
    if (param >= loop.deltas.len) return null;
    const d = loop.deltas[param];
    if (!d.known) return null;
    const nmax = loop.nmax orelse return null;
    const mlo: i128 = if (d.lo < 0) d.lo else 0;
    const mhi: i128 = if (d.hi > 0) d.hi else 0;
    const lo = std.math.mul(i128, nmax, mlo) catch return null;
    const hi = std.math.mul(i128, nmax, mhi) catch return null;
    return .{ .lo = lo, .hi = hi };
}

fn computeK(loop: *const Loop, idx: Index, facts: ranges.Facts, block: BlockId) ?i128 {
    if (idx.param >= loop.params.len) return null;
    const p = loop.params[idx.param];
    const rb = intBounds(facts.guardsAt(block, p));
    const rs = intBounds(loop.start[idx.param]);
    if (idx.step <= 0) return null;
    const num = if (idx.increasing)
        std.math.sub(i128, rb.hi, rs.lo) catch return null
    else
        std.math.sub(i128, rs.hi, rb.lo) catch return null;
    if (num <= 0) return 0;
    return @divFloor(num, idx.step);
}

fn counterRange(start: IntRange, delta: Delta, k: i128, off_lo: i128, off_hi: i128) ?IntRange {
    if (!delta.known or k < 0) return null;
    const s = intBounds(start);
    const mlo: i128 = if (delta.lo < 0) delta.lo else 0;
    const mhi: i128 = if (delta.hi > 0) delta.hi else 0;
    const dlo = std.math.mul(i128, k, mlo) catch return null;
    const dhi = std.math.mul(i128, k, mhi) catch return null;
    var lo = std.math.add(i128, s.lo, dlo) catch return null;
    var hi = std.math.add(i128, s.hi, dhi) catch return null;
    lo = std.math.add(i128, lo, off_lo) catch return null;
    hi = std.math.add(i128, hi, off_hi) catch return null;
    if (lo > max_i64 or hi < min_i64) return null;
    const clo = if (lo < min_i64) min_i64 else lo;
    const chi = if (hi > max_i64) max_i64 else hi;
    if (clo > chi) return null;
    return .{ .lo = @intCast(clo), .hi = @intCast(chi), .lo_known = true, .hi_known = true };
}
