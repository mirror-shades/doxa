//! Materialize guarded loops in an emitter-local copy of register HIR.
//! The original loop is the checked fallback. A fast copy runs only when
//! every selected counter has room for one step per remaining string byte.
//! Its sole exit re-tests the original, pure header with the final parameters
//! and the now empty buffer. This keeps the original SSA definitions dominant
//! at every use outside the loop, including uses without an explicit exit phi.
//! Cloned instructions keep their original spans and range proofs.

const std = @import("std");
const ir = @import("../hir/register/ir.zig");
const Allocator = std.mem.Allocator;
const BlockId = ir.BlockId;
const ValueId = ir.ValueId;

pub const Check = struct {
    start: ValueId,
    up: bool,
    result: ValueId,
};

pub const Plan = struct {
    preheader: BlockId,
    slot: ir.SlotId,
    blocks: []const BlockId,
    checks: []const Check,
};

pub const Expanded = struct {
    function: ir.Function,
    // By ID, for range queries. Synthetic guard values have no original.
    blocks: []const BlockId,
    values: []const ?ValueId,
};

pub fn expand(alloc: Allocator, f: *const ir.Function, plans: []const Plan) Allocator.Error!Expanded {
    var b = Builder{ .alloc = alloc, .f = f };
    try b.blocks.appendSlice(alloc, f.blocks);
    try b.values.appendSlice(alloc, f.values);
    for (0..f.blocks.len) |i| try b.block_origins.append(alloc, @enumFromInt(i));
    for (0..f.values.len) |i| try b.value_origins.append(alloc, @enumFromInt(i));
    for (plans) |plan| try b.version(plan);
    var function = f.*;
    function.blocks = b.blocks.items;
    function.values = b.values.items;
    return .{ .function = function, .blocks = b.block_origins.items, .values = b.value_origins.items };
}

const Builder = struct {
    alloc: Allocator,
    f: *const ir.Function,
    blocks: std.ArrayListUnmanaged(ir.Block) = .empty,
    values: std.ArrayListUnmanaged(ir.ValueInfo) = .empty,
    block_origins: std.ArrayListUnmanaged(BlockId) = .empty,
    value_origins: std.ArrayListUnmanaged(?ValueId) = .empty,
    copies: std.AutoHashMapUnmanaged(BlockId, BlockId) = .empty,
    names: std.AutoHashMapUnmanaged(ValueId, ValueId) = .empty,

    fn version(self: *Builder, plan: Plan) Allocator.Error!void {
        self.copies.clearRetainingCapacity();
        self.names.clearRetainingCapacity();
        const pre = @intFromEnum(plan.preheader);
        const entry = self.f.blocks[pre].term.jump;
        const header = entry.block;

        // Reserve every name before mapping operands, including back edges.
        for (plan.blocks) |id| {
            const copy: BlockId = @enumFromInt(self.blocks.items.len);
            try self.copies.put(self.alloc, id, copy);
            try self.block_origins.append(self.alloc, id);
            const block = self.f.blocks[@intFromEnum(id)];
            try self.blocks.append(self.alloc, block);
            for (block.params) |v| try self.reserve(v, copy);
            for (block.insts) |inst| if (inst.result) |v| try self.reserve(v, copy);
        }
        for (plan.blocks) |id| {
            const block = &self.blocks.items[@intFromEnum(self.copies.get(id).?)];
            block.params = try self.args(block.params);
            const insts = try self.alloc.dupe(ir.Inst, block.insts);
            block.insts = insts;
            for (insts) |*inst| {
                inst.op = try ir.mapOperands(self.alloc, inst.op, self, remap);
                const result = inst.result orelse continue;
                for (plan.checks) |check| {
                    if (check.result != result) continue;
                    // On this path the mathematical result fits in i64.
                    inst.op.arith.op = if (check.up) .WrapAdd else .WrapSub;
                }
                inst.result = self.names.get(result).?;
            }
            switch (block.term) {
                .jump => |*j| j.* = try self.call(j.*),
                .branch => |*br| {
                    br.cond = self.names.get(br.cond) orelse br.cond;
                    br.then = try self.call(br.then);
                    br.@"else" = if (id == header)
                        .{ .block = header, .args = block.params }
                    else
                        try self.call(br.@"else");
                },
                else => unreachable, // the analysis requires jumps and branches
            }
        }

        // Insert the guard on the entry edge, never on a back edge.
        var span = self.blocks.items[pre].term_span;
        span.is_stmt = false;
        span.artificial = true;
        var guard = Guard{ .builder = self, .span = span };
        const addr = try guard.emit(.{ .slot_addr = plan.slot }, .{ .ref = .String });
        const view = try guard.emit(.{ .str_view = .{ .buffer = addr } }, .of(.String));
        const len = try guard.emit(.{ .str_len = .{ .operand = view } }, .of(.Int));
        var safe: ?ValueId = null;
        for (plan.checks) |check| {
            // Length is nonnegative. Both max - length and min + length
            // always fit, even when the incoming counter is at a limit.
            const limit = try guard.emit(.{ .constant = .{ .int = if (check.up) std.math.maxInt(i64) else std.math.minInt(i64) } }, .of(.Int));
            const bound = try guard.emit(.{ .arith = .{ .op = if (check.up) .WrapSub else .WrapAdd, .lhs = limit, .rhs = len } }, .of(.Int));
            const ok = try guard.emit(.{ .cmp = .{ .op = if (check.up) .Le else .Ge, .lhs = check.start, .rhs = bound } }, .cond);
            safe = if (safe) |prev| try guard.emit(.{ .cond_binary = .{ .op = .@"and", .lhs = prev, .rhs = ok } }, .cond) else ok;
        }
        self.blocks.items[pre].term = .{ .jump = .{ .block = @enumFromInt(self.blocks.items.len), .args = &.{} } };
        try self.block_origins.append(self.alloc, plan.preheader);
        try self.blocks.append(self.alloc, .{
            .params = &.{},
            .insts = guard.insts.items,
            .term_span = span,
            .term = .{ .branch = .{
                .cond = safe.?,
                .then = .{ .block = self.copies.get(header).?, .args = entry.args },
                .@"else" = entry,
            } },
        });
    }

    fn reserve(self: *Builder, v: ValueId, block: BlockId) Allocator.Error!void {
        var info = self.f.values[@intFromEnum(v)];
        switch (info.def) {
            .param => |*p| p.block = block,
            .inst => |*d| d.block = block,
        }
        try self.names.put(self.alloc, v, @enumFromInt(self.values.items.len));
        try self.values.append(self.alloc, info);
        try self.value_origins.append(self.alloc, v);
    }

    fn remap(self: *const Builder, v: ValueId) error{}!ValueId {
        return self.names.get(v) orelse v;
    }

    fn args(self: *Builder, original: []const ValueId) Allocator.Error![]const ValueId {
        const result = try self.alloc.alloc(ValueId, original.len);
        for (original, result) |v, *out| out.* = try self.remap(v);
        return result;
    }

    fn call(self: *Builder, original: ir.BlockCall) Allocator.Error!ir.BlockCall {
        return .{ .block = self.copies.get(original.block).?, .args = try self.args(original.args) };
    }
};

const Guard = struct {
    builder: *Builder,
    span: ir.SrcSpan,
    insts: std.ArrayListUnmanaged(ir.Inst) = .empty,

    fn emit(self: *Guard, op: ir.Op, ty: ir.Type) Allocator.Error!ValueId {
        const b = self.builder;
        const v: ValueId = @enumFromInt(b.values.items.len);
        try b.values.append(b.alloc, .{ .ty = ty, .def = .{ .inst = .{
            .block = @enumFromInt(b.blocks.items.len),
            .index = @intCast(self.insts.items.len),
        } } });
        try b.value_origins.append(b.alloc, null);
        try self.insts.append(b.alloc, .{ .op = op, .result = v, .span = self.span });
        return v;
    }
};
