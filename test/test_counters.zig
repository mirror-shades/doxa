//! Build loops in register HIR and check the emitter's range proofs against
//! an interpreter near the integer limits. Wrapped results must stay inside
//! their proved ranges. Checked overflows must retain their guards.

const std = @import("std");
const testing = std.testing;

const ir = @import("../src/codegen/hir/register/ir.zig");
const builder_mod = @import("../src/codegen/hir/register/builder.zig");
const ranges_mod = @import("../src/codegen/llvm/ranges.zig");
const int_range = @import("../src/codegen/llvm/int_range.zig");

const FunctionBuilder = builder_mod.FunctionBuilder;
const Var = builder_mod.Var;
const Type = ir.Type;
const IntRange = int_range.IntRange;

const int: Type = .of(.Int);
const here: ir.SrcSpan = .{ .module = 0, .line = 1, .column = 1 };

const no_program = ir.Program{
    .functions = &.{},
    .function_names = &.{},
    .zig_functions = &.{},
    .zig_function_names = &.{},
    .globals = &.{},
    .struct_fields = &.{},
    .group_members = &.{},
};

const Spec = struct {
    start_i: i64 = 0,
    start_n: i64,
    step_i: i64 = 1,
    step_op: ir.ArithOp = .Add,
    d_then: i64 = 0,
    d_else: i64 = 0,
    d_common: i64,
    common_op: ir.ArithOp = .Add,
    // When present, compute the common step as d_common *% factor.
    factor: ?i64 = null,
    cond_op: ir.CompareOp = .Lt,
    branch_op: ir.CompareOp = .Lt,
    limit: i64 = 1,
    cut: i64 = 0,
};

fn update(b: *FunctionBuilder, v: Var, op: ir.ArithOp, delta: i64, factor: ?i64) !void {
    if (delta == 0) return;
    var c = try b.define(.{ .constant = .{ .int = delta } }, int);
    if (factor) |k| {
        const rhs = try b.define(.{ .constant = .{ .int = k } }, int);
        c = try b.define(.{ .arith = .{ .op = .WrapMul, .lhs = c, .rhs = rhs } }, int);
    }
    const sum = try b.define(.{ .arith = .{ .op = op, .lhs = try b.useVar(v), .rhs = c } }, int);
    try b.defVar(v, sum);
}

fn buildLoop(a: std.mem.Allocator, spec: Spec) !ir.Function {
    var b = try FunctionBuilder.init(a, "loop", .Int, here);
    const limit = try b.addParam(int, .value);
    const cut = try b.addParam(int, .value);
    const i = try b.declareVar(int);
    const n = try b.declareVar(int);

    const header = try b.createBlock();
    const body = try b.createBlock();
    const then_block = try b.createBlock();
    const else_block = try b.createBlock();
    const join = try b.createBlock();
    const latch = try b.createBlock();
    const exit = try b.createBlock();

    try b.defVar(i, try b.define(.{ .constant = .{ .int = spec.start_i } }, int));
    try b.defVar(n, try b.define(.{ .constant = .{ .int = spec.start_n } }, int));
    try b.jump(.{ .block = header });

    b.switchTo(header);
    const outer_loop = try b.enterLoop(null);
    const cond = try b.define(.{ .cmp = .{ .op = spec.cond_op, .lhs = try b.useVar(i), .rhs = limit } }, .cond);
    try b.branch(cond, .{ .block = body }, .{ .block = exit });
    try b.seal(body);

    b.switchTo(body);
    const branch = try b.define(.{ .cmp = .{ .op = spec.branch_op, .lhs = try b.useVar(i), .rhs = cut } }, .cond);
    try b.branch(branch, .{ .block = then_block }, .{ .block = else_block });
    try b.seal(then_block);
    try b.seal(else_block);

    b.switchTo(then_block);
    try update(&b, n, .Add, spec.d_then, null);
    try b.jump(.{ .block = join });

    b.switchTo(else_block);
    try update(&b, n, .Add, spec.d_else, null);
    try b.jump(.{ .block = join });

    try b.seal(join);
    b.switchTo(join);
    try update(&b, n, spec.common_op, spec.d_common, spec.factor);
    try b.jump(.{ .block = latch });

    try b.seal(latch);
    b.switchTo(latch);
    try update(&b, i, spec.step_op, spec.step_i, null);
    try b.jump(.{ .block = header });

    try b.seal(header);
    b.leaveLoop(outer_loop);
    try b.seal(exit);
    b.switchTo(exit);
    try b.ret(try b.useVar(n));
    return b.finish();
}

fn isInt(f: *const ir.Function, v: ir.ValueId) bool {
    return switch (f.typeOf(v)) {
        .doxa => |t| t == .Int,
        else => false,
    };
}

fn defBlock(f: *const ir.Function, v: ir.ValueId) ir.BlockId {
    return switch (f.values[@intFromEnum(v)].def) {
        .param => |p| p.block,
        .inst => |d| d.block,
    };
}

fn checkValue(f: *const ir.Function, facts: ranges_mod.Facts, block: ir.BlockId, v: ir.ValueId, actual: i64) !void {
    if (!isInt(f, v)) return;
    const r = facts.at(block, v);
    if (r.konst) |k| {
        if (actual != k) {
            std.debug.print("range violation: value {d} at block {d} actual {d}, exact {d}\n", .{ @intFromEnum(v), @intFromEnum(block), actual, k });
            return error.RangeViolation;
        }
    }
    if (r.lo_known and actual < r.lo) {
        std.debug.print("range violation: value {d} at block {d} actual {d}, range [{d}, {d}]\n", .{ @intFromEnum(v), @intFromEnum(block), actual, r.lo, if (r.hi_known) r.hi else std.math.maxInt(i64) });
        return error.RangeViolation;
    }
    if (r.hi_known and actual > r.hi) {
        std.debug.print("range violation: value {d} at block {d} actual {d}, range [{d}, {d}]\n", .{ @intFromEnum(v), @intFromEnum(block), actual, if (r.lo_known) r.lo else std.math.minInt(i64), r.hi });
        return error.RangeViolation;
    }
}

fn checkBlock(f: *const ir.Function, facts: ranges_mod.Facts, block: ir.BlockId, vals: []const ?i64) !void {
    for (f.values, 0..) |_, i| {
        const v: ir.ValueId = @enumFromInt(i);
        const actual = vals[i] orelse continue;
        if (!facts.guards.dominates(defBlock(f, v), block)) continue;
        try checkValue(f, facts, block, v, actual);
    }
}

const Outcome = enum { done, fault, truncated };

fn bindArgs(f: *const ir.Function, vals: []?i64, call: ir.BlockCall) !void {
    const target = &f.blocks[@intFromEnum(call.block)];
    if (call.args.len != target.params.len) return error.BadCall;
    for (call.args, target.params) |arg, param| {
        vals[@intFromEnum(param)] = vals[@intFromEnum(arg)];
    }
}

fn interpret(f: *const ir.Function, facts: ranges_mod.Facts, args: []const i64, alloc: std.mem.Allocator) !Outcome {
    const vals = try alloc.alloc(?i64, f.values.len);
    @memset(vals, null);
    for (f.params(), args) |p, a| vals[@intFromEnum(p)] = a;

    var block: ir.BlockId = .entry;
    var steps: usize = 0;
    while (steps < 600) : (steps += 1) {
        const blk = &f.blocks[@intFromEnum(block)];
        try checkBlock(f, facts, block, vals);
        for (blk.insts) |inst| {
            const result = inst.result orelse continue;
            switch (inst.op) {
                .constant => |c| switch (c) {
                    .int => |v| vals[@intFromEnum(result)] = v,
                    else => return error.UnsupportedOp,
                },
                .arith => |a| {
                    const lhs = vals[@intFromEnum(a.lhs)] orelse return error.Uninitialized;
                    const rhs = vals[@intFromEnum(a.rhs)] orelse return error.Uninitialized;
                    const wrapped: ?i64 = switch (a.op) {
                        .WrapAdd => lhs +% rhs,
                        .WrapSub => lhs -% rhs,
                        .WrapMul => lhs *% rhs,
                        else => null,
                    };
                    if (wrapped) |value| {
                        vals[@intFromEnum(result)] = value;
                        try checkValue(f, facts, block, result, value);
                        continue;
                    }
                    const lr = facts.at(block, a.lhs);
                    const rr = facts.at(block, a.rhs);
                    const wide: i128 = switch (a.op) {
                        .Add => @as(i128, lhs) + @as(i128, rhs),
                        .Sub => @as(i128, lhs) - @as(i128, rhs),
                        .Mul => @as(i128, lhs) * @as(i128, rhs),
                        else => return error.UnsupportedOp,
                    };
                    if (wide < std.math.minInt(i64) or wide > std.math.maxInt(i64)) {
                        if (int_range.arithCannotOverflow(a.op, .Int, lr, rr)) {
                            std.debug.print("proof unsound: {s} {d}, {d} overflowed inside [{d}, {d}] and [{d}, {d}]\n", .{
                                @tagName(a.op),                                   lhs,                                              rhs,
                                if (lr.lo_known) lr.lo else std.math.minInt(i64), if (lr.hi_known) lr.hi else std.math.maxInt(i64), if (rr.lo_known) rr.lo else std.math.minInt(i64),
                                if (rr.hi_known) rr.hi else std.math.maxInt(i64),
                            });
                            return error.UnsoundProof;
                        }
                        return .fault;
                    }
                    const value: i64 = @intCast(wide);
                    vals[@intFromEnum(result)] = value;
                    try checkValue(f, facts, block, result, value);
                },
                .cmp => |c| {
                    const lhs = vals[@intFromEnum(c.lhs)] orelse return error.Uninitialized;
                    const rhs = vals[@intFromEnum(c.rhs)] orelse return error.Uninitialized;
                    const yes = switch (c.op) {
                        .Eq => lhs == rhs,
                        .Ne => lhs != rhs,
                        .Lt => lhs < rhs,
                        .Le => lhs <= rhs,
                        .Gt => lhs > rhs,
                        .Ge => lhs >= rhs,
                    };
                    vals[@intFromEnum(result)] = if (yes) 1 else 0;
                },
                else => return error.UnsupportedOp,
            }
        }
        switch (blk.term) {
            .jump => |call| {
                try bindArgs(f, vals, call);
                block = call.block;
            },
            .branch => |br| {
                const cond = vals[@intFromEnum(br.cond)] orelse return error.Uninitialized;
                const target = if (cond != 0) br.then else br.@"else";
                try bindArgs(f, vals, target);
                block = target.block;
            },
            .@"return" => |v| {
                if (v) |value| {
                    const actual = vals[@intFromEnum(value)] orelse return error.Uninitialized;
                    try checkValue(f, facts, block, value, actual);
                }
                return .done;
            },
            else => return error.UnsupportedOp,
        }
    }
    return .truncated;
}

const Rng = struct {
    state: u64 = 0x9e3779b97f4a7c15,
    fn next(self: *Rng) u64 {
        self.state = self.state *% 6364136223846793005 +% 1442695040888963407;
        return self.state >> 17;
    }
    fn pick(self: *Rng, n: u64) u64 {
        return self.next() % n;
    }
    fn between(self: *Rng, lo: i64, hi: i64) i64 {
        const span: u64 = @intCast(hi - lo + 1);
        return lo + @as(i64, @intCast(self.pick(span)));
    }
};

fn clampI64(v: i128) i64 {
    if (v < std.math.minInt(i64)) return std.math.minInt(i64);
    if (v > std.math.maxInt(i64)) return std.math.maxInt(i64);
    return @intCast(v);
}

fn makeSpec(rng: *Rng) Spec {
    const max: i64 = std.math.maxInt(i64);
    const min: i64 = std.math.minInt(i64);
    const increasing = rng.pick(4) != 0;
    const mag: i64 = @intCast(1 + rng.pick(3));
    const step_i: i64 = if (increasing) mag else -mag;

    const start_i: i64 = if (increasing) switch (rng.pick(4)) {
        0 => rng.between(-20, 20),
        1 => max - @as(i64, @intCast(rng.pick(140))),
        2 => max - @as(i64, @intCast(rng.pick(5))),
        else => rng.between(-20, 20),
    } else switch (rng.pick(4)) {
        0 => rng.between(-20, 20),
        1 => min + @as(i64, @intCast(rng.pick(140))),
        2 => min + @as(i64, @intCast(rng.pick(5))),
        else => rng.between(-20, 20),
    };

    const start_n: i64 = switch (rng.pick(3)) {
        0 => start_i,
        1 => clampI64(@as(i128, start_i) + rng.between(-10, 10)),
        else => switch (rng.pick(3)) {
            0 => max - @as(i64, @intCast(rng.pick(160))),
            1 => min + @as(i64, @intCast(rng.pick(160))),
            else => rng.between(-20, 20),
        },
    };

    const cond_op: ir.CompareOp = if (increasing)
        (if (rng.pick(2) == 0) .Lt else .Le)
    else
        (if (rng.pick(2) == 0) .Gt else .Ge);
    const branch_op: ir.CompareOp = switch (rng.pick(6)) {
        0 => .Lt,
        1 => .Le,
        2 => .Gt,
        3 => .Ge,
        4 => .Eq,
        else => .Ne,
    };

    const limit: i64 = if (increasing) blk: {
        if (start_i > max - 300) break :blk max;
        break :blk clampI64(@as(i128, start_i) + 1 + rng.between(0, 15));
    } else blk: {
        if (start_i < min + 300) break :blk min;
        break :blk clampI64(@as(i128, start_i) - 1 - rng.between(0, 15));
    };
    const cut = clampI64(@as(i128, start_i) + rng.between(-5, 5));

    return .{
        .start_i = start_i,
        .start_n = start_n,
        .step_i = step_i,
        .d_then = rng.between(-2, 2),
        .d_else = rng.between(-2, 2),
        .d_common = rng.between(-2, 2),
        .cond_op = cond_op,
        .branch_op = branch_op,
        .limit = limit,
        .cut = cut,
    };
}

fn analyze(alloc: std.mem.Allocator, f: ir.Function) !ranges_mod.Facts {
    const module: ir.Module = .{
        .program = no_program,
        .functions = &.{f},
        .zig_takes_arena = &.{},
        .init = @enumFromInt(0),
        .reflected_structs = &.{},
        .force_struct_descriptors = false,
    };
    var ranges = ranges_mod.Ranges.init(alloc, &module);
    return ranges.function(@enumFromInt(0));
}

fn checkLoop(alloc: std.mem.Allocator, spec: Spec) !Outcome {
    const f = try buildLoop(alloc, spec);
    const facts = try analyze(alloc, f);
    try testing.expect(facts.counters != null);
    return interpret(&f, facts, &.{ spec.limit, spec.cut }, alloc);
}

fn nest(b: *FunctionBuilder, cond: ir.ValueId, depth: usize) !void {
    const header = try b.createBlock();
    const body = try b.createBlock();
    const exit = try b.createBlock();
    try b.jump(.{ .block = header });
    b.switchTo(header);
    const outer = try b.enterLoop(null);
    try b.branch(cond, .{ .block = body }, .{ .block = exit });
    try b.seal(body);
    b.switchTo(body);
    if (depth > 1) try nest(b, cond, depth - 1);
    try b.jump(.{ .block = header });
    try b.seal(header);
    b.leaveLoop(outer);
    try b.seal(exit);
    b.switchTo(exit);
}

test "ranges: loop discovery shares the counter work cap and preserves guards on exhaustion" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();
    // Few instructions, but many block/loop pairs or long lexical parent walks.
    const Case = struct { count: usize, depth: usize, analyzed: bool };
    for ([_]Case{
        .{ .count = 1, .depth = 3, .analyzed = true },
        .{ .count = 170, .depth = 1, .analyzed = false },
        .{ .count = 1, .depth = 90, .analyzed = false },
    }) |case| {
        var b = try FunctionBuilder.init(a, "loops", .Int, here);
        const x = try b.addParam(int, .value);
        const zero = try b.define(.{ .constant = .{ .int = 0 } }, int);
        const cond = try b.define(.{ .cmp = .{ .op = .Lt, .lhs = x, .rhs = zero } }, .cond);
        for (0..case.count) |_| try nest(&b, cond, case.depth);
        try b.ret(x);
        const f = try b.finish();
        const facts = try analyze(a, f);
        try testing.expectEqual(case.analyzed, facts.counters != null);
        const first_header = f.blocks[0].term.jump.block;
        const first_body = f.blocks[@intFromEnum(first_header)].term.branch.then.block;
        const bound = facts.at(first_body, f.params()[0]);
        try testing.expect(bound.hi_known and bound.hi == -1);
    }
}

test "ranges: wrapped counters, products and indices stay inside their proved ranges" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();
    const max = std.math.maxInt(i64);
    const min = std.math.minInt(i64);
    try testing.expectEqual(Outcome.done, try checkLoop(a, .{ .start_n = max - 1, .common_op = .WrapAdd, .d_common = 2 }));
    try testing.expectEqual(Outcome.done, try checkLoop(a, .{ .start_n = min + 1, .common_op = .WrapSub, .d_common = 2 }));
    try testing.expectEqual(Outcome.done, try checkLoop(a, .{ .start_n = 0, .d_common = 1 << 62, .factor = 2 }));
    // A modular step can cross the signed boundary and allow another iteration.
    try testing.expectEqual(Outcome.fault, try checkLoop(a, .{
        .start_i = 2,
        .step_op = .WrapAdd,
        .step_i = max,
        .cond_op = .Ne,
        .limit = 0,
        .start_n = max - 1,
        .d_common = 1,
    }));
    try testing.expectEqual(Outcome.fault, try checkLoop(a, .{
        .start_i = -2,
        .step_op = .WrapSub,
        .step_i = max,
        .cond_op = .Ne,
        .limit = 0,
        .start_n = min + 1,
        .d_common = -1,
    }));
}

test "ranges: randomized small loops stay inside their proved ranges" {
    var rng = Rng{};
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const alloc = arena.allocator();

    var faulted: usize = 0;
    for (0..120) |case_index| {
        const spec = makeSpec(&rng);
        const outcome = checkLoop(alloc, spec) catch |err| {
            std.debug.print("case {d}: {any} spec={any}\n", .{ case_index, err, spec });
            return err;
        };
        if (outcome == .fault) faulted += 1;
    }
    try testing.expect(faulted > 0);
}
