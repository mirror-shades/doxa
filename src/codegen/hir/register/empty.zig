//! Empty arrays that nothing changes. `[]` passed to a function that only
//! reads its parameter needs no array of its own: every such literal of one
//! element type is the same constant header (`array.empty`), so making one
//! costs nothing and the arena it was made in may turn out unused. The arena
//! pass (`arenas.zig`) runs this before it drops arenas for the last time.
//!
//! The constant cannot be written to, and no arena owns it. An empty literal
//! therefore keeps an array of its own when something may change it or hold on
//! to it: a push, a store, a `^` loan, a container, a box, a return, or a call
//! whose parameter the callee does one of these with (`Signature.reads`).
//!
//! `check` proves the result again from the finished HIR.

const std = @import("std");
const ir = @import("ir.zig");
const verify = @import("verify.zig");
const Edit = @import("arenas.zig").Edit;

const Alloc = std.mem.Allocator;
const ValueId = ir.ValueId;
const Values = std.ArrayListUnmanaged(ValueId);

fn isDynamicArray(f: *const ir.Function, v: ValueId) bool {
    const t = f.typeOf(v);
    return t == .doxa and t.doxa == .Array and t.doxa.Array.size == null;
}

/// Whether `inst` makes a dynamic array of no elements.
fn makesEmpty(f: *const ir.Function, inst: ir.Inst) bool {
    if (inst.op != .array_new or !isDynamicArray(f, inst.result.?)) return false;
    const def = f.values[@intFromEnum(inst.op.array_new.length.?)].def;
    if (def != .inst) return false;
    const length = f.blocks[@intFromEnum(def.inst.block)].insts[def.inst.index].op;
    return length == .constant and length.constant.int == 0;
}

fn makesAnyEmpty(f: *const ir.Function) bool {
    for (f.blocks) |block| for (block.insts) |inst| if (makesEmpty(f, inst)) return true;
    return false;
}

/// Share every empty array that is only read. `signatures` are
/// `program.functions`.
pub fn place(alloc: Alloc, scratch: Alloc, program: *const ir.Program, functions: []ir.Function, signatures: []ir.Signature) Alloc.Error!void {
    for (functions) |*f| {
        if (makesAnyEmpty(f)) break;
    } else return;

    try findReads(alloc, scratch, program, functions, signatures);
    for (functions) |*f| {
        if (!makesAnyEmpty(f)) continue;
        const kept = try keptArrays(scratch, program, f);
        var edit = try Edit.init(scratch, f);
        var any = false;
        for (f.blocks, 0..) |block, b| {
            for (block.insts, 0..) |inst, i| {
                if (!makesEmpty(f, inst) or kept[@intFromEnum(inst.result.?)]) continue;
                edit.replace[b][i] = .array_empty;
                any = true;
            }
        }
        if (any) f.* = try edit.apply(alloc, f);
    }
}

/// Which array parameters each function only reads: the greatest fixpoint, so
/// that functions which pass an array only to each other all read it.
fn findReads(alloc: Alloc, scratch: Alloc, program: *const ir.Program, functions: []const ir.Function, signatures: []ir.Signature) Alloc.Error!void {
    const reads = try alloc.alloc([]bool, functions.len);
    for (functions, signatures, reads) |*f, *sig, *out| {
        out.* = try alloc.alloc(bool, sig.params.len);
        for (out.*, f.params(), sig.roles) |*o, p, role| o.* = role == .value and isDynamicArray(f, p);
        sig.reads = out.*;
    }
    var changed = true;
    while (changed) {
        changed = false;
        for (functions, reads) |*f, out| {
            if (std.mem.indexOfScalar(bool, out, true) == null) continue;
            const kept = try keptArrays(scratch, program, f);
            for (out, f.params()) |*o, p| {
                if (!o.* or !kept[@intFromEnum(p)]) continue;
                o.* = false;
                changed = true;
            }
        }
    }
}

/// By value: a dynamic array that something may change or hold on to, itself or
/// as a block parameter it is passed to.
fn keptArrays(alloc: Alloc, program: *const ir.Program, f: *const ir.Function) Alloc.Error![]const bool {
    const uses = Uses{
        .alloc = alloc,
        .program = program,
        .f = f,
        .kept = try alloc.alloc(bool, f.values.len),
        .from = try alloc.alloc(Values, f.values.len),
    };
    @memset(uses.kept, false);
    @memset(uses.from, .empty);
    for (f.blocks) |*block| {
        for (block.insts) |*inst| uses.visit(&inst.op);
        try block.term.forEachSuccessor(uses, Uses.edge);
        if (block.term == .@"return") if (block.term.@"return") |v| uses.keep(v) catch unreachable;
    }
    var work: Values = .empty;
    for (uses.kept, 0..) |k, v| if (k) try work.append(alloc, @enumFromInt(v));
    while (work.pop()) |v| {
        for (uses.from[@intFromEnum(v)].items) |a| {
            if (uses.kept[@intFromEnum(a)]) continue;
            uses.kept[@intFromEnum(a)] = true;
            try work.append(alloc, a);
        }
    }
    return uses.kept;
}

const Uses = struct {
    alloc: Alloc,
    program: *const ir.Program,
    f: *const ir.Function,
    kept: []bool,
    /// What is passed to each block parameter.
    from: []Values,

    fn keep(self: Uses, v: ValueId) error{}!void {
        if (isDynamicArray(self.f, v)) self.kept[@intFromEnum(v)] = true;
    }

    fn edge(self: Uses, call: ir.BlockCall) Alloc.Error!void {
        for (self.f.blocks[@intFromEnum(call.block)].params, call.args) |p, a| {
            if (isDynamicArray(self.f, p)) try self.from[@intFromEnum(p)].append(self.alloc, a);
        }
    }

    /// Mark the arrays `op` may change or hold on to. An op not listed may do
    /// so with any operand.
    fn visit(self: Uses, op: *const ir.Op) void {
        switch (op.*) {
            // These read the array, or make a new one from it. A Zig function
            // is given a view of the elements, never the array. A `rehome`
            // copies an array no arena owns.
            .debug_value, .array_len, .array_find, .array_slice, .array_concat, .clone, .rehome, .to_string, .str_pack, .peek, .call_zig => {},
            // An element is not the array, and an empty one has none.
            .array_get => {},
            // The fixed array written is not a dynamic one.
            .array_copy_to_fixed => {},
            .call => |c| {
                const reads = self.program.functions[@intFromEnum(c.callee)].reads;
                for (c.args, 0..) |a, k| if (k >= reads.len or !reads[k]) self.keep(a) catch unreachable;
            },
            else => ir.forEachOperand(op, self, keep) catch unreachable,
        }
    }
};

/// Check that nothing in `f`, whose signature is `sig`, may write to or keep a
/// shared empty array, or a parameter it says it only reads. Returns the first
/// fault, or null.
pub fn check(alloc: Alloc, program: *const ir.Program, sig: ir.Signature, f: *const ir.Function) Alloc.Error!?verify.Fault {
    const shares = shares: {
        for (f.blocks) |block| for (block.insts) |inst| if (inst.op == .array_empty) break :shares true;
        break :shares false;
    };
    if (!shares and std.mem.indexOfScalar(bool, sig.reads, true) == null) return null;
    const kept = try keptArrays(alloc, program, f);
    for (sig.reads, 0..) |reads, k| {
        if (reads and kept[@intFromEnum(f.params()[k])]) return .{
            .block = null,
            .inst = null,
            .message = try std.fmt.allocPrint(alloc, "may change or keep parameter {d}, which it only reads", .{k}),
        };
    }
    for (f.blocks, 0..) |block, b| {
        for (block.insts, 0..) |inst, i| {
            if (inst.op != .array_empty or !kept[@intFromEnum(inst.result.?)]) continue;
            return .{
                .block = @enumFromInt(b),
                .inst = @intCast(i),
                .message = try alloc.dupe(u8, "shares an empty array that something may change or keep"),
            };
        }
    }
    return null;
}
