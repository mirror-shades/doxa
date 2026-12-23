//! Structs in the frame. A struct of at most `max_words` scalar fields that
//! nothing keeps needs no arena: it lives in the frame of the function that
//! makes it, where LLVM can put its fields in registers. The arena pass
//! (`arenas.zig`) runs this once its own decisions have settled, then drops
//! the arenas it leaves unused:
//!
//! - **Results.** A function returning such a struct returns its words, not a
//!   pointer (`Signature.by_value`), so it needs no arena to return one in.
//!   The result is a struct in the caller's frame, copied to the arena it used
//!   to be made in only where something keeps it.
//! - **Arguments.** A parameter the callee only reads, writes through or
//!   copies is `Signature.borrows`: a struct in the caller's frame can be
//!   passed to it.
//! - **Literals and copies.** A `struct_new` or `clone` becomes `frame_new` or
//!   `frame_copy`.
//!
//! An instruction makes its struct in the same storage every time it runs. A
//! struct therefore stays in its arena when something may keep a pointer to it
//! (a container, a box, a slot, a global), and also when an earlier one from
//! the same instruction can still be read once the next is made, as `previous`
//! can in a loop that ends with `previous is current`.
//!
//! No arena owns a struct in a frame, so `rehome` cannot tell when to copy one:
//! a `rehome` that may be given one is a `clone` instead.
//!
//! `check` proves the result again from the finished HIR.

const std = @import("std");
const ir = @import("ir.zig");
const verify = @import("verify.zig");
const Edit = @import("arenas.zig").Edit;

const Alloc = std.mem.Allocator;
const ValueId = ir.ValueId;
const BlockId = ir.BlockId;
const Values = std.ArrayListUnmanaged(ValueId);

/// The most fields a struct in a frame has, one word each. A bigger one costs
/// more to return and to copy, and takes that much stack at each level of a
/// recursion.
pub const max_words = 8;

/// Whether a struct of type `t` can live in a frame.
pub fn fits(program: *const ir.Program, t: ir.HIRType) bool {
    if (t != .Struct) return false;
    const fields = program.struct_fields[t.Struct];
    return fields.len <= max_words and ir.allScalar(fields);
}

fn holds(program: *const ir.Program, f: *const ir.Function, v: ValueId) bool {
    const t = f.typeOf(v);
    return t == .doxa and fits(program, t.doxa);
}

fn holdsAny(program: *const ir.Program, f: *const ir.Function) bool {
    for (0..f.values.len) |v| if (holds(program, f, @enumFromInt(v))) return true;
    return false;
}

/// Move what can live in a frame there. `signatures` are `program.functions`.
pub fn place(alloc: Alloc, program: *const ir.Program, functions: []ir.Function, signatures: []ir.Signature) Alloc.Error!void {
    for (0..program.struct_fields.len) |id| {
        if (fits(program, .{ .Struct = @intCast(id) })) break;
    } else return;

    for (signatures) |*sig| sig.by_value = fits(program, sig.ret);
    for (functions) |*f| {
        if (try copyResults(alloc, program, f)) |next| f.* = next;
    }
    try findBorrows(alloc, program, functions, signatures);
    for (functions, signatures) |*f, sig| {
        if (try placeIn(alloc, program, sig, f)) |next| f.* = next;
    }
}

/// `f` with the result of each by-value call copied into the arena the callee
/// used to make it in, for `placeIn` to remove the copies nothing needs.
fn copyResults(alloc: Alloc, program: *const ir.Program, f: *const ir.Function) Alloc.Error!?ir.Function {
    var values: std.ArrayListUnmanaged(ir.ValueInfo) = .empty;
    try values.appendSlice(alloc, f.values);
    const blocks = try alloc.dupe(ir.Block, f.blocks);
    for (blocks, 0..) |*block, b| {
        var insts: std.ArrayListUnmanaged(ir.Inst) = .empty;
        for (block.insts) |inst| {
            var made = inst;
            if (byValueCall(program, inst.op)) |c| {
                const words: ValueId = @enumFromInt(values.items.len);
                try values.append(alloc, .{ .ty = f.typeOf(inst.result.?), .def = .{ .inst = .{ .block = @enumFromInt(b), .index = @intCast(insts.items.len) } } });
                made.result = words;
                try insts.append(alloc, made);
                const arena = c.args[program.functions[@intFromEnum(c.callee)].callerArena().?];
                made = .{ .op = .{ .clone = .{ .arena = arena, .operand = words } }, .result = inst.result, .span = inst.span };
                made.span.is_stmt = false;
            }
            if (made.result) |r| values.items[@intFromEnum(r)].def = .{ .inst = .{ .block = @enumFromInt(b), .index = @intCast(insts.items.len) } };
            try insts.append(alloc, made);
        }
        block.insts = insts.items;
    }
    if (values.items.len == f.values.len) return null;
    var out = f.*;
    out.values = values.items;
    out.blocks = blocks;
    return out;
}

fn byValueCall(program: *const ir.Program, op: ir.Op) ?@FieldType(ir.Op, "call") {
    if (op != .call or !program.functions[@intFromEnum(op.call.callee)].by_value) return null;
    return op.call;
}

/// Which parameters each function only borrows: the greatest fixpoint, so that
/// functions which pass a struct only to each other all borrow it.
fn findBorrows(alloc: Alloc, program: *const ir.Program, functions: []const ir.Function, signatures: []ir.Signature) Alloc.Error!void {
    const borrows = try alloc.alloc([]bool, functions.len);
    for (functions, signatures, borrows) |*f, *sig, *out| {
        out.* = try alloc.alloc(bool, sig.params.len);
        for (out.*, f.params(), sig.roles) |*o, p, role| o.* = role == .value and holds(program, f, p);
        sig.borrows = out.*;
    }
    var changed = true;
    while (changed) {
        changed = false;
        for (functions, signatures, borrows) |*f, sig, out| {
            if (std.mem.indexOfScalar(bool, out, true) == null) continue;
            const uses = try Uses.init(alloc, program, sig, f);
            for (out, f.params()) |*o, p| {
                if (!o.* or !uses.kept[@intFromEnum(p)]) continue;
                o.* = false;
                changed = true;
            }
        }
    }
}

fn placeIn(alloc: Alloc, program: *const ir.Program, sig: ir.Signature, f: *const ir.Function) Alloc.Error!?ir.Function {
    if (!holdsAny(program, f)) return null;
    const uses = try Uses.init(alloc, program, sig, f);
    var live = try Liveness.init(alloc, f, &uses);
    var edit = try Edit.init(alloc, f);
    // What is in the frame, by value, and what may be: a block parameter that
    // one of those is passed to.
    const framed = try alloc.alloc(bool, f.values.len);
    @memset(framed, false);
    var any = false;
    for (f.blocks, 0..) |block, b| {
        for (block.insts, 0..) |inst, i| {
            const r = inst.result orelse continue;
            if (!holds(program, f, r)) continue;
            if (byValueCall(program, inst.op) != null) framed[@intFromEnum(r)] = true;
            if (inst.op != .struct_new and inst.op != .clone) continue;
            if (uses.kept[@intFromEnum(r)] or try live.overwrites(r, b, i)) continue;
            switch (inst.op) {
                .struct_new => |s| edit.replace[b][i] = .{ .frame_new = .{ .fields = s.fields } },
                .clone => |c| if (i > 0 and block.insts[i - 1].result == c.operand and byValueCall(program, block.insts[i - 1].op) != null) {
                    // The copy `copyResults` made: the result itself will do.
                    edit.alias[@intFromEnum(r)] = c.operand;
                    edit.drop_inst[b][i] = true;
                } else {
                    edit.replace[b][i] = .{ .frame_copy = .{ .operand = c.operand } };
                },
                else => unreachable,
            }
            framed[@intFromEnum(r)] = true;
            any = true;
        }
    }

    // A copy of a struct that may be in the frame may go there itself, and
    // then makes the next one's operand such a struct.
    var changed = true;
    while (changed) {
        changed = false;
        const may = try uses.reached(alloc, framed);
        for (f.blocks, 0..) |block, b| {
            for (block.insts, 0..) |inst, i| {
                const c = switch (inst.op) {
                    .rehome => |c| c,
                    else => continue,
                };
                if (edit.replace[b][i] != null or !may[@intFromEnum(c.operand)]) continue;
                any = true;
                const r = inst.result.?;
                if (uses.kept[@intFromEnum(r)] or try live.overwrites(r, b, i)) {
                    edit.replace[b][i] = .{ .clone = c };
                    continue;
                }
                edit.replace[b][i] = .{ .frame_copy = .{ .operand = c.operand } };
                framed[@intFromEnum(r)] = true;
                changed = true;
            }
        }
    }
    return if (any) try edit.apply(alloc, f) else null;
}

/// How a function uses the values that fit in a frame. The lists are empty for
/// every other value.
const Uses = struct {
    program: *const ir.Program,
    f: *const ir.Function,
    /// Something may hold on to the value, or to a block parameter it is
    /// passed to, after the instruction that is given it.
    kept: []bool,
    /// The block parameters the value is passed to, and what is passed to each.
    to: []Values,
    from: []Values,
    /// The blocks that read the value. A debug name is no read.
    read_in: []std.ArrayListUnmanaged(BlockId),

    fn init(alloc: Alloc, program: *const ir.Program, sig: ir.Signature, f: *const ir.Function) Alloc.Error!Uses {
        const self = Uses{
            .program = program,
            .f = f,
            .kept = try alloc.alloc(bool, f.values.len),
            .to = try alloc.alloc(Values, f.values.len),
            .from = try alloc.alloc(Values, f.values.len),
            .read_in = try alloc.alloc(std.ArrayListUnmanaged(BlockId), f.values.len),
        };
        @memset(self.kept, false);
        @memset(self.to, .empty);
        @memset(self.from, .empty);
        @memset(self.read_in, .empty);
        for (f.blocks, 0..) |*block, b| {
            const read = Read{ .alloc = alloc, .uses = &self, .block = @enumFromInt(b) };
            for (block.insts) |*inst| {
                if (inst.op == .debug_value) continue;
                try ir.forEachOperand(&inst.op, read, Read.visit);
                self.keep(&inst.op);
            }
            try ir.forEachTermOperand(&block.term, read, Read.visit);
            try block.term.forEachSuccessor(read, Read.edge);
            switch (block.term) {
                .@"return" => |v| if (v) |value| if (!sig.by_value) self.keepValue(value),
                else => {},
            }
        }
        var work: Values = .empty;
        for (self.kept, 0..) |k, v| if (k) try work.append(alloc, @enumFromInt(v));
        while (work.pop()) |v| {
            for (self.from[@intFromEnum(v)].items) |a| {
                if (self.kept[@intFromEnum(a)]) continue;
                self.kept[@intFromEnum(a)] = true;
                try work.append(alloc, a);
            }
        }
        return self;
    }

    const Read = struct {
        alloc: Alloc,
        uses: *const Uses,
        block: BlockId,

        fn visit(ctx: Read, v: ValueId) Alloc.Error!void {
            if (!holds(ctx.uses.program, ctx.uses.f, v)) return;
            const blocks = &ctx.uses.read_in[@intFromEnum(v)];
            if (blocks.getLastOrNull() != ctx.block) try blocks.append(ctx.alloc, ctx.block);
        }

        fn edge(ctx: Read, call: ir.BlockCall) Alloc.Error!void {
            const u = ctx.uses;
            for (u.f.blocks[@intFromEnum(call.block)].params, call.args) |p, a| {
                if (!holds(u.program, u.f, p)) continue;
                try u.to[@intFromEnum(a)].append(ctx.alloc, p);
                try u.from[@intFromEnum(p)].append(ctx.alloc, a);
            }
        }
    };

    fn keepValue(self: *const Uses, v: ValueId) void {
        if (holds(self.program, self.f, v)) self.kept[@intFromEnum(v)] = true;
    }

    fn visitKept(self: *const Uses, v: ValueId) error{}!void {
        self.keepValue(v);
    }

    /// Mark the operands `op` may hold on to. An op not listed may hold on to
    /// any of them.
    fn keep(self: *const Uses, op: *const ir.Op) void {
        switch (op.*) {
            // These read the struct's fields and are done with it. A Zig
            // function is given the fields, not the struct.
            .field_get, .clone, .rehome, .frame_copy, .to_string, .peek, .call_zig => {},
            .field_set => |s| self.keepValue(s.value),
            .call => |c| {
                const borrows = self.program.functions[@intFromEnum(c.callee)].borrows;
                for (c.args, 0..) |a, k| if (k >= borrows.len or !borrows[k]) self.keepValue(a);
            },
            else => ir.forEachOperand(op, self, visitKept) catch unreachable,
        }
    }

    /// `values` and every block parameter one of them may be passed to.
    fn reached(self: *const Uses, alloc: Alloc, values: []const bool) Alloc.Error![]bool {
        const out = try alloc.dupe(bool, values);
        var work: Values = .empty;
        for (out, 0..) |o, v| if (o) try work.append(alloc, @enumFromInt(v));
        while (work.pop()) |v| {
            for (self.to[@intFromEnum(v)].items) |p| {
                if (out[@intFromEnum(p)]) continue;
                out[@intFromEnum(p)] = true;
                try work.append(alloc, p);
            }
        }
        return out;
    }
};

/// Where the block parameters that can hold a struct in the frame are read
/// again later.
const Liveness = struct {
    alloc: Alloc,
    f: *const ir.Function,
    uses: *const Uses,
    preds: []std.ArrayListUnmanaged(BlockId),
    /// By parameter, once asked for: the blocks it is live at the end of.
    out: std.AutoHashMapUnmanaged(ValueId, []const bool) = .empty,

    fn init(alloc: Alloc, f: *const ir.Function, uses: *const Uses) Alloc.Error!Liveness {
        const preds = try alloc.alloc(std.ArrayListUnmanaged(BlockId), f.blocks.len);
        @memset(preds, .empty);
        const Pred = struct {
            alloc: Alloc,
            preds: []std.ArrayListUnmanaged(BlockId),
            from: BlockId,
            fn visit(ctx: @This(), call: ir.BlockCall) Alloc.Error!void {
                try ctx.preds[@intFromEnum(call.block)].append(ctx.alloc, ctx.from);
            }
        };
        for (f.blocks, 0..) |*block, b| try block.term.forEachSuccessor(Pred{ .alloc = alloc, .preds = preds, .from = @enumFromInt(b) }, Pred.visit);
        return .{ .alloc = alloc, .f = f, .uses = uses, .preds = preds };
    }

    /// Whether instruction `i` of block `b`, which makes `v`, may make it over
    /// an earlier one still to be read. Every later use of `v` itself means the
    /// newest, so only a block parameter can hold an earlier one.
    fn overwrites(self: *Liveness, v: ValueId, b: usize, i: usize) Alloc.Error!bool {
        var holders: std.AutoArrayHashMapUnmanaged(ValueId, void) = .empty;
        for (self.uses.to[@intFromEnum(v)].items) |p| try holders.put(self.alloc, p, {});
        var next: usize = 0;
        while (next < holders.count()) : (next += 1) {
            const p = holders.keys()[next];
            if (try self.readAfter(p, b, i)) return true;
            for (self.uses.to[@intFromEnum(p)].items) |q| try holders.put(self.alloc, q, {});
        }
        return false;
    }

    fn readAfter(self: *Liveness, p: ValueId, b: usize, i: usize) Alloc.Error!bool {
        if ((try self.liveOut(p))[b]) return true;
        const block = &self.f.blocks[b];
        for (block.insts[i + 1 ..]) |*inst| {
            if (inst.op == .debug_value) continue;
            ir.forEachOperand(&inst.op, p, is) catch return true;
        }
        ir.forEachTermOperand(&block.term, p, is) catch return true;
        return false;
    }

    fn is(p: ValueId, operand: ValueId) error{Found}!void {
        if (operand == p) return error.Found;
    }

    fn liveOut(self: *Liveness, p: ValueId) Alloc.Error![]const bool {
        const entry = try self.out.getOrPut(self.alloc, p);
        if (entry.found_existing) return entry.value_ptr.*;
        const out = try self.alloc.alloc(bool, self.f.blocks.len);
        @memset(out, false);
        const home = self.f.values[@intFromEnum(p)].def.param.block;
        // Blocks the parameter is live at the start of.
        var work: std.ArrayListUnmanaged(BlockId) = .empty;
        try work.appendSlice(self.alloc, self.uses.read_in[@intFromEnum(p)].items);
        while (work.pop()) |at| {
            if (at == home) continue;
            for (self.preds[@intFromEnum(at)].items) |pred| {
                if (out[@intFromEnum(pred)]) continue;
                out[@intFromEnum(pred)] = true;
                try work.append(self.alloc, pred);
            }
        }
        entry.value_ptr.* = out;
        return out;
    }
};

// ── Checking ──

/// Check that `f`, whose signature is `sig`, treats structs in frames as this
/// file says. Returns the first fault, or null. Rule 4 of the verifier
/// (`verify.zig`) does not cover these: no arena says when one is gone.
pub fn check(alloc: Alloc, program: *const ir.Program, sig: ir.Signature, f: *const ir.Function) Alloc.Error!?verify.Fault {
    if (!holdsAny(program, f)) return null;
    const uses = try Uses.init(alloc, program, sig, f);
    var live = try Liveness.init(alloc, f, &uses);
    if (sig.by_value and !fits(program, sig.ret)) return try fault(alloc, null, null, "returns by value a type that does not fit in a frame", .{});
    for (sig.borrows, 0..) |borrowed, k| {
        if (borrowed and uses.kept[@intFromEnum(f.params()[k])]) return try fault(alloc, null, null, "keeps parameter {d}, which it only borrows", .{k});
    }
    const framed = try alloc.alloc(bool, f.values.len);
    @memset(framed, false);
    for (f.blocks, 0..) |block, b| {
        for (block.insts, 0..) |inst, i| {
            if (inst.op != .frame_new and inst.op != .frame_copy and byValueCall(program, inst.op) == null) continue;
            const r = inst.result orelse continue;
            framed[@intFromEnum(r)] = true;
            if (!holds(program, f, r)) return try fault(alloc, b, i, "makes in the frame a value that does not fit there", .{});
            if (uses.kept[@intFromEnum(r)]) return try fault(alloc, b, i, "makes in the frame a struct that something keeps", .{});
            if (try live.overwrites(r, b, i)) return try fault(alloc, b, i, "makes a struct in the frame over an earlier one still to be read", .{});
        }
    }
    const may = try uses.reached(alloc, framed);
    for (f.blocks, 0..) |block, b| {
        for (block.insts, 0..) |inst, i| {
            if (inst.op == .rehome and may[@intFromEnum(inst.op.rehome.operand)]) return try fault(alloc, b, i, "re-homes %{d}, which may be in the frame, where no arena owns it", .{@intFromEnum(inst.op.rehome.operand)});
        }
    }
    return null;
}

fn fault(alloc: Alloc, block: ?usize, inst: ?usize, comptime fmt: []const u8, args: anytype) Alloc.Error!verify.Fault {
    return .{
        .block = if (block) |b| @enumFromInt(b) else null,
        .inst = if (inst) |i| @intCast(i) else null,
        .message = try std.fmt.allocPrint(alloc, fmt, args),
    };
}
