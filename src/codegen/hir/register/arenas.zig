//! Arena refinement over the register HIR, run between generation and
//! verification (`docs/architecture.md`, "Arenas"). The generator places
//! every heap value that may cross into a longer-lived home with a `rehome`;
//! this pass decides what a static region already settles, and drops the
//! arenas nothing allocates in:
//!
//! - **Containers.** `arena_of` a container this function allocated is the
//!   arena it allocated it in, so the copies placed there are decided
//!   statically.
//! - **Copies.** A `rehome` of a value whose region outlives the destination
//!   is the value itself; one whose region is an arena the destination
//!   outlives is a `clone`. Any other stays a `rehome`, the one copy decided
//!   at runtime.
//! - **Returned arrays.** A fresh string array built solely for the caller
//!   can be allocated there if every element's bytes also live that long.
//! - **Returned calls.** A call whose result the function only returns makes it
//!   in `@caller`, when nothing else needs the arenas opened here.
//! - **Arenas.** An arena this function opens — its `scope.enter`, the
//!   `scope.reset`s of it, and the block parameters that carry it — is dead
//!   when no instruction names it but those, so the scope is not entered at
//!   all. A function's `@caller` is dead when nothing uses it and the function
//!   returns no heap value; it is dropped from the signature and from every
//!   call, which can leave a caller's own arena dead, so the pass runs to a
//!   fixpoint over the call graph. This replaces the stack HIR's scope-elision
//!   walk.
//! - **Frames.** Small structs that nothing keeps then move out of their
//!   arenas into the frame (`frame.zig`), which leaves more arenas dead.
//! - **Empty arrays.** An empty array that is only read becomes a constant
//!   (`empty.zig`), which leaves more arenas dead too.
//! - **Late arenas.** What arenas remain are opened where they are first
//!   needed (`sink.zig`).
//! - **Values.** An instruction whose value nothing uses and that has no
//!   effect is removed.
//!
//! What it removes it records on the module (`ir.ArenaDecisions`): each copy
//! kept as the value itself or dropped as dead, each arena and `@caller`
//! dropped. What it keeps is the HIR itself. `--emit-memory` reads both.

const std = @import("std");
const ir = @import("ir.zig");
const verify = @import("verify.zig");
const frame = @import("frame.zig");
const empty = @import("empty.zig");
const sink = @import("sink.zig");

const ValueId = ir.ValueId;
const BlockId = ir.BlockId;
const Alloc = std.mem.Allocator;

/// Rebuilt functions and recorded decisions live in `alloc`. Analysis facts
/// and edit plans can be discarded after each function or whole-module pass.
pub fn run(alloc: Alloc, backing: Alloc, module: *ir.Module) Alloc.Error!void {
    var arena = std.heap.ArenaAllocator.init(backing);
    defer arena.deinit();
    const scratch = arena.allocator();
    const functions = try alloc.dupe(ir.Function, module.functions);
    const signatures = try alloc.dupe(ir.Signature, module.program.functions);
    module.functions = functions;
    module.program.functions = signatures;

    var record: Record = .{ .alloc = alloc };
    var changed = true;
    while (changed) {
        changed = false;
        for (functions, 0..) |*f, i| {
            defer _ = arena.reset(.retain_capacity);
            record.function = @enumFromInt(i);
            if (try refineCopies(alloc, scratch, &module.program, f, &record)) |next| {
                f.* = next;
                changed = true;
            }
            if (try removeDeadValues(alloc, scratch, f, &record)) |next| {
                f.* = next;
                changed = true;
            }
        }
        if (try dropDeadArenas(alloc, scratch, functions, signatures, &record)) changed = true;
        _ = arena.reset(.retain_capacity);
    }

    // Copies are refined before this only: a struct in a frame lives in no
    // arena, so its region says nothing of how long it lasts.
    try frame.place(alloc, &module.program, functions, signatures);
    try empty.place(alloc, scratch, &module.program, functions, signatures);
    _ = arena.reset(.retain_capacity);
    changed = true;
    while (changed) {
        changed = false;
        for (functions, 0..) |*f, i| {
            defer _ = arena.reset(.retain_capacity);
            record.function = @enumFromInt(i);
            if (try removeDeadValues(alloc, scratch, f, &record)) |next| {
                f.* = next;
                changed = true;
            }
        }
        if (try dropDeadArenas(alloc, scratch, functions, signatures, &record)) changed = true;
        _ = arena.reset(.retain_capacity);
    }
    for (functions) |*f| {
        defer _ = arena.reset(.retain_capacity);
        if (try sink.run(alloc, scratch, &module.program, f)) |next| f.* = next;
    }
    module.arena_decisions = .{
        .removed_copies = record.copies.items,
        .dropped_arenas = record.arenas.items,
        .dropped_callers = record.callers.items,
    };
}

/// The decisions `run` makes, as it makes them.
const Record = struct {
    alloc: Alloc,
    function: ir.FunctionId = @enumFromInt(0),
    copies: std.ArrayListUnmanaged(ir.RemovedCopy) = .empty,
    arenas: std.ArrayListUnmanaged(ir.DroppedArena) = .empty,
    callers: std.ArrayListUnmanaged(ir.FunctionId) = .empty,

    fn copy(self: *Record, f: *const ir.Function, inst: ir.Inst, why: @FieldType(ir.RemovedCopy, "why")) Alloc.Error!void {
        const result = inst.result.?;
        try self.copies.append(self.alloc, .{ .function = self.function, .span = inst.span, .ty = f.typeOf(result).doxa, .why = why, .reason = copyReason(f, result) });
    }
};

/// What the copy `value` is for: the first use of it that needed a copy.
pub fn copyReason(f: *const ir.Function, value: ValueId) ir.CopyReason {
    for (f.blocks) |block| {
        for (block.insts) |inst| {
            const reason: ?ir.CopyReason = switch (inst.op) {
                .store => |st| if (st.value == value) .store else null,
                .global_store => |g| if (g.value == value) .global else null,
                // A string variable's buffer: a global's, or a local's.
                .str_set => |st| if (st.value != value) null else if (definedBy(f, st.buffer) == .global_addr) .global else .store,
                .array_set => |st| if (st.value == value) .element else null,
                .array_push => |st| if (st.value == value) .element else null,
                .array_insert => |st| if (st.value == value) .element else null,
                .field_set => |st| if (st.value == value) .element else null,
                .call => |c| if (std.mem.indexOfScalar(ValueId, c.args, value) != null) .argument else null,
                .call_zig => |c| if (std.mem.indexOfScalar(ValueId, c.args, value) != null) .argument else null,
                else => null,
            };
            if (reason) |r| return r;
        }
        switch (block.term) {
            .@"return" => |r| if (r == value) return .@"return",
            else => {},
        }
        const Edge = struct {
            value: ValueId,
            found: *bool,
            fn visit(ctx: @This(), call: ir.BlockCall) error{}!void {
                if (std.mem.indexOfScalar(ValueId, call.args, ctx.value) != null) ctx.found.* = true;
            }
        };
        var found = false;
        block.term.forEachSuccessor(Edge{ .value = value, .found = &found }, Edge.visit) catch unreachable;
        if (found) return .merge;
    }
    return .other;
}

/// The kind of instruction that defines `v`; null for a parameter.
fn definedBy(f: *const ir.Function, v: ValueId) ?std.meta.Tag(ir.Op) {
    return switch (f.values[@intFromEnum(v)].def) {
        .param => null,
        .inst => |at| std.meta.activeTag(f.blocks[@intFromEnum(at.block)].insts[at.index].op),
    };
}

/// What the arena opened by the `scope_enter` defining `arena` is for.
pub fn arenaRole(f: *const ir.Function, arena: ValueId) ir.ArenaRole {
    for (f.loops) |info| {
        const body = info.arena orelse continue;
        if (body == arena) return .loop_body;
        if (opening(f, body)) |enter| if (enter.parent == arena) return .loop_state;
    }
    const enter = opening(f, arena) orelse return .block;
    return switch (f.values[@intFromEnum(enter.parent)].def) {
        // Opened under a parameter (`@caller`) or the root: the body's.
        .param => .body,
        .inst => |at| if (f.blocks[@intFromEnum(at.block)].insts[at.index].op == .root_arena) .body else .block,
    };
}

fn opening(f: *const ir.Function, arena: ValueId) ?@FieldType(ir.Op, "scope_enter") {
    const at = switch (f.values[@intFromEnum(arena)].def) {
        .inst => |at| at,
        .param => return null,
    };
    return switch (f.blocks[@intFromEnum(at.block)].insts[at.index].op) {
        .scope_enter => |e| e,
        else => null,
    };
}

// ── Copies ──

fn refineCopies(alloc: Alloc, scratch: Alloc, program: *const ir.Program, f: *const ir.Function, record: *Record) Alloc.Error!?ir.Function {
    // A function that does not verify is left for the verifier to report.
    const facts = try verify.facts(scratch, program, f) orelse return null;
    var edit = try Edit.init(scratch, f);
    var any = false;
    for (f.blocks, 0..) |block, b| {
        for (block.insts, 0..) |inst, i| {
            if (inst.op == .arena_of) {
                const container = inst.op.arena_of.operand;
                const t = f.typeOf(container).doxa;
                const home: verify.Home = if (t == .Array and t.Array.size != null)
                    // A fixed array has no header: where it lives is known
                    // statically (the verifier admits no other).
                    (try facts.fixedHome(container)).?
                else if (facts.exactArena(container)) |a|
                    // A container allocated here lives in the arena it was
                    // allocated in.
                    .{ .arena = a }
                else
                    continue;
                switch (home) {
                    .arena => |a| {
                        edit.alias[@intFromEnum(inst.result.?)] = a;
                        edit.drop_inst[b][i] = true;
                    },
                    .root => edit.replace[b][i] = .root_arena,
                    // An element or field: the arena of what holds it.
                    .held => |parent| edit.replace[b][i] = .{ .arena_of = .{ .operand = parent } },
                }
                any = true;
                continue;
            }
            const c = switch (inst.op) {
                .rehome => |c| c,
                else => continue,
            };
            const region = facts.region(c.operand) orelse continue;
            if (facts.outlives(region, c.arena)) {
                // Already placed: the value itself.
                try record.copy(f, inst, .outlives);
                edit.alias[@intFromEnum(inst.result.?)] = c.operand;
                edit.drop_inst[b][i] = true;
                any = true;
            } else if (region == .arena and facts.outlives(.{ .arena = c.arena }, region.arena)) {
                // It lives in an arena the destination outlives: a copy.
                edit.replace[b][i] = .{ .clone = c };
                any = true;
            }
        }
    }
    if (!any) return try placeReturnedStrings(alloc, scratch, program, f, record, &edit) orelse
        try placeReturnedCalls(alloc, scratch, program, f, record);
    return try edit.apply(alloc, f);
}

/// Try once the ordinary copies have settled. Restrict the move to a single
/// fresh array in the entry block, built in place and returned on every normal
/// exit. In particular, moving allocations out of a loop could keep every
/// discarded iteration alive in the caller.
fn placeReturnedStrings(alloc: Alloc, scratch: Alloc, program: *const ir.Program, f: *const ir.Function, record: *Record, edit: *Edit) Alloc.Error!?ir.Function {
    if (f.ret != .Array or f.ret.Array.size != null or f.ret.Array.element.* != .String) return null;
    const caller = f.params()[f.callerArena() orelse return null];
    var result: ?ValueId = null;
    for (f.blocks, 0..) |block, b| {
        if (block.term != .@"return") continue;
        if (result != null) return null;
        const value = block.term.@"return" orelse return null;
        const def = f.values[@intFromEnum(value)].def;
        if (def != .inst or @intFromEnum(def.inst.block) != b) return null;
        // The clone must be the final snapshot, with no later mutations.
        for (block.insts[def.inst.index + 1 ..]) |inst| switch (inst.op) {
            .scope_exit, .debug_value => {},
            else => return null,
        };
        result = value;
    }
    const returned = result orelse return null;
    const copy_at = f.values[@intFromEnum(returned)].def.inst;
    const copy = f.blocks[@intFromEnum(copy_at.block)].insts[copy_at.index];
    if (copy.op != .clone or copy.op.clone.arena != caller) return null;
    const array = copy.op.clone.operand;
    const def = f.values[@intFromEnum(array)].def;
    if (def != .inst or def.inst.block != .entry) return null;
    var make = f.blocks[0].insts[def.inst.index].op;
    if (make != .array_new or make.array_new.arena == caller) return null;

    // No escaping aliases, loans, or other mutations. Record the inputs to
    // each string slot so a loop of slices can be followed backwards once.
    const Use = struct {
        fn check(id: ValueId, operand: ValueId) error{Escapes}!void {
            if (id == operand) return error.Escapes;
        }
    };
    const writes = try scratch.alloc(std.ArrayListUnmanaged(ValueId), f.slots.len);
    @memset(writes, .empty);
    var work: std.ArrayListUnmanaged(ValueId) = .empty;
    for (f.blocks) |block| {
        ir.forEachTermOperand(&block.term, array, Use.check) catch return null;
        for (block.insts) |inst| {
            if (inst.result == returned) continue;
            switch (inst.op) {
                .debug_value, .array_len => continue,
                .array_push => |p| if (p.array == array) {
                    try work.append(scratch, p.value);
                    continue;
                },
                .array_set => |s| if (s.array == array) {
                    try work.append(scratch, s.value);
                    continue;
                },
                .str_set => |s| if (localSlot(f, s.buffer)) |slot| {
                    try writes[slot].append(scratch, s.value);
                },
                else => {},
            }
            ir.forEachOperand(&inst.op, array, Use.check) catch return null;
        }
    }

    // Only the slot's lifetime requirement changes. Its storage stays on
    // the stack. Check every write, including updates on other paths, with
    // the same verifier that checks ordinary arena placement. An append,
    // loan or local allocation that cannot meet the requirement keeps the
    // original deep copy.
    const slots = try alloc.dupe(ir.SlotInfo, f.slots);
    const seen = try scratch.alloc(bool, f.values.len);
    @memset(seen, false);
    while (work.pop()) |v| {
        const i = @intFromEnum(v);
        if (seen[i]) continue;
        seen[i] = true;
        const d = f.values[i].def;
        if (d != .inst) continue;
        switch (f.blocks[@intFromEnum(d.inst.block)].insts[d.inst.index].op) {
            .str_substring => |s| try work.append(scratch, s.string),
            .str_char => |s| try work.append(scratch, s.string),
            .str_view => |s| if (localSlot(f, s.buffer)) |slot| {
                if (slots[slot].arena == caller) continue;
                slots[slot].arena = caller;
                try work.appendSlice(scratch, writes[slot].items);
            },
            else => {},
        }
    }
    make.array_new.arena = caller;
    edit.replace[0][def.inst.index] = make;
    edit.alias[@intFromEnum(returned)] = array;
    edit.drop_inst[@intFromEnum(copy_at.block)][copy_at.index] = true;
    var candidate = f.*;
    candidate.slots = slots;
    const placed = try edit.apply(alloc, &candidate);
    if (try verify.verify(scratch, program, &placed) != null) return null;
    try record.copy(f, copy, .outlives);
    return placed;
}

/// Try once the ordinary copies have settled: `return g(x)` lends `g` this
/// function's own `@caller`, so the result needs no copy out of an arena
/// opened here. A callee's `@caller` is the innermost open arena, so this holds
/// only if every arena opened here is then dead (`dropDeadArenas`).
fn placeReturnedCalls(alloc: Alloc, scratch: Alloc, program: *const ir.Program, f: *const ir.Function, record: *Record) Alloc.Error!?ir.Function {
    const caller = f.params()[f.callerArena() orelse return null];
    var edit = try Edit.init(scratch, f);
    var copies: std.ArrayListUnmanaged(ir.Inst) = .empty;
    var reads: ?[]const u32 = null;
    for (f.blocks, 0..) |block, b| {
        if (block.term != .@"return") continue;
        const returned = block.term.@"return" orelse continue;
        const copy_at = definedIn(f, returned, b) orelse continue;
        const copy = block.insts[copy_at];
        if (copy.op != .clone or copy.op.clone.arena != caller) continue;
        if (reads == null) reads = try readCounts(scratch, f);
        // The call is in this block, so it runs only to return: none of its
        // results is left behind in the caller.
        var result = copy.op.clone.operand;
        const call_at = while (reads.?[@intFromEnum(result)] == 1) {
            const at = definedIn(f, result, b) orelse break null;
            switch (block.insts[at].op) {
                .box, .unbox, .repack => |u| result = u.operand,
                else => break at,
            }
        } else null;
        const at = call_at orelse continue;
        edit.replace[b][at] = try lendingCaller(alloc, program, block.insts[at].op, caller) orelse continue;
        edit.alias[@intFromEnum(returned)] = copy.op.clone.operand;
        edit.drop_inst[b][copy_at] = true;
        try copies.append(scratch, copy);
    }
    if (copies.items.len == 0) return null;

    const placed = try edit.apply(alloc, f);
    const none_dead = try scratch.alloc(bool, program.functions.len);
    @memset(none_dead, false);
    var families = try Families.init(scratch, &placed);
    families.markUsed(&placed, none_dead, program.functions);
    for (placed.blocks) |block| for (block.insts) |inst| {
        if (inst.op == .scope_enter and families.used[families.of(inst.result.?)]) return null;
    };
    for (copies.items) |copy| try record.copy(f, copy, .outlives);
    return placed;
}

/// The call `op` with `caller` as the arena its result is made in; null for
/// any other instruction.
fn lendingCaller(alloc: Alloc, program: *const ir.Program, op: ir.Op, caller: ValueId) Alloc.Error!?ir.Op {
    var lending = op;
    switch (lending) {
        inline .call, .call_zig => |*c, tag| {
            const signatures = if (tag == .call) program.functions else program.zig_functions;
            const index = signatures[@intFromEnum(c.callee)].callerArena() orelse return null;
            const args = try alloc.dupe(ValueId, c.args);
            args[index] = caller;
            c.args = args;
        },
        else => return null,
    }
    return lending;
}

/// Where in block `b` the instruction that defines `v` is, if it is there.
fn definedIn(f: *const ir.Function, v: ValueId, b: usize) ?usize {
    return switch (f.values[@intFromEnum(v)].def) {
        .param => null,
        .inst => |at| if (@intFromEnum(at.block) == b) at.index else null,
    };
}

/// How many operands name each value. A debug name is no read.
fn readCounts(alloc: Alloc, f: *const ir.Function) Alloc.Error![]const u32 {
    const Reads = struct {
        of: []u32,
        fn read(self: *const @This(), operand: ValueId) error{}!void {
            self.of[@intFromEnum(operand)] += 1;
        }
    };
    const reads = Reads{ .of = try alloc.alloc(u32, f.values.len) };
    @memset(reads.of, 0);
    for (f.blocks) |*block| {
        for (block.insts) |*inst| {
            if (inst.op != .debug_value) ir.forEachOperand(&inst.op, &reads, Reads.read) catch unreachable;
        }
        ir.forEachTermOperand(&block.term, &reads, Reads.read) catch unreachable;
    }
    return reads.of;
}

fn localSlot(f: *const ir.Function, buffer: ValueId) ?usize {
    const d = f.values[@intFromEnum(buffer)].def;
    if (d != .inst) return null;
    const op = f.blocks[@intFromEnum(d.inst.block)].insts[d.inst.index].op;
    return if (op == .slot_addr) @intFromEnum(op.slot_addr) else null;
}

// ── Values ──

/// An instruction whose value nothing reads, and that does nothing else, is
/// gone: a constant, a read, an allocation. Arithmetic stays, since an
/// overflow traps in a checked build; so does every call and store.
fn isRemovable(op: ir.Op) bool {
    return switch (op) {
        .constant,
        .root_arena,
        .slot_addr,
        .global_addr,
        .box,
        .unbox,
        .repack,
        .member_test,
        .member_index,
        .cmp,
        .tetra_binary,
        .tetra_not,
        .tetra_from_cond,
        .tetra_holds,
        .cond_not,
        .cond_binary,
        .convert,
        .floor,
        .str_concat,
        .str_len,
        .str_substring,
        .str_view,
        .str_find,
        .str_insert,
        .str_remove,
        .str_char,
        .str_to_int,
        .str_to_float,
        .str_to_byte,
        .str_pack,
        .str_pack_move,
        .str_unpack,
        .to_string,
        .array_new,
        .array_empty,
        .array_from_fixed,
        .array_range,
        .array_get,
        .array_len,
        .array_slice,
        .array_concat,
        .array_find,
        .struct_new,
        .frame_new,
        .frame_copy,
        .field_get,
        .load,
        .global_load,
        .clone,
        .rehome,
        .arena_of,
        => true,
        else => false,
    };
}

fn removeDeadValues(alloc: Alloc, scratch: Alloc, f: *const ir.Function, record: *Record) Alloc.Error!?ir.Function {
    const used = try scratch.alloc(bool, f.values.len);
    var edit = try Edit.init(scratch, f);
    var any = false;
    var changed = true;
    while (changed) {
        changed = false;
        @memset(used, false);
        try markUses(f, used, &edit);
        for (f.blocks, 0..) |block, b| {
            for (block.insts, 0..) |inst, i| {
                if (edit.drop_inst[b][i]) continue;
                const r = inst.result orelse continue;
                if (used[@intFromEnum(r)] or !isRemovable(inst.op)) continue;
                switch (inst.op) {
                    .clone, .rehome => try record.copy(f, inst, .dead),
                    else => {},
                }
                edit.drop_inst[b][i] = true;
                changed = true;
                any = true;
            }
        }
    }
    if (!any) return null;
    // A `debug_value` names a value that is now dead: drop it with the value,
    // or `Edit.apply` keeps a use of a dropped value.
    for (f.blocks, 0..) |block, b| {
        for (block.insts, 0..) |inst, i| {
            if (edit.drop_inst[b][i]) continue;
            if (std.meta.activeTag(inst.op) != .debug_value) continue;
            if (survives(f, &edit, inst.op.debug_value.value)) continue;
            edit.drop_inst[b][i] = true;
        }
    }
    return try edit.apply(alloc, f);
}

/// Whether `v` still has a definition after `edit`: a parameter always does
/// (this pass drops none), an instruction unless it was dropped.
fn survives(f: *const ir.Function, edit: *const Edit, v: ValueId) bool {
    return switch (f.values[@intFromEnum(edit.resolve(v))].def) {
        .param => true,
        .inst => |d| !edit.drop_inst[@intFromEnum(d.block)][d.index],
    };
}

/// Mark every value an instruction or terminator kept by `edit` reads.
fn markUses(f: *const ir.Function, used: []bool, edit: *const Edit) Alloc.Error!void {
    const Mark = struct {
        used: []bool,
        fn mark(self: @This(), v: ValueId) error{}!void {
            self.used[@intFromEnum(v)] = true;
        }
    };
    const m = Mark{ .used = used };
    for (f.slots) |slot| if (slot.arena) |a| {
        used[@intFromEnum(a)] = true;
    };
    for (f.blocks, 0..) |block, b| {
        for (block.insts, 0..) |inst, i| {
            if (edit.drop_inst[b][i]) continue;
            // A debug name is not a use: a value only a debugger reads is dead.
            if (std.meta.activeTag(inst.op) == .debug_value) continue;
            ir.forEachOperand(&inst.op, m, Mark.mark) catch unreachable;
        }
        ir.forEachTermOperand(&block.term, m, Mark.mark) catch unreachable;
    }
}

// ── Arenas ──

fn dropDeadArenas(alloc: Alloc, scratch: Alloc, functions: []ir.Function, signatures: []ir.Signature, record: *Record) Alloc.Error!bool {
    // Which callees' `@caller` is dead: the greatest fixpoint. Every
    // candidate starts dead and is revived when its arena is used even with
    // the other dead ones dropped, so a recursive cycle that allocates
    // nothing — each member lending its arena only to the next — loses its
    // arenas together.
    const dead_caller = try scratch.alloc(bool, functions.len);
    for (functions, signatures, dead_caller) |*f, sig, *dead| {
        dead.* = f.callerArena() != null and (sig.by_value or !ir.isHeapType(f.ret));
    }
    const families = try scratch.alloc(Families, functions.len);
    for (functions, families) |*f, *fam| fam.* = try Families.init(scratch, f);
    var changed = true;
    while (changed) {
        changed = false;
        for (functions, families, 0..) |*f, *fam, i| {
            if (!dead_caller[i]) continue;
            fam.markUsed(f, dead_caller, signatures);
            if (!fam.used[fam.of(f.params()[f.callerArena().?])]) continue;
            dead_caller[i] = false;
            changed = true;
        }
    }

    var any = false;
    for (functions, families, 0..) |*f, *fam, i| {
        fam.markUsed(f, dead_caller, signatures);
        var edit = try Edit.init(scratch, f);
        var touched = false;
        for (f.blocks, 0..) |block, b| {
            for (block.params, 0..) |p, k| {
                if (f.typeOf(p) != .arena or fam.used[fam.of(p)]) continue;
                if (b == 0) continue; // the entry's are parameters, handled below
                edit.drop_param[b][k] = true;
                touched = true;
            }
            for (block.insts, 0..) |inst, n| {
                switch (inst.op) {
                    .scope_enter => if (!fam.used[fam.of(inst.result.?)]) {
                        try record.arenas.append(alloc, .{ .function = @enumFromInt(i), .span = inst.span, .role = arenaRole(f, inst.result.?) });
                        edit.drop_inst[b][n] = true;
                        touched = true;
                    },
                    .scope_exit => |s| if (!fam.used[fam.of(s.arena)]) {
                        edit.drop_inst[b][n] = true;
                        touched = true;
                    },
                    .scope_reset => |s| if (!fam.used[fam.of(s.arena)]) {
                        edit.drop_inst[b][n] = true;
                        touched = true;
                    },
                    .call => |c| if (dead_caller[@intFromEnum(c.callee)]) {
                        const index = signatures[@intFromEnum(c.callee)].callerArena().?;
                        const args = try alloc.alloc(ValueId, c.args.len - 1);
                        @memcpy(args[0..index], c.args[0..index]);
                        @memcpy(args[index..], c.args[index + 1 ..]);
                        edit.replace[b][n] = .{ .call = .{ .callee = c.callee, .args = args } };
                        touched = true;
                    },
                    else => {},
                }
            }
        }
        // A string slot whose arena is dropped moves out of it (`SlotInfo`).
        var slots: ?[]ir.SlotInfo = null;
        for (f.slots, 0..) |slot, k| {
            const arena = slot.arena orelse continue;
            if (slot.ty != .String or fam.used[fam.of(arena)]) continue;
            if (slots == null) slots = try alloc.dupe(ir.SlotInfo, f.slots);
            slots.?[k].arena = survivingArena(f, fam, arena);
            touched = true;
        }
        if (slots) |s| f.slots = s;
        if (dead_caller[i]) {
            try record.callers.append(alloc, @enumFromInt(i));
            edit.drop_param[0][f.callerArena().?] = true;
            touched = true;
        }
        if (!touched) continue;
        f.* = try edit.apply(alloc, f);
        any = true;
    }
    for (signatures, dead_caller) |*sig, dead| {
        if (!dead) continue;
        const index = sig.callerArena().?;
        const roles = try alloc.dupe(ir.ParamRole, try without(alloc, ir.ParamRole, sig.roles, index));
        // A `^` parameter names its arena parameter by index, which shifts
        // past the dropped one.
        for (roles) |*role| switch (role.*) {
            .alias => |*a| if (a.arena > index) {
                a.arena -= 1;
            },
            else => {},
        };
        sig.params = try without(alloc, ir.Type, sig.params, index);
        sig.roles = roles;
        if (sig.borrows.len != 0) sig.borrows = try without(alloc, bool, sig.borrows, index);
        if (sig.reads.len != 0) sig.reads = try without(alloc, bool, sig.reads, index);
    }
    return any;
}

/// The nearest arena around `arena` still used: where a string slot whose own
/// arena was dropped belongs. Null once the chain reaches an arena the
/// function was given (`@caller`, the root): no arena it opens is needed, and
/// every value the slot holds outlives them all.
fn survivingArena(f: *const ir.Function, fam: *const Families, arena: ValueId) ?ValueId {
    var at = arena;
    while (true) {
        const parent = openedIn(f, fam, at) orelse return null;
        if (fam.used[fam.of(at)]) return at;
        at = parent;
    }
}

/// The arena the family of `arena` was opened in, or null when this
/// function did not open it.
fn openedIn(f: *const ir.Function, fam: *const Families, arena: ValueId) ?ValueId {
    const family = fam.of(arena);
    for (f.blocks) |block| for (block.insts) |inst| switch (inst.op) {
        .scope_enter => |s| if (fam.of(inst.result.?) == family) return s.parent,
        else => {},
    };
    return null;
}

fn without(alloc: Alloc, comptime T: type, items: []const T, index: usize) Alloc.Error![]const T {
    const out = try alloc.alloc(T, items.len - 1);
    @memcpy(out[0..index], items[0..index]);
    @memcpy(out[index..], items[index + 1 ..]);
    return out;
}

/// The arena values of a function grouped by the arena they are: an opened
/// arena with its resets and the block parameters that carry it.
pub const Families = struct {
    parent: []u32,
    used: []bool,

    pub fn init(alloc: Alloc, f: *const ir.Function) Alloc.Error!Families {
        const parent = try alloc.alloc(u32, f.values.len);
        for (parent, 0..) |*p, i| p.* = @intCast(i);
        var self = Families{ .parent = parent, .used = try alloc.alloc(bool, f.values.len) };
        for (f.blocks) |block| {
            for (block.insts) |inst| switch (inst.op) {
                .scope_reset => |s| self.join(inst.result.?, s.arena),
                else => {},
            };
            const Join = struct {
                fam: *Families,
                f: *const ir.Function,
                fn edge(ctx: @This(), call: ir.BlockCall) error{}!void {
                    for (ctx.f.blocks[@intFromEnum(call.block)].params, call.args) |p, a| {
                        if (ctx.f.typeOf(p) == .arena) ctx.fam.join(p, a);
                    }
                }
            };
            block.term.forEachSuccessor(Join{ .fam = &self, .f = f }, Join.edge) catch unreachable;
        }
        return self;
    }

    pub fn of(self: *const Families, v: ValueId) u32 {
        var x = @intFromEnum(v);
        while (self.parent[x] != x) x = self.parent[x];
        return x;
    }

    fn join(self: *Families, a: ValueId, b: ValueId) void {
        const ra = self.of(a);
        const rb = self.of(b);
        if (ra != rb) self.parent[ra] = rb;
    }

    /// Which families an instruction names other than to open, reset or
    /// close them; an opened family that is used makes its parent used.
    fn markUsed(self: *Families, f: *const ir.Function, dead_caller: []const bool, signatures: []const ir.Signature) void {
        @memset(self.used, false);
        const Use = struct {
            fam: *Families,
            f: *const ir.Function,
            fn mark(ctx: @This(), v: ValueId) error{}!void {
                if (ctx.f.typeOf(v) == .arena) ctx.fam.used[ctx.fam.of(v)] = true;
            }
        };
        const use = Use{ .fam = self, .f = f };
        // A string slot is storage on the stack: its arena is used only by
        // what allocates in it (an append, a copy into it) or lends it.
        for (f.slots) |slot| if (slot.ty != .String) if (slot.arena) |a| use.mark(a) catch unreachable;
        for (f.blocks) |block| {
            for (block.insts) |inst| switch (inst.op) {
                .scope_enter, .scope_exit, .scope_reset, .debug_value => {},
                .call => |c| for (c.args, 0..) |a, k| {
                    const sig = signatures[@intFromEnum(c.callee)];
                    if (dead_caller[@intFromEnum(c.callee)] and k == sig.callerArena().?) continue;
                    use.mark(a) catch unreachable;
                },
                else => ir.forEachOperand(&inst.op, use, Use.mark) catch unreachable,
            };
            // Arguments carried into an arena parameter join a family; any
            // other terminator operand is a use.
            switch (block.term) {
                .@"return" => |v| if (v) |value| use.mark(value) catch unreachable,
                .branch => |br| use.mark(br.cond) catch unreachable,
                .@"switch" => |sw| use.mark(sw.operand) catch unreachable,
                .panic, .exit, .stale_narrowing => |v| use.mark(v) catch unreachable,
                .assert_fail => |a| if (a.message) |m| use.mark(m) catch unreachable,
                .jump, .@"unreachable" => {},
            }
        }
        // A used opened arena keeps the arena it was opened in.
        var changed = true;
        while (changed) {
            changed = false;
            for (f.blocks) |block| for (block.insts) |inst| switch (inst.op) {
                .scope_enter => |s| if (self.used[self.of(inst.result.?)] and !self.used[self.of(s.parent)]) {
                    self.used[self.of(s.parent)] = true;
                    changed = true;
                },
                else => {},
            };
        }
    }
};

// ── Rewriting ──

/// Edits to one function, applied all at once: instructions dropped or
/// replaced, block parameters dropped, and results aliased to another value.
pub const Edit = struct {
    alias: []ValueId,
    drop_inst: [][]bool,
    replace: [][]?ir.Op,
    drop_param: [][]bool,

    pub fn init(alloc: Alloc, f: *const ir.Function) Alloc.Error!Edit {
        const alias = try alloc.alloc(ValueId, f.values.len);
        for (alias, 0..) |*a, i| a.* = @enumFromInt(i);
        const drop_inst = try alloc.alloc([]bool, f.blocks.len);
        const replace = try alloc.alloc([]?ir.Op, f.blocks.len);
        const drop_param = try alloc.alloc([]bool, f.blocks.len);
        for (f.blocks, drop_inst, replace, drop_param) |block, *d, *r, *p| {
            d.* = try alloc.alloc(bool, block.insts.len);
            @memset(d.*, false);
            r.* = try alloc.alloc(?ir.Op, block.insts.len);
            @memset(r.*, null);
            p.* = try alloc.alloc(bool, block.params.len);
            @memset(p.*, false);
        }
        return .{ .alias = alias, .drop_inst = drop_inst, .replace = replace, .drop_param = drop_param };
    }

    fn resolve(self: *const Edit, v: ValueId) ValueId {
        var x = v;
        while (self.alias[@intFromEnum(x)] != x) x = self.alias[@intFromEnum(x)];
        return x;
    }

    /// The function with the edits made, its values numbered densely in
    /// block order.
    pub fn apply(self: *const Edit, alloc: Alloc, f: *const ir.Function) Alloc.Error!ir.Function {
        const none = std.math.maxInt(u32);
        const renumber = try alloc.alloc(u32, f.values.len);
        @memset(renumber, none);
        var values: std.ArrayListUnmanaged(ir.ValueInfo) = .empty;
        for (f.blocks, 0..) |block, b| {
            for (block.params, 0..) |p, k| {
                if (self.drop_param[b][k]) continue;
                renumber[@intFromEnum(p)] = @intCast(values.items.len);
                try values.append(alloc, f.values[@intFromEnum(p)]);
            }
            for (block.insts, 0..) |inst, n| {
                if (self.drop_inst[b][n]) continue;
                const r = inst.result orelse continue;
                renumber[@intFromEnum(r)] = @intCast(values.items.len);
                try values.append(alloc, f.values[@intFromEnum(r)]);
            }
        }

        const Map = struct {
            edit: *const Edit,
            renumber: []const u32,
            fn value(ctx: @This(), v: ValueId) error{}!ValueId {
                const n = ctx.renumber[@intFromEnum(ctx.edit.resolve(v))];
                std.debug.assert(n != std.math.maxInt(u32)); // a kept use of a dropped value
                return @enumFromInt(n);
            }
        };
        const map = Map{ .edit = self, .renumber = renumber };

        const blocks = try alloc.alloc(ir.Block, f.blocks.len);
        var roles: std.ArrayListUnmanaged(ir.ParamRole) = .empty;
        for (f.blocks, blocks, 0..) |block, *out, b| {
            var params: std.ArrayListUnmanaged(ValueId) = .empty;
            for (block.params, 0..) |p, k| {
                if (self.drop_param[b][k]) continue;
                const id = try map.value(p);
                values.items[@intFromEnum(id)].def = .{ .param = .{ .block = @enumFromInt(b), .index = @intCast(params.items.len) } };
                try params.append(alloc, id);
                if (b == 0) try roles.append(alloc, f.roles[k]);
            }
            var insts: std.ArrayListUnmanaged(ir.Inst) = .empty;
            // A dropped statement head hands its mark to the next kept
            // instruction of the same statement, so the statement keeps a
            // place a debugger stops.
            var head: ?u32 = null;
            for (block.insts, 0..) |inst, n| {
                if (self.drop_inst[b][n]) {
                    if (inst.span.is_stmt) head = inst.span.stmt;
                    continue;
                }
                const op = self.replace[b][n] orelse inst.op;
                const result: ?ValueId = if (inst.result) |r| try map.value(r) else null;
                if (result) |r| values.items[@intFromEnum(r)].def = .{ .inst = .{ .block = @enumFromInt(b), .index = @intCast(insts.items.len) } };
                try insts.append(alloc, .{ .op = try ir.mapOperands(alloc, op, map, Map.value), .result = result, .span = inheritHead(inst.span, &head) });
            }
            out.* = .{ .params = params.items, .insts = insts.items, .term = try self.terminator(alloc, f, block.term, map), .term_span = inheritHead(block.term_span, &head) };
        }

        // A role naming its arena parameter by index follows the renumbering.
        const kept = try alloc.alloc(u32, f.roles.len);
        var next: u32 = 0;
        for (f.roles, 0..) |_, k| {
            kept[k] = next;
            if (!self.drop_param[0][k]) next += 1;
        }
        for (roles.items) |*role| switch (role.*) {
            .alias => |*a| a.arena = kept[a.arena],
            else => {},
        };

        const slots = try alloc.alloc(ir.SlotInfo, f.slots.len);
        for (f.slots, slots) |slot, *out| {
            out.* = slot;
            out.arena = if (slot.arena) |a| try map.value(a) else null;
        }
        // A loop whose arena was dropped allocates nothing in it.
        const loops = try alloc.alloc(ir.LoopInfo, f.loops.len);
        for (f.loops, loops) |info, *out| {
            out.* = info;
            out.arena = if (info.arena) |a| if (renumber[@intFromEnum(self.resolve(a))] == none) null else try map.value(a) else null;
        }
        return .{ .name = f.name, .display_name = f.display_name, .span = f.span, .statements = f.statements, .roles = roles.items, .ret = f.ret, .values = values.items, .blocks = blocks, .slots = slots, .locals = f.locals, .loops = loops };
    }

    fn terminator(self: *const Edit, alloc: Alloc, f: *const ir.Function, term: ir.Terminator, map: anytype) Alloc.Error!ir.Terminator {
        const call = struct {
            fn args(edit: *const Edit, a: Alloc, fun: *const ir.Function, c: ir.BlockCall, m: anytype) Alloc.Error!ir.BlockCall {
                _ = fun;
                var out: std.ArrayListUnmanaged(ValueId) = .empty;
                for (c.args, 0..) |arg, k| {
                    if (edit.drop_param[@intFromEnum(c.block)][k]) continue;
                    try out.append(a, m.value(arg) catch unreachable);
                }
                return .{ .block = c.block, .args = out.items };
            }
        }.args;
        return switch (term) {
            .jump => |c| .{ .jump = try call(self, alloc, f, c, map) },
            .branch => |br| .{ .branch = .{ .cond = map.value(br.cond) catch unreachable, .then = try call(self, alloc, f, br.then, map), .@"else" = try call(self, alloc, f, br.@"else", map) } },
            .@"switch" => |sw| blk: {
                const cases = try alloc.alloc(ir.SwitchCase, sw.cases.len);
                for (sw.cases, cases) |c, *out| out.* = .{ .value = c.value, .target = try call(self, alloc, f, c.target, map) };
                break :blk .{ .@"switch" = .{ .operand = map.value(sw.operand) catch unreachable, .cases = cases, .default = try call(self, alloc, f, sw.default, map) } };
            },
            .@"return" => |v| .{ .@"return" = if (v) |value| map.value(value) catch unreachable else null },
            .@"unreachable" => .@"unreachable",
            .panic => |v| .{ .panic = map.value(v) catch unreachable },
            .exit => |v| .{ .exit = map.value(v) catch unreachable },
            .assert_fail => |a| .{ .assert_fail = .{ .message = if (a.message) |m| map.value(m) catch unreachable else null } },
            .stale_narrowing => |v| .{ .stale_narrowing = map.value(v) catch unreachable },
        };
    }
};

/// `span`, marked as its statement's head when the head was dropped just
/// before it. The mark is spent either way: a statement whose head was the
/// last of its instructions in the block has no other to take it.
fn inheritHead(span: ir.SrcSpan, head: *?u32) ir.SrcSpan {
    var out = span;
    if (head.*) |stmt| {
        if (span.stmt == stmt) out.is_stmt = true;
    }
    head.* = null;
    return out;
}
