const std = @import("std");
const ir = @import("../../hir/register/ir.zig");
const rt = @import("../../../runtime/doxa_rt.zig");
const layout = @import("../layout.zig");
const structs = @import("structs.zig");
const boxes = @import("boxes.zig");
const numbers = @import("numbers.zig");
const FunctionEmitter = @import("../function.zig").FunctionEmitter;
const Error = @import("../function.zig").Error;
const HIRType = ir.HIRType;
const ValueId = ir.ValueId;

// ── Calls ──

pub fn callDoxa(self: *FunctionEmitter, inst: *const ir.Inst, callee: ir.FunctionId, args: []const ValueId) Error!void {
    const sig = self.e.module.program.functions[@intFromEnum(callee)];
    var text: std.ArrayListUnmanaged(u8) = .empty;
    for (args, 0..) |a, i| {
        if (i != 0) try text.appendSlice(self.e.alloc, ", ");
        try text.print(self.e.alloc, "{s} {s}", .{ layout.llvmType(self.typeOf(a)), self.name(a) });
    }
    // With debug info, the call into the entry goes through
    // `__doxa_enter`, where a backtrace ends (`Emitter.emitEnter`).
    const enters = self.e.backtraces() and self.id == self.e.module.init and callee == self.e.module.entry;
    const symbol = if (enters) "@__doxa_enter" else try self.e.functionSymbol(callee);
    const ret = try self.e.returnType(callee);
    if (inst.result == null) {
        try self.line("call {s} {s}({s}) nomerge", .{ ret, symbol, text.items });
    } else if (sig.by_value) {
        try structs.frameResult(self, inst, try self.tmp("call {s} {s}({s}) nomerge", .{ ret, symbol, text.items }));
    } else {
        try self.def(inst, "call {s} {s}({s}) nomerge", .{ ret, symbol, text.items });
    }
}

pub fn callZig(self: *FunctionEmitter, inst: *const ir.Inst, callee: ir.ZigFunctionId, args: []const ValueId) Error!void {
    const sig = self.e.module.program.zig_functions[@intFromEnum(callee)];
    const symbol = try std.fmt.allocPrint(self.e.alloc, "@{s}", .{self.e.module.program.zig_function_names[@intFromEnum(callee)]});
    var text: std.ArrayListUnmanaged(u8) = .empty;
    const outer = self.zig_loans;
    self.zig_loans = .empty;
    defer self.zig_loans = outer;
    for (args, sig.roles) |a, role| {
        const arg = if (role == .caller_arena)
            try std.fmt.allocPrint(self.e.alloc, "ptr {s}", .{self.name(a)})
        else
            try zigArg(self, self.doxaOf(a), self.name(a));
        try joinArg(self, &text, arg);
    }
    const sep = if (text.items.len == 0) "" else ", ";
    switch (sig.ret) {
        .Nothing => try self.line("call void {s}({s})", .{ symbol, text.items }),
        .Struct => |id| {
            var slots: std.ArrayListUnmanaged(LeafSlot) = .empty;
            try leafSlots(self, id, &slots);
            try self.line("call void {s}({s}{s}{s})", .{ symbol, text.items, sep, try leafArgs(self, slots.items) });
            var cursor: usize = 0;
            self.names[@intFromEnum(inst.result.?)] = try zigStruct(self, callerArena(self, args, sig.roles), id, slots.items, &cursor);
        },
        .String => {
            const slots = try self.stringSlots();
            try self.line("call void {s}({s}{s}ptr {s}, ptr {s})", .{ symbol, text.items, sep, slots.ptr, slots.len });
            self.names[@intFromEnum(inst.result.?)] = try self.loadString(slots.ptr, slots.len);
        },
        .Tetra => {
            const b = try self.tmp("call i1 {s}({s})", .{ symbol, text.items });
            try self.def(inst, "zext i1 {s} to i2", .{b});
        },
        .Union => try fallibleZig(self, inst, symbol, text.items, sig, args),
        else => {
            try self.def(inst, "call {s} {s}({s})", .{ layout.doxaType(sig.ret), symbol, text.items });
            try numbers.zigFinite(self, sig.ret, self.name(inst.result.?));
        },
    }
    for (self.zig_loans.items) |loan| {
        const after = try self.tmp("call i64 {s}", .{loan.hash});
        try self.line("call void @doxa_check_unwritten(i64 {s}, i64 {s}, ptr {s})", .{ loan.before, after, try self.e.faultSite(.zig_wrote_argument, self.span) });
    }
}

/// Under `--instrument=memcheck`, a string or an array passed to Zig, which
/// must come back as it was: `hash` is the call that hashes it.
pub const ZigLoan = struct { hash: []const u8, before: []const u8 };

fn watch(self: *FunctionEmitter, comptime hash: []const u8, args: anytype) Error!void {
    if (!self.e.instrument.memcheck) return;
    const text = try std.fmt.allocPrint(self.e.alloc, hash, args);
    try self.zig_loans.append(self.e.alloc, .{ .hash = text, .before = try self.tmp("call i64 {s}", .{text}) });
}

/// One argument of a Zig call, as the bridge's parameters take it. A struct
/// with no fields is no argument at all.
fn zigArg(self: *FunctionEmitter, t: HIRType, v: []const u8) Error![]const u8 {
    return switch (t) {
        .String => blk: {
            const s = try self.stringParts(v);
            try watch(self, "@doxa_hash_string(ptr {s}, i64 {s})", .{ s.ptr, s.len });
            break :blk std.fmt.allocPrint(self.e.alloc, "ptr {s}, i64 {s}", .{ s.ptr, s.len });
        },
        // A tetra crosses as a Zig `bool`: true when it holds.
        .Tetra => blk: {
            const hi = try self.tmp("lshr i2 {s}, 1", .{v});
            const differ = try self.tmp("xor i2 {s}, {s}", .{ hi, v });
            break :blk std.fmt.allocPrint(self.e.alloc, "i1 {s}", .{try self.tmp("trunc i2 {s} to i1", .{differ})});
        },
        .Struct => |id| structLeafArgs(self, v, id),
        .Array => blk: {
            try watch(self, "@doxa_hash_array(ptr {s})", .{v});
            break :blk std.fmt.allocPrint(self.e.alloc, "ptr {s}", .{v});
        },
        else => std.fmt.allocPrint(self.e.alloc, "{s} {s}", .{ layout.doxaType(t), v }),
    };
}

fn joinArg(self: *FunctionEmitter, text: *std.ArrayListUnmanaged(u8), arg: []const u8) Error!void {
    if (arg.len == 0) return;
    if (text.items.len != 0) try text.appendSlice(self.e.alloc, ", ");
    try text.appendSlice(self.e.alloc, arg);
}

// ── Structs crossing into Zig ──
//
// A struct argument crosses as its leaf fields (a nested struct's fields in
// turn, depth-first in declaration order), one bridge argument each, the
// order `inline_zig.appendStructParam` declares them in. Each is read as a
// field read reads it, so the struct's layout stays the emitter's alone.

fn structLeafArgs(self: *FunctionEmitter, object: []const u8, id: ir.StructId) Error![]const u8 {
    var text: std.ArrayListUnmanaged(u8) = .empty;
    for (self.e.layout.struct_fields[id], 0..) |t, i| switch (t) {
        .Int, .Float, .Byte, .Tetra, .String, .Enum, .Array, .Struct => {
            try joinArg(self, &text, try zigArg(self, t, try structs.fieldValue(self, object, id, @intCast(i))));
        },
        else => return self.e.faultf("a {s} field cannot cross into Zig", .{@tagName(t)}),
    };
    return text.items;
}

// ── Structs crossing from Zig ──
//
// A Zig function returning a struct hands back each leaf field (a nested
// struct's fields in turn, depth-first in declaration order) through an
// out-parameter of its own, the order `inline_zig.appendStructLeaves` writes
// them in. The struct is built here, the way a struct literal is, so its
// layout stays the emitter's alone.

/// The slot a leaf comes back through: a string's is a `(ptr, len)` pair.
const LeafSlot = struct { at: []const u8, len: ?[]const u8 = null };

fn leafSlots(self: *FunctionEmitter, id: ir.StructId, slots: *std.ArrayListUnmanaged(LeafSlot)) Error!void {
    for (self.e.layout.struct_fields[id]) |t| switch (t) {
        .Struct => |inner| try leafSlots(self, inner, slots),
        .String => try slots.append(self.e.alloc, .{ .at = try self.alloca("ptr"), .len = try self.alloca("i64") }),
        // A tetra comes back as a Zig `bool`, a byte in memory.
        .Byte, .Tetra => try slots.append(self.e.alloc, .{ .at = try self.alloca("i8") }),
        .Float => try slots.append(self.e.alloc, .{ .at = try self.alloca("double") }),
        .Array => try slots.append(self.e.alloc, .{ .at = try self.alloca("ptr") }),
        .Int, .Enum => try slots.append(self.e.alloc, .{ .at = try self.alloca("i64") }),
        else => return self.e.faultf("a {s} field cannot cross from Zig", .{@tagName(t)}),
    };
}

fn leafArgs(self: *FunctionEmitter, slots: []const LeafSlot) Error![]const u8 {
    var text: std.ArrayListUnmanaged(u8) = .empty;
    for (slots, 0..) |slot, i| {
        if (i != 0) try text.appendSlice(self.e.alloc, ", ");
        try text.print(self.e.alloc, "ptr {s}", .{slot.at});
        if (slot.len) |len| try text.print(self.e.alloc, ", ptr {s}", .{len});
    }
    return text.items;
}

/// The arena a Zig call builds its heap result in: the hidden first argument
/// (`inline_zig.takesArena`), which every struct result takes.
fn callerArena(self: *FunctionEmitter, args: []const ValueId, roles: []const ir.ParamRole) []const u8 {
    for (args, roles) |a, role| {
        if (role == .caller_arena) return self.name(a);
    }
    unreachable;
}

/// The struct `id` in `arena`, its fields read from `slots` from `cursor` on.
fn zigStruct(self: *FunctionEmitter, arena: []const u8, id: ir.StructId, slots: []const LeafSlot, cursor: *usize) Error![]const u8 {
    const object = try structs.newStruct(self, arena, id);
    for (self.e.layout.struct_fields[id], 0..) |t, i| {
        const v = switch (t) {
            .Struct => |inner| try zigStruct(self, arena, inner, slots, cursor),
            else => blk: {
                const slot = slots[cursor.*];
                cursor.* += 1;
                break :blk switch (t) {
                    .String => try self.loadString(slot.at, slot.len.?),
                    .Tetra => try self.tmp("zext i1 {s} to i2", .{try self.tmp("trunc i8 {s} to i1", .{try self.tmp("load i8, ptr {s}", .{slot.at})})}),
                    else => loaded: {
                        const loaded = try self.tmp("load {s}, ptr {s}", .{ layout.doxaType(t), slot.at });
                        try numbers.zigFinite(self, t, loaded);
                        break :loaded loaded;
                    },
                };
            },
        };
        try structs.storeField(self, object, arena, id, @intCast(i), t, v);
    }
    return object;
}

/// A fallible Zig call (`DoxaError_<path>!<payload>`): the wrapper
/// returns -1 on success, else the error's variant, and writes a payload
/// through out-parameters. The result is the union, boxed either way. An error
/// that is a struct is built here, of that variant and the Zig error's name.
pub fn fallibleZig(self: *FunctionEmitter, inst: *const ir.Inst, symbol: []const u8, args: []const u8, sig: ir.Signature, values: []const ValueId) Error!void {
    const result_type = sig.ret;
    var error_index: u32 = 0;
    var payload_index: u32 = 0;
    var payload: HIRType = .Nothing;
    for (try self.e.boxMembers(result_type), 0..) |m, i| {
        if (m.eql(sig.zig_error.?)) error_index = @intCast(i) else {
            payload_index = @intCast(i);
            payload = m;
        }
    }
    const sep = if (args.len == 0) "" else ", ";
    // The name comes back through a last pair of out-parameters. Such a call
    // passes the arena, so `args` always precedes them.
    var name_slot: LeafSlot = undefined;
    var tail: []const u8 = "";
    if (sig.zig_error.? == .Struct) {
        name_slot = .{ .at = try self.alloca("ptr"), .len = try self.alloca("i64") };
        tail = try std.fmt.allocPrint(self.e.alloc, ", {s}", .{try leafArgs(self, &.{name_slot})});
    }
    var word: []const u8 = "0";
    var len: []const u8 = "0";
    const raw = switch (payload) {
        .Nothing => try self.tmp("call i64 {s}({s}{s})", .{ symbol, args, tail }),
        .String => blk: {
            const slots = try self.stringSlots();
            try self.line("store ptr null, ptr {s}", .{slots.ptr});
            try self.line("store i64 0, ptr {s}", .{slots.len});
            const r = try self.tmp("call i64 {s}({s}{s}ptr {s}, ptr {s}{s})", .{ symbol, args, sep, slots.ptr, slots.len, tail });
            word = try self.tmp("ptrtoint ptr {s} to i64", .{try self.tmp("load ptr, ptr {s}", .{slots.ptr})});
            len = try self.tmp("load i64, ptr {s}", .{slots.len});
            break :blk r;
        },
        .Array => blk: {
            const slot = try self.alloca("ptr");
            try self.line("store ptr null, ptr {s}", .{slot});
            const r = try self.tmp("call i64 {s}({s}{s}ptr {s}{s})", .{ symbol, args, sep, slot, tail });
            const array = try self.tmp("load ptr, ptr {s}", .{slot});
            try numbers.zigFinite(self, payload, array);
            word = try self.tmp("ptrtoint ptr {s} to i64", .{array});
            break :blk r;
        },
        .Int, .Enum, .Float, .Byte, .Tetra => blk: {
            const stored = switch (payload) {
                .Float => "double",
                // A tetra comes back as a Zig `bool`, a byte in memory.
                .Byte, .Tetra => "i8",
                else => "i64",
            };
            const slot = try self.alloca(stored);
            // A failed call leaves the slot unwritten.
            try self.line("store {s} {s}, ptr {s}", .{ stored, if (payload == .Float) "0.0" else "0", slot });
            const r = try self.tmp("call i64 {s}({s}{s}ptr {s}{s})", .{ symbol, args, sep, slot, tail });
            const loaded = try self.tmp("load {s}, ptr {s}", .{ stored, slot });
            try numbers.zigFinite(self, payload, loaded);
            const v = if (payload == .Tetra) try self.tmp("zext i1 {s} to i2", .{try self.tmp("trunc i8 {s} to i1", .{loaded})}) else loaded;
            word = (try boxes.payloadWords(self, v, payload)).bits;
            break :blk r;
        },
        // The struct is built only on success: a failed call leaves its
        // leaves unwritten, and builds nothing in the caller's arena.
        .Struct => |id| blk: {
            var slots: std.ArrayListUnmanaged(LeafSlot) = .empty;
            try leafSlots(self, id, &slots);
            const r = try self.tmp("call i64 {s}({s}{s}{s}{s})", .{ symbol, args, sep, try leafArgs(self, slots.items), tail });
            const ok = try self.tmp("icmp eq i64 {s}, -1", .{r});
            const failed_from = self.label;
            const build = try self.split("zig.struct");
            const join = try self.split("zig.joined");
            try self.line("br i1 {s}, label %{s}, label %{s}", .{ ok, build, join });
            try self.enter(build);
            var cursor: usize = 0;
            const object = try zigStruct(self, callerArena(self, values, sig.roles), id, slots.items, &cursor);
            const bits = try self.tmp("ptrtoint ptr {s} to i64", .{object});
            const built_from = self.label;
            try self.line("br label %{s}", .{join});
            try self.enter(join);
            word = try self.tmp("phi i64 [ {s}, %{s} ], [ 0, %{s} ]", .{ bits, built_from, failed_from });
            break :blk r;
        },
        else => return self.e.faultf("a fallible Zig call has an unsupported {s} payload", .{@tagName(payload)}),
    };
    const header = try self.e.boxHeader(result_type);
    const failed = try self.tmp("icmp ne i64 {s}, -1", .{raw});
    const failure = switch (sig.zig_error.?) {
        // Built only on failure, as a struct payload is only on success.
        .Struct => |id| blk: {
            const succeeded_from = self.label;
            const build = try self.split("zig.error");
            const join = try self.split("zig.returned");
            try self.line("br i1 {s}, label %{s}, label %{s}", .{ failed, build, join });
            try self.enter(build);
            const arena = callerArena(self, values, sig.roles);
            const object = try structs.newStruct(self, arena, id);
            const fields = self.e.layout.struct_fields[id];
            try structs.storeField(self, object, arena, id, 0, fields[0], raw);
            try structs.storeField(self, object, arena, id, 1, fields[1], try self.loadString(name_slot.at, name_slot.len.?));
            const bits = try self.tmp("ptrtoint ptr {s} to i64", .{object});
            const built_from = self.label;
            try self.line("br label %{s}", .{join});
            try self.enter(join);
            break :blk try self.tmp("phi i64 [ {s}, %{s} ], [ 0, %{s} ]", .{ bits, built_from, succeeded_from });
        },
        else => raw,
    };
    const tag = try self.tmp("select i1 {s}, i32 {d}, i32 {d}", .{ failed, @intFromEnum(layout.valueTag(sig.zig_error.?)), @intFromEnum(layout.valueTag(payload)) });
    const reserved = try self.tmp("select i1 {s}, i32 {d}, i32 {d}", .{ failed, header | error_index, header | payload_index });
    const bits = try self.tmp("select i1 {s}, i64 {s}, i64 {s}", .{ failed, failure, word });
    const length = try self.tmp("select i1 {s}, i64 0, i64 {s}", .{ failed, len });
    const v0 = try self.tmp("insertvalue %DoxaValue undef, i32 {s}, 0", .{tag});
    const v1 = try self.tmp("insertvalue %DoxaValue {s}, i32 {s}, 1", .{ v0, reserved });
    const v2 = try self.tmp("insertvalue %DoxaValue {s}, i64 {s}, 2", .{ v1, bits });
    try self.def(inst, "insertvalue %DoxaValue {s}, i64 {s}, 3", .{ v2, length });
}
