const std = @import("std");
const ir = @import("../../hir/register/ir.zig");
const rt = @import("../../../runtime/doxa_rt.zig");
const FunctionEmitter = @import("../function.zig").FunctionEmitter;
const Error = @import("../function.zig").Error;
const ValueId = ir.ValueId;

// ── Text ──

/// `values`, the parts of a concatenation, as an array of `%DoxaValue`: what
/// `doxa_str_concat` and `doxa_str_append` read (`plan/strings.md`, Phase 3).
/// A string is its pointer and length; a scalar is its bits under its tag.
/// The array's address.
pub fn parts(self: *FunctionEmitter, values: []const ValueId) Error![]const u8 {
    const array_type = try std.fmt.allocPrint(self.e.alloc, "[{d} x %DoxaValue]", .{values.len});
    const array = try self.alloca(array_type);
    for (values, 0..) |v, i| {
        const name = self.name(v);
        const tag: rt.DoxaTag, const bits: []const u8, const len: []const u8 = switch (self.doxaOf(v)) {
            .String => blk: {
                const s = try self.stringParts(name);
                break :blk .{ .String, try self.tmp("ptrtoint ptr {s} to i64", .{s.ptr}), s.len };
            },
            .Int => .{ .Int, name, "0" },
            .Float => .{ .Float, try self.tmp("bitcast double {s} to i64", .{name}), "0" },
            .Byte => .{ .Byte, try self.tmp("zext i8 {s} to i64", .{name}), "0" },
            .Tetra => .{ .Tetra, try self.tmp("zext i2 {s} to i64", .{name}), "0" },
            else => unreachable, // the verifier admits only strings and scalars
        };
        const tagged = try self.tmp("insertvalue %DoxaValue {{ i32 {d}, i32 0, i64 0, i64 0 }}, i64 {s}, 2", .{ @intFromEnum(tag), bits });
        const part = try self.tmp("insertvalue %DoxaValue {s}, i64 {s}, 3", .{ tagged, len });
        const slot = try self.tmp("getelementptr inbounds {s}, ptr {s}, i64 0, i64 {d}", .{ array_type, array, i });
        try self.line("store %DoxaValue {s}, ptr {s}", .{ part, slot });
    }
    return array;
}

/// The text of a value, in arena `arena`.
pub fn toString(self: *FunctionEmitter, arena: []const u8, operand: ValueId) Error![]const u8 {
    const v = self.name(operand);
    return switch (self.doxaOf(operand)) {
        .String => v,
        .Int => self.stringCall("doxa_int_to_string", "ptr {s}, i64 {s}", .{ arena, v }),
        .Float => self.stringCall("doxa_float_to_string", "ptr {s}, double {s}", .{ arena, v }),
        .Byte => self.stringCall("doxa_byte_to_string", "ptr {s}, i64 {s}", .{ arena, try self.tmp("zext i8 {s} to i64", .{v}) }),
        .Tetra => self.stringCall("doxa_tetra_to_string", "ptr {s}, i64 {s}", .{ arena, try self.tmp("zext i2 {s} to i64", .{v}) }),
        .Nothing => self.stringCall("doxa_nothing_to_string", "ptr {s}", .{arena}),
        .Enum => |id| self.stringCall("doxa_enum_to_string", "ptr {s}, ptr {s}, i64 {s}", .{ arena, try self.e.enumDesc(id), v }),
        .Struct => self.stringCall("doxa_struct_to_string", "ptr {s}, ptr {s}", .{ arena, v }),
        .Array => |a| if (a.size != null)
            self.e.faultf("renders a fixed array; the generator converts it first", .{})
        else
            self.stringCall("doxa_array_to_string", "ptr {s}, ptr {s}, ptr {s}", .{ arena, v, try self.e.shownEnum(a.element.*) }),
        .Union, .Group => self.stringCall("doxa_value_to_string", "ptr {s}, ptr {s}", .{ arena, try self.spillValue(v) }),
        .Function => self.e.stringConstant("<function>"),
        .Unknown, .Poison => unreachable,
    };
}

/// Search short literals one byte at a time. The needle and candidate
/// are loaded at the same width, so the comparison is endian independent.
/// The last legal start is len - width, even for overlapping matches.
pub fn find(self: *FunctionEmitter, inst: *const ir.Inst, string: ValueId, needle: ValueId) Error!void {
    const a = try self.stringParts(self.name(string));
    const b = try self.stringParts(self.name(needle));
    const width = literalLength(self.f, needle) orelse 0;
    const call = "call i64 @doxa_find_str(ptr {s}, i64 {s}, ptr {s}, i64 {s})";
    const args = .{ a.ptr, a.len, b.ptr, b.len };
    if (width != 1 and width != 2) return self.def(inst, call, args);

    const prep = try self.split("find.prep");
    const loop = try self.split("find.loop");
    const step = try self.split("find.step");
    const done = try self.split("find.done");
    const from = self.label;
    const short = try self.tmp("icmp ult i64 {s}, {d}", .{ a.len, width });
    try self.line("br i1 {s}, label %{s}, label %{s}", .{ short, done, prep });
    try self.enter(prep);
    const want = try self.tmp("load i{d}, ptr {s}, align 1", .{ width * 8, b.ptr });
    const last = try self.tmp("sub nuw i64 {s}, {d}", .{ a.len, width });
    try self.line("br label %{s}", .{loop});
    try self.enter(loop);
    const next = try self.temp();
    const i = try self.tmp("phi i64 [ 0, %{s} ], [ {s}, %{s} ]", .{ prep, next, step });
    const ptr = try self.tmp("getelementptr inbounds i8, ptr {s}, i64 {s}", .{ a.ptr, i });
    const got = try self.tmp("load i{d}, ptr {s}, align 1", .{ width * 8, ptr });
    const hit = try self.tmp("icmp eq i{d} {s}, {s}", .{ width * 8, got, want });
    try self.line("br i1 {s}, label %{s}, label %{s}", .{ hit, done, step });
    try self.enter(step);
    try self.line("{s} = add nuw i64 {s}, 1", .{ next, i });
    const more = try self.tmp("icmp ult i64 {s}, {s}", .{ i, last });
    if (width == 1) {
        // Keep the runtime's vector search for distant single-byte matches.
        // Restarting at the original base keeps the offset and -1 unchanged.
        const slow = try self.split("find.slow");
        const early = try self.tmp("icmp ult i64 {s}, 8", .{next});
        const again = try self.tmp("and i1 {s}, {s}", .{ more, early });
        const miss = try self.split("find.miss");
        try self.line("br i1 {s}, label %{s}, label %{s}", .{ again, loop, miss });
        try self.enter(miss);
        try self.line("br i1 {s}, label %{s}, label %{s}", .{ more, slow, done });
        try self.enter(slow);
        const result = try self.tmp(call, args);
        try self.line("br label %{s}", .{done});
        try self.enter(done);
        return self.def(inst, "phi i64 [ -1, %{s} ], [ {s}, %{s} ], [ -1, %{s} ], [ {s}, %{s} ]", .{ from, i, loop, miss, result, slow });
    }
    try self.line("br i1 {s}, label %{s}, label %{s}", .{ more, loop, done });
    try self.enter(done);
    try self.def(inst, "phi i64 [ -1, %{s} ], [ {s}, %{s} ], [ -1, %{s} ]", .{ from, i, loop, step });
}

fn literalLength(f: *const ir.Function, v: ValueId) ?usize {
    const def = f.values[@intFromEnum(v)].def;
    if (def != .inst) return null;
    const op = f.blocks[@intFromEnum(def.inst.block)].insts[def.inst.index].op;
    return if (op == .constant and op.constant == .string) op.constant.string.len else null;
}

/// `@slice(string, start, length)` inline, exactly as `doxa_substring`: the
/// bytes from `start`, `length` long, clamped to the end; `(null, 0)` when
/// `start` or `length` is negative or `start` is not below the length. A view,
/// so nothing is allocated. The pointer is offset only on the in-range path,
/// so no out-of-bounds or `null` address is ever formed.
pub fn substring(self: *FunctionEmitter, inst: *const ir.Inst, string: ValueId, start_v: ValueId, length_v: ValueId) Error!void {
    const a = try self.stringParts(self.name(string));
    const start = self.name(start_v);
    const length = self.name(length_v);
    const start_ok = try self.tmp("icmp sge i64 {s}, 0", .{start});
    const length_ok = try self.tmp("icmp sge i64 {s}, 0", .{length});
    const below = try self.tmp("icmp ult i64 {s}, {s}", .{ start, a.len });
    const both = try self.tmp("and i1 {s}, {s}", .{ start_ok, length_ok });
    const valid = try self.tmp("and i1 {s}, {s}", .{ both, below });
    const in = try self.split("slice.in");
    const done = try self.split("slice.done");
    const from = self.label;
    try self.line("br i1 {s}, label %{s}, label %{s}", .{ valid, in, done });
    try self.enter(in);
    const at = try self.tmp("getelementptr inbounds i8, ptr {s}, i64 {s}", .{ a.ptr, start });
    // `start + length` may overflow; the room left after `start` cannot.
    const rest = try self.tmp("sub nuw i64 {s}, {s}", .{ a.len, start });
    const fits = try self.tmp("icmp ult i64 {s}, {s}", .{ length, rest });
    const take = try self.tmp("select i1 {s}, i64 {s}, i64 {s}", .{ fits, length, rest });
    try self.line("br label %{s}", .{done});
    try self.enter(done);
    const p = try self.tmp("phi ptr [ null, %{s} ], [ {s}, %{s} ]", .{ from, at, in });
    const l = try self.tmp("phi i64 [ 0, %{s} ], [ {s}, %{s} ]", .{ from, take, in });
    try self.defString(inst, try self.makeString(p, l));
}

/// `buffer` becomes `from` followed by `part`, as `doxa_str_append_string`.
/// Its common case is inline: `buffer` still holds `from` (the same length,
/// and the same pointer unless empty) and the bytes fit its spare room, so they
/// are copied in and its length moves; a part never overlaps that room, which
/// no string shows. Anything else — moving, growing, an empty part, a length
/// that overflows — and every append under memcheck, which checks the room's
/// poison, calls the runtime.
pub fn appendString(self: *FunctionEmitter, arena: []const u8, buffer: []const u8, from: FunctionEmitter.Parts, part: FunctionEmitter.Parts) Error!void {
    const call = "call void @doxa_str_append_string(ptr {s}, ptr {s}, ptr {s}, i64 {s}, ptr {s}, i64 {s})";
    const call_args = .{ arena, buffer, from.ptr, from.len, part.ptr, part.len };
    if (self.e.instrument.memcheck) return self.line(call, call_args);
    const buf_ptr = try self.tmp("load ptr, ptr {s}", .{buffer});
    const len_slot = try self.tmp("getelementptr inbounds %DoxaStringBuffer, ptr {s}, i32 0, i32 1", .{buffer});
    const buf_len = try self.tmp("load i64, ptr {s}", .{len_slot});
    const cap_slot = try self.tmp("getelementptr inbounds %DoxaStringBuffer, ptr {s}, i32 0, i32 2", .{buffer});
    const buf_cap = try self.tmp("load i64, ptr {s}", .{cap_slot});
    const same_len = try self.tmp("icmp eq i64 {s}, {s}", .{ buf_len, from.len });
    const from_empty = try self.tmp("icmp eq i64 {s}, 0", .{from.len});
    const same_ptr = try self.tmp("icmp eq ptr {s}, {s}", .{ buf_ptr, from.ptr });
    const same_bytes = try self.tmp("or i1 {s}, {s}", .{ from_empty, same_ptr });
    const holds = try self.tmp("and i1 {s}, {s}", .{ same_len, same_bytes });
    const sum = try self.tmp("call {{ i64, i1 }} @llvm.uadd.with.overflow.i64(i64 {s}, i64 {s})", .{ from.len, part.len });
    const total = try self.tmp("extractvalue {{ i64, i1 }} {s}, 0", .{sum});
    const overflows = try self.tmp("extractvalue {{ i64, i1 }} {s}, 1", .{sum});
    const fits = try self.tmp("icmp ule i64 {s}, {s}", .{ total, buf_cap });
    const some = try self.tmp("icmp ne i64 {s}, 0", .{part.len});
    const room = try self.tmp("and i1 {s}, {s}", .{ fits, some });
    const in_place = try self.tmp("and i1 {s}, {s}", .{ holds, room });
    const fast = try self.tmp("select i1 {s}, i1 false, i1 {s}", .{ overflows, in_place });
    const copy = try self.split("append.copy");
    const slow = try self.split("append.slow");
    const done = try self.split("append.done");
    try self.line("br i1 {s}, label %{s}, label %{s}", .{ fast, copy, slow });
    try self.enter(copy);
    const at = try self.tmp("getelementptr inbounds i8, ptr {s}, i64 {s}", .{ buf_ptr, from.len });
    try copyBytes(self, at, part.ptr, part.len);
    try self.line("store i64 {s}, ptr {s}", .{ total, len_slot });
    try self.line("br label %{s}", .{done});
    try self.enter(slow);
    try self.line(call, call_args);
    try self.line("br label %{s}", .{done});
    try self.enter(done);
}

/// Copy `len` bytes, at least one, from `src` to `dst`, which do not overlap.
/// Up to 16 bytes are moved by two possibly overlapping loads and stores of
/// one width — no call for the short pieces strings are mostly built from —
/// and more by `memcpy`.
fn copyBytes(self: *FunctionEmitter, dst: []const u8, src: []const u8, len: []const u8) Error!void {
    const wide = try self.split("copy.wide");
    const eight = try self.split("copy.8");
    const big = try self.split("copy.big");
    const narrow = try self.split("copy.narrow");
    const four = try self.split("copy.4");
    const small = try self.split("copy.1");
    const done = try self.split("copy.done");
    try self.line("br i1 {s}, label %{s}, label %{s}", .{ try self.tmp("icmp uge i64 {s}, 8", .{len}), wide, narrow });
    try self.enter(wide);
    try self.line("br i1 {s}, label %{s}, label %{s}", .{ try self.tmp("icmp ule i64 {s}, 16", .{len}), eight, big });
    try self.enter(eight);
    try copyEnds(self, dst, src, len, "i64", 8);
    try self.line("br label %{s}", .{done});
    try self.enter(big);
    try self.line("call void @llvm.memcpy.p0.p0.i64(ptr {s}, ptr {s}, i64 {s}, i1 false)", .{ dst, src, len });
    try self.line("br label %{s}", .{done});
    try self.enter(narrow);
    try self.line("br i1 {s}, label %{s}, label %{s}", .{ try self.tmp("icmp uge i64 {s}, 4", .{len}), four, small });
    try self.enter(four);
    try copyEnds(self, dst, src, len, "i32", 4);
    try self.line("br label %{s}", .{done});
    // One to three bytes: the first, the middle and the last cover them.
    try self.enter(small);
    const mid = try self.tmp("lshr i64 {s}, 1", .{len});
    const last = try self.tmp("sub nuw i64 {s}, 1", .{len});
    const s_mid = try self.tmp("getelementptr inbounds i8, ptr {s}, i64 {s}", .{ src, mid });
    const s_last = try self.tmp("getelementptr inbounds i8, ptr {s}, i64 {s}", .{ src, last });
    const b0 = try self.tmp("load i8, ptr {s}, align 1", .{src});
    const b1 = try self.tmp("load i8, ptr {s}, align 1", .{s_mid});
    const b2 = try self.tmp("load i8, ptr {s}, align 1", .{s_last});
    const d_mid = try self.tmp("getelementptr inbounds i8, ptr {s}, i64 {s}", .{ dst, mid });
    const d_last = try self.tmp("getelementptr inbounds i8, ptr {s}, i64 {s}", .{ dst, last });
    try self.line("store i8 {s}, ptr {s}, align 1", .{ b0, dst });
    try self.line("store i8 {s}, ptr {s}, align 1", .{ b1, d_mid });
    try self.line("store i8 {s}, ptr {s}, align 1", .{ b2, d_last });
    try self.line("br label %{s}", .{done});
    try self.enter(done);
}

/// Copy `len` bytes, `width` <= `len` <= 2 * `width`, as the `width` bytes at
/// each end.
fn copyEnds(self: *FunctionEmitter, dst: []const u8, src: []const u8, len: []const u8, ty: []const u8, width: u32) Error!void {
    const tail = try self.tmp("sub nuw i64 {s}, {d}", .{ len, width });
    const s_tail = try self.tmp("getelementptr inbounds i8, ptr {s}, i64 {s}", .{ src, tail });
    const head = try self.tmp("load {s}, ptr {s}, align 1", .{ ty, src });
    const end = try self.tmp("load {s}, ptr {s}, align 1", .{ ty, s_tail });
    const d_tail = try self.tmp("getelementptr inbounds i8, ptr {s}, i64 {s}", .{ dst, tail });
    try self.line("store {s} {s}, ptr {s}, align 1", .{ ty, head, dst });
    try self.line("store {s} {s}, ptr {s}, align 1", .{ ty, end, d_tail });
}
