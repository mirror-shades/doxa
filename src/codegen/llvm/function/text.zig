const std = @import("std");
const ir = @import("../../hir/register/ir.zig");
const rt = @import("../../../runtime/doxa_rt.zig");
const arrays = @import("arrays.zig");
const FunctionEmitter = @import("../function.zig").FunctionEmitter;
const Error = @import("../function.zig").Error;
const ValueId = ir.ValueId;

// ── Text ──

/// `values`, the parts of a concatenation, as an array of `%DoxaValue`: what
/// `doxa_str_concat` and `doxa_str_append` read.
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
    if (width == 1 and !self.e.target.big_endian) return findByte(self, inst, a, b);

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

/// `find` of a one-byte literal on a little-endian target. The first eight
/// bytes are tested at once, a shorter string byte by byte, and the runtime's
/// vector search takes over when they hold no match.
///
/// `x` is the word xor the needle in every byte, so a match is a zero byte.
/// `(x - 0x01…) & ~x & 0x80…` marks each zero byte. A borrow can mark a byte
/// after one as well, never before it, so the lowest mark is the first match.
fn findByte(self: *FunctionEmitter, inst: *const ir.Inst, a: FunctionEmitter.Parts, b: FunctionEmitter.Parts) Error!void {
    const ones: i64 = 0x0101010101010101;
    const highs: i64 = @bitCast(@as(u64, 0x8080808080808080));
    const word = try self.split("find.word");
    const hit = try self.split("find.hit");
    const miss = try self.split("find.miss");
    const slow = try self.split("find.slow");
    const short = try self.split("find.short");
    const loop = try self.split("find.loop");
    const step = try self.split("find.step");
    const done = try self.split("find.done");
    try self.line("br i1 {s}, label %{s}, label %{s}", .{ try self.tmp("icmp uge i64 {s}, 8", .{a.len}), word, short });

    try self.enter(word);
    const want = try self.tmp("zext i8 {s} to i64", .{try self.tmp("load i8, ptr {s}, align 1", .{b.ptr})});
    const every = try self.tmp("mul i64 {s}, {d}", .{ want, ones });
    const x = try self.tmp("xor i64 {s}, {s}", .{ try self.tmp("load i64, ptr {s}, align 1", .{a.ptr}), every });
    const less = try self.tmp("sub i64 {s}, {d}", .{ x, ones });
    const zeros = try self.tmp("and i64 {s}, {s}", .{ less, try self.tmp("xor i64 {s}, -1", .{x}) });
    const marks = try self.tmp("and i64 {s}, {d}", .{ zeros, highs });
    try self.line("br i1 {s}, label %{s}, label %{s}", .{ try self.tmp("icmp ne i64 {s}, 0", .{marks}), hit, miss });
    try self.enter(hit);
    const bit = try self.tmp("call i64 @llvm.cttz.i64(i64 {s}, i1 true)", .{marks});
    const at = try self.tmp("lshr i64 {s}, 3", .{bit});
    try self.line("br label %{s}", .{done});
    try self.enter(miss);
    try self.line("br i1 {s}, label %{s}, label %{s}", .{ try self.tmp("icmp ugt i64 {s}, 8", .{a.len}), slow, done });
    try self.enter(slow);
    // From the start again, which keeps the offset and the -1 as they are.
    const far = try self.tmp("call i64 @doxa_find_str(ptr {s}, i64 {s}, ptr {s}, i64 {s})", .{ a.ptr, a.len, b.ptr, b.len });
    try self.line("br label %{s}", .{done});

    try self.enter(short);
    try self.line("br label %{s}", .{loop});
    try self.enter(loop);
    const next = try self.temp();
    const i = try self.tmp("phi i64 [ 0, %{s} ], [ {s}, %{s} ]", .{ short, next, step });
    const body = try self.split("find.byte");
    try self.line("br i1 {s}, label %{s}, label %{s}", .{ try self.tmp("icmp ult i64 {s}, {s}", .{ i, a.len }), body, done });
    try self.enter(body);
    const got = try self.tmp("load i8, ptr {s}, align 1", .{try self.tmp("getelementptr inbounds i8, ptr {s}, i64 {s}", .{ a.ptr, i })});
    const same = try self.tmp("icmp eq i8 {s}, {s}", .{ got, try self.tmp("load i8, ptr {s}, align 1", .{b.ptr}) });
    try self.line("br i1 {s}, label %{s}, label %{s}", .{ same, done, step });
    try self.enter(step);
    try self.line("{s} = add nuw i64 {s}, 1", .{ next, i });
    try self.line("br label %{s}", .{loop});

    try self.enter(done);
    try self.def(inst, "phi i64 [ {s}, %{s} ], [ -1, %{s} ], [ {s}, %{s} ], [ -1, %{s} ], [ {s}, %{s} ]", .{ at, hit, miss, far, slow, loop, i, body });
}

fn literalLength(f: *const ir.Function, v: ValueId) ?usize {
    const def = f.values[@intFromEnum(v)].def;
    if (def != .inst) return null;
    const op = f.blocks[@intFromEnum(def.inst.block)].insts[def.inst.index].op;
    return if (op == .constant and op.constant == .string) op.constant.string.len else null;
}

/// `@slice(string, start, length)`: a view of the `length` bytes from `start`,
/// behind one check that the range lies in the string (`arrays.rangeCheck`).
pub fn substring(self: *FunctionEmitter, inst: *const ir.Inst, string: ValueId, start_v: ValueId, length_v: ValueId, pop: bool) Error!void {
    const a = try self.stringParts(self.name(string));
    const start = self.name(start_v);
    const length = self.name(length_v);
    try arrays.rangeCheck(self, start, length, a.len, if (pop) .pop_empty_string else .index_out_of_bounds);
    const at = try self.tmp("getelementptr inbounds i8, ptr {s}, i64 {s}", .{ a.ptr, start });
    try self.defString(inst, try self.makeString(at, length));
}

/// `buffer` becomes `from` followed by `part`, as `doxa_str_append_string`.
/// Its common case is inline: `buffer` still holds `from` (the same length,
/// and the same pointer unless empty) and the bytes fit its spare room, so they
/// are copied in and its length moves; a part never overlaps that room, which
/// no string shows. Anything else — moving, growing, an empty part, a length
/// that overflows — and every append under memcheck, which checks the room's
/// poison, calls the runtime. The inline path gives the runtime a copy of
/// `buffer`: a call that took its own address would make LLVM reload the length
/// on every append.
pub fn appendString(self: *FunctionEmitter, arena: []const u8, buffer: []const u8, from: FunctionEmitter.Parts, part: FunctionEmitter.Parts) Error!void {
    const call = "call void @doxa_str_append_string(ptr {s}, ptr {s}, ptr {s}, i64 {s}, ptr {s}, i64 {s})";
    if (self.e.instrument.memcheck) return self.line(call, .{ arena, buffer, from.ptr, from.len, part.ptr, part.len });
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
    const moved = try self.alloca("%DoxaStringBuffer");
    try self.line("store %DoxaStringBuffer {s}, ptr {s}", .{ try self.tmp("load %DoxaStringBuffer, ptr {s}", .{buffer}), moved });
    try self.line(call, .{ arena, moved, from.ptr, from.len, part.ptr, part.len });
    try self.line("store %DoxaStringBuffer {s}, ptr {s}", .{ try self.tmp("load %DoxaStringBuffer, ptr {s}", .{moved}), buffer });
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
