//! Strings: the `DoxaString` helpers and the exported string operations.

const std = @import("std");
const scope_arena = @import("scope_arena.zig");
const abi = @import("abi.zig");
const instrument = @import("instrument.zig");
const fault = @import("fault.zig");
const numbers = @import("numbers.zig");

const Scope = scope_arena.Scope;
const DoxaString = abi.DoxaString;
const DoxaStringBuffer = abi.DoxaStringBuffer;

pub fn allocDoxaString(scope: *Scope, bytes: []const u8) DoxaString {
    if (bytes.len == 0) return .{ .ptr = null, .len = 0 };
    const buf = scope_arena.allocSlice(scope, u8, bytes.len);
    @memcpy(buf, bytes);
    return .{ .ptr = buf.ptr, .len = bytes.len };
}

pub fn sliceFromDoxaString(s: DoxaString) []const u8 {
    if (s.ptr) |p| return p[0..@intCast(s.len)];
    return "";
}

pub export fn doxa_str_eq(a_ptr: ?[*]const u8, a_len: u64, b_ptr: ?[*]const u8, b_len: u64) callconv(.c) bool {
    const a = sliceFromDoxaString(.{ .ptr = a_ptr, .len = a_len });
    const b = sliceFromDoxaString(.{ .ptr = b_ptr, .len = b_len });
    return std.mem.eql(u8, a, b);
}

/// The order of two strings: -1, 0 or 1 as `a` sorts before, with or after
/// `b`. Byte-wise lexicographic, which for UTF-8 is Unicode scalar order.
pub export fn doxa_str_cmp(a_ptr: ?[*]const u8, a_len: u64, b_ptr: ?[*]const u8, b_len: u64) callconv(.c) i32 {
    const a = sliceFromDoxaString(.{ .ptr = a_ptr, .len = a_len });
    const b = sliceFromDoxaString(.{ .ptr = b_ptr, .len = b_len });
    return switch (std.mem.order(u8, a, b)) {
        .lt => -1,
        .eq => 0,
        .gt => 1,
    };
}

/// A concatenation's part: a string's bytes, or
/// the text of an int, a float, a byte or a tetra, formatted into `scratch`
/// exactly as `to_string` formats it.
fn partText(part: *const abi.DoxaValue, scratch: *numbers.Scratch) []const u8 {
    return switch (@as(abi.DoxaTag, @enumFromInt(part.tag))) {
        .String => sliceFromDoxaString(.{ .ptr = @ptrFromInt(@as(usize, @bitCast(part.payload_bits))), .len = @intCast(part.payload_len) }),
        .Int => numbers.intText(scratch, part.payload_bits),
        .Float => numbers.formatFloat(scratch, @bitCast(part.payload_bits)),
        .Byte => numbers.byteText(scratch, @truncate(@as(u64, @bitCast(part.payload_bits)))),
        .Tetra => numbers.tetraName(@truncate(@as(u64, @bitCast(part.payload_bits)))),
        else => unreachable, // lowering passes only strings and scalars
    };
}

/// The text of a concatenation's parts, made before its room is, so that a
/// number is formatted once and not again to be written.
const PartTexts = struct {
    /// The numbers' text. A string's text stays where it is.
    room: [1024]u8,
    texts: [16][]const u8,
    count: usize,

    /// The length of `parts`' text, or null when there are too many parts or
    /// their numbers may not fit: `partsLen` and `writeParts` serve those.
    fn fill(self: *PartTexts, parts: []const abi.DoxaValue) ?usize {
        if (parts.len > self.texts.len) return null;
        var used: usize = 0;
        var total: usize = 0;
        for (parts, self.texts[0..parts.len]) |*part, *text| {
            if (self.room.len - used < numbers.max_float_text_len) return null;
            text.* = partText(part, self.room[used..][0..numbers.max_float_text_len]);
            // An int's text ends at `max_int_text_len`; any other starts at `used`.
            if (part.tag != @intFromEnum(abi.DoxaTag.String)) used += @max(text.len, numbers.max_int_text_len);
            total += text.len;
        }
        self.count = parts.len;
        return total;
    }

    /// Write the text into `out`, which is exactly as long.
    fn write(self: *const PartTexts, out: []u8) void {
        var at: usize = 0;
        for (self.texts[0..self.count]) |text| {
            @memcpy(out[at..][0..text.len], text);
            at += text.len;
        }
    }
};

/// The length of `parts`' text.
fn partsLen(parts: []const abi.DoxaValue) usize {
    var scratch: numbers.Scratch = undefined;
    var total: usize = 0;
    for (parts) |*part| total += partText(part, &scratch).len;
    return total;
}

/// Write `parts`' text into `out`, which is exactly as long.
fn writeParts(out: []u8, parts: []const abi.DoxaValue) void {
    var scratch: numbers.Scratch = undefined;
    var at: usize = 0;
    for (parts) |*part| {
        const text = partText(part, &scratch);
        @memcpy(out[at..][0..text.len], text);
        at += text.len;
    }
}

/// `parts` joined into one string in `scope`: measured, allocated once,
/// written once.
pub export fn doxa_str_concat(scope: *Scope, parts: [*]const abi.DoxaValue, count: u64, out_ptr: *?[*]u8, out_len: *u64) callconv(.c) void {
    const all = parts[0..@intCast(count)];
    var texts: PartTexts = undefined;
    const filled = texts.fill(all);
    const total = filled orelse partsLen(all);
    out_ptr.* = null;
    out_len.* = 0;
    if (total == 0) return;
    const out = scope_arena.allocSlice(scope, u8, total);
    if (filled != null) texts.write(out) else writeParts(out, all);
    out_ptr.* = out.ptr;
    out_len.* = total;
}

/// Clone a string into `scope`.
/// The empty string is `(null, 0)`; no code reads through an empty string's
/// pointer, so a view can be empty at any offset.
pub fn strCloneInto(scope: *Scope, ptr: ?[*]const u8, len: u64, out_ptr: *?[*]u8, out_len: *u64) void {
    const copy = allocDoxaString(scope, sliceFromDoxaString(.{ .ptr = ptr, .len = len }));
    out_ptr.* = @constCast(copy.ptr);
    out_len.* = copy.len;
}

/// Clone a string into `scope`: `clone` of a string. Also the inline-Zig
/// string-return boundary: a wrapper hands its result across the ABI already
/// owned by the caller's arena (its hidden first argument).
pub export fn doxa_str_clone(scope: *Scope, ptr: ?[*]const u8, len: u64, out_ptr: *?[*]u8, out_len: *u64) callconv(.c) void {
    strCloneInto(scope, ptr, len, out_ptr, out_len);
}

pub export fn doxa_find_str(h_ptr: ?[*]const u8, h_len: u64, n_ptr: ?[*]const u8, n_len: u64) callconv(.c) i64 {
    const str = sliceFromDoxaString(.{ .ptr = h_ptr, .len = h_len });
    const ndl = sliceFromDoxaString(.{ .ptr = n_ptr, .len = n_len });
    if (ndl.len == 0) return 0;
    return if (std.mem.indexOf(u8, str, ndl)) |found| @intCast(found) else -1;
}

/// `@insert` into a string: `s` with `ins` before byte `idx <= s_len`, which
/// the program has checked.
pub export fn doxa_str_insert(scope: *Scope, s_ptr: ?[*]const u8, s_len: u64, idx: u64, ins_ptr: ?[*]const u8, ins_len: u64, out_ptr: *?[*]u8, out_len: *u64) callconv(.c) void {
    const src = sliceFromDoxaString(.{ .ptr = s_ptr, .len = s_len });
    const add = sliceFromDoxaString(.{ .ptr = ins_ptr, .len = ins_len });
    const at: usize = @intCast(idx);
    const out = scope_arena.allocSlice(scope, u8, src.len + add.len);
    @memcpy(out[0..at], src[0..at]);
    @memcpy(out[at..][0..add.len], add);
    @memcpy(out[at + add.len ..], src[at..]);
    out_ptr.* = out.ptr;
    out_len.* = out.len;
}

/// `s` without its byte at `idx < s_len`, which the program has checked.
/// Removing the first or the last byte leaves a view; removing one between
/// them is the one case that allocates, in `scope`.
pub export fn doxa_str_remove(scope: *Scope, s_ptr: [*]const u8, s_len: u64, idx: u64, out_ptr: *?[*]const u8, out_len: *u64) callconv(.c) void {
    const src = s_ptr[0..@intCast(s_len)];
    const at: usize = @intCast(idx);
    const rest_len = src.len - 1;
    out_len.* = rest_len;
    if (at == 0) {
        out_ptr.* = src[1..].ptr;
    } else if (at == rest_len) {
        out_ptr.* = src.ptr;
    } else {
        const out = scope_arena.allocSlice(scope, u8, rest_len);
        @memcpy(out[0..at], src[0..at]);
        @memcpy(out[at..], src[at + 1 ..]);
        out_ptr.* = out.ptr;
    }
}

/// Under memcheck, what a buffer's unwritten spare room holds.
const spare_poison: u8 = 0xAB;

/// `buf` becomes `from` followed by `parts`. A part may be bytes of `buf` itself: they lie below its length.
pub export fn doxa_str_append(scope: *Scope, buf: *DoxaStringBuffer, from_ptr: ?[*]const u8, from_len: u64, parts: [*]const abi.DoxaValue, count: u64) callconv(.c) void {
    const all = parts[0..@intCast(count)];
    var texts: PartTexts = undefined;
    if (texts.fill(all)) |total| {
        texts.write(roomFor(scope, buf, from_ptr, from_len, total));
    } else {
        writeParts(roomFor(scope, buf, from_ptr, from_len, partsLen(all)), all);
    }
}

/// `doxa_str_append` of one string, `@push(s, t)` and `s += t`: the bytes are
/// copied straight in, with no parts to read.
pub export fn doxa_str_append_string(scope: *Scope, buf: *DoxaStringBuffer, from_ptr: ?[*]const u8, from_len: u64, part_ptr: ?[*]const u8, part_len: u64) callconv(.c) void {
    const part = sliceFromDoxaString(.{ .ptr = part_ptr, .len = part_len });
    @memcpy(roomFor(scope, buf, from_ptr, from_len, part.len), part);
}

/// Make `buf` `from` followed by `added` bytes, and return where those bytes
/// go. In place when `buf` still holds `from` (the same `(ptr, len)`, so the
/// same bytes: bytes are written once) and they fit in its spare room.
/// Otherwise `buf` moves to a new buffer in `scope` with room to grow, holding
/// a copy of `from`, and the old bytes stay intact for every value that still
/// shows them.
fn roomFor(scope: *Scope, buf: *DoxaStringBuffer, from_ptr: ?[*]const u8, from_len: u64, added: usize) []u8 {
    const from = sliceFromDoxaString(.{ .ptr = from_ptr, .len = from_len });
    const holds = buf.len == from.len and (from.len == 0 or buf.ptr == @as(?[*]u8, @constCast(from_ptr)));
    const total = from.len + added;
    if (added == 0) {
        // Nothing to append: `buf` holds `from`, with no spare room of its own
        // unless it already did. An empty string's pointer may be null.
        if (!holds) buf.* = .{ .ptr = @constCast(from_ptr), .len = from.len, .cap = from.len };
        return &.{};
    }
    if (holds and total <= buf.cap) {
        const room = buf.ptr.?[from.len..total];
        if (instrument.memcheck) {
            for (room) |b| if (b != spare_poison) fault.stringRewritten();
        }
        buf.len = total;
        return room;
    }
    const cap = scope_arena.grownCapacity(if (holds) buf.cap else 0, total);
    const bytes = scope_arena.allocSlice(scope, u8, @intCast(cap));
    @memcpy(bytes[0..from.len], from);
    if (instrument.memcheck) @memset(bytes[total..], spare_poison);
    buf.* = .{ .ptr = bytes.ptr, .len = total, .cap = cap };
    return bytes[from.len..total];
}
