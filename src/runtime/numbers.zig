//! Scalar text: parsing numbers out of text and formatting them back.

const std = @import("std");
const scope_arena = @import("scope_arena.zig");
const fault = @import("fault.zig");
const io = @import("io.zig");
const strings = @import("strings.zig");

const Scope = scope_arena.Scope;

// ── Parsing numbers from text ──
//
// `@int`, `@float` and `@byte` of a string. Each parser is the language's one
// definition of what text names a number: the exports below trap on text that
// names none, and the compiler's constant evaluator (`consteval.zig`) calls
// the same functions, so a folded conversion and a run one cannot disagree.
// A conversion that must not trap is the standard library's (`std.methods`).

/// The int `text` names: decimal, `0x` hex (either sign), or a decimal float
/// truncated toward zero, between optional whitespace. Null for anything else.
pub fn parseIntText(text: []const u8) ?i64 {
    return plainInt(text) orelse parseIntSpelling(text);
}

/// Text that is a sign, or none, and up to 18 digits, too few to overflow:
/// what most programs convert. Null for any other spelling.
fn plainInt(text: []const u8) ?i64 {
    const negative = text.len > 0 and text[0] == '-';
    const digits = text[@intFromBool(negative)..];
    if (digits.len == 0 or digits.len > 18) return null;
    var value: i64 = 0;
    for (digits) |c| {
        const digit = c -% '0';
        if (digit > 9) return null;
        value = value * 10 + digit;
    }
    return if (negative) -value else value;
}

fn parseIntSpelling(text: []const u8) ?i64 {
    const trimmed = std.mem.trim(u8, text, whitespace);
    if (hexDigits(trimmed)) |hex| {
        const magnitude = std.fmt.parseInt(i64, hex.digits, 16) catch return null;
        return if (hex.negative) -magnitude else magnitude;
    }
    if (std.mem.indexOfScalar(u8, trimmed, '.') != null) {
        return truncateToInt(std.fmt.parseFloat(f64, trimmed) catch return null);
    }
    return std.fmt.parseInt(i64, trimmed, 10) catch null;
}

/// The float `text` names: a decimal float or `0x` hex, between optional
/// whitespace. Null for anything else, `inf`, `nan` and a number too large for
/// a `float` included.
pub fn parseFloatText(text: []const u8) ?f64 {
    const trimmed = std.mem.trim(u8, text, whitespace);
    if (hexDigits(trimmed)) |hex| {
        const magnitude = std.fmt.parseInt(i64, hex.digits, 16) catch return null;
        const value: f64 = @floatFromInt(magnitude);
        return if (hex.negative) -value else value;
    }
    if (trimmed.len == 0) return null;
    const value = std.fmt.parseFloat(f64, trimmed) catch return null;
    return if (std.math.isFinite(value)) value else null;
}

/// The byte `text` names: a single character is its own code; otherwise a
/// decimal, `0x` hex, or decimal float truncated toward zero, in 0–255. Null
/// for anything else.
pub fn parseByteText(text: []const u8) ?u8 {
    if (text.len == 1) return text[0];
    if (text.len > 2 and std.mem.eql(u8, text[0..2], "0x")) {
        return std.fmt.parseInt(u8, text[2..], 16) catch null;
    }
    const wide = std.fmt.parseInt(i64, text, 10) catch
        truncateToInt(std.fmt.parseFloat(f64, text) catch return null) orelse return null;
    return std.math.cast(u8, wide);
}

const whitespace = " \t\r\n";

const HexText = struct { negative: bool, digits: []const u8 };

fn hexDigits(text: []const u8) ?HexText {
    const negative = text.len > 0 and text[0] == '-';
    const body = text[@intFromBool(negative)..];
    if (body.len < 2 or body[0] != '0' or (body[1] != 'x' and body[1] != 'X')) return null;
    return .{ .negative = negative, .digits = body[2..] };
}

/// The int a float truncates to, when it has one.
pub fn truncateToInt(value: f64) ?i64 {
    // 2^63 is exact as a double; every finite value strictly inside
    // (-2^63 - 1, 2^63) truncates to an i64.
    const limit: f64 = 9223372036854775808.0;
    if (!(value > -limit - 1.0 and value < limit)) return null;
    return @intFromFloat(value);
}

/// Text that names no number of the kind `site` converts to.
fn faultUnparsable(site: *const fault.DoxaFaultSite, text: []const u8) noreturn {
    fault.doxa_fault(site, text.ptr, text.len, 0, 0);
}

pub export fn doxa_int_from_string(ptr: ?[*]const u8, len: u64, site: *const fault.DoxaFaultSite) callconv(.c) i64 {
    const text = strings.sliceFromDoxaString(.{ .ptr = ptr, .len = len });
    return parseIntText(text) orelse faultUnparsable(site, text);
}

pub export fn doxa_float_from_string(ptr: ?[*]const u8, len: u64, site: *const fault.DoxaFaultSite) callconv(.c) f64 {
    const text = strings.sliceFromDoxaString(.{ .ptr = ptr, .len = len });
    return parseFloatText(text) orelse faultUnparsable(site, text);
}

pub export fn doxa_int_to_string(scope: *Scope, value: i64, out_ptr: *?[*]u8, out_len: *u64) callconv(.c) void {
    var buf: Scratch = undefined;
    const ds = strings.allocDoxaString(scope, intText(&buf, value));
    out_ptr.* = @constCast(ds.ptr);
    out_len.* = ds.len;
}

/// What Zig's float formatter asks for to write any double in full, which is
/// for a subnormal. The longest integral value (a sign, 309 digits and ".0")
/// fits well beneath it.
pub const max_float_text_len = std.fmt.float.bufferSize(.decimal, f64);

/// The longest int's text: a sign and 19 digits.
pub const max_int_text_len = 1 + 19;

/// Room for any scalar's text: a float's is the longest.
pub const Scratch = [max_float_text_len]u8;

/// An int's text. It is written from the last digit back, and ends
/// `max_int_text_len` bytes into `buf`.
pub fn intText(buf: *Scratch, value: i64) []const u8 {
    var rest = @abs(value);
    var at: usize = max_int_text_len;
    while (rest >= 10) : (rest /= 100) {
        at -= 2;
        buf[at..][0..2].* = std.fmt.digits2(@intCast(rest % 100));
    }
    // An odd digit is left over, or the int is 0.
    if (rest > 0 or at == max_int_text_len) {
        at -= 1;
        buf[at] = '0' + @as(u8, @intCast(rest));
    }
    if (value < 0) {
        at -= 1;
        buf[at] = '-';
    }
    return buf[at..max_int_text_len];
}

/// A byte's text, `0x` and two hex digits.
pub fn byteText(buf: *Scratch, value: u8) []const u8 {
    return std.fmt.bufPrint(buf, "0x{X:0>2}", .{value}) catch unreachable;
}

/// A float's text: the shortest positional decimal that reads back as the same
/// value, with ".0" on an integral one so a float never reads as an int.
pub fn formatFloat(buf: *Scratch, value: f64) []const u8 {
    const text = std.fmt.float.render(buf, value, .{ .mode = .decimal }) catch unreachable;
    const integral = value - std.math.floor(value) == 0;
    if (!integral) return text;
    buf[text.len..][0..2].* = ".0".*;
    return buf[0 .. text.len + 2];
}

test "text that names no finite float names none" {
    for ([_][]const u8{ "inf", "-inf", "+Infinity", "nan", "-nan", "1e400", "-1e400" }) |text| {
        try std.testing.expectEqual(null, parseFloatText(text));
    }
    try std.testing.expectEqual(std.math.floatMax(f64), parseFloatText("1.7976931348623157e308").?);
    try std.testing.expectEqual(0.0, parseFloatText("1e-400").?);
}

test "an int's text" {
    var buf: Scratch = undefined;
    var expected: [32]u8 = undefined;
    var power: i64 = 1;
    for (0..19) |i| {
        for ([_]i64{ power - 1, power, power + 1, power *| 9 }) |value| {
            for ([_]i64{ value, -value }) |signed| {
                const want = try std.fmt.bufPrint(&expected, "{d}", .{signed});
                try std.testing.expectEqualStrings(want, intText(&buf, signed));
            }
        }
        if (i < 18) power *= 10;
    }
    try std.testing.expectEqualStrings("9223372036854775807", intText(&buf, std.math.maxInt(i64)));
    try std.testing.expectEqualStrings("-9223372036854775808", intText(&buf, std.math.minInt(i64)));
}

test "a float's text at the limits" {
    var buf: Scratch = undefined;
    const max = formatFloat(&buf, -std.math.floatMax(f64));
    try std.testing.expectEqual(1 + 309 + 2, max.len);
    try std.testing.expect(std.mem.endsWith(u8, max, "0.0"));
    // 17 digits, as far below the point as they go.
    const small = formatFloat(&buf, -2.2250738585072014e-308);
    try std.testing.expectEqual(1 + 2 + 324, small.len);
    try std.testing.expectEqual(-2.2250738585072014e-308, try std.fmt.parseFloat(f64, small));
    const least = formatFloat(&buf, -std.math.floatTrueMin(f64));
    try std.testing.expectEqual(-std.math.floatTrueMin(f64), try std.fmt.parseFloat(f64, least));
    try std.testing.expectEqualStrings("-0.0", formatFloat(&buf, -0.0));
    try std.testing.expectEqualStrings("0.25", formatFloat(&buf, 0.25));
}

pub export fn doxa_float_to_string(scope: *Scope, value: f64, out_ptr: *?[*]u8, out_len: *u64) callconv(.c) void {
    var buf: Scratch = undefined;
    const ds = strings.allocDoxaString(scope, formatFloat(&buf, value));
    out_ptr.* = @constCast(ds.ptr);
    out_len.* = ds.len;
}

pub export fn doxa_byte_to_string(scope: *Scope, value: i64, out_ptr: *?[*]u8, out_len: *u64) callconv(.c) void {
    var buf: Scratch = undefined;
    const ds = strings.allocDoxaString(scope, byteText(&buf, @intCast(value & 0xff)));
    out_ptr.* = @constCast(ds.ptr);
    out_len.* = ds.len;
}

pub export fn doxa_tetra_to_string(scope: *Scope, value: i64, out_ptr: *?[*]u8, out_len: *u64) callconv(.c) void {
    const ds = strings.allocDoxaString(scope, tetraName(@intCast(value & 0x3)));
    out_ptr.* = @constCast(ds.ptr);
    out_len.* = ds.len;
}

pub export fn doxa_nothing_to_string(scope: *Scope, out_ptr: *?[*]u8, out_len: *u64) callconv(.c) void {
    const ds = strings.allocDoxaString(scope, "nothing");
    out_ptr.* = @constCast(ds.ptr);
    out_len.* = ds.len;
}

pub fn tetraName(t: u2) []const u8 {
    return switch (t) {
        0 => "false",
        1 => "true",
        2 => "both",
        3 => "neither",
    };
}

pub export fn doxa_print_i64(value: i64) callconv(.c) void {
    var buf: [64]u8 = undefined;
    const rendered = std.fmt.bufPrint(&buf, "{d}", .{value}) catch return;
    io.doxaWrite(rendered);
}

pub export fn doxa_print_f64(value: f64) callconv(.c) void {
    var buf: [max_float_text_len]u8 = undefined;
    io.doxaWrite(formatFloat(&buf, value));
}

pub export fn doxa_print_tetra(value: i64) callconv(.c) void {
    io.doxaWrite(tetraName(@intCast(value & 0x3)));
}

pub export fn doxa_print_byte(value: i64) callconv(.c) void {
    var buf: [64]u8 = undefined;
    const byte_val: u8 = @intCast(value & 0xff);
    const rendered = std.fmt.bufPrint(&buf, "0x{X:0>2}", .{byte_val}) catch return;
    io.doxaWrite(rendered);
}

pub export fn doxa_byte_from_string(ptr: ?[*]const u8, len: u64, site: *const fault.DoxaFaultSite) callconv(.c) i64 {
    const text = strings.sliceFromDoxaString(.{ .ptr = ptr, .len = len });
    return parseByteText(text) orelse faultUnparsable(site, text);
}
