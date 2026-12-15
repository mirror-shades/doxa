//! Input: the decoder from the bytes a terminal sends to the events a
//! program reads.
//!
//! One decoder serves every platform (`plan/terminal.md`, Decoder). The
//! POSIX backends feed it what `read` returns, the Windows backend the
//! characters its key records carry, and a headless session the bytes of
//! stdin. It reads the xterm dialect: CSI and SS3 keys with xterm modifiers,
//! kitty `CSI … u` keys, SGR and X10 mouse reports, bracketed paste, UTF-8
//! text a cluster at a time, and Alt as an ESC prefix. A reply to a query
//! `enter` sends comes out as a `Reply`, never as an event.
//!
//! Pure: no I/O and no clock, so the session decides how long to wait. Once
//! `next` returns null, `pending` says what is left: a sequence's start that
//! one key press also sends whole (ESC, ESC [ or ESC O), which is that key if
//! nothing follows within 25 ms, or part of a longer sequence, which waits
//! for the rest of it. `next(…, .flush)` decodes what is left as it stands,
//! once the 25 ms have passed or the input has ended.

const std = @import("std");
const text = @import("text.zig");

const Allocator = std.mem.Allocator;

const esc = 0x1b;

// ---------------------------------------------------------------------------
// Events
// ---------------------------------------------------------------------------

pub const Mods = struct {
    shift: bool = false,
    alt: bool = false,
    ctrl: bool = false,

    /// The modifiers an xterm or kitty parameter encodes: one more than a
    /// mask of shift 1, alt 2 and ctrl 4. The higher bits, super, hyper,
    /// meta and the lock keys, are dropped.
    fn decode(value: u32) Mods {
        const mask = value -| 1;
        return .{ .shift = mask & 1 != 0, .alt = mask & 2 != 0, .ctrl = mask & 4 != 0 };
    }
};

pub const KeyCode = enum {
    /// A key that types: `Key.text` is the cluster.
    char,
    enter,
    tab,
    backspace,
    escape,
    up,
    down,
    left,
    right,
    home,
    end,
    page_up,
    page_down,
    insert,
    delete,
    f1,
    f2,
    f3,
    f4,
    f5,
    f6,
    f7,
    f8,
    f9,
    f10,
    f11,
    f12,
};

/// A key press. Without the kitty keyboard protocol, chords the legacy
/// encoding cannot tell apart arrive as one key: Ctrl-I as Tab, Ctrl-M and
/// Ctrl-J as Enter, Ctrl-H as Backspace.
pub const Key = struct {
    code: KeyCode,
    /// The cluster typed, for `char`, or the key a control chord names
    /// (`a` for Ctrl-A); empty for every other code.
    text: []const u8 = "",
    mods: Mods = .{},
};

pub const MouseButton = enum {
    left,
    middle,
    right,
    wheel_up,
    wheel_down,
    wheel_left,
    wheel_right,
    /// No button: a move, or a release a report does not say the button of.
    none,
};

pub const MouseAction = enum {
    press,
    release,
    /// A move with a button held.
    drag,
    /// A move with none held.
    move,
};

pub const Mouse = struct {
    /// The cell, counted from 0.
    x: u16,
    y: u16,
    button: MouseButton,
    action: MouseAction,
    mods: Mods,
};

pub const Event = union(enum) {
    key: Key,
    /// A bracketed paste's text, every line ending made LF, so pasted lines
    /// never arrive as Enter keys.
    paste: []const u8,
    mouse: Mouse,
};

/// A terminal's answer to a query.
pub const Reply = union(enum) {
    /// Primary device attributes (DA1): the reply every terminal sends, so
    /// it marks the end of the answers to the queries asked before it.
    device_attributes,
    /// The kitty keyboard protocol's flags (`CSI ? flags u`).
    keyboard_flags: u32,
    /// A private mode's setting (DECRPM): 0 not recognized, 1 set, 2 reset,
    /// 3 permanently set, 4 permanently reset.
    mode: struct { mode: u32, setting: u32 },
};

pub const Item = union(enum) {
    event: Event,
    reply: Reply,
};

// ---------------------------------------------------------------------------
// The decoder
// ---------------------------------------------------------------------------

/// What `next` does with a partial sequence.
pub const Then = enum {
    /// More bytes may come: a partial sequence waits for them.
    wait,
    /// No more will come, for now or ever: a lone ESC is the Escape key,
    /// part of a sequence the keys its bytes are, and a paste ends.
    flush,
};

/// What is left once `next` returns null.
pub const Pending = enum {
    none,
    /// A sequence's start that one key press also sends whole: ESC (Escape),
    /// ESC [ (Alt-[) or ESC O (Alt-Shift-O), perhaps after a second ESC
    /// (Alt). It is that key unless the rest of a sequence follows within
    /// 25 ms.
    escape,
    /// Part of a sequence, a character or a paste, waiting for the rest.
    partial,
};

pub const Decoder = struct {
    /// Bytes fed and not yet decoded, from `start` on.
    bytes: std.ArrayList(u8) = .empty,
    start: usize = 0,
    /// Inside a bracketed paste, whose text so far is `paste`.
    in_paste: bool = false,
    paste: std.ArrayList(u8) = .empty,
    /// The paste's last byte was CR, whose LF may come in the next feed.
    paste_cr: bool = false,
    /// A key's text that is not among `bytes`: a kitty key's code point.
    key_text: [4]u8 = undefined,

    pub fn deinit(d: *Decoder, gpa: Allocator) void {
        d.bytes.deinit(gpa);
        d.paste.deinit(gpa);
        d.* = undefined;
    }

    /// Adds bytes the terminal sent.
    pub fn feed(d: *Decoder, gpa: Allocator, input: []const u8) Allocator.Error!void {
        const rest = d.bytes.items.len - d.start;
        std.mem.copyForwards(u8, d.bytes.items[0..rest], d.bytes.items[d.start..]);
        d.bytes.shrinkRetainingCapacity(rest);
        d.start = 0;
        try d.bytes.appendSlice(gpa, input);
    }

    /// The next item decoded from what has been fed, or null when what is
    /// left is nothing or part of a sequence (`pending`). An item's slices
    /// stay valid until the next call to the decoder.
    pub fn next(d: *Decoder, gpa: Allocator, then: Then) Allocator.Error!?Item {
        while (true) {
            if (d.in_paste) {
                const paste = try d.takePaste(gpa, then) orelse return null;
                return .{ .event = .{ .paste = paste } };
            }
            const rest = d.bytes.items[d.start..];
            if (rest.len == 0) return null;
            const decoded = d.step(rest, then) orelse return null;
            d.start += decoded.len;
            switch (decoded.what) {
                .item => |item| return item,
                .paste => {
                    d.in_paste = true;
                    d.paste.clearRetainingCapacity();
                    d.paste_cr = false;
                },
                .nothing => {},
            }
        }
    }

    /// What is left undecoded, once `next` has returned null.
    pub fn pending(d: *const Decoder) Pending {
        if (d.in_paste) return .partial;
        const rest = d.bytes.items[d.start..];
        if (rest.len == 0) return .none;
        return if (sentWhole(rest)) .escape else .partial;
    }

    /// Moves the paste's text out of `bytes` up to its end marker, and
    /// returns it once the marker has come, or the input has ended. Text
    /// that cannot be the start of the marker moves at once, so a long paste
    /// is scanned once.
    fn takePaste(d: *Decoder, gpa: Allocator, then: Then) Allocator.Error!?[]const u8 {
        const rest = d.bytes.items[d.start..];
        const end = std.mem.indexOf(u8, rest, paste_end);
        const taken = end orelse if (then == .flush) rest.len else rest.len - markerStart(rest);
        try d.appendPaste(gpa, rest[0..taken]);
        d.start += taken;
        if (end == null and then == .wait) return null;
        if (end != null) d.start += paste_end.len;
        d.in_paste = false;
        return d.paste.items;
    }

    fn appendPaste(d: *Decoder, gpa: Allocator, chunk: []const u8) Allocator.Error!void {
        try d.paste.ensureUnusedCapacity(gpa, chunk.len);
        for (chunk) |byte| {
            if (byte == '\n' and d.paste_cr) {
                d.paste_cr = false;
                continue;
            }
            d.paste_cr = byte == '\r';
            d.paste.appendAssumeCapacity(if (byte == '\r') '\n' else byte);
        }
    }

    /// Decodes what `s` starts with; null when it is part of a sequence and
    /// `then` waits for the rest.
    fn step(d: *Decoder, s: []const u8, then: Then) ?Step {
        return switch (s[0]) {
            esc => d.escape(s, then),
            0x00...0x1a, 0x1c...0x1f, 0x7f => .{ .len = 1, .what = keyItem(control(s[0])) },
            else => typed(s, .{}, then),
        };
    }

    /// `s` starts with ESC.
    fn escape(d: *Decoder, s: []const u8, then: Then) ?Step {
        if (s.len == 1) return if (then == .flush) .{ .len = 1, .what = keyItem(.{ .code = .escape }) } else null;
        switch (s[1]) {
            '[' => return d.csi(s, then),
            'O' => return ss3(s, then),
            esc => {
                // Alt with Escape, or Alt with a key's sequence: ESC ESC [ A.
                const alt_escape: Step = .{ .len = 2, .what = keyItem(.{ .code = .escape, .mods = .{ .alt = true } }) };
                if (s.len == 2) return if (then == .flush) alt_escape else null;
                if (s[2] != '[' and s[2] != 'O') return alt_escape;
                const inner = d.escape(s[1..], then) orelse return null;
                if (inner.what == .item and inner.what.item == .event and inner.what.item.event == .key) {
                    var key = inner.what.item.event.key;
                    key.mods.alt = true;
                    return .{ .len = inner.len + 1, .what = keyItem(key) };
                }
                // Not a key: the first ESC is Escape, and the sequence decodes
                // on its own.
                return .{ .len = 1, .what = keyItem(.{ .code = .escape }) };
            },
            0x00...0x1a, 0x1c...0x1f, 0x7f => {
                var key = control(s[1]);
                key.mods.alt = true;
                return .{ .len = 2, .what = keyItem(key) };
            },
            else => {
                const inner = typed(s[1..], .{ .alt = true }, then) orelse return null;
                return .{ .len = inner.len + 1, .what = inner.what };
            },
        }
    }

    /// `s` starts with CSI: ESC, `[`, parameter bytes, intermediate bytes and
    /// a final byte.
    fn csi(d: *Decoder, s: []const u8, then: Then) ?Step {
        var i: usize = 2;
        while (i < s.len and s[i] >= 0x30 and s[i] <= 0x3f) i += 1;
        const params = s[2..i];
        while (i < s.len and s[i] >= 0x20 and s[i] <= 0x2f) i += 1;
        const intermediates = s[2 + params.len .. i];
        if (i == s.len) {
            if (then == .flush) return altText("[");
            // A sequence that never ends is dropped rather than waited on.
            return if (i < max_sequence) null else .{ .len = i, .what = .nothing };
        }
        const final = s[i];
        // A byte no CSI holds: what came before it was not a sequence.
        if (final < 0x40 or final > 0x7e) return .{ .len = i, .what = .nothing };
        if (params.len == 0 and intermediates.len == 0) {
            // The Linux console's F1–F5: ESC [ [ A … ESC [ [ E.
            if (final == '[') {
                if (i + 1 == s.len) return if (then == .flush) altText("[") else null;
                const code: ?KeyCode = switch (s[i + 1]) {
                    'A' => .f1,
                    'B' => .f2,
                    'C' => .f3,
                    'D' => .f4,
                    'E' => .f5,
                    else => null,
                };
                return .{ .len = i + 2, .what = if (code) |c| keyItem(.{ .code = c }) else .nothing };
            }
            // An X10 mouse report: CSI M and three bytes.
            if (final == 'M') {
                if (s.len < i + 4) return if (then == .flush) altText("[") else null;
                return .{ .len = i + 4, .what = x10Mouse(s[i + 1 ..][0..3]) };
            }
        }
        return .{ .len = i + 1, .what = d.sequence(params, intermediates, final) };
    }

    /// What a whole CSI means.
    fn sequence(d: *Decoder, params: []const u8, intermediates: []const u8, final: u8) What {
        const marker: u8 = if (params.len != 0 and params[0] >= 0x3c) params[0] else 0;
        const p: Params = .{ .bytes = if (marker != 0) params[1..] else params };
        if (intermediates.len != 0) {
            if (marker == '?' and std.mem.eql(u8, intermediates, "$") and final == 'y') {
                return replyItem(.{ .mode = .{ .mode = p.get(0, 0) orelse 0, .setting = p.get(1, 0) orelse 0 } });
            }
            return .nothing;
        }
        switch (marker) {
            0 => {},
            '?' => return switch (final) {
                'c' => replyItem(.device_attributes),
                'u' => replyItem(.{ .keyboard_flags = p.get(0, 0) orelse 0 }),
                else => .nothing,
            },
            '<' => return if (final == 'M' or final == 'm') sgrMouse(p, final == 'm') else .nothing,
            // Other private replies, such as DA2's: never asked for.
            else => return .nothing,
        }
        const mods = Mods.decode(p.get(1, 0) orelse 1);
        const code: KeyCode = switch (final) {
            '~' => return d.tilde(p, mods),
            'u' => {
                // CSI code[:shifted[:base]] [; mods[:event] [; text]] u, the
                // event 1 a press, 2 a repeat and 3 a release.
                if ((p.get(1, 1) orelse 1) == 3) return .nothing;
                const code = p.get(0, 0) orelse return .nothing;
                // A key that types types its shifted key, which the terminal
                // names when asked to (flag 4); a control chord names its own.
                const shifted = if (mods.shift and !mods.ctrl) p.get(0, 1) else null;
                return d.numbered(shifted orelse code, mods);
            },
            'Z' => return keyItem(.{ .code = .tab, .mods = .{ .shift = true, .alt = mods.alt, .ctrl = mods.ctrl } }),
            'A' => .up,
            'B' => .down,
            'C' => .right,
            'D' => .left,
            'H' => .home,
            'F' => .end,
            'P' => .f1,
            'Q' => .f2,
            'R' => .f3,
            'S' => .f4,
            else => return .nothing,
        };
        // xterm writes these with a first parameter of 1, when there are
        // modifiers. Any other is not a key: `CSI row ; column R` is a cursor
        // position report, which nothing asks for.
        if ((p.get(0, 0) orelse 1) != 1) return .nothing;
        return keyItem(.{ .code = code, .mods = mods });
    }

    /// A CSI … ~ key: CSI number [; mods] ~.
    fn tilde(d: *Decoder, p: Params, mods: Mods) What {
        const code: KeyCode = switch (p.get(0, 0) orelse return .nothing) {
            1, 7 => .home,
            2 => .insert,
            3 => .delete,
            4, 8 => .end,
            5 => .page_up,
            6 => .page_down,
            11 => .f1,
            12 => .f2,
            13 => .f3,
            14 => .f4,
            15 => .f5,
            17 => .f6,
            18 => .f7,
            19 => .f8,
            20 => .f9,
            21 => .f10,
            23 => .f11,
            24 => .f12,
            // xterm's modifyOtherKeys: CSI 27 ; mods ; code ~.
            27 => return d.numbered(p.get(2, 0) orelse return .nothing, mods),
            200 => return .paste,
            else => return .nothing,
        };
        return keyItem(.{ .code = code, .mods = mods });
    }

    /// The key a kitty or modifyOtherKeys key number names: a code point,
    /// or one of the kitty protocol's keys in the private use area.
    fn numbered(d: *Decoder, number: u32, mods: Mods) What {
        const code: ?KeyCode = switch (number) {
            8, 127 => .backspace,
            9 => .tab,
            13, 57414 => .enter,
            27 => .escape,
            57417 => .left,
            57418 => .right,
            57419 => .up,
            57420 => .down,
            57421 => .page_up,
            57422 => .page_down,
            57423 => .home,
            57424 => .end,
            57425 => .insert,
            57426 => .delete,
            else => null,
        };
        if (code) |c| return keyItem(.{ .code = c, .mods = mods });
        const typed_point: u21 = switch (number) {
            // The keypad's keys that type.
            57399...57408 => @intCast('0' + (number - 57399)),
            57409 => '.',
            57410 => '/',
            57411 => '*',
            57412 => '-',
            57413 => '+',
            57415 => '=',
            57416 => ',',
            // The rest of the private use area: keys that type nothing, the
            // locks, media keys, modifiers alone and F13 on.
            0xe000...57398, 57427...0xf8ff => return .nothing,
            0x20...0x7e, 0xa0...0xd7ff, 0xf900...0x10ffff => @intCast(number),
            else => return .nothing,
        };
        const len = std.unicode.utf8Encode(typed_point, &d.key_text) catch unreachable;
        return keyItem(.{ .code = .char, .text = d.key_text[0..len], .mods = mods });
    }
};

/// The longest a CSI waits to be finished.
const max_sequence = 128;

const paste_end = "\x1b[201~";

/// Whether `rest`, a sequence's start, is also all one key press sends
/// (`Pending.escape`).
fn sentWhole(rest: []const u8) bool {
    const s = if (rest.len >= 2 and rest[0] == esc and rest[1] == esc) rest[1..] else rest;
    return switch (s.len) {
        1 => s[0] == esc,
        2 => s[0] == esc and (s[1] == '[' or s[1] == 'O'),
        else => false,
    };
}

/// How long a suffix of `s` is a start of `paste_end`.
fn markerStart(s: []const u8) usize {
    var len = @min(s.len, paste_end.len - 1);
    while (len > 0) : (len -= 1) {
        if (std.mem.endsWith(u8, s, paste_end[0..len])) return len;
    }
    return 0;
}

/// A decoded run of bytes.
const Step = struct {
    len: usize,
    what: What,
};

const What = union(enum) {
    item: Item,
    /// The start of a bracketed paste.
    paste,
    /// Bytes no key sends: an unknown sequence, or one never asked for.
    nothing,
};

fn keyItem(key: Key) What {
    return .{ .item = .{ .event = .{ .key = key } } };
}

fn replyItem(reply: Reply) What {
    return .{ .item = .{ .reply = reply } };
}

/// Alt with `key_text`, typed: what ESC and one byte are when no sequence
/// follows.
fn altText(comptime key_text: []const u8) Step {
    return .{ .len = 2, .what = keyItem(.{ .code = .char, .text = key_text, .mods = .{ .alt = true } }) };
}

/// The key a C0 control code or DEL is.
fn control(byte: u8) Key {
    const letters = "abcdefghijklmnopqrstuvwxyz";
    const symbols = "\\]^_";
    return switch (byte) {
        '\r', '\n' => .{ .code = .enter },
        '\t' => .{ .code = .tab },
        0x08, 0x7f => .{ .code = .backspace },
        0x00 => .{ .code = .char, .text = " ", .mods = .{ .ctrl = true } },
        0x1c...0x1f => .{ .code = .char, .text = symbols[byte - 0x1c ..][0..1], .mods = .{ .ctrl = true } },
        0x01...0x07, 0x0b, 0x0c, 0x0e...0x1a => .{ .code = .char, .text = letters[byte - 0x01 ..][0..1], .mods = .{ .ctrl = true } },
        else => unreachable,
    };
}

/// A key that types the cluster `s` starts with.
fn typed(s: []const u8, mods: Mods, then: Then) ?Step {
    const first = text.decode(s);
    if (first.status == .truncated and then == .wait) return null;
    if (first.status != .valid) return .{ .len = first.len, .what = keyItem(.{ .code = .char, .text = text.replacement, .mods = mods }) };
    var clusters = text.clusters(s);
    const cluster = clusters.next().?;
    // A C1 control code, which no key sends.
    if (cluster.kind == .control) return .{ .len = cluster.bytes.len, .what = .nothing };
    return .{ .len = cluster.bytes.len, .what = keyItem(.{ .code = .char, .text = cluster.bytes, .mods = mods }) };
}

/// `s` starts with SS3: ESC, `O` and a final byte.
fn ss3(s: []const u8, then: Then) ?Step {
    if (s.len == 2) return if (then == .flush) altText("O") else null;
    // No final byte: ESC O was Alt with O.
    if (s[2] < 0x40 or s[2] > 0x7e) return altText("O");
    const code: ?KeyCode = switch (s[2]) {
        'A' => .up,
        'B' => .down,
        'C' => .right,
        'D' => .left,
        'H' => .home,
        'F' => .end,
        'P' => .f1,
        'Q' => .f2,
        'R' => .f3,
        'S' => .f4,
        'M' => .enter, // the keypad's, in application mode
        else => null,
    };
    return .{ .len = 3, .what = if (code) |c| keyItem(.{ .code = c }) else .nothing };
}

/// An SGR mouse report: CSI < button ; x ; y, then M for a press or a move
/// and m for a release.
fn sgrMouse(p: Params, released: bool) What {
    const button = p.get(0, 0) orelse return .nothing;
    const x = p.get(1, 0) orelse return .nothing;
    const y = p.get(2, 0) orelse return .nothing;
    return mouseItem(button, x, y, released);
}

/// An X10 mouse report: each of its bytes is 32 more than its value, and a
/// release says no button.
fn x10Mouse(bytes: *const [3]u8) What {
    if (bytes[0] < 32 or bytes[1] < 32 or bytes[2] < 32) return .nothing;
    const button: u32 = bytes[0] - 32;
    const released = button & 0b11 == 3 and button & (32 | 64) == 0;
    return mouseItem(button, bytes[1] - 32, bytes[2] - 32, released);
}

/// A mouse report: `report` the button byte, `x` and `y` counted from 1.
fn mouseItem(report: u32, x: u32, y: u32, released: bool) What {
    if (x == 0 or y == 0) return .nothing;
    // Buttons 8 and up: back, forward and the like.
    if (report & 128 != 0) return .nothing;
    const wheel = report & 64 != 0;
    const button: MouseButton = switch (report & 0b11) {
        0 => if (wheel) .wheel_up else .left,
        1 => if (wheel) .wheel_down else .middle,
        2 => if (wheel) .wheel_left else .right,
        3 => if (wheel) .wheel_right else .none,
        else => unreachable,
    };
    const action: MouseAction = if (released) .release else if (report & 32 == 0) .press else if (button == .none) .move else .drag;
    // A wheel turns: it neither drags nor is released. And no button is
    // pressed without being one.
    if (wheel and action != .press) return .nothing;
    if (button == .none and action == .press) return .nothing;
    return .{ .item = .{ .event = .{ .mouse = .{
        .x = @intCast(@min(x - 1, std.math.maxInt(u16))),
        .y = @intCast(@min(y - 1, std.math.maxInt(u16))),
        .button = button,
        .action = action,
        .mods = .{ .shift = report & 4 != 0, .alt = report & 8 != 0, .ctrl = report & 16 != 0 },
    } } } };
}

/// A CSI's parameter bytes: numbers separated by `;`, each with
/// sub-parameters separated by `:`.
const Params = struct {
    bytes: []const u8,

    /// Sub-parameter `sub` of parameter `index`; null when it is missing,
    /// empty or not a number.
    fn get(p: Params, index: usize, sub: usize) ?u32 {
        var params = std.mem.splitScalar(u8, p.bytes, ';');
        for (0..index) |_| _ = params.next() orelse return null;
        var subs = std.mem.splitScalar(u8, params.next() orelse return null, ':');
        for (0..sub) |_| _ = subs.next() orelse return null;
        const field = subs.next() orelse return null;
        if (field.len == 0) return null;
        var value: u32 = 0;
        for (field) |digit| {
            if (digit < '0' or digit > '9') return null;
            value = value *| 10 +| (digit - '0');
        }
        return value;
    }
};

// ---------------------------------------------------------------------------
// Tests
// ---------------------------------------------------------------------------

const testing = std.testing;

/// Appends a line naming `item` to `out`.
fn describe(gpa: Allocator, out: *std.ArrayList(u8), item: Item) !void {
    switch (item) {
        .event => |event| switch (event) {
            .key => |key| {
                try describeMods(gpa, out, key.mods);
                if (key.code == .char) {
                    try out.print(gpa, "char {s}", .{key.text});
                } else {
                    try testing.expectEqualStrings("", key.text);
                    try out.appendSlice(gpa, @tagName(key.code));
                }
            },
            .paste => |paste| try out.print(gpa, "paste {s}", .{paste}),
            .mouse => |mouse| {
                try describeMods(gpa, out, mouse.mods);
                try out.print(gpa, "mouse {t} {t} {d},{d}", .{ mouse.button, mouse.action, mouse.x, mouse.y });
            },
        },
        .reply => |reply| switch (reply) {
            .device_attributes => try out.appendSlice(gpa, "reply device attributes"),
            .keyboard_flags => |flags| try out.print(gpa, "reply keyboard flags {d}", .{flags}),
            .mode => |mode| try out.print(gpa, "reply mode {d} {d}", .{ mode.mode, mode.setting }),
        },
    }
    try out.append(gpa, '\n');
}

fn describeMods(gpa: Allocator, out: *std.ArrayList(u8), mods: Mods) !void {
    if (mods.shift) try out.appendSlice(gpa, "shift+");
    if (mods.alt) try out.appendSlice(gpa, "alt+");
    if (mods.ctrl) try out.appendSlice(gpa, "ctrl+");
}

/// Feeds `chunks` in turn, decoding what each completes, then ends the
/// input; returns a line per item.
fn decodeChunks(gpa: Allocator, chunks: []const []const u8) ![]u8 {
    var d: Decoder = .{};
    defer d.deinit(gpa);
    var out: std.ArrayList(u8) = .empty;
    errdefer out.deinit(gpa);
    for (chunks) |chunk| {
        try d.feed(gpa, chunk);
        while (try d.next(gpa, .wait)) |item| try describe(gpa, &out, item);
    }
    while (try d.next(gpa, .flush)) |item| try describe(gpa, &out, item);
    try testing.expectEqual(Pending.none, d.pending());
    return out.toOwnedSlice(gpa);
}

fn expectDecoded(input: []const u8, expected: []const u8) !void {
    const got = try decodeChunks(testing.allocator, &.{input});
    defer testing.allocator.free(got);
    try testing.expectEqualStrings(expected, got);
}

test "text arrives a cluster at a time" {
    try expectDecoded("aé日", "char a\nchar é\nchar 日\n");
    try expectDecoded("e\u{301}x", "char e\u{301}\nchar x\n");
    try expectDecoded("👩\u{200d}🔬", "char 👩\u{200d}\nchar 🔬\n");
    // Bytes that are not UTF-8 type U+FFFD; a C1 control types nothing.
    try expectDecoded("\xffa\xe6\x97b\u{85}", "char \u{fffd}\nchar a\nchar \u{fffd}\nchar b\n");
}

test "control codes are the keys that send them" {
    try expectDecoded("\r\n\t\x7f\x08", "enter\nenter\ntab\nbackspace\nbackspace\n");
    try expectDecoded("\x01\x03\x1a\x00\x1c\x1d\x1e\x1f", "ctrl+char a\nctrl+char c\nctrl+char z\nctrl+char  \n" ++
        "ctrl+char \\\nctrl+char ]\nctrl+char ^\nctrl+char _\n");
}

test "every legacy key form" {
    const cases = [_]struct { []const u8, []const u8 }{
        .{ "\x1b[A", "up" },             .{ "\x1b[B", "down" },
        .{ "\x1b[C", "right" },          .{ "\x1b[D", "left" },
        .{ "\x1bOA", "up" },             .{ "\x1bOD", "left" },
        .{ "\x1b[H", "home" },           .{ "\x1b[F", "end" },
        .{ "\x1bOH", "home" },           .{ "\x1bOF", "end" },
        .{ "\x1b[1~", "home" },          .{ "\x1b[7~", "home" },
        .{ "\x1b[4~", "end" },           .{ "\x1b[8~", "end" },
        .{ "\x1b[2~", "insert" },        .{ "\x1b[3~", "delete" },
        .{ "\x1b[5~", "page_up" },       .{ "\x1b[6~", "page_down" },
        .{ "\x1bOP", "f1" },             .{ "\x1bOQ", "f2" },
        .{ "\x1bOR", "f3" },             .{ "\x1bOS", "f4" },
        .{ "\x1b[P", "f1" },             .{ "\x1b[S", "f4" },
        .{ "\x1b[11~", "f1" },           .{ "\x1b[12~", "f2" },
        .{ "\x1b[13~", "f3" },           .{ "\x1b[14~", "f4" },
        .{ "\x1b[15~", "f5" },           .{ "\x1b[17~", "f6" },
        .{ "\x1b[18~", "f7" },           .{ "\x1b[19~", "f8" },
        .{ "\x1b[20~", "f9" },           .{ "\x1b[21~", "f10" },
        .{ "\x1b[23~", "f11" },          .{ "\x1b[24~", "f12" },
        .{ "\x1b[[A", "f1" },            .{ "\x1b[[E", "f5" },
        .{ "\x1bOM", "enter" },          .{ "\x1b[Z", "shift+tab" },
        .{ "\x1b[1;2A", "shift+up" },    .{ "\x1b[1;3B", "alt+down" },
        .{ "\x1b[1;5C", "ctrl+right" },  .{ "\x1b[1;8D", "shift+alt+ctrl+left" },
        .{ "\x1b[1;5H", "ctrl+home" },   .{ "\x1b[1;2F", "shift+end" },
        .{ "\x1b[1;5P", "ctrl+f1" },     .{ "\x1b[1;2R", "shift+f3" },
        .{ "\x1b[3;5~", "ctrl+delete" }, .{ "\x1b[6;3~", "alt+page_down" },
        .{ "\x1b[24;2~", "shift+f12" },  .{ "\x1b[1;5Z", "shift+ctrl+tab" },
        .{ "\x1b[1;9A", "up" }, // meta, which is dropped
        .{ "\x1b[27;5;97~", "ctrl+char a" }, // modifyOtherKeys
    };
    inline for (cases) |case| try expectDecoded(case[0], case[1] ++ "\n");
}

test "Alt arrives as an ESC prefix" {
    try expectDecoded("\x1ba\x1bA\x1bé\x1b ", "alt+char a\nalt+char A\nalt+char é\nalt+char  \n");
    try expectDecoded("\x1b\x01\x1b\r\x1b\x7f", "alt+ctrl+char a\nalt+enter\nalt+backspace\n");
    try expectDecoded("\x1b\x1b[A\x1b\x1bOP", "alt+up\nalt+f1\n");
    try expectDecoded("\x1b\x1bx", "alt+escape\nchar x\n");
    // ESC before a sequence that is not a key is Escape on its own.
    try expectDecoded("\x1b\x1b[?62c", "escape\nreply device attributes\n");
    try expectDecoded("\x1bO\x01", "alt+char O\nctrl+char a\n");
}

test "kitty keyboard protocol keys" {
    const cases = [_]struct { []const u8, []const u8 }{
        .{ "\x1b[27u", "escape" },
        .{ "\x1b[97;5u", "ctrl+char a" },
        .{ "\x1b[97;6u", "shift+ctrl+char a" },
        .{ "\x1b[97:65;6u", "shift+ctrl+char a" }, // a control chord names its own key
        .{ "\x1b[97:65;4u", "shift+alt+char A" }, // a key that types types its shifted key
        .{ "\x1b[97;4u", "shift+alt+char a" }, // a terminal not asked to name it
        .{ "\x1b[97;7:1u", "alt+ctrl+char a" }, // a press
        .{ "\x1b[97;5:2u", "ctrl+char a" }, // a repeat
        .{ "\x1b[233;3u", "alt+char é" },
        .{ "\x1b[32;5u", "ctrl+char  " },
        .{ "\x1b[13;2u", "shift+enter" },
        .{ "\x1b[9;5u", "ctrl+tab" },
        .{ "\x1b[127;3u", "alt+backspace" },
        .{ "\x1b[57414u", "enter" },
        .{ "\x1b[57417;5u", "ctrl+left" },
        .{ "\x1b[57426u", "delete" },
        .{ "\x1b[57399u", "char 0" },
        .{ "\x1b[57413;5u", "ctrl+char +" },
        .{ "\x1b[1;5A", "ctrl+up" },
        .{ "\x1b[97;69u", "ctrl+char a" }, // with caps lock, which is dropped
    };
    inline for (cases) |case| try expectDecoded(case[0], case[1] ++ "\n");
    // A release, a modifier alone, a lock and F13 are no key at all.
    try expectDecoded("\x1b[97;5:3u\x1b[57441;2u\x1b[57358u\x1b[57376u\x1b[0u", "");
}

test "mouse reports" {
    const cases = [_]struct { []const u8, []const u8 }{
        .{ "\x1b[<0;5;3M", "mouse left press 4,2" },
        .{ "\x1b[<0;5;3m", "mouse left release 4,2" },
        .{ "\x1b[<1;1;1M", "mouse middle press 0,0" },
        .{ "\x1b[<2;1;1M", "mouse right press 0,0" },
        .{ "\x1b[<32;6;3M", "mouse left drag 5,2" },
        .{ "\x1b[<34;6;3M", "mouse right drag 5,2" },
        .{ "\x1b[<35;6;3M", "mouse none move 5,2" },
        .{ "\x1b[<64;9;9M", "mouse wheel_up press 8,8" },
        .{ "\x1b[<65;9;9M", "mouse wheel_down press 8,8" },
        .{ "\x1b[<66;9;9M", "mouse wheel_left press 8,8" },
        .{ "\x1b[<67;9;9M", "mouse wheel_right press 8,8" },
        .{ "\x1b[<4;1;1M", "shift+mouse left press 0,0" },
        .{ "\x1b[<24;1;1M", "alt+ctrl+mouse left press 0,0" },
        .{ "\x1b[<0;70000;2M", "mouse left press 65535,1" },
        .{ "\x1b[M !!", "mouse left press 0,0" }, // X10
        .{ "\x1b[M\"*%", "mouse right press 9,4" },
        .{ "\x1b[M#!!", "mouse none release 0,0" },
        .{ "\x1b[M@!!", "mouse left drag 0,0" },
        .{ "\x1b[M`!!", "mouse wheel_up press 0,0" },
    };
    inline for (cases) |case| try expectDecoded(case[0], case[1] ++ "\n");
    // No cell 0, no buttons past the wheel's, and a wheel never releases.
    try expectDecoded("\x1b[<0;0;1M\x1b[<128;1;1M\x1b[<64;1;1m\x1b[<0;1M", "");
}

test "a bracketed paste is one event, its line endings made LF" {
    try expectDecoded("a\x1b[200~one\r\ntwo\rthree\nfour\x1b[201~b", "char a\npaste one\ntwo\nthree\nfour\nchar b\n");
    // Escapes inside a paste are its text.
    try expectDecoded("\x1b[200~\x1b[A\x1b\x1b[201~", "paste \x1b[A\x1b\n");
    try expectDecoded("\x1b[200~\x1b[201~", "paste \n");
    // A CR LF split across feeds is one line ending.
    const got = try decodeChunks(testing.allocator, &.{ "\x1b[200~one\r", "\ntwo\x1b[20", "1~" });
    defer testing.allocator.free(got);
    try testing.expectEqualStrings("paste one\ntwo\n", got);
}

test "replies to queries are consumed among typed keys" {
    try expectDecoded(
        "a\x1b[?1ub\x1b[?62;22c\x1b[?2027;1$yc\x1b[>1;10;0c\x1b[?25$y",
        "char a\nreply keyboard flags 1\nchar b\nreply device attributes\nreply mode 2027 1\nchar c\nreply mode 25 0\n",
    );
    // A cursor position report is not F3; nothing asks for one.
    try expectDecoded("\x1b[12;40R", "");
}

test "unknown and malformed sequences decode to nothing" {
    try expectDecoded("\x1b[99X\x1b[I\x1b[O\x1bOz\x1b[201~x", "char x\n");
    // A byte no CSI holds ends it: what came before was not a sequence.
    try expectDecoded("\x1b[1\x01", "ctrl+char a\n");
    try expectDecoded("\x1b[\x1b[A", "up\n");
    // A sequence that never ends is dropped once it is longer than any key's.
    const got = try decodeChunks(testing.allocator, &.{ "\x1b[" ++ "1;" ** 70, "x" });
    defer testing.allocator.free(got);
    try testing.expectEqualStrings("char x\n", got);
}

test "a lone ESC is Escape once nothing follows" {
    const gpa = testing.allocator;
    var d: Decoder = .{};
    defer d.deinit(gpa);
    try d.feed(gpa, "\x1b");
    try testing.expectEqual(@as(?Item, null), try d.next(gpa, .wait));
    try testing.expectEqual(Pending.escape, d.pending());
    const escape = (try d.next(gpa, .flush)).?;
    try testing.expectEqual(KeyCode.escape, escape.event.key.code);
    try testing.expectEqual(Pending.none, d.pending());
    // Within the wait, the next byte makes it Alt.
    try d.feed(gpa, "\x1b");
    try testing.expectEqual(@as(?Item, null), try d.next(gpa, .wait));
    try d.feed(gpa, "x");
    const alt = (try d.next(gpa, .wait)).?;
    try testing.expectEqualStrings("x", alt.event.key.text);
    try testing.expect(alt.event.key.mods.alt);
    // Two ESCs wait as one does.
    try d.feed(gpa, "\x1b\x1b");
    try testing.expectEqual(@as(?Item, null), try d.next(gpa, .wait));
    try testing.expectEqual(Pending.escape, d.pending());
    // Part of a sequence waits for the rest of it.
    try d.feed(gpa, "[1;5");
    try testing.expectEqual(@as(?Item, null), try d.next(gpa, .wait));
    try testing.expectEqual(Pending.partial, d.pending());
    try d.feed(gpa, "A");
    const up = (try d.next(gpa, .wait)).?;
    try testing.expectEqual(KeyCode.up, up.event.key.code);
    try testing.expect(up.event.key.mods.alt and up.event.key.mods.ctrl);
}

test "Alt-[ and Alt-Shift-O wait as a lone ESC does" {
    const gpa = testing.allocator;
    const cases = [_]struct { []const u8, []const u8 }{
        .{ "\x1b[", "alt+char [\n" },
        .{ "\x1bO", "alt+char O\n" },
        .{ "\x1b\x1b[", "alt+char [\n" },
        .{ "\x1b\x1bO", "alt+char O\n" },
    };
    for (cases) |case| {
        var d: Decoder = .{};
        defer d.deinit(gpa);
        try d.feed(gpa, case[0]);
        try testing.expectEqual(@as(?Item, null), try d.next(gpa, .wait));
        try testing.expectEqual(Pending.escape, d.pending());
        var out: std.ArrayList(u8) = .empty;
        defer out.deinit(gpa);
        while (try d.next(gpa, .flush)) |item| try describe(gpa, &out, item);
        try testing.expectEqualStrings(case[1], out.items);
    }
    // A byte more no key press sends: the rest of the sequence may come later.
    var longer: Decoder = .{};
    defer longer.deinit(gpa);
    try longer.feed(gpa, "\x1b[1");
    try testing.expectEqual(@as(?Item, null), try longer.next(gpa, .wait));
    try testing.expectEqual(Pending.partial, longer.pending());
}

test "at the end of input, what is left decodes as it stands" {
    try expectDecoded("\x1b", "escape\n");
    try expectDecoded("\x1b\x1b", "alt+escape\n");
    try expectDecoded("\x1b[", "alt+char [\n");
    try expectDecoded("\x1b[1;", "alt+char [\nchar 1\nchar ;\n");
    try expectDecoded("\x1bO", "alt+char O\n");
    try expectDecoded("\x1b[[", "alt+char [\nchar [\n");
    try expectDecoded("\x1b[M!", "alt+char [\nchar M\nchar !\n");
    try expectDecoded("a\xe6\x97", "char a\nchar \u{fffd}\n");
    try expectDecoded("\x1b\xe6\x97", "alt+char \u{fffd}\n");
    try expectDecoded("\x1b[200~cut off\x1b[20", "paste cut off\x1b[20\n");
}

test "a sequence split at every byte decodes the same" {
    const gpa = testing.allocator;
    const input = "a日\x1b[1;5A\x1b[?1u\x1bOP\x1b[<0;5;3M\x1b[200~pasted\r\nline\x1b[201~" ++
        "\x1b[97;5u\x1bb\x1b\x1b[B\x1b[?62;22c\x1b[3;5~\x1b[M !!😀\x1b[[A\r";
    const whole = try decodeChunks(gpa, &.{input});
    defer gpa.free(whole);
    try testing.expectEqualStrings(
        "char a\nchar 日\nctrl+up\nreply keyboard flags 1\nf1\nmouse left press 4,2\npaste pasted\nline\n" ++
            "ctrl+char a\nalt+char b\nalt+down\nreply device attributes\nctrl+delete\nmouse left press 0,0\nchar 😀\nf1\nenter\n",
        whole,
    );
    for (1..input.len) |split| {
        const got = try decodeChunks(gpa, &.{ input[0..split], input[split..] });
        defer gpa.free(got);
        errdefer std.debug.print("split at {d}\n", .{split});
        try testing.expectEqualStrings(whole, got);
    }
    var bytes: [input.len][]const u8 = undefined;
    for (&bytes, 0..) |*chunk, i| chunk.* = input[i..][0..1];
    const one_at_a_time = try decodeChunks(gpa, &bytes);
    defer gpa.free(one_at_a_time);
    try testing.expectEqualStrings(whole, one_at_a_time);
}
