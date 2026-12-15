//! The `std.tui` engine: the terminal session, one per process
//! (`plan/terminal.md`).
//!
//! While a session is open it owns stdin and stdout. Drawing goes into the
//! back buffer of a `Screen` (`screen.zig`), and `present` writes what changed
//! in one write. Input goes through the one `Decoder` (`input.zig`), and text
//! is measured by `text.zig`. The platform files move the bytes:
//! `windows.zig` on Windows, `posix.zig` on Linux and macOS.
//!
//! A session is headless when neither stdin nor stdout is a terminal. It
//! changes no mode and asks nothing: it sizes the screen 80×24, reads stdin's
//! bytes as typed input, and writes the same stream to stdout, with 24-bit
//! color as such. So its output depends only on the program and its input,
//! and a terminal program runs under pipes, which is how the program suite
//! drives it.
//!
//! TODO: Phase 4 writes the terminal backends. Until then a terminal on
//! either stream makes `enter` `error.Unsupported`.
//!
//! Every `pub fn` runs on the Doxa program's one thread. The exit hook may run
//! anywhere, in a signal handler or an exception filter, so it reads only
//! `open` and writes a constant.

const std = @import("std");
const builtin = @import("builtin");
const input = @import("input.zig");
const screen = @import("screen.zig");
const text = @import("text.zig");

const Allocator = std.mem.Allocator;

const gpa = std.heap.smp_allocator;

/// What moves a session's bytes. Null where no terminal exists, such as wasi
/// or freestanding: no backend compiles there, and `enter` is
/// `error.Unsupported`.
const platform: ?type = switch (builtin.os.tag) {
    .windows => @import("windows.zig"),
    .linux, .macos => @import("posix.zig"),
    else => null,
};

pub const Error = error{
    NotOpenForReading,
    NotOpenForWriting,
    Unsupported,
    OutOfMemory,
    ReadFailed,
    WriteFailed,
};

/// Ends the program with the runtime's out-of-memory fault (`docs/zig.md`,
/// "Runtime services"): a draw call has no error result to return it through.
extern fn doxa_out_of_memory() callconv(.c) noreturn;

extern fn doxa_on_exit(hook: *const fn () callconv(.c) void) callconv(.c) void;

/// The alternate screen, a hidden cursor, bracketed paste.
const enter_sequence = "\x1b[?1049h\x1b[?25l\x1b[?2004h";

/// What `leave` and the exit hook write. CAN abandons any escape sequence a
/// present left half-written, and ending synchronized output first means a
/// frame cut off mid-write holds back neither this nor a fault's line after
/// it. Then the style is reset, mouse reporting and bracketed paste are
/// turned off, the cursor shown, and the alternate screen left.
/// TODO: Phase 4 pops the kitty keyboard flags when `enter` pushed them.
const restore_sequence = "\x18\x1b[?2026l\x1b[0m\x1b[?1006l\x1b[?1002l\x1b[?2004l\x1b[?25h\x1b[?1049l";

const mouse_on = "\x1b[?1002h\x1b[?1006h";
const mouse_off = "\x1b[?1006l\x1b[?1002l";

const headless_width = 80;
const headless_height = 24;

/// How long an ESC waits for the rest of a sequence before it is a key:
/// Escape, or Alt-[ or Alt-Shift-O with the byte after it
/// (`input.Pending.escape`).
const escape_wait_ms = 25;

/// The most input a poll reads before decoding it. A poll returns once it
/// has an event, so a flood of keys never holds a frame back; a paste is one
/// event, read on until it ends.
const max_take = 64 * 1024;

var session: ?Session = null;
/// A session is open: the exit hook has something to restore.
var open = std.atomic.Value(bool).init(false);
var hooked = false;

fn current() ?*Session {
    return if (session) |*s| s else null;
}

fn back() ?*screen.Buffer {
    const s = current() orelse return null;
    return &s.screen.back;
}

fn outOfMemory() noreturn {
    doxa_out_of_memory();
}

// ---------------------------------------------------------------------------
// The session
// ---------------------------------------------------------------------------

/// Opens a session. With one open, it does nothing.
pub fn enter() Error!void {
    const p = platform orelse return error.Unsupported;
    if (session != null) return;
    try p.open();
    var s: Session = .{};
    errdefer s.deinit(gpa);
    s.screen.truecolor = true;
    try s.screen.resize(gpa, headless_width, headless_height);
    if (!hooked) {
        doxa_on_exit(&restoreOnExit);
        hooked = true;
    }
    open.store(true, .release);
    p.write(enter_sequence) catch |err| {
        open.store(false, .release);
        return err;
    };
    session = s;
}

/// Restores everything `enter` changed and closes the session, even when the
/// restore cannot be written. Without a session, it does nothing.
pub fn leave() Error!void {
    const p = platform orelse return;
    const s = current() orelse return;
    defer {
        s.deinit(gpa);
        session = null;
    }
    const written = p.write(restore_sequence);
    open.store(false, .release);
    return written;
}

/// Restores the terminal however the program ends, before the ending writes
/// anything (`docs/zig.md`, "Runtime services").
fn restoreOnExit() callconv(.c) void {
    if (!open.swap(false, .acq_rel)) return;
    const p = platform orelse return;
    p.writeRaw(restore_sequence);
}

/// The screen's size; 0×0 outside a session.
pub fn size() struct { width: i64, height: i64 } {
    const buffer = back() orelse return .{ .width = 0, .height = 0 };
    return .{ .width = buffer.width, .height = buffer.height };
}

/// Mouse reporting, button presses and drags, reported in SGR form.
pub fn setMouse(on: bool) Error!void {
    const p = platform orelse return error.NotOpenForWriting;
    const s = current() orelse return error.NotOpenForWriting;
    if (s.mouse == on) return;
    try p.write(if (on) mouse_on else mouse_off);
    s.mouse = on;
}

// ---------------------------------------------------------------------------
// Drawing: outside a session the screen is 0×0, so a draw changes nothing.
// ---------------------------------------------------------------------------

pub fn clear() void {
    const buffer = back() orelse return;
    buffer.clear();
}

pub fn print(x: i64, y: i64, s: []const u8, style: i64) i64 {
    const buffer = back() orelse return x;
    return buffer.print(gpa, x, y, s, decodeStyle(style)) catch outOfMemory();
}

pub fn fill(area: screen.Rect, s: []const u8, style: i64) void {
    const buffer = back() orelse return;
    buffer.fill(gpa, area, s, decodeStyle(style)) catch outOfMemory();
}

/// `border` is the discriminant of `tui.doxa`'s `Border`, whose variants are
/// in `screen.Border`'s order.
pub fn box(area: screen.Rect, border: i64, style: i64) void {
    const buffer = back() orelse return;
    buffer.box(gpa, area, std.enums.fromInt(screen.Border, border).?, decodeStyle(style)) catch outOfMemory();
}

/// Where the cursor shows after `present`; a point off the screen hides it.
pub fn showCursor(x: i64, y: i64) void {
    const s = current() orelse return;
    const on = x >= 0 and x <= std.math.maxInt(u16) and y >= 0 and y <= std.math.maxInt(u16);
    s.screen.cursor = if (on) .{ .x = @intCast(x), .y = @intCast(y) } else null;
}

pub fn hideCursor() void {
    const s = current() orelse return;
    s.screen.cursor = null;
}

pub fn repaint() void {
    const s = current() orelse return;
    s.screen.repaint();
}

/// Writes what changed since the last present, in one write. A frame that
/// could not be written whole leaves the terminal unknown, so the next
/// present repaints.
pub fn present() Error!void {
    const p = platform orelse return error.NotOpenForWriting;
    const s = current() orelse return error.NotOpenForWriting;
    s.frame.clearRetainingCapacity();
    try s.screen.present(gpa, &s.frame);
    if (s.frame.items.len == 0) return;
    p.write(s.frame.items) catch |err| {
        s.screen.repaint();
        return err;
    };
}

/// The style `Style.code()` in `tui.doxa` encodes: the attribute flags in the
/// low 6 bits, then the background's color code plus one in the next 26, then
/// the foreground's from bit 32.
fn decodeStyle(code: i64) screen.Style {
    const bits: u64 = @bitCast(code);
    const color_mask = (1 << 26) - 1;
    return .{
        .fg = decodeColor(@as(i64, @intCast((bits >> 32) & color_mask)) - 1),
        .bg = decodeColor(@as(i64, @intCast((bits >> 6) & color_mask)) - 1),
        .attributes = @bitCast(@as(u8, @intCast(bits & 0x3f))),
    };
}

/// The color `Color.code()` in `tui.doxa` encodes: -1 the terminal's own,
/// 0–255 a palette entry, and 2²⁴ + 0xRRGGBB 24-bit color. No other code is
/// made there; any other is the terminal's own.
fn decodeColor(code: i64) screen.Color {
    if (code >= 0 and code < 256) return .{ .index = @intCast(code) };
    if (code >= 1 << 24 and code < 1 << 25) {
        const rgb: u24 = @intCast(code - (1 << 24));
        return .{ .rgb = .{ .r = @truncate(rgb >> 16), .g = @truncate(rgb >> 8), .b = @truncate(rgb) } };
    }
    return .default;
}

// ---------------------------------------------------------------------------
// Text, measured as the session's terminal draws it: by code point until the
// cluster widths of Phase 7.
// ---------------------------------------------------------------------------

pub fn width(s: []const u8) i64 {
    return @intCast(text.width(s));
}

pub fn fit(s: []const u8, columns: i64) i64 {
    return @intCast(text.fit(s, if (columns < 0) 0 else @intCast(columns)));
}

pub fn nextBoundary(s: []const u8, offset: i64) i64 {
    if (offset < 0) return 0;
    return @intCast(text.nextBoundary(s, @intCast(offset)));
}

pub fn previousBoundary(s: []const u8, offset: i64) i64 {
    if (offset <= 0) return 0;
    return @intCast(text.previousBoundary(s, @intCast(offset)));
}

// ---------------------------------------------------------------------------
// Input
// ---------------------------------------------------------------------------

/// What one `poll` collected, an event per index, for the block to build into
/// an `Event[]`; `ended` is the end of input. The slices stay valid until the
/// next poll.
pub const Polled = struct {
    ended: bool = false,
    kinds: []const i64 = &.{},
    codes: []const i64 = &.{},
    texts: []const []const u8 = &.{},
    xs: []const i64 = &.{},
    ys: []const i64 = &.{},
    buttons: []const i64 = &.{},
    actions: []const i64 = &.{},
    shifts: []const bool = &.{},
    alts: []const bool = &.{},
    ctrls: []const bool = &.{},
};

/// An event's kind in `Polled.kinds`: the discriminant of `tui.doxa`'s
/// `EventKind`, whose variants are in the same order.
const Kind = enum(i64) { key, paste, mouse, resize };

/// Every event that is ready, waiting up to `timeout_ms` for the first: 0
/// does not wait, and a negative timeout waits indefinitely.
pub fn poll(timeout_ms: i64) Error!Polled {
    const p = platform orelse return error.NotOpenForReading;
    const s = current() orelse return error.NotOpenForReading;
    return s.poll(gpa, p, timeout_ms);
}

const Session = struct {
    screen: screen.Screen = .{},
    decoder: input.Decoder = .{},
    /// The frame `present` writes, kept to reuse its memory.
    frame: std.ArrayList(u8) = .empty,
    collected: Collected = .{},
    mouse: bool = false,
    /// Stdin has ended: once the decoder has given up what it held, a poll
    /// is the end of input.
    eof: bool = false,
    /// When the ESC the decoder holds becomes a key.
    escape_deadline: ?u64 = null,

    fn deinit(s: *Session, allocator: Allocator) void {
        s.screen.deinit(allocator);
        s.decoder.deinit(allocator);
        s.frame.deinit(allocator);
        s.collected.deinit(allocator);
    }

    /// `source` is the platform, or a test's script: `wait(ms)` says whether
    /// a read would return within `ms` milliseconds (null waits however long
    /// it takes), `read` returns 0 at the end of input, and `now` is a
    /// monotonic clock in milliseconds.
    fn poll(s: *Session, allocator: Allocator, source: anytype, timeout_ms: i64) Error!Polled {
        s.collected.clear();
        const deadline: ?u64 = if (timeout_ms < 0) null else source.now() +| @as(u64, @intCast(timeout_ms));
        while (true) {
            try s.take(allocator, source);
            if (s.collected.count() != 0 or s.eof) break;
            const now = source.now();
            if (s.escape_deadline) |due| if (now >= due) {
                // Nothing followed in time: what the ESC began is a key.
                try s.decode(allocator, .flush, now);
                continue;
            };
            if (deadline) |due| if (now >= due) break;
            const wake = earlier(deadline, s.escape_deadline);
            _ = try source.wait(if (wake) |due| due - now else null);
        }
        // At the end of input what is left decodes as it stands; once nothing
        // is, the poll is the end itself.
        if (s.eof) try s.decode(allocator, .flush, source.now());
        if (s.eof and s.collected.count() == 0) return .{ .ended = true };
        return s.collected.view(allocator);
    }

    /// Reads what stdin has ready, without waiting, and decodes it.
    fn take(s: *Session, allocator: Allocator, source: anytype) Error!void {
        var taken: usize = 0;
        while (!s.eof and taken < max_take and try source.wait(0)) {
            var buffer: [4096]u8 = undefined;
            const count = try source.read(&buffer);
            if (count == 0) {
                s.eof = true;
            } else {
                try s.decoder.feed(allocator, buffer[0..count]);
            }
            taken += count;
        }
        try s.decode(allocator, .wait, source.now());
    }

    /// Collects every event the decoder can give up, and starts an ESC's
    /// 25 ms when it is first left over.
    fn decode(s: *Session, allocator: Allocator, then: input.Then, now: u64) Error!void {
        while (try s.decoder.next(allocator, then)) |item| switch (item) {
            .event => |event| try s.collected.add(allocator, event),
            // A headless session asks nothing, and a reply is never input.
            .reply => {},
        };
        if (s.decoder.pending() != .escape) {
            s.escape_deadline = null;
        } else if (s.escape_deadline == null) {
            s.escape_deadline = now + escape_wait_ms;
        }
    }
};

fn earlier(a: ?u64, b: ?u64) ?u64 {
    const first = a orelse return b;
    const second = b orelse return a;
    return @min(first, second);
}

/// The events one poll collected, as `Polled`'s arrays.
const Collected = struct {
    kinds: std.ArrayList(i64) = .empty,
    codes: std.ArrayList(i64) = .empty,
    xs: std.ArrayList(i64) = .empty,
    ys: std.ArrayList(i64) = .empty,
    buttons: std.ArrayList(i64) = .empty,
    actions: std.ArrayList(i64) = .empty,
    shifts: std.ArrayList(bool) = .empty,
    alts: std.ArrayList(bool) = .empty,
    ctrls: std.ArrayList(bool) = .empty,
    /// Every event's text, end to end, and where each one's ends: the
    /// decoder's slices last only until its next call.
    text: std.ArrayList(u8) = .empty,
    ends: std.ArrayList(usize) = .empty,
    /// `text` cut at `ends`, once collecting is done.
    texts: std.ArrayList([]const u8) = .empty,

    const Row = struct {
        kind: Kind,
        code: i64 = 0,
        text: []const u8 = "",
        x: i64 = 0,
        y: i64 = 0,
        button: i64 = 0,
        action: i64 = 0,
        mods: input.Mods = .{},
    };

    fn deinit(c: *Collected, allocator: Allocator) void {
        inline for (std.meta.fields(Collected)) |field| @field(c, field.name).deinit(allocator);
    }

    fn clear(c: *Collected) void {
        inline for (std.meta.fields(Collected)) |field| @field(c, field.name).clearRetainingCapacity();
    }

    fn count(c: *const Collected) usize {
        return c.kinds.items.len;
    }

    fn add(c: *Collected, allocator: Allocator, event: input.Event) Allocator.Error!void {
        try c.push(allocator, switch (event) {
            .key => |key| .{ .kind = .key, .code = @intFromEnum(key.code), .text = key.text, .mods = key.mods },
            .paste => |paste| .{ .kind = .paste, .text = paste },
            .mouse => |mouse| .{
                .kind = .mouse,
                .x = mouse.x,
                .y = mouse.y,
                .button = @intFromEnum(mouse.button),
                .action = @intFromEnum(mouse.action),
                .mods = mouse.mods,
            },
        });
    }

    /// Appends one event to every array, all or none, so the arrays always
    /// line up.
    fn push(c: *Collected, allocator: Allocator, row: Row) Allocator.Error!void {
        inline for (.{ &c.kinds, &c.codes, &c.xs, &c.ys, &c.buttons, &c.actions, &c.shifts, &c.alts, &c.ctrls, &c.ends }) |list| {
            try list.ensureUnusedCapacity(allocator, 1);
        }
        try c.text.appendSlice(allocator, row.text);
        c.kinds.appendAssumeCapacity(@intFromEnum(row.kind));
        c.codes.appendAssumeCapacity(row.code);
        c.xs.appendAssumeCapacity(row.x);
        c.ys.appendAssumeCapacity(row.y);
        c.buttons.appendAssumeCapacity(row.button);
        c.actions.appendAssumeCapacity(row.action);
        c.shifts.appendAssumeCapacity(row.mods.shift);
        c.alts.appendAssumeCapacity(row.mods.alt);
        c.ctrls.appendAssumeCapacity(row.mods.ctrl);
        c.ends.appendAssumeCapacity(c.text.items.len);
    }

    fn view(c: *Collected, allocator: Allocator) Allocator.Error!Polled {
        try c.texts.ensureTotalCapacity(allocator, c.ends.items.len);
        c.texts.clearRetainingCapacity();
        var start: usize = 0;
        for (c.ends.items) |end| {
            c.texts.appendAssumeCapacity(c.text.items[start..end]);
            start = end;
        }
        return .{
            .kinds = c.kinds.items,
            .codes = c.codes.items,
            .texts = c.texts.items,
            .xs = c.xs.items,
            .ys = c.ys.items,
            .buttons = c.buttons.items,
            .actions = c.actions.items,
            .shifts = c.shifts.items,
            .alts = c.alts.items,
            .ctrls = c.ctrls.items,
        };
    }
};

// ---------------------------------------------------------------------------
// Tests
// ---------------------------------------------------------------------------

const testing = std.testing;

/// Input on a schedule: each chunk arrives at its time, on a clock that moves
/// only while the session waits. An empty chunk is the end of input.
const Script = struct {
    chunks: []const Chunk,
    next: usize = 0,
    clock: u64 = 0,

    const Chunk = struct { at: u64, bytes: []const u8 };

    fn now(script: *Script) u64 {
        return script.clock;
    }

    fn wait(script: *Script, ms: ?u64) Error!bool {
        if (script.next == script.chunks.len) {
            // A script with no end of input, waited on forever.
            script.clock += ms orelse return error.ReadFailed;
            return false;
        }
        const arrival = script.chunks[script.next].at;
        if (arrival <= script.clock) return true;
        if (ms) |limit| if (arrival > script.clock + limit) {
            script.clock += limit;
            return false;
        };
        script.clock = arrival;
        return true;
    }

    fn read(script: *Script, buffer: []u8) Error!usize {
        const chunk = script.chunks[script.next];
        script.next += 1;
        @memcpy(buffer[0..chunk.bytes.len], chunk.bytes);
        return chunk.bytes.len;
    }
};

/// Polls `script` as a session would, a line per key (`code 'text'` and its
/// modifiers) or `ended`.
fn expectPoll(s: *Session, script: *Script, timeout_ms: i64, expected: []const u8) !void {
    const polled = try s.poll(testing.allocator, script, timeout_ms);
    var lines: std.ArrayList(u8) = .empty;
    defer lines.deinit(testing.allocator);
    if (polled.ended) try lines.appendSlice(testing.allocator, "ended\n");
    for (polled.kinds, 0..) |kind, i| {
        try testing.expectEqual(Kind.key, @as(Kind, @enumFromInt(kind)));
        try lines.print(testing.allocator, "{t} '{s}'", .{ @as(input.KeyCode, @enumFromInt(polled.codes[i])), polled.texts[i] });
        if (polled.shifts[i]) try lines.appendSlice(testing.allocator, " shift");
        if (polled.alts[i]) try lines.appendSlice(testing.allocator, " alt");
        if (polled.ctrls[i]) try lines.appendSlice(testing.allocator, " ctrl");
        try lines.append(testing.allocator, '\n');
    }
    try testing.expectEqualStrings(expected, lines.items);
}

test "a poll returns every event that is ready, and the end of input after them" {
    var s: Session = .{};
    defer s.deinit(testing.allocator);
    var script: Script = .{ .chunks = &.{ .{ .at = 0, .bytes = "ab\x1b[1;5A" }, .{ .at = 0, .bytes = "" } } };
    try expectPoll(&s, &script, -1, "char 'a'\nchar 'b'\nup '' ctrl\n");
    try expectPoll(&s, &script, -1, "ended\n");
    try expectPoll(&s, &script, 0, "ended\n");
}

test "a poll that times out is empty, and one of 0 does not wait" {
    var s: Session = .{};
    defer s.deinit(testing.allocator);
    var script: Script = .{ .chunks = &.{ .{ .at = 100, .bytes = "x" }, .{ .at = 100, .bytes = "" } } };
    try expectPoll(&s, &script, 30, "");
    try testing.expectEqual(@as(u64, 30), script.clock);
    try expectPoll(&s, &script, 0, "");
    try testing.expectEqual(@as(u64, 30), script.clock);
    try expectPoll(&s, &script, -1, "char 'x'\n");
    try testing.expectEqual(@as(u64, 100), script.clock);
    try expectPoll(&s, &script, -1, "ended\n");
}

test "a lone ESC is Escape once 25 ms pass with nothing after it" {
    var s: Session = .{};
    defer s.deinit(testing.allocator);
    var script: Script = .{ .chunks = &.{ .{ .at = 0, .bytes = "\x1b" }, .{ .at = 40, .bytes = "x" }, .{ .at = 40, .bytes = "" } } };
    try expectPoll(&s, &script, -1, "escape ''\n");
    try testing.expectEqual(@as(u64, 25), script.clock);
    try expectPoll(&s, &script, -1, "char 'x'\n");
}

test "a byte within 25 ms of an ESC makes it Alt" {
    var s: Session = .{};
    defer s.deinit(testing.allocator);
    var script: Script = .{ .chunks = &.{ .{ .at = 0, .bytes = "\x1b" }, .{ .at = 10, .bytes = "x" }, .{ .at = 10, .bytes = "" } } };
    try expectPoll(&s, &script, -1, "char 'x' alt\n");
}

test "a lone ESC waits out polls that do not wait, and its 25 ms count from its arrival" {
    var s: Session = .{};
    defer s.deinit(testing.allocator);
    var script: Script = .{ .chunks = &.{ .{ .at = 0, .bytes = "\x1b" }, .{ .at = 100, .bytes = "" } } };
    try expectPoll(&s, &script, 0, "");
    try expectPoll(&s, &script, 10, "");
    try testing.expectEqual(@as(u64, 10), script.clock);
    // Due at 25 ms: a poll that would wait until 30 returns it then.
    try expectPoll(&s, &script, 20, "escape ''\n");
    try testing.expectEqual(@as(u64, 25), script.clock);
}

test "Alt-[ alone is Alt-[ once 25 ms pass, and the next key is its own" {
    var s: Session = .{};
    defer s.deinit(testing.allocator);
    var script: Script = .{ .chunks = &.{ .{ .at = 0, .bytes = "\x1b[" }, .{ .at = 1000, .bytes = "a" }, .{ .at = 1000, .bytes = "" } } };
    try expectPoll(&s, &script, 100, "char '[' alt\n");
    try testing.expectEqual(@as(u64, 25), script.clock);
    try expectPoll(&s, &script, -1, "char 'a'\n");
    try expectPoll(&s, &script, -1, "ended\n");
}

test "a sequence split across reads waits for the rest, however long" {
    var s: Session = .{};
    defer s.deinit(testing.allocator);
    var script: Script = .{ .chunks = &.{ .{ .at = 0, .bytes = "\x1b[1;5" }, .{ .at = 500, .bytes = "A" }, .{ .at = 500, .bytes = "" } } };
    try expectPoll(&s, &script, -1, "up '' ctrl\n");
    try testing.expectEqual(@as(u64, 500), script.clock);
}

test "every kind of event crosses, and a reply is never one" {
    var s: Session = .{};
    defer s.deinit(testing.allocator);
    var script: Script = .{ .chunks = &.{
        .{ .at = 0, .bytes = "\x1b[?62c\x1bx\x1b[200~two\r\nlines\x1b[201~\x1b[<35;5;3M\x1b[?1u" },
        .{ .at = 0, .bytes = "" },
    } };
    const polled = try s.poll(testing.allocator, &script, -1);
    try testing.expectEqualSlices(i64, &.{ 0, 1, 2 }, polled.kinds);
    try testing.expectEqualStrings("x", polled.texts[0]);
    try testing.expectEqualStrings("two\nlines", polled.texts[1]);
    try testing.expectEqualStrings("", polled.texts[2]);
    try testing.expectEqualSlices(bool, &.{ false, false, false }, polled.shifts);
    try testing.expectEqualSlices(bool, &.{ true, false, false }, polled.alts);
    try testing.expectEqualSlices(bool, &.{ false, false, false }, polled.ctrls);
    try testing.expectEqualSlices(i64, &.{ 0, 0, 4 }, polled.xs);
    try testing.expectEqualSlices(i64, &.{ 0, 0, 2 }, polled.ys);
    try testing.expectEqual(@as(i64, @intFromEnum(input.MouseButton.none)), polled.buttons[2]);
    try testing.expectEqual(@as(i64, @intFromEnum(input.MouseAction.move)), polled.actions[2]);
}

test "styles and colors decode as tui.doxa encodes them" {
    // `Style.code()`: flags + 2^6 * (background + 1) + 2^32 * (foreground + 1).
    const fg: i64 = (1 << 24) + 0x010203;
    const bg: i64 = 4;
    const style = decodeStyle(9 + 64 * (bg + 1) + (1 << 32) * (fg + 1));
    try testing.expectEqual(screen.Color{ .rgb = .{ .r = 1, .g = 2, .b = 3 } }, style.fg);
    try testing.expectEqual(screen.Color{ .index = 4 }, style.bg);
    try testing.expectEqual(screen.Attributes{ .bold = true, .underline = true }, style.attributes);
    // `Style.plain()`, the terminal's colors and no attribute, is 0.
    const plain = decodeStyle(0);
    try testing.expectEqual(screen.Color.default, plain.fg);
    try testing.expectEqual(screen.Color.default, plain.bg);
    try testing.expectEqual(screen.Color.default, decodeColor(-1));
    try testing.expectEqual(screen.Color{ .index = 255 }, decodeColor(255));
    try testing.expectEqual(screen.Color.default, decodeColor(256));
    try testing.expectEqual(screen.Color{ .rgb = .{ .r = 255, .g = 255, .b = 255 } }, decodeColor((1 << 25) - 1));
    try testing.expectEqual(screen.Color.default, decodeColor(1 << 25));
}
