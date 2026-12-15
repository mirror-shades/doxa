//! The screen: the cell buffers a program draws into, and the encoder that
//! turns what changed into the bytes a terminal needs.
//!
//! The back buffer is what the program draws; the front buffer is what the
//! terminal shows. `present` compares them and appends to one byte buffer
//! the cursor moves, style changes and clusters that turn front into back,
//! inside synchronized output, then makes front a copy of back. A present
//! that changes no cell and no cursor appends nothing (`plan/terminal.md`,
//! Present).
//!
//! Pure: no I/O and no global state. The session owns a `Screen`, writes
//! what `present` appends in one write, and tells it when the terminal's
//! size changes.

const std = @import("std");
const text = @import("text.zig");

const Allocator = std.mem.Allocator;

// ---------------------------------------------------------------------------
// Styles
// ---------------------------------------------------------------------------

pub const Color = union(enum) {
    /// The terminal's own foreground or background.
    default,
    /// An entry of the 256-color palette; 0–15 are the named colors.
    index: u8,
    /// Written as 24-bit color where the terminal renders it, and as the
    /// nearest palette entry elsewhere (`Screen.truecolor`).
    rgb: Rgb,
};

pub const Rgb = struct { r: u8, g: u8, b: u8 };

pub const Attributes = packed struct(u8) {
    bold: bool = false,
    dim: bool = false,
    italic: bool = false,
    underline: bool = false,
    reverse: bool = false,
    strike: bool = false,
    _padding: u2 = 0,

    /// Each attribute's SGR parameter, in field order.
    const codes = [_]u8{ 1, 2, 3, 4, 7, 9 };

    fn bits(attributes: Attributes) u8 {
        return @bitCast(attributes);
    }
};

pub const Style = struct {
    fg: Color = .default,
    bg: Color = .default,
    attributes: Attributes = .{},

    fn eql(a: Style, b: Style) bool {
        return std.meta.eql(a, b);
    }
};

// ---------------------------------------------------------------------------
// Cells
// ---------------------------------------------------------------------------

/// One column of a buffer.
pub const Cell = struct {
    cluster: Cluster,
    /// The columns the cluster takes; 0 for a continuation, one of the
    /// columns after a wide cluster's first.
    width: u2,
    style: Style,
};

/// A cell's cluster: its bytes inline, as almost every cluster's fit, or a
/// span of the buffer's pool.
const Cluster = union(enum) {
    short: Short,
    long: Span,

    const capacity = 15;

    const Short = struct {
        bytes: [capacity]u8,
        len: u8,
    };

    const Span = struct { start: u32, len: u32 };

    fn shortOf(bytes: []const u8) Cluster {
        var short: Short = .{ .bytes = @splat(0), .len = @intCast(bytes.len) };
        @memcpy(short.bytes[0..bytes.len], bytes);
        return .{ .short = short };
    }
};

const space: Cluster = .shortOf(" ");

/// A space in the default style: what a cleared or new cell holds.
const blank: Cell = .{ .cluster = space, .width = 1, .style = .{} };

/// Whether two cells, each of its own buffer, look the same.
fn same(a: *const Buffer, a_cell: *const Cell, b: *const Buffer, b_cell: *const Cell) bool {
    return a_cell.width == b_cell.width and a_cell.style.eql(b_cell.style) and
        std.mem.eql(u8, a.bytesOf(a_cell), b.bytesOf(b_cell));
}

// ---------------------------------------------------------------------------
// Buffers
// ---------------------------------------------------------------------------

/// An area in cells. It may reach past any edge of a buffer; what is off the
/// buffer is clipped.
pub const Rect = struct { x: i64, y: i64, width: i64, height: i64 };

pub const Border = enum {
    single,
    double,
    rounded,
    heavy,
    ascii,

    const Lines = struct {
        horizontal: []const u8,
        vertical: []const u8,
        top_left: []const u8,
        top_right: []const u8,
        bottom_left: []const u8,
        bottom_right: []const u8,
    };

    fn lines(border: Border) Lines {
        return switch (border) {
            .single => .{ .horizontal = "─", .vertical = "│", .top_left = "┌", .top_right = "┐", .bottom_left = "└", .bottom_right = "┘" },
            .double => .{ .horizontal = "═", .vertical = "║", .top_left = "╔", .top_right = "╗", .bottom_left = "╚", .bottom_right = "╝" },
            .rounded => .{ .horizontal = "─", .vertical = "│", .top_left = "╭", .top_right = "╮", .bottom_left = "╰", .bottom_right = "╯" },
            .heavy => .{ .horizontal = "━", .vertical = "┃", .top_left = "┏", .top_right = "┓", .bottom_left = "┗", .bottom_right = "┛" },
            .ascii => .{ .horizontal = "-", .vertical = "|", .top_left = "+", .top_right = "+", .bottom_left = "+", .bottom_right = "+" },
        };
    }
};

/// A grid of cells, row by row. Every wide cluster in it is whole: its first
/// cell holds it and the cells after are its continuations, and a write that
/// cuts into one leaves spaces in its place, in its style.
pub const Buffer = struct {
    width: u16 = 0,
    height: u16 = 0,
    cells: []Cell = &.{},
    /// The bytes of the clusters too long to sit in a cell.
    pool: std.ArrayList(u8) = .empty,
    /// The pool's bytes no cell holds any longer.
    garbage: usize = 0,

    /// A pool smaller than this is never worth rebuilding.
    const collect_floor = 4096;

    pub fn deinit(b: *Buffer, gpa: Allocator) void {
        gpa.free(b.cells);
        b.pool.deinit(gpa);
        b.* = undefined;
    }

    /// The cell at column `x` of row `y`.
    pub fn at(b: *const Buffer, x: u16, y: u16) *const Cell {
        return &b.cells[@as(usize, y) * b.width + x];
    }

    /// The bytes `cell`, one of this buffer's, holds.
    pub fn bytesOf(b: *const Buffer, cell: *const Cell) []const u8 {
        return switch (cell.cluster) {
            .short => |*short| short.bytes[0..short.len],
            .long => |span| b.pool.items[span.start..][0..span.len],
        };
    }

    /// Sizes the buffer to `width` × `height`, keeping the cells that still
    /// fit. New cells are blank, and a wide cluster the new right edge cuts
    /// becomes spaces.
    pub fn resize(b: *Buffer, gpa: Allocator, width: u16, height: u16) Allocator.Error!void {
        const cells = try gpa.alloc(Cell, @as(usize, width) * height);
        @memset(cells, blank);
        const kept = @min(width, b.width);
        for (0..@min(height, b.height)) |y| {
            const old = b.cells[y * b.width ..][0..b.width];
            const new = cells[y * width ..][0..width];
            @memcpy(new[0..kept], old[0..kept]);
            if (kept < old.len and old[kept].width == 0) {
                var lead: usize = kept - 1;
                while (new[lead].width == 0) lead -= 1;
                const style = new[lead].style;
                for (new[lead..kept]) |*cell| cell.* = .{ .cluster = space, .width = 1, .style = style };
            }
        }
        gpa.free(b.cells);
        b.cells = cells;
        b.width = width;
        b.height = height;
        var held: usize = 0;
        for (b.cells) |*cell| switch (cell.cluster) {
            .short => {},
            .long => |span| held += span.len,
        };
        b.garbage = b.pool.items.len - held;
        b.collect(gpa);
    }

    /// Makes every cell blank.
    pub fn clear(b: *Buffer) void {
        @memset(b.cells, blank);
        b.pool.clearRetainingCapacity();
        b.garbage = 0;
    }

    /// Draws `s` along row `y` from column `x`, a cluster to a cell, and
    /// returns the column after the last cluster that fits before the right
    /// edge. A cluster is drawn whole or not at all: one that reaches past
    /// either edge is left out, and the first that would reach past the right
    /// edge ends the row. A control code, and a mark with nothing before it
    /// to join, take no cell.
    pub fn print(b: *Buffer, gpa: Allocator, x: i64, y: i64, s: []const u8, style: Style) Allocator.Error!i64 {
        const row = b.rowAt(y);
        var column = x;
        var it = text.clusters(s);
        while (it.next()) |cluster| {
            if (cluster.width == 0) continue;
            const end = column +| cluster.width;
            if (end > b.width) break;
            if (row != null and column >= 0) {
                try b.put(gpa, @intCast(column), row.?, drawn(cluster), cluster.width, style);
            }
            column = end;
        }
        return column;
    }

    /// Fills every cell of `area` on the buffer with the first cluster of `s`
    /// that takes a column, or with spaces when none does. A wide cluster
    /// fills each row in steps of its width from the area's left edge, and a
    /// column it cannot fill whole, at the area's right or the buffer's left
    /// edge, becomes a space.
    pub fn fill(b: *Buffer, gpa: Allocator, area: Rect, s: []const u8, style: Style) Allocator.Error!void {
        const span = b.clip(area) orelse return;
        var it = text.clusters(s);
        const cluster: text.Cluster = while (it.next()) |candidate| {
            if (candidate.width != 0) break candidate;
        } else .{ .bytes = " ", .width = 1, .kind = .text };
        const step: i64 = cluster.width;
        // The copy that holds the area's first column on the buffer.
        const first = span.left - @mod(span.left - @mod(area.x, step), step);
        for (span.top..span.bottom) |y| {
            var x = first;
            while (x < span.right) : (x += step) {
                if (x >= 0 and x + step <= span.right) {
                    try b.put(gpa, @intCast(x), @intCast(y), drawn(cluster), cluster.width, style);
                    continue;
                }
                var column = @max(x, span.left);
                while (column < @min(x + step, span.right)) : (column += 1) {
                    try b.put(gpa, @intCast(column), @intCast(y), " ", 1, style);
                }
            }
        }
    }

    /// Draws `area`'s edge in `border`'s lines, clipped to the buffer. An
    /// area narrower or shorter than two cells has no edge to draw.
    pub fn box(b: *Buffer, gpa: Allocator, area: Rect, border: Border, style: Style) Allocator.Error!void {
        if (area.width < 2 or area.height < 2) return;
        const lines = border.lines();
        const right = area.x +| (area.width - 1);
        const bottom = area.y +| (area.height - 1);
        try b.putLine(gpa, area.x, area.y, lines.top_left, style);
        try b.putLine(gpa, right, area.y, lines.top_right, style);
        try b.putLine(gpa, area.x, bottom, lines.bottom_left, style);
        try b.putLine(gpa, right, bottom, lines.bottom_right, style);
        var x = @max(area.x +| 1, 0);
        while (x < @min(right, b.width)) : (x += 1) {
            try b.putLine(gpa, x, area.y, lines.horizontal, style);
            try b.putLine(gpa, x, bottom, lines.horizontal, style);
        }
        var y = @max(area.y +| 1, 0);
        while (y < @min(bottom, b.height)) : (y += 1) {
            try b.putLine(gpa, area.x, y, lines.vertical, style);
            try b.putLine(gpa, right, y, lines.vertical, style);
        }
    }

    /// Row `y`, when it is on the buffer.
    fn rowAt(b: *const Buffer, y: i64) ?u16 {
        return if (y >= 0 and y < b.height) @intCast(y) else null;
    }

    /// The columns and rows of `area` on the buffer, ends exclusive, or null
    /// when none are.
    fn clip(b: *const Buffer, area: Rect) ?struct { left: i64, right: i64, top: usize, bottom: usize } {
        const left = @max(area.x, 0);
        const right = @min(area.x +| @max(area.width, 0), @as(i64, b.width));
        const top = @max(area.y, 0);
        const bottom = @min(area.y +| @max(area.height, 0), @as(i64, b.height));
        if (left >= right or top >= bottom) return null;
        return .{ .left = left, .right = right, .top = @intCast(top), .bottom = @intCast(bottom) };
    }

    /// Draws one of a box's lines at (`x`, `y`), when that is on the buffer.
    fn putLine(b: *Buffer, gpa: Allocator, x: i64, y: i64, line: []const u8, style: Style) Allocator.Error!void {
        if (x < 0 or x >= b.width) return;
        const row = b.rowAt(y) orelse return;
        try b.put(gpa, @intCast(x), row, line, 1, style);
    }

    /// Writes a cluster `width` columns wide at column `x` of row `y`, which
    /// it fits in, keeping every wide cluster whole: one the write cuts into
    /// becomes spaces in its own style.
    fn put(b: *Buffer, gpa: Allocator, x: u16, y: u16, bytes: []const u8, width: u2, style: Style) Allocator.Error!void {
        const end = @as(usize, x) + width;
        std.debug.assert(width != 0 and end <= b.width and y < b.height);
        // Store first, so a write that cannot allocate changes nothing.
        const cluster = try b.store(gpa, bytes);
        const row = b.cells[@as(usize, y) * b.width ..][0..b.width];
        if (row[x].width == 0) {
            var lead: usize = x;
            while (row[lead].width == 0) lead -= 1;
            b.erase(row[lead..x], row[lead].style);
        }
        if (end < row.len and row[end].width == 0) {
            var stop = end + 1;
            while (stop < row.len and row[stop].width == 0) stop += 1;
            b.erase(row[end..stop], row[end].style);
        }
        for (row[x..end]) |*cell| b.release(cell);
        row[x] = .{ .cluster = cluster, .width = width, .style = style };
        for (row[@as(usize, x) + 1 .. end]) |*cell| cell.* = .{ .cluster = .shortOf(""), .width = 0, .style = style };
        b.collect(gpa);
    }

    /// Makes `cells`, a run of this buffer's, spaces in `style`.
    fn erase(b: *Buffer, cells: []Cell, style: Style) void {
        for (cells) |*cell| {
            b.release(cell);
            cell.* = .{ .cluster = space, .width = 1, .style = style };
        }
    }

    /// Makes cells `[i, i + width)` copies of `source`'s, which is the same
    /// size.
    fn copy(b: *Buffer, gpa: Allocator, source: *const Buffer, i: usize, width: u2) Allocator.Error!void {
        for (b.cells[i..][0..width], source.cells[i..][0..width]) |*cell, *from| {
            const cluster: Cluster = switch (from.cluster) {
                .short => from.cluster,
                .long => try b.store(gpa, source.bytesOf(from)),
            };
            b.release(cell);
            cell.* = .{ .cluster = cluster, .width = from.width, .style = from.style };
        }
        b.collect(gpa);
    }

    /// The cluster that holds `bytes`: inline when they fit, else a span
    /// appended to the pool.
    fn store(b: *Buffer, gpa: Allocator, bytes: []const u8) Allocator.Error!Cluster {
        if (bytes.len <= Cluster.capacity) return .shortOf(bytes);
        const start = b.pool.items.len;
        // Spans are 32-bit: a pool that would outgrow them is out of memory.
        if (bytes.len > std.math.maxInt(u32) - start) return error.OutOfMemory;
        try b.pool.appendSlice(gpa, bytes);
        return .{ .long = .{ .start = @intCast(start), .len = @intCast(bytes.len) } };
    }

    /// Counts the pool bytes `cell` holds as garbage, before it is
    /// overwritten.
    fn release(b: *Buffer, cell: *const Cell) void {
        switch (cell.cluster) {
            .short => {},
            .long => |span| b.garbage += span.len,
        }
    }

    /// Rebuilds the pool from the cells that hold long clusters, once most of
    /// it is garbage. A rebuild that cannot allocate is put off: the pool
    /// stays correct, only larger.
    fn collect(b: *Buffer, gpa: Allocator) void {
        if (b.garbage < collect_floor or b.garbage * 2 < b.pool.items.len) return;
        var pool: std.ArrayList(u8) = .empty;
        pool.ensureTotalCapacityPrecise(gpa, b.pool.items.len - b.garbage) catch return;
        for (b.cells) |*cell| switch (cell.cluster) {
            .short => {},
            .long => |*span| {
                const start = pool.items.len;
                pool.appendSliceAssumeCapacity(b.pool.items[span.start..][0..span.len]);
                span.start = @intCast(start);
            },
        };
        b.pool.deinit(gpa);
        b.pool = pool;
        b.garbage = 0;
    }
};

/// What a cell holds for `cluster`: its bytes, or U+FFFD for bytes that are
/// not UTF-8.
fn drawn(cluster: text.Cluster) []const u8 {
    return if (cluster.kind == .invalid) text.replacement else cluster.bytes;
}

// ---------------------------------------------------------------------------
// The screen
// ---------------------------------------------------------------------------

pub const Point = struct { x: u16, y: u16 };

pub const Screen = struct {
    /// What the program draws.
    back: Buffer = .{},
    /// What the terminal shows.
    front: Buffer = .{},
    /// Where the terminal's cursor shows once the next present ends; null,
    /// or a point off the screen, hides it.
    cursor: ?Point = null,
    /// The terminal's cursor after the last present.
    shown: Shown = .unknown,
    /// The next present erases the terminal's screen, then draws every cell
    /// that is not blank.
    repainting: bool = true,
    /// Writes 24-bit color as such, rather than as the nearest palette entry.
    truecolor: bool = false,

    const Shown = union(enum) {
        /// Not known, after a repaint: the next present says.
        unknown,
        hidden,
        at: Point,
    };

    pub fn deinit(s: *Screen, gpa: Allocator) void {
        s.back.deinit(gpa);
        s.front.deinit(gpa);
    }

    /// Sizes the screen. The back buffer keeps what still fits, and the next
    /// present repaints, since what the terminal shows is no longer known.
    pub fn resize(s: *Screen, gpa: Allocator, width: u16, height: u16) Allocator.Error!void {
        const front = try gpa.alloc(Cell, @as(usize, width) * height);
        errdefer gpa.free(front);
        try s.back.resize(gpa, width, height);
        gpa.free(s.front.cells);
        s.front.cells = front;
        s.front.width = width;
        s.front.height = height;
        s.front.clear();
        s.repaint();
    }

    /// Makes the next present redraw the whole screen, for when something
    /// else has written to the terminal.
    pub fn repaint(s: *Screen) void {
        s.repainting = true;
        s.shown = .unknown;
    }

    /// Appends to `out` what turns the terminal's screen into the back
    /// buffer, as one frame inside synchronized output, and makes the front
    /// buffer a copy of the back. Appends nothing when no cell and no cursor
    /// changed. On failure `out` is as it was, and the next present repaints.
    pub fn present(s: *Screen, gpa: Allocator, out: *std.ArrayList(u8)) Allocator.Error!void {
        std.debug.assert(s.back.width == s.front.width and s.back.height == s.front.height);
        const mark = out.items.len;
        errdefer {
            out.shrinkRetainingCapacity(mark);
            s.repaint();
        }
        var frame: Frame = .{
            .gpa = gpa,
            .out = out,
            .width = s.back.width,
            .truecolor = s.truecolor,
            .visible = switch (s.shown) {
                .unknown => null,
                .hidden => false,
                .at => true,
            },
        };
        if (s.repainting) {
            try frame.draw();
            try frame.write("\x1b[0m\x1b[2J");
            s.front.clear();
        }
        const width: usize = s.back.width;
        for (0..s.back.height) |y| {
            var x: usize = 0;
            while (x < width) {
                const i = y * width + x;
                const cell = &s.back.cells[i];
                if (cell.width == 0 or same(&s.back, cell, &s.front, &s.front.cells[i])) {
                    x += 1;
                    continue;
                }
                try frame.draw();
                try frame.moveTo(.{ .x = @intCast(x), .y = @intCast(y) });
                try frame.setStyle(cell.style);
                try frame.write(s.back.bytesOf(cell));
                frame.advance(cell.width);
                try s.front.copy(gpa, &s.back, i, cell.width);
                x += cell.width;
            }
        }
        try s.placeCursor(&frame);
        s.repainting = false;
        try frame.end();
    }

    /// Leaves the terminal's cursor where the program put it, or hidden.
    fn placeCursor(s: *Screen, frame: *Frame) Allocator.Error!void {
        const wanted: ?Point = if (s.cursor) |point| (if (point.x < s.back.width and point.y < s.back.height) point else null) else null;
        const p = wanted orelse {
            if (frame.visible != false) {
                try frame.begin();
                try frame.write("\x1b[?25l");
                frame.visible = false;
            }
            s.shown = .hidden;
            return;
        };
        const placed = !frame.drew and switch (s.shown) {
            .at => |q| q.x == p.x and q.y == p.y,
            else => false,
        };
        if (!placed) {
            try frame.begin();
            try frame.moveTo(p);
        }
        if (frame.visible != true) {
            try frame.begin();
            try frame.write("\x1b[?25h");
            frame.visible = true;
        }
        s.shown = .{ .at = p };
    }
};

// ---------------------------------------------------------------------------
// The encoder
// ---------------------------------------------------------------------------

/// The terminal's state while a present writes a frame.
const Frame = struct {
    gpa: Allocator,
    out: *std.ArrayList(u8),
    width: u16,
    truecolor: bool,
    /// Synchronized output is on.
    begun: bool = false,
    /// A cell has been drawn.
    drew: bool = false,
    /// Where the terminal's cursor is, while that is known. A frame starts
    /// not knowing, and a cluster that ends at the right edge leaves the
    /// cursor waiting to wrap, which terminals keep differently.
    at: ?Point = null,
    /// The style the terminal draws in. A frame starts and ends with the
    /// default.
    pen: Style = .{},
    /// Whether the terminal shows its cursor; null when that is not known.
    visible: ?bool,

    fn write(f: *Frame, bytes: []const u8) Allocator.Error!void {
        try f.out.appendSlice(f.gpa, bytes);
    }

    fn begin(f: *Frame) Allocator.Error!void {
        if (f.begun) return;
        f.begun = true;
        try f.write("\x1b[?2026h");
    }

    /// Begins drawing cells. The cursor hides while they change, so a
    /// terminal without synchronized output never shows it crossing them.
    fn draw(f: *Frame) Allocator.Error!void {
        try f.begin();
        f.drew = true;
        if (f.visible != false) {
            try f.write("\x1b[?25l");
            f.visible = false;
        }
    }

    /// Moves the cursor to `p`: along its row when it is known to be on it
    /// and behind `p`, else to the absolute position.
    fn moveTo(f: *Frame, p: Point) Allocator.Error!void {
        if (f.at) |at| {
            if (at.y == p.y and at.x == p.x) return;
            if (at.y == p.y and at.x < p.x) {
                try f.out.print(f.gpa, "\x1b[{d}C", .{p.x - at.x});
                f.at = p;
                return;
            }
        }
        try f.out.print(f.gpa, "\x1b[{d};{d}H", .{ @as(u32, p.y) + 1, @as(u32, p.x) + 1 });
        f.at = p;
    }

    /// The cursor after a cluster `width` columns wide is written at it.
    fn advance(f: *Frame, width: u2) void {
        const at = f.at.?;
        const x = at.x + width;
        f.at = if (x < f.width) .{ .x = x, .y = at.y } else null;
    }

    /// Switches the pen to `style` in one SGR sequence that names only what
    /// changes, unless an attribute turns off: then it resets first, since
    /// bold and dim share their off code.
    fn setStyle(f: *Frame, style: Style) Allocator.Error!void {
        if (f.pen.eql(style)) return;
        var from = f.pen;
        var sgr: Sgr = .{ .frame = f };
        if (from.attributes.bits() & ~style.attributes.bits() != 0) {
            try sgr.param(0);
            from = .{};
        }
        const on = style.attributes.bits() & ~from.attributes.bits();
        for (Attributes.codes, 0..) |code, bit| {
            if (on & (@as(u8, 1) << @intCast(bit)) != 0) try sgr.param(code);
        }
        if (!std.meta.eql(from.fg, style.fg)) try sgr.color(style.fg, 30);
        if (!std.meta.eql(from.bg, style.bg)) try sgr.color(style.bg, 40);
        try sgr.finish();
        f.pen = style;
    }

    /// Ends the frame, if anything began it, with the pen back at the default.
    fn end(f: *Frame) Allocator.Error!void {
        if (!f.begun) return;
        if (!f.pen.eql(.{})) try f.write("\x1b[0m");
        try f.write("\x1b[?2026l");
    }
};

/// One SGR sequence, its parameters written as they are named.
const Sgr = struct {
    frame: *Frame,
    open: bool = false,

    fn param(sgr: *Sgr, value: u32) Allocator.Error!void {
        try sgr.frame.write(if (sgr.open) ";" else "\x1b[");
        sgr.open = true;
        try sgr.frame.out.print(sgr.frame.gpa, "{d}", .{value});
    }

    /// `value` as the foreground (`base` 30) or the background (40), in the
    /// shortest form: the named colors by their own codes, 24-bit color as
    /// such only where the terminal renders it.
    fn color(sgr: *Sgr, value: Color, base: u32) Allocator.Error!void {
        switch (value) {
            .default => try sgr.param(base + 9),
            .index => |n| {
                if (n < 8) return sgr.param(base + n);
                if (n < 16) return sgr.param(base + 60 + n - 8);
                try sgr.param(base + 8);
                try sgr.param(5);
                try sgr.param(n);
            },
            .rgb => |rgb| {
                try sgr.param(base + 8);
                if (!sgr.frame.truecolor) {
                    try sgr.param(5);
                    return sgr.param(nearest(rgb));
                }
                try sgr.param(2);
                try sgr.param(rgb.r);
                try sgr.param(rgb.g);
                try sgr.param(rgb.b);
            },
        }
    }

    fn finish(sgr: *Sgr) Allocator.Error!void {
        if (sgr.open) try sgr.frame.write("m");
    }
};

/// The palette entry nearest `rgb`: from the 6×6×6 cube or the gray ramp,
/// whichever is closer, as tmux chooses. The sixteen named colors are left
/// out, since every theme changes them.
fn nearest(rgb: Rgb) u8 {
    const levels = [6]u32{ 0x00, 0x5f, 0x87, 0xaf, 0xd7, 0xff };
    const r = cubeStep(rgb.r);
    const g = cubeStep(rgb.g);
    const b = cubeStep(rgb.b);
    const cube: u8 = @intCast(16 + 36 * @as(u32, r) + 6 * @as(u32, g) + b);
    if (levels[r] == rgb.r and levels[g] == rgb.g and levels[b] == rgb.b) return cube;
    const average = (@as(u32, rgb.r) + rgb.g + rgb.b) / 3;
    const gray_step: u8 = if (average > 238) 23 else @intCast((average -| 3) / 10);
    const gray = 8 + 10 * @as(u32, gray_step);
    const to_cube = distance(rgb, levels[r], levels[g], levels[b]);
    const to_gray = distance(rgb, gray, gray, gray);
    return if (to_gray < to_cube) 232 + gray_step else cube;
}

/// The cube level nearest `value`; the thresholds are the midpoints between
/// the levels.
fn cubeStep(value: u8) u8 {
    if (value < 48) return 0;
    if (value < 115) return 1;
    return (value - 35) / 40;
}

fn distance(rgb: Rgb, r: u32, g: u32, b: u32) u32 {
    const dr = @as(i32, rgb.r) - @as(i32, @intCast(r));
    const dg = @as(i32, rgb.g) - @as(i32, @intCast(g));
    const db = @as(i32, rgb.b) - @as(i32, @intCast(b));
    return @intCast(dr * dr + dg * dg + db * db);
}

// ---------------------------------------------------------------------------
// Tests
// ---------------------------------------------------------------------------

const testing = std.testing;

/// Row `y` of `b` as its cells' bytes, continuations adding none.
fn expectRow(b: *const Buffer, y: u16, expected: []const u8) !void {
    var row: std.ArrayList(u8) = .empty;
    defer row.deinit(testing.allocator);
    for (0..b.width) |x| try row.appendSlice(testing.allocator, b.bytesOf(b.at(@intCast(x), y)));
    try testing.expectEqualStrings(expected, row.items);
}

fn sized(width: u16, height: u16) !Buffer {
    var b: Buffer = .{};
    try b.resize(testing.allocator, width, height);
    return b;
}

const bold: Style = .{ .attributes = .{ .bold = true } };

test "print lays clusters along a row and returns the column after them" {
    const gpa = testing.allocator;
    var b = try sized(8, 2);
    defer b.deinit(gpa);
    try testing.expectEqual(@as(i64, 5), try b.print(gpa, 0, 0, "héllo", .{}));
    try testing.expectEqual(@as(i64, 7), try b.print(gpa, 5, 0, "日本", .{}));
    try expectRow(&b, 0, "héllo日 ");
    try testing.expectEqual(@as(u2, 2), b.at(5, 0).width);
    try testing.expectEqual(@as(u2, 0), b.at(6, 0).width);
    // A control code takes no cell; a mark rides with its letter; bytes that
    // are not UTF-8 show as U+FFFD.
    try testing.expectEqual(@as(i64, 4), try b.print(gpa, 0, 1, "a\tb\u{301}\xffc", .{}));
    try expectRow(&b, 1, "ab\u{301}\u{fffd}c    ");
    // Off the buffer's rows nothing is drawn, but the columns are the same.
    try testing.expectEqual(@as(i64, 3), try b.print(gpa, 0, 2, "abc", .{}));
    try testing.expectEqual(@as(i64, 3), try b.print(gpa, 0, -1, "abc", .{}));
    try expectRow(&b, 1, "ab\u{301}\u{fffd}c    ");
}

test "a cluster is drawn whole or not at all" {
    const gpa = testing.allocator;
    var b = try sized(4, 1);
    defer b.deinit(gpa);
    // Half of 日 would be past the right edge: the row ends before it.
    try testing.expectEqual(@as(i64, 3), try b.print(gpa, 3, 0, "日x", .{}));
    // Half of 日 would be past the left edge: it is left out, and x follows.
    try testing.expectEqual(@as(i64, 2), try b.print(gpa, -1, 0, "日x", .{}));
    try expectRow(&b, 0, " x  ");
    try testing.expectEqual(@as(i64, 4), try b.print(gpa, 1, 0, "abcdef", .{}));
    try expectRow(&b, 0, " abc");
    try testing.expectEqual(@as(i64, 100), try b.print(gpa, 100, 0, "abc", .{}));
    try testing.expectEqual(std.math.maxInt(i64), try b.print(gpa, std.math.maxInt(i64), 0, "abc", .{}));
}

test "a write into half of a wide cluster leaves spaces in its place" {
    const gpa = testing.allocator;
    var b = try sized(4, 1);
    defer b.deinit(gpa);
    _ = try b.print(gpa, 0, 0, "日本", bold);
    _ = try b.print(gpa, 1, 0, "x", .{});
    try expectRow(&b, 0, " x本");
    try testing.expect(b.at(0, 0).style.eql(bold));
    try testing.expectEqual(@as(u2, 1), b.at(0, 0).width);
    _ = try b.print(gpa, 2, 0, "y", .{});
    try expectRow(&b, 0, " xy ");
    try testing.expect(b.at(3, 0).style.eql(bold));
    // A wide cluster over the halves of two others.
    _ = try b.print(gpa, 0, 0, "日本", .{});
    _ = try b.print(gpa, 1, 0, "中", .{});
    try expectRow(&b, 0, " 中 ");
    try testing.expectEqual(@as(u2, 2), b.at(1, 0).width);
    try testing.expectEqual(@as(u2, 1), b.at(3, 0).width);
}

test "long clusters live in the pool, which is rebuilt once mostly garbage" {
    const gpa = testing.allocator;
    var b = try sized(3, 1);
    defer b.deinit(gpa);
    const stacked = "a" ++ "\u{301}" ** 20;
    const other = "b" ++ "\u{302}" ** 20;
    _ = try b.print(gpa, 0, 0, stacked, .{});
    try expectRow(&b, 0, stacked ++ "  ");
    try testing.expectEqual(@as(usize, stacked.len), b.pool.items.len);
    for (0..500) |i| {
        _ = try b.print(gpa, 1, 0, if (i % 2 == 0) other else stacked, .{});
        try testing.expect(b.pool.items.len <= Buffer.collect_floor + 2 * stacked.len);
    }
    try expectRow(&b, 0, stacked ++ stacked ++ " ");
    b.clear();
    try testing.expectEqual(@as(usize, 0), b.pool.items.len);
    try expectRow(&b, 0, "   ");
}

test "fill covers an area, a wide cluster in steps of its width" {
    const gpa = testing.allocator;
    var b = try sized(5, 3);
    defer b.deinit(gpa);
    try b.fill(gpa, .{ .x = 1, .y = 0, .width = 3, .height = 2 }, "#", .{});
    try expectRow(&b, 0, " ### ");
    try expectRow(&b, 1, " ### ");
    try expectRow(&b, 2, "     ");
    // A column a wide cluster cannot fill whole is a space.
    try b.fill(gpa, .{ .x = 0, .y = 0, .width = 5, .height = 1 }, "日本", .{});
    try expectRow(&b, 0, "日日 ");
    try b.fill(gpa, .{ .x = -1, .y = 1, .width = 4, .height = 1 }, "日", .{});
    try expectRow(&b, 1, " 日# ");
    // An `s` with nothing to draw fills with spaces.
    try b.fill(gpa, .{ .x = 0, .y = 0, .width = 99, .height = 99 }, "\n", .{});
    try expectRow(&b, 0, "     ");
    try b.fill(gpa, .{ .x = 0, .y = 0, .width = -1, .height = 3 }, "#", .{});
    try b.fill(gpa, .{ .x = std.math.minInt(i64), .y = 0, .width = std.math.maxInt(i64), .height = 1 }, "#", .{});
    try expectRow(&b, 0, "     ");
}

test "box draws an area's edge, clipped to the buffer" {
    const gpa = testing.allocator;
    var b = try sized(5, 4);
    defer b.deinit(gpa);
    try b.box(gpa, .{ .x = 0, .y = 0, .width = 4, .height = 3 }, .single, .{});
    try expectRow(&b, 0, "┌──┐ ");
    try expectRow(&b, 1, "│  │ ");
    try expectRow(&b, 2, "└──┘ ");
    try expectRow(&b, 3, "     ");
    b.clear();
    try b.box(gpa, .{ .x = -1, .y = -1, .width = 4, .height = 3 }, .rounded, .{});
    try expectRow(&b, 0, "  │  ");
    try expectRow(&b, 1, "──╯  ");
    b.clear();
    try b.box(gpa, .{ .x = 3, .y = 2, .width = 2, .height = 2 }, .ascii, .{});
    try expectRow(&b, 2, "   ++");
    try expectRow(&b, 3, "   ++");
    // Too small to have an edge.
    b.clear();
    try b.box(gpa, .{ .x = 0, .y = 0, .width = 1, .height = 4 }, .double, .{});
    try b.box(gpa, .{ .x = 0, .y = 0, .width = std.math.maxInt(i64), .height = std.math.maxInt(i64) }, .heavy, .{});
    try expectRow(&b, 0, "┏━━━━");
    try expectRow(&b, 1, "┃    ");
}

test "resizing keeps what still fits" {
    const gpa = testing.allocator;
    var b = try sized(4, 2);
    defer b.deinit(gpa);
    _ = try b.print(gpa, 0, 0, "ab日", bold);
    _ = try b.print(gpa, 0, 1, "cd", .{});
    try b.resize(gpa, 3, 3);
    try expectRow(&b, 0, "ab ");
    try testing.expect(b.at(2, 0).style.eql(bold));
    try expectRow(&b, 1, "cd ");
    try expectRow(&b, 2, "   ");
    try b.resize(gpa, 5, 1);
    try expectRow(&b, 0, "ab   ");
    try b.resize(gpa, 0, 0);
    try b.resize(gpa, 2, 1);
    try expectRow(&b, 0, "  ");
}

/// Presents `screen` and checks the bytes appended, which `expected` writes
/// with `\e` for ESC.
fn expectPresent(screen: *Screen, expected: []const u8) !void {
    const gpa = testing.allocator;
    var out: std.ArrayList(u8) = .empty;
    defer out.deinit(gpa);
    try screen.present(gpa, &out);
    var shown: std.ArrayList(u8) = .empty;
    defer shown.deinit(gpa);
    for (out.items) |byte| {
        if (byte == 0x1b) try shown.appendSlice(gpa, "\\e") else try shown.append(gpa, byte);
    }
    try testing.expectEqualStrings(expected, shown.items);
}

fn sizedScreen(width: u16, height: u16) !Screen {
    var screen: Screen = .{};
    try screen.resize(testing.allocator, width, height);
    return screen;
}

test "the first present erases the screen and draws the cells that are not blank" {
    const gpa = testing.allocator;
    var screen = try sizedScreen(4, 2);
    defer screen.deinit(gpa);
    _ = try screen.back.print(gpa, 1, 0, "ab", .{});
    try expectPresent(&screen,
        \\\e[?2026h\e[?25l\e[0m\e[2J\e[1;2Hab\e[?2026l
    );
    // Nothing changed: nothing to write.
    try expectPresent(&screen, "");
}

test "a present writes what changed, moving along a row where it can" {
    const gpa = testing.allocator;
    var screen = try sizedScreen(4, 2);
    defer screen.deinit(gpa);
    try expectPresent(&screen,
        \\\e[?2026h\e[?25l\e[0m\e[2J\e[?2026l
    );
    _ = try screen.back.print(gpa, 0, 1, "x", .{});
    _ = try screen.back.print(gpa, 3, 1, "y", .{});
    try expectPresent(&screen,
        \\\e[?2026h\e[2;1Hx\e[2Cy\e[?2026l
    );
    // Redrawing the same cells changes nothing.
    _ = try screen.back.print(gpa, 0, 1, "x", .{});
    try expectPresent(&screen, "");
    // A wide cluster advances the cursor by its width.
    _ = try screen.back.print(gpa, 0, 0, "日ab", .{});
    try expectPresent(&screen,
        \\\e[?2026h\e[1;1H日ab\e[?2026l
    );
    // So does clearing a cell, back to a space.
    screen.back.clear();
    try expectPresent(&screen,
        \\\e[?2026h\e[1;1H    \e[2;1H \e[2C \e[?2026l
    );
}

test "styles change by the fewest SGR parameters" {
    const gpa = testing.allocator;
    var screen = try sizedScreen(4, 1);
    defer screen.deinit(gpa);
    _ = try screen.back.print(gpa, 0, 0, "a", bold);
    _ = try screen.back.print(gpa, 1, 0, "b", .{ .attributes = .{ .bold = true, .italic = true } });
    _ = try screen.back.print(gpa, 2, 0, "c", .{ .attributes = .{ .italic = true } });
    _ = try screen.back.print(gpa, 3, 0, "d", .{});
    // Turning bold off resets, since its off code turns dim off as well.
    try expectPresent(&screen,
        \\\e[?2026h\e[?25l\e[0m\e[2J\e[1;1H\e[1ma\e[3mb\e[0;3mc\e[0md\e[?2026l
    );
    _ = try screen.back.print(gpa, 0, 0, "e", .{ .attributes = .{ .dim = true, .underline = true, .reverse = true, .strike = true } });
    try expectPresent(&screen,
        \\\e[?2026h\e[1;1H\e[2;4;7;9me\e[0m\e[?2026l
    );
}

test "colors take the shortest form the terminal reads" {
    const gpa = testing.allocator;
    var screen = try sizedScreen(6, 1);
    defer screen.deinit(gpa);
    screen.truecolor = true;
    _ = try screen.back.print(gpa, 0, 0, "a", .{ .fg = .{ .index = 1 } });
    _ = try screen.back.print(gpa, 1, 0, "b", .{ .fg = .{ .index = 9 } });
    _ = try screen.back.print(gpa, 2, 0, "c", .{ .fg = .{ .index = 200 }, .bg = .{ .index = 4 } });
    _ = try screen.back.print(gpa, 3, 0, "d", .{ .fg = .{ .index = 200 }, .bg = .{ .index = 12 } });
    _ = try screen.back.print(gpa, 4, 0, "e", .{ .bg = .{ .rgb = .{ .r = 1, .g = 2, .b = 3 } } });
    _ = try screen.back.print(gpa, 5, 0, "f", .{ .fg = .{ .rgb = .{ .r = 255, .g = 0, .b = 0 } } });
    try expectPresent(&screen,
        \\\e[?2026h\e[?25l\e[0m\e[2J\e[1;1H\e[31ma\e[91mb\e[38;5;200;44mc\e[104md\e[39;48;2;1;2;3me\e[38;2;255;0;0;49mf\e[0m\e[?2026l
    );
    // Without 24-bit color, the nearest palette entry.
    screen.truecolor = false;
    screen.repaint();
    try expectPresent(&screen,
        \\\e[?2026h\e[?25l\e[0m\e[2J\e[1;1H\e[31ma\e[91mb\e[38;5;200;44mc\e[104md\e[39;48;5;16me\e[38;5;196;49mf\e[0m\e[?2026l
    );
}

test "the nearest palette entry is the cube's or the gray ramp's" {
    const cases = [_]struct { Rgb, u8 }{
        .{ .{ .r = 0, .g = 0, .b = 0 }, 16 },
        .{ .{ .r = 255, .g = 255, .b = 255 }, 231 },
        .{ .{ .r = 255, .g = 0, .b = 0 }, 196 },
        .{ .{ .r = 0x5f, .g = 0x87, .b = 0xaf }, 67 },
        .{ .{ .r = 128, .g = 128, .b = 128 }, 244 },
        .{ .{ .r = 10, .g = 200, .b = 30 }, 40 },
        .{ .{ .r = 250, .g = 250, .b = 250 }, 231 },
        .{ .{ .r = 240, .g = 240, .b = 240 }, 255 },
        .{ .{ .r = 1, .g = 1, .b = 2 }, 16 },
    };
    for (cases) |case| try testing.expectEqual(case[1], nearest(case[0]));
}

test "the cursor shows where the program puts it, and hides while cells change" {
    const gpa = testing.allocator;
    var screen = try sizedScreen(4, 2);
    defer screen.deinit(gpa);
    try expectPresent(&screen,
        \\\e[?2026h\e[?25l\e[0m\e[2J\e[?2026l
    );
    screen.cursor = .{ .x = 1, .y = 1 };
    try expectPresent(&screen,
        \\\e[?2026h\e[2;2H\e[?25h\e[?2026l
    );
    try expectPresent(&screen, "");
    _ = try screen.back.print(gpa, 0, 1, "x", .{});
    try expectPresent(&screen,
        \\\e[?2026h\e[?25l\e[2;1Hx\e[?25h\e[?2026l
    );
    screen.cursor = .{ .x = 3, .y = 0 };
    try expectPresent(&screen,
        \\\e[?2026h\e[1;4H\e[?2026l
    );
    screen.cursor = null;
    try expectPresent(&screen,
        \\\e[?2026h\e[?25l\e[?2026l
    );
    // A cursor off the screen is hidden too.
    screen.cursor = .{ .x = 4, .y = 0 };
    try expectPresent(&screen, "");
}

test "repaint and resize redraw every cell" {
    const gpa = testing.allocator;
    var screen = try sizedScreen(4, 2);
    defer screen.deinit(gpa);
    _ = try screen.back.print(gpa, 1, 0, "ab", .{});
    screen.cursor = .{ .x = 0, .y = 1 };
    const first =
        \\\e[?2026h\e[?25l\e[0m\e[2J\e[1;2Hab\e[2;1H\e[?25h\e[?2026l
    ;
    try expectPresent(&screen, first);
    screen.repaint();
    try expectPresent(&screen, first);
    try screen.resize(gpa, 3, 3);
    _ = try screen.back.print(gpa, 0, 2, "c", .{});
    try expectPresent(&screen,
        \\\e[?2026h\e[?25l\e[0m\e[2J\e[1;2Hab\e[3;1Hc\e[2;1H\e[?25h\e[?2026l
    );
}

test "a present that cannot allocate leaves the output as it was and repaints" {
    var screen = try sizedScreen(4, 1);
    defer screen.deinit(testing.allocator);
    try expectPresent(&screen,
        \\\e[?2026h\e[?25l\e[0m\e[2J\e[?2026l
    );
    _ = try screen.back.print(testing.allocator, 0, 0, "ab", .{});
    // The output has no room to spare, and the first allocation after it fails.
    var failing: std.testing.FailingAllocator = .init(testing.allocator, .{ .fail_index = 1 });
    const gpa = failing.allocator();
    var out: std.ArrayList(u8) = .empty;
    defer out.deinit(gpa);
    try out.ensureTotalCapacityPrecise(gpa, 4);
    out.appendSliceAssumeCapacity("kept");
    try testing.expectError(error.OutOfMemory, screen.present(gpa, &out));
    try testing.expectEqualStrings("kept", out.items);
    try expectPresent(&screen,
        \\\e[?2026h\e[?25l\e[0m\e[2J\e[1;1Hab\e[?2026l
    );
}
