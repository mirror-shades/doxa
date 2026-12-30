//! Shows the Markdown Doxa's own docs use as terminal text: headings,
//! paragraphs, lists, quotes, fenced code, tables, and the inline marks. What it
//! does not know it prints as written.

const std = @import("std");
const Allocator = std.mem.Allocator;
const Writer = std.Io.Writer;

pub const width = 80;

pub const Error = Allocator.Error || Writer.Error;

const bold_on = "\x1b[1m";
const bold_off = "\x1b[22m";
const code_on = "\x1b[36m";
const code_off = "\x1b[39m";

pub const Page = struct {
    allocator: Allocator,
    out: *Writer,
    /// Mark headings, bold text and code with ANSI styles. Without them headings
    /// keep their `#` and code its backticks.
    ansi: bool,

    pub fn render(page: Page, text: []const u8) Error!void {
        var lines: std.ArrayList([]const u8) = .empty;
        defer lines.deinit(page.allocator);
        var split = std.mem.splitScalar(u8, std.mem.trimEnd(u8, text, " \r\n"), '\n');
        while (split.next()) |line| try lines.append(page.allocator, std.mem.trimEnd(u8, line, " \t\r"));

        // One blank line separates blocks, however many the source has.
        var gap = false;
        var started = false;
        var at: usize = 0;
        while (at < lines.items.len) {
            const line = lines.items[at];
            const body = std.mem.trimStart(u8, line, " ");
            if (body.len == 0) {
                gap = true;
                at += 1;
                continue;
            }
            if (std.mem.startsWith(u8, body, "<!--")) {
                while (at < lines.items.len and std.mem.indexOf(u8, lines.items[at], "-->") == null) at += 1;
                at += 1;
                continue;
            }
            if (gap and started) try page.out.writeByte('\n');
            gap = false;
            started = true;

            const indent = line.len - body.len;
            if (fenceOf(body)) |fence| {
                at += 1;
                while (at < lines.items.len) : (at += 1) {
                    const code = lines.items[at];
                    if (closes(code, fence)) break;
                    const own = @min(indent, code.len - std.mem.trimStart(u8, code, " ").len);
                    if (code.len > 0) {
                        try page.out.splatByteAll(' ', indent + 4);
                        try page.out.writeAll(code[own..]);
                    }
                    try page.out.writeByte('\n');
                }
                at += 1;
            } else if (levelOf(line) != null) {
                try page.heading(line);
                at += 1;
            } else if (body[0] == '|') {
                const first = at;
                while (at < lines.items.len and std.mem.startsWith(u8, std.mem.trimStart(u8, lines.items[at], " "), "|")) at += 1;
                try page.table(lines.items[first..at]);
            } else {
                const marker = if (body[0] == '>') "> ".len else markerOf(body) orelse 0;
                var joined: std.ArrayList(u8) = .empty;
                defer joined.deinit(page.allocator);
                try joined.appendSlice(page.allocator, body[@min(marker, body.len)..]);
                at += 1;
                while (at < lines.items.len and continues(lines.items[at], body[0] == '>')) : (at += 1) {
                    try joined.append(page.allocator, ' ');
                    try joined.appendSlice(page.allocator, std.mem.trimStart(u8, lines.items[at], " >"));
                }
                const spaces = try page.allocator.alloc(u8, indent + marker);
                defer page.allocator.free(spaces);
                @memset(spaces, ' ');
                const first = try std.mem.concat(page.allocator, u8, &.{ spaces[0..indent], body[0..marker] });
                defer page.allocator.free(first);
                try page.paragraph(joined.items, first, if (body[0] == '>') first else spaces);
            }
        }
    }

    /// `line` with its `#`s, which `ansi` shows as bold instead.
    pub fn heading(page: Page, line: []const u8) Error!void {
        if (!page.ansi) return page.out.print("{s}\n", .{line});
        try page.out.writeAll(bold_on);
        var spans: Spans = .{ .out = page.out, .ansi = false, .limit = null, .keep_ticks = false };
        try spans.inlines(std.mem.trimStart(u8, line, "# "));
        try spans.finish();
        try page.out.writeAll(bold_off ++ "\n");
    }

    /// `text` wrapped to `width`, its first line after `first` and the others
    /// after `rest`.
    pub fn paragraph(page: Page, text: []const u8, first: []const u8, rest: []const u8) Error!void {
        try page.out.writeAll(first);
        var spans: Spans = .{ .out = page.out, .ansi = page.ansi, .limit = width, .rest = rest, .column = columns(first) };
        try spans.inlines(text);
        try spans.finish();
        try page.out.writeByte('\n');
    }

    /// Columns when they fit; otherwise each row as its first cell, with the
    /// others indented below it.
    fn table(page: Page, lines: []const []const u8) Error!void {
        var arena_state: std.heap.ArenaAllocator = .init(page.allocator);
        defer arena_state.deinit();
        const arena = arena_state.allocator();

        const Cell = struct { source: []const u8, shown: []const u8, columns: usize };
        var rows: std.ArrayList([]const Cell) = .empty;
        var widths: std.ArrayList(usize) = .empty;
        for (lines, 0..) |line, number| {
            // The dashes under the header.
            if (number == 1 and std.mem.indexOfNone(u8, line, " |:-") == null) continue;
            var cells: std.ArrayList(Cell) = .empty;
            for (try cellsOf(arena, line)) |source| {
                var shown: Writer.Allocating = .init(arena);
                var spans: Spans = .{ .out = &shown.writer, .ansi = page.ansi, .limit = null };
                spans.inlines(source) catch return error.OutOfMemory;
                spans.finish() catch return error.OutOfMemory;
                const cell: Cell = .{ .source = source, .shown = shown.written(), .columns = spans.column };
                if (cells.items.len == widths.items.len) try widths.append(arena, 0);
                const widest = &widths.items[cells.items.len];
                widest.* = @max(widest.*, cell.columns);
                try cells.append(arena, cell);
            }
            try rows.append(arena, cells.items);
        }
        var total: usize = 2 * (widths.items.len -| 1);
        for (widths.items) |columns_wide| total += columns_wide;

        if (total <= width) {
            for (rows.items, 0..) |row, number| {
                for (row, 0..) |cell, index| {
                    try page.out.writeAll(cell.shown);
                    if (index + 1 < row.len) try page.out.splatByteAll(' ', widths.items[index] - cell.columns + 2);
                }
                try page.out.writeByte('\n');
                if (number > 0) continue;
                try page.out.splatByteAll('-', total);
                try page.out.writeByte('\n');
            }
            return;
        }
        const header = rows.items[0];
        for (rows.items[1..]) |row| {
            for (row, 0..) |cell, index| {
                if (index == 0) {
                    try page.paragraph(cell.source, "", "");
                } else if (row.len > 2 and index < header.len) {
                    const labelled = try std.fmt.allocPrint(arena, "{s}: {s}", .{ header[index].source, cell.source });
                    try page.paragraph(labelled, "    ", "      ");
                } else {
                    try page.paragraph(cell.source, "    ", "    ");
                }
            }
        }
    }
};

/// How many columns `text` takes, at one for each code point.
pub fn columns(text: []const u8) usize {
    var count: usize = 0;
    for (text) |byte| count += @intFromBool(byte & 0xC0 != 0x80);
    return count;
}

/// Writes inline Markdown, breaking lines between words.
const Spans = struct {
    out: *Writer,
    ansi: bool,
    /// The columns a line may take, or null to never break one.
    limit: ?usize,
    rest: []const u8 = "",
    column: usize = 0,
    /// Without styles, show code in the backticks it was written with.
    keep_ticks: bool = true,

    /// The word being gathered, with the styles that start or end in it.
    word: [512]u8 = undefined,
    word_len: usize = 0,
    word_columns: usize = 0,
    space: bool = false,
    bold: bool = false,

    fn inlines(spans: *Spans, text: []const u8) Error!void {
        var at: usize = 0;
        while (at < text.len) {
            const rest = text[at..];
            switch (rest[0]) {
                '\\' => if (rest.len > 1 and std.ascii.isPrint(rest[1]) and !std.ascii.isAlphanumeric(rest[1]) and rest[1] != ' ') {
                    try spans.put(rest[1..2]);
                    at += 2;
                    continue;
                },
                '`' => {
                    const ticks = std.mem.indexOfNone(u8, rest, "`") orelse rest.len;
                    if (std.mem.indexOfPos(u8, rest, ticks, rest[0..ticks])) |end| {
                        if (spans.ansi) try spans.style(code_on) else if (spans.keep_ticks) try spans.put(rest[0..ticks]);
                        try spans.put(rest[ticks..end]);
                        if (spans.ansi) try spans.style(code_off) else if (spans.keep_ticks) try spans.put(rest[0..ticks]);
                        at += end + ticks;
                        continue;
                    }
                },
                '*' => if (std.mem.startsWith(u8, rest, "**")) {
                    if (spans.bold or std.mem.indexOfPos(u8, rest, 2, "**") != null) {
                        spans.bold = !spans.bold;
                        if (spans.ansi) try spans.style(if (spans.bold) bold_on else bold_off);
                        at += 2;
                        continue;
                    }
                } else if (std.mem.indexOfScalarPos(u8, rest, 1, '*')) |end| {
                    if (end > 1 and rest[1] != ' ' and rest[end - 1] != ' ') {
                        try spans.inlines(rest[1..end]);
                        at += end + 1;
                        continue;
                    }
                },
                '[' => if (std.mem.indexOf(u8, rest, "](")) |middle| {
                    if (std.mem.indexOfScalarPos(u8, rest, middle, ')')) |end| {
                        if (std.mem.indexOfScalarPos(u8, rest[0..middle], 1, '[') == null) {
                            const label = rest[1..middle];
                            const target = rest[middle + 2 .. end];
                            try spans.inlines(label);
                            // A page's name is its link's text; a site's is not.
                            if (std.mem.indexOf(u8, target, "://") != null and !std.mem.eql(u8, label, target)) {
                                try spans.put(" (");
                                try spans.put(target);
                                try spans.put(")");
                            }
                            at += end + 1;
                            continue;
                        }
                    }
                },
                else => {},
            }
            try spans.put(rest[0..1]);
            at += 1;
        }
    }

    fn put(spans: *Spans, text: []const u8) Error!void {
        for (text) |byte| {
            if (byte == ' ') {
                try spans.endWord();
                spans.space = true;
                continue;
            }
            if (spans.word_len == spans.word.len) try spans.endWord();
            spans.word[spans.word_len] = byte;
            spans.word_len += 1;
            spans.word_columns += @intFromBool(byte & 0xC0 != 0x80);
        }
    }

    fn style(spans: *Spans, escape: []const u8) Error!void {
        if (spans.word_len + escape.len > spans.word.len) try spans.endWord();
        @memcpy(spans.word[spans.word_len..][0..escape.len], escape);
        spans.word_len += escape.len;
    }

    fn endWord(spans: *Spans) Error!void {
        if (spans.word_len == 0) return;
        if (spans.space) {
            const breaks = if (spans.limit) |limit| spans.column + 1 + spans.word_columns > limit else false;
            if (breaks) {
                try spans.out.writeByte('\n');
                try spans.out.writeAll(spans.rest);
                spans.column = columns(spans.rest);
            } else {
                try spans.out.writeByte(' ');
                spans.column += 1;
            }
            spans.space = false;
        }
        try spans.out.writeAll(spans.word[0..spans.word_len]);
        spans.column += spans.word_columns;
        spans.word_len = 0;
        spans.word_columns = 0;
    }

    fn finish(spans: *Spans) Error!void {
        try spans.endWord();
    }
};

/// The backticks that open a fenced block, when `body` does.
fn fenceOf(body: []const u8) ?[]const u8 {
    const ticks = std.mem.indexOfNone(u8, body, "`") orelse body.len;
    return if (ticks >= 3) body[0..ticks] else null;
}

fn closes(line: []const u8, fence: []const u8) bool {
    const body = std.mem.trim(u8, line, " ");
    return std.mem.startsWith(u8, body, fence) and std.mem.indexOfNone(u8, body, "`") == null;
}

/// 1 for `# Title`, and so on; null when `line` is no heading.
fn levelOf(line: []const u8) ?usize {
    const hashes = std.mem.indexOfNone(u8, line, "#") orelse return null;
    return if (hashes >= 1 and hashes <= 6 and line[hashes] == ' ') hashes else null;
}

/// The length of the `- ` or `1. ` that opens a list item.
fn markerOf(body: []const u8) ?usize {
    if (std.mem.startsWith(u8, body, "- ") or std.mem.startsWith(u8, body, "* ")) return 2;
    const digits = std.mem.indexOfNone(u8, body, "0123456789") orelse return null;
    return if (digits > 0 and std.mem.startsWith(u8, body[digits..], ". ")) digits + 2 else null;
}

/// Whether `line` is more of the paragraph, list item or quote above it.
fn continues(line: []const u8, quoted: bool) bool {
    const body = std.mem.trimStart(u8, line, " ");
    if (body.len == 0 or body[0] == '|' or std.mem.startsWith(u8, body, "<!--")) return false;
    if (body[0] == '>') return quoted and body.len > 1;
    return fenceOf(body) == null and levelOf(line) == null and markerOf(body) == null;
}

/// A row's cells. A `\|` is a pipe inside one.
fn cellsOf(arena: Allocator, line: []const u8) Allocator.Error![]const []const u8 {
    var cells: std.ArrayList([]const u8) = .empty;
    var cell: std.ArrayList(u8) = .empty;
    const row = std.mem.trim(u8, line, " ");
    var at: usize = 1;
    while (at < row.len) : (at += 1) {
        if (std.mem.startsWith(u8, row[at..], "\\|")) {
            at += 1;
            try cell.append(arena, '|');
        } else if (row[at] == '|') {
            try cells.append(arena, std.mem.trim(u8, cell.items, " "));
            cell = .empty;
        } else {
            try cell.append(arena, row[at]);
        }
    }
    const last = std.mem.trim(u8, cell.items, " ");
    if (last.len > 0) try cells.append(arena, last);
    return cells.items;
}

/// One heading and what is under it.
pub const Section = struct {
    level: usize,
    title: []const u8,
    /// From the heading to the next one, whatever its level.
    own: []const u8,
    /// Where the heading starts in the page.
    start: usize,
};

pub fn sections(allocator: Allocator, text: []const u8) Allocator.Error![]const Section {
    var found: std.ArrayList(Section) = .empty;
    var fence: ?[]const u8 = null;
    var start: usize = 0;
    while (start < text.len) {
        const end = std.mem.indexOfScalarPos(u8, text, start, '\n') orelse text.len;
        const line = std.mem.trimEnd(u8, text[start..end], " \t\r");
        const body = std.mem.trimStart(u8, line, " ");
        if (fence) |open| {
            if (closes(line, open)) fence = null;
        } else if (fenceOf(body)) |open| {
            fence = open;
        } else if (levelOf(line)) |level| {
            if (found.items.len > 0) {
                const last = &found.items[found.items.len - 1];
                last.own = text[last.start..start];
            }
            try found.append(allocator, .{ .level = level, .title = line[level + 1 ..], .own = text[start..], .start = start });
        }
        start = end + 1;
    }
    return found.toOwnedSlice(allocator);
}

/// Whether `anchor` names the section `title` heads, as a link to it would:
/// lowercase, with `-` for spaces and without punctuation.
pub fn anchors(title: []const u8, anchor: []const u8) bool {
    var at: usize = 0;
    for (title) |byte| {
        const c = anchorByte(byte) orelse continue;
        if (at == anchor.len or std.ascii.toLower(anchor[at]) != c) return false;
        at += 1;
    }
    return at == anchor.len;
}

pub fn writeAnchor(out: *Writer, title: []const u8) Writer.Error!void {
    for (title) |byte| if (anchorByte(byte)) |c| try out.writeByte(c);
}

fn anchorByte(byte: u8) ?u8 {
    if (byte == ' ') return '-';
    if (std.ascii.isAlphanumeric(byte) or byte == '-' or byte == '_' or byte >= 0x80) return std.ascii.toLower(byte);
    return null;
}

fn expectRendered(ansi: bool, source: []const u8, expected: []const u8) !void {
    var out: Writer.Allocating = .init(std.testing.allocator);
    defer out.deinit();
    const page: Page = .{ .allocator = std.testing.allocator, .out = &out.writer, .ansi = ansi };
    try page.render(source);
    try std.testing.expectEqualStrings(expected, out.written());
}

test "paragraphs and list items wrap under their own indent" {
    try expectRendered(false,
        \\One line that goes on
        \\over two, with **bold**, *stress*, `code | x` and [a link](other.md) to [a site](https://example.com).
        \\
        \\
        \\- An item long enough that its text has to wrap onto a second line of the terminal
        \\  and is written over two
        \\    1. nested \*literally\*
    ,
        \\One line that goes on over two, with bold, stress, `code | x` and a link to a
        \\site (https://example.com).
        \\
        \\- An item long enough that its text has to wrap onto a second line of the
        \\  terminal and is written over two
        \\    1. nested *literally*
        \\
    );
}

test "code is shown as written, and comments are not shown" {
    try expectRendered(false,
        \\## Title
        \\<!-- given
        \\hidden
        \\-->
        \\```doxa
        \\# not a heading
        \\if a {
        \\
        \\    b * c
        \\}
        \\```
    ,
        \\## Title
        \\    # not a heading
        \\    if a {
        \\
        \\        b * c
        \\    }
        \\
    );
}

test "a table that fits has columns, and one that does not has a block for each row" {
    try expectRendered(false,
        \\| Type | Holds |
        \\| --- | --- |
        \\| `int \| nothing` | a number |
        \\| byte | é |
    ,
        \\Type             Holds
        \\-------------------------
        \\`int | nothing`  a number
        \\byte             é
        \\
    );
    try expectRendered(false, "| A | B | C |\n|---|---|---|\n| one | " ++ "word " ** 16 ++ "| last |",
        \\one
        \\    B: word word word word word word word word word word word word word word
        \\      word word
        \\    C: last
        \\
    );
}

test "styles take no columns and replace the marks" {
    try expectRendered(true, "# A `b`\n\n**c** `d`", "\x1b[1mA b\x1b[22m\n\n\x1b[1mc\x1b[22m \x1b[36md\x1b[39m\n");
}

test "a section ends at the next heading, and an anchor names it" {
    const found = try sections(std.testing.allocator, "# A\n\n```\n# no\n```\n## B, `c` d\nbody\n");
    defer std.testing.allocator.free(found);
    try std.testing.expectEqual(2, found.len);
    try std.testing.expectEqualStrings("# A\n\n```\n# no\n```\n", found[0].own);
    try std.testing.expectEqualStrings("## B, `c` d\nbody\n", found[1].own);
    try std.testing.expect(anchors(found[1].title, "b-c-d"));
    try std.testing.expect(!anchors(found[1].title, "b-c"));
    try std.testing.expect(!anchors(found[1].title, "b-c-d-e"));
}
