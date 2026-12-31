//! The guides `doxa docs` shows. `docs/index.md` lists them, and that list is
//! the only one: `build.zig` installs the pages it names, and the command reads
//! the installed copy. So this file imports nothing but `std`.

const std = @import("std");

pub const Guide = struct {
    /// What a reader types: `arrays` for `arrays.md`, `hello` for
    /// `getstarted/1-hello.md`.
    name: []const u8,
    /// Relative to the docs directory, with `/` separators.
    path: []const u8,
    title: []const u8,
    summary: []const u8,
};

/// The section of the index that lists what `doxa docs` shows. Pages for people
/// working on Doxa itself are under another heading.
const heading = "## Documentation";

/// `doxa docs` reads the same declarations from `lib/std`.
const generated_reference = "stdlib-api.md";

/// The guides `index` lists, in its order. Each is a line of the form
/// `- [Title](page.md) — summary`. The strings are slices of `index`.
pub fn parse(allocator: std.mem.Allocator, index: []const u8) std.mem.Allocator.Error![]const Guide {
    var found: std.ArrayList(Guide) = .empty;
    var listing = false;
    var lines = std.mem.splitScalar(u8, index, '\n');
    while (lines.next()) |raw| {
        const line = std.mem.trimEnd(u8, raw, " \t\r");
        if (std.mem.startsWith(u8, line, "## ")) listing = std.mem.eql(u8, line, heading);
        if (!listing or !std.mem.startsWith(u8, line, "- [")) continue;
        const middle = std.mem.indexOf(u8, line, "](") orelse continue;
        const end = std.mem.indexOfScalarPos(u8, line, middle, ')') orelse continue;
        const path = line[middle + 2 .. end];
        if (!std.mem.endsWith(u8, path, ".md") or std.mem.eql(u8, path, generated_reference)) continue;
        try found.append(allocator, .{
            .name = nameOf(path),
            .path = path,
            .title = line["- [".len..middle],
            .summary = std.mem.trimStart(u8, line[end + 1 ..], " —-"),
        });
    }
    return found.toOwnedSlice(allocator);
}

fn nameOf(path: []const u8) []const u8 {
    const file = path[if (std.mem.lastIndexOfScalar(u8, path, '/')) |slash| slash + 1 else 0..];
    const stem = file[0 .. file.len - ".md".len];
    const digits = std.mem.indexOfNone(u8, stem, "0123456789") orelse return stem;
    return if (digits > 0 and stem[digits] == '-') stem[digits + 1 ..] else stem;
}

test "guides are the pages the index lists for users" {
    const found = try parse(std.testing.allocator,
        \\- [Before](before.md) — not under the heading
        \\## Documentation
        \\- [Hello world](getstarted/1-hello.md) — the first program
        \\- [Arrays](arrays.md) — dynamic and fixed
        \\- [API](stdlib-api.md) — generated
        \\- [Elsewhere](https://example.com) — not a page
        \\## For contributors
        \\- [Architecture](architecture.md) — stages
    );
    defer std.testing.allocator.free(found);
    try std.testing.expectEqual(2, found.len);
    try std.testing.expectEqualStrings("hello", found[0].name);
    try std.testing.expectEqualStrings("getstarted/1-hello.md", found[0].path);
    try std.testing.expectEqualStrings("arrays", found[1].name);
    try std.testing.expectEqualStrings("Arrays", found[1].title);
    try std.testing.expectEqualStrings("dynamic and fixed", found[1].summary);
}
