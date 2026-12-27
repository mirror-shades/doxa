//! `std/error.zig` sorts the library's errors into kinds by name, over an
//! `anyerror`, where Zig accepts a name no error has. This calls it with the
//! set of errors the library can return, where Zig refuses one that is not in
//! the set: a misspelled name, or one a new Zig renamed, fails the build at its
//! own line.

const std = @import("std");
const testing = std.testing;

const errors = @import("../std/error.zig");
const http = @import("../std/http/http.zig");
const tui = @import("../std/tui/tui.zig");

fn ErrorOf(comptime function: anytype) type {
    return @typeInfo(@typeInfo(@TypeOf(function)).@"fn".return_type.?).error_union.error_set;
}

const Library = std.Io.File.OpenError ||
    std.Io.File.Reader.Error ||
    std.Io.File.Writer.Error ||
    std.Io.Dir.CreateDirError ||
    std.process.SpawnError ||
    std.process.CurrentPathError ||
    std.json.ParseError(std.json.Scanner) ||
    // `std.json`'s writer, on text JSON cannot hold.
    error{InvalidUtf8} ||
    // `std.process`, on what a child cannot be given.
    error{ InvalidArgument, InvalidEnvironment } ||
    ErrorOf(http.performRequest) ||
    ErrorOf(http.respond) ||
    ErrorOf(http.setLimit) ||
    ErrorOf(http.wsSend) ||
    ErrorOf(tui.enter);

test "std error: the table names only errors the library can return" {
    // `anyerror` here would let every name through.
    comptime std.debug.assert(@typeInfo(Library).error_set != null);
    const refused: Library = error.PermissionDenied;
    try testing.expectEqual(error.AccessDenied, errors.kindOf(refused));
}

test "std error: docs/stdlib.md publishes the table" {
    const gpa = testing.allocator;
    const guide = try std.Io.Dir.cwd().readFileAlloc(testing.io, "docs/stdlib.md", gpa, .limited(1 << 20));
    defer gpa.free(guide);
    inline for (@typeInfo(Library).error_set.?) |member| {
        const kind = errors.kindOf(@as(anyerror, @field(anyerror, member.name)));
        if (kind != error.Other) try expectPublished(guide, @errorName(kind), member.name);
    }
}

/// `guide`'s table row for `kind` lists `name`.
fn expectPublished(guide: []const u8, kind: []const u8, name: []const u8) !void {
    var buffer: [128]u8 = undefined;
    var lines = std.mem.splitScalar(u8, guide, '\n');
    while (lines.next()) |line| {
        if (!std.mem.startsWith(u8, line, try std.fmt.bufPrint(&buffer, "| `{s}` |", .{kind}))) continue;
        if (std.mem.indexOf(u8, line, try std.fmt.bufPrint(&buffer, "`{s}`", .{name})) != null) return;
    }
    std.debug.print("docs/stdlib.md does not list {s} under {s}\n", .{ name, kind });
    return error.NotPublished;
}

test "std error: an error the table does not name is Other" {
    try testing.expectEqual(error.Other, errors.kindOf(@as(anyerror, error.InventedHere)));
}
