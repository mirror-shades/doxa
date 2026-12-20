//! The command line's own endings. These drive the binary, so they run with
//! the program suites (`suites.zig`).

const std = @import("std");
const testing = std.testing;

const harness = @import("harness.zig");

test "cli: top-level help prints the usage alone and succeeds" {
    const allocator = testing.allocator;
    const doxa: harness.Doxa = try .init(allocator, testing.io);
    defer doxa.deinit(allocator);
    for ([_][]const u8{ "--help", "-h" }) |flag| {
        const capture = try doxa.run(allocator, testing.io, .{ .args = &.{flag} });
        defer capture.deinit(allocator);
        try testing.expect(capture.succeeded());
        try testing.expect(std.mem.startsWith(u8, capture.stderr, "Doxa Programming Language\n"));
    }
}
