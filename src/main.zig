//! The `doxa` executable: hand control to the driver.

const std = @import("std");
const driver = @import("driver/driver.zig");

/// Every pass recurses over the syntax tree, whose depth the parser bounds
/// (`max_nesting`, `max_tree_height`). The deepest tree it lets through took a
/// debug build 14 MiB, and the main thread's stack is the system's choice:
/// 8 MiB on macOS. So the compiler runs on a stack of its own, which costs
/// address space until it is touched.
const stack_size = 64 * 1024 * 1024;

pub fn main(init: std.process.Init) !void {
    var result: anyerror!void = {};
    const compiler = std.Thread.spawn(.{ .stack_size = stack_size }, runInto, .{ &result, init }) catch
        return driver.run(init);
    compiler.join();
    return result;
}

fn runInto(result: *anyerror!void, init: std.process.Init) void {
    result.* = driver.run(init);
}
