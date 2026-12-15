//! The exit hooks the hook tests register (`docs/zig.md`, "Runtime
//! services"). Each writes its marker as a hook must: one system call, no
//! allocation, no lock.

const std = @import("std");
const builtin = @import("builtin");

extern fn doxa_on_exit(hook: *const fn () callconv(.c) void) callconv(.c) void;
extern fn doxa_out_of_memory() callconv(.c) noreturn;

/// Ends the program with the out-of-memory fault, as Zig whose allocation
/// failed with no error result to return it through does.
pub fn outOfMemory() noreturn {
    doxa_out_of_memory();
}

/// Registers `marker`. A case that expects its line right before a fault's
/// line also proves it ran once: a second run writes another line between.
pub fn watch() void {
    doxa_on_exit(&marker);
}

var runs: u32 = 0;

fn marker() callconv(.c) void {
    runs += 1;
    write(.stderr, if (runs == 1) "exit hook\n" else "exit hook again\n");
}

/// Registers `first`, `second`, then `first` again. Stdout shows the order an
/// ending runs them in, and how often.
pub fn pair() void {
    doxa_on_exit(&first);
    doxa_on_exit(&second);
    doxa_on_exit(&first);
}

fn first() callconv(.c) void {
    write(.stdout, "hook A\n");
}

fn second() callconv(.c) void {
    write(.stdout, "hook B\n");
}

const Stream = enum { stdout, stderr };

fn write(stream: Stream, text: []const u8) void {
    switch (builtin.os.tag) {
        .windows => {
            const which: u32 = switch (stream) {
                .stdout => @bitCast(@as(i32, -11)),
                .stderr => @bitCast(@as(i32, -12)),
            };
            var written: u32 = 0;
            _ = WriteFile(GetStdHandle(which), text.ptr, @intCast(text.len), &written, null);
        },
        else => _ = std.c.write(switch (stream) {
            .stdout => 1,
            .stderr => 2,
        }, text.ptr, text.len),
    }
}

extern "kernel32" fn GetStdHandle(which: u32) callconv(.winapi) ?*anyopaque;
extern "kernel32" fn WriteFile(file: ?*anyopaque, buffer: [*]const u8, length: u32, written: *u32, overlapped: ?*anyopaque) callconv(.winapi) c_int;
