//! Reuse the last successful link or run `zig build-exe` over the runtime,
//! program and inline-Zig objects and write the binary's debug information.

const std = @import("std");
const Build = @import("context.zig").Build;
const link_cache = @import("link_cache.zig");
const debug_info = @import("debug_info.zig");

pub fn exec(
    build: *const Build,
    obj_path: []const u8,
    runtime_obj_path: []const u8,
    inline_zig_wrapper_paths: []const []const u8,
) !void {
    var arena = std.heap.ArenaAllocator.init(build.allocator);
    defer arena.deinit();
    const allocator = arena.allocator();
    var args_ln = std.array_list.Managed([]const u8).init(allocator);
    try args_ln.append(build.zig_exe_path);
    try args_ln.append("build-exe");
    const objects_start = args_ln.items.len;
    try args_ln.append(runtime_obj_path);
    try args_ln.append(obj_path);
    try args_ln.appendSlice(inline_zig_wrapper_paths);
    const objects_end = args_ln.items.len;
    try args_ln.append(try std.fmt.allocPrint(allocator, "-femit-bin={s}", .{build.exe}));
    try build.target.appendTargetArg(&args_ln);
    try build.target.appendCpuArg(&args_ln);
    try args_ln.append(build.config.opt.zigFlag());
    // `--strip` leaves no debug information in the binary at all: none of the
    // program's, and none of the runtime's or libc's, which is most of an ELF
    // binary's size.
    if (!build.config.debug_info) try args_ln.append("-fstrip");
    // A build ID: what gdb's `.build-id/` lookup, debuginfod and crash tooling
    // match a binary to its debug file by. A content hash, so the same program
    // gets the same ID.
    if (build.target.usesElf()) try args_ln.append("--build-id=sha1");
    try args_ln.append("-lc");
    if (build.target.isWindows() and inline_zig_wrapper_paths.len > 0) {
        try args_ln.appendSlice(&.{ "-lws2_32", "-lcrypt32" });
    }

    for (build.lib_dirs) |dir| {
        try args_ln.append(try std.fmt.allocPrint(allocator, "-L{s}", .{dir}));
    }
    for (build.config.link_libs.items) |lib| {
        try args_ln.append(try std.fmt.allocPrint(allocator, "-l{s}", .{lib}));
    }
    for (build.config.frameworks.items) |fw| {
        try args_ln.append("-framework");
        try args_ln.append(fw);
    }

    build.profiler.begin("link-cache");
    const entry = link_cache.Entry.init(build, allocator, args_ln.items, args_ln.items[objects_start..objects_end]) catch null;
    const hit = if (entry) |e| e.matches(build) else false;
    build.profiler.end();
    if (hit) {
        // Still remove stale debug side files for --strip and Darwin runs.
        if (!build.config.debug_info or build.target.isDarwin()) try debug_info.write(build);
        return;
    }

    try runLinker(build, args_ln.items);
    try debug_info.write(build);
    if (entry) |e| e.save(build) catch {};
}

fn runLinker(build: *const Build, argv: []const []const u8) !void {
    build.profiler.begin("link");
    defer build.profiler.end();
    var child_ln = try std.process.spawn(build.io, .{
        .argv = argv,
        .cwd = .{ .path = build.cache_dir },
        .environ_map = build.zig_environ,
        .stdout = .inherit,
        .stderr = .inherit,
    });
    const term = try child_ln.wait(build.io);
    switch (term) {
        .exited => |code| if (code != 0) {
            build.reporter.reportBuildStepFailure("linking the executable", code);
            return error.Unexpected;
        },
        else => {
            build.reporter.reportBuildStepFailure("linking the executable", null);
            return error.Unexpected;
        },
    }
}
