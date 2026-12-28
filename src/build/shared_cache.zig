//! The machine-wide cache: objects that are the same for every program, which
//! are the runtime's and the standard library's inline-Zig shims. A project's
//! own objects go in its cache directory (`project_cache.zig`). Both hold the same layout, and every
//! object is keyed by all that built it, so projects, installs and compiler
//! versions share this one safely.

const std = @import("std");
const builtin = @import("builtin");
const shared_file = @import("../utils/shared_file.zig");

const Environ = std.process.Environ.Map;

/// Names the directory itself, in place of the platform's.
pub const ENV = "DOXA_SHARED_CACHE_DIR";

/// The absolute directory to use, created. It is `project_dir` when the
/// environment names no place for one or the place cannot be written: a build
/// then only loses the sharing.
pub fn resolve(io: std.Io, arena: std.mem.Allocator, environ: *const Environ, invocation_dir: []const u8, project_dir: []const u8) ![]const u8 {
    return try machineWide(io, arena, environ, invocation_dir) orelse project_dir;
}

/// The absolute directory, created, or null when there is no place for one.
pub fn machineWide(io: std.Io, arena: std.mem.Allocator, environ: *const Environ, invocation_dir: []const u8) !?[]const u8 {
    const dir = try locate(arena, builtin.os.tag, environ, invocation_dir) orelse return null;
    return if (writable(io, arena, dir)) dir else null;
}

/// The environment for the bundled Zig. Zig keeps its own machine-wide cache
/// (the libc and compiler-rt it builds) in the user's cache directory, and
/// fails without one. Where that cannot be written (no home directory, a
/// read-only one), it goes in `shared_dir` instead.
pub fn zigEnvironment(io: std.Io, arena: std.mem.Allocator, environ: *const Environ, shared_dir: []const u8) !*const Environ {
    if (nonEmpty(environ, zig_env) != null) return environ;
    if (try locateZig(arena, builtin.os.tag, environ)) |dir| {
        if (writable(io, arena, dir)) return environ;
    }
    const own = try arena.create(Environ);
    own.* = try environ.clone(arena);
    try own.put(zig_env, try std.fs.path.join(arena, &.{ shared_dir, "zig-global" }));
    return own;
}

const zig_env = "ZIG_GLOBAL_CACHE_DIR";

/// Zig 0.16's own default. Zig would read a relative `XDG_CACHE_HOME` from the
/// directory it runs in, so one counts as no default.
fn locateZig(arena: std.mem.Allocator, os: std.Target.Os.Tag, environ: *const Environ) !?[]const u8 {
    if (os == .windows) return under(arena, environ, "LOCALAPPDATA", &.{"zig"});
    if (nonEmpty(environ, "XDG_CACHE_HOME") != null) return under(arena, environ, "XDG_CACHE_HOME", &.{"zig"});
    return under(arena, environ, "HOME", &.{ ".cache", "zig" });
}

fn locate(arena: std.mem.Allocator, os: std.Target.Os.Tag, environ: *const Environ, invocation_dir: []const u8) !?[]const u8 {
    if (nonEmpty(environ, ENV)) |dir| return try std.fs.path.resolve(arena, &.{ invocation_dir, dir });
    if (os == .windows) return under(arena, environ, "LOCALAPPDATA", &.{ "doxa", "cache" });
    if (os == .macos) return under(arena, environ, "HOME", &.{ "Library", "Caches", "doxa" });
    return try under(arena, environ, "XDG_CACHE_HOME", &.{"doxa"}) orelse
        try under(arena, environ, "HOME", &.{ ".cache", "doxa" });
}

/// `parts` below the directory a variable names. A relative one is ignored, as
/// the XDG specification asks: it would name a new cache per directory.
fn under(arena: std.mem.Allocator, environ: *const Environ, name: []const u8, parts: []const []const u8) !?[]const u8 {
    const base = nonEmpty(environ, name) orelse return null;
    if (!std.fs.path.isAbsolute(base)) return null;
    return try std.fs.path.join(arena, try std.mem.concat(arena, []const u8, &.{ &.{base}, parts }));
}

fn nonEmpty(environ: *const Environ, name: []const u8) ?[]const u8 {
    const value = environ.get(name) orelse return null;
    return if (value.len == 0) null else value;
}

fn writable(io: std.Io, arena: std.mem.Allocator, dir: []const u8) bool {
    const cwd = std.Io.Dir.cwd();
    cwd.createDirPath(io, dir) catch return false;
    const probe = std.fmt.allocPrint(arena, "{s}/{s}.tmp", .{ dir, shared_file.token(io) }) catch return false;
    cwd.createDir(io, probe, .default_dir) catch return false;
    cwd.deleteDir(io, probe) catch {};
    return true;
}

const testing = std.testing;

fn expectLocated(expected: ?[]const u8, os: std.Target.Os.Tag, vars: []const [2][]const u8) !void {
    var arena: std.heap.ArenaAllocator = .init(testing.allocator);
    defer arena.deinit();
    var environ: Environ = .init(testing.allocator);
    defer environ.deinit();
    for (vars) |entry| try environ.put(entry[0], entry[1]);
    const found = try locate(arena.allocator(), os, &environ, "/work") orelse return testing.expectEqual(expected, null);
    try testing.expectEqualStrings(expected orelse return error.UnexpectedLocation, found);
}

test "shared cache: the platform's cache directory, unless the environment names one" {
    if (builtin.os.tag == .windows) return error.SkipZigTest;
    try expectLocated("/h/.cache/doxa", .linux, &.{.{ "HOME", "/h" }});
    try expectLocated("/x/doxa", .linux, &.{ .{ "HOME", "/h" }, .{ "XDG_CACHE_HOME", "/x" } });
    try expectLocated("/h/.cache/doxa", .linux, &.{ .{ "HOME", "/h" }, .{ "XDG_CACHE_HOME", "relative" } });
    try expectLocated("/h/Library/Caches/doxa", .macos, &.{ .{ "HOME", "/h" }, .{ "XDG_CACHE_HOME", "/x" } });
    try expectLocated("/l/doxa/cache", .windows, &.{ .{ "HOME", "/h" }, .{ "LOCALAPPDATA", "/l" } });
    try expectLocated("/work/mine", .linux, &.{ .{ "HOME", "/h" }, .{ ENV, "mine" } });
    try expectLocated("/h/.cache/doxa", .linux, &.{ .{ "HOME", "/h" }, .{ ENV, "" } });
    try expectLocated(null, .linux, &.{});
}

test "shared cache: a place that cannot be written leaves the project's cache" {
    const io = testing.io;
    var arena: std.heap.ArenaAllocator = .init(testing.allocator);
    defer arena.deinit();
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const root = try tmp.dir.realPathFileAlloc(io, ".", arena.allocator());
    try tmp.dir.writeFile(io, .{ .sub_path = "file", .data = "" });
    var environ: Environ = .init(testing.allocator);
    defer environ.deinit();

    try environ.put(ENV, "file/below");
    try testing.expectEqualStrings("project", try resolve(io, arena.allocator(), &environ, root, "project"));
    try environ.put(ENV, "new/dir");
    const made = try resolve(io, arena.allocator(), &environ, root, "project");
    try testing.expect(std.mem.startsWith(u8, made, root));
    var dir = try tmp.dir.openDir(io, "new/dir", .{});
    dir.close(io);
}

test "shared cache: Zig's own cache moves only when its default cannot be written" {
    if (builtin.os.tag == .windows) return error.SkipZigTest;
    const io = testing.io;
    var arena: std.heap.ArenaAllocator = .init(testing.allocator);
    defer arena.deinit();
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const root = try tmp.dir.realPathFileAlloc(io, ".", arena.allocator());
    try tmp.dir.writeFile(io, .{ .sub_path = "file", .data = "" });
    const home = try std.fs.path.join(arena.allocator(), &.{ root, "home" });
    const file = try std.fs.path.join(arena.allocator(), &.{ root, "file" });

    const Case = struct { vars: []const [2][]const u8, expected: ?[]const u8 };
    for ([_]Case{
        .{ .vars = &.{.{ "HOME", home }}, .expected = null },
        .{ .vars = &.{ .{ "HOME", file }, .{ "XDG_CACHE_HOME", home } }, .expected = null },
        .{ .vars = &.{ .{ "HOME", file }, .{ zig_env, "/chosen" } }, .expected = "/chosen" },
        .{ .vars = &.{}, .expected = "/shared/zig-global" },
        .{ .vars = &.{.{ "HOME", file }}, .expected = "/shared/zig-global" },
        .{ .vars = &.{ .{ "HOME", home }, .{ "XDG_CACHE_HOME", "relative" } }, .expected = "/shared/zig-global" },
    }) |case| {
        var environ: Environ = .init(testing.allocator);
        defer environ.deinit();
        for (case.vars) |entry| try environ.put(entry[0], entry[1]);
        const found = try zigEnvironment(io, arena.allocator(), &environ, "/shared");
        if (case.expected) |expected| {
            try testing.expectEqualStrings(expected, found.get(zig_env).?);
        } else {
            try testing.expect(found.get(zig_env) == null);
        }
    }
}
