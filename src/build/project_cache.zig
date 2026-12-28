//! Where a project's own build files go: a directory of its own under the
//! machine-wide cache (`shared_cache.zig`), so that nothing is left in the
//! project or wherever `doxa` was called. `--cache-dir` names another.
//!
//! A project is the nearest directory at or above a source file that holds a
//! `build.doxa`, or the file's own directory when there is none. Beside each
//! cache `<key>` lies `<key>.root`, which holds the project's path and is
//! written by every build. A new project's first build deletes the caches
//! whose project is gone or was not built for a month: out of sight, nobody
//! else would.

const std = @import("std");
const constants = @import("../common/constants.zig");
const shared_cache = @import("shared_cache.zig");

const Environ = std.process.Environ.Map;
const Dir = std.Io.Dir;

const marker_extension = ".root";
const unused_seconds = 30 * std.time.s_per_day;

pub const ProjectCache = struct {
    /// Absolute.
    project: []const u8,
    /// Absolute. It need not exist yet.
    path: []const u8,
    /// The directory of every project's cache, or null when this one lies in
    /// the project because the machine-wide cache cannot be written.
    parent: ?[]const u8 = null,

    /// Create the directory and note that the project uses it.
    pub fn open(cache: ProjectCache, io: std.Io, arena: std.mem.Allocator) !void {
        const parent = cache.parent orelse return;
        const marker = try cache.markerPath(arena);
        try Dir.cwd().createDirPath(io, parent);
        const known = if (Dir.cwd().access(io, cache.path, .{})) |_| true else |_| false;
        try Dir.cwd().writeFile(io, .{ .sub_path = marker, .data = cache.project });
        if (known) return;
        try Dir.cwd().createDirPath(io, cache.path);
        sweep(io, arena, parent, std.Io.Clock.real.now(io).toSeconds()) catch {};
    }

    fn markerPath(cache: ProjectCache, arena: std.mem.Allocator) ![]const u8 {
        return std.mem.concat(arena, u8, &.{ cache.path, marker_extension });
    }
};

/// The cache for the sources in `source_dir`.
pub fn locate(io: std.Io, arena: std.mem.Allocator, environ: *const Environ, source_dir: []const u8) !ProjectCache {
    const start = try Dir.cwd().realPathFileAlloc(io, source_dir, arena);
    const project = nearestBuildScript(io, arena, start) orelse start;
    const invocation_dir = try Dir.cwd().realPathFileAlloc(io, ".", arena);
    const base = try shared_cache.machineWide(io, arena, environ, invocation_dir) orelse
        return .{ .project = project, .path = try std.fs.path.join(arena, &.{ project, constants.FALLBACK_CACHE_DIR }) };
    const parent = try std.fs.path.join(arena, &.{ base, "projects" });
    return .{
        .project = project,
        .path = try std.fs.path.join(arena, &.{ parent, try keyOf(arena, project) }),
        .parent = parent,
    };
}

/// The nearest directory at or above the absolute `start` with a build script.
pub fn nearestBuildScript(io: std.Io, arena: std.mem.Allocator, start: []const u8) ?[]const u8 {
    var dir = start;
    while (true) {
        const script = std.fs.path.join(arena, &.{ dir, constants.BUILD_SCRIPT }) catch return null;
        if (Dir.cwd().statFile(io, script, .{})) |stat| {
            if (stat.kind == .file) return dir;
        } else |_| {}
        dir = std.fs.path.dirname(dir) orelse return null;
    }
}

/// The project's name, for a person who looks, and a hash of its whole path.
fn keyOf(arena: std.mem.Allocator, project: []const u8) ![]const u8 {
    const base = std.fs.path.basename(project);
    const name = try arena.dupe(u8, base[0..@min(base.len, 40)]);
    for (name) |*c| {
        if (!std.ascii.isAlphanumeric(c.*) and c.* != '-' and c.* != '_') c.* = '_';
    }
    var digest: [std.crypto.hash.sha2.Sha256.digest_length]u8 = undefined;
    std.crypto.hash.sha2.Sha256.hash(project, &digest, .{});
    return std.fmt.allocPrint(arena, "{s}-{x}", .{ name, digest[0..8] });
}

/// Delete the caches in `parent` that no project uses any more. One that
/// cannot be judged or deleted now is left for the next time.
fn sweep(io: std.Io, arena: std.mem.Allocator, parent: []const u8, now: i64) !void {
    var dir = try Dir.cwd().openDir(io, parent, .{ .iterate = true });
    defer dir.close(io);
    var markers: std.ArrayList([]const u8) = .empty;
    var entries = dir.iterate();
    while (try entries.next(io)) |entry| {
        if (std.mem.endsWith(u8, entry.name, marker_extension)) try markers.append(arena, try arena.dupe(u8, entry.name));
    }
    for (markers.items) |marker| {
        const key = marker[0 .. marker.len - marker_extension.len];
        const project = dir.readFileAlloc(io, marker, arena, .limited(64 * 1024)) catch continue;
        // Another build may be writing it. Nor is anything deleted that this
        // module did not name.
        if (!std.mem.eql(u8, key, try keyOf(arena, project))) continue;
        const stat = dir.statFile(io, marker, .{}) catch continue;
        const unused = now - stat.mtime.toSeconds() > unused_seconds;
        const gone = if (Dir.cwd().access(io, project, .{})) |_| false else |err| err == error.FileNotFound;
        if (!unused and !gone) continue;
        dir.deleteTree(io, key) catch continue;
        dir.deleteFile(io, marker) catch {};
    }
}

const testing = std.testing;

const Fixture = struct {
    arena: std.heap.ArenaAllocator,
    tmp: testing.TmpDir,
    root: []const u8,
    environ: Environ,

    fn init(self: *Fixture) !void {
        self.arena = .init(testing.allocator);
        self.tmp = testing.tmpDir(.{});
        self.root = try self.tmp.dir.realPathFileAlloc(testing.io, ".", self.arena.allocator());
        self.environ = .init(testing.allocator);
        try self.environ.put(shared_cache.ENV, try self.path("cache"));
    }

    fn deinit(self: *Fixture) void {
        self.environ.deinit();
        self.tmp.cleanup();
        self.arena.deinit();
    }

    fn path(self: *Fixture, sub_path: []const u8) ![]const u8 {
        const alloc = self.arena.allocator();
        const native = try alloc.dupe(u8, sub_path);
        for (native) |*c| {
            if (c.* == '/') c.* = std.fs.path.sep;
        }
        return std.fs.path.join(alloc, &.{ self.root, native });
    }

    fn cacheOf(self: *Fixture, sub_path: []const u8) !ProjectCache {
        return locate(testing.io, self.arena.allocator(), &self.environ, try self.path(sub_path));
    }

    fn exists(self: *Fixture, absolute: []const u8) bool {
        _ = self;
        return if (Dir.cwd().access(testing.io, absolute, .{})) |_| true else |_| false;
    }
};

test "project cache: every source below a build script shares one, others go by directory" {
    var f: Fixture = undefined;
    try f.init();
    defer f.deinit();
    const io = testing.io;
    try f.tmp.dir.createDirPath(io, "a/app/src/deep");
    try f.tmp.dir.createDirPath(io, "b/app");
    try f.tmp.dir.createDirPath(io, "loose");
    try f.tmp.dir.writeFile(io, .{ .sub_path = "a/app/build.doxa", .data = "" });

    const app = try f.cacheOf("a/app");
    try testing.expectEqualStrings(try f.path("a/app"), app.project);
    try testing.expect(std.mem.startsWith(u8, app.path, try f.path("cache/projects/app-")));
    try testing.expectEqualStrings(app.path, (try f.cacheOf("a/app/src/deep")).path);
    try testing.expectEqualStrings(app.path, (try f.cacheOf("a/app/src/../src")).path);
    // A project of the same name elsewhere has its own.
    try testing.expect(!std.mem.eql(u8, app.path, (try f.cacheOf("b/app")).path));
    try testing.expectEqualStrings(try f.path("loose"), (try f.cacheOf("loose")).project);
}

test "project cache: it lies in the project when the machine-wide one cannot be written" {
    var f: Fixture = undefined;
    try f.init();
    defer f.deinit();
    try f.tmp.dir.writeFile(testing.io, .{ .sub_path = "file", .data = "" });
    try f.tmp.dir.createDirPath(testing.io, "app");
    try f.environ.put(shared_cache.ENV, try f.path("file/below"));
    const cache = try f.cacheOf("app");
    try testing.expectEqualStrings(try f.path("app/" ++ constants.FALLBACK_CACHE_DIR), cache.path);
    try testing.expect(cache.parent == null);
}

test "project cache: a new project's first build deletes the caches nobody uses" {
    var f: Fixture = undefined;
    try f.init();
    defer f.deinit();
    const io = testing.io;
    const arena = f.arena.allocator();
    for ([_][]const u8{ "gone", "kept", "new" }) |name| try f.tmp.dir.createDirPath(io, name);
    const gone = try f.cacheOf("gone");
    const kept = try f.cacheOf("kept");
    const new = try f.cacheOf("new");
    try gone.open(io, arena);
    try kept.open(io, arena);
    // What this module did not name stays, whatever its marker says.
    try f.tmp.dir.createDirPath(io, "cache/projects/other");
    try f.tmp.dir.writeFile(io, .{ .sub_path = "cache/projects/other.root", .data = "/no/such/project" });

    try f.tmp.dir.deleteTree(io, "gone");
    try kept.open(io, arena);
    try testing.expect(f.exists(gone.path));
    try new.open(io, arena);
    try testing.expect(!f.exists(gone.path));
    try testing.expect(!f.exists(try gone.markerPath(arena)));
    try testing.expect(f.exists(kept.path) and f.exists(new.path));
    try testing.expect(f.exists(try f.path("cache/projects/other")));

    // A month later, one of the two has been built since.
    const now = std.Io.Clock.real.now(io).toSeconds();
    try sweep(io, arena, new.parent.?, now + unused_seconds - 60);
    try testing.expect(f.exists(kept.path) and f.exists(new.path));
    try sweep(io, arena, new.parent.?, now + unused_seconds + 60);
    try testing.expect(!f.exists(kept.path) and !f.exists(new.path));
}
