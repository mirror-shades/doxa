//! Files that processes sharing a cache directory write at the same time.
//! None is ever written under the name others read it by: it is written whole
//! under a name private to the process, then renamed into place.

const std = @import("std");

/// A name no other process, or other use in this one, picks.
pub const Token = [16]u8;

pub fn token(io: std.Io) Token {
    var bytes: [8]u8 = undefined;
    io.random(&bytes);
    return std.fmt.bytesToHex(bytes, .lower);
}

/// Make `path` hold exactly `data`. A file that already does is left alone,
/// so one another process is reading is never replaced by its equal.
pub fn ensure(io: std.Io, allocator: std.mem.Allocator, path: []const u8, data: []const u8) !void {
    if (holds(io, allocator, path, data)) return;
    const cwd = std.Io.Dir.cwd();
    const staged = try std.fmt.allocPrint(allocator, "{s}.{s}.tmp", .{ path, token(io) });
    defer allocator.free(staged);
    errdefer cwd.deleteFile(io, staged) catch {};
    try cwd.writeFile(io, .{ .sub_path = staged, .data = data });
    cwd.rename(staged, cwd, path, io) catch |err| {
        // Windows may refuse to replace a file that is open. Another process
        // that got there first wrote the same bytes.
        if (!holds(io, allocator, path, data)) return err;
        cwd.deleteFile(io, staged) catch {};
    };
}

fn holds(io: std.Io, allocator: std.mem.Allocator, path: []const u8, data: []const u8) bool {
    const found = std.Io.Dir.cwd().readFileAlloc(io, path, allocator, .limited(data.len + 1)) catch return false;
    defer allocator.free(found);
    return std.mem.eql(u8, found, data);
}

/// Held while a build writes the files it names after the program
/// (`<stem>.ll`, a `doxa run` binary and its side files), which another
/// program of the same name would also write. The system drops it if the
/// process dies.
pub const Lock = struct {
    file: ?std.Io.File,

    /// Wait for and take the lock on `name` in `<cache_dir>/locks`.
    pub fn acquire(io: std.Io, allocator: std.mem.Allocator, cache_dir: []const u8, name: []const u8) !Lock {
        const dir = try std.fs.path.join(allocator, &.{ cache_dir, "locks" });
        defer allocator.free(dir);
        try std.Io.Dir.cwd().createDirPath(io, dir);
        const path = try std.fs.path.join(allocator, &.{ dir, name });
        defer allocator.free(path);
        const file = try std.Io.Dir.cwd().createFile(io, path, .{ .truncate = false });
        errdefer file.close(io);
        file.lock(io, .exclusive) catch |err| switch (err) {
            // Some network filesystems have no locks; build without one.
            error.FileLocksUnsupported => {},
            else => return err,
        };
        return .{ .file = file };
    }

    pub fn release(self: *Lock, io: std.Io) void {
        if (self.file) |file| file.close(io);
        self.file = null;
    }
};
