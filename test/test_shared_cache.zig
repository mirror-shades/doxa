//! Builds that run at the same time may share a cache directory. Each must
//! build and run its own program: programs of one name in different folders
//! share `<cache>/<stem>.ll` and the `doxa run` binary, and every build shares
//! the runtime object and the standard library's shims, which live in the
//! machine-wide cache and serve every project. Drives the installed binary, so it runs with the
//! program suites (`suites.zig`).

const std = @import("std");
const testing = std.testing;

const harness = @import("harness.zig");
const process = @import("process.zig");

const COUNT = 4;

const Build = struct {
    doxa: *const harness.Doxa,
    cwd: []const u8,
    args: [3][]const u8,
    environ: *const std.process.Environ.Map,
    result: anyerror!process.Capture = error.NotRun,

    fn run(self: *Build) void {
        self.result = self.doxa.run(testing.allocator, testing.io, .{ .args = &self.args, .cwd = self.cwd, .environ_map = self.environ });
    }
};

/// The objects directly in `path`, and when the newest was written.
const Objects = struct {
    count: usize = 0,
    newest: i96 = 0,

    fn in(dir: std.Io.Dir, path: []const u8) !Objects {
        const io = testing.io;
        var opened = try dir.openDir(io, path, .{ .iterate = true });
        defer opened.close(io);
        var found: Objects = .{};
        var it = opened.iterate();
        while (try it.next(io)) |entry| {
            const ext = std.fs.path.extension(entry.name);
            if (!std.mem.eql(u8, ext, ".o") and !std.mem.eql(u8, ext, ".obj")) continue;
            found.count += 1;
            found.newest = @max(found.newest, (try opened.statFile(io, entry.name, .{})).mtime.nanoseconds);
        }
        return found;
    }
};

test "shared cache: programs of one name built at once each run their own code" {
    const allocator = testing.allocator;
    const io = testing.io;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    var cwd_buffer: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = cwd_buffer[0..try tmp.dir.realPath(io, &cwd_buffer)];
    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);

    var environ = try testing.environ.createMap(allocator);
    defer environ.deinit();
    const shared = try std.fs.path.join(allocator, &.{ cwd, "shared" });
    defer allocator.free(shared);
    try environ.put("DOXA_SHARED_CACHE_DIR", shared);

    // Both caches start empty, so every build also makes the runtime object
    // and the shims, which are the same for all of them.
    var builds: [COUNT]Build = undefined;
    inline for (&builds, 0..) |*build, i| {
        const folder = std.fmt.comptimePrint("p{d}", .{i});
        try tmp.dir.createDirPath(io, folder);
        try tmp.dir.writeFile(io, .{
            .sub_path = folder ++ "/main.doxa",
            .data = "import io from @std()\n" ++
                "zig Z { pub fn one() i64 { return 1; } }\n" ++
                std.fmt.comptimePrint("io.println(\"program {d} {{Z.one()}}\")\n", .{i}),
        });
        build.* = .{ .doxa = &doxa, .cwd = cwd, .args = .{ "run", folder ++ "/main.doxa", "--cache-dir=cache" }, .environ = &environ };
    }

    var threads: [COUNT]std.Thread = undefined;
    var started: usize = 0;
    {
        defer for (threads[0..started]) |thread| thread.join();
        for (&threads, &builds) |*thread, *build| {
            thread.* = try std.Thread.spawn(.{}, Build.run, .{build});
            started += 1;
        }
    }
    defer for (&builds) |*build| if (build.result) |capture| capture.deinit(allocator) else |_| {};

    inline for (&builds, 0..) |*build, i| {
        const capture = try build.result;
        if (!capture.succeeded()) {
            std.debug.print("program {d} failed ({any}):\n{s}\n", .{ i, capture.end, capture.stderr });
            return error.ProbeFailed;
        }
        // `println` ends the line with CRLF on Windows.
        try testing.expectEqualStrings(std.fmt.comptimePrint("program {d} 1", .{i}), std.mem.trimEnd(u8, capture.stdout, "\r\n"));
    }

    // What every program shares is in the machine's cache, once; what is the
    // program's own is in the project's.
    const runtime = try Objects.in(tmp.dir, "shared/artifacts");
    const std_shims = try Objects.in(tmp.dir, "shared/zig/cache");
    try testing.expectEqual(1, runtime.count);
    try testing.expectEqual(1, std_shims.count);
    try testing.expectEqual(COUNT, (try Objects.in(tmp.dir, "cache/artifacts")).count);
    try testing.expectEqual(1, (try Objects.in(tmp.dir, "cache/zig/cache")).count);

    // Another project, with a new cache and header directory of its own,
    // builds neither again.
    const other = try doxa.run(allocator, io, .{
        .args = &.{ "run", "p0/main.doxa", "--cache-dir=other", "--include=p1" },
        .cwd = cwd,
        .environ_map = &environ,
    });
    defer other.deinit(allocator);
    try testing.expectEqualStrings("program 0 1", std.mem.trimEnd(u8, other.stdout, "\r\n"));
    try testing.expectEqual(runtime, try Objects.in(tmp.dir, "shared/artifacts"));
    try testing.expectEqual(std_shims, try Objects.in(tmp.dir, "shared/zig/cache"));
}
