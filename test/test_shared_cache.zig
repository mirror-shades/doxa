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
    args: [4][]const u8,
    environ: *const std.process.Environ.Map,
    result: anyerror!process.Capture = error.NotRun,

    fn run(self: *Build) void {
        self.result = self.doxa.run(testing.allocator, testing.io, .{ .args = &self.args, .cwd = self.cwd, .environ_map = self.environ });
    }
};

/// Count actual tool invocations. Counting files alone misses duplicate
/// builds that race to publish the same object.
const Compiles = struct {
    runtime: usize = 0,
    shims: usize = 0,
    cc: usize = 0,
    links: usize = 0,
    splits: usize = 0,

    fn addProfile(self: *Compiles, dir: std.Io.Dir, path: []const u8) !void {
        const allocator = testing.allocator;
        const bytes = try dir.readFileAlloc(testing.io, path, allocator, .unlimited);
        defer allocator.free(bytes);
        const parsed = try std.json.parseFromSlice(std.json.Value, allocator, bytes, .{});
        defer parsed.deinit();
        for (parsed.value.object.get("spans").?.array.items) |span| self.visit(span);
    }

    fn visit(self: *Compiles, span: std.json.Value) void {
        const name = span.object.get("name").?.string;
        const count: usize = @intCast(span.object.get("count").?.integer);
        if (std.mem.eql(u8, name, "runtime-build")) self.runtime += count;
        if (std.mem.eql(u8, name, "build-obj")) self.shims += count;
        if (std.mem.eql(u8, name, "cc-compile")) self.cc += count;
        if (std.mem.eql(u8, name, "link")) self.links += count;
        if (std.mem.eql(u8, name, "split-debug")) self.splits += count;
        if (span.object.get("children")) |children| {
            for (children.array.items) |child| self.visit(child);
        }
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

    // Keep COUNT builds competing for the same output, plus one using an
    // independent project cache. Its output lock cannot serialize their
    // attempts to compile the same missing runtime and std batch. The
    // peer imports the same modules in the opposite order.
    const io_import = "import io from @std()\n";
    const process_import = "import process from @std()\n";
    var builds: [COUNT + 1]Build = undefined;
    inline for (&builds, 0..) |*build, i| {
        const folder = std.fmt.comptimePrint("p{d}", .{i});
        try tmp.dir.createDirPath(io, folder);
        try tmp.dir.writeFile(io, .{
            .sub_path = folder ++ "/main.doxa",
            .data = (if (i == COUNT) process_import ++ io_import else io_import ++ process_import) ++
                "zig Z { pub fn one() i64 { return 1; } }\n" ++
                std.fmt.comptimePrint("io.println(\"program {d} {{Z.one()}} {{process.argc()}}\")\n", .{i}),
        });
        build.* = .{
            .doxa = &doxa,
            .cwd = cwd,
            .args = .{
                "run",
                folder ++ "/main.doxa",
                if (i == COUNT) "--cache-dir=peer" else "--cache-dir=cache",
                "--profile-out=" ++ folder ++ "/profile.json",
            },
            .environ = &environ,
        };
    }

    var threads: [builds.len]std.Thread = undefined;
    var started: usize = 0;
    {
        defer for (threads[0..started]) |thread| thread.join();
        for (&threads, &builds) |*thread, *build| {
            thread.* = try std.Thread.spawn(.{}, Build.run, .{build});
            started += 1;
        }
    }
    defer for (&builds) |*build| if (build.result) |capture| capture.deinit(allocator) else |_| {};

    var compiles: Compiles = .{};
    inline for (&builds, 0..) |*build, i| {
        const capture = try build.result;
        if (!capture.succeeded()) {
            std.debug.print("program {d} failed ({any}):\n{s}\n", .{ i, capture.end, capture.stderr });
            return error.ProbeFailed;
        }
        // `println` ends the line with CRLF on Windows.
        try testing.expectEqualStrings(std.fmt.comptimePrint("program {d} 1 1", .{i}), std.mem.trimEnd(u8, capture.stdout, "\r\n"));
        try compiles.addProfile(tmp.dir, std.fmt.comptimePrint("p{d}/profile.json", .{i}));
    }
    try testing.expectEqual(1, compiles.runtime);
    try testing.expectEqual(3, compiles.shims); // IO + Process once, Z once in each project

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
    try testing.expectEqualStrings("program 0 1 1", std.mem.trimEnd(u8, other.stdout, "\r\n"));
    try testing.expectEqual(runtime, try Objects.in(tmp.dir, "shared/artifacts"));
    try testing.expectEqual(std_shims, try Objects.in(tmp.dir, "shared/zig/cache"));

    // Extending the set compiles only the new module. It must then be
    // available on its own. A strict subset of the original batch needs
    // its own object once, without pulling in unrelated exports.
    const time_import = "import time from @std()\n";
    const extended = time_import ++ process_import ++ io_import ++ "time.sleep(0)\nio.print(\"{process.argc()}\")\n";
    const only_io = io_import ++ "io.print(\"1\")\n";
    const Case = struct { source: []const u8, shims: usize };
    for ([_]Case{
        .{ .source = extended, .shims = 1 },
        .{ .source = time_import ++ "time.sleep(0)\n@print(\"1\")\n", .shims = 0 },
        .{ .source = only_io, .shims = 1 },
        .{ .source = only_io, .shims = 0 },
        .{ .source = extended, .shims = 0 },
    }, 0..) |case, i| {
        try tmp.dir.writeFile(io, .{ .sub_path = "probe.doxa", .data = case.source });
        const cache = try std.fmt.allocPrint(allocator, "--cache-dir=probe-{d}", .{i});
        defer allocator.free(cache);
        const capture = try doxa.run(allocator, io, .{
            .args = &.{ "run", "probe.doxa", cache, "--profile-out=profile.json" },
            .cwd = cwd,
            .environ_map = &environ,
        });
        defer capture.deinit(allocator);
        errdefer std.debug.print("probe {d} failed ({any}):\n{s}\n", .{ i, capture.end, capture.stderr });
        try testing.expect(capture.succeeded());
        try testing.expectEqualStrings("1", capture.stdout);
        var probe: Compiles = .{};
        try probe.addProfile(tmp.dir, "profile.json");
        try testing.expectEqual(case.shims, probe.shims);
        try testing.expectEqual(0, probe.runtime);
    }
    try testing.expectEqual(3, (try Objects.in(tmp.dir, "shared/zig/cache")).count);
}

test "link cache: reuse intact outputs, relink on edits, damaged outputs and external libraries" {
    // Exercise both halves of an ELF link, including its separate debug file.
    if (@import("builtin").os.tag != .linux) return error.SkipZigTest;
    const allocator = testing.allocator;
    const io = testing.io;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    var cwd_buffer: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = cwd_buffer[0..try tmp.dir.realPath(io, &cwd_buffer)];
    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);

    const args = &[_][]const u8{ "run", "app.doxa", "--cache-dir=.doxa-cache", "--profile-out=profile.json" };
    const exe = ".doxa-cache/app";
    const debug = exe ++ ".debug";
    try tmp.dir.writeFile(io, .{ .sub_path = "app.doxa", .data = "@print(\"one\")\n" });
    const first = try profiledRun(&doxa, tmp.dir, cwd, args, "one");
    try testing.expectEqual(1, first.links);
    try testing.expectEqual(1, first.splits);
    try testing.expectEqual(Compiles{}, try profiledRun(&doxa, tmp.dir, cwd, args, "one"));
    const include = args.* ++ [_][]const u8{"--include=."};
    try testing.expectEqual(Compiles{}, try profiledRun(&doxa, tmp.dir, cwd, &include, "one"));

    // One of Wyhash's constants, six words of it so that one stands at a
    // multiple of 48 bytes: there it hides a change to the file's first 16
    // bytes from that hash. Every binary has some; whether one stood there
    // was left to the machine's CPU.
    try tmp.dir.writeFile(io, .{ .sub_path = "app.doxa", .data =
        \\zig Words {
        \\    pub fn at(i: i64) i64 {
        \\        const words = [_]u64{0xe7037ed1a0b428db} ** 6 ++ [_]u64{1};
        \\        return @bitCast(words[@intCast(i)]);
        \\    }
        \\}
        \\@print(if Words.at(@length("word")) != 0 then "two" else "none")
        \\
    });
    const edited = try profiledRun(&doxa, tmp.dir, cwd, args, "two");
    try testing.expectEqual(Compiles{ .cc = 1, .shims = 1, .links = 1, .splits = 1 }, edited);

    // Overwrite bytes in place without changing the size.
    {
        const file = try tmp.dir.openFile(io, exe, .{ .mode = .write_only });
        defer file.close(io);
        try file.writePositionalAll(io, "oops", 0);
    }
    const relink = Compiles{ .links = 1, .splits = 1 };
    try testing.expectEqual(relink, try profiledRun(&doxa, tmp.dir, cwd, args, "two"));
    try tmp.dir.deleteFile(io, debug);
    try testing.expectEqual(relink, try profiledRun(&doxa, tmp.dir, cwd, args, "two"));
    try tmp.dir.deleteFile(io, exe);
    try testing.expectEqual(relink, try profiledRun(&doxa, tmp.dir, cwd, args, "two"));

    const external = args.* ++ [_][]const u8{"--libdir=."};
    for (0..2) |_| try testing.expectEqual(relink, try profiledRun(&doxa, tmp.dir, cwd, &external, "two"));

    const strip = args.* ++ [_][]const u8{"--strip"};
    const stripped = try profiledRun(&doxa, tmp.dir, cwd, &strip, "two");
    try testing.expectEqual(1, stripped.links);
    try testing.expectEqual(0, stripped.splits);
    try tmp.dir.writeFile(io, .{ .sub_path = debug, .data = "stale" });
    try testing.expectEqual(Compiles{}, try profiledRun(&doxa, tmp.dir, cwd, &strip, "two"));
    try testing.expectError(error.FileNotFound, tmp.dir.statFile(io, debug, .{}));
}

fn profiledRun(doxa: *const harness.Doxa, dir: std.Io.Dir, cwd: []const u8, args: []const []const u8, expected: []const u8) !Compiles {
    const capture = try doxa.run(testing.allocator, testing.io, .{ .args = args, .cwd = cwd });
    defer capture.deinit(testing.allocator);
    errdefer {
        // What the binary starts with, and whether it was linked again, say
        // whether a damaged file was kept or a new one came out wrong.
        var head: [16]u8 = undefined;
        const start = dir.readFile(testing.io, ".doxa-cache/app", &head) catch "";
        var made: Compiles = .{};
        made.addProfile(dir, "profile.json") catch {};
        std.debug.print("doxa run ({any}):\n{s}\nbinary starts {x}, profile {any}\n", .{ capture.end, capture.stderr, start, made });
    }
    try testing.expect(capture.succeeded());
    try testing.expectEqualStrings(expected, capture.stdout);
    var counts: Compiles = .{};
    try counts.addProfile(dir, "profile.json");
    return counts;
}
