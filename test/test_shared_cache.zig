//! Builds that run at the same time may share a cache directory. Each must
//! build and run its own program: programs of one name in different folders
//! share `<cache>/<stem>.ll` and the `doxa run` binary, and every build shares
//! the runtime object. Drives the installed binary, so it runs with the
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
    result: anyerror!process.Capture = error.NotRun,

    fn run(self: *Build) void {
        self.result = self.doxa.run(testing.allocator, testing.io, .{ .args = &self.args, .cwd = self.cwd });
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

    // The cache starts empty, so every build also makes the runtime object
    // and the shim, which is the same for all of them.
    var builds: [COUNT]Build = undefined;
    inline for (&builds, 0..) |*build, i| {
        const folder = std.fmt.comptimePrint("p{d}", .{i});
        try tmp.dir.createDirPath(io, folder);
        try tmp.dir.writeFile(io, .{
            .sub_path = folder ++ "/main.doxa",
            .data = "zig Z { pub fn one() i64 { return 1; } }\n" ++
                std.fmt.comptimePrint("@print(\"program {d} {{Z.one()}}\\n\")\n", .{i}),
        });
        build.* = .{ .doxa = &doxa, .cwd = cwd, .args = .{ "run", folder ++ "/main.doxa", "--cache-dir=cache" } };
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
        try testing.expectEqualStrings(std.fmt.comptimePrint("program {d} 1\n", .{i}), capture.stdout);
    }
}
