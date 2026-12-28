//! One small record per output path, stored in the project cache. The binary
//! and its debug file stay where the caller requested them. Only record a
//! successful link after debug processing, while the output lock is held.

const std = @import("std");
const Build = @import("context.zig").Build;
const hashing = @import("../utils/hashing.zig");
const shared_file = @import("../utils/shared_file.zig");

pub const Entry = struct {
    path: []const u8,
    inputs: hashing.Digest,
    debug_path: ?[]const u8,

    pub fn init(build: *const Build, arena: std.mem.Allocator, argv: []const []const u8, objects: []const []const u8) !?Entry {
        // The contents of external libraries, SDKs and custom libc configs
        // can change without changing the arguments that select them.
        const config = build.config;
        if (config.link_libs.items.len != 0 or build.lib_dirs.len != 0 or config.frameworks.items.len != 0) return null;
        for ([_][]const u8{ "ZIG_LIBC", "ZIG_LIB_DIR", "SDKROOT" }) |name| {
            if (build.zig_environ.get(name) != null) return null;
        }
        if (std.mem.eql(u8, build.toolchain, "unknown")) return null;
        // A compiled Apple binary may need dsymutil, whose presence and
        // multi-file output we do not track.
        if (build.target.isDarwin() and config.debug_info and config.mode == .compile) return null;

        // The ordered command includes each object's content-addressed name,
        // the destination, target and link options. Also notice replacements
        // under an existing key (Mach-O debug maps record object mtimes).
        var key = hashing.KeyBuilder.init("doxa-link-v1");
        key.addBytes(build.toolchain);
        key.addBytes(build.target.cpuKey(build.native_cpu_key.bytes()));
        for (argv) |arg| key.addBytes(arg);
        for (objects) |path| {
            const stat = try std.Io.Dir.cwd().statFile(build.io, path, .{});
            key.addBytes(std.mem.asBytes(&stat.inode));
            key.addBytes(std.mem.asBytes(&stat.size));
            // Io.Timestamp uses i96, which can have padding in memory.
            key.addBytes(std.mem.asBytes(&@as(i128, stat.mtime.nanoseconds)));
            key.addBytes(std.mem.asBytes(&@as(i128, stat.ctime.nanoseconds)));
        }

        const name = hashing.hexOf(hashing.hashBytes(build.exe));
        return .{
            .path = try std.fmt.allocPrint(arena, "{s}/{s}.link", .{ build.artifacts.dir_path, name }),
            .inputs = key.finish(),
            .debug_path = if (!config.debug_info or build.target.isDarwin())
                null
            else if (build.target.isWindows())
                try std.mem.concat(arena, u8, &.{ build.exe_stem, ".pdb" })
            else
                try std.mem.concat(arena, u8, &.{ build.exe, ".debug" }),
        };
    }

    const Record = [2]hashing.Digest;

    pub fn matches(self: Entry, build: *const Build) bool {
        var buf: [@sizeOf(Record) + 1]u8 = undefined;
        const bytes = std.Io.Dir.cwd().readFile(build.io, self.path, &buf) catch return false;
        if (bytes.len != @sizeOf(Record)) return false;
        const record = std.mem.bytesToValue(Record, bytes);
        if (!hashing.equal(record[0], self.inputs)) return false;
        return hashing.equal(record[1], self.outputs(build) catch return false);
    }

    pub fn save(self: Entry, build: *const Build) !void {
        const record: Record = .{ self.inputs, try self.outputs(build) };
        try shared_file.ensure(build.io, build.allocator, self.path, std.mem.asBytes(&record));
    }

    fn outputs(self: Entry, build: *const Build) !hashing.Digest {
        var key = hashing.KeyBuilder.init("doxa-link-outputs-v1");
        try addOutput(&key, build.io, build.exe);
        if (self.debug_path) |path| try addOutput(&key, build.io, path);
        return key.finish();
    }
};

// Unlike objects, the outputs are ordinary mutable files. Check their bytes
// even when size and timestamps match. Stream a fast checksum so validation
// costs less than relinking and splitting a large debug binary.
//
// Not Wyhash: it multiplies the input by its state, so a word equal to one of
// its constants, 48 bytes or a multiple into the file, makes it forget what
// came before. Zig's runtime carries those constants into every binary. Each
// step of XxHash64 can be undone, so none forgets.
fn addOutput(key: *hashing.KeyBuilder, io: std.Io, path: []const u8) !void {
    const cwd = std.Io.Dir.cwd();
    const stat = try cwd.statFile(io, path, .{ .follow_symlinks = false });
    if (stat.kind != .file or stat.size == 0) return error.InvalidOutput;
    const file = try cwd.openFile(io, path, .{});
    defer file.close(io);
    var checksum = std.hash.XxHash64.init(0);
    var buf: [64 * 1024]u8 = undefined;
    var offset: u64 = 0;
    while (offset < stat.size) {
        const len = try file.readPositionalAll(io, &buf, offset);
        if (len == 0) return error.InvalidOutput;
        checksum.update(buf[0..len]);
        offset += len;
    }
    key.addBytes(std.mem.asBytes(&stat.permissions));
    key.addBytes(std.mem.asBytes(&stat.size));
    key.addBytes(std.mem.asBytes(&checksum.final()));
}
