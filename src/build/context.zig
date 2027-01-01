//! The native build context: every path, directory, toolchain identity and
//! cache handle one build needs, resolved once and shared by its phases.

const std = @import("std");
const constants = @import("../common/constants.zig");
const ArtifactCache = @import("../utils/artifact_cache.zig").ArtifactCache;
const shared_file = @import("../utils/shared_file.zig");
const MemoryManager = @import("../utils/memory.zig").MemoryManager;
const Profiler = @import("../utils/profiler.zig").Profiler;
const reporting = @import("../utils/reporting.zig");
const Reporter = reporting.Reporter;
const config_mod = @import("config.zig");
const Config = config_mod.Config;
const TargetTriple = @import("target.zig").TargetTriple;
const toolchain = @import("toolchain.zig");
const NativeCpuKey = toolchain.NativeCpuKey;
const paths = @import("paths.zig");
const shared_cache = @import("shared_cache.zig");

pub const Build = struct {
    io: std.Io,
    allocator: std.mem.Allocator,
    memory_manager: *MemoryManager,
    config: *const Config,
    reporter: *Reporter,
    profiler: *Profiler,
    target: TargetTriple,

    /// Owns every resolved path below; freed last.
    paths_arena: std.heap.ArenaAllocator,
    invocation_dir: []const u8,
    cache_dir: []const u8,
    /// Holds what every program shares (`shared_cache.zig`); `cache_dir` when
    /// there is no such place.
    shared_dir: []const u8,
    /// What every Zig this build runs is given (`shared_cache.zigEnvironment`).
    zig_environ: *const std.process.Environ.Map,
    exe: []const u8,
    /// The basename of `exe` without `.exe`, for cache artifacts (`<stem>.ll`).
    stem: []const u8,
    /// The absolute path of `exe` without `.exe`, for side files that live
    /// beside the binary (`<exe_stem>.profmap`).
    exe_stem: []const u8,
    ir_path: []const u8,
    include_dirs: []const []const u8,
    lib_dirs: []const []const u8,

    zig_exe_path: []u8,
    toolchain: []u8,
    target_arg: []u8,
    native_cpu_key: NativeCpuKey,
    artifacts: ArtifactCache,
    /// The runtime objects, in `shared_dir`.
    shared_artifacts: ArtifactCache,
    /// Held from the first file named after `stem` until the binary is built
    /// and, for `doxa run`, started.
    outputs: shared_file.Lock,
    obj_ext: []const u8,
    /// Set once the project, not only std, is found to have Zig of its own.
    has_project_zig: bool = false,

    pub fn init(
        io: std.Io,
        allocator: std.mem.Allocator,
        memory_manager: *MemoryManager,
        config: *const Config,
        reporter: *Reporter,
        profiler: *Profiler,
        environ_map: *const std.process.Environ.Map,
        exe_path: []const u8,
        target: TargetTriple,
    ) !Build {
        profiler.begin("resolve-zig");
        const zig_exe_path = try toolchain.resolveBundledZigExecutable(io, allocator);
        profiler.end();
        errdefer allocator.free(zig_exe_path);

        profiler.begin("dirs");
        const cwd = std.Io.Dir.cwd();
        const cache_dir = config.cache_dir.?;
        try createDir(io, "build cache", cache_dir);
        if (std.fs.path.dirname(exe_path)) |dir| try createDir(io, "output", dir);
        profiler.end();

        var build: Build = .{
            .io = io,
            .allocator = allocator,
            .memory_manager = memory_manager,
            .config = config,
            .reporter = reporter,
            .profiler = profiler,
            .target = target,
            .paths_arena = std.heap.ArenaAllocator.init(allocator),
            .invocation_dir = undefined,
            .cache_dir = undefined,
            .shared_dir = undefined,
            .zig_environ = undefined,
            .exe = undefined,
            .stem = undefined,
            .exe_stem = undefined,
            .ir_path = undefined,
            .include_dirs = undefined,
            .lib_dirs = undefined,
            .zig_exe_path = zig_exe_path,
            .toolchain = undefined,
            .target_arg = undefined,
            .native_cpu_key = undefined,
            .artifacts = undefined,
            .shared_artifacts = undefined,
            .outputs = undefined,
            .obj_ext = undefined,
        };
        errdefer build.paths_arena.deinit();

        const arena = build.paths_arena.allocator();
        build.invocation_dir = try cwd.realPathFileAlloc(io, ".", arena);
        build.cache_dir = try std.fs.path.resolve(arena, &.{ build.invocation_dir, cache_dir });
        build.shared_dir = try shared_cache.resolve(io, arena, environ_map, build.invocation_dir, build.cache_dir);
        build.zig_environ = try shared_cache.zigEnvironment(io, arena, environ_map, build.shared_dir);
        build.exe = try std.fs.path.resolve(arena, &.{ build.invocation_dir, exe_path });
        build.include_dirs = try paths.resolveAll(arena, build.invocation_dir, config.include_dirs.items);
        build.lib_dirs = try paths.resolveAll(arena, build.invocation_dir, config.lib_dirs.items);

        build.exe_stem = if (target.isWindows() and std.mem.endsWith(u8, build.exe, ".exe"))
            build.exe[0 .. build.exe.len - 4]
        else
            build.exe;
        build.stem = std.fs.path.basename(build.exe_stem);
        build.ir_path = try std.fmt.allocPrint(arena, "{s}/{s}.ll", .{ build.cache_dir, build.stem });

        // Every artifact key includes the producing toolchain, so a swapped-in
        // Zig cannot resurrect objects built by a different compiler.
        profiler.begin("toolchain");
        build.toolchain = try toolchain.toolchainIdentity(io, allocator, zig_exe_path);
        profiler.end();
        errdefer allocator.free(build.toolchain);

        // Resolved once and shared by every key: a native build compiles for
        // the host CPU, so an object may only be reused on a host that would
        // produce the same one.
        build.native_cpu_key = toolchain.resolveNativeCpuKey(io);
        build.target_arg = try target.targetArgAlloc(allocator);
        errdefer allocator.free(build.target_arg);
        build.obj_ext = if (target.isWindows()) "obj" else "o";

        const artifacts_dir = try std.fs.path.join(allocator, &.{ build.cache_dir, "artifacts" });
        defer allocator.free(artifacts_dir);
        build.artifacts = try ArtifactCache.init(io, allocator, artifacts_dir);
        errdefer build.artifacts.deinit();
        const shared_artifacts_dir = try std.fs.path.join(allocator, &.{ build.shared_dir, "artifacts" });
        defer allocator.free(shared_artifacts_dir);
        build.shared_artifacts = try ArtifactCache.init(io, allocator, shared_artifacts_dir);
        errdefer build.shared_artifacts.deinit();
        build.outputs = try shared_file.Lock.acquire(io, allocator, build.cache_dir, build.stem);

        return build;
    }

    pub fn deinit(self: *Build) void {
        self.outputs.release(self.io);
        self.shared_artifacts.deinit();
        self.artifacts.deinit();
        self.allocator.free(self.target_arg);
        self.allocator.free(self.toolchain);
        self.allocator.free(self.zig_exe_path);
        self.paths_arena.deinit();
    }
};

/// Create a directory the command line named, or say why it cannot be.
fn createDir(io: std.Io, what: []const u8, path: []const u8) !void {
    std.Io.Dir.cwd().createDirPath(io, path) catch |err| {
        const reason = switch (err) {
            error.AccessDenied, error.PermissionDenied => "permission denied",
            error.ReadOnlyFileSystem => "the file system is read-only",
            error.NotDir => "part of the path is not a directory",
            error.NoSpaceLeft => "no space left on the device",
            else => |e| return e,
        };
        std.debug.print("Error: cannot create the {s} directory '{s}': {s}\n", .{ what, path, reason });
        std.process.exit(constants.EXIT_CODE_USAGE);
    };
}
