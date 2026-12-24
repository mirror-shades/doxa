//! The program-independent root+runtime object: read the runtime source
//! closure once, hash it into a cache key, stage it beside the generated Zig
//! entry root, and compile it only on a cache miss.

const std = @import("std");
const Build = @import("context.zig").Build;
const install = @import("../install.zig");
const instrument = @import("../runtime/instrument.zig");
const scope_arena = @import("../runtime/scope_arena.zig");
const hashing = @import("../utils/hashing.zig");
const shared_file = @import("../utils/shared_file.zig");
const paths = @import("paths.zig");
const config = @import("config.zig");

const MAX_RUNTIME_SOURCE_BYTES = 4 * 1024 * 1024;

pub fn compile(build: *const Build) ![]u8 {
    build.profiler.begin("runtime");
    defer build.profiler.end();

    const io = build.io;
    const allocator = build.allocator;
    const runtime_src_dir = try install.runtimeSourceDir(io, allocator);
    defer allocator.free(runtime_src_dir);
    const runtime_sources = try readRuntimeSources(io, allocator, runtime_src_dir);
    defer freeRuntimeSources(allocator, runtime_sources);
    const root_source = try buildRootSource(allocator, build.config.instrument, build.config.large_array_kib);
    defer allocator.free(root_source);

    const key = runtimeObjectKey(
        runtime_sources,
        root_source,
        build.toolchain,
        build.target_arg,
        build.target.cpuKey(build.native_cpu_key.bytes()),
        build.config.opt.zigFlag(),
    );
    var lock = try build.shared_artifacts.lockMissingObject(key, build.obj_ext) orelse
        return build.shared_artifacts.pathAlloc(key, build.obj_ext);
    defer lock.release(io);

    build.profiler.begin("runtime-stage");
    const root_path = try stageSources(io, allocator, runtime_sources, root_source, build.shared_dir);
    defer allocator.free(root_path);
    build.profiler.end();

    build.profiler.begin("runtime-build");
    defer build.profiler.end();
    const staged = try build.shared_artifacts.stagingPathAlloc(key, build.obj_ext);
    defer allocator.free(staged);
    var args = std.array_list.Managed([]const u8).init(allocator);
    defer args.deinit();
    const emit_flag = try std.fmt.allocPrint(allocator, "-femit-bin={s}", .{staged});
    defer allocator.free(emit_flag);
    try args.appendSlice(&[_][]const u8{ build.zig_exe_path, "build-obj", root_path, emit_flag });
    try build.target.appendTargetArg(&args);
    try build.target.appendCpuArg(&args);
    try args.append(build.config.opt.zigFlag());
    try args.append(config.zig_object_backend_flag);
    try args.append("-lc");
    var child = try std.process.spawn(io, .{
        .argv = args.items,
        .cwd = .{ .path = build.shared_dir },
        .environ_map = build.zig_environ,
        .stdout = .inherit,
        .stderr = .inherit,
    });
    const term = try child.wait(io);
    switch (term) {
        .exited => |code| if (code != 0) {
            build.reporter.reportBuildStepFailure("compiling the runtime object", code);
            return error.Unexpected;
        },
        else => {
            build.reporter.reportBuildStepFailure("compiling the runtime object", null);
            return error.Unexpected;
        },
    }
    return build.shared_artifacts.publishObject(key, build.obj_ext) catch |err| switch (err) {
        error.InvalidObjectArtifact => {
            build.reporter.reportBuildArtifactInvalid("compiling the runtime object");
            return error.Unexpected;
        },
        else => return err,
    };
}

// A single runtime `.zig` source held in memory. The closure is read once so
// it can be hashed (for the object cache key) and staged without a second pass.
const RuntimeSource = struct {
    name: []const u8,
    content: []const u8,
};

fn lessRuntimeSource(_: void, a: RuntimeSource, b: RuntimeSource) bool {
    return std.mem.lessThan(u8, a.name, b.name);
}

// Read the runtime `.zig` sources into memory, sorted by name so the cache key
// is independent of directory iteration order.
fn readRuntimeSources(io: std.Io, allocator: std.mem.Allocator, src_dir: []const u8) ![]RuntimeSource {
    var src = try paths.openDirMaybeAbs(io, src_dir, .{ .iterate = true });
    defer src.close(io);

    var list = std.array_list.Managed(RuntimeSource).init(allocator);
    errdefer {
        for (list.items) |s| {
            allocator.free(s.name);
            allocator.free(s.content);
        }
        list.deinit();
    }

    var it = src.iterate();
    while (try it.next(io)) |entry| {
        if (entry.kind != .file) continue;
        if (!std.mem.endsWith(u8, entry.name, ".zig")) continue;
        const content = try src.readFileAlloc(io, entry.name, allocator, .limited(MAX_RUNTIME_SOURCE_BYTES));
        errdefer allocator.free(content);
        const name = try allocator.dupe(u8, entry.name);
        try list.append(.{ .name = name, .content = content });
    }

    std.mem.sort(RuntimeSource, list.items, {}, lessRuntimeSource);
    return list.toOwnedSlice();
}

fn freeRuntimeSources(allocator: std.mem.Allocator, sources: []RuntimeSource) void {
    for (sources) |s| {
        allocator.free(s.name);
        allocator.free(s.content);
    }
    allocator.free(sources);
}

// Write the root and the runtime sources into `<shared_dir>/runtime/<hash>/`,
// named by their content: builds with other sources or another root (an
// instrumented one) may share the cache and compile at the same time. The
// sources go in `runtime/` there, so the root can `@import` them (Zig forbids
// imports outside the root file's directory). Returns the root's owned path.
fn stageSources(io: std.Io, allocator: std.mem.Allocator, sources: []const RuntimeSource, root_source: []const u8, shared_dir: []const u8) ![]u8 {
    var kb = hashing.KeyBuilder.init("doxa-runtime-sources-v1");
    kb.addBytes(root_source);
    for (sources) |s| kb.addSource(.{ .name = s.name, .content = s.content });
    const hash = hashing.shortHexOf(kb.finish());

    const root_dir = try std.fs.path.join(allocator, &.{ shared_dir, "runtime", &hash });
    defer allocator.free(root_dir);
    const source_dir = try std.fs.path.join(allocator, &.{ root_dir, "runtime" });
    defer allocator.free(source_dir);
    try std.Io.Dir.cwd().createDirPath(io, source_dir);
    for (sources) |s| {
        const path = try std.fs.path.join(allocator, &.{ source_dir, s.name });
        defer allocator.free(path);
        try shared_file.ensure(io, allocator, path, s.content);
    }
    const root_path = try std.fs.path.join(allocator, &.{ root_dir, "__doxa_main.zig" });
    errdefer allocator.free(root_path);
    try shared_file.ensure(io, allocator, root_path, root_source);
    return root_path;
}

// The generated Zig root that owns the platform entry point and hands off to
// the Doxa program. Its content is constant for a given compiler build; hashing
// it into the object key keeps entry-glue changes from reusing stale objects.
// An instrumented build declares its members here, which makes each set its
// own runtime object; an uninstrumented root is unchanged. So does a build with
// its own `--large-array-kib=`.
//
// Two of a program's endings are the root's: the entry's return, and a Zig
// panic in the runtime. Each runs the exit hooks before anything else
// (`exit_hooks.zig`), and the counters are written last.
fn buildRootSource(allocator: std.mem.Allocator, members: instrument.Members, large_array_kib: u32) ![]u8 {
    var content = std.array_list.Managed(u8).init(allocator);
    errdefer content.deinit();
    try content.appendSlice("const std = @import(\"std\");\n");
    try content.appendSlice("const doxa_rt = @import(\"runtime/doxa_rt.zig\");\n");
    // As each inline-Zig wrapper's: an unmapped OS status reaches the runtime
    // as `error.Unexpected`, without a Zig stack trace on stderr. The runtime
    // owns the traps where it reports them (`fault.installHandlers`); on any
    // other target Zig's handler stays on, in every mode, so a trap still
    // prints a line rather than the process vanishing.
    try content.appendSlice("\npub const std_options: std.Options = .{ .unexpected_error_tracing = false, .enable_segfault_handler = std.debug.have_segfault_handling_support and !doxa_rt.owns_traps };\n");
    try content.appendSlice("\npub const panic = std.debug.FullPanic(doxa_rt.exit_hooks.panic);\n");

    try content.appendSlice("\nextern fn doxa_program_main() callconv(.c) void;\n");
    if (members.any()) {
        try content.print("\npub const doxa_instrument: doxa_rt.instrument.Members = .{{ .calls = {}, .lines = {}, .memtrace = {}, .memcheck = {} }};\n", .{ members.calls, members.lines, members.memtrace, members.memcheck });
    }
    if (large_array_kib != scope_arena.default_large_array_kib) {
        try content.print("\npub const doxa_large_array_kib = {d};\n", .{large_array_kib});
    }
    try content.appendSlice("\npub fn main(init: std.process.Init) void {\n");
    try content.appendSlice("    doxa_rt.installFaultHandlers();\n");
    if (members.any()) try content.appendSlice("    defer doxa_rt.instrument.flush();\n");
    try content.appendSlice("    defer _ = doxa_rt.exit_hooks.run();\n");
    try content.appendSlice("    const args = init.minimal.args.toSlice(init.arena.allocator()) catch {\n");
    try content.appendSlice("        doxa_program_main();\n");
    try content.appendSlice("        return;\n");
    try content.appendSlice("    };\n");
    try content.appendSlice("    const argv = init.arena.allocator().alloc([*:0]u8, args.len) catch {\n");
    try content.appendSlice("        doxa_program_main();\n");
    try content.appendSlice("        return;\n");
    try content.appendSlice("    };\n");
    try content.appendSlice("    for (args, argv) |arg, *slot| slot.* = @constCast(arg.ptr);\n");
    try content.appendSlice("    doxa_rt.doxa_set_args(@as(i32, @intCast(args.len)), argv.ptr);\n");
    try content.appendSlice("    doxa_rt.doxa_set_environ(init.environ_map);\n");
    try content.appendSlice("    doxa_program_main();\n");
    try content.appendSlice("}\n");

    return content.toOwnedSlice();
}

// Cache key for the compiled root+runtime object. Everything that can change
// the object participates: toolchain, target, optimization, the runtime source
// closure, and the generated root source. The program's `--include` dirs do
// not: the runtime imports no C, and keying on them would split the shared
// object by project.
pub fn runtimeObjectKey(
    sources: []const RuntimeSource,
    root_source: []const u8,
    toolchain: []const u8,
    target_arg: []const u8,
    cpu_key: []const u8,
    opt_flag: []const u8,
) hashing.Digest {
    var kb = hashing.KeyBuilder.init("doxa-runtime-object-v4");
    kb.addBytes(toolchain);
    kb.addBytes(target_arg);
    kb.addBytes(cpu_key);
    kb.addBytes(opt_flag);
    kb.addBytes(config.zig_object_backend_flag);
    kb.addBytes(root_source);
    for (sources) |s| kb.addSource(.{ .name = s.name, .content = s.content });
    return kb.finish();
}
