const std = @import("std");

const manifest = @import("build.zig.zon");
const guides = @import("src/cli/guides.zig");

const Platform = struct {
    name: []const u8,
    query: std.Target.Query,

    fn zigArchive(self: Platform, b: *std.Build) std.Build.LazyPath {
        const os = self.query.os_tag.?;
        return b.path(b.fmt("external/zig-{s}-{s}-{s}.{s}", .{
            @tagName(self.query.cpu_arch.?),
            @tagName(os),
            manifest.minimum_zig_version,
            if (os == .windows) "zip" else "tar.xz",
        }));
    }
};

const platforms = [_]Platform{
    .{ .name = "macos-x64", .query = .{ .cpu_arch = .x86_64, .os_tag = .macos } },
    .{ .name = "macos-arm64", .query = .{ .cpu_arch = .aarch64, .os_tag = .macos } },
    .{ .name = "linux-x64", .query = .{ .cpu_arch = .x86_64, .os_tag = .linux, .abi = .gnu } },
    .{ .name = "linux-arm64", .query = .{ .cpu_arch = .aarch64, .os_tag = .linux, .abi = .gnu } },
    .{ .name = "windows-x64", .query = .{ .cpu_arch = .x86_64, .os_tag = .windows, .abi = .gnu } },
};

/// Both local installs and release trees must match src/install.zig.
fn installDoxa(
    b: *std.Build,
    step: *std.Build.Step,
    exe: *std.Build.Step.Compile,
    archive_tool: *std.Build.Step.Compile,
    subdir: []const u8,
) void {
    const prefix: std.Build.InstallDir = if (subdir.len == 0) .prefix else .{ .custom = subdir };
    const bin: std.Build.InstallDir = if (subdir.len == 0) .bin else .{ .custom = b.pathJoin(&.{ subdir, "bin" }) };
    const binary = b.addInstallArtifact(exe, .{ .dest_dir = .{ .override = bin } });
    step.dependOn(&binary.step);
    const lib = b.addInstallDirectory(.{
        .source_dir = b.path("std"),
        .install_dir = prefix,
        .install_subdir = "lib/std",
    });
    const prune = Prune.create(b, "std", b.getInstallPath(prefix, "lib/std"));
    prune.step.dependOn(&lib.step);
    step.dependOn(&prune.step);
    installGuides(b, step, prefix);
    const runtime = b.addInstallDirectory(.{
        .source_dir = b.path("src/runtime"),
        .install_dir = prefix,
        .install_subdir = "lib/runtime",
    });
    step.dependOn(&runtime.step);
    const license = b.addInstallFileWithDir(b.path("LICENSE"), prefix, "LICENSE");
    step.dependOn(&license.step);

    const target = exe.rootModuleTarget();
    for (platforms) |platform| {
        if (platform.query.os_tag != target.os.tag or platform.query.cpu_arch != target.cpu.arch) continue;
        const unpack = b.addRunArtifact(archive_tool);
        unpack.addArg("unpack-zig-dep");
        unpack.addFileArg(platform.zigArchive(b));
        unpack.addArg(b.getInstallPath(prefix, "lib"));
        step.dependOn(&unpack.step);
    }
}

/// Installs the pages `doxa docs` shows: `docs/index.md`, and those it lists.
fn installGuides(b: *std.Build, step: *std.Build.Step, prefix: std.Build.InstallDir) void {
    const index = b.build_root.handle.readFileAlloc(b.graph.io, "docs/index.md", b.allocator, .limited(1 << 20)) catch |err|
        std.debug.panic("cannot read docs/index.md: {s}", .{@errorName(err)});
    step.dependOn(&b.addInstallFileWithDir(b.path("docs/index.md"), prefix, "lib/docs/index.md").step);
    for (guides.parse(b.allocator, index) catch @panic("OOM")) |guide| {
        const page = b.addInstallFileWithDir(b.path(b.fmt("docs/{s}", .{guide.path})), prefix, b.fmt("lib/docs/{s}", .{guide.path}));
        step.dependOn(&page.step);
    }
}

/// Deletes what an earlier install left in `installed` and `source` no longer
/// has. Zig's install step only adds and overwrites, and a module left behind
/// could still be imported. What `source` still has is not touched, so a
/// compile running meanwhile never finds the library missing. Neither is a file
/// that cannot be imported: another build may be copying through it, since Zig
/// writes to a temporary file, named without an extension, and renames it.
const Prune = struct {
    step: std.Build.Step,
    source: []const u8,
    installed: []const u8,

    fn create(b: *std.Build, source: []const u8, installed: []const u8) *Prune {
        const prune = b.allocator.create(Prune) catch @panic("OOM");
        prune.* = .{
            .step = .init(.{ .id = .custom, .name = b.fmt("prune {s}", .{installed}), .owner = b, .makeFn = make }),
            .source = source,
            .installed = installed,
        };
        return prune;
    }

    fn make(step: *std.Build.Step, options: std.Build.Step.MakeOptions) !void {
        const prune: *Prune = @fieldParentPtr("step", step);
        const b = step.owner;
        const io = b.graph.io;
        var arena_state: std.heap.ArenaAllocator = .init(options.gpa);
        defer arena_state.deinit();
        const arena = arena_state.allocator();

        var source = try b.build_root.handle.openDir(io, prune.source, .{});
        defer source.close(io);
        var installed = std.Io.Dir.cwd().openDir(io, prune.installed, .{ .iterate = true }) catch |err| switch (err) {
            error.FileNotFound => return,
            else => return err,
        };
        defer installed.close(io);

        var stale: std.ArrayList([]const u8) = .empty;
        var walker = try installed.walk(arena);
        while (try walker.next(io)) |entry| {
            const extension = std.fs.path.extension(entry.basename);
            if (entry.kind != .directory and !std.mem.eql(u8, extension, ".doxa") and !std.mem.eql(u8, extension, ".zig")) continue;
            source.access(io, entry.path, .{}) catch |err| switch (err) {
                error.FileNotFound => try stale.append(arena, try arena.dupe(u8, entry.path)),
                else => return err,
            };
        }
        for (stale.items) |path| try installed.deleteTree(io, path);
    }
};

/// Runs a test executable directly in terminal mode rather than through Zig's
/// test-server protocol. Zig 0.16.0's build runner leaves the failed command
/// set on successful test steps and prints it whenever the test wrote to
/// stderr, producing misleading "failed command" output.
fn addTestRunStep(b: *std.Build, test_exe: *std.Build.Step.Compile) *std.Build.Step.Run {
    const run = std.Build.Step.Run.create(b, "run test");
    run.addFileArg(test_exe.getEmittedBin());
    run.stdio = .inherit;
    run.skip_foreign_checks = true;
    return run;
}

pub fn build(b: *std.Build) void {
    const output_dir = b.option([]const u8, "output-dir", "Install output directory (default: doxa)") orelse "doxa";
    b.resolveInstallPrefix(output_dir, .{});

    const version = b.option([]const u8, "version", "Doxa semantic version (without the v prefix)") orelse manifest.version;
    _ = std.SemanticVersion.parse(version) catch {
        std.log.err("invalid Doxa version: {s}", .{version});
        std.process.exit(1);
    };
    const options = b.addOptions();
    options.addOption([]const u8, "version", version);

    const host_target = b.graph.host;
    const host = host_target.result;
    // An explicit target triple stops Zig from probing the host's libc for a
    // native Linux build. That host detection can pick up a system `crt1.o`
    // carrying relocations (such as `.sframe` on GCC 16) the self-hosted
    // linker does not handle; an explicit triple uses Zig's own libc stubs and
    // CRT. Normalize any query that left the OS native (including
    // `-Dtarget=native` and `-Dcpu=...`) to the explicit host arch/OS/ABI,
    // preserving the requested CPU model and tuning.
    var target_query = b.standardTargetOptionsQueryOnly(.{});
    if (host.os.tag == .linux and target_query.os_tag == null) {
        if (target_query.cpu_arch == null) {
            target_query.cpu_arch = host.cpu.arch;
            if (target_query.cpu_model == .determined_by_arch_os) target_query.cpu_model = .native;
        }
        target_query.os_tag = host.os.tag;
        if (target_query.abi == null) target_query.abi = host.abi;
    }
    const target = b.resolveTargetQuery(target_query);
    const optimize = b.standardOptimizeOption(.{});
    const can_run_target =
        target.result.os.tag == host_target.result.os.tag and
        target.result.cpu.arch == host_target.result.cpu.arch;
    const archive_tool = b.addExecutable(.{
        .name = "archive_tool",
        .root_module = b.createModule(.{
            .root_source_file = b.path("scripts/archive_tool.zig"),
            .target = host_target,
            .optimize = .ReleaseSafe,
        }),
    });

    const exe = b.addExecutable(.{
        .name = "doxa",
        .root_module = b.createModule(.{
            .root_source_file = b.path("src/main.zig"),
            .target = target,
            .optimize = optimize,
            // Use system dlopen/dlsym on Linux for inline-zig .so modules.
            // Without libc, std.DynLib uses ElfDynLib, which is less robust.
            .link_libc = target.result.os.tag == .linux,
        }),
    });

    exe.root_module.addOptions("build_options", options);
    installDoxa(b, b.getInstallStep(), exe, archive_tool, "");

    const run_exe_name = if (target.result.os.tag == .windows) "doxa.exe" else "doxa";
    const run_doxa_path = b.getInstallPath(.bin, run_exe_name);
    const run_exe = b.addSystemCommand(&[_][]const u8{run_doxa_path});
    run_exe.step.dependOn(b.getInstallStep());

    if (b.args) |args| {
        run_exe.addArgs(args);
    }

    const run_step = b.step("run", "Run the application");
    run_step.dependOn(&run_exe.step);

    const benchmark_run = b.addSystemCommand(&[_][]const u8{ run_doxa_path, "run", "test/benchmark/suite.doxa", "--" });
    if (b.args) |args| {
        benchmark_run.addArgs(args);
    }
    benchmark_run.has_side_effects = true;
    benchmark_run.setCwd(b.path("."));
    benchmark_run.step.dependOn(b.getInstallStep());
    benchmark_run.setEnvironmentVariable("DOXA_BIN", run_doxa_path);
    const benchmark_step = b.step("benchmark", "Run the benchmark suite");
    benchmark_step.dependOn(&benchmark_run.step);

    const release_step = b.step("release", "Build complete release trees for all platforms");
    const compress_step = b.step("compress", "Build and archive all release trees");
    const python = if (host_target.result.os.tag == .windows) "python" else "python3";
    const compress_cmd = b.addSystemCommand(&.{python});
    compress_cmd.addFileArg(b.path("scripts/release.py"));
    compress_cmd.addArg(b.getInstallPath(.prefix, ""));
    compress_cmd.step.dependOn(release_step);
    compress_step.dependOn(&compress_cmd.step);

    for (platforms) |platform| {
        const release_target = b.resolveTargetQuery(platform.query);
        const release_exe = b.addExecutable(.{
            .name = "doxa",
            .root_module = b.createModule(.{
                .root_source_file = b.path("src/main.zig"),
                .target = release_target,
                .optimize = .ReleaseFast,
                .strip = true,
                .link_libc = release_target.result.os.tag == .linux,
            }),
        });
        release_exe.root_module.addOptions("build_options", options);
        const name = b.fmt("doxa-{s}-{s}", .{ version, platform.name });
        installDoxa(b, release_step, release_exe, archive_tool, name);
        compress_cmd.addArg(name);
    }

    // Regenerate the standard-library API reference from `std/`. Kept as its
    // own step so it never runs implicitly; the generated page is committed.
    const catalog_module = b.createModule(.{
        .root_source_file = b.path("src/stdlib_catalog.zig"),
    });
    const docs_tool = b.addExecutable(.{
        .name = "gen_stdlib_docs",
        .root_module = b.createModule(.{
            .root_source_file = b.path("scripts/gen_stdlib_docs.zig"),
            .target = host_target,
            .optimize = .ReleaseSafe,
        }),
    });
    docs_tool.root_module.addImport("catalog", catalog_module);
    const gen_docs = b.addRunArtifact(docs_tool);
    gen_docs.setCwd(b.path("."));
    const docs_step = b.step("docs", "Regenerate docs/stdlib-api.md from std/");
    docs_step.dependOn(&gen_docs.step);

    // The page is committed; `check docs` runs on every test.
    const check_docs = b.addRunArtifact(docs_tool);
    check_docs.setCwd(b.path("."));
    check_docs.addArg("--check");
    check_docs.has_side_effects = true;
    const check_docs_step = b.step("check docs", "Verify docs/stdlib-api.md matches std/ and describes every declaration");
    check_docs_step.dependOn(&check_docs.step);

    const answers_module = b.createModule(.{
        .root_source_file = b.path("test/answers.zig"),
    });
    const platform_module = b.createModule(.{
        .root_source_file = b.path("src/utils/platform.zig"),
    });
    const reporting_module = b.createModule(.{
        .root_source_file = b.path("src/utils/reporting.zig"),
    });
    const constants_module = b.createModule(.{
        .root_source_file = b.path("src/common/constants.zig"),
    });

    // Dedicated install location for tests so a long-running editor/LSP instance
    // doesn't lock the default installed binary and break `zig build test` on Windows.
    const test_install = b.addInstallArtifact(exe, .{
        .dest_dir = .{ .override = .{ .custom = "test-bin" } },
    });
    const exe_name = if (target.result.os.tag == .windows) "doxa.exe" else "doxa";
    const test_doxa_path = b.getInstallPath(.{ .custom = "test-bin" }, exe_name);

    // Three test executables, each run from the build root as a plain process
    // in terminal mode. Zig 0.16.0's build runner leaves the failed command set
    // on successful test steps and prints it whenever a test wrote to stderr,
    // producing misleading "failed command" output, so the unit and LSP roots
    // also avoid the test runner's protocol (`addTestRunStep`). The program
    // suites drive the installed binary for about a minute, so they run as a
    // plain process for `test/suites.zig`'s reasons too. Every run is marked as
    // having side effects: the unit root reads `std/` and fixtures at runtime
    // and the suites drive a binary built elsewhere, so no result is a function
    // of its executable alone, and a cached pass would be a claim nothing
    // re-checked.
    const unit_tests = b.addTest(.{
        .root_module = b.createModule(.{
            .root_source_file = b.path("test.zig"),
            .target = target,
            .optimize = optimize,
        }),
    });
    const run_unit_tests = addTestRunStep(b, unit_tests);
    run_unit_tests.has_side_effects = true;
    run_unit_tests.setCwd(b.path("."));

    const lsp_tests = b.addTest(.{
        .root_module = b.createModule(.{
            .root_source_file = b.path("test/test_lsp.zig"),
            .target = target,
            .optimize = optimize,
        }),
    });
    lsp_tests.root_module.addImport("reporting", reporting_module);
    const run_lsp_tests = addTestRunStep(b, lsp_tests);
    run_lsp_tests.has_side_effects = true;
    run_lsp_tests.setCwd(b.path("."));

    const program_suites = b.addTest(.{
        .root_module = b.createModule(.{
            .root_source_file = b.path("test/suites.zig"),
            .target = target,
            .optimize = optimize,
        }),
    });
    program_suites.root_module.addImport("answers", answers_module);
    program_suites.root_module.addImport("platform", platform_module);
    program_suites.root_module.addImport("reporting", reporting_module);
    program_suites.root_module.addImport("constants", constants_module);
    const run_program_suites = std.Build.Step.Run.create(b, "run program suites");
    run_program_suites.has_side_effects = true;
    run_program_suites.addArtifactArg(program_suites);
    run_program_suites.skip_foreign_checks = true;
    run_program_suites.setCwd(b.path("."));
    run_program_suites.step.dependOn(&test_install.step);
    // test-bin/doxa resolves the bundled std and zig through ../lib.
    run_program_suites.step.dependOn(b.getInstallStep());
    run_program_suites.setEnvironmentVariable("DOXA_BIN", test_doxa_path);
    // The suites neither read nor fill the machine's own shared cache.
    run_program_suites.setEnvironmentVariable("DOXA_SHARED_CACHE_DIR", b.pathFromRoot(".zig-cache/doxa-tests/shared"));

    // Zig's built-in fuzzer needs the test runner's server protocol, so this
    // root runs through `addRunArtifact` rather than `addTestRunStep`. Normal
    // `zig build test` runs the corpus; `zig build test --fuzz` (Linux only)
    // rebuilds it with instrumentation and searches for failures.
    const fuzz_tests = b.addTest(.{
        .use_llvm = true,
        .root_module = b.createModule(.{
            .root_source_file = b.path("fuzz.zig"),
            .target = target,
            .optimize = optimize,
            // Zig 0.16.0's test runner passes `@errorReturnTrace()` to
            // `std.debug.writeStackTrace`, which only type-checks under
            // `-ffuzz`; disabling error tracing keeps the fuzz build working.
            .error_tracing = false,
        }),
    });
    const run_fuzz_tests = b.addRunArtifact(fuzz_tests);
    run_fuzz_tests.has_side_effects = true;
    run_fuzz_tests.setCwd(b.path("."));

    // Unit, then LSP, then the program suites: run steps never spawn
    // concurrently, keeping their inherited output in order. The chain is also
    // a success gate: a failing root skips the roots after it. The cheap,
    // precise roots go first so the minute-long suites never hide them.
    run_lsp_tests.step.dependOn(&run_unit_tests.step);
    run_program_suites.step.dependOn(&run_lsp_tests.step);

    const wiring = TestWiring.create(b, &.{
        .{ .path = "test.zig", .in_process = true },
        .{ .path = "test/test_lsp.zig", .in_process = true },
        .{ .path = "fuzz.zig", .in_process = true },
        .{ .path = "test/suites.zig", .in_process = false },
    }, &.{
        .{ .name = "answers", .path = "test/answers.zig" },
        .{ .name = "platform", .path = "src/utils/platform.zig" },
        .{ .name = "reporting", .path = "src/utils/reporting.zig" },
        .{ .name = "constants", .path = "src/common/constants.zig" },
    });

    const test_step = b.step("test", "Run all tests");
    test_step.dependOn(&wiring.step);
    test_step.dependOn(&TypeAuthority.create(b).step);
    test_step.dependOn(&ArenaBytes.create(b).step);
    test_step.dependOn(&StdResults.create(b).step);
    test_step.dependOn(check_docs_step);
    if (can_run_target) {
        test_step.dependOn(&run_unit_tests.step);
        test_step.dependOn(&run_lsp_tests.step);
        test_step.dependOn(&run_program_suites.step);
        test_step.dependOn(&run_fuzz_tests.step);
    } else {
        // Cross-target: compile tests + doxa, but don't execute anything.
        test_step.dependOn(&test_install.step);
        test_step.dependOn(&unit_tests.step);
        test_step.dependOn(&lsp_tests.step);
        test_step.dependOn(&program_suites.step);
        test_step.dependOn(&fuzz_tests.step);
    }

    const fuzz_step = b.step("fuzz", "Run the lexer, parser and inline-Zig fuzz tests (pass --fuzz to search)");
    if (can_run_target) fuzz_step.dependOn(&run_fuzz_tests.step);

    // The no-crash gate's fuzzer (`test/negative.zig`). CI runs it with the
    // default seed and case count; pass `-- --seed N --cases N` for others.
    const negative_fuzz = b.addExecutable(.{
        .name = "negative_fuzz",
        .root_module = b.createModule(.{
            .root_source_file = b.path("test/negative.zig"),
            .target = target,
            .optimize = .ReleaseSafe,
        }),
    });
    negative_fuzz.root_module.addImport("platform", platform_module);
    const run_negative_fuzz = b.addRunArtifact(negative_fuzz);
    run_negative_fuzz.has_side_effects = true;
    run_negative_fuzz.setCwd(b.path("."));
    run_negative_fuzz.setEnvironmentVariable("DOXA_BIN", test_doxa_path);
    run_negative_fuzz.setEnvironmentVariable("DOXA_SHARED_CACHE_DIR", b.pathFromRoot(".zig-cache/doxa-tests/shared"));
    run_negative_fuzz.step.dependOn(b.getInstallStep());
    run_negative_fuzz.step.dependOn(&test_install.step);
    if (b.args) |args| run_negative_fuzz.addArgs(args);
    const negative_fuzz_step = b.step("negative-fuzz", "Compile seeded mutants of test/misc; fail on any crash or unlocated error");
    negative_fuzz_step.dependOn(&run_negative_fuzz.step);

    const test_lsp_step = b.step("test-lsp", "Run LSP tests");
    test_lsp_step.dependOn(&run_lsp_tests.step);
}

/// Fails `zig build test` when a test would silently never run, or an
/// in-process root could drive the installed binary. It reads the sources on
/// every invocation, so unlike a test it can never be served from a cache.
///
/// Zig compiles a file's tests only when a `test` block names the file, as in
/// `test { _ = @import("x.zig"); }`; a top-level import compiles the file but
/// never its tests. So this walks `@import`s from the test roots and requires:
///
/// - every `test/*.zig` is reached by some root, through any import;
/// - every file declaring a `test`, among `test/*.zig`, `src/**` and `std/**`,
///   is a root or is named in a `test` block of a file whose tests run, within
///   the same module (a named module's tests never run from another module's
///   root);
/// - no in-process root reaches `test/process.zig`, the suites' only spawner:
///   those roots cover compiler internals and must not drive the installed
///   binary.
const TestWiring = struct {
    step: std.Build.Step,
    roots: []const Root,
    modules: []const Module,

    const Root = struct {
        path: []const u8,
        /// In-process tests; must not reach `test/process.zig`.
        in_process: bool,
    };

    /// A named module (`b.createModule`) one of the roots imports.
    const Module = struct {
        name: []const u8,
        path: []const u8,
    };

    const spawner = "test/process.zig";

    fn create(b: *std.Build, roots: []const Root, modules: []const Module) *TestWiring {
        const wiring = b.allocator.create(TestWiring) catch @panic("OOM");
        wiring.* = .{
            .step = .init(.{ .id = .custom, .name = "check test wiring", .owner = b, .makeFn = make }),
            .roots = b.allocator.dupe(Root, roots) catch @panic("OOM"),
            .modules = b.allocator.dupe(Module, modules) catch @panic("OOM"),
        };
        return wiring;
    }

    /// A source file's imports of other repository files, and whether it
    /// declares tests.
    const File = struct {
        imports: []const Import,
        declares_tests: bool,
    };

    const Import = struct {
        path: []const u8,
        /// Names the file inside a `test` block.
        in_test: bool,
        /// Crosses into a named module.
        named: bool,
    };

    const Files = std.StringArrayHashMapUnmanaged(File);
    const Paths = std.StringArrayHashMapUnmanaged(void);

    fn make(step: *std.Build.Step, options: std.Build.Step.MakeOptions) !void {
        const wiring: *TestWiring = @fieldParentPtr("step", step);
        const b = step.owner;
        const io = b.graph.io;
        var arena_state: std.heap.ArenaAllocator = .init(options.gpa);
        defer arena_state.deinit();
        const arena = arena_state.allocator();

        var files: Files = .empty;
        // Files reached through any import; through any import from an
        // in-process root; and through test-block imports alone, whose tests
        // therefore run.
        var reached: Paths = .empty;
        var in_process_reach: Paths = .empty;
        var tested: Paths = .empty;
        for (wiring.roots) |root| {
            try wiring.walk(arena, io, &files, &reached, root.path, .any);
            if (root.in_process) try wiring.walk(arena, io, &files, &in_process_reach, root.path, .any);
            try wiring.walk(arena, io, &files, &tested, root.path, .tests);
        }

        var candidates: std.ArrayList([]const u8) = .empty;
        var test_dir = try b.build_root.handle.openDir(io, "test", .{ .iterate = true });
        defer test_dir.close(io);
        var test_entries = test_dir.iterate();
        while (try test_entries.next(io)) |entry| {
            if (entry.kind != .file or !std.mem.endsWith(u8, entry.name, ".zig")) continue;
            const path = try std.fmt.allocPrint(arena, "test/{s}", .{entry.name});
            if (reached.contains(path)) {
                try candidates.append(arena, path);
            } else {
                try step.addError("{s} is not imported by any test root", .{path});
            }
        }
        for ([_][]const u8{ "src", "std" }) |tree| {
            var dir = try b.build_root.handle.openDir(io, tree, .{ .iterate = true });
            defer dir.close(io);
            var walker = try dir.walk(arena);
            defer walker.deinit();
            while (try walker.next(io)) |entry| {
                if (entry.kind != .file or !std.mem.endsWith(u8, entry.path, ".zig")) continue;
                const path = try std.fmt.allocPrint(arena, "{s}/{s}", .{ tree, entry.path });
                std.mem.replaceScalar(u8, path, '\\', '/');
                try candidates.append(arena, path);
            }
        }
        for (candidates.items) |path| {
            if (tested.contains(path)) continue;
            if ((try wiring.load(arena, io, &files, path)).declares_tests) {
                try step.addError("{s} declares tests that never run; name it in a root's `test {{ _ = @import(...); }}` block", .{path});
            }
        }

        if (in_process_reach.contains(spawner)) {
            try step.addError("an in-process test root reaches {s}; suites that drive the installed binary belong under test/suites.zig", .{spawner});
        }
        if (step.result_error_msgs.items.len != 0) return error.MakeFailed;
    }

    /// Adds every file reachable from `start` to `seen`, following every import
    /// (`.any`) or only same-module imports inside `test` blocks (`.tests`).
    fn walk(
        wiring: *const TestWiring,
        arena: std.mem.Allocator,
        io: std.Io,
        files: *Files,
        seen: *Paths,
        start: []const u8,
        follow: enum { any, tests },
    ) !void {
        var pending: std.ArrayList([]const u8) = .empty;
        try pending.append(arena, start);
        while (pending.pop()) |path| {
            if ((try seen.getOrPut(arena, path)).found_existing) continue;
            for ((try wiring.load(arena, io, files, path)).imports) |import| {
                if (follow == .tests and (!import.in_test or import.named)) continue;
                try pending.append(arena, import.path);
            }
        }
    }

    fn load(wiring: *const TestWiring, arena: std.mem.Allocator, io: std.Io, files: *Files, path: []const u8) !File {
        if (files.get(path)) |file| return file;
        const source = try wiring.step.owner.build_root.handle.readFileAllocOptions(io, path, arena, .unlimited, .of(u8), 0);
        const file = try wiring.scan(arena, path, source);
        try files.put(arena, path, file);
        return file;
    }

    /// Tokenizes `source`, so comments and string contents never count.
    fn scan(wiring: *const TestWiring, arena: std.mem.Allocator, path: []const u8, source: [:0]const u8) !File {
        var imports: std.ArrayList(Import) = .empty;
        var declares_tests = false;
        var tokens: std.zig.Tokenizer = .init(source);
        var depth: usize = 0;
        // Brace depth of the open `test` body, if any.
        var test_depth: ?usize = null;
        var test_opening = false;
        while (true) {
            const token = tokens.next();
            switch (token.tag) {
                .eof => break,
                .keyword_test => {
                    declares_tests = true;
                    if (test_depth == null) test_opening = true;
                },
                .l_brace => {
                    depth += 1;
                    if (test_opening) {
                        test_depth = depth;
                        test_opening = false;
                    }
                },
                .r_brace => {
                    if (test_depth == depth) test_depth = null;
                    depth -= 1;
                },
                .builtin => {
                    if (!std.mem.eql(u8, source[token.loc.start..token.loc.end], "@import")) continue;
                    if (tokens.next().tag != .l_paren) continue;
                    const operand = tokens.next();
                    if (operand.tag != .string_literal) continue;
                    const spelled = source[operand.loc.start + 1 .. operand.loc.end - 1];
                    const in_test = test_depth != null;
                    if (std.mem.endsWith(u8, spelled, ".zig")) {
                        const dir = std.fs.path.dirnamePosix(path) orelse "";
                        const resolved = try std.fs.path.resolvePosix(arena, &.{ dir, spelled });
                        try imports.append(arena, .{ .path = resolved, .in_test = in_test, .named = false });
                    } else for (wiring.modules) |module| {
                        if (std.mem.eql(u8, module.name, spelled)) {
                            try imports.append(arena, .{ .path = module.path, .in_test = in_test, .named = true });
                        }
                    }
                },
                else => {},
            }
        }
        return .{ .imports = try imports.toOwnedSlice(arena), .declares_tests = declares_tests };
    }
};

/// Fails `zig build test` when codegen grows a second derivation of a type
/// (docs/architecture.md). The analyzer types every expression once; codegen
/// lowers that answer. So under `src/codegen/` no function is named `infer…`,
/// and each of the analyzer's per-node tables is read in exactly one place —
/// the accessor that fails the compile when the analyzer has no answer.
///
/// The emitter (`src/codegen/llvm/`) lowers register HIR one value per
/// `ValueId`, so it keeps no simulation of its own (docs/architecture.md,
/// "The emitter"): it declares no `…Stack…` or `…Merge…` state and no
/// `push…`/`pop…` function.
///
/// Effects are the analyzer's too: whether a body writes through a parameter,
/// or lends a local, is recorded once in analysis
/// (`src/analysis/semantic/effects.zig`), and codegen reads it. Deriving such a
/// fact means walking a body before lowering it, and any walk of a body visits
/// its statements. So under `src/codegen/` only the statement lowering
/// (`hir/lower_control.zig`) declares a function taking an `ast.Stmt`; the
/// lowering visits each statement once, when it emits it.
const TypeAuthority = struct {
    step: std.Build.Step,

    /// Each analyzer table codegen may read, and the one accessor reading it.
    const accessors = [_]struct { read: []const u8, by: []const u8 }{
        .{ .read = "getCachedExprType", .by = "typeInfoOf" },
        .{ .read = "getStoreTarget", .by = "storeTarget" },
    };

    fn create(b: *std.Build) *TypeAuthority {
        const check = b.allocator.create(TypeAuthority) catch @panic("OOM");
        check.* = .{ .step = .init(.{ .id = .custom, .name = "check type authority", .owner = b, .makeFn = make }) };
        return check;
    }

    fn make(step: *std.Build.Step, options: std.Build.Step.MakeOptions) !void {
        const b = step.owner;
        const io = b.graph.io;
        var arena_state: std.heap.ArenaAllocator = .init(options.gpa);
        defer arena_state.deinit();
        const arena = arena_state.allocator();

        var dir = try b.build_root.handle.openDir(io, "src/codegen", .{ .iterate = true });
        defer dir.close(io);
        var walker = try dir.walk(arena);
        defer walker.deinit();
        while (try walker.next(io)) |entry| {
            if (entry.kind != .file or !std.mem.endsWith(u8, entry.path, ".zig")) continue;
            const path = try std.fmt.allocPrint(arena, "src/codegen/{s}", .{entry.path});
            std.mem.replaceScalar(u8, path, '\\', '/');
            const source = try b.build_root.handle.readFileAllocOptions(io, path, arena, .unlimited, .of(u8), 0);
            try scan(step, path, source);
        }
        if (step.result_error_msgs.items.len != 0) return error.MakeFailed;
    }

    /// Tokenizes `source`, so comments and string contents never count.
    fn scan(step: *std.Build.Step, path: []const u8, source: [:0]const u8) !void {
        const emitter = std.mem.startsWith(u8, path, "src/codegen/llvm/");
        const lowers_statements = std.mem.eql(u8, path, "src/codegen/hir/lower_control.zig");
        var tokens: std.zig.Tokenizer = .init(source);
        // The outermost function whose body the scan is in, and the brace
        // depth of that body; a declared function whose body is still ahead.
        var function: ?[]const u8 = null;
        var function_depth: usize = 0;
        var declared: ?[]const u8 = null;
        var depth: usize = 0;
        // The parenthesis depth inside a declared function's parameter list;
        // 0 outside one.
        var params: usize = 0;
        var previous: std.zig.Token.Tag = .invalid;
        // The text of the token before `previous`, and of `previous`.
        var before_previous_text: []const u8 = "";
        var previous_text: []const u8 = "";
        while (true) {
            const token = tokens.next();
            const text = source[token.loc.start..token.loc.end];
            defer {
                before_previous_text = previous_text;
                previous_text = text;
                previous = token.tag;
            }
            switch (token.tag) {
                .eof => break,
                .l_paren => {
                    if (params > 0) {
                        params += 1;
                    } else if (previous == .identifier and declared != null and std.mem.eql(u8, previous_text, declared.?)) {
                        params = 1;
                    }
                },
                .r_paren => {
                    if (params > 0) params -= 1;
                },
                .l_brace => {
                    depth += 1;
                    // An inline error set (`error{...}`) is not the body.
                    if (declared != null and previous != .keyword_error) {
                        if (function == null) {
                            function = declared;
                            function_depth = depth;
                        }
                        declared = null;
                    }
                },
                .r_brace => {
                    if (function != null and depth == function_depth) function = null;
                    depth -= 1;
                },
                .semicolon => declared = null, // an extern or a fn type
                .identifier => {
                    if (params > 0 and !lowers_statements and previous == .period and
                        std.mem.eql(u8, text, "Stmt") and std.mem.eql(u8, before_previous_text, "ast"))
                    {
                        try step.addError("{s}: `{s}` takes an `ast.Stmt`; codegen walks a body only to lower it, and reads every fact about it from analysis (`effects.zig`)", .{ path, declared.? });
                    }
                    if (previous == .keyword_fn) {
                        if (std.mem.startsWith(u8, text, "infer")) {
                            try step.addError("{s}: codegen declares `{s}`; a type comes from the analyzer (`typeOf`), never from codegen inference", .{ path, text });
                        }
                        if (emitter and (std.mem.startsWith(u8, text, "push") or std.mem.startsWith(u8, text, "pop"))) {
                            try step.addError("{s}: the emitter declares `{s}`; it lowers one value per `ValueId` and keeps no operand stack", .{ path, text });
                        }
                        declared = text;
                        continue;
                    }
                    if (emitter and (previous == .keyword_const or previous == .keyword_var) and
                        (std.mem.indexOf(u8, text, "Stack") != null or std.mem.indexOf(u8, text, "Merge") != null))
                    {
                        try step.addError("{s}: the emitter declares `{s}`; a block parameter is its merge, and no stack is simulated", .{ path, text });
                    }
                    for (accessors) |accessor| {
                        if (!std.mem.eql(u8, text, accessor.read)) continue;
                        if (!std.mem.eql(u8, function orelse "", accessor.by)) {
                            try step.addError("{s}: `{s}` reads the analyzer's table directly; go through `{s}`", .{ path, accessor.read, accessor.by });
                        }
                    }
                },
                else => {},
            }
        }
    }
};

/// The runtime never frees, shrinks or rewrites
/// arena bytes before the arena resets, because a string value may still show
/// bytes its buffer has grown out of. Only `scope_arena.zig`, the allocator
/// itself, and `memcheck.zig`, which takes what a reset or exit reclaimed, call
/// an allocator's free, resize or remap.
const ArenaBytes = struct {
    step: std.Build.Step,

    const verbs = [_][]const u8{ "free", "destroy", "resize", "remap", "realloc", "rawFree", "rawResize", "rawRemap" };

    fn create(b: *std.Build) *ArenaBytes {
        const check = b.allocator.create(ArenaBytes) catch @panic("OOM");
        check.* = .{ .step = .init(.{ .id = .custom, .name = "check arena bytes", .owner = b, .makeFn = make }) };
        return check;
    }

    fn make(step: *std.Build.Step, options: std.Build.Step.MakeOptions) !void {
        const b = step.owner;
        const io = b.graph.io;
        var arena_state: std.heap.ArenaAllocator = .init(options.gpa);
        defer arena_state.deinit();
        const arena = arena_state.allocator();

        var dir = try b.build_root.handle.openDir(io, "src/runtime", .{ .iterate = true });
        defer dir.close(io);
        var walker = try dir.walk(arena);
        defer walker.deinit();
        while (try walker.next(io)) |entry| {
            if (entry.kind != .file or !std.mem.endsWith(u8, entry.path, ".zig")) continue;
            if (std.mem.eql(u8, entry.path, "scope_arena.zig") or std.mem.eql(u8, entry.path, "memcheck.zig")) continue;
            const path = try std.fmt.allocPrint(arena, "src/runtime/{s}", .{entry.path});
            std.mem.replaceScalar(u8, path, '\\', '/');
            const source = try b.build_root.handle.readFileAllocOptions(io, path, arena, .unlimited, .of(u8), 0);
            // Tokenized, so comments and string contents never count.
            var tokens: std.zig.Tokenizer = .init(source);
            var previous: std.zig.Token.Tag = .invalid;
            while (true) {
                const token = tokens.next();
                if (token.tag == .eof) break;
                defer previous = token.tag;
                if (token.tag != .identifier or previous != .period) continue;
                const text = source[token.loc.start..token.loc.end];
                for (verbs) |verb| {
                    if (!std.mem.eql(u8, text, verb)) continue;
                    try step.addError("{s}: calls `.{s}`; only `scope_arena.zig` and `memcheck.zig` give memory back, and only on a reset or exit, since a string may still show the bytes", .{ path, text });
                }
            }
        }
        if (step.result_error_msgs.items.len != 0) return error.MakeFailed;
    }
};

/// No std function returns a result through state a
/// later call reads. A second result is a struct field and an error is the
/// returned union, so no `std/` file may name a "last error" or status slot.
/// Win32's own `GetLastError`, which a Windows backend reads right after the
/// call that failed, is the system's slot, not a std result.
const StdResults = struct {
    step: std.Build.Step,

    const banned = [_][]const u8{ "LastError", "takeStatusCode" };
    const system_slot = "GetLastError";

    fn create(b: *std.Build) *StdResults {
        const check = b.allocator.create(StdResults) catch @panic("OOM");
        check.* = .{ .step = .init(.{ .id = .custom, .name = "check std", .owner = b, .makeFn = make }) };
        return check;
    }

    fn make(step: *std.Build.Step, options: std.Build.Step.MakeOptions) !void {
        const b = step.owner;
        const io = b.graph.io;
        var arena_state: std.heap.ArenaAllocator = .init(options.gpa);
        defer arena_state.deinit();
        const arena = arena_state.allocator();

        var dir = try b.build_root.handle.openDir(io, "std", .{ .iterate = true });
        defer dir.close(io);
        var walker = try dir.walk(arena);
        defer walker.deinit();
        while (try walker.next(io)) |entry| {
            if (entry.kind != .file) continue;
            const path = try std.fmt.allocPrint(arena, "std/{s}", .{entry.path});
            std.mem.replaceScalar(u8, path, '\\', '/');
            const source = try b.build_root.handle.readFileAlloc(io, path, arena, .unlimited);
            for (banned) |name| {
                var from: usize = 0;
                while (std.mem.indexOfPos(u8, source, from, name)) |at| : (from = at + name.len) {
                    if (inSystemSlot(source, at, name)) continue;
                    try step.addError("{s}: names `{s}`; return a second result as a struct field and an error as the returned union", .{ path, name });
                    break;
                }
            }
        }
        if (step.result_error_msgs.items.len != 0) return error.MakeFailed;
    }

    /// Whether the `name` found at `at` is the end of `GetLastError`.
    fn inSystemSlot(source: []const u8, at: usize, name: []const u8) bool {
        if (!std.mem.endsWith(u8, system_slot, name)) return false;
        const lead = system_slot.len - name.len;
        return at >= lead and std.mem.startsWith(u8, source[at - lead ..], system_slot);
    }
};
