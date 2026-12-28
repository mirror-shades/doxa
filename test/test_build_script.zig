const builtin = @import("builtin");
const std = @import("std");
const testing = std.testing;

const harness = @import("harness.zig");
const process = @import("process.zig");

// Regression cover for the std build layer reporting success while skipping the
// compile. `artifactIsUpToDate` used to compare the output's mtime against the
// entry source alone, so editing an imported module left the output looking
// newer than the entry, the build was skipped, and `execute` printed
// "build exit code: 0" and exited 0, with a stale binary in place and not even a
// compile attempt to fail. The skip is gone; the driver decides. This pins the
// observable consequence: a build whose *imported module* no longer compiles
// must exit non-zero and surface the compiler's diagnostic, and restoring the
// module must build again.

/// The fixture project. A run copies it into a `build-script` `harness.Slot`,
/// so it never edits the checkout and concurrent runs never share a tree,
/// while the caches the builds leave there stay warm for the next run.
const fixture = "test/build_script";
const fixture_files = [_][]const u8{ "build.doxa", "src/app.doxa", "src/lib.doxa" };

const broken_lib =
    \\public function greet(who :: string) returns string {
    \\    return who.this_field_does_not_exist
    \\}
    \\
;

test "build script: an imported module change is not silently skipped" {
    const gpa = testing.allocator;
    const io = testing.io;

    const doxa: harness.Doxa = try .init(gpa, io);
    defer doxa.deinit(gpa);

    const slot: harness.Slot = try .claim(gpa, io, "build-script");
    defer slot.release(gpa, io);
    var arena: std.heap.ArenaAllocator = .init(gpa);
    defer arena.deinit();
    const project_path = try std.fs.path.join(arena.allocator(), &.{ slot.path, "project" });

    // A fresh copy of the sources and no output: the first build is clean.
    var project = try std.Io.Dir.cwd().createDirPathOpen(io, project_path, .{});
    defer project.close(io);
    try project.deleteTree(io, "bin");
    try project.createDirPath(io, "src");
    var source = try std.Io.Dir.cwd().openDir(io, fixture, .{});
    defer source.close(io);
    for (fixture_files) |file| try source.copyFile(file, project, file, io, .{});

    var script: Script = .{
        .gpa = gpa,
        .io = io,
        .doxa = &doxa,
        .slot = slot.path,
        .dir = project,
        .path = project_path,
        .failure = .init(arena.allocator()),
    };

    try harness.report(gpa, "build script", &.{.{
        .name = "an imported module change is not silently skipped",
        .subject = fixture,
        .outcome = try script.run(),
    }});
}

test "build script: an artifact's large_array_kib reaches the compiler" {
    const gpa = testing.allocator;
    const io = testing.io;
    const doxa: harness.Doxa = try .init(gpa, io);
    defer doxa.deinit(gpa);
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    var buf: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = buf[0..try tmp.dir.realPath(io, &buf)];
    // The compiler refuses 0 before it reads any source, and names the value.
    try tmp.dir.writeFile(io, .{ .sub_path = "build.doxa", .data =
        \\import build from @std()
        \\
        \\entry function main() {
        \\    var app is build.Executable.new("app", "app.doxa", "app")
        \\    app.large_array_kib is 0
        \\    var c is build.Context.host()
        \\    c.addArtifact(app)
        \\    build.execute(c)
        \\}
        \\
    });
    const capture = try doxa.run(gpa, io, .{ .args = &.{ "run", "build.doxa" }, .cwd = cwd });
    defer capture.deinit(gpa);
    errdefer std.debug.print("stderr:\n{s}\n", .{capture.stderr});
    try testing.expect(!capture.succeeded());
    try testing.expect(std.mem.indexOf(u8, capture.stderr, "invalid --large-array-kib (expected 1 to 1048576): 0") != null);
}

test "build script: paths are relative to the script, wherever it is run from" {
    const gpa = testing.allocator;
    const io = testing.io;
    const doxa: harness.Doxa = try .init(gpa, io);
    defer doxa.deinit(gpa);
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    var buf: [std.fs.max_path_bytes]u8 = undefined;
    const top = buf[0..try tmp.dir.realPath(io, &buf)];
    try tmp.dir.createDirPath(io, "project/src");
    try tmp.dir.createDirPath(io, "project/shared");
    try tmp.dir.createDirPath(io, "elsewhere");
    try tmp.dir.writeFile(io, .{ .sub_path = "project/shared/lib.doxa", .data = "public const word is \"built\"\n" });
    try tmp.dir.writeFile(io, .{ .sub_path = "project/src/app.doxa", .data =
        \\import word from "inc0//lib.doxa"
        \\
        \\@print("{word}\n")
        \\
    });
    try tmp.dir.writeFile(io, .{ .sub_path = "project/build.doxa", .data =
        \\import build, process from @std()
        \\
        \\entry function main() {
        \\    var app is build.Executable.new("app", "src/app.doxa", "bin/app")
        \\    app.include("shared")
        \\    var c is build.Context.host()
        \\    c.addArtifact(app)
        \\    build.execute(c)
        \\    @print("root: {build.root()}\n")
        \\    @print("ran: {process.execArgsIn(build.root(), "bin/app", [])}\n")
        \\}
        \\
    });
    const project = try std.fs.path.join(gpa, &.{ top, "project" });
    defer gpa.free(project);
    const elsewhere = try std.fs.path.join(gpa, &.{ top, "elsewhere" });
    defer gpa.free(elsewhere);
    const absolute = try std.fs.path.join(gpa, &.{ project, "build.doxa" });
    defer gpa.free(absolute);
    const root_line = try std.fmt.allocPrint(gpa, "root: {s}\n", .{project});
    defer gpa.free(root_line);

    // Named from the parent, through "..", by its full path, and by a bare name.
    for ([_]struct { cwd: []const u8, script: []const u8 }{
        .{ .cwd = top, .script = "project/build.doxa" },
        .{ .cwd = elsewhere, .script = "../project/build.doxa" },
        .{ .cwd = elsewhere, .script = absolute },
        .{ .cwd = project, .script = "build.doxa" },
    }) |case| {
        try tmp.dir.deleteTree(io, "project/bin");
        const capture = try doxa.run(gpa, io, .{ .args = &.{ "run", case.script }, .cwd = case.cwd });
        defer capture.deinit(gpa);
        errdefer std.debug.print("{s} from {s}\nstdout:\n{s}\nstderr:\n{s}\n", .{ case.script, case.cwd, capture.stdout, capture.stderr });
        try testing.expect(capture.succeeded());
        try testing.expect(std.mem.indexOf(u8, capture.stdout, root_line) != null);
        try testing.expect(std.mem.indexOf(u8, capture.stdout, "built") != null);
        try testing.expect(std.mem.indexOf(u8, capture.stdout, "ran: { kind: .Exited, code: 0 }") != null);
        try tmp.dir.access(io, "project/bin/app" ++ comptime builtin.target.exeFileExt(), .{});
        // The build left nothing where it was called from.
        for ([_][]const u8{ "bin", "elsewhere/bin" }) |stray| {
            try testing.expectError(error.FileNotFound, tmp.dir.access(io, stray, .{}));
        }
    }
}

test "build script: a build that cannot start says why, and a failed one is the last" {
    const gpa = testing.allocator;
    const io = testing.io;
    const doxa: harness.Doxa = try .init(gpa, io);
    defer doxa.deinit(gpa);
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    var buf: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = buf[0..try tmp.dir.realPath(io, &buf)];
    try tmp.dir.writeFile(io, .{ .sub_path = "app.doxa", .data = "@print(\"ran\\n\")\n" });
    try tmp.dir.writeFile(io, .{ .sub_path = "build.doxa", .data =
        \\import build from @std()
        \\
        \\entry function main() {
        \\    const nothing_to_do is build.Context.host()
        \\    @print("no artifacts: {build.run(nothing_to_do)}\n")
        \\    const nowhere is build.Context.new(build.Target.cross("x86_64", "", ""))
        \\    @print("no OS: {build.run(nowhere)}\n")
        \\    var unknown is build.Context.new(build.Target.cross("x86_64", "no-such-os", ""))
        \\    unknown.addArtifact(build.Executable.new("app", "app.doxa", "unknown"))
        \\    @print("unknown OS: {build.run(unknown)}\n")
        \\    var c is build.Context.host()
        \\    c.addArtifact(build.Executable.new("first", "missing.doxa", "first"))
        \\    c.addArtifact(build.Executable.new("second", "app.doxa", "second"))
        \\    build.execute(c)
        \\}
        \\
    });

    const failed = try doxa.run(gpa, io, .{ .args = &.{ "run", "build.doxa" }, .cwd = cwd });
    defer failed.deinit(gpa);
    errdefer std.debug.print("stdout:\n{s}\nstderr:\n{s}\n", .{ failed.stdout, failed.stderr });
    try testing.expect(!failed.succeeded());
    try testing.expectStringStartsWith(failed.stdout,
        \\no artifacts: { kind: .Exited, code: 0 }
        \\no OS: { kind: .InvalidInput, res: "MissingOperatingSystem" }
        \\unknown OS: { kind: .Exited, code: 1 }
        \\build exit code: 1
        \\
    );
    for ([_][]const u8{ "second", "second.exe" }) |output| {
        try testing.expectError(error.FileNotFound, tmp.dir.access(io, output, .{}));
    }

    // `DOXA_BIN` is the compiler a build script runs. `doxa run` names itself
    // there, so this runs the script as a program.
    const compiled = try doxa.run(gpa, io, .{ .args = &.{ "compile", "build.doxa", "-o", "script" }, .cwd = cwd });
    defer compiled.deinit(gpa);
    try testing.expect(compiled.succeeded());
    var environ = try testing.environ.createMap(gpa);
    defer environ.deinit();
    try environ.put("DOXA_BIN", "./no-such-doxa");
    const program = try std.fs.path.join(gpa, &.{ cwd, "script" ++ comptime builtin.target.exeFileExt() });
    defer gpa.free(program);
    const unavailable = try process.run(gpa, io, .{ .argv = &.{program}, .cwd = cwd, .environ_map = &environ, .timeout = harness.timeout() });
    defer unavailable.deinit(gpa);
    errdefer std.debug.print("without a compiler:\n{s}\n", .{unavailable.stderr});
    try testing.expect(!unavailable.succeeded());
    try testing.expect(std.mem.indexOf(u8, unavailable.stderr, "Build failed: FileNotFound") != null);
}

/// The fixture's three builds: clean, with `src/lib.doxa` broken, and with it
/// restored. Stops at the first build that misbehaves, whose capture explains
/// the failure.
const Script = struct {
    gpa: std.mem.Allocator,
    io: std.Io,
    doxa: *const harness.Doxa,
    /// Holds the project and one cache per build.
    slot: []const u8,
    dir: std.Io.Dir,
    path: []const u8,
    failure: harness.Failure,
    builds: usize = 0,

    fn run(script: *Script) !harness.Outcome {
        // After a clean build the output is newer than `src/app.doxa`, exactly
        // the state an entry-point-only freshness check treats as current, so
        // breaking `lib.doxa` next reproduces the silent skip.
        {
            const clean = try script.build();
            defer clean.deinit(script.gpa);
            if (!clean.succeeded()) {
                try script.failure.note("the clean build failed", .{});
                return script.failure.outcome(clean);
            }
        }

        const original = try script.dir.readFileAlloc(script.io, "src/lib.doxa", script.gpa, .unlimited);
        defer script.gpa.free(original);
        try script.dir.writeFile(script.io, .{ .sub_path = "src/lib.doxa", .data = broken_lib });
        {
            const broken = try script.build();
            defer broken.deinit(script.gpa);
            if (broken.succeeded()) try script.failure.note("the build with a broken src/lib.doxa succeeded", .{});
            const diagnostic = "Cannot access field on non-struct type string";
            if (std.mem.indexOf(u8, broken.stderr, diagnostic) == null) {
                try script.failure.note("its stderr lacks `{s}`", .{diagnostic});
            }
            const outcome = try script.failure.outcome(broken);
            if (outcome == .fail) return outcome;
        }

        try script.dir.writeFile(script.io, .{ .sub_path = "src/lib.doxa", .data = original });
        const restored = try script.build();
        defer restored.deinit(script.gpa);
        if (!restored.succeeded()) try script.failure.note("the rebuild after restoring src/lib.doxa failed", .{});
        return script.failure.outcome(restored);
    }

    /// Runs the fixture's build script. Each build gets its own cache directory:
    /// `doxa run` links the script itself into `<cache>/build.exe`, and
    /// relinking a binary a previous run just executed intermittently fails on
    /// Windows with "Permission denied" while the old image is still mapped.
    /// The artifact under test, `bin/app`, is shared on purpose: it is the file
    /// whose staleness the case is about.
    fn build(script: *Script) !process.Capture {
        script.builds += 1;
        var flag_buffer: [std.fs.max_path_bytes + 32]u8 = undefined;
        const cache_flag = try std.fmt.bufPrint(&flag_buffer, "--cache-dir={s}{c}cache-{d}", .{ script.slot, std.fs.path.sep, script.builds });
        return script.doxa.run(script.gpa, script.io, .{ .args = &.{ "run", "build.doxa", cache_flag }, .cwd = script.path });
    }
};
