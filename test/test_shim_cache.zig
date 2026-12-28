//! An inline-Zig shim object is keyed by the wrapper the compiler generates,
//! not by the `zig` block's source alone (`plan/inline-zig-structs.md`, step
//! 1). The wrapper also carries what the program's Doxa declarations fix: here
//! an error set's variant order, which maps each Zig error to its discriminant,
//! whether the error crosses as the enum or as a struct holding it. Reordering
//! the enum leaves the block unchanged, so a key over the block alone served
//! the old object, which then reported the wrong variant. Drives the installed
//! binary, so it runs with the program suites (`suites.zig`).

const std = @import("std");
const testing = std.testing;

const harness = @import("harness.zig");

fn source(comptime variants: []const u8) []const u8 {
    return "enum Fail { " ++ variants ++ " }\n" ++
        \\struct Err {
        \\    public kind :: Fail,
        \\    public name :: string,
        \\}
        \\zig Z {
        \\    pub fn pick() DoxaError_Fail!i64 {
        \\        return error.Second;
        \\    }
        \\    fn kindOf(_: anyerror) error{ Second, First } {
        \\        return error.Second;
        \\    }
        \\    pub fn keep() DoxaError_Err!i64 {
        \\        return error.Unlisted;
        \\    }
        \\}
        \\match Z.pick() {
        \\    Fail.First then @print("First\n"),
        \\    Fail.Second then @print("Second\n"),
        \\    else @print("ok\n"),
        \\}
        \\@print("{Z.keep()}\n")
        \\
    ;
}

test "shim cache: reordering an error set's enum builds a new shim" {
    const allocator = testing.allocator;
    const io = testing.io;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();

    var cwd_buffer: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = cwd_buffer[0..try tmp.dir.realPath(io, &cwd_buffer)];

    const slot: harness.Slot = try .claim(allocator, io, "shim-cache");
    defer slot.release(allocator, io);
    const cache_flag = try std.fmt.allocPrint(allocator, "--cache-dir={s}", .{slot.path});
    defer allocator.free(cache_flag);

    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);

    // Both orders compile into one cache, in both sequences, so whichever
    // order the slot already holds from an earlier run, each build follows
    // one built from the other order.
    for ([_][]const u8{ source("First, Second"), source("Second, First"), source("First, Second") }) |program| {
        try tmp.dir.writeFile(io, .{ .sub_path = "probe.doxa", .data = program });
        const capture = try doxa.run(allocator, io, .{
            .args = &.{ "run", "probe.doxa", cache_flag },
            .cwd = cwd,
        });
        defer capture.deinit(allocator);
        if (!capture.succeeded()) {
            std.debug.print("doxa run failed ({any}):\n{s}\n", .{ capture.end, capture.stderr });
            return error.ProbeFailed;
        }
        try testing.expectEqualStrings("Second\n{ kind: .Second, name: \"Unlisted\" }\n", capture.stdout);
    }
}

const importer =
    \\zig Z {
    \\    const engine = @import("engine.zig");
    \\    pub fn value() i64 {
    \\        return engine.value();
    \\    }
    \\}
    \\@print("{Z.value()}\n")
    \\
;

const module_importer =
    \\module Z from "unit.zig"
    \\@print("{Z.value()}\n")
    \\
;

const unit =
    \\const engine = @import("engine.zig");
    \\pub fn value() i64 {
    \\    return engine.value();
    \\}
    \\
;

const engine = "pub const value = @import(\"helper.zig\").value;\n";

fn helper(comptime value: []const u8) []const u8 {
    return "pub fn value() i64 {\n    return " ++ value ++ ";\n}\n";
}

// A unit's imports are built from their files in place, so each file it
// reaches keys the shim: editing a file the imported one imports, with the
// block or the `.zig` module unchanged, must not serve the old object.
test "shim cache: editing a file an inline block's import reaches builds a new shim" {
    try expectRebuilt(importer);
}

test "shim cache: editing a file a .zig module's import reaches builds a new shim" {
    try expectRebuilt(module_importer);
}

/// `program` prints the value `helper.zig` holds, and follows an edit to it.
fn expectRebuilt(program: []const u8) !void {
    const allocator = testing.allocator;
    const io = testing.io;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();

    var cwd_buffer: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = cwd_buffer[0..try tmp.dir.realPath(io, &cwd_buffer)];

    const slot: harness.Slot = try .claim(allocator, io, "shim-cache");
    defer slot.release(allocator, io);
    const cache_flag = try std.fmt.allocPrint(allocator, "--cache-dir={s}", .{slot.path});
    defer allocator.free(cache_flag);

    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);

    try tmp.dir.writeFile(io, .{ .sub_path = "probe.doxa", .data = program });
    try tmp.dir.writeFile(io, .{ .sub_path = "unit.zig", .data = unit });
    try tmp.dir.writeFile(io, .{ .sub_path = "engine.zig", .data = engine });
    inline for (.{ "2", "3", "2" }) |value| {
        try tmp.dir.writeFile(io, .{ .sub_path = "helper.zig", .data = helper(value) });
        const capture = try doxa.run(allocator, io, .{
            .args = &.{ "run", "probe.doxa", cache_flag },
            .cwd = cwd,
        });
        defer capture.deinit(allocator);
        if (!capture.succeeded()) {
            std.debug.print("doxa run failed ({any}):\n{s}\n", .{ capture.end, capture.stderr });
            return error.ProbeFailed;
        }
        const expected = try std.fmt.allocPrint(allocator, "{s}\n", .{value});
        defer allocator.free(expected);
        try testing.expectEqualStrings(expected, capture.stdout);
    }
}
