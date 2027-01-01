//! IR-shape probes. Each compiles a small program through the installed
//! `doxa compile` and asserts on the IR the emitter chose. They drive the
//! binary, so they run with the program suites (`suites.zig`), never in a unit
//! root whose result is cached on its own executable.

const std = @import("std");
const builtin = @import("builtin");
const testing = std.testing;

const harness = @import("harness.zig");
const process = @import("process.zig");

/// Compiles `source` with `opt` and returns the emitted (unoptimized)
/// `<stem>.ll`. The unoptimized artifact is what shows the shape the emitter
/// chose rather than what LLVM made of it, so IR-shape probes assert on this.
/// The IR for `source`, without debug metadata (`--strip`): a shape probe
/// reads the code, and debug info is on by default. The debug-info tests
/// compile with `compileProbe` instead.
fn emitIrFor(
    allocator: std.mem.Allocator,
    tmp: *std.testing.TmpDir,
    source: []const u8,
    opt: []const u8,
) ![]u8 {
    return compileProbe(allocator, tmp, &.{.{ .path = "probe.doxa", .data = source }}, &.{ opt, "--strip" }, "ll");
}

const ProbeFile = struct {
    path: []const u8,
    data: []const u8,
};

/// Writes `files` into `tmp`, compiles its `probe.doxa` through the installed
/// `doxa compile` with `flags`, and returns the emitted `<stem>.<artifact>`
/// (`ll`, or `opt.ll` under `--emit-opt-ir`).
///
/// Every probe compiles into one shared cache, a `probe` `harness.Slot`. A probe
/// reads only its IR, but `doxa compile` still builds and links; sharing the
/// cache builds the program-independent runtime object once per optimizer
/// level rather than once per probe, which was nearly all of a probe's cost.
/// Persisting it across runs is sound (see `harness.Slot`), and the IR is
/// re-emitted on every compile, never served from the cache. The stem is named
/// for what the probe compiles, so distinct probes never share an IR file and a
/// rerun reuses its own program object instead of adding another.
fn compileProbe(
    allocator: std.mem.Allocator,
    tmp: *std.testing.TmpDir,
    files: []const ProbeFile,
    flags: []const []const u8,
    artifact: []const u8,
) ![]u8 {
    return probeArtifact(allocator, tmp, files, flags, artifact, .must_build);
}

/// Whether a probe's compile must succeed. The `.ll` is written before the
/// native build starts, so a target whose build fails later still shows its
/// IR.
const ProbeBuild = enum { must_build, ir_only };

fn probeArtifact(
    allocator: std.mem.Allocator,
    tmp: *std.testing.TmpDir,
    files: []const ProbeFile,
    flags: []const []const u8,
    artifact: []const u8,
    build: ProbeBuild,
) ![]u8 {
    const io = testing.io;
    var hasher = std.hash.Wyhash.init(0);
    for (files) |file| {
        try tmp.dir.writeFile(io, .{ .sub_path = file.path, .data = file.data });
        hashFramed(&hasher, file.path);
        hashFramed(&hasher, file.data);
    }
    for (flags) |flag| hashFramed(&hasher, flag);
    var stem_buffer: [32]u8 = undefined;
    const stem = try std.fmt.bufPrint(&stem_buffer, "probe-{x:0>16}", .{hasher.final()});

    const slot: harness.Slot = try .claim(allocator, io, "probe");
    defer slot.release(allocator, io);
    var cache = try std.Io.Dir.cwd().openDir(io, slot.path, .{});
    defer cache.close(io);
    const cache_flag = try std.fmt.allocPrint(allocator, "--cache-dir={s}", .{slot.path});
    defer allocator.free(cache_flag);

    var cwd_buffer: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = cwd_buffer[0..try tmp.dir.realPath(io, &cwd_buffer)];

    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);
    const args = try std.mem.concat(allocator, []const u8, &.{ &.{ "compile", "probe.doxa", "-o", stem, cache_flag }, flags });
    defer allocator.free(args);

    const capture = try doxa.run(allocator, io, .{ .args = args, .cwd = cwd });
    defer capture.deinit(allocator);
    if (build == .must_build and !capture.succeeded()) {
        std.debug.print("doxa compile failed ({any}):\n{s}\n{s}\n{s}", .{ capture.end, capture.stdout, capture.stderr, capture.stuck });
        return error.ProbeDidNotCompile;
    }

    const ir_name = try std.fmt.allocPrint(allocator, "{s}.{s}", .{ stem, artifact });
    defer allocator.free(ir_name);
    return cache.readFileAlloc(io, ir_name, allocator, .unlimited);
}

fn hashFramed(hasher: *std.hash.Wyhash, bytes: []const u8) void {
    hasher.update(std.mem.asBytes(&@as(u64, bytes.len)));
    hasher.update(bytes);
}

// ---------------------------------------------------------------------------
// Overflow checks: the policy reaches the emitted IR
// ---------------------------------------------------------------------------

/// An `int + int` whose operands arrive as parameters, so neither the sign nor
/// the magnitude is known and the check cannot be discharged.
const uncheckedAddSource =
    \\module std from @std()
    \\function unchecked(a :: int, b :: int) returns int {
    \\    return a + b
    \\}
    \\public entry function main() {
    \\    std.io.println("{unchecked(100, 200)}")
    \\}
;

test "emit: a checked build traps on signed overflow" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const ir_text = try emitIrFor(allocator, &tmp, uncheckedAddSource, "--opt=0");
    defer allocator.free(ir_text);

    try testing.expect(std.mem.indexOf(u8, ir_text, "call { i64, i1 } @llvm.sadd.with.overflow.i64") != null);
    try testing.expect(std.mem.indexOf(u8, ir_text, "call void @doxa_fault(") != null);
    try testing.expect(std.mem.indexOf(u8, ir_text, "ovf.trap.") != null);
    try testing.expect(std.mem.indexOf(u8, ir_text, "ovf.cont.") != null);
}

test "emit: a fast build checks int and byte arithmetic" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    // Overflow faults in every mode: `fast` keeps the int check and checks
    // the byte add and subtract as unsigned.
    const source =
        \\module std from @std()
        \\function sum(a :: int, b :: int) returns int {
        \\    return a + b
        \\}
        \\function byteSum(a :: byte, b :: byte) returns byte {
        \\    return a + b
        \\}
        \\function byteDiff(a :: byte, b :: byte) returns byte {
        \\    return a - b
        \\}
        \\public entry function main() {
        \\    std.io.println("{sum(100, 200)} {byteSum(0x01, 0x02)} {byteDiff(0x03, 0x02)}")
        \\}
    ;
    const ir_text = try emitIrFor(allocator, &tmp, source, "--opt-mode=fast");
    defer allocator.free(ir_text);

    try testing.expect(std.mem.indexOf(u8, ir_text, "call { i64, i1 } @llvm.sadd.with.overflow.i64") != null);
    try testing.expect(std.mem.indexOf(u8, ir_text, "call { i8, i1 } @llvm.uadd.with.overflow.i8") != null);
    try testing.expect(std.mem.indexOf(u8, ir_text, "call { i8, i1 } @llvm.usub.with.overflow.i8") != null);
    try testing.expect(std.mem.indexOf(u8, ir_text, "call void @doxa_fault(") != null);
}

test "emit: a range-proven byte add stays bare in a fast build" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    // Both `% 16` results land in `[0, 15]`, so their sum fits a byte.
    const source =
        \\module std from @std()
        \\function bounded(a :: byte, b :: byte) returns byte {
        \\    return (a % 0x10) + (b % 0x10)
        \\}
        \\public entry function main() {
        \\    std.io.println("{bounded(0x64, 0xC8)}")
        \\}
    ;
    const ir_text = try emitIrFor(allocator, &tmp, source, "--opt-mode=fast");
    defer allocator.free(ir_text);

    try testing.expect(std.mem.indexOf(u8, ir_text, "urem i8") != null);
    try testing.expect(std.mem.indexOf(u8, ir_text, "= add i8") != null);
    try testing.expect(std.mem.indexOf(u8, ir_text, "call { i8, i1 } @llvm.uadd") == null);
    // Nor does `% 16` need its divisor checked.
    try testing.expect(std.mem.indexOf(u8, ir_text, "icmp eq i8") == null);
}

test "emit: wrapping operators lower bare and unchecked" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const source =
        \\module std from @std()
        \\function mix(h :: int, x :: int) returns int {
        \\    return (h +% x) *% 1099511628211
        \\}
        \\function step(a :: byte, b :: byte) returns byte {
        \\    return a -% b
        \\}
        \\public entry function main() {
        \\    std.io.println("{mix(1, 2)} {step(0x01, 0x02)}")
        \\}
    ;
    const ir_text = try emitIrFor(allocator, &tmp, source, "--opt=0");
    defer allocator.free(ir_text);

    try testing.expect(std.mem.indexOf(u8, ir_text, "= add i64") != null);
    try testing.expect(std.mem.indexOf(u8, ir_text, "= mul i64") != null);
    try testing.expect(std.mem.indexOf(u8, ir_text, "= sub i8") != null);
    try testing.expect(std.mem.indexOf(u8, ir_text, "call { i64, i1 } @llvm.s") == null);
    try testing.expect(std.mem.indexOf(u8, ir_text, "call { i8, i1 } @llvm.usub") == null);
}

test "emit: a loop-carried accumulator through a call reaches the bare urem" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    // `sum` is loop-carried and grows by `add(i, ...) >= 1`; `add` is a real
    // call. Without both the loop fixpoint and the callee's return range the
    // dividend's sign is unknown and `% 997` keeps its correction. With them,
    // floored `%` by a positive constant over a non-negative dividend is a
    // single `urem`.
    const source =
        \\module std from @std()
        \\function add(a :: int, b :: int) returns int {
        \\    return a + b
        \\}
        \\function accumulate(iters :: int) returns int {
        \\    var sum is 0
        \\    for i while i < iters do i += 1 {
        \\        const a is add(i, (sum % 997) + 1)
        \\        sum += a
        \\    }
        \\    return sum
        \\}
        \\public entry function main() {
        \\    std.io.println("{accumulate(10)}")
        \\}
    ;
    const ir_text = try emitIrFor(allocator, &tmp, source, "--opt=0");
    defer allocator.free(ir_text);

    try testing.expect(std.mem.indexOf(u8, ir_text, "urem i64") != null);
    // The correction shape is `srem` + sign test; neither may survive. The
    // loop's own bound check is `icmp slt`, so it is not a valid witness.
    try testing.expect(std.mem.indexOf(u8, ir_text, "srem i64") == null);
}

test "emit: bounded operands discharge the check even in a checked build" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    // Both `% 16` results land in `[0, 15]`, so their sum is `[0, 30]` and fits
    // without a check. The fixups below are the only integer arithmetic in the
    // program, so a single surviving `with.overflow` would be the add.
    const source =
        \\module std from @std()
        \\function bounded(a :: int, b :: int) returns int {
        \\    return (a % 16) + (b % 16)
        \\}
        \\public entry function main() {
        \\    std.io.println("{bounded(100, 200)}")
        \\}
    ;
    const ir_text = try emitIrFor(allocator, &tmp, source, "--opt=0");
    defer allocator.free(ir_text);

    // The probe reached codegen: the modulo shape is there.
    const body = functionBody(ir_text, "bounded") orelse return error.FunctionNotEmitted;
    try testing.expect(std.mem.indexOf(u8, body, "urem i64") != null);
    // But the add's range proved it safe, so no check was emitted. Match the
    // *call* form: the module still declares the intrinsic it may have used.
    // Only `bounded` is judged: the standard library it links has checks of
    // its own (`@byte` of an input byte).
    try testing.expect(std.mem.indexOf(u8, body, "call { i64, i1 } @llvm.s") == null);
    try testing.expect(std.mem.indexOf(u8, body, "call void @doxa_fault(") == null);
}

/// How many overflow checks on `int` arithmetic `name`'s body keeps.
fn intChecks(ir_text: []const u8, name: []const u8) !usize {
    const body = functionBody(ir_text, name) orelse return error.FunctionNotEmitted;
    return std.mem.count(u8, body, "call { i64, i1 } @llvm.s");
}

test "emit: a comparison discharges the check where it holds, and only there" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const source =
        \\function up(s :: string) returns int {
        \\    var last is 0
        \\    for i while i < @length(s) do i += 1 {
        \\        if s[i] == "a" then last is i
        \\    }
        \\    return last
        \\}
        \\function upSwapped(first :: int, n :: int) returns int {
        \\    var i is first
        \\    while n > i do i += 1 {}
        \\    return i
        \\}
        \\function down(first :: int, n :: int) returns int {
        \\    var i is first
        \\    while i > n do i -= 1 {}
        \\    return i
        \\}
        \\function otherwise(a :: int, b :: int) returns int {
        \\    if a >= b then return 0
        \\    return a + 1
        \\}
        \\function byteUp(a :: byte, b :: byte) returns byte {
        \\    if a < b then return a + 0x01
        \\    return b
        \\}
        \\function inclusive(first :: int, n :: int) returns int {
        \\    var i is first
        \\    while i <= n do i += 1 {}
        \\    return i
        \\}
        \\function byTwo(first :: int, n :: int) returns int {
        \\    var i is first
        \\    while i < n do i += 2 {}
        \\    return i
        \\}
        \\function stepped(first :: int, n :: int) returns int {
        \\    var i is first
        \\    while i < n do i += 1 {
        \\        i += 1
        \\    }
        \\    return i
        \\}
        \\function after(a :: int, b :: int) returns int {
        \\    var seen is 0
        \\    if a < b then seen is 5
        \\    return (a + 1) // 2 + seen % 2
        \\}
        \\function wrongSide(a :: int, b :: int) returns int {
        \\    if a < b then return 0
        \\    return a + 1
        \\}
        \\function larger(a :: int, b :: int) returns int {
        \\    if a < b then return b + 1
        \\    return 0
        \\}
        \\public entry function main() {
        \\    @print("{up("banana")} {upSwapped(0, 3)} {down(3, 0)} {otherwise(1, 2)} {byteUp(0x01, 0x02)}\n")
        \\    @print("{inclusive(0, 3)} {byTwo(0, 3)} {stepped(0, 3)} {after(1, 2)} {wrongSide(2, 1)} {larger(1, 2)}\n")
        \\}
    ;
    const ir_text = try emitIrFor(allocator, &tmp, source, "--opt=0");
    defer allocator.free(ir_text);

    // `i < x` leaves room for one more whatever `x` is, on either side of the
    // operator, counting down, and as the failed half of `>=`.
    try testing.expectEqual(0, try intChecks(ir_text, "up"));
    try testing.expectEqual(0, try intChecks(ir_text, "upSwapped"));
    try testing.expectEqual(0, try intChecks(ir_text, "down"));
    try testing.expectEqual(0, try intChecks(ir_text, "otherwise"));
    const byte_up = functionBody(ir_text, "byteUp") orelse return error.FunctionNotEmitted;
    try testing.expect(std.mem.indexOf(u8, byte_up, "= add i8") != null);

    // It does not for `<=`, a step of two, or the larger side; nor once the
    // index has moved, the branch has joined, or on the side it is false.
    try testing.expectEqual(1, try intChecks(ir_text, "inclusive"));
    try testing.expectEqual(1, try intChecks(ir_text, "byTwo"));
    try testing.expectEqual(1, try intChecks(ir_text, "stepped"));
    try testing.expect(try intChecks(ir_text, "after") >= 1);
    try testing.expectEqual(1, try intChecks(ir_text, "wrongSide"));
    try testing.expectEqual(1, try intChecks(ir_text, "larger"));
}

const loopCounterSource =
    \\var g is 0
    \\struct Box { public n :: int }
    \\function bothZero(s :: string) returns int {
    \\    var n is 0
    \\    for i while i < @length(s) do i += 1 { n += 1 }
    \\    return n
    \\}
    \\function conditional(s :: string) returns int {
    \\    var n is 0
    \\    for i while i < @length(s) do i += 1 {
    \\        if s[i] == "a" then {
    \\            n += 1
    \\            continue
    \\        }
    \\        if s[i] == "b" then break
    \\    }
    \\    return n
    \\}
    \\function startsAbove(s :: string) returns int {
    \\    var n is 1
    \\    for i while i < @length(s) do i += 1 { n += 1 }
    \\    return n
    \\}
    \\function counterTwice(s :: string) returns int {
    \\    var n is 0
    \\    for i while i < @length(s) do i += 1 { n += 2 }
    \\    return n
    \\}
    \\function bothTwice(s :: string) returns int {
    \\    var n is 0
    \\    for i while i < @length(s) do i +%= 2 { n += 2 }
    \\    return n
    \\}
    \\function counterTwoIndexThree(s :: string) returns int {
    \\    var n is 0
    \\    for i while i < @length(s) do i +%= 3 { n += 2 }
    \\    return n
    \\}
    \\function boundedStep() returns int {
    \\    var n is 0
    \\    for i while i < 300 do i +%= 3 { n += 2 }
    \\    return n
    \\}
    \\function inclusive(s :: string) returns int {
    \\    var n is 0
    \\    for i while i <= @length(s) do i += 1 { n += 1 }
    \\    return n
    \\}
    \\function noCondition(s :: string) returns int {
    \\    var n is 0
    \\    while true {
    \\        n += 1
    \\        if n > @length(s) then break
    \\    }
    \\    return n
    \\}
    \\function unknownStart(first :: int, s :: string) returns int {
    \\    var i is first
    \\    var n is first
    \\    while i < @length(s) do i += 1 { n += 1 }
    \\    return n
    \\}
    \\function innerReset(s :: string) returns int {
    \\    var last is 0
    \\    for i while i < @length(s) do i += 1 {
    \\        var n is 0
    \\        for j while j < 3 do j += 1 { n += 1 }
    \\        last is n
    \\    }
    \\    return last
    \\}
    \\function nestedUnbounded(s :: string) returns int {
    \\    var n is 0
    \\    for i while i < @length(s) do i += 1 {
    \\        for j while j < 3 do j += 1 { n += 1 }
    \\    }
    \\    return n
    \\}
    \\function nestedConstant() returns int {
    \\    var n is 0
    \\    for i while i < 4 do i += 1 {
    \\        for j while j < 3 do j += 1 { n += 1 }
    \\    }
    \\    return n
    \\}
    \\function viaGlobal(s :: string) returns int {
    \\    for i while i < @length(s) do i += 1 { g += 1 }
    \\    return g
    \\}
    \\function viaField(s :: string) returns int {
    \\    var box is $Box { n is 0 }
    \\    for i while i < @length(s) do i += 1 { box.n += 1 }
    \\    return box.n
    \\}
    \\function viaLent(^n :: int, s :: string) returns int {
    \\    for i while i < @length(s) do i += 1 { n += 1 }
    \\    return n
    \\}
    \\function movedBack(s :: string) returns int {
    \\    var n is 0
    \\    var i is 0
    \\    while i < @length(s) do i +%= 1 {
    \\        if s[i] == "a" then i -%= 1
    \\        n += 1
    \\    }
    \\    return n
    \\}
    \\function advances(s :: string) returns int {
    \\    var n is 0
    \\    var i is 0
    \\    while i < @length(s) do i +%= 1 {
    \\        if s[i] == "a" then i -%= 1
    \\        i +%= 2
    \\        n += 1
    \\    }
    \\    return n
    \\}
    \\function countdown(s :: string) returns int {
    \\    var n is 0
    \\    var i is @length(s) - 1
    \\    while i >= 0 do i -= 1 { n += 1 }
    \\    return n
    \\}
    \\public entry function main() {
    \\    var x is 0
    \\    @print("{boundedStep()}\n")
    \\    @print("{bothZero("ab")} {conditional("ab")} {startsAbove("ab")} {counterTwice("ab")} {bothTwice("ab")} {counterTwoIndexThree("ab")} {inclusive("ab")} {noCondition("ab")} {unknownStart(0, "ab")} {innerReset("ab")} {nestedUnbounded("ab")} {nestedConstant()} {viaGlobal("ab")} {viaField("ab")} {viaLent(^x, "ab")} {movedBack("ab")} {advances("ab")} {countdown("ab")}\n")
    \\}
;

test "emit: loop counters drop a counter's check only when the iteration bound fits it" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const ir_text = try emitIrFor(allocator, &tmp, loopCounterSource, "--opt=0");
    defer allocator.free(ir_text);

    // Rows the analysis proves: same start and step, conditional increments
    // that continue or break, a slower counter than the index, a reset inner
    // loop, and nested constant limits whose product fits.
    try testing.expectEqual(0, try intChecks(ir_text, "bothZero"));
    try testing.expectEqual(0, try intChecks(ir_text, "conditional"));
    try testing.expectEqual(0, try intChecks(ir_text, "boundedStep"));
    try testing.expectEqual(0, try intChecks(ir_text, "innerReset"));
    try testing.expectEqual(0, try intChecks(ir_text, "nestedConstant"));

    // Unlike i < 300, i < length alone cannot rule out wrapping on a
    // multi-unit step. The index could then allow many more iterations.
    try testing.expectEqual(1, try intChecks(ir_text, "counterTwoIndexThree"));
    try testing.expectEqual(1, try intChecks(ir_text, "advances"));

    // Rows it does not: a counter above the index, one that rises faster, one
    // whose last step can overflow, inclusive or absent loop bounds, an
    // unknown start, an unbounded nested product, and a variable that is not
    // an SSA loop counter.
    try testing.expectEqual(1, try intChecks(ir_text, "startsAbove"));
    try testing.expectEqual(1, try intChecks(ir_text, "counterTwice"));
    try testing.expectEqual(1, try intChecks(ir_text, "bothTwice"));
    try testing.expectEqual(2, try intChecks(ir_text, "inclusive"));
    try testing.expectEqual(1, try intChecks(ir_text, "noCondition"));
    try testing.expectEqual(1, try intChecks(ir_text, "unknownStart"));
    try testing.expectEqual(1, try intChecks(ir_text, "nestedUnbounded"));
    try testing.expectEqual(1, try intChecks(ir_text, "viaGlobal"));
    try testing.expectEqual(1, try intChecks(ir_text, "viaField"));
    try testing.expectEqual(1, try intChecks(ir_text, "viaLent"));
    try testing.expectEqual(1, try intChecks(ir_text, "movedBack"));
    try testing.expectEqual(1, try intChecks(ir_text, "countdown"));
}

const stringCounterSource =
    \\function dynamic(text :: string, first :: int) returns int {
    \\    var n is first
    \\    var s is text
    \\    while @length(s) > 0 {
    \\        const c is @pop(s)
    \\        if c == "a" then n += 1
    \\    }
    \\    return n
    \\}
    \\function twice(text :: string, first :: int) returns int {
    \\    var n is first
    \\    var s is text
    \\    while @length(s) != 0 {
    \\        const c is @pop(s)
    \\        if c == "x" then n += 1
    \\    }
    \\    var t is text
    \\    while 0 < @length(t) {
    \\        const c is @pop(t)
    \\        if c == "a" then n -= 1
    \\    }
    \\    return n
    \\}
    \\function fromZero(text :: string) returns int {
    \\    var n is 0
    \\    var s is text
    \\    while @length(s) > 0 {
    \\        const c is @pop(s)
    \\        if c == "a" then n += 1
    \\    }
    \\    return n
    \\}
    \\function literal() returns int {
    \\    var n is 9223372036854775804
    \\    var s is "abc"
    \\    while @length(s) > 0 {
    \\        @pop(s)
    \\        n += 1
    \\    }
    \\    return n
    \\}
    \\function slice(text :: string, first :: int) returns int {
    \\    var n is first
    \\    var s is text
    \\    while @length(s) > 0 {
    \\        s is @slice(s, 0, @length(s) - 1)
    \\        n += 1
    \\    }
    \\    return n
    \\}
    \\function refill(text :: string, first :: int) returns int {
    \\    var n is first
    \\    var s is text
    \\    while @length(s) > 0 {
    \\        const c is @pop(s)
    \\        if c == "a" then @push(s, "b")
    \\        n += 1
    \\    }
    \\    return n
    \\}
    \\function skip(text :: string, first :: int) returns int {
    \\    var n is first
    \\    var s is text
    \\    while @length(s) > 0 {
    \\        if n != 0 then @pop(s)
    \\        n += 1
    \\    }
    \\    return n
    \\}
    \\function stride(text :: string, first :: int) returns int {
    \\    var n is first
    \\    var s is text
    \\    while @length(s) > 0 {
    \\        @pop(s)
    \\        n += 1
    \\        n += 1
    \\    }
    \\    return n
    \\}
    \\function borrowed(^s :: string, first :: int) returns int {
    \\    var n is first
    \\    while @length(s) > 0 {
    \\        @pop(s)
    \\        n += 1
    \\    }
    \\    return n
    \\}
    \\public entry function main() {
    \\    var s is "a"
    \\    @print("{dynamic(s, 0)} {twice(s, 0)} {fromZero(s)} {literal()} {slice(s, 0)} {refill(s, 0)} {skip(s, 0)} {stride(s, 0)} {borrowed(^s, 0)}\n")
    \\}
;

test "emit: decreasing string lengths bound counters or guard a checked fallback" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;
    const text = try emitIrFor(allocator, &tmp, stringCounterSource, "--opt=0");
    defer allocator.free(text);

    const up = "sub i64 9223372036854775807, ";
    const down = "add i64 -9223372036854775808, ";
    // The guard is outside both copies. Only the slow copy can fault.
    const dynamic = functionBody(text, "dynamic") orelse return error.FunctionNotEmitted;
    try testing.expectEqual(1, std.mem.count(u8, dynamic, up));
    // The popped byte is compared as one, with no look at its length.
    try testing.expectEqual(2, std.mem.count(u8, dynamic, ", 97\n"));
    try testing.expect(std.mem.indexOf(u8, dynamic, ".streq.") == null);
    try testing.expectEqual(1, try intChecks(text, "dynamic"));
    const twice = functionBody(text, "twice") orelse return error.FunctionNotEmitted;
    try expectContains(twice, up);
    try expectContains(twice, down);
    try testing.expectEqual(2, try intChecks(text, "twice"));
    try expectContains(functionBody(text, "slice") orelse return error.FunctionNotEmitted, up);
    // A zero start needs only length <= maxInt. A literal gives a tighter bound.
    for ([_][]const u8{ "fromZero", "literal" }) |name| {
        const body = functionBody(text, name) orelse return error.FunctionNotEmitted;
        try testing.expect(std.mem.indexOf(u8, body, up) == null);
        try testing.expectEqual(0, try intChecks(text, name));
    }
    // Replenishment, skipped pops, multiple steps and loans cannot use this proof.
    for ([_][]const u8{ "refill", "skip", "stride", "borrowed" }) |name| {
        const body = functionBody(text, name) orelse return error.FunctionNotEmitted;
        try testing.expect(std.mem.indexOf(u8, body, up) == null);
        try testing.expect(try intChecks(text, name) > 0);
    }

    const instrumented = try compileProbe(allocator, &tmp, &.{.{ .path = "probe.doxa", .data = stringCounterSource }}, &.{ "--opt=0", "--strip", "--instrument=lines" }, "ll");
    defer allocator.free(instrumented);
    const counted = functionBody(instrumented, "dynamic") orelse return error.FunctionNotEmitted;
    try testing.expect(std.mem.indexOf(u8, counted, up) == null);
    try testing.expectEqual(1, try intChecks(instrumented, "dynamic"));
}

// ---------------------------------------------------------------------------
// Floored arithmetic: the emitter reaches the shape the plan chose
// ---------------------------------------------------------------------------

// The dividend must be something the generator cannot constant-fold. Two
// literals are folded away before codegen ever sees them, so each probe below
// hides the dividend inside an arithmetic expression over a loop induction
// variable: the operation survives into the HIR with the divisor still
// arriving as a `Const` instruction, which is exactly the operand pair
// `planModulo` reads.

/// A program whose dividend is a loop induction variable, so the expression
/// reaches codegen while the divisor stays a compile-time constant.
fn loopSource(allocator: std.mem.Allocator, expr: []const u8) ![]u8 {
    return std.fmt.allocPrint(allocator,
        \\module std from @std()
        \\public entry function main() {{
        \\    var total is 0
        \\    for i while i < 10 do i += 1 {{
        \\        total is total + ({s})
        \\    }}
        \\    std.io.println("{{total}}")
        \\}}
    , .{expr});
}

/// Counts the floored-arithmetic fixups in some emitted IR.
///
/// The correction always materialises as a `select i1 ..., i64 ..., i64 0` —
/// picking the divisor or a zero — so that line is the signature. Matching on
/// it rather than on `icmp slt` avoids catching a loop's own bound check,
/// which has the same opcode with a register second operand.
fn correctionCount(ir_text: []const u8) usize {
    var count: usize = 0;
    var lines = std.mem.splitScalar(u8, ir_text, '\n');
    while (lines.next()) |line| {
        if (std.mem.indexOf(u8, line, "select i1 ") != null and
            std.mem.indexOf(u8, line, ", i64 0") != null)
        {
            count += 1;
        }
    }
    return count;
}

test "emit: a power-of-two constant divisor lowers modulo to a single urem" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    // 65536 divides 2^64, so the bit-pattern remainder *is* the magnitude
    // remainder and the shape needs no fact at all about the dividend — which
    // is why it also covers the loop induction variable here, whose range this
    // walk deliberately refuses to derive.
    const source = try loopSource(allocator, "i % 65536");
    defer allocator.free(source);
    const ir_text = try emitIrFor(allocator, &tmp, source, "--opt=0");
    defer allocator.free(ir_text);
    // The program calls into `std`, whose own code is not under test.
    const body = functionBody(ir_text, "main") orelse return error.FunctionNotEmitted;

    try testing.expect(std.mem.indexOf(u8, body, "urem i64") != null);
    // No sign correction may survive, and the truncating remainder must be gone
    // entirely.
    try testing.expectEqual(@as(usize, 0), correctionCount(body));
    try testing.expect(std.mem.indexOf(u8, body, "srem") == null);
}

test "emit: a general constant divisor keeps the remainder but drops the xor" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    // 997 does *not* divide 2^64, so `urem` would be wrong for a dividend of
    // unknown sign and the signed remainder has to stay. What the constant
    // still buys is the settled divisor sign: the sign-difference `xor`
    // disappears, leaving the dividend's own sign test.
    // The dividend's sign is unknown: `i - 5` ranges below zero.
    const source = try loopSource(allocator, "(i - 5) % 997");
    defer allocator.free(source);
    const ir_text = try emitIrFor(allocator, &tmp, source, "--opt=0");
    defer allocator.free(ir_text);
    // The program calls into `std`, whose own code is not under test.
    const body = functionBody(ir_text, "main") orelse return error.FunctionNotEmitted;

    try testing.expect(std.mem.indexOf(u8, body, "srem i64") != null);
    try testing.expectEqual(@as(usize, 1), correctionCount(body));
    try testing.expect(std.mem.indexOf(u8, body, "icmp slt i64") != null);
    try testing.expect(std.mem.indexOf(u8, body, "xor i64") == null);
    try testing.expect(std.mem.indexOf(u8, body, "urem") == null);
}

test "emit: a power-of-two constant divisor lowers floored division to a shift" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const source = try loopSource(allocator, "i // 1024");
    defer allocator.free(source);
    const ir_text = try emitIrFor(allocator, &tmp, source, "--opt=0");
    defer allocator.free(ir_text);
    // The program calls into `std`, whose own code is not under test.
    const body = functionBody(ir_text, "main") orelse return error.FunctionNotEmitted;

    try testing.expect(std.mem.indexOf(u8, body, "urem i64") != null);
    try testing.expect(std.mem.indexOf(u8, body, "ashr i64") != null);
    try testing.expectEqual(@as(usize, 0), correctionCount(body));
    try testing.expect(std.mem.indexOf(u8, body, "sdiv") == null);
    try testing.expect(std.mem.indexOf(u8, body, "srem") == null);
}

test "emit: an unconstrained divisor keeps the sign correction" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    // The divisor arrives as a parameter, so nothing is known about either
    // operand and the general shape must survive — including the
    // sign-difference `xor`, which a non-negative dividend alone could not
    // replace.
    const source =
        \\module std from @std()
        \\function floor_mod(a :: int, b :: int) returns int {
        \\    return a % b
        \\}
        \\public entry function main() {
        \\    std.io.println("{floor_mod(12345, 997)}")
        \\}
    ;
    const ir_text = try emitIrFor(allocator, &tmp, source, "--opt=0");
    defer allocator.free(ir_text);

    try testing.expect(std.mem.indexOf(u8, ir_text, "srem i64") != null);
    try testing.expect(std.mem.indexOf(u8, ir_text, "xor i64") != null);
    try testing.expect(std.mem.indexOf(u8, ir_text, "icmp slt i64") != null);
}

test "emit: a constant reached through a binding is still a constant" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    // Here the divisor is named by a `const` rather than written as a literal,
    // so the range reaches the operation by variable reference instead. A
    // single-assignment binding records the initializer's exact value, so the
    // cheap shape must still be selected.
    const source =
        \\module std from @std()
        \\public entry function main() {
        \\    const d is 65536
        \\    var total is 0
        \\    for i while i < 10 do i += 1 {
        \\        const m is i * 3 + 1
        \\        total is total + (m % d)
        \\    }
        \\    std.io.println("{total}")
        \\}
    ;
    const ir_text = try emitIrFor(allocator, &tmp, source, "--opt=0");
    defer allocator.free(ir_text);

    try testing.expect(std.mem.indexOf(u8, ir_text, "urem i64") != null);
    try testing.expect(std.mem.indexOf(u8, ir_text, "srem") == null);
}

// ---------------------------------------------------------------------------
// Descriptor skip
// ---------------------------------------------------------------------------

// A scalar-only struct that is never
// reflected and never crosses a container or function boundary is
// descriptor-free. It is allocated as its bare words, with no header naming a
// descriptor (`doxa_struct_new`), and a store that crosses a scope boundary
// clones with the typed scalar word copy rather than walking a descriptor. Both directions are asserted
// here because `test/misc/descriptor_skip.doxa`'s struct is disqualified from
// the skip predicate (it is reflected *and* a dynamic-array element), so the
// shipped clone path was previously unexercised.

/// A scalar struct made in a loop and kept by an array outside it: `@push(bs, a)`
/// must clone it into the array's arena — through the typed path, since `Q`
/// needs no descriptor. One that nothing keeps is in the frame, and needs
/// neither (`structs: a small one nothing keeps is not allocated`).
const descriptorFreeSource =
    \\struct Q {
    \\    public x :: int,
    \\    public y :: int,
    \\}
    \\public entry function main() {
    \\    var bs is [$Q { x is 0, y is 0 }]
    \\    for i while i < 3 do i += 1 {
    \\        const a is $Q { x is i, y is i + 1 }
    \\        @push(bs, a)
    \\    }
    \\    @print("{bs[0].x} {bs[0].y}\n")
    \\}
;

test "descriptor skip: a kept scalar struct clones with the typed word copy" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const ir_text = try emitIrFor(allocator, &tmp, descriptorFreeSource, "--opt=0");
    defer allocator.free(ir_text);

    // The scope-crossing store is the typed clone, decided statically, not
    // the descriptor walk or a runtime rehome.
    try testing.expect(std.mem.indexOf(u8, ir_text, "call ptr @doxa_struct_clone_scalar(") != null);
    // Construction gives it no header, and no copy reads one.
    try testing.expect(std.mem.indexOf(u8, ir_text, "call ptr @doxa_struct_new(") == null);
    try testing.expect(std.mem.indexOf(u8, ir_text, "call ptr @doxa_struct_rehome") == null);
    try testing.expect(std.mem.indexOf(u8, ir_text, "call ptr @doxa_struct_clone(") == null);
}

test "structs: a store over a row of scalars allocates nothing" {
    const allocator = testing.allocator;
    // The one allocation is the array literal's own row. A second would stay
    // in the array's arena for every store.
    inline for (.{ "bs[0] is $Q { x is i, y is i + 1 }", "bs[0] is bs[1 - 1]" }) |store| {
        var tmp = testing.tmpDir(.{});
        defer tmp.cleanup();
        const ir_text = try emitIrFor(allocator, &tmp,
            \\struct Q {
            \\    public x :: int,
            \\    public y :: int,
            \\}
            \\public entry function main() {
            \\    var bs is [$Q { x is 0, y is 0 }]
            \\    for i while i < 3 do i += 1 {
            \\
        ++ "        " ++ store ++ "\n    }\n    @print(\"{bs[0].x} {bs[0].y}\\n\")\n}\n", "--opt=0");
        defer allocator.free(ir_text);
        try testing.expectEqual(@as(usize, 1), std.mem.count(u8, ir_text, "call ptr @doxa_scope_alloc("));
        try testing.expect(std.mem.indexOf(u8, ir_text, "call ptr @doxa_struct_") == null);
    }
}

const destructureSource =
    \\struct N { public xs :: int[], public n :: int, }
    \\function reads(v :: N) returns int {
    \\    return match v { N { xs, n } then xs[0] + n, else 0 }
    \\}
    \\function writes(^v :: N) returns int {
    \\    match v {
    \\        N { xs } then {
    \\            v.xs[0] is 9
    \\            return xs[0]
    \\        },
    \\        else return 0,
    \\    }
    \\}
    \\public entry function main() {
    \\    var v is $N { xs is [1], n is 2 }
    \\    @print("{reads(v)} {writes(^v)}\n")
    \\}
;

test "match: a destructured field is copied only where the arm could tell" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;
    const ir_text = try emitIrFor(allocator, &tmp, destructureSource, "--opt=0");
    defer allocator.free(ir_text);
    const reads = functionBody(ir_text, "reads") orelse return error.FunctionNotEmitted;
    try testing.expect(std.mem.indexOf(u8, reads, "@doxa_array_clone") == null);
    const writes = functionBody(ir_text, "writes") orelse return error.FunctionNotEmitted;
    try testing.expect(std.mem.indexOf(u8, writes, "@doxa_array_clone") != null);
}

const overwriteSource =
    \\struct P { public x :: int, public y :: int, }
    \\struct N { public name :: string, public p :: P, public u :: int | string, }
    \\function row(^rows :: N[], n :: int) { rows[0] is $N { name is "b", p is $P { x is n, y is n }, u is n } }
    \\function rowOfRow(^rows :: N[]) { rows[0] is rows[1] }
    \\function nested(^rows :: N[], n :: int) { rows[0].p is $P { x is n, y is n } }
    \\function member(^rows :: N[], n :: int) { rows[0].u is n }
    \\function element(^rows :: N[], n :: int) {
    \\    each r in ^rows { r is $N { name is "c", p is $P { x is n, y is n }, u is n } }
    \\}
    \\public entry function main() {
    \\    var rows is [$N { name is "a", p is $P { x is 0, y is 0 }, u is 0 }, $N { name is "z", p is $P { x is 0, y is 0 }, u is 0 }]
    \\    row(^rows, 1)
    \\    rowOfRow(^rows)
    \\    nested(^rows, 2)
    \\    member(^rows, 3)
    \\    element(^rows, 4)
    \\    @print("{rows[0].name} {rows[0].p.x}\n")
    \\}
;

test "structs: a store over a struct with heap fields allocates no struct and no cell" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;
    const ir_text = try emitIrFor(allocator, &tmp, overwriteSource, "--opt=0");
    defer allocator.free(ir_text);
    for ([_][]const u8{ "row", "rowOfRow", "nested", "member", "element" }) |name| {
        const body = functionBody(ir_text, name) orelse return error.FunctionNotEmitted;
        try testing.expect(std.mem.indexOf(u8, body, "@doxa_scope_alloc(") == null);
        try testing.expect(std.mem.indexOf(u8, body, "@doxa_struct_") == null);
    }
}

/// The counter-case: a struct that reaches `@string` must keep its descriptor,
/// because reflection walks the registry.
const reflectedSource =
    \\struct R {
    \\    public x :: int,
    \\    public y :: int,
    \\}
    \\public entry function main() {
    \\    const rs is [$R { x is 7, y is 8 }]
    \\    @print(@string(rs[0]) + "\n")
    \\}
;

test "descriptor skip: a reflected struct keeps its descriptor" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const ir_text = try emitIrFor(allocator, &tmp, reflectedSource, "--opt=0");
    defer allocator.free(ir_text);

    // It is allocated behind its header, which names the descriptor.
    try testing.expect(std.mem.indexOf(u8, ir_text, "call ptr @doxa_struct_new(") != null);
    try testing.expect(std.mem.indexOf(u8, ir_text, "doxa_struct_register") == null);
}

// ---------------------------------------------------------------------------
// Target tuning
// ---------------------------------------------------------------------------

// The emitted module pins `"tune-cpu"="generic"` on every function. Clang's C
// frontend does this when only the CPU model is given (`-mcpu=native` selects
// features, not `-mtune`); without it the `.ll` backend path inherits the
// native tune model, whose loop unroller picks a pathological unroll for some
// serial loops (the `call` benchmark's `%997` carry chain). This is a tuning
// parity guard, not a correctness one: dropping the attribute silently
// re-introduces the confound.
const probe =
    \\module std from @std()
    \\function leaf(a :: int, b :: int) returns int {
    \\    return a + b
    \\}
    \\public entry function main() {
    \\    std.io.println("{leaf(1, 2)}")
    \\}
;

// Scope elision judges what a function allocates, not what it handles: a
// function that only reads a heap parameter it was handed drops its scope
// arena, while one that mutates the parameter (and so snapshots it into its
// own arena on entry) keeps it.
const heapReaderSource =
    \\struct Board {
    \\    public cells :: int[],
    \\}
    \\function spaceAt(b :: Board, i :: int) returns int {
    \\    return b.cells[i]
    \\}
    \\function isFlankedBy(b :: Board, i :: int) returns int {
    \\    return spaceAt(b, i - 1) + spaceAt(b, i + 1)
    \\}
    \\function marked(b :: Board, i :: int) returns int {
    \\    b.cells[i] is 9
    \\    return b.cells[i]
    \\}
    \\public entry function main() {
    \\    const b is $Board { cells is [1, 2, 3] }
    \\    @print("{isFlankedBy(b, 1)} {marked(b, 0)}\n")
    \\}
;

/// The body of the function whose link name ends in `$<name>`. LLVM quotes
/// such a name in the IR it writes (`opt.ll`).
fn functionBody(ir_text: []const u8, name: []const u8) ?[]const u8 {
    var lines = std.mem.splitScalar(u8, ir_text, '\n');
    while (lines.next()) |line| {
        if (!std.mem.startsWith(u8, line, "define ")) continue;
        const open = std.mem.indexOfScalar(u8, line, '(') orelse continue;
        const head = std.mem.trimEnd(u8, line[0..open], "\"");
        if (!std.mem.endsWith(u8, head, name) or head.len <= name.len or head[head.len - name.len - 1] != '$') continue;
        const start = lines.index orelse return null;
        const end = std.mem.indexOfPos(u8, ir_text, start, "\n}\n") orelse return null;
        return ir_text[start..end];
    }
    return null;
}

test "scope elision: a function that only reads a heap parameter drops its scope" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const ir_text = try emitIrFor(allocator, &tmp, heapReaderSource, "--opt=0");
    defer allocator.free(ir_text);

    for ([_][]const u8{ "spaceAt", "isFlankedBy" }) |name| {
        const body = functionBody(ir_text, name) orelse return error.FunctionNotEmitted;
        try testing.expect(std.mem.indexOf(u8, body, "@doxa_scope_enter") == null);
    }
    const mutator = functionBody(ir_text, "marked") orelse return error.FunctionNotEmitted;
    try testing.expect(std.mem.indexOf(u8, mutator, "@doxa_scope_enter") != null);
}

// A method takes its receiver as a value, so lending one allocates nothing:
// a read-only method, a function calling it on a parameter, and a method
// calling it on a field all drop their scopes. A field store places its value
// in the receiver's own arena, so it needs no scope either; a method that
// builds a value of its own keeps its scope.
const methodReaderSource =
    \\struct Board {
    \\    public cells :: int[],
    \\    public label :: string,
    \\    public method spaceAt(i :: int) returns int {
    \\        return this.cells[i]
    \\    }
    \\    public method rename(name :: string) returns int {
    \\        this.label is name
    \\        return 0
    \\    }
    \\    public method shout() returns int {
    \\        const loud is this.label + "!"
    \\        return @length(loud)
    \\    }
    \\}
    \\struct Game {
    \\    public board :: Board,
    \\    public method evaluate() returns int {
    \\        return this.board.spaceAt(0) + this.board.spaceAt(1)
    \\    }
    \\    public method relabel() returns int {
    \\        return this.board.rename("b")
    \\    }
    \\}
    \\function isFlankedBy(b :: Board, i :: int) returns tetra {
    \\    return b.spaceAt(i - 1) == b.spaceAt(i + 1)
    \\}
    \\public entry function main() {
    \\    var g is $Game { board is $Board { cells is [1, 2, 1], label is "a" } }
    \\    @print("{isFlankedBy(g.board, 1)} {g.evaluate()} {g.relabel()} {g.board.shout()}\\n")
    \\}
;

test "scope elision: a method and every caller lending it a receiver drop their scopes unless they allocate" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const ir_text = try emitIrFor(allocator, &tmp, methodReaderSource, "--opt=0");
    defer allocator.free(ir_text);

    for ([_][]const u8{ "spaceAt", "isFlankedBy", "evaluate", "rename", "relabel" }) |name| {
        const body = functionBody(ir_text, name) orelse return error.FunctionNotEmitted;
        try testing.expect(std.mem.indexOf(u8, body, "@doxa_scope_enter") == null);
    }
    const builder = functionBody(ir_text, "shout") orelse return error.FunctionNotEmitted;
    try testing.expect(std.mem.indexOf(u8, builder, "@doxa_scope_enter") != null);
}

// `return g(x)` makes the result in the caller's arena, and so does a literal
// returned as a member of a union: a function that does only that opens no
// scope, and copies nothing but the text it was lent. One that makes something
// else as well keeps its scope and copies the result out of it.
const returnedCallSource =
    \\enum Kind { Other }
    \\struct Err { public kind :: Kind, public res :: string }
    \\zig Z {
    \\    pub fn name(n: i64) DoxaError_Err![]const u8 {
    \\        return if (n < 0) error.Negative else "zig";
    \\    }
    \\}
    \\function text(n :: int) returns string { return "text {n}" }
    \\function passes(n :: int) returns string { return text(n) }
    \\function widens(n :: int) returns string | Err { return passes(n) }
    \\function calls(n :: int) returns string | Err { return Z.name(n) }
    \\function fails(name :: string) returns int | Err {
    \\    if name == "" then { return 0 }
    \\    return $Err { kind is Kind.Other, res is "{name}" }
    \\}
    \\function seeks(n :: int) returns string | Err {
    \\    for i while i < 9 do i += 1 {
    \\        if i == n then return passes(i)
    \\    }
    \\    return calls(n)
    \\}
    \\function echo(s :: string) returns string { return s }
    \\function lends(n :: int) returns string { return echo("made {n}") }
    \\public entry function main() {
    \\    @print("{widens(1)} {calls(-1)} {fails("no")} {seeks(3)} {lends(2)}\\n")
    \\}
;

test "scope elision: a function that only returns a call's result or a literal drops its scope" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const ir_text = try emitIrFor(allocator, &tmp, returnedCallSource, "--opt=0");
    defer allocator.free(ir_text);

    for ([_][]const u8{ "passes", "widens", "calls", "fails", "seeks" }) |name| {
        const body = functionBody(ir_text, name) orelse return error.FunctionNotEmitted;
        try testing.expect(std.mem.indexOf(u8, body, "@doxa_scope_enter") == null);
        try testing.expect(std.mem.indexOf(u8, body, "@doxa_clone_doxa_value") == null);
        const copies: usize = if (std.mem.eql(u8, name, "fails")) 1 else 0;
        try testing.expectEqual(copies, std.mem.count(u8, body, "call void @doxa_str_clone("));
    }
    const lends = functionBody(ir_text, "lends") orelse return error.FunctionNotEmitted;
    try testing.expect(std.mem.indexOf(u8, lends, "@doxa_scope_enter") != null);
}

// An empty literal lent to a function that only reads it is a constant, so
// making one opens nothing either. One lent to a function that changes its
// parameter is an array of the caller's own.
const emptyArgumentSource =
    \\function total(xs :: float[]) returns float {
    \\    var t is 0.0
    \\    each x in xs { t += x }
    \\    return t
    \\}
    \\function changes(xs :: float[]) returns int {
    \\    @push(xs, 1.0)
    \\    return @length(xs)
    \\}
    \\function reading() returns float { return total([]) }
    \\function changing() returns int { return changes([]) }
    \\public entry function main() {
    \\    @print("{reading()} {changing()}\\n")
    \\}
;

test "scope elision: an empty array argument that is only read makes nothing" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const ir_text = try emitIrFor(allocator, &tmp, emptyArgumentSource, "--opt=0");
    defer allocator.free(ir_text);

    const reading = functionBody(ir_text, "reading") orelse return error.FunctionNotEmitted;
    try expectContains(reading, "ptr @.doxa.empty.8.2.0)");
    for ([_][]const u8{ "@doxa_scope_enter", "@doxa_array_new" }) |call| try testing.expect(std.mem.indexOf(u8, reading, call) == null);
    // `changes` copies what it is lent, so what it is lent is only read too.
    const changes = functionBody(ir_text, "changes") orelse return error.FunctionNotEmitted;
    try expectContains(changes, "@doxa_array_clone(");
}

// A by-value heap parameter is copied on entry only when analysis records a
// write through it (`analysis/semantic/effects.zig`): a read-only body binds
// the caller's value, one that writes through it, directly or by calling a
// method that writes its receiver through a helper, owns a copy.
const paramWriteSource =
    \\struct C {
    \\    public n :: int,
    \\    public method get() returns int { return this.n }
    \\    public method bump() { this.n += 1 }
    \\    public method bumpTwice() {
    \\        this.bump()
    \\        this.bump()
    \\    }
    \\}
    \\function reads(c :: C, a :: int[]) returns int {
    \\    return c.get() + a[0] + @length(a)
    \\}
    \\function writesThroughHelper(c :: C) returns int {
    \\    c.bumpTwice()
    \\    return c.n
    \\}
    \\function pushes(a :: int[]) returns int {
    \\    @push(a, 1)
    \\    return @length(a)
    \\}
    \\public entry function main() {
    \\    const c is $C { n is 1 }
    \\    const a is [1, 2]
    \\    @print("{reads(c, a)} {writesThroughHelper(c)} {pushes(a)}\n")
    \\}
;

test "param effects: a read-only heap parameter is not copied, a written one is" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const ir_text = try emitIrFor(allocator, &tmp, paramWriteSource, "--opt=0");
    defer allocator.free(ir_text);

    // A copy of a `C` is one word in the frame.
    const reader = functionBody(ir_text, "reads") orelse return error.FunctionNotEmitted;
    try testing.expect(std.mem.indexOf(u8, reader, "_clone") == null);
    try testing.expect(std.mem.indexOf(u8, reader, "alloca [1 x i64]") == null);
    const helper = functionBody(ir_text, "writesThroughHelper") orelse return error.FunctionNotEmitted;
    try testing.expectEqual(@as(usize, 1), std.mem.count(u8, helper, "alloca [1 x i64]"));
    const pusher = functionBody(ir_text, "pushes") orelse return error.FunctionNotEmitted;
    try testing.expect(std.mem.indexOf(u8, pusher, "@doxa_array_clone") != null);
}

// An argument the callee only reads, in a call that writes something else, is
// not copied, by the callee or by the call. Only a call that may write what
// the argument is copies it (`effects.hand`).
const paramLoanSource =
    \\struct Log {
    \\    public total :: int,
    \\    public seen :: int[],
    \\    public names :: string[],
    \\    public method add(xs :: int[]) { this.total += xs[0] }
    \\    public method addSeen() { this.add(this.seen) }
    \\    public method note(names :: string[]) {
    \\        const first is names[0]
    \\        @push(this.seen, @length(first))
    \\    }
    \\}
    \\var events is [5, 6]
    \\var limits is [3, 4]
    \\function record(n :: int) { @push(events, n) }
    \\function reads(^log :: Log, xs :: int[]) {
    \\    record(xs[0])
    \\    @push(log.seen, xs[1])
    \\}
    \\function relays(^log :: Log, xs :: int[]) { reads(^log, xs) }
    \\function apart(n :: int) returns int {
    \\    var log is $Log { total is 0, seen is [n, n], names is ["a"] }
    \\    const xs is [n, n]
    \\    relays(^log, xs)
    \\    relays(^log, limits)
    \\    log.add(xs)
    \\    log.note(["b"])
    \\    return log.total
    \\}
    \\function behindLoan(^log :: Log, ^other :: Log) { reads(^log, other.seen) }
    \\function sameLocal(n :: int) returns int {
    \\    var log is $Log { total is 0, seen is [n, n], names is ["a"] }
    \\    relays(^log, log.seen)
    \\    return log.total
    \\}
    \\function sameGlobal(^log :: Log) { reads(^log, events) }
    \\public entry function main() {
    \\    var log is $Log { total is 0, seen is [1, 2], names is ["a"] }
    \\    var other is $Log { total is 0, seen is [1, 2], names is ["a"] }
    \\    log.addSeen()
    \\    behindLoan(^log, ^other)
    \\    sameGlobal(^log)
    \\    @print("{apart(1)} {sameLocal(2)} {log.total}\n")
    \\}
;

test "param effects: an argument is copied by a call that can write it, and by no other" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const ir_text = try emitIrFor(allocator, &tmp, paramLoanSource, "--opt=0");
    defer allocator.free(ir_text);

    const Expected = struct { name: []const u8, copies: usize };
    for ([_]Expected{
        .{ .name = "reads", .copies = 0 },
        .{ .name = "relays", .copies = 0 },
        .{ .name = "add", .copies = 0 },
        .{ .name = "note", .copies = 0 },
        .{ .name = "apart", .copies = 0 },
        .{ .name = "behindLoan", .copies = 0 },
        .{ .name = "addSeen", .copies = 1 },
        .{ .name = "sameLocal", .copies = 1 },
        .{ .name = "sameGlobal", .copies = 1 },
    }) |expected| {
        const body = functionBody(ir_text, expected.name) orelse return error.FunctionNotEmitted;
        try testing.expectEqual(expected.copies, std.mem.count(u8, body, "@doxa_array_clone("));
    }
}

// A struct argument to Zig crosses as its leaf fields, read where it lives:
// the call copies nothing and hands the bridge no pointer into the struct.
const zigStructParamSource =
    \\struct Inner { public x :: int, public y :: float }
    \\struct Pair { public left :: Inner, public name :: string }
    \\zig Z {
    \\    pub fn sum(p: DoxaStruct_Pair) i64 {
    \\        return p.left.x + @as(i64, @intCast(p.name.len));
    \\    }
    \\}
    \\function sends(p :: Pair) returns int { return Z.sum(p) }
    \\public entry function main() {
    \\    @print("{sends($Pair { left is $Inner { x is 1, y is 2.0 }, name is "ab" })}\n")
    \\}
;

test "inline zig: a struct argument crosses as its leaves, uncopied" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const ir_text = try emitIrFor(allocator, &tmp, zigStructParamSource, "--opt=0");
    defer allocator.free(ir_text);

    const sender = functionBody(ir_text, "sends") orelse return error.FunctionNotEmitted;
    try testing.expect(std.mem.indexOf(u8, sender, "_clone") == null);
    const call = std.mem.indexOf(u8, sender, "$sum(") orelse return error.CallNotEmitted;
    const args_end = std.mem.indexOfScalarPos(u8, sender, call, ')') orelse return error.CallNotEmitted;
    // `left.x`, `left.y`, then `name` as its `(ptr, len)` pair.
    const args = sender[call + "$sum(".len .. args_end];
    var parts = std.mem.splitSequence(u8, args, ", ");
    for ([_][]const u8{ "i64 ", "double ", "ptr ", "i64 " }) |expected| {
        const part = parts.next() orelse return error.TooFewArguments;
        try testing.expect(std.mem.startsWith(u8, part, expected));
    }
    try testing.expect(parts.next() == null);
}

// Lending a by-value parameter as `^` writes it only if the callee writes
// through its `^` parameter: one that reads it, or rebinds it (replacing the
// lender's slot, not its array), leaves the parameter uncopied.
const paramLendSource =
    \\function peek(^x :: int[]) returns int { return x[0] + @length(x) }
    \\function rebinds(^x :: int[]) { x is [7] }
    \\function writes(^x :: int[]) { x[0] is 7 }
    \\function relays(^x :: int[]) { writes(^x) }
    \\function lendsToReader(p :: int[]) returns int { return peek(^p) }
    \\function lendsToRebinder(p :: int[]) returns int {
    \\    rebinds(^p)
    \\    return p[0]
    \\}
    \\function lendsToRelay(p :: int[]) returns int {
    \\    relays(^p)
    \\    return p[0]
    \\}
    \\public entry function main() {
    \\    const a is [1, 2, 3]
    \\    @print("{lendsToReader(a)} {lendsToRebinder(a)} {lendsToRelay(a)}\n")
    \\}
;

test "param effects: a parameter lent as ^ is copied only if the callee writes through it" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const ir_text = try emitIrFor(allocator, &tmp, paramLendSource, "--opt=0");
    defer allocator.free(ir_text);

    for ([_][]const u8{ "lendsToReader", "lendsToRebinder" }) |name| {
        const body = functionBody(ir_text, name) orelse return error.FunctionNotEmitted;
        try testing.expect(std.mem.indexOf(u8, body, "_clone") == null);
    }
    const relay = functionBody(ir_text, "lendsToRelay") orelse return error.FunctionNotEmitted;
    try testing.expect(std.mem.indexOf(u8, relay, "@doxa_array_clone") != null);
}

// The element of `each n in ^path` lent on as `^` shares the element (B057):
// the call's temporary lives in the array's arena, so the write-back after
// the call keeps the element as it is, with no copy per call.
const eachLendSource =
    \\struct Item { public count :: int, public names :: string[] }
    \\function bump(^it :: Item) { it.count += 1 }
    \\function bumpAll(n :: int) returns int {
    \\    var items :: Item[] is [$Item { count is n, names is ["a"] }]
    \\    each it in ^items { bump(^it) }
    \\    return items[0].count
    \\}
    \\public entry function main() {
    \\    @print("{bumpAll(1)}\n")
    \\}
;

test "each over ^path: lending the element on copies nothing" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const ir_text = try emitIrFor(allocator, &tmp, eachLendSource, "--opt=0");
    defer allocator.free(ir_text);

    const body = functionBody(ir_text, "bumpAll") orelse return error.FunctionNotEmitted;
    try testing.expect(std.mem.indexOf(u8, body, "_clone") == null);
    try testing.expect(std.mem.indexOf(u8, body, "rehome") == null);
}

test "module: every function carries the tune-cpu attribute group" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const ir_text = try emitIrFor(allocator, &tmp, probe, "--opt=0");
    defer allocator.free(ir_text);

    const plain_group = "attributes #0 = { \"tune-cpu\"=\"generic\" }";
    const frame_group = "attributes #0 = { \"tune-cpu\"=\"generic\" \"frame-pointer\"=\"non-leaf\" }";
    try expectContains(ir_text, if (builtin.os.tag.isDarwin() or (builtin.os.tag == .linux and builtin.cpu.arch == .aarch64)) frame_group else plain_group);

    // Darwin's ABI requires a frame record in every function: unwinders,
    // profilers and the runtime's backtrace walk the frame-pointer chain.
    // Linux arm64 uses the same chain for overflow reports.
    const darwin = try compileProbe(allocator, &tmp, &.{.{ .path = "probe.doxa", .data = probe }}, &.{ "--opt=0", "--strip", "--arch=aarch64", "--os=macos" }, "ll");
    defer allocator.free(darwin);
    try expectContains(darwin, frame_group);
    const arm = try compileProbe(allocator, &tmp, &.{.{ .path = "probe.doxa", .data = probe }}, &.{ "--opt=0", "--strip", "--arch=aarch64", "--os=linux" }, "ll");
    defer allocator.free(arm);
    try expectContains(arm, frame_group);
    const linux = try compileProbe(allocator, &tmp, &.{.{ .path = "probe.doxa", .data = probe }}, &.{ "--opt=0", "--strip", "--arch=x86_64", "--os=linux" }, "ll");
    defer allocator.free(linux);
    try expectContains(linux, plain_group);

    var defines: usize = 0;
    var lines = std.mem.splitScalar(u8, ir_text, '\n');
    while (lines.next()) |line| {
        if (!std.mem.startsWith(u8, line, "define ")) continue;
        defines += 1;
        try testing.expect(std.mem.endsWith(u8, line, " #0 {"));
    }
    try testing.expect(defines > 0);
}

// ---------------------------------------------------------------------------
// Arrays: an element store checks its index once, in the IR
// ---------------------------------------------------------------------------

const element_store_program =
    \\function store(^xs :: int[], ^ss :: string[], i :: int) {
    \\    xs[i] is 7
    \\    ss[i] is "seven"
    \\}
    \\function compound(^cs :: string[], i :: int, t :: string) {
    \\    cs[i] += t
    \\}
    \\function bump() returns int {
    \\    return 1
    \\}
    \\function across(^ns :: int[], i :: int) {
    \\    ns[i] += bump()
    \\}
    \\function literal(n :: int) returns int[] {
    \\    return [n, n, n]
    \\}
    \\var ints is [1, 2]
    \\var words is ["a", "b"]
    \\store(^ints, ^words, 1)
    \\compound(^words, 0, "z")
    \\across(^ints, 0)
    \\@print("{ints} {words} {literal(3)}\n")
    \\
;

/// The bounds checks in the emitted body of the Doxa function `name`.
fn indexChecks(ir_text: []const u8, name: []const u8) !usize {
    return std.mem.count(u8, functionBody(ir_text, name) orelse return error.TestUnexpectedResult, "icmp uge i64");
}

/// The faults the body of the Doxa function `name` can raise, one per check
/// the optimizer left.
fn faultCalls(ir_text: []const u8, name: []const u8) !usize {
    return std.mem.count(u8, functionBody(ir_text, name) orelse return error.TestUnexpectedResult, "@doxa_fault(");
}

test "arrays: an element store checks its index only where it could fail" {
    const allocator = testing.allocator;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();

    const ir_text = try compileProbe(allocator, &tmp, &.{
        .{ .path = "probe.doxa", .data = element_store_program },
    }, &.{}, "ll");
    defer allocator.free(ir_text);

    for ([_][]const u8{ "i64", "str", "value" }) |kind| {
        const call = try std.fmt.allocPrint(allocator, "call void @doxa_array_set_{s}(", .{kind});
        defer allocator.free(call);
        try testing.expect(std.mem.indexOf(u8, ir_text, call) == null);
    }
    // One for each of the two stores.
    try testing.expectEqual(@as(usize, 2), try indexChecks(ir_text, "store"));
    // The write relies on the read's check, but not across a call.
    try testing.expectEqual(@as(usize, 1), try indexChecks(ir_text, "compound"));
    try testing.expectEqual(@as(usize, 2), try indexChecks(ir_text, "across"));
    try testing.expectEqual(@as(usize, 0), try indexChecks(ir_text, "literal"));
}

const push_program =
    \\function add(^ns :: int[], ^ws :: string[], i :: int, w :: string) {
    \\    @push(ns, i)
    \\    @push(ws, w)
    \\}
    \\var ints is [1]
    \\var words is ["a"]
    \\add(^ints, ^words, 2, "b")
    \\@print("{ints} {words}\n")
    \\
;

test "arrays: a push calls the runtime only to grow" {
    const allocator = testing.allocator;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();

    const ir_text = try compileProbe(allocator, &tmp, &.{
        .{ .path = "probe.doxa", .data = push_program },
    }, &.{}, "ll");
    defer allocator.free(ir_text);

    const body = functionBody(ir_text, "add") orelse return error.TestUnexpectedResult;
    for ([_][]const u8{ "i64", "str" }) |kind| {
        const call = try std.fmt.allocPrint(allocator, "call void @doxa_array_set_{s}(", .{kind});
        defer allocator.free(call);
        const at = std.mem.indexOf(u8, body, call) orelse return error.TestUnexpectedResult;
        const label = std.mem.lastIndexOf(u8, body[0..at], ":\n").?;
        const start = std.mem.lastIndexOfScalar(u8, body[0..label], '\n').? + 1;
        try expectContains(body[start..label], "push.grow");
        try testing.expectEqual(null, std.mem.indexOfPos(u8, body, at + 1, call));
    }
    // Room: the length is below the capacity, unsigned, so nothing else is asked.
    try testing.expectEqual(@as(usize, 2), std.mem.count(u8, body, "icmp ult i64"));
}

const frame_program =
    \\struct V {
    \\    public x :: int,
    \\    public y :: int,
    \\    public z :: int,
    \\}
    \\struct Shown {
    \\    public n :: int,
    \\}
    \\function make(i :: int) returns V {
    \\    return $V { x is i, y is 1, z is 2 }
    \\}
    \\function step(a :: V, i :: int) returns V {
    \\    var v is a
    \\    v.x is a.x + i
    \\    return v
    \\}
    \\function run(n :: int) returns int {
    \\    var acc is make(0)
    \\    each i in 1 to n { acc is step(acc, i) }
    \\    return acc.x
    \\}
    \\function keep(^vs :: V[], i :: int) {
    \\    @push(vs, make(i))
    \\}
    \\function shown(n :: int) returns Shown {
    \\    return $Shown { n is n }
    \\}
    \\var kept :: V[] is []
    \\keep(^kept, 4)
    \\const s is shown(3)
    \\@print("{run(3)} {kept[0].x} {s}\n")
    \\
;

test "structs: a small one nothing keeps is not allocated" {
    const allocator = testing.allocator;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();

    const ir_text = try compileProbe(allocator, &tmp, &.{
        .{ .path = "probe.doxa", .data = frame_program },
    }, &.{}, "ll");
    defer allocator.free(ir_text);

    // No arena either: these call nothing in the runtime but the overflow fault.
    for ([_][]const u8{ "make", "step", "run" }) |name| {
        const body = functionBody(ir_text, name) orelse return error.TestUnexpectedResult;
        try testing.expect(std.mem.indexOf(u8, body, "@doxa_scope") == null);
        try testing.expect(std.mem.indexOf(u8, body, "@doxa_struct") == null);
    }
    try expectContains(functionBody(ir_text, "make").?, "ret [3 x i64] ");
    // An array keeps its element: one copy, straight to the array's arena.
    const keep = functionBody(ir_text, "keep") orelse return error.TestUnexpectedResult;
    try testing.expectEqual(@as(usize, 1), std.mem.count(u8, keep, "call ptr @doxa_struct_clone"));
    try testing.expect(std.mem.indexOf(u8, keep, "@doxa_struct_rehome") == null);
    // A printed struct has a descriptor, in the frame too.
    const shown = functionBody(ir_text, "shown") orelse return error.TestUnexpectedResult;
    try expectContains(shown, "alloca { ptr, ptr, [1 x i64] }");
    try testing.expect(std.mem.indexOf(u8, shown, "@doxa_struct_new") == null);
}

const alias_program =
    \\function swap(^ws :: int[], i :: int, j :: int) {
    \\    const t is ws[i]
    \\    ws[i] is ws[j]
    \\    ws[j] is t
    \\}
    \\function each_up(^ls :: int[]) {
    \\    var k is 0
    \\    while k < @length(ls) {
    \\        ls[k] += 1
    \\        k += 1
    \\    }
    \\}
    \\function emptied(^es :: int[], i :: int) {
    \\    es[i] is 1
    \\    @clear(es)
    \\    es[i] is 2
    \\}
    \\var a is [1, 2, 3]
    \\swap(^a, 0, 1)
    \\each_up(^a)
    \\emptied(^a, 1)
    \\
;

test "arrays: at opt=2 an element store does not make LLVM check a length again" {
    const allocator = testing.allocator;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();

    const ir_text = try compileProbe(allocator, &tmp, &.{
        .{ .path = "probe.doxa", .data = alias_program },
    }, &.{ "--opt=2", "--emit-opt-ir" }, "opt.ll");
    defer allocator.free(ir_text);

    // Each index once, though the first store sits between the checks.
    try testing.expectEqual(@as(usize, 2), try faultCalls(ir_text, "swap"));
    // The loop's own comparison covers the index: only the overflow is left.
    try testing.expectEqual(@as(usize, 1), try faultCalls(ir_text, "each_up"));
    // The runtime changed the length in between.
    try testing.expectEqual(@as(usize, 2), try faultCalls(ir_text, "emptied"));
}

// ---------------------------------------------------------------------------
// Module graph: emitted IR names no checkout
// ---------------------------------------------------------------------------

const checkout_program =
    \\module u from "./util.doxa"
    \\const v is u.helper()
    \\@print("{v}\n")
    \\
;

const checkout_util =
    \\public function helper() returns int {
    \\    return 42
    \\}
    \\
;

/// Compile the same two-file program inside `tmp` and return the optimized IR
/// from the cache. The program imports a sibling module so the emitter has a
/// real module reference to name.
fn emittedIr(allocator: std.mem.Allocator, tmp: *std.testing.TmpDir) ![]u8 {
    return compileProbe(allocator, tmp, &.{
        .{ .path = "probe.doxa", .data = checkout_program },
        .{ .path = "util.doxa", .data = checkout_util },
    }, &.{"--emit-opt-ir"}, "opt.ll");
}

test "module graph: emitted IR is independent of the checkout directory" {
    const allocator = testing.allocator;

    var tmp_a = testing.tmpDir(.{});
    defer tmp_a.cleanup();
    var tmp_b = testing.tmpDir(.{});
    defer tmp_b.cleanup();

    // Two temp checkouts at different absolute paths emit byte-identical IR.
    const ir_a = try emittedIr(allocator, &tmp_a);
    defer allocator.free(ir_a);
    const ir_b = try emittedIr(allocator, &tmp_b);
    defer allocator.free(ir_b);

    try testing.expectEqualStrings(ir_a, ir_b);
}

// ---------------------------------------------------------------------------
// Spans: every instruction names the source it was lowered from
// ---------------------------------------------------------------------------

const spanSource =
    \\function scale(xs :: int[], k :: int) returns int {
    \\    var total is 0
    \\    each x in xs {
    \\        if x > k then {
    \\            total is total + x * k
    \\        }
    \\    }
    \\    return total + xs[0]
    \\}
    \\entry function main() {
    \\    @print("{scale([1, 2, 3], 2)}")
    \\}
;

/// The span `--emit-hir` prints for the first line holding `needle`.
fn spanOf(hir: []const u8, needle: []const u8) ![]const u8 {
    var lines = std.mem.splitScalar(u8, hir, '\n');
    while (lines.next()) |line| {
        if (std.mem.indexOf(u8, line, needle) == null) continue;
        const at = std.mem.indexOf(u8, line, "  ; ") orelse return error.NoSpan;
        return std.mem.trimEnd(u8, line[at + "  ; ".len ..], "\r");
    }
    std.debug.print("no HIR line holds `{s}`:\n{s}\n", .{ needle, hir });
    return error.NoSuchLine;
}

test "spans: an instruction carries its expression's start, a statement's first is marked" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const hir = try compileProbe(allocator, &tmp, &.{.{ .path = "probe.doxa", .data = spanSource }}, &.{"--emit-hir"}, "hir");
    defer allocator.free(hir);

    const expected = [_]struct { needle: []const u8, span: []const u8 }{
        // A binary expression starts at its left operand, not its operator or
        // the token after it.
        .{ .needle = "cmp.Gt", .span = "probe.doxa:4:12 (stmt)" },
        .{ .needle = "arith.Mul", .span = "probe.doxa:5:30 (stmt)" },
        .{ .needle = "%16 = arith.Add", .span = "probe.doxa:5:22" },
        // An index starts at what it indexes; a terminator has its statement.
        .{ .needle = "%13 = array.get", .span = "probe.doxa:8:20" },
        .{ .needle = "return %14", .span = "probe.doxa:8:5" },
        // An `each` loop's machinery sits at what it iterates.
        .{ .needle = "array.len", .span = "probe.doxa:3:15" },
        // A placeholder's expressions are where their text is in the file.
        .{ .needle = "array.new", .span = "probe.doxa:11:20" },
        .{ .needle = "call ", .span = "probe.doxa:11:14" },
    };
    for (expected) |e| {
        testing.expectEqualStrings(e.span, try spanOf(hir, e.needle)) catch |err| {
            std.debug.print("for `{s}`\n", .{e.needle});
            return err;
        };
    }
}

// ── Debug info (on unless `--strip`) ──

test "debug info: subprograms, files and statement-start key locations" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const ll = try compileProbe(allocator, &tmp, &.{.{ .path = "probe.doxa", .data = spanSource }}, &.{}, "ll");
    defer allocator.free(ll);

    // One subprogram per function, named as the program spells it, linked
    // by its mangled name, stepping by key instructions.
    try expectContains(ll, "!DISubprogram(name: \"scale\", linkageName: \"__doxa_m1_");
    try expectContains(ll, "!DISubprogram(name: \"main\", linkageName: \"__doxa_m1_");
    try expectContains(ll, "keyInstructions: true");
    // Files by display path, never a path on this machine. Under DWARF the
    // directory is `.`: an empty one drops the compile unit's
    // `DW_AT_comp_dir`, and the runtime's DWARF reader then finds no line
    // table. CodeView keeps it empty, as lld-link would root a `.` here.
    var cwd_buffer: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = cwd_buffer[0..try tmp.dir.realPath(testing.io, &cwd_buffer)];
    try expectContains(ll, if (builtin.os.tag == .windows)
        "!DIFile(filename: \"probe.doxa\", directory: \"\")"
    else
        "!DIFile(filename: \"probe.doxa\", directory: \".\")");
    try testing.expect(std.mem.indexOf(u8, ll, cwd) == null);
    const elf_ll = try compileProbe(allocator, &tmp, &.{.{ .path = "probe.doxa", .data = spanSource }}, &.{ "--arch=x86_64", "--os=linux" }, "ll");
    defer allocator.free(elf_ll);
    try expectContains(elf_ll, "!DIFile(filename: \"probe.doxa\", directory: \".\")");
    try testing.expect(std.mem.indexOf(u8, elf_ll, cwd) == null);
    // `if x > k` begins at its `if` (4:9), though its first instruction is
    // the comparison at 4:12: the key location is the statement's own start.
    try expectContains(ll, "!DILocation(line: 4, column: 9, scope: ");
    try testing.expect(std.mem.indexOf(u8, keyLocation(ll, 4, 9) orelse "", "atomRank: 1") != null);
    // Other instructions keep their expression's position and no atom.
    try expectContains(ll, "!DILocation(line: 5, column: 22, scope: ");
    try testing.expect(std.mem.indexOf(u8, keyLocation(ll, 5, 22) orelse "", "atom") == null);
}

test "debug info: under --strip the IR carries no metadata" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const ll = try emitIrFor(allocator, &tmp, spanSource, "--opt=0");
    defer allocator.free(ll);
    try testing.expect(std.mem.indexOf(u8, ll, "!dbg") == null);
    try testing.expect(std.mem.indexOf(u8, ll, "!llvm.dbg.cu") == null);
}

test "debug info: the line table names the .doxa file and its statement lines" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    // DWARF, read from the assembly the object is made of: the line program
    // names `probe.doxa`, and the `if` statement is a step stop at its start.
    const asm_text = try compileProbe(allocator, &tmp, &.{.{ .path = "probe.doxa", .data = spanSource }}, &.{ "--emit-asm", "--arch=x86_64", "--os=linux" }, "s");
    defer allocator.free(asm_text);
    try expectContains(asm_text, "\"probe.doxa\"");
    try expectContains(asm_text, " 4 9");

    // CodeView, read from the PDB a Windows link writes beside the binary.
    const pdb = try compileProbeOutput(allocator, &tmp, spanSource, &.{}, "pdb");
    defer allocator.free(pdb);
    try expectContains(pdb, "probe.doxa");
    try expectContains(pdb, "scale");
}

// ── Container stores: placed in the container's arena ──

const placementSource =
    \\struct Box {
    \\    public items :: int[],
    \\}
    \\
    \\function fill(^b :: Box, n :: int) {
    \\    const fresh is [n, n]
    \\    b.items is fresh
    \\}
    \\
    \\entry function main() {
    \\    var b is $Box { items is [0] }
    \\    fill(^b, 5)
    \\    var local is [[1]]
    \\    @push(local, [2])
    \\    @print("{b.items} {local}\n")
    \\}
;

test "placement: a value stored into a container is placed in the container's arena" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const hir = try compileProbe(allocator, &tmp, &.{.{ .path = "probe.doxa", .data = placementSource }}, &.{"--emit-hir"}, "hir");
    defer allocator.free(hir);

    // A caller's struct names its arena at runtime: the held copy goes there,
    // not into `fill`'s own arena, which closes before the caller reads it.
    try expectContains(hir, "= arena_of ");
    const fill_at = std.mem.indexOf(u8, hir, "fn __doxa_m1_").?;
    const main_at = std.mem.indexOfPos(u8, hir, fill_at + 1, "fn __doxa_m1_").?;
    try testing.expect(std.mem.indexOf(u8, hir[0..main_at], "= arena_of ") != null);
    // An array allocated here names its arena statically: no `arena_of`
    // survives in `main`, and the fresh literal pushed needs no copy.
    try testing.expect(std.mem.indexOf(u8, hir[main_at..], "arena_of") == null);
    try testing.expect(std.mem.indexOf(u8, hir[main_at..], "rehome") == null);
}

// ── Debug info: locals ──

const localsSource =
    \\var counter is 0
    \\
    \\struct Point {
    \\    public x :: int
    \\    public y :: int
    \\
    \\    public method norm() returns int {
    \\        var sum is this.x * this.x + this.y * this.y
    \\        return sum
    \\    }
    \\}
    \\
    \\function scale(xs :: int[], k :: int, ^out :: int) returns int {
    \\    var total is 0
    \\    each x in xs {
    \\        if x > k then {
    \\            total is total + x * k
    \\        }
    \\    }
    \\    out is total
    \\    return total
    \\}
    \\
    \\entry function main() {
    \\    var n is 2
    \\    var p is $Point { x is 3, y is 4 }
    \\    var bumps is [1, 2]
    \\    each b in ^bumps {
    \\        b is b + n
    \\    }
    \\    counter is n + bumps[0]
    \\    @print("{scale([1, 2, 3], 2, ^n) + p.norm() + counter}")
    \\}
;

test "debug info: every named binding is a local with a type" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const ll = try compileProbe(allocator, &tmp, &.{.{ .path = "probe.doxa", .data = localsSource }}, &.{}, "ll");
    defer allocator.free(ll);

    // A method's receiver, a `^` parameter, an SSA local and an `each` item.
    try expectContains(ll, "!DILocalVariable(name: \"this\", ");
    try expectContains(ll, "!DILocalVariable(name: \"out\", ");
    try expectContains(ll, "!DILocalVariable(name: \"total\", ");
    try expectContains(ll, "!DILocalVariable(name: \"x\", ");
    // The element of `each b in ^bumps`, a place with no storage of its own.
    try expectContains(ll, "!DILocalVariable(name: \"b\", ");
    // Every local names a type; the struct is described by its fields.
    try expectContains(ll, "!DICompositeType(tag: DW_TAG_structure_type, name: \"Point\", size: 128, elements: ");
    try expectContains(ll, "!DIDerivedType(tag: DW_TAG_member, name: \"x\", baseType: ");
    // A binding's definition names its value.
    try expectContains(ll, "call void @llvm.dbg.value(metadata ");
    // A local lent as `^` is declared on its storage.
    try expectContains(ll, "call void @llvm.dbg.declare(metadata ptr ");
    // A module-level global is described where it is defined.
    try expectContains(ll, "!DIGlobalVariable(name: \"counter\", ");
    try expectContains(ll, "!DIGlobalVariableExpression(var: ");
    // No compiler temporary leaks in: the `each` index is not a name.
    try testing.expect(std.mem.indexOf(u8, ll, "__idx") == null);
}

const paramCopySource =
    \\function count(x :: int, limit :: int) returns int {
    \\    var current is x
    \\    while current <= limit {
    \\        current += 1
    \\    }
    \\    return current
    \\}
    \\
    \\entry function main() {
    \\    @print("{count(2, 5)}\n")
    \\}
;

test "debug info: a local holding a parameter's value is not that parameter" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const ll = try compileProbe(allocator, &tmp, &.{.{ .path = "probe.doxa", .data = paramCopySource }}, &.{}, "ll");
    defer allocator.free(ll);

    // `current` starts as `x`'s value but is a local: two variables claiming
    // argument 1 make LLVM drop the whole module's debug info.
    try expectContains(ll, "!DILocalVariable(name: \"x\", ");
    const current = std.mem.indexOf(u8, ll, "!DILocalVariable(name: \"current\", ") orelse return error.TestExpectedContains;
    const line_end = std.mem.indexOfScalarPos(u8, ll, current, '\n').?;
    try testing.expect(std.mem.indexOf(u8, ll[current..line_end], "arg:") == null);
}

test "debug info: a Linux binary ships without its debug information, which a .gnu_debuglink names" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const binary = try compileProbeLinux(allocator, &tmp, localsSource, &.{}, "");
    defer allocator.free(binary);
    const debug = try firstOutput(allocator, &tmp, ".debug");
    defer allocator.free(debug);

    // The DWARF is in the debug file, not the binary.
    try testing.expect(try hasSection(debug, ".debug_info"));
    try testing.expect(!try hasSection(binary, ".debug_info"));
    try testing.expect(!try hasSection(binary, ".debug_line"));
    try testing.expect(try hasSection(binary, ".gnu_debuglink"));
    try testing.expect(try hasSection(binary, ".eh_frame"));
    try testing.expect(binary.len < debug.len);
    // `.gnu_debuglink` names the file beside the binary, then holds its
    // CRC-32, four-byte aligned after the name.
    const link = section(binary, ".gnu_debuglink").?;
    const name = link[0..std.mem.indexOfScalar(u8, link, 0).?];
    try testing.expect(std.mem.startsWith(u8, name, "probe-") and std.mem.endsWith(u8, name, ".debug"));
    try testing.expect(std.mem.indexOfScalar(u8, name, '/') == null);
    const crc_at = std.mem.alignForward(usize, name.len + 1, 4);
    try testing.expectEqual(std.hash.crc.Crc32.hash(debug), std.mem.readInt(u32, link[crc_at..][0..4], .little));

    // Both carry the same build ID, a content hash: a second build of the
    // same program in another directory gets the same one.
    const id = buildId(binary).?;
    try testing.expectEqual(20, id.len);
    try testing.expectEqualSlices(u8, id, buildId(debug).?);
    var again_tmp = testing.tmpDir(.{});
    defer again_tmp.cleanup();
    const again = try compileProbeLinux(allocator, &again_tmp, localsSource, &.{}, "");
    defer allocator.free(again);
    try testing.expectEqualSlices(u8, id, buildId(again).?);

    // `--strip` leaves no debug information anywhere, and no `.debug` file.
    var stripped_tmp = testing.tmpDir(.{});
    defer stripped_tmp.cleanup();
    const stripped = try compileProbeLinux(allocator, &stripped_tmp, localsSource, &.{"--strip"}, "");
    defer allocator.free(stripped);
    try testing.expect(!try hasSection(stripped, ".debug_info"));
    try testing.expect(!try hasSection(stripped, ".gnu_debuglink"));
    try testing.expectError(error.NoSuchOutput, firstOutput(allocator, &stripped_tmp, ".debug"));
}

test "debug info: a compiled macOS binary gets a .dSYM whose UUID matches it" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    // Only Apple targets get one: a Linux build makes none on any host.
    const linux = try compileProbeLinux(allocator, &tmp, localsSource, &.{}, "");
    allocator.free(linux);
    try testing.expect(try dsymOf(allocator, &tmp) == null);

    // `dsymutil` comes with Xcode's command-line tools, on the macOS runner.
    if (builtin.os.tag != .macos) return;
    var mac_tmp = testing.tmpDir(.{});
    defer mac_tmp.cleanup();
    const ll = try compileProbe(allocator, &mac_tmp, &.{.{ .path = "probe.doxa", .data = localsSource }}, &.{}, "ll");
    allocator.free(ll);
    const dsym = (try dsymOf(allocator, &mac_tmp)) orelse return error.NoDsym;
    defer allocator.free(dsym.dwarf);
    defer allocator.free(dsym.binary);
    try testing.expectEqualSlices(u8, &(machoUuid(dsym.binary) orelse return error.NoUuid), &(machoUuid(dsym.dwarf) orelse return error.NoUuid));
    try expectContains(dsym.dwarf, "total");
}

/// The `probe-*` binary beside the invocation directory and the DWARF file of
/// the `.dSYM` beside it, if there is one.
fn dsymOf(allocator: std.mem.Allocator, tmp: *std.testing.TmpDir) !?struct { binary: []u8, dwarf: []u8 } {
    var dir = try tmp.dir.openDir(testing.io, ".", .{ .iterate = true });
    defer dir.close(testing.io);
    var it = dir.iterate();
    while (try it.next(testing.io)) |entry| {
        if (!std.mem.startsWith(u8, entry.name, "probe-") or !std.mem.endsWith(u8, entry.name, ".dSYM")) continue;
        const stem = entry.name[0 .. entry.name.len - ".dSYM".len];
        const dwarf_path = try std.fmt.allocPrint(allocator, "{s}/Contents/Resources/DWARF/{s}", .{ entry.name, stem });
        defer allocator.free(dwarf_path);
        const dwarf = try dir.readFileAlloc(testing.io, dwarf_path, allocator, .unlimited);
        errdefer allocator.free(dwarf);
        return .{ .binary = try dir.readFileAlloc(testing.io, stem, allocator, .unlimited), .dwarf = dwarf };
    }
    return null;
}

/// The `LC_UUID` of a 64-bit little-endian Mach-O file.
fn machoUuid(file: []const u8) ?[16]u8 {
    const header_size = 32;
    if (file.len < header_size or std.mem.readInt(u32, file[0..4], .little) != std.macho.MH_MAGIC_64) return null;
    const commands = std.mem.readInt(u32, file[16..20], .little);
    var at: usize = header_size;
    for (0..commands) |_| {
        const cmd = std.mem.readInt(u32, file[at..][0..4], .little);
        const size = std.mem.readInt(u32, file[at + 4 ..][0..4], .little);
        if (cmd == @intFromEnum(std.macho.LC.UUID)) return file[at + 8 ..][0..16].*;
        at += size;
    }
    return null;
}

test "debug info: the object carries local names" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    // DWARF, read from the `.debug` file a Linux build writes beside the
    // binary.
    const elf = try compileProbeLinux(allocator, &tmp, localsSource, &.{}, ".debug");
    defer allocator.free(elf);
    try expectContains(elf, "total");
    try expectContains(elf, "Point");
    try expectContains(elf, "counter");

    // CodeView, read from the PDB a Windows link writes beside the binary.
    const pdb = try compileProbeOutput(allocator, &tmp, localsSource, &.{}, "pdb");
    defer allocator.free(pdb);
    try expectContains(pdb, "total");
    try expectContains(pdb, "Point");
    try expectContains(pdb, "counter");
}

// ── Faults: a backtrace with debug info ──

const faultSource =
    \\function get(xs :: int[], i :: int) returns int {
    \\    return xs[i]
    \\}
    \\
    \\function outer(xs :: int[]) returns int {
    \\    return get(xs, 7) + 1
    \\}
    \\
    \\entry function main() {
    \\    var xs :: int[] is [1, 2, 3]
    \\    var r is outer(xs)
    \\    @print("{r}")
    \\}
;

/// A fault while a global's initializer runs.
const globalFaultSource =
    \\var xs :: int[] is [1, 2, 3]
    \\var bad is xs[5]
    \\
    \\entry function main() {
    \\    @print("{bad}")
    \\}
;

/// Recursion with no end: the call is not in tail position, so no
/// optimization turns it into a loop.
const overflowSource =
    \\function down(n :: int) returns int {
    \\    return down(n + 1) + 1
    \\}
    \\
    \\entry function main() {
    \\    @print("{down(0)}")
    \\}
;

/// Runs `source` with `flags` through `doxa run` and returns its stderr.
fn runFault(allocator: std.mem.Allocator, tmp: *std.testing.TmpDir, source: []const u8, flags: []const []const u8) ![]u8 {
    const run = try runFaultStatus(allocator, tmp, source, flags);
    return run.stderr;
}

/// `runFault`, with how the run ended.
fn runFaultStatus(allocator: std.mem.Allocator, tmp: *std.testing.TmpDir, source: []const u8, flags: []const []const u8) !struct { stderr: []u8, end: @FieldType(process.Capture, "end") } {
    const io = testing.io;
    try tmp.dir.writeFile(io, .{ .sub_path = "probe.doxa", .data = source });
    const slot: harness.Slot = try .claim(allocator, io, "probe");
    defer slot.release(allocator, io);
    const cache_flag = try std.fmt.allocPrint(allocator, "--cache-dir={s}", .{slot.path});
    defer allocator.free(cache_flag);
    var cwd_buffer: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = cwd_buffer[0..try tmp.dir.realPath(io, &cwd_buffer)];
    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);
    const args = try std.mem.concat(allocator, []const u8, &.{ &.{ "run", "probe.doxa", cache_flag }, flags });
    defer allocator.free(args);
    const capture = try doxa.run(allocator, io, .{ .args = args, .cwd = cwd });
    defer capture.deinit(allocator);
    return .{ .stderr = try allocator.dupe(u8, capture.stderr), .end = capture.end };
}

/// Failure paths that end alike, and calls that are alike: each of `read`'s
/// first three reads faults on its own line, and its last two calls fault
/// below it.
const alikeSource =
    \\import process from @std()
    \\
    \\function deep(xs :: int[], i :: int, n :: int) returns int {
    \\    if n == 0 then return xs[i]
    \\    return deep(xs, i, n - 1) + 1
    \\}
    \\
    \\function read(xs :: int[], which :: int, i :: int) returns int {
    \\    var n is 0
    \\    if which == 1 then {
    \\        n is xs[i]
    \\    } else if which == 2 then {
    \\        n is xs[i] * 7
    \\    } else if which == 3 then {
    \\        n is xs[i] - 9
    \\        n is n * n
    \\    } else if which == 4 then {
    \\        @print("four\\n")
    \\        n is deep(xs, i, 3)
    \\    } else if which == 5 then {
    \\        @print("five\\n")
    \\        n is deep(xs, i, 3)
    \\    }
    \\    return n + 1
    \\}
    \\
    \\entry function main() {
    \\    const which is @int(process.args()[1])
    \\    @print("{read([1, 2, 3], which, 7)}\\n")
    \\}
;

test "fault: an optimized backtrace keeps apart the lines of faults and calls that are alike" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;
    // LLVM would end the alike paths in one shared call, whose address then
    // stands for every line that reaches it. `read`'s own frame is its
    // innermost, so inlining it into `main` leaves its name and line.
    const lines = [_]u32{ 11, 13, 15, 19, 22 };
    for (lines, 1..) |line, which| {
        const argument = try std.fmt.allocPrint(allocator, "{d}", .{which});
        defer allocator.free(argument);
        const frame = try std.fmt.allocPrint(allocator, "  in read at probe.doxa:{d}:", .{line});
        defer allocator.free(frame);
        const traced = try runFault(allocator, &tmp, alikeSource, &.{ "-O2", "--", argument });
        defer allocator.free(traced);
        try expectContains(traced, frame);
    }
}

/// Each argument takes one way to a float that is not finite. `n` is 1.0,
/// parsed as the program runs, so nothing here is a constant.
const finiteSource =
    \\module std from @std()
    \\struct Pair { public a :: float, public b :: float }
    \\enum Fail { Small }
    \\zig Z {
    \\    const std = @import("std");
    \\    pub fn one(x: f64) f64 { return if (x > 0) std.math.nan(f64) else x; }
    \\    pub fn pair(x: f64) DoxaStruct_Pair { return .{ .a = x, .b = std.math.inf(f64) }; }
    \\    pub fn may(x: f64) DoxaError_Fail!f64 { return if (x > 0) -std.math.inf(f64) else error.Small; }
    \\    pub fn many(x: f64) []const f64 { return if (x > 0) &.{ 1, -std.math.inf(f64) } else &.{}; }
    \\    pub fn nested(x: f64) []const []const f64 { return if (x > 0) &.{ &.{1}, &.{ 2, std.math.inf(f64) } } else &.{}; }
    \\}
    \\function say(x :: float) returns float {
    \\    @print("said ")
    \\    return x
    \\}
    \\entry function main() {
    \\    const args is std.process.args()
    \\    const which is @int(args[1])
    \\    const n is @float(args[2])
    \\    const big is 1.0e308 * n
    \\    const zero is 0.0 * n
    \\    var xs :: float[] is [n, zero, big]
    \\    match which {
    \\        0 then @print("{1.0 / zero}\n")
    \\        1 then @print("{zero / zero}\n")
    \\        2 then @print("{5 / (which - 2)}\n")
    \\        3 then { const unused is n / zero }
    \\        4 then @print("{(1.0 / zero) * 2.0 + n}\n")
    \\        5 then @print("{big * 10.0}\n")
    \\        6 then @print("{-big - big}\n")
    \\        7 then @print("{big / 1.0e-10}\n")
    \\        8 then @print("{1.0 / (big * 10.0)}\n")
    \\        9 then @print("{(big * big) * zero + n}\n")
    \\        10 then @print("{(big * big) - (n / zero)}\n")
    \\        11 then @print("{(big * big) + say(n)}\n")
    \\        12 then @print("{xs[2] * xs[2] + xs[9]}\n")
    \\        13 then { xs[2] *= 10.0 }
    \\        14 then @print("{@min(big * 10.0, 1.0)}\n")
    \\        15 then @print("{(big * 10.0) < 1.0}\n")
    \\        16 then @print("{(10.0 * n) ** 400}\n")
    \\        17 then @print("{(-8.0 * n) ** 0.5}\n")
    \\        18 then @print("{Z.one(n)}\n")
    \\        19 then @print("{Z.pair(n).a}\n")
    \\        20 then @print("{Z.may(n)}\n")
    \\        21 then @print("{Z.many(n)}\n")
    \\        22 then @print("{Z.nested(n)}\n")
    \\        23 then @print("{@float(args[3])}\n")
    \\        else { @print("{Z.one(-n)} {big + 1.0 > big} {n / 4} {zero * -1.0} {(big * 0.5 + big) / big}\n") }
    \\    }
    \\}
;

test "fault: a float operation with no finite result stops the program where it is" {
    // In the order of `finiteSource`'s arguments, one a line.
    const first_line = 24;
    const faults = [_]enum { zero, over, power, zig, text }{
        .zero, .zero, .zero, .zero, .zero, .over,  .over, .over, .over, .over, .over, .over,
        .over, .over, .over, .over, .over, .power, .zig,  .zig,  .zig,  .zig,  .zig,  .text,
    };
    const allocator = testing.allocator;
    const io = testing.io;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.writeFile(io, .{ .sub_path = "probe.doxa", .data = finiteSource });
    var cwd_buffer: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = cwd_buffer[0..try tmp.dir.realPath(io, &cwd_buffer)];
    const slot: harness.Slot = try .claim(allocator, io, "probe");
    defer slot.release(allocator, io);
    const cache_flag = try std.fmt.allocPrint(allocator, "--cache-dir={s}", .{slot.path});
    defer allocator.free(cache_flag);
    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);

    // The tests are put off and shared, and LLVM moves code around them: the
    // levels must agree.
    for ([_][]const u8{ "-O0", "-O3" }) |opt| {
        const name = try std.fmt.allocPrint(allocator, "finite{s}{s}", .{ opt, comptime builtin.target.exeFileExt() });
        defer allocator.free(name);
        const built = try doxa.run(allocator, io, .{ .args = &.{ "compile", "probe.doxa", "-o", name, cache_flag, "--strip", opt }, .cwd = cwd });
        defer built.deinit(allocator);
        if (!built.succeeded()) {
            std.debug.print("{s}", .{built.stderr});
            return error.ProbeDidNotCompile;
        }
        const exe = try std.fs.path.join(allocator, &.{ cwd, name });
        defer allocator.free(exe);
        for (0..faults.len + 1) |which| {
            var number: [8]u8 = undefined;
            const argument = try std.fmt.bufPrint(&number, "{d}", .{which});
            const ran = try process.run(allocator, io, .{ .argv = &.{ exe, argument, "1.0", "1e400" }, .cwd = cwd, .timeout = harness.timeout() });
            defer ran.deinit(allocator);
            errdefer std.debug.print("{s}, argument {d}:\n{s}{s}\n", .{ opt, which, ran.stdout, ran.stderr });
            if (which == faults.len) {
                try testing.expect(ran.succeeded());
                try testing.expectEqualStrings("-1.0 false 0.25 -0.0 1.5\n", ran.stdout);
                continue;
            }
            try testing.expectEqual(@as(@TypeOf(ran.end), .{ .exited = 1 }), ran.end);
            const expected = try std.fmt.allocPrint(allocator, "{s} at probe.doxa:{d}:", .{ switch (faults[which]) {
                .zero => "Division by zero",
                .over => "Float overflow",
                .power => "Power has no real value",
                .zig => "Zig function returned a float that is not finite",
                .text => "Not a valid float",
            }, first_line + which });
            defer allocator.free(expected);
            try testing.expect(std.mem.startsWith(u8, ran.stderr, expected));
            // The fault is before the call of `say`, so nothing was printed.
            try testing.expectEqualStrings("", ran.stdout);
        }
    }
}

test "codegen: float operations share one test for a finite result, and bounded ones have none" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;
    const shared = try emitIrFor(allocator, &tmp,
        \\function mix(a :: float, b :: float, c :: float) returns float {
        \\    return (a * b + c * a) / 3.0 - b
        \\}
        \\entry function main() {
        \\    @print("{mix(@float("1"), 2.0, 3.0)}\n")
        \\}
    , "-O0");
    defer allocator.free(shared);
    try testing.expectEqual(@as(usize, 1), std.mem.count(u8, shared, " = fcmp uno double "));

    const bounded = try emitIrFor(allocator, &tmp,
        \\function scale(n :: int) returns float {
        \\    return @float(n) * 0.5 + 1.0
        \\}
        \\entry function main() {
        \\    @print("{scale(@int("3"))}\n")
        \\}
    , "-O0");
    defer allocator.free(bounded);
    try testing.expectEqual(@as(usize, 0), std.mem.count(u8, bounded, " = fcmp uno double "));
}

test "fault: with debug info a backtrace names each Doxa frame, under --strip the line alone" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;
    const headline = "Index out of bounds at probe.doxa:2:12: index 7, length 3\n";

    const plain = try runFault(allocator, &tmp, faultSource, &.{"--strip"});
    defer allocator.free(plain);
    try testing.expectEqualStrings(headline, plain);

    // The trace ends at the entry, on every platform: the walk stops at the
    // return `__doxa_enter` recorded, so the entry's caller, the compiler's
    // `__doxa_init`, shows no frame.
    const frames = headline ++
        "  in get at probe.doxa:2:12\n" ++
        "  in outer at probe.doxa:6:5\n" ++
        "  in main at probe.doxa:11:5\n";
    const traced = try runFault(allocator, &tmp, faultSource, &.{"-O0"});
    defer allocator.free(traced);
    try testing.expectEqualStrings(frames, traced);

    // Optimized, the trace keeps the frames that survive inlining, and still
    // ends at the entry: every frame is the program's, and none is
    // `<globals>`.
    const optimized = try runFault(allocator, &tmp, faultSource, &.{"-O2"});
    defer allocator.free(optimized);
    try testing.expectStringStartsWith(optimized, headline);
    var frame_lines = std.mem.splitScalar(u8, std.mem.trimEnd(u8, optimized[headline.len..], "\n"), '\n');
    var count: usize = 0;
    while (frame_lines.next()) |frame| : (count += 1) {
        try testing.expectStringStartsWith(frame, "  in ");
        try expectContains(frame, " at probe.doxa:");
    }
    try testing.expect(count >= 1);
    try testing.expect(std.mem.indexOf(u8, optimized, "<globals>") == null);
    // The PDB reader resolves inlined frames, so on Windows each still shows,
    // innermost first; CodeView often records no column there. Zig's DWARF
    // reader does not resolve them (`Dwarf.getSymbols` ignores
    // `resolve_inline_callers`): elsewhere a function with calls inlined into
    // it shows one frame, named for the innermost inlined function at its
    // line (`in get at probe.doxa:2:12` for the whole chain).
    if (builtin.os.tag == .windows) {
        const get = std.mem.indexOf(u8, optimized, "  in get at probe.doxa:2:") orelse return error.TestExpectedContains;
        const outer = std.mem.indexOf(u8, optimized, "  in outer at probe.doxa:6:") orelse return error.TestExpectedContains;
        const main = std.mem.indexOf(u8, optimized, "  in main at probe.doxa:11:") orelse return error.TestExpectedContains;
        try testing.expect(get < outer and outer < main);
    }

    // A fault under a global's initializer names that frame `<globals>`, at
    // the initializer's line, on every platform.
    const global = try runFault(allocator, &tmp, globalFaultSource, &.{"-O0"});
    defer allocator.free(global);
    try testing.expectEqualStrings("Index out of bounds at probe.doxa:2:12: index 5, length 3\n" ++
        "  in <globals> at probe.doxa:2:12\n", global);

    // Only a program with debug info enables it, and the entry call stands
    // for no line.
    const ll = try compileProbe(allocator, &tmp, &.{.{ .path = "probe.doxa", .data = faultSource }}, &.{}, "ll");
    defer allocator.free(ll);
    try expectContains(ll, "call void @doxa_enable_backtrace()");
    try expectContains(ll, "!DILocation(line: 0, scope: !");
    // The entry is called through `__doxa_enter`, which records where the
    // walk stops and calls the entry out of line.
    try expectContains(ll, "call void @__doxa_enter(");
    try expectContains(ll, "define internal void @__doxa_enter(");
    try expectContains(ll, "store ptr %ra, ptr @doxa_entry_return");
    const bare = try emitIrFor(allocator, &tmp, faultSource, "-O0");
    defer allocator.free(bare);
    try testing.expect(std.mem.indexOf(u8, bare, "doxa_enable_backtrace") == null);
    try testing.expect(std.mem.indexOf(u8, bare, "__doxa_enter") == null);

    // WebAssembly keeps no return addresses for `__doxa_enter` to record
    // (B072): the entry is called directly and a fault prints its line alone,
    // while the debug information stays. The runtime does not build for a
    // 32-bit target yet, so only the IR is read.
    const wasm = try probeArtifact(allocator, &tmp, &.{.{ .path = "probe.doxa", .data = faultSource }}, &.{ "--arch=wasm32", "--os=wasi" }, "ll", .ir_only);
    defer allocator.free(wasm);
    try expectContains(wasm, "!DILocation(");
    try testing.expect(std.mem.indexOf(u8, wasm, "@__doxa_enter(") == null);
    try testing.expect(std.mem.indexOf(u8, wasm, "call void @doxa_enable_backtrace()") == null);
}

test "fault: a stack overflow is a fault with a bounded, folded backtrace" {
    // Each platform traps differently: Windows raises EXCEPTION_STACK_OVERFLOW
    // to a vectored handler, Linux and macOS a SIGSEGV or SIGBUS told apart by
    // its address (`fault.handlePosixTrap`). The fault is the same on all of
    // them, so CI's runners check each.
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;
    const headline = "Stack overflow\n";

    const plain = try runFaultStatus(allocator, &tmp, overflowSource, &.{"--strip"});
    defer allocator.free(plain.stderr);
    try testing.expectEqualStrings(headline, plain.stderr);
    try testing.expect(plain.end == .exited and plain.end.exited == 1);

    // In every runtime mode: the trace is the one frame, folded, cut at the
    // bound. The innermost frame may stand at the function's entry rather
    // than its call, so a second frame of `down` may print before the fold.
    for ([_][]const u8{ "--opt-mode=debug", "--opt-mode=fast" }) |mode| {
        const traced = try runFaultStatus(allocator, &tmp, overflowSource, &.{ "-O0", mode });
        defer allocator.free(traced.stderr);
        errdefer std.debug.print("{s}:\n{s}", .{ mode, traced.stderr });
        try testing.expect(traced.end == .exited and traced.end.exited == 1);
        try testing.expectStringStartsWith(traced.stderr, headline);
        try testing.expectStringEndsWith(traced.stderr, "  ... more frames not shown\n");
        var lines = std.mem.splitScalar(u8, std.mem.trimEnd(u8, traced.stderr[headline.len..], "\n"), '\n');
        var frames: usize = 0;
        var folded: usize = 0;
        while (lines.next()) |line| {
            if (std.mem.startsWith(u8, line, "  in down at probe.doxa:")) {
                frames += 1;
            } else if (std.mem.startsWith(u8, line, "  ... the frame above ")) {
                try testing.expectStringEndsWith(line, " more times");
                const count = line["  ... the frame above ".len .. line.len - " more times".len];
                folded += try std.fmt.parseInt(usize, count, 10);
            } else {
                try testing.expectEqualStrings("  ... more frames not shown", line);
            }
        }
        try testing.expect(frames >= 1 and frames <= 2);
        try testing.expectEqual(@as(usize, 64), frames + folded);
    }
}

/// A bad access in an inline `zig` block: a crash, not a fault.
const crashSource =
    \\zig Crash {
    \\    pub fn now() void {
    \\        const p: *volatile u8 = @ptrFromInt(0x10);
    \\        p.* = 1;
    \\    }
    \\}
    \\
    \\entry function main() {
    \\    Crash.now()
    \\}
;

test "fault: a crash prints its line and Doxa frames, then ends with the platform's status" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;
    const headline = "Invalid memory access at address 0x10\n";

    // `doxa run` names how the program ended, and exits 1 for any crash.
    const ending = if (builtin.os.tag == .windows)
        "doxa: the program crashed: access violation (0xC0000005)\n"
    else
        "doxa: the program was stopped by signal ";
    // The project has Zig of its own, so the crash may be memcheck's to explain.
    const hint = "doxa: if a Zig function kept memory it was only lent, running with --instrument=memcheck shows where\n";

    const plain = try runFaultStatus(allocator, &tmp, crashSource, &.{"--strip"});
    defer allocator.free(plain.stderr);
    errdefer std.debug.print("--strip:\n{s}", .{plain.stderr});
    try testing.expect(plain.end == .exited and plain.end.exited == 1);
    try testing.expectStringStartsWith(plain.stderr, headline ++ ending);
    try testing.expectStringEndsWith(plain.stderr, hint);

    // The inline Zig function's frames are not the program's: the trace
    // starts at its caller.
    const traced = try runFaultStatus(allocator, &tmp, crashSource, &.{"-O0"});
    defer allocator.free(traced.stderr);
    errdefer std.debug.print("-O0:\n{s}", .{traced.stderr});
    try testing.expect(traced.end == .exited and traced.end.exited == 1);
    try testing.expectStringStartsWith(traced.stderr, headline ++ "  in main at probe.doxa:9:");
    try testing.expectStringEndsWith(traced.stderr, hint);
    const rest = traced.stderr[std.mem.indexOfScalar(u8, traced.stderr[headline.len..], '\n').? + headline.len + 1 ..];
    try testing.expectStringStartsWith(rest, ending);
    // A bad access ends a POSIX program with SIGSEGV, or SIGBUS on macOS for
    // some unmapped addresses.
    if (builtin.os.tag != .windows) {
        const signal = std.mem.trimEnd(u8, rest[ending.len .. rest.len - hint.len], "\n");
        try testing.expect(std.mem.eql(u8, signal, "SEGV") or std.mem.eql(u8, signal, "BUS"));
    }
}

// ── Instrumentation: --instrument=calls and doxa report ──

const callsSource =
    \\function fib(n :: int) returns int {
    \\    if n < 2 then return n
    \\    return fib(n - 1) + fib(n - 2)
    \\}
    \\
    \\entry function main() {
    \\    @print("{fib(10)}")
    \\}
;

/// Runs the installed `doxa` with `args` in `tmp`, in the probe cache, and
/// returns its stdout.
fn doxaStdout(allocator: std.mem.Allocator, tmp: *std.testing.TmpDir, slot: harness.Slot, args: []const []const u8) ![]u8 {
    const io = testing.io;
    const cache_flag = try std.fmt.allocPrint(allocator, "--cache-dir={s}", .{slot.path});
    defer allocator.free(cache_flag);
    var cwd_buffer: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = cwd_buffer[0..try tmp.dir.realPath(io, &cwd_buffer)];
    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);
    const all = try std.mem.concat(allocator, []const u8, &.{ args, &.{cache_flag} });
    defer allocator.free(all);
    const capture = try doxa.run(allocator, io, .{ .args = all, .cwd = cwd });
    defer capture.deinit(allocator);
    if (!capture.succeeded()) {
        std.debug.print("doxa {s} failed ({any}):\n{s}\n{s}\n{s}", .{ args[0], capture.end, capture.stdout, capture.stderr, capture.stuck });
        return error.DoxaFailed;
    }
    return allocator.dupe(u8, capture.stdout);
}

test "instrument: calls are counted per function and reported hottest first" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;
    const io = testing.io;
    try tmp.dir.writeFile(io, .{ .sub_path = "calls.doxa", .data = callsSource });
    const slot: harness.Slot = try .claim(allocator, io, "probe");
    defer slot.release(allocator, io);

    const out = try doxaStdout(allocator, &tmp, slot, &.{ "run", "calls.doxa", "--instrument=calls,lines" });
    defer allocator.free(out);
    try testing.expectEqualStrings("55", std.mem.trim(u8, out, "\r\n"));

    const text = try doxaStdout(allocator, &tmp, slot, &.{ "report", "calls" });
    defer allocator.free(text);
    try expectContains(text, "Calls\n==========================================\n  177\tfib\tcalls.doxa:1:10\n  1\tmain\tcalls.doxa:6:16\n");
    // Each statement at its own start: `fib(10)` takes 89 leaves and 88
    // inner calls.
    try expectContains(text, "Lines\n==========================================\n" ++
        "  177\tcalls.doxa:2:5\tfib\n" ++
        "  89\tcalls.doxa:2:19\tfib\n" ++
        "  88\tcalls.doxa:3:5\tfib\n" ++
        "  1\tcalls.doxa:7:5\tmain\n");
    // The runtime enters `__doxa_init`; the program never calls it.
    try testing.expect(std.mem.indexOf(u8, text, "<globals>") == null);

    // Off means absent: no counter, no registration, no extra global.
    const ll = try emitIrFor(allocator, &tmp, callsSource, "-O0");
    defer allocator.free(ll);
    try testing.expect(std.mem.indexOf(u8, ll, "doxa.counts") == null);
    try testing.expect(std.mem.indexOf(u8, ll, "doxa_instrument") == null);
}

// ── Complexity: --emit-complexity and doxa report ──

const complexitySource =
    \\function label(i :: int) returns string {
    \\    return "item {i}"
    \\}
    \\
    \\entry function main() {
    \\    var names :: string[] is []
    \\    for i while i < 3 do i += 1 {
    \\        var tmp is "t{i}"
    \\        for j while j < 2 do j += 1 {
    \\            @push(names, label(i * j))
    \\        }
    \\        @print(tmp)
    \\    }
    \\    @print("{@length(names)}")
    \\}
;

test "complexity: loop nests, where in-loop allocations land, and calls that allocate" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;
    const io = testing.io;
    try tmp.dir.writeFile(io, .{ .sub_path = "loops.doxa", .data = complexitySource });
    const slot: harness.Slot = try .claim(allocator, io, "probe");
    defer slot.release(allocator, io);

    const out = try doxaStdout(allocator, &tmp, slot, &.{ "run", "loops.doxa", "--emit-complexity" });
    defer allocator.free(out);
    const text = try doxaStdout(allocator, &tmp, slot, &.{ "report", "loops" });
    defer allocator.free(text);

    try expectContains(text, "  2\tmain\tloops.doxa:7:5 > loops.doxa:9:9\n");
    // The pushed element re-homes into `main`'s arena every inner iteration;
    // the interpolated `tmp` lives in its own loop's arena, reset each time.
    try expectContains(text, "  ! loops.doxa:10:13\tmain\tarray_push in the loop at loops.doxa:9:9: main's arena, reclaimed when it returns\n");
    try expectContains(text, "    loops.doxa:8:20\tmain\tstr_concat in the loop at loops.doxa:7:5: this loop's arena, reset every iteration\n");
    try expectContains(text, "  loops.doxa:10:26\tmain\tcalls label (allocates) in the loop at loops.doxa:9:9\n");
    // No counts were asked for, so the report has none.
    try testing.expect(std.mem.indexOf(u8, text, "Calls\n") == null);

    // The findings are a side file: the IR is the same without the flag.
    const with = try emitIrFor(allocator, &tmp, complexitySource, "--emit-complexity");
    defer allocator.free(with);
    const without = try emitIrFor(allocator, &tmp, complexitySource, "-O0");
    defer allocator.free(without);
    try testing.expectEqualStrings(without, with);
}

const transitiveSource =
    \\function parse(n :: int) returns string {
    \\    return "n{n}"
    \\}
    \\
    \\function load(n :: int) returns int {
    \\    return @length(parse(n))
    \\}
    \\
    \\function sum(n :: int) returns int {
    \\    var t :: int is 0
    \\    for i while i < n do i += 1 {
    \\        t += i
    \\    }
    \\    return t
    \\}
    \\
    \\function wrapper(n :: int) returns int {
    \\    return sum(n)
    \\}
    \\
    \\function ping(n :: int) returns int {
    \\    if n <= 0 then return 0
    \\    return pong(n - 1)
    \\}
    \\
    \\function pong(n :: int) returns int {
    \\    return ping(n - 1)
    \\}
    \\
    \\entry function main() {
    \\    var total :: int is 0
    \\    for i while i < 3 do i += 1 {
    \\        total += load(i) + wrapper(i) + ping(i)
    \\    }
    \\    @print("{total}\n")
    \\}
;

test "complexity: a call in a loop names what its callees allocate or repeat" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;
    const io = testing.io;
    try tmp.dir.writeFile(io, .{ .sub_path = "calls.doxa", .data = transitiveSource });
    const slot: harness.Slot = try .claim(allocator, io, "probe");
    defer slot.release(allocator, io);

    const out = try doxaStdout(allocator, &tmp, slot, &.{ "run", "calls.doxa", "--emit-complexity" });
    defer allocator.free(out);
    try testing.expectEqualStrings("7\n", out);
    const text = try doxaStdout(allocator, &tmp, slot, &.{ "report", "calls" });
    defer allocator.free(text);

    // `load` allocates only through `parse`, `wrapper` loops only through
    // `sum`: each finding names the function that does it.
    try expectContains(text, "  calls.doxa:33:18\tmain\tcalls load (allocates through parse) in the loop at calls.doxa:32:5\n");
    try expectContains(text, "  calls.doxa:33:28\tmain\tcalls wrapper (loops through sum) in the loop at calls.doxa:32:5\n");
    // Mutual recursion settles, and a chain that neither allocates nor
    // loops is no finding.
    try testing.expect(std.mem.indexOf(u8, text, "calls ping") == null);
}

const rankedSource =
    \\function make(n :: int) returns string {
    \\    return "n{n}"
    \\}
    \\
    \\entry function main() {
    \\    var cold :: string[] is []
    \\    for i while i < 2 do i += 1 {
    \\        @push(cold, make(i))
    \\    }
    \\    var hot :: string[] is []
    \\    for i while i < 50 do i += 1 {
    \\        @push(hot, make(i))
    \\    }
    \\    @print("{@length(cold)} {@length(hot)}\n")
    \\}
;

test "complexity: with line counts, findings are ranked by how often they ran" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;
    const io = testing.io;
    try tmp.dir.writeFile(io, .{ .sub_path = "ranked.doxa", .data = rankedSource });
    const slot: harness.Slot = try .claim(allocator, io, "probe");
    defer slot.release(allocator, io);

    // Without counts, source order.
    const out = try doxaStdout(allocator, &tmp, slot, &.{ "run", "ranked.doxa", "--emit-complexity" });
    defer allocator.free(out);
    try testing.expectEqualStrings("2 50\n", out);
    const plain = try doxaStdout(allocator, &tmp, slot, &.{ "report", "ranked" });
    defer allocator.free(plain);
    const cold_call = "  ranked.doxa:8:21\tmain\tcalls make (allocates) in the loop at ranked.doxa:7:5";
    const hot_call = "  ranked.doxa:12:20\tmain\tcalls make (allocates) in the loop at ranked.doxa:11:5";
    try testing.expect(std.mem.indexOf(u8, plain, cold_call).? < std.mem.indexOf(u8, plain, hot_call).?);

    // With an `--instrument=lines` run, the 50-iteration loop leads each
    // section, and every row says how often its statement ran.
    const counted_out = try doxaStdout(allocator, &tmp, slot, &.{ "run", "ranked.doxa", "--emit-complexity", "--instrument=lines" });
    defer allocator.free(counted_out);
    const counted = try doxaStdout(allocator, &tmp, slot, &.{ "report", "ranked" });
    defer allocator.free(counted);
    const hot = std.mem.indexOf(u8, counted, hot_call ++ " (ran 50 times)\n") orelse return error.TestExpectedContains;
    const cold = std.mem.indexOf(u8, counted, cold_call ++ " (ran 2 times)\n") orelse return error.TestExpectedContains;
    try testing.expect(hot < cold);
    const hot_push = std.mem.indexOf(u8, counted, "  ! ranked.doxa:12:9\tmain\tarray_push") orelse return error.TestExpectedContains;
    const cold_push = std.mem.indexOf(u8, counted, "  ! ranked.doxa:8:9\tmain\tarray_push") orelse return error.TestExpectedContains;
    try testing.expect(hot_push < cold_push);
}

// ── Memory: --emit-memory and doxa report ──

const memorySource =
    \\function total(xs :: int[]) returns int {
    \\    var sum is 0
    \\    for i while i < @length(xs) do i += 1 {
    \\        sum += xs[i]
    \\    }
    \\    return sum
    \\}
    \\
    \\function name(i :: int) returns string {
    \\    return "n{i}"
    \\}
    \\
    \\function rename(^target :: string, n :: int) {
    \\    for j while j < n do j += 1 {
    \\        target is "r{j}"
    \\    }
    \\}
    \\
    \\entry function main() {
    \\    var last is ""
    \\    for i while i < 3 do i += 1 {
    \\        last is name(i)
    \\    }
    \\    var t is "x"
    \\    rename(^t, 2)
    \\    @print("{last} {t} {total([1, 2])}\n")
    \\    var items :: Item[] is [$Item { count is 1 }]
    \\    sweep(^items)
    \\}
    \\
    \\struct Item {
    \\    public count :: int,
    \\}
    \\
    \\function bump(^it :: Item) {
    \\    it.count += 1
    \\}
    \\
    \\function sweep(^items :: Item[]) {
    \\    each it in ^items {
    \\        bump(^it)
    \\    }
    \\}
;

test "memory: where allocations live, the copies kept and removed, the arenas dropped" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;
    const io = testing.io;
    try tmp.dir.writeFile(io, .{ .sub_path = "mem.doxa", .data = memorySource });
    const slot: harness.Slot = try .claim(allocator, io, "probe");
    defer slot.release(allocator, io);

    const out = try doxaStdout(allocator, &tmp, slot, &.{ "run", "mem.doxa", "--emit-memory", "--emit-complexity" });
    defer allocator.free(out);
    try testing.expectEqualStrings("n2 r1 3\n", out);
    const text = try doxaStdout(allocator, &tmp, slot, &.{ "report", "mem" });
    defer allocator.free(text);

    // The template `name` returns is built where it goes, in its caller's
    // arena, so returning it copies nothing.
    try expectContains(text, "  mem.doxa:10:5\tname\tstring\tin the caller's arena; reclaimed when the caller returns\n");
    try expectContains(text, "  mem.doxa:10:5\tname\tstring\tthe value itself, which already lives there: returned\n");
    // Copies: one stored from a loop into a string variable that outlives
    // it. A template stored through a `^` target is built in the target's
    // arena, so it is no copy. An element lent on from `each … in ^items`
    // lives in an arena known only at run time, so its write-back is the
    // runtime check.
    try expectContains(text, "  mem.doxa:22:9\tmain\tstring\tcopied here: stored to a longer-lived variable\n");
    try expectContains(text, "  mem.doxa:15:9\trename\tstring\tthe value itself, which already lives there: stored to a longer-lived variable\n");
    try expectContains(text, "  mem.doxa:41:9\tsweep\tItem\tcopied at run time unless it already lives there: stored to a longer-lived variable\n");
    // `t is "x"` is a literal: its copy is the value itself.
    try expectContains(text, "\tmain\tstring\tthe value itself, which already lives there: stored to a longer-lived variable\n");
    // `total` allocates nothing: its arenas and its `@caller` are gone.
    try expectContains(text, "  mem.doxa:1:10\ttotal\tthe function's arena: nothing allocates in it\n");
    try expectContains(text, "  mem.doxa:3:5\ttotal\ta loop body's arena: nothing allocates in it\n");
    try expectContains(text, "  total\tits @caller arena: it returns nothing that lives there\n");
    try expectContains(text, " Copies: 3 kept (1 clone, 2 runtime), ");

    // The runtime copy is in a loop, so step 6's findings name it too.
    try expectContains(text, "  mem.doxa:41:9\tsweep\tin the loop at mem.doxa:40:10: a copy the arena pass left to a runtime check\n");

    // A side file only: the IR is the same without the flag.
    const with = try emitIrFor(allocator, &tmp, memorySource, "--emit-memory");
    defer allocator.free(with);
    const without = try emitIrFor(allocator, &tmp, memorySource, "-O0");
    defer allocator.free(without);
    try testing.expectEqualStrings(without, with);
}

// ── String buffers ──

const stringPushSource =
    \\function build(n :: int) returns int {
    \\    var s is ""
    \\    for i while i < n do i += 1 {
    \\        @push(s, "a")
    \\    }
    \\    const t is s
    \\    return @length(t)
    \\}
    \\public entry function main() {
    \\    @print("{build(3)}\n")
    \\}
;

test "string buffers: a push loop appends in place, with no copy and no loop arena" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const ir_text = try emitIrFor(allocator, &tmp, stringPushSource, "--opt=0");
    defer allocator.free(ir_text);
    const body = functionBody(ir_text, "build") orelse return error.FunctionNotEmitted;
    // `s` is a buffer the push grows: nothing builds a
    // new string, nothing copies one out of the loop, and the loop's arenas
    // hold nothing, so they are gone. `const t is s` shares the bytes.
    try testing.expect(std.mem.indexOf(u8, body, "call void @doxa_str_append_string(") != null);
    try testing.expect(std.mem.indexOf(u8, body, "@doxa_str_concat") == null);
    try testing.expect(std.mem.indexOf(u8, body, "@doxa_str_clone") == null);
    try testing.expect(std.mem.indexOf(u8, body, "@doxa_scope_reset") == null);
    // An append that fits copies inline; the runtime call is the slow path.
    try testing.expect(std.mem.indexOf(u8, body, ".append.copy.") != null);

    // Under memcheck every append calls the runtime, which checks the poison
    // of the room it writes.
    const checked = try compileProbe(allocator, &tmp, &.{.{ .path = "probe.doxa", .data = stringPushSource }}, &.{ "--opt=0", "--strip", "--instrument=memcheck" }, "ll");
    defer allocator.free(checked);
    const checked_body = functionBody(checked, "build") orelse return error.FunctionNotEmitted;
    try testing.expect(std.mem.indexOf(u8, checked_body, "call void @doxa_str_append_string(") != null);
    try testing.expect(std.mem.indexOf(u8, checked_body, ".append.copy.") == null);
}

const stringViewSource =
    \\var kept is ""
    \\function window(s :: string) returns int {
    \\    const head is @slice(s, 0, 3)
    \\    return @length(head) + @length(s[1])
    \\}
    \\function keep(s :: string) {
    \\    kept is @slice(s, 1, 2)
    \\}
    \\public entry function main() {
    \\    keep("abcd")
    \\    @print("{window("abcd")} {kept}\n")
    \\}
;

test "string views: a slice or an index allocates nothing; one kept longer is copied" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const ir_text = try emitIrFor(allocator, &tmp, stringViewSource, "--opt=0");
    defer allocator.free(ir_text);
    // `@slice` and `s[i]` are views of the parameter's bytes, so `window`
    // allocates nothing and drops its arena.
    const window = functionBody(ir_text, "window") orelse return error.FunctionNotEmitted;
    // Both are inline: no call at all.
    // The slice is one check and an address: nothing clamps its range.
    try testing.expectEqual(1, std.mem.count(u8, window, ".range.fault.0:"));
    try testing.expect(std.mem.indexOf(u8, window, "phi ") == null);
    // Only the faults (the bounds, the sum's overflow) call out.
    try testing.expectEqual(std.mem.count(u8, window, "call "), std.mem.count(u8, window, "call void @doxa_fault(") + std.mem.count(u8, window, "call i64 @llvm.sadd.sat.") + std.mem.count(u8, window, "call { i64, i1 } @llvm."));
    try testing.expect(std.mem.indexOf(u8, window, "@doxa_str_clone") == null);
    try testing.expect(std.mem.indexOf(u8, window, "@doxa_scope_enter") == null);
    // A view stored into a global outlives the caller's bytes: it is copied
    // into the root arena.
    const keep = functionBody(ir_text, "keep") orelse return error.FunctionNotEmitted;
    try testing.expect(std.mem.indexOf(u8, keep, "@doxa_str_clone") != null);
}

const stringByteEqualitySource =
    \\function count(s :: string, t :: string) returns int {
    \\    var n is 0
    \\    for i while i < @length(s) do i += 1 {
    \\        if s[i] == "e" then n += 1
    \\        if s[i] != t then n += 1
    \\    }
    \\    if t == "x" then n += 1
    \\    if s == t then n += 1
    \\    return n
    \\}
    \\public entry function main() {
    \\    @print("{count("eex", "x")}\n")
    \\}
;

test "string equality: a one-byte side compares bytes inline; others call the runtime" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const ir_text = try emitIrFor(allocator, &tmp, stringByteEqualitySource, "--opt=0");
    defer allocator.free(ir_text);
    const body = functionBody(ir_text, "count") orelse return error.FunctionNotEmitted;
    // `s[i] == "e"`, `s[i] != t` and `t == "x"` compare bytes; only `s == t`,
    // two strings of any length, calls `doxa_str_eq`.
    try testing.expectEqual(@as(usize, 1), std.mem.count(u8, body, "@doxa_str_eq"));
    try testing.expect(std.mem.indexOf(u8, body, "icmp eq i8") != null);
    try testing.expect(std.mem.indexOf(u8, body, "icmp ne i8") != null);
    // A side of unknown length is read only once its length is 1.
    try testing.expect(std.mem.indexOf(u8, body, ".streq.byte.") != null);
}

test "string search: short literals use bounded loads and other needles call the runtime" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;
    const text = try emitIrFor(allocator, &tmp, @embedFile("misc/memory/string_search_and_return.doxa"), "--opt=0");
    defer allocator.free(text);
    const body = functionBody(text, "search") orelse return error.FunctionNotEmitted;
    try expectContains(body, "load i8, ptr ");
    try expectContains(body, "load i16, ptr ");
    try expectContains(body, ".find.slow.");
    // The single-byte tail, a longer literal, a dynamic needle and "".
    try testing.expectEqual(4, std.mem.count(u8, body, "call i64 @doxa_find_str("));

    const pieces = functionBody(text, "pieces") orelse return error.FunctionNotEmitted;
    try expectContains(pieces, "call ptr @doxa_array_new(ptr %p0,");
    try testing.expect(std.mem.indexOf(u8, pieces, "@doxa_array_clone") == null);
    try testing.expect(std.mem.indexOf(u8, pieces, "@doxa_scope_enter") == null);
    for ([_][]const u8{ "mixed", "lent" }) |name| {
        const fallback = functionBody(text, name) orelse return error.FunctionNotEmitted;
        try expectContains(fallback, "call ptr @doxa_array_clone(ptr %p0,");
    }
}

const stringJoinSource =
    \\function line(i :: int, name :: string) returns string {
    \\    const x is @float(i) + 0.25
    \\    return "{i}: {x} {name}|"
    \\}
    \\function fresh() returns string {
    \\    return @pack([0x68, 0x69])
    \\}
    \\function held(bytes :: byte[]) returns string {
    \\    return @pack(bytes)
    \\}
    \\public entry function main() {
    \\    @print("{line(3, "n")} {fresh()} {held([0x6F, 0x6B])}\n")
    \\}
;

test "string joins: an interpolation is one allocation; @pack of a fresh array keeps its bytes" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const ir_text = try emitIrFor(allocator, &tmp, stringJoinSource, "--opt=0");
    defer allocator.free(ir_text);
    // The int and the float are written into the one string the template
    // makes; no piece is a string of its own.
    const line = functionBody(ir_text, "line") orelse return error.FunctionNotEmitted;
    try testing.expectEqual(@as(usize, 1), std.mem.count(u8, line, "call void @doxa_str_concat("));
    try testing.expect(std.mem.indexOf(u8, line, "@doxa_int_to_string") == null);
    try testing.expect(std.mem.indexOf(u8, line, "@doxa_float_to_string") == null);
    // A fresh array's bytes become the string; a held array's are copied,
    // since its binding could still write them (Phase 4).
    const fresh = functionBody(ir_text, "fresh") orelse return error.FunctionNotEmitted;
    try testing.expect(std.mem.indexOf(u8, fresh, "@doxa_array_new") != null);
    try testing.expect(std.mem.indexOf(u8, fresh, "@doxa_pack_bytes") == null);
    const held = functionBody(ir_text, "held") orelse return error.FunctionNotEmitted;
    try testing.expect(std.mem.indexOf(u8, held, "@doxa_pack_bytes") != null);
}

// ── Block arenas ──

const blockSource =
    \\function pick(id :: int) returns int {
    \\    var result :: int is 0
    \\    {
    \\        const list is [id, id + 1, id + 2]
    \\        result is list[1]
    \\    }
    \\    return result
    \\}
    \\
    \\function early(id :: int) returns string {
    \\    {
    \\        const t is "x{id}"
    \\        if id > 2 then return t
    \\    }
    \\    return "small"
    \\}
    \\
    \\function quiet(id :: int) returns int {
    \\    var r :: int is 0
    \\    {
    \\        r is id * 2
    \\    }
    \\    return r
    \\}
    \\
    \\entry function main() {
    \\    @print("{pick(7)} {early(5)} {early(1)} {quiet(4)}\n")
    \\}
;

test "block arenas: a block reclaims what it allocates at its `}` and on every edge out" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;
    const io = testing.io;
    try tmp.dir.writeFile(io, .{ .sub_path = "blk.doxa", .data = blockSource });
    const slot: harness.Slot = try .claim(allocator, io, "probe");
    defer slot.release(allocator, io);

    const out = try doxaStdout(allocator, &tmp, slot, &.{ "run", "blk.doxa", "--emit-memory" });
    defer allocator.free(out);
    try testing.expectEqualStrings("8 x5 small 8\n", out);
    const text = try doxaStdout(allocator, &tmp, slot, &.{ "report", "blk" });
    defer allocator.free(text);

    // The list lives in the block's arena, reclaimed at its `}`, not when
    // `pick` returns.
    try expectContains(text, "  blk.doxa:4:23\tpick\tint[]\tin a block's arena; reclaimed when the block ends (line 6)\n");
    // A `return` out of the block closes it too, after copying `t` out.
    try expectContains(text, "  blk.doxa:12:20\tearly\tstring\tin a block's arena; reclaimed when the block ends (lines 13, 14)\n");
    try expectContains(text, "  blk.doxa:13:24\tearly\tstring\tcopied here: returned\n");
    // A block that allocates nothing opens no arena; the bare `then return t`
    // is no block of its own.
    try expectContains(text, "  blk.doxa:20:5\tquiet\ta block's arena: nothing allocates in it\n");
    try testing.expect(std.mem.indexOf(u8, text, "early\ta block's arena: nothing allocates in it") == null);
}

// ── Retention ──

const retentionSource =
    \\var log :: string[] is []
    \\
    \\function record(n :: int) {
    \\    for i while i < n do i += 1 {
    \\        @push(log, "entry-{i}")
    \\    }
    \\}
    \\
    \\function joined(n :: int) returns string {
    \\    var s :: string is ""
    \\    for i while i < n do i += 1 {
    \\        s is s + "x"
    \\    }
    \\    return s
    \\}
    \\
    \\function scoped(n :: int) returns int {
    \\    var total :: int is 0
    \\    for i while i < n do i += 1 {
    \\        {
    \\            const t is "t{i}"
    \\            total += @length(t)
    \\        }
    \\    }
    \\    return total
    \\}
    \\
    \\entry function main() {
    \\    record(3)
    \\    @print("{@length(log)} {joined(4)} {scoped(3)}\n")
    \\}
;

test "retention: what a loop makes that no iteration reclaims, and what it grew the root by" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;
    const io = testing.io;
    try tmp.dir.writeFile(io, .{ .sub_path = "ret.doxa", .data = retentionSource });
    const slot: harness.Slot = try .claim(allocator, io, "probe");
    defer slot.release(allocator, io);

    // Static rows alone.
    const out = try doxaStdout(allocator, &tmp, slot, &.{ "run", "ret.doxa", "--emit-memory" });
    defer allocator.free(out);
    try testing.expectEqualStrings("3 xxxx 6\n", out);
    const text = try doxaStdout(allocator, &tmp, slot, &.{ "report", "ret" });
    defer allocator.free(text);
    // A push into a global in a loop grows the root every iteration.
    try expectContains(text, "  ret.doxa:5:9\trecord\tstring\tin the loop at ret.doxa:4:5: escapes into global `log`, kept until the program ends\n");
    // An append to a string variable grows its buffer in the function's
    // arena: an allocation, not something every iteration makes and keeps
    // (B034).
    try expectContains(text, "  ret.doxa:12:9\tjoined\tstring\tin joined's arena; reclaimed when it returns (line 14)\n");
    try testing.expect(std.mem.indexOf(u8, text, "\tjoined\tstring\tin the loop at") == null);
    // What a block in the loop allocates is reclaimed every iteration.
    try testing.expect(std.mem.indexOf(u8, text, "\tscoped\tstring\tin the loop at") == null);

    // With a memtrace run, each row says what it held, and the root's growth
    // is named by site: three strings of 7 bytes into `log`, and the buffer
    // of 128 bytes that the first push into an empty array makes.
    const traced = try doxaStdout(allocator, &tmp, slot, &.{ "run", "ret.doxa", "--emit-memory", "--instrument=memtrace" });
    defer allocator.free(traced);
    const joined_text = try doxaStdout(allocator, &tmp, slot, &.{ "report", "ret" });
    defer allocator.free(joined_text);
    try expectContains(joined_text, "escapes into global `log`, kept until the program ends (this run: 149 B in 4 allocations, 149 B into the root arena)\n");
    // The template pushed into the global's array is built in the array's
    // arena: an allocation there, with no copy after it.
    try expectContains(joined_text, "  21 B\tret.doxa:5:9\trecord\talloc\n");

    // A side file only: the IR is the same without the flag.
    const with = try emitIrFor(allocator, &tmp, retentionSource, "--emit-memory");
    defer allocator.free(with);
    const without = try emitIrFor(allocator, &tmp, retentionSource, "-O0");
    defer allocator.free(without);
    try testing.expectEqualStrings(without, with);
}

// ── Memory trace: --instrument=memtrace ──

const memtraceSource =
    \\function fresh(^dst :: int[], n :: int) {
    \\    dst is [n, n]
    \\}
    \\
    \\function keep(^dst :: int[], src :: int[]) {
    \\    dst is src
    \\}
    \\
    \\entry function main() {
    \\    var a :: int[] is []
    \\    for i while i < 3 do i += 1 {
    \\        fresh(^a, i)
    \\    }
    \\    var b :: int[] is [7]
    \\    keep(^a, b)
    \\    var text :: string is @string(b)
    \\    @print("{@length(a)} {text}\n")
    \\    var items :: Item[] is [$Item { count is 1 }]
    \\    sweep(^items)
    \\}
    \\
    \\struct Item {
    \\    public count :: int,
    \\}
    \\
    \\function bump(^it :: Item) {
    \\    it.count += 1
    \\}
    \\
    \\function sweep(^items :: Item[]) {
    \\    each it in ^items {
    \\        bump(^it)
    \\    }
    \\}
;

test "memtrace: runtime-checked copies, arenas opened and reset, bytes by site" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;
    const io = testing.io;
    try tmp.dir.writeFile(io, .{ .sub_path = "trace.doxa", .data = memtraceSource });
    const slot: harness.Slot = try .claim(allocator, io, "probe");
    defer slot.release(allocator, io);

    const out = try doxaStdout(allocator, &tmp, slot, &.{ "run", "trace.doxa", "--instrument=memtrace" });
    defer allocator.free(out);
    try testing.expectEqualStrings("1 [7]\n", out);
    const text = try doxaStdout(allocator, &tmp, slot, &.{ "report", "trace" });
    defer allocator.free(text);

    // A store through `^` of a fresh value is a static clone: `fresh`'s new
    // array lives in an arena it opened, which the `^` argument's outlives.
    // `keep` stores a parameter, a value its caller still holds, which plain
    // stores always copy: a static clone too. Neither is checked at run time.
    // The element `sweep` lends on lives in an arena known only at run time;
    // its write-back is checked, and keeps the element where it already is.
    try expectContains(text, "\ttrace.doxa:6:5\tkeep\tclone\n");
    try testing.expect(std.mem.indexOf(u8, text, "kept\ttrace.doxa:2:5\tfresh") == null);
    try testing.expect(std.mem.indexOf(u8, text, "kept\ttrace.doxa:6:5\tkeep") == null);
    try expectContains(text, "  0 copied, 1 kept\ttrace.doxa:32:9\tsweep\n");
    // `fresh` opens its arena once a call; the loop resets its body's twice
    // an iteration (at the top and before the step).
    try expectContains(text, "\t3 opened, 0 resets\ttrace.doxa:1:10\tfresh\n");
    try expectContains(text, "\t1 opened, 6 resets\ttrace.doxa:11:5\tmain\n");
    // Every byte the copies took is counted to the copy's own site, and
    // `fresh`'s literal is gone with each call: its peak is one call's.
    try expectContains(text, "\ttrace.doxa:2:5\tfresh\tclone\n");
    try expectContains(text, "\ttrace.doxa:2:12\tfresh\talloc\n");
    // Text renders in its destination arena and is trimmed there: `[7]` is
    // three bytes, asked for by the `@string` that made it.
    const site = std.mem.indexOf(u8, text, "\ttrace.doxa:16:27\tmain\talloc\n") orelse return error.TestUnexpectedResult;
    const row = text[(std.mem.lastIndexOfScalar(u8, text[0..site], '\n') orelse 0) + 1 .. site];
    try testing.expect(std.mem.startsWith(u8, row, "  3 B\t1 alloc\t"));

    // The trace is present only when asked for.
    const traced = try emitIrFor(allocator, &tmp, memtraceSource, "--instrument=memtrace");
    defer allocator.free(traced);
    try expectContains(traced, "store i32 0, ptr @doxa_memtrace_site");
    const plain = try emitIrFor(allocator, &tmp, memtraceSource, "-O0");
    defer allocator.free(plain);
    try testing.expect(std.mem.indexOf(u8, plain, "doxa_memtrace_site") == null);
}

// ── Memory check: --instrument=memcheck ──

test "memcheck: a program that reads only live memory runs as it does unchecked" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;
    const io = testing.io;
    try tmp.dir.writeFile(io, .{ .sub_path = "checked.doxa", .data = memorySource });
    const slot: harness.Slot = try .claim(allocator, io, "probe");
    defer slot.release(allocator, io);

    // Reclaimed arenas are kept, and every read checks it is
    // not in one: the verifier's arena rules say none is, and this run
    // holds the runtime to them.
    const out = try doxaStdout(allocator, &tmp, slot, &.{ "run", "checked.doxa", "--instrument=memcheck" });
    defer allocator.free(out);
    try testing.expectEqualStrings("n2 r1 3\n", out);

    const checked = try emitIrFor(allocator, &tmp, memorySource, "--instrument=memcheck");
    defer allocator.free(checked);
    try expectContains(checked, "call void @doxa_memcheck(ptr ");
    const plain = try emitIrFor(allocator, &tmp, memorySource, "-O0");
    defer allocator.free(plain);
    try testing.expect(std.mem.indexOf(u8, plain, "doxa_memcheck") == null);
}

/// Zig that keeps what it is lent, and Zig that reclaims an arena still in use.
const keepSource =
    \\const std = @import("std");
    \\var text: []const u8 = "";
    \\var numbers: []const i64 = &.{};
    \\var seen: i64 = 0;
    \\pub fn keep(t: []const u8, n: []const i64) void {
    \\    text = t;
    \\    numbers = n;
    \\}
    \\pub fn again() []const u8 {
    \\    return text;
    \\}
    \\pub fn sum() i64 {
    \\    var total: i64 = 0;
    \\    for (numbers) |n| total += n;
    \\    return total;
    \\}
    \\pub fn write() void {
    \\    @constCast(numbers)[0] = 1;
    \\}
    \\fn look() void {
    \\    seen = text[0];
    \\}
    \\pub fn elsewhere() i64 {
    \\    const thread = std.Thread.spawn(.{}, look, .{}) catch return -1;
    \\    thread.join();
    \\    return seen;
    \\}
    \\extern fn doxa_scope_root() *anyopaque;
    \\extern fn doxa_scope_reset(*anyopaque) void;
    \\pub fn wreck() void {
    \\    doxa_scope_reset(doxa_scope_root());
    \\}
;

const lendSource =
    \\module Keep from "./keep.zig"
    \\var held :: string is ""
    \\function lend(n :: int) {
    \\    const text is "text {n}"
    \\    var numbers :: int[] is []
    \\    each i in 0 to n { @push(numbers, i) }
    \\    Keep.keep(text, numbers)
    \\}
    \\entry function main() {
    \\    held is "held {@length(held)}"
    \\    lend(3)
    \\
;

test "memcheck: a use of reclaimed memory faults, and says where it came from" {
    const text_from = "  allocated at probe.doxa:4:19\n  reclaimed at probe.doxa:3:10, when the function or block it belonged to ended\n";
    const numbers_from = "  allocated at probe.doxa:6:24\n  reclaimed at probe.doxa:3:10, when the function or block it belonged to ended\n";
    const copy = "  A Zig function may use what it is given only until it returns. Copy what it keeps.\n";
    const cases = [_]struct { use: []const u8, status: u8 = 1, stderr: []const u8 }{
        // The bytes are read by the wrapper that copies the returned string.
        .{ .use = "    @print(Keep.again())\n}\n", .stderr = "Zig code used memory its arena reclaimed at probe.doxa:12:12\n" ++ text_from ++ copy },
        .{ .use = "    @print(\"{Keep.sum()}\")\n}\n", .stderr = "Zig code used memory its arena reclaimed at probe.doxa:12:14\n" ++ numbers_from ++ copy },
        .{ .use = "    Keep.write()\n}\n", .stderr = "Zig code used memory its arena reclaimed at probe.doxa:12:5\n" ++ numbers_from ++ copy },
        // Another thread's work has no place in the program.
        .{ .use = "    @print(\"{Keep.elsewhere()}\")\n}\n", .stderr = "Zig code used memory its arena reclaimed\n" ++ text_from ++ copy },
        // The program's own read, as a compiler bug would leave it.
        .{
            .use = "    Keep.wreck()\n    @print(held)\n}\n",
            .status = 2,
            .stderr = "Use of memory its arena reclaimed at probe.doxa:13:5\n  allocated at probe.doxa:10:5\n  reclaimed at probe.doxa:12:5, when an iteration of its loop ended\n" ++
                "  This is a bug in Doxa, not in the program. Please report it.\n",
        },
    };
    const allocator = testing.allocator;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.writeFile(testing.io, .{ .sub_path = "keep.zig", .data = keepSource });
    for (cases) |case| {
        const source = try std.mem.concat(allocator, u8, &.{ lendSource, case.use });
        defer allocator.free(source);
        const run = try runFaultStatus(allocator, &tmp, source, &.{ "--strip", "--instrument=memcheck" });
        defer allocator.free(run.stderr);
        errdefer std.debug.print("{s}\n{s}", .{ case.use, run.stderr });
        try testing.expectEqualStrings(case.stderr, run.stderr);
        try testing.expect(run.end == .exited and run.end.exited == case.status);
    }
}

test "memcheck: doxa report gives the result, as text and as JSON" {
    const allocator = testing.allocator;
    const io = testing.io;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.writeFile(io, .{ .sub_path = "keep.zig", .data = keepSource });
    try tmp.dir.writeFile(io, .{ .sub_path = "stale.doxa", .data = lendSource ++ "    Keep.write()\n}\n" });
    // More arenas than the check keeps: the oldest are let go, and it says so.
    try tmp.dir.writeFile(io, .{ .sub_path = "churn.doxa", .data =
        \\function size(n :: int) returns int {
        \\    const text is "number {n}"
        \\    return @length(text)
        \\}
        \\entry function main() {
        \\    var total is 0
        \\    each i in 0 to 40000 { total += size(i) }
        \\    @print("{total}")
        \\}
    });
    const slot: harness.Slot = try .claim(allocator, io, "probe");
    defer slot.release(allocator, io);

    const churned = try doxaStdout(allocator, &tmp, slot, &.{ "run", "churn.doxa", "--instrument=memcheck" });
    defer allocator.free(churned);
    const passed = try doxaStdout(allocator, &tmp, slot, &.{ "report", "churn.doxa" });
    defer allocator.free(passed);
    try expectContains(passed, "Passed: nothing used memory after its arena reclaimed it, and no Zig function changed its arguments.\n");
    try expectContains(passed, " oldest reclaimed buffers were let go");

    const cache_flag = try std.fmt.allocPrint(allocator, "--cache-dir={s}", .{slot.path});
    defer allocator.free(cache_flag);
    var cwd_buffer: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = cwd_buffer[0..try tmp.dir.realPath(io, &cwd_buffer)];
    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);
    const run = try doxa.run(allocator, io, .{ .args = &.{ "run", "stale.doxa", "--instrument=memcheck", cache_flag }, .cwd = cwd });
    defer run.deinit(allocator);
    try testing.expect(run.end == .exited and run.end.exited == 1);
    const json = try doxaStdout(allocator, &tmp, slot, &.{ "report", "stale.doxa", "--json" });
    defer allocator.free(json);
    const Result = struct { profile: struct { memcheck: struct {
        passed: bool,
        fault: struct { kind: []const u8, used_at: []const u8, allocated_at: []const u8, reclaimed_at: []const u8, reclaimed_by: []const u8 },
    } } };
    const parsed = try std.json.parseFromSlice(Result, allocator, json, .{ .ignore_unknown_fields = true });
    defer parsed.deinit();
    const result = parsed.value.profile.memcheck;
    try testing.expect(!result.passed);
    try testing.expectEqualStrings("zig_use_after_reclaim", result.fault.kind);
    try testing.expectEqualStrings("stale.doxa:12:5", result.fault.used_at);
    try testing.expectEqualStrings("stale.doxa:6:24", result.fault.allocated_at);
    try testing.expectEqualStrings("stale.doxa:3:10", result.fault.reclaimed_at);
    try testing.expectEqualStrings("exit", result.fault.reclaimed_by);
}

test "memcheck: a Zig function that changes its argument fails the check, in the report too" {
    const allocator = testing.allocator;
    const io = testing.io;
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    try tmp.dir.writeFile(io, .{ .sub_path = "pokes.doxa", .data =
        \\zig Raw {
        \\    pub fn poke(xs: []const i64) void {
        \\        @constCast(xs)[1] = 666;
        \\    }
        \\}
        \\entry function main() {
        \\    const xs is [1, 2, 3]
        \\    Raw.poke(xs)
        \\}
    });
    const slot: harness.Slot = try .claim(allocator, io, "probe");
    defer slot.release(allocator, io);
    const cache_flag = try std.fmt.allocPrint(allocator, "--cache-dir={s}", .{slot.path});
    defer allocator.free(cache_flag);
    var cwd_buffer: [std.fs.max_path_bytes]u8 = undefined;
    const cwd = cwd_buffer[0..try tmp.dir.realPath(io, &cwd_buffer)];
    const doxa: harness.Doxa = try .init(allocator, io);
    defer doxa.deinit(allocator);

    const fault = "Zig function changed an argument it borrows at pokes.doxa:8:5\n" ++
        "  A Zig function may only read the strings and arrays it is given. Copy what it changes.\n";
    const run = try doxa.run(allocator, io, .{ .args = &.{ "run", "pokes.doxa", "--instrument=memcheck", "--strip", cache_flag }, .cwd = cwd });
    defer run.deinit(allocator);
    try testing.expect(run.end == .exited and run.end.exited == 1);
    try testing.expectEqualStrings(fault, run.stderr);

    const report = try doxaStdout(allocator, &tmp, slot, &.{ "report", "pokes.doxa" });
    defer allocator.free(report);
    try expectContains(report, "FAILED: " ++ fault);
}

// ── Debug info: every Doxa type is described ──

const containerSource =
    \\enum Color {
    \\    Red,
    \\    Green,
    \\    Blue,
    \\}
    \\
    \\var flag :: int | string
    \\var tint is true
    \\var c is Color.Blue
    \\
    \\entry function main() {
    \\    var dynamic is [1, 2, 3]
    \\    var fixed :: int[3] is [1, 2, 3]
    \\    c is Color.Red
    \\    flag is 1
    \\    tint is false
    \\    @print("{dynamic[0]} {fixed[1]} {@length(dynamic)}")
    \\}
;

test "debug info: arrays, unions and enumerations are described" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;

    const ll = try compileProbe(allocator, &tmp, &.{.{ .path = "probe.doxa", .data = containerSource }}, &.{}, "ll");
    defer allocator.free(ll);

    // Each function names its return and parameter types.
    try expectContains(ll, "!DISubroutineType(types: !");
    // A fixed array is an array of its element with its extent.
    try expectContains(ll, "!DICompositeType(tag: DW_TAG_array_type, baseType: !");
    try expectContains(ll, "!DISubrange(count: 3)");
    // A dynamic array is its header, with a typed data pointer and a length.
    try expectContains(ll, "!DICompositeType(tag: DW_TAG_structure_type, name: \"array\", ");
    try expectContains(ll, "!DIDerivedType(tag: DW_TAG_member, name: \"data\", ");
    // A union or group is the box, whose tag is the DoxaTag enumeration,
    // read from the runtime's own enum.
    try expectContains(ll, "!DICompositeType(tag: DW_TAG_structure_type, name: \"value\", ");
    try expectContains(ll, "!DICompositeType(tag: DW_TAG_enumeration_type, name: \"tag\", ");
    try expectContains(ll, "!DIEnumerator(name: \"Function\", value: 9)");
    try testing.expect(std.mem.indexOf(u8, ll, "!DIEnumerator(name: \"Map\"") == null);
    // An enum and a tetra are enumerations of their values.
    try expectContains(ll, "!DICompositeType(tag: DW_TAG_enumeration_type, name: \"Color\", ");
    try expectContains(ll, "!DIEnumerator(name: \"Blue\", value: 2)");
    try expectContains(ll, "!DICompositeType(tag: DW_TAG_enumeration_type, name: \"tetra\", ");
}

fn expectContains(haystack: []const u8, needle: []const u8) !void {
    if (std.mem.indexOf(u8, haystack, needle) != null) return;
    std.debug.print("expected `{s}` in:\n{s}\n", .{ needle, haystack });
    return error.TestExpectedContains;
}

/// The `!DILocation` node at `line:column`, through its closing parenthesis.
fn keyLocation(ll: []const u8, line: u32, column: u32) ?[]const u8 {
    var buf: [64]u8 = undefined;
    const needle = std.fmt.bufPrint(&buf, "!DILocation(line: {d}, column: {d}, ", .{ line, column }) catch return null;
    const at = std.mem.indexOf(u8, ll, needle) orelse return null;
    const end = std.mem.indexOfScalarPos(u8, ll, at, ')') orelse return null;
    return ll[at .. end + 1];
}

/// Compiles `source` for Windows with `flags` and returns the file beside
/// the output binary with extension `ext`.
fn compileProbeOutput(allocator: std.mem.Allocator, tmp: *std.testing.TmpDir, source: []const u8, flags: []const []const u8, ext: []const u8) ![]u8 {
    const all = try std.mem.concat(allocator, []const u8, &.{ flags, &.{ "--arch=x86_64", "--os=windows" } });
    defer allocator.free(all);
    const ll = try compileProbe(allocator, tmp, &.{.{ .path = "probe.doxa", .data = source }}, all, "ll");
    defer allocator.free(ll);
    return firstOutput(allocator, tmp, ext);
}

/// The first `probe-*` file with extension `ext` beside the invocation
/// directory.
fn firstOutput(allocator: std.mem.Allocator, tmp: *std.testing.TmpDir, ext: []const u8) ![]u8 {
    // `-o <stem>` names the binary, and its side files, beside the invocation
    // directory.
    var dir = try tmp.dir.openDir(testing.io, ".", .{ .iterate = true });
    defer dir.close(testing.io);
    var it = dir.iterate();
    while (try it.next(testing.io)) |entry| {
        if (std.mem.endsWith(u8, entry.name, ext) and std.mem.startsWith(u8, entry.name, "probe-")) {
            return dir.readFileAlloc(testing.io, entry.name, allocator, .unlimited);
        }
    }
    return error.NoSuchOutput;
}

/// The contents of the section named `name` in the little-endian ELF64 file
/// `file`, if it has one. The section headers decide it, not the bytes: the
/// runtime's own code holds section names and `.debug` paths as strings.
fn section(file: []const u8, name: []const u8) ?[]const u8 {
    const Shdr = std.elf.Elf64_Shdr;
    const header = std.mem.bytesToValue(std.elf.Elf64_Ehdr, file[0..@sizeOf(std.elf.Elf64_Ehdr)]);
    const headers = file[@intCast(header.e_shoff)..];
    const strings_header = std.mem.bytesToValue(Shdr, headers[header.e_shstrndx * @sizeOf(Shdr) ..][0..@sizeOf(Shdr)]);
    const strings = file[@intCast(strings_header.sh_offset)..][0..@intCast(strings_header.sh_size)];
    for (0..header.e_shnum) |i| {
        const s = std.mem.bytesToValue(Shdr, headers[i * @sizeOf(Shdr) ..][0..@sizeOf(Shdr)]);
        if (s.sh_type == std.elf.SHT_NULL) continue;
        const start = strings[s.sh_name..];
        if (!std.mem.eql(u8, start[0..std.mem.indexOfScalar(u8, start, 0).?], name)) continue;
        if (s.sh_type == std.elf.SHT_NOBITS) return &.{};
        return file[@intCast(s.sh_offset)..][0..@intCast(s.sh_size)];
    }
    return null;
}

/// The `NT_GNU_BUILD_ID` note's ID in `file`, if it has one.
fn buildId(file: []const u8) ?[]const u8 {
    const note = section(file, ".note.gnu.build-id") orelse return null;
    const name_size = std.mem.readInt(u32, note[0..4], .little);
    const id_size = std.mem.readInt(u32, note[4..8], .little);
    if (std.mem.readInt(u32, note[8..12], .little) != std.elf.NT_GNU_BUILD_ID) return null;
    const id_start = 12 + std.mem.alignForward(usize, name_size, 4);
    return note[id_start..][0..id_size];
}

fn hasSection(file: []const u8, name: []const u8) !bool {
    return section(file, name) != null;
}

/// Compiles `source` for Linux with `flags` and returns the output with
/// extension `ext`: the binary (`""`), or its debug information (`.debug`).
fn compileProbeLinux(allocator: std.mem.Allocator, tmp: *std.testing.TmpDir, source: []const u8, flags: []const []const u8, ext: []const u8) ![]u8 {
    const all = try std.mem.concat(allocator, []const u8, &.{ flags, &.{ "--arch=x86_64", "--os=linux" } });
    defer allocator.free(all);
    const ll = try compileProbe(allocator, tmp, &.{.{ .path = "probe.doxa", .data = source }}, all, "ll");
    defer allocator.free(ll);
    if (ext.len != 0) return firstOutput(allocator, tmp, ext);
    // The binary has no extension: the one `probe-*` file without a dot.
    var dir = try tmp.dir.openDir(testing.io, ".", .{ .iterate = true });
    defer dir.close(testing.io);
    var it = dir.iterate();
    while (try it.next(testing.io)) |entry| {
        if (std.mem.startsWith(u8, entry.name, "probe-") and std.mem.indexOfScalar(u8, entry.name, '.') == null) {
            return dir.readFileAlloc(testing.io, entry.name, allocator, .unlimited);
        }
    }
    return error.NoSuchOutput;
}

// ── Intrinsics ──

const intrinsicSource =
    \\function least(a :: int, b :: int) returns int { return @min(a, b) }
    \\function whole(x :: float) returns float { return @floor(x) }
    \\function last(^xs :: int[]) returns int { return @pop(xs) }
    \\function empty(^xs :: int[]) { @clear(xs) }
    \\function nearest(xs :: int[], i :: int) returns int {
    \\    return @max(0, @min(i, 9)) + 1
    \\}
    \\public entry function main() {
    \\    var xs is [3, 1, 2]
    \\    @print("{least(xs[0], xs[1])} {whole(@float(xs[0]) / 2.0)} {last(^xs)} {nearest(xs, xs[0])}\n")
    \\    empty(^xs)
    \\}
;

const textSource =
    \\function comma(s :: string) returns int { return @find(s, ",") }
    \\function join(n :: int) returns string {
    \\    var out is ""
    \\    for i while i < n do i += 1 { @push(out, "ab") }
    \\    return out
    \\}
    \\public entry function main() { @print("{comma(join(3))}\\n") }
;

test "strings: a one-byte search tests a word, and an append keeps its buffer's address" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;
    const text = try emitIrFor(allocator, &tmp, textSource, "--opt=0");
    defer allocator.free(text);
    try expectContains(functionBody(text, "comma") orelse return error.FunctionNotEmitted, "@llvm.cttz.i64(");

    // The runtime is given a copy of the buffer, which is stored back: given
    // the buffer's own address, LLVM would reload the length on each append.
    const join = functionBody(text, "join") orelse return error.FunctionNotEmitted;
    const call = std.mem.indexOf(u8, join, "call void @doxa_str_append_string(") orelse return error.TestExpectedContains;
    var args = std.mem.splitSequence(u8, join[call..], ", ptr ");
    _ = args.next();
    const copy = args.next() orelse return error.TestExpectedContains;
    const reload = try std.fmt.allocPrint(allocator, "load %DoxaStringBuffer, ptr {s}\n", .{copy});
    defer allocator.free(reload);
    try expectContains(join[call..], reload);

    // A word's lowest set bit is its first byte only on a little-endian target.
    // The runtime need not build for this one; only the IR is read.
    const big = try probeArtifact(allocator, &tmp, &.{.{ .path = "probe.doxa", .data = textSource }}, &.{ "--arch=s390x", "--os=linux", "--opt=0", "--strip" }, "ll", .ir_only);
    defer allocator.free(big);
    const bytewise = functionBody(big, "comma") orelse return error.FunctionNotEmitted;
    try testing.expect(std.mem.indexOf(u8, bytewise, "cttz") == null);
    try expectContains(bytewise, "load i8, ptr ");
}

test "intrinsics: each is its own instructions, with at most one check and no runtime call" {
    var tmp = testing.tmpDir(.{});
    defer tmp.cleanup();
    const allocator = testing.allocator;
    const text = try emitIrFor(allocator, &tmp, intrinsicSource, "--opt=0");
    defer allocator.free(text);

    // No branch at all, and `@floor` is LLVM's.
    for ([_][]const u8{ "least", "whole", "empty" }) |name| {
        const body = functionBody(text, name) orelse return error.FunctionNotEmitted;
        try testing.expect(std.mem.indexOf(u8, body, "br i1") == null);
        try testing.expect(std.mem.indexOf(u8, body, "@doxa_") == null);
    }
    // `@pop` loads the element and shortens the array itself.
    const last = functionBody(text, "last") orelse return error.FunctionNotEmitted;
    try testing.expectEqual(1, std.mem.count(u8, last, "br i1"));
    try testing.expectEqual(1, std.mem.count(u8, last, "@doxa_"));
    try expectContains(last, "@doxa_fault(");
    // Their ranges discharge a check that depends on them.
    try testing.expectEqual(0, try intChecks(text, "nearest"));
}
