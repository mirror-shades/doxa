//! The register HIR's builder, textual form and verifier, on functions built
//! by hand (`docs/architecture.md`). Each well-formed function is pinned by
//! its exact text; each verifier rule by a function that breaks it.

const std = @import("std");
const testing = std.testing;

const ir = @import("../src/codegen/hir/register/ir.zig");
const builder_mod = @import("../src/codegen/hir/register/builder.zig");
const print = @import("../src/codegen/hir/register/print.zig");
const verify = @import("../src/codegen/hir/register/verify.zig");
const arenas = @import("../src/codegen/hir/register/arenas.zig");
const frame = @import("../src/codegen/hir/register/frame.zig");
const empty = @import("../src/codegen/hir/register/empty.zig");
const sink = @import("../src/codegen/hir/register/sink.zig");

const FunctionBuilder = builder_mod.FunctionBuilder;
const Type = ir.Type;

const no_program = ir.Program{
    .functions = &.{},
    .function_names = &.{},
    .zig_functions = &.{},
    .zig_function_names = &.{},
    .globals = &.{},
    .struct_fields = &.{},
    .group_members = &.{},
};

fn text(alloc: std.mem.Allocator, program: *const ir.Program, f: *const ir.Function) ![]const u8 {
    var out = std.Io.Writer.Allocating.init(alloc);
    try print.writeFunction(&out.writer, program, f, .{});
    return out.written();
}

fn expectValid(alloc: std.mem.Allocator, program: *const ir.Program, f: *const ir.Function) !void {
    if (try verify.verify(alloc, program, f)) |fault| {
        var out = std.Io.Writer.Allocating.init(alloc);
        try verify.writeFault(&out.writer, program, f, fault);
        std.debug.print("{s}", .{out.written()});
        return error.UnexpectedFault;
    }
}

fn expectFault(alloc: std.mem.Allocator, program: *const ir.Program, f: *const ir.Function, needle: []const u8) !void {
    const fault = (try verify.verify(alloc, program, f)) orelse return error.ExpectedFault;
    if (std.mem.indexOf(u8, fault.message, needle) == null) {
        std.debug.print("fault: {s}\nexpected it to contain: {s}\n", .{ fault.message, needle });
        return error.WrongFault;
    }
}

const int: Type = .of(.Int);
const string: Type = .of(.String);
/// The span of a hand-built function: its spans are not what these tests pin.
const here: ir.SrcSpan = .{ .module = 0, .line = 1, .column = 1 };

test "register hir: straight-line code" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();

    var b = try FunctionBuilder.init(a, "add", .Int, here);
    const x = try b.addParam(int, .value);
    const y = try b.addParam(int, .value);
    const sum = try b.define(.{ .arith = .{ .op = .Add, .lhs = x, .rhs = y } }, int);
    try b.ret(sum);
    const f = try b.finish();

    try expectValid(a, &no_program, &f);
    try testing.expectEqualStrings(
        \\fn add(%0: int, %1: int) -> int
        \\b0(%0: int, %1: int):
        \\    %2 = arith.Add %0, %1
        \\    return %2
        \\
    , try text(a, &no_program, &f));
}

fn typeText(alloc: std.mem.Allocator, t: ir.HIRType) ![]const u8 {
    var out = std.Io.Writer.Allocating.init(alloc);
    try print.writeHIRType(&out.writer, &no_program, t);
    return out.written();
}

test "register hir: an array type is written with its outer dimension first (B079)" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();

    const int_t: ir.HIRType = .Int;
    const row2: ir.HIRType = .{ .Array = .{ .element = &int_t, .size = 2 } };
    const dyn_row: ir.HIRType = .{ .Array = .{ .element = &int_t } };
    // `int[3][2]`: three rows of two.
    try testing.expectEqualStrings("int[3][2]", try typeText(a, .{ .Array = .{ .element = &row2, .size = 3 } }));
    // `int[3][]`: three dynamic rows.
    try testing.expectEqualStrings("int[3][]", try typeText(a, .{ .Array = .{ .element = &dyn_row, .size = 3 } }));
    // `int[][2]`: the shape E6001 rejects, still spelled as written.
    try testing.expectEqualStrings("int[][2]", try typeText(a, .{ .Array = .{ .element = &row2 } }));
    const grid: ir.HIRType = .{ .Array = .{ .element = &row2, .size = 3 } };
    try testing.expectEqualStrings("int[4][3][2]", try typeText(a, .{ .Array = .{ .element = &grid, .size = 4 } }));
    try testing.expectEqualStrings("int[2]", try typeText(a, row2));

    const string_t: ir.HIRType = .String;
    const members = [_]*const ir.HIRType{ &int_t, &string_t };
    const either: ir.HIRType = .{ .Union = .{ .id = 0, .members = &members } };
    const either_row: ir.HIRType = .{ .Array = .{ .element = &either, .size = 2 } };
    try testing.expectEqualStrings("(int | string)[5][2]", try typeText(a, .{ .Array = .{ .element = &either_row, .size = 5 } }));
}

test "register hir: an if value is a block parameter" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();

    var b = try FunctionBuilder.init(a, "max", .Int, here);
    const x = try b.addParam(int, .value);
    const y = try b.addParam(int, .value);
    const then = try b.createBlock();
    const @"else" = try b.createBlock();
    const join = try b.createBlock();
    const result = try b.blockParam(join, int);

    const greater = try b.define(.{ .cmp = .{ .op = .Gt, .lhs = x, .rhs = y } }, .cond);
    try b.branch(greater, .{ .block = then }, .{ .block = @"else" });
    try b.seal(then);
    try b.seal(@"else");
    b.switchTo(then);
    try b.jump(.{ .block = join, .args = &.{x} });
    b.switchTo(@"else");
    try b.jump(.{ .block = join, .args = &.{y} });
    try b.seal(join);
    b.switchTo(join);
    try b.ret(result);
    const f = try b.finish();

    try expectValid(a, &no_program, &f);
    try testing.expectEqualStrings(
        \\fn max(%0: int, %1: int) -> int
        \\b0(%0: int, %1: int):
        \\    %2 = cmp.Gt %0, %1
        \\    branch %2, b1, b2
        \\b1:
        \\    jump b3(%0)
        \\b2:
        \\    jump b3(%1)
        \\b3(%3: int):
        \\    return %3
        \\
    , try text(a, &no_program, &f));
}

/// `sum(n)`: `i` and `acc` start at 0; while `i < n`, `acc += i` and `i++`;
/// `k` is written once before the loop and read in it.
fn buildSum(a: std.mem.Allocator, with_invariant: bool) !ir.Function {
    var b = try FunctionBuilder.init(a, "sum", .Int, here);
    const n = try b.addParam(int, .value);
    const i = try b.declareVar(int);
    const acc = try b.declareVar(int);
    const k = try b.declareVar(int);
    const header = try b.createBlock();
    const body = try b.createBlock();
    const exit = try b.createBlock();

    const zero = try b.define(.{ .constant = .{ .int = 0 } }, int);
    try b.defVar(i, zero);
    try b.defVar(acc, zero);
    if (with_invariant) try b.defVar(k, n);
    try b.jump(.{ .block = header });

    b.switchTo(header);
    const keep_going = try b.define(.{ .cmp = .{ .op = .Lt, .lhs = try b.useVar(i), .rhs = n } }, .cond);
    try b.branch(keep_going, .{ .block = body }, .{ .block = exit });
    try b.seal(body);
    try b.seal(exit);

    b.switchTo(body);
    const step = if (with_invariant) try b.useVar(k) else try b.useVar(i);
    try b.defVar(acc, try b.define(.{ .arith = .{ .op = .Add, .lhs = try b.useVar(acc), .rhs = step } }, int));
    const one = try b.define(.{ .constant = .{ .int = 1 } }, int);
    try b.defVar(i, try b.define(.{ .arith = .{ .op = .Add, .lhs = try b.useVar(i), .rhs = one } }, int));
    try b.jump(.{ .block = header });
    try b.seal(header);

    b.switchTo(exit);
    try b.ret(try b.useVar(acc));
    return b.finish();
}

test "register hir: loop-carried locals become header parameters" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();

    const f = try buildSum(a, false);
    try expectValid(a, &no_program, &f);
    try testing.expectEqualStrings(
        \\fn sum(%0: int) -> int
        \\b0(%0: int):
        \\    %1 = const int 0
        \\    jump b1(%1, %1)
        \\b1(%2: int, %3: int):
        \\    %4 = cmp.Lt %2, %0
        \\    branch %4, b2, b3
        \\b2:
        \\    %5 = arith.Add %3, %2
        \\    %6 = const int 1
        \\    %7 = arith.Add %2, %6
        \\    jump b1(%7, %5)
        \\b3:
        \\    return %3
        \\
    , try text(a, &no_program, &f));
}

test "register hir: a local the loop never writes gets no parameter" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();

    // `k` is read in the body before the header is sealed, so the builder
    // adds a parameter for it; both edges pass `%0`, so `finish` removes it.
    const f = try buildSum(a, true);
    try expectValid(a, &no_program, &f);
    try testing.expectEqualStrings(
        \\fn sum(%0: int) -> int
        \\b0(%0: int):
        \\    %1 = const int 0
        \\    jump b1(%1, %1)
        \\b1(%2: int, %3: int):
        \\    %4 = cmp.Lt %2, %0
        \\    branch %4, b2, b3
        \\b2:
        \\    %5 = arith.Add %3, %0
        \\    %6 = const int 1
        \\    %7 = arith.Add %2, %6
        \\    jump b1(%7, %5)
        \\b3:
        \\    return %3
        \\
    , try text(a, &no_program, &f));
}

test "register hir: code after a return is dropped" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();

    var b = try FunctionBuilder.init(a, "early", .Int, here);
    const x = try b.addParam(int, .value);
    const dead = try b.createBlock();
    try b.ret(x);
    try b.seal(dead);
    b.switchTo(dead);
    try testing.expect(b.isDead(dead));
    try testing.expectError(error.DeadBlock, b.ret(x));
    const f = try b.finish();
    try testing.expectEqual(@as(usize, 1), f.blocks.len);
}

test "register hir: reading a local never written is an error" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();

    var b = try FunctionBuilder.init(a, "undefined_read", .Int, here);
    const v = try b.declareVar(int);
    try testing.expectError(error.UndefinedVariable, b.useVar(v));
}

// ── Verifier rules ──

test "register hir verifier: operand types" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();

    var b = try FunctionBuilder.init(a, "mixed", .Int, here);
    const x = try b.addParam(int, .value);
    const y = try b.addParam(.of(.Float), .value);
    const sum = try b.define(.{ .arith = .{ .op = .Add, .lhs = x, .rhs = y } }, int);
    try b.ret(sum);
    const f = try b.finish();
    try expectFault(a, &no_program, &f, "wrong type");
}

test "register hir verifier: a definition dominates every use" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();

    var b = try FunctionBuilder.init(a, "crossed", .Int, here);
    const x = try b.addParam(int, .value);
    const then = try b.createBlock();
    const @"else" = try b.createBlock();
    const cond = try b.define(.{ .cmp = .{ .op = .Gt, .lhs = x, .rhs = x } }, .cond);
    try b.branch(cond, .{ .block = then }, .{ .block = @"else" });
    try b.seal(then);
    try b.seal(@"else");
    b.switchTo(then);
    const doubled = try b.define(.{ .arith = .{ .op = .Add, .lhs = x, .rhs = x } }, int);
    try b.ret(doubled);
    b.switchTo(@"else");
    try b.ret(doubled);
    const f = try b.finish();
    try expectFault(a, &no_program, &f, "does not dominate");
}

/// A function taking `@caller` that opens its body arena under it.
const ArenaFixture = struct {
    b: FunctionBuilder,
    caller: ir.ValueId,
    body: ir.ValueId,

    fn init(a: std.mem.Allocator, name: []const u8, ret: ir.HIRType) !ArenaFixture {
        var b = try FunctionBuilder.init(a, name, ret, here);
        const caller = try b.addParam(.arena, .caller_arena);
        const body = try b.define(.{ .scope_enter = .{ .parent = caller } }, .arena);
        return .{ .b = b, .caller = caller, .body = body };
    }

    fn greeting(self: *ArenaFixture, arena: ir.ValueId) !ir.ValueId {
        const n = try self.b.define(.{ .constant = .{ .int = 7 } }, int);
        return self.b.define(.{ .to_string = .{ .arena = arena, .operand = n } }, string);
    }
};

test "register hir verifier: scopes are closed before a return" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();

    var fx = try ArenaFixture.init(a, "leaky", .Nothing);
    try fx.b.ret(null);
    const f = try fx.b.finish();
    try expectFault(a, &no_program, &f, "still open");
}

test "register hir verifier: nothing is used after its arena closes" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();

    var fx = try ArenaFixture.init(a, "dangling", .Nothing);
    const s = try fx.greeting(fx.body);
    try fx.b.effect(.{ .scope_exit = .{ .arena = fx.body } });
    try fx.b.effect(.{ .print = .{ .operand = s } });
    try fx.b.ret(null);
    const f = try fx.b.finish();
    try expectFault(a, &no_program, &f, "is closed");
}

test "register hir verifier: a returned heap value outlives @caller" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();

    {
        var fx = try ArenaFixture.init(a, "escapes", .String);
        const s = try fx.greeting(fx.body);
        try fx.b.effect(.{ .scope_exit = .{ .arena = fx.body } });
        try fx.b.ret(s);
        const f = try fx.b.finish();
        // Closing the body arena already kills `s`; the use at the return
        // is what reports it.
        try expectFault(a, &no_program, &f, "is closed");
    }
    {
        var fx = try ArenaFixture.init(a, "placed", .String);
        const s = try fx.greeting(fx.caller);
        try fx.b.effect(.{ .scope_exit = .{ .arena = fx.body } });
        try fx.b.ret(s);
        const f = try fx.b.finish();
        try expectValid(a, &no_program, &f);
    }
    {
        var b = try FunctionBuilder.init(a, "no_caller", .String, here);
        const s = try b.define(.{ .constant = .{ .string = "hi" } }, string);
        try b.ret(s);
        const f = try b.finish();
        try expectFault(a, &no_program, &f, "takes no @caller arena");
    }
}

test "register hir verifier: a slot outlives what is stored in it" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();

    for ([_]bool{ false, true }) |rehomed| {
        var fx = try ArenaFixture.init(a, "kept", .Nothing);
        // The slot belongs to the body arena; the value to an inner scope.
        const slot = try fx.b.addSlot(.String, fx.body);
        const inner = try fx.b.define(.{ .scope_enter = .{ .parent = fx.body } }, .arena);
        var s = try fx.greeting(inner);
        if (rehomed) s = try fx.b.define(.{ .rehome = .{ .arena = fx.body, .operand = s } }, string);
        const ref = try fx.b.define(.{ .slot_addr = slot }, .{ .ref = .String });
        try fx.b.effect(.{ .str_set = .{ .buffer = ref, .value = s } });
        try fx.b.effect(.{ .scope_exit = .{ .arena = inner } });
        try fx.b.effect(.{ .scope_exit = .{ .arena = fx.body } });
        try fx.b.ret(null);
        const f = try fx.b.finish();
        if (rehomed) {
            try expectValid(a, &no_program, &f);
        } else {
            try expectFault(a, &no_program, &f, "rehome or clone");
        }
    }
}

test "register hir verifier: pack and find require array headers" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();
    const byte: ir.HIRType = .Byte;
    const fixed: Type = .of(.{ .Array = .{ .element = &byte, .size = 3 } });
    for ([_]bool{ false, true }) |pack| {
        var fx = try ArenaFixture.init(a, "header", .Nothing);
        const bytes = try fx.b.define(.{ .array_new = .{ .arena = fx.body, .length = null } }, fixed);
        if (pack) {
            _ = try fx.b.define(.{ .str_pack = .{ .arena = fx.body, .bytes = bytes } }, string);
        } else {
            const needle = try fx.b.define(.{ .constant = .{ .byte = 0 } }, .of(.Byte));
            _ = try fx.b.define(.{ .array_find = .{ .array = bytes, .value = needle } }, int);
        }
        try fx.b.effect(.{ .scope_exit = .{ .arena = fx.body } });
        try fx.b.ret(null);
        const f = try fx.b.finish();
        try expectFault(a, &no_program, &f, "expected a dynamic array");
    }
}

test "register hir verifier: a string buffer is reached only through its own instructions" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();

    // A plain load or store of string storage is refused.
    for ([_]bool{ false, true }) |loads| {
        var fx = try ArenaFixture.init(a, "plain", .Nothing);
        const slot = try fx.b.addSlot(.String, fx.body);
        const ref = try fx.b.define(.{ .slot_addr = slot }, .{ .ref = .String });
        if (loads) {
            _ = try fx.b.define(.{ .load = .{ .operand = ref } }, string);
        } else {
            try fx.b.effect(.{ .store = .{ .ref = ref, .value = try fx.greeting(fx.body) } });
        }
        try fx.b.effect(.{ .scope_exit = .{ .arena = fx.body } });
        try fx.b.ret(null);
        const f = try fx.b.finish();
        try expectFault(a, &no_program, &f, if (loads) "str.view reads it" else "str.set writes it");
    }

    // An append grows the buffer in the arena that owns it, and no other.
    for ([_]bool{ false, true }) |owned| {
        var fx = try ArenaFixture.init(a, "append", .Nothing);
        const slot = try fx.b.addSlot(.String, fx.body);
        const inner = try fx.b.define(.{ .scope_enter = .{ .parent = fx.body } }, .arena);
        const ref = try fx.b.define(.{ .slot_addr = slot }, .{ .ref = .String });
        const from = try fx.b.define(.{ .str_view = .{ .buffer = ref } }, string);
        const part = try fx.greeting(inner);
        try fx.b.effect(.{ .str_append = .{ .buffer = ref, .arena = if (owned) fx.body else inner, .from = from, .parts = &.{part} } });
        try fx.b.effect(.{ .scope_exit = .{ .arena = inner } });
        try fx.b.effect(.{ .scope_exit = .{ .arena = fx.body } });
        try fx.b.ret(null);
        const f = try fx.b.finish();
        if (owned) {
            try expectValid(a, &no_program, &f);
        } else {
            try expectFault(a, &no_program, &f, "not the arena that owns it");
        }
    }
}

test "register hir verifier: a loop arena's values do not survive its reset" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();

    for ([_]bool{ false, true }) |carried| {
        var fx = try ArenaFixture.init(a, "loop", .Nothing);
        const b = &fx.b;
        const header = try b.createBlock();
        const body = try b.createBlock();
        const done = try b.createBlock();
        const loop_arena = try b.blockParam(header, .arena);
        const last = try b.blockParam(header, string);

        const first = try b.define(.{ .scope_enter = .{ .parent = fx.body } }, .arena);
        const seed = try b.define(.{ .constant = .{ .string = "" } }, string);
        try b.jump(.{ .block = header, .args = &.{ first, seed } });

        b.switchTo(header);
        const go = try b.define(.{ .constant = .{ .tetra = .true } }, .of(.Tetra));
        try b.branch(try b.define(.{ .tetra_holds = .{ .operand = go } }, .cond), .{ .block = body }, .{ .block = done });
        try b.seal(body);
        try b.seal(done);

        b.switchTo(body);
        const n = try b.define(.{ .constant = .{ .int = 1 } }, int);
        const s = try b.define(.{ .to_string = .{ .arena = loop_arena, .operand = n } }, string);
        const next = try b.define(.{ .scope_reset = .{ .arena = loop_arena } }, .arena);
        // Carrying `s` into the next iteration uses it after the reset.
        try b.jump(.{ .block = header, .args = &.{ next, if (carried) s else seed } });
        try b.seal(header);

        b.switchTo(done);
        try b.effect(.{ .print = .{ .operand = last } });
        try b.effect(.{ .scope_exit = .{ .arena = loop_arena } });
        try b.effect(.{ .scope_exit = .{ .arena = fx.body } });
        try b.ret(null);
        const f = try b.finish();
        if (carried) {
            try expectFault(a, &no_program, &f, "is closed");
        } else {
            try expectValid(a, &no_program, &f);
        }
    }
}

// ── Returned calls (`arenas.zig`) ──

/// A function that returns what `make` gives it, as lowering writes one: the
/// result is made in an arena opened here and placed in `@caller`.
const Returning = enum {
    /// It does nothing else.
    only,
    /// The same, from inside a block.
    in_a_block,
    /// It returns the result as a member of a union.
    as_a_member,
    /// It prints the result first.
    read_first,
    /// It makes another string too.
    beside_another,
    /// It called `make` before a branch, as a loop would once per iteration.
    from_an_earlier_block,

    fn function(how: Returning, a: std.mem.Allocator, ret: ir.HIRType) !ir.Function {
        var fx = try ArenaFixture.init(a, "f", ret);
        const b = &fx.b;
        const made_in = if (how == .in_a_block) try b.define(.{ .scope_enter = .{ .parent = fx.body } }, .arena) else fx.body;
        if (how == .beside_another) try b.effect(.{ .print = .{ .operand = try fx.greeting(fx.body) } });
        const made = try b.define(.{ .call = .{ .callee = @enumFromInt(0), .args = try a.dupe(ir.ValueId, &.{made_in}) } }, string);
        if (how == .read_first) try b.effect(.{ .print = .{ .operand = made } });
        if (how == .from_an_earlier_block) {
            const next = try b.createBlock();
            try b.jump(.{ .block = next });
            try b.seal(next);
            b.switchTo(next);
        }
        const result = if (how == .as_a_member) try b.define(.{ .box = .{ .operand = made } }, .of(ret)) else made;
        const placed = try b.define(.{ .rehome = .{ .arena = fx.caller, .operand = result } }, .of(ret));
        if (how == .in_a_block) try b.effect(.{ .scope_exit = .{ .arena = made_in } });
        try b.effect(.{ .scope_exit = .{ .arena = fx.body } });
        try b.ret(placed);
        return b.finish();
    }
};

test "register hir: a call's result that is only returned is made in the caller's arena" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();
    const nothing_t: ir.HIRType = .Nothing;
    const string_t: ir.HIRType = .String;
    const either: ir.HIRType = .{ .Union = .{ .id = 0, .members = &.{ &nothing_t, &string_t } } };

    for (std.enums.values(Returning)) |how| {
        var make = try FunctionBuilder.init(a, "make", .String, here);
        const caller = try make.addParam(.arena, .caller_arena);
        const n = try make.define(.{ .constant = .{ .int = 7 } }, int);
        try make.ret(try make.define(.{ .to_string = .{ .arena = caller, .operand = n } }, string));

        const ret: ir.HIRType = if (how == .as_a_member) either else .String;
        var program = no_program;
        program.functions = &.{
            .{ .params = &.{.arena}, .roles = &.{.caller_arena}, .ret = .String },
            .{ .params = &.{.arena}, .roles = &.{.caller_arena}, .ret = ret },
        };
        program.function_names = &.{ "make", "f" };
        var module = ir.Module{
            .program = program,
            .functions = &.{ try make.finish(), try how.function(a, ret) },
            .zig_takes_arena = &.{},
            .init = @enumFromInt(1),
            .reflected_structs = &.{},
            .force_struct_descriptors = false,
        };
        for (module.functions) |*f| try expectValid(a, &module.program, f);
        try arenas.run(a, std.testing.allocator, &module);
        for (module.functions) |*f| try expectValid(a, &module.program, f);

        const after = try text(a, &module.program, &module.functions[1]);
        errdefer std.debug.print("{t}:\n{s}", .{ how, after });
        const moves = switch (how) {
            .only, .in_a_block, .as_a_member => true,
            .read_first, .beside_another, .from_an_earlier_block => false,
        };
        try testing.expectEqual(moves, std.mem.indexOf(u8, after, "call make %0") != null);
        try testing.expectEqual(!moves, std.mem.indexOf(u8, after, "scope.enter") != null);
        try testing.expectEqual(!moves, std.mem.indexOf(u8, after, "clone %0, ") != null);
    }
}

// ── Structs in the frame (`frame.zig`) ──

const pair: ir.HIRType = .{ .Struct = 0 };

/// `struct Pair { x :: int, y :: int }`, and the functions `make`, which returns
/// one, and `read`, which is given one.
fn pairProgram(signatures: []const ir.Signature) ir.Program {
    var program = no_program;
    program.struct_fields = &.{&.{ .Int, .Int }};
    program.struct_names = &.{"Pair"};
    program.functions = signatures;
    program.function_names = &.{ "make", "read" };
    return program;
}

fn expectFrameFault(alloc: std.mem.Allocator, program: *const ir.Program, sig: ir.Signature, f: *const ir.Function, needle: []const u8) !void {
    // The arenas are in order: only `frame.check` sees these faults.
    try expectValid(alloc, program, f);
    const fault = (try frame.check(alloc, program, sig, f)) orelse return error.ExpectedFault;
    if (std.mem.indexOf(u8, fault.message, needle) == null) {
        std.debug.print("fault: {s}\nexpected it to contain: {s}\n", .{ fault.message, needle });
        return error.WrongFault;
    }
}

const nothing_sig: ir.Signature = .{ .params = &.{.arena}, .roles = &.{.caller_arena}, .ret = .Nothing };

/// A loop that makes a pair each iteration and carries it to the next as
/// `current`. With `previous`, the pair before that is carried too, and read
/// after the next one is made.
fn pairLoop(a: std.mem.Allocator, previous: bool, in_frame: bool) !ir.Function {
    var fx = try ArenaFixture.init(a, "loop", .Nothing);
    const b = &fx.b;
    const header = try b.createBlock();
    const body = try b.createBlock();
    const done = try b.createBlock();
    const before = if (previous) try b.blockParam(header, .of(pair)) else null;
    const current = try b.blockParam(header, .of(pair));
    const n = try b.define(.{ .constant = .{ .int = 1 } }, int);
    const first = try b.define(.{ .struct_new = .{ .arena = fx.body, .fields = &.{ n, n } } }, .of(pair));
    try b.jump(.{ .block = header, .args = if (previous) &.{ first, first } else &.{first} });

    b.switchTo(header);
    const go = try b.define(.{ .constant = .{ .tetra = .true } }, .of(.Tetra));
    try b.branch(try b.define(.{ .tetra_holds = .{ .operand = go } }, .cond), .{ .block = body }, .{ .block = done });
    try b.seal(body);
    try b.seal(done);

    b.switchTo(body);
    const x = try b.define(.{ .field_get = .{ .object = current, .index = 0 } }, int);
    const next = try b.define(if (in_frame)
        .{ .frame_new = .{ .fields = &.{ x, x } } }
    else
        .{ .struct_new = .{ .arena = fx.body, .fields = &.{ x, x } } }, .of(pair));
    if (before) |p| {
        const y = try b.define(.{ .field_get = .{ .object = p, .index = 1 } }, int);
        try b.effect(.{ .print = .{ .operand = try b.define(.{ .to_string = .{ .arena = fx.body, .operand = y } }, string) } });
    }
    try b.jump(.{ .block = header, .args = if (previous) &.{ current, next } else &.{next} });
    try b.seal(header);

    b.switchTo(done);
    try b.effect(.{ .scope_exit = .{ .arena = fx.body } });
    try b.ret(null);
    return b.finish();
}

test "register hir: a struct a loop replaces moves to the frame unless the one before is still read" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();
    for ([_]bool{ false, true }) |previous| {
        var functions = [_]ir.Function{try pairLoop(a, previous, false)};
        var signatures = [_]ir.Signature{nothing_sig};
        const program = pairProgram(&signatures);
        try frame.place(a, &program, &functions, &signatures);
        const placed = try text(a, &program, &functions[0]);
        try expectValid(a, &program, &functions[0]);
        try testing.expectEqual(null, try frame.check(a, &program, signatures[0], &functions[0]));
        // The first is made once, so it can go there either way.
        try testing.expectEqual(@as(usize, if (previous) 1 else 2), std.mem.count(u8, placed, "frame.new Pair"));
        try testing.expectEqual(@as(usize, if (previous) 1 else 0), std.mem.count(u8, placed, "struct.new Pair"));
    }
}

test "register hir: a small struct is returned by value and copied to an arena only where it is kept" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();

    var make = try FunctionBuilder.init(a, "make", pair, here);
    const make_caller = try make.addParam(.arena, .caller_arena);
    const n = try make.define(.{ .constant = .{ .int = 1 } }, int);
    try make.ret(try make.define(.{ .struct_new = .{ .arena = make_caller, .fields = &.{ n, n } } }, .of(pair)));

    // `read(p)` prints a field; `main` reads one result and pushes another.
    var read = try FunctionBuilder.init(a, "read", .Nothing, here);
    const read_caller = try read.addParam(.arena, .caller_arena);
    const p = try read.addParam(.of(pair), .value);
    const x = try read.define(.{ .field_get = .{ .object = p, .index = 0 } }, int);
    try read.effect(.{ .print = .{ .operand = try read.define(.{ .to_string = .{ .arena = read_caller, .operand = x } }, string) } });
    try read.ret(null);

    var fx = try ArenaFixture.init(a, "main", .Nothing);
    const make_op: ir.Op = .{ .call = .{ .callee = @enumFromInt(0), .args = &.{fx.body} } };
    const passed = try fx.b.define(make_op, .of(pair));
    try fx.b.effect(.{ .call = .{ .callee = @enumFromInt(1), .args = &.{ fx.body, passed } } });
    const pairs = try fx.b.define(.{ .array_new = .{ .arena = fx.body, .length = null } }, .of(.{ .Array = .{ .element = &pair } }));
    const pushed = try fx.b.define(make_op, .of(pair));
    try fx.b.effect(.{ .array_push = .{ .array = pairs, .value = pushed } });
    try fx.b.effect(.{ .scope_exit = .{ .arena = fx.body } });
    try fx.b.ret(null);

    var functions = [_]ir.Function{ try make.finish(), try read.finish(), try fx.b.finish() };
    var signatures = [_]ir.Signature{
        .{ .params = &.{.arena}, .roles = &.{.caller_arena}, .ret = pair },
        .{ .params = &.{ .arena, .of(pair) }, .roles = &.{ .caller_arena, .value }, .ret = .Nothing },
        nothing_sig,
    };
    var program = pairProgram(&signatures);
    program.function_names = &.{ "make", "read", "main" };
    for (&functions) |*f| try expectValid(a, &program, f);
    try frame.place(a, &program, &functions, &signatures);
    for (&functions, signatures) |*f, sig| {
        try expectValid(a, &program, f);
        try testing.expectEqual(null, try frame.check(a, &program, sig, f));
    }
    try testing.expect(signatures[0].by_value);
    try testing.expect(signatures[1].borrows[1]);
    try testing.expect(std.mem.indexOf(u8, try text(a, &program, &functions[0]), "frame.new Pair %1, %1") != null);
    const main = try text(a, &program, &functions[2]);
    try testing.expectEqual(@as(usize, 1), std.mem.count(u8, main, "clone %1, "));
    try testing.expect(std.mem.indexOf(u8, main, "call read %1, %2") != null);
}

test "register hir: structs in the frame are checked" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();
    const borrowing = ir.Signature{ .params = &.{ .arena, .of(pair) }, .roles = &.{ .caller_arena, .value }, .ret = .Nothing, .borrows = &.{ false, true } };
    const program = pairProgram(&.{ .{ .params = &.{}, .roles = &.{}, .ret = pair, .by_value = true }, borrowing });

    // Made again while the one before is read.
    const loop = try pairLoop(a, true, true);
    try expectFrameFault(a, &program, nothing_sig, &loop, "over an earlier one still to be read");
    try testing.expectEqual(null, try frame.check(a, &program, nothing_sig, &(try pairLoop(a, false, true))));

    // Kept by an array, and re-homed: a frame is no arena.
    for ([_]bool{ false, true }) |rehomed| {
        var fx = try ArenaFixture.init(a, "keeps", .Nothing);
        const pairs = try fx.b.define(.{ .array_new = .{ .arena = fx.body, .length = null } }, .of(.{ .Array = .{ .element = &pair } }));
        const made = try fx.b.define(.{ .call = .{ .callee = @enumFromInt(0), .args = &.{} } }, .of(pair));
        const stored = if (rehomed) try fx.b.define(.{ .rehome = .{ .arena = fx.body, .operand = made } }, .of(pair)) else made;
        try fx.b.effect(.{ .array_push = .{ .array = pairs, .value = stored } });
        try fx.b.effect(.{ .scope_exit = .{ .arena = fx.body } });
        try fx.b.ret(null);
        try expectFrameFault(a, &program, nothing_sig, &(try fx.b.finish()), if (rehomed) "no arena owns it" else "something keeps");
    }

    // A parameter lent by the caller, stored into a global-like container.
    var b = try FunctionBuilder.init(a, "read", .Nothing, here);
    const caller = try b.addParam(.arena, .caller_arena);
    const p = try b.addParam(.of(pair), .value);
    const pairs = try b.define(.{ .array_new = .{ .arena = caller, .length = null } }, .of(.{ .Array = .{ .element = &pair } }));
    try b.effect(.{ .array_push = .{ .array = pairs, .value = p } });
    try b.ret(null);
    try expectFrameFault(a, &program, borrowing, &(try b.finish()), "which it only borrows");
}

// ── Empty arrays nothing changes (`empty.zig`) ──

const ints: ir.HIRType = .{ .Array = .{ .element = &@as(ir.HIRType, .Int) } };

/// `name(caller, xs, n)`, which passes `xs` to the function `next` when `n` is
/// not 0, and otherwise reads it, or with `pushes` changes it.
fn arrayReader(a: std.mem.Allocator, name: []const u8, next: u32, pushes: bool) !ir.Function {
    var b = try FunctionBuilder.init(a, name, .Int, here);
    const caller = try b.addParam(.arena, .caller_arena);
    const xs = try b.addParam(.of(ints), .value);
    const n = try b.addParam(int, .value);
    const more = try b.createBlock();
    const done = try b.createBlock();
    const zero = try b.define(.{ .constant = .{ .int = 0 } }, int);
    try b.branch(try b.define(.{ .cmp = .{ .op = .Ne, .lhs = n, .rhs = zero } }, .cond), .{ .block = more }, .{ .block = done });
    try b.seal(more);
    try b.seal(done);
    b.switchTo(more);
    try b.ret(try b.define(.{ .call = .{ .callee = @enumFromInt(next), .args = &.{ caller, xs, zero } } }, int));
    b.switchTo(done);
    if (pushes) try b.effect(.{ .array_push = .{ .array = xs, .value = zero } });
    try b.ret(try b.define(.{ .array_len = .{ .operand = xs } }, int));
    return b.finish();
}

test "register hir: an empty array every function it reaches only reads is a constant" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();
    const reader = ir.Signature{ .params = &.{ .arena, .of(ints), int }, .roles = &.{ .caller_arena, .value, .value }, .ret = .Int };

    // `even` and `odd` lend it to each other; one that changes it changes the
    // other's too.
    for ([_]bool{ false, true }) |pushes| {
        var fx = try ArenaFixture.init(a, "main", .Nothing);
        const zero = try fx.b.define(.{ .constant = .{ .int = 0 } }, int);
        const xs = try fx.b.define(.{ .array_new = .{ .arena = fx.body, .length = zero } }, .of(ints));
        _ = try fx.b.define(.{ .call = .{ .callee = @enumFromInt(0), .args = &.{ fx.body, xs, zero } } }, int);
        // One of its own: something is pushed onto it.
        const ys = try fx.b.define(.{ .array_new = .{ .arena = fx.body, .length = zero } }, .of(ints));
        try fx.b.effect(.{ .array_push = .{ .array = ys, .value = zero } });
        try fx.b.effect(.{ .scope_exit = .{ .arena = fx.body } });
        try fx.b.ret(null);

        var functions = [_]ir.Function{ try arrayReader(a, "even", 1, false), try arrayReader(a, "odd", 0, pushes), try fx.b.finish() };
        var signatures = [_]ir.Signature{ reader, reader, nothing_sig };
        var program = no_program;
        program.functions = &signatures;
        program.function_names = &.{ "even", "odd", "main" };
        try empty.place(a, a, &program, &functions, &signatures);
        for (&functions, signatures) |*f, sig| {
            try expectValid(a, &program, f);
            try testing.expectEqual(null, try empty.check(a, &program, sig, f));
        }
        try testing.expectEqual(!pushes, signatures[0].reads[1]);
        const main = try text(a, &program, &functions[2]);
        try testing.expectEqual(@as(usize, if (pushes) 0 else 1), std.mem.count(u8, main, "array.empty int[]"));
        try testing.expectEqual(@as(usize, if (pushes) 2 else 1), std.mem.count(u8, main, "array.new int[]"));
    }
}

test "register hir: constant empty arrays are checked" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();
    const reader = ir.Signature{ .params = &.{ .arena, .of(ints), int }, .roles = &.{ .caller_arena, .value, .value }, .ret = .Int, .reads = &.{ false, true, false } };
    var program = no_program;
    program.functions = &.{reader};
    program.function_names = &.{"read"};

    const pushes = try arrayReader(a, "read", 0, true);
    try expectValid(a, &program, &pushes);
    const kept = (try empty.check(a, &program, reader, &pushes)) orelse return error.ExpectedFault;
    try testing.expect(std.mem.indexOf(u8, kept.message, "may change or keep parameter 1") != null);

    // Reached through a block parameter, and returned.
    var b = try FunctionBuilder.init(a, "keeps", ints, here);
    _ = try b.addParam(.arena, .caller_arena);
    const next = try b.createBlock();
    const p = try b.blockParam(next, .of(ints));
    try b.jump(.{ .block = next, .args = &.{try b.define(.array_empty, .of(ints))} });
    try b.seal(next);
    b.switchTo(next);
    try b.ret(p);
    const returns = try b.finish();
    try expectValid(a, &program, &returns);
    const shared = (try empty.check(a, &program, .{ .params = &.{.arena}, .roles = &.{.caller_arena}, .ret = ints }, &returns)) orelse return error.ExpectedFault;
    try testing.expect(std.mem.indexOf(u8, shared.message, "shares an empty array") != null);
}

// ── Arenas opened late (`sink.zig`) ──

/// A loop with an arena of its own, inside a body arena: each iteration prints
/// and returns when `x` holds, and goes on otherwise. The iteration that goes
/// on allocates too with `always`.
fn printingLoop(a: std.mem.Allocator, always: bool) !ir.Function {
    var fx = try ArenaFixture.init(a, "loop", .Nothing);
    const b = &fx.b;
    const header = try b.createBlock();
    const stop = try b.createBlock();
    const again = try b.createBlock();
    const opened = try b.define(.{ .scope_enter = .{ .parent = fx.body } }, .arena);
    const loop = try b.blockParam(header, .arena);
    try b.jump(.{ .block = header, .args = &.{opened} });

    b.switchTo(header);
    const x = try b.define(.{ .constant = .{ .tetra = .true } }, .of(.Tetra));
    try b.branch(try b.define(.{ .tetra_holds = .{ .operand = x } }, .cond), .{ .block = stop }, .{ .block = again });
    try b.seal(stop);
    try b.seal(again);

    b.switchTo(stop);
    try b.effect(.{ .print = .{ .operand = try fx.greeting(loop) } });
    try b.effect(.{ .scope_exit = .{ .arena = loop } });
    try b.effect(.{ .scope_exit = .{ .arena = fx.body } });
    try b.ret(null);

    b.switchTo(again);
    if (always) try b.effect(.{ .print = .{ .operand = try fx.greeting(loop) } });
    try b.jump(.{ .block = header, .args = &.{try b.define(.{ .scope_reset = .{ .arena = loop } }, .arena)} });
    try b.seal(header);
    return b.finish();
}

test "register hir: a loop's arena is opened where the loop is left, unless every iteration needs it" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();
    var program = no_program;
    program.functions = &.{nothing_sig};
    program.function_names = &.{"loop"};

    const stays = try printingLoop(a, true);
    try expectValid(a, &program, &stays);
    try testing.expectEqual(null, try sink.run(a, a, &program, &stays));

    const before = try printingLoop(a, false);
    try expectValid(a, &program, &before);
    const after = (try sink.run(a, a, &program, &before)) orelse return error.NotMoved;
    try expectValid(a, &program, &after);
    try testing.expectEqualStrings(
        \\fn loop(%0: arena @caller) -> nothing
        \\b0(%0: arena):
        \\    jump b1
        \\b1:
        \\    %1 = const tetra true
        \\    %2 = tetra.holds %1
        \\    branch %2, b2, b3
        \\b2:
        \\    %3 = const int 7
        \\    %4 = scope.enter %0
        \\    %5 = scope.enter %4
        \\    %6 = to_string %5, %3
        \\    print %6
        \\    scope.exit %5
        \\    scope.exit %4
        \\    return
        \\b3:
        \\    jump b1
        \\
    , try text(a, &program, &after));
}

test "register hir: an arena is opened on each path that allocates, and above where one meets another" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();
    var program = no_program;
    program.functions = &.{nothing_sig};
    program.function_names = &.{"paths"};

    // Three ways through `paths`: `left` and `right` print and `quiet` does
    // not. With `meets`, the first two close the arena together; with `slot`,
    // a string variable is set before they part.
    for ([_]bool{ false, true }) |meets| for ([_]bool{ false, true }) |slot| {
        var fx = try ArenaFixture.init(a, "paths", .Nothing);
        const b = &fx.b;
        const loud = try b.createBlock();
        const quiet = try b.createBlock();
        const left = try b.createBlock();
        const right = try b.createBlock();
        const join = try b.createBlock();
        const x = try b.define(.{ .constant = .{ .tetra = .true } }, .of(.Tetra));
        const cond = try b.define(.{ .tetra_holds = .{ .operand = x } }, .cond);
        if (slot) {
            const name = try b.define(.{ .slot_addr = try b.addSlot(.String, fx.body) }, .{ .ref = .String });
            try b.effect(.{ .str_set = .{ .buffer = name, .value = try b.define(.{ .constant = .{ .string = "x" } }, string) } });
        }
        try b.branch(cond, .{ .block = loud }, .{ .block = quiet });
        try b.seal(loud);
        try b.seal(quiet);
        b.switchTo(loud);
        try b.branch(cond, .{ .block = left }, .{ .block = right });
        try b.seal(left);
        try b.seal(right);
        for ([_]ir.BlockId{ left, right }) |side| {
            b.switchTo(side);
            try b.effect(.{ .print = .{ .operand = try fx.greeting(fx.body) } });
            if (meets) try b.jump(.{ .block = join }) else {
                try b.effect(.{ .scope_exit = .{ .arena = fx.body } });
                try b.ret(null);
            }
        }
        b.switchTo(quiet);
        if (meets) {
            try b.effect(.{ .scope_exit = .{ .arena = fx.body } });
            try b.ret(null);
        } else try b.jump(.{ .block = join });
        try b.seal(join);
        b.switchTo(join);
        try b.effect(.{ .scope_exit = .{ .arena = fx.body } });
        try b.ret(null);

        const f = try b.finish();
        try expectValid(a, &program, &f);
        const after = (try sink.run(a, a, &program, &f)) orelse return error.NotMoved;
        try expectValid(a, &program, &after);
        const enters = struct {
            fn in(g: *const ir.Function, block: ir.BlockId) usize {
                var n: usize = 0;
                for (g.blocks[@intFromEnum(block)].insts) |inst| n += @intFromBool(inst.op == .scope_enter);
                return n;
            }
        }.in;
        try testing.expectEqual(0, enters(&after, .entry));
        try testing.expectEqual(0, enters(&after, quiet));
        try testing.expectEqual(@intFromBool(meets), enters(&after, loud));
        for ([_]ir.BlockId{ left, right }) |side| try testing.expectEqual(@intFromBool(!meets), enters(&after, side));
        if (slot) try testing.expectEqual(null, after.slots[0].arena);
    };
}

test "register hir verifier: one slot is never lent twice to one call" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();

    const swap = ir.Signature{
        .params = &.{ .{ .ref = .Int }, .arena, .{ .ref = .Int }, .arena },
        .roles = &.{ .{ .alias = .{ .arena = 1 } }, .alias_arena, .{ .alias = .{ .arena = 3 } }, .alias_arena },
        .ret = .Nothing,
    };
    var program = no_program;
    program.functions = &.{swap};
    program.function_names = &.{"swap"};

    for ([_]bool{ false, true }) |same| {
        var fx = try ArenaFixture.init(a, "caller", .Nothing);
        const left = try fx.b.addSlot(.Int, fx.body);
        const right = try fx.b.addSlot(.Int, fx.body);
        const l = try fx.b.define(.{ .slot_addr = left }, .{ .ref = .Int });
        const r = try fx.b.define(.{ .slot_addr = if (same) left else right }, .{ .ref = .Int });
        try fx.b.effect(.{ .call = .{ .callee = @enumFromInt(0), .args = &.{ l, fx.body, r, fx.body } } });
        try fx.b.effect(.{ .scope_exit = .{ .arena = fx.body } });
        try fx.b.ret(null);
        const f = try fx.b.finish();
        if (same) {
            try expectFault(a, &program, &f, "two ^ parameters");
        } else {
            try expectValid(a, &program, &f);
        }
    }
}

test "register hir: every instruction and terminator carries its span" {
    var arena = std.heap.ArenaAllocator.init(testing.allocator);
    defer arena.deinit();
    const a = arena.allocator();

    var b = try FunctionBuilder.init(a, "spans", .Int, .{ .module = 0, .line = 1, .column = 10 });
    const x = try b.addParam(int, .value);
    const outer = b.at(.{ .module = 1, .line = 2, .column = 5 });
    try b.beginStatement();
    const two = try b.define(.{ .constant = .{ .int = 2 } }, int);
    const inner = b.at(.{ .module = 1, .line = 2, .column = 12 });
    const doubled = try b.define(.{ .arith = .{ .op = .Mul, .lhs = x, .rhs = two } }, int);
    b.restore(inner);
    try b.ret(doubled);
    b.restore(outer);
    const f = try b.finish();

    // Statement 0 is the prologue, at the declaration; statement 1 starts at
    // its own column, and everything lowered inside it belongs to it.
    try testing.expectEqual(@as(usize, 2), f.statements.len);
    try testing.expectEqual(@as(u32, 10), f.statements[0].column);
    try testing.expectEqual(@as(u32, 5), f.statements[1].column);
    for (f.blocks[0].insts) |inst| try testing.expectEqual(@as(u32, 1), inst.span.stmt);
    try testing.expectEqual(@as(u32, 1), f.blocks[0].term_span.stmt);

    var program = no_program;
    program.files = &.{ "main.doxa", "lib.doxa" };
    var out = std.Io.Writer.Allocating.init(a);
    try print.writeFunction(&out.writer, &program, &f, .{ .spans = true });
    try testing.expectEqualStrings(
        \\fn spans(%0: int) -> int
        \\b0(%0: int):
        \\    %1 = const int 2  ; lib.doxa:2:5 (stmt)
        \\    %2 = arith.Mul %0, %1  ; lib.doxa:2:12
        \\    return %2  ; lib.doxa:2:5
        \\
    , out.written());
}
