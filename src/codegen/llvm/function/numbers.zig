const std = @import("std");
const ir = @import("../../hir/register/ir.zig");
const rt = @import("../../../runtime/doxa_rt.zig");
const int_range = @import("../int_range.zig");
const FunctionEmitter = @import("../function.zig").FunctionEmitter;
const Error = @import("../function.zig").Error;
const HIRType = ir.HIRType;
const ValueId = ir.ValueId;
const IntRange = int_range.IntRange;

// ── Numbers ──

pub fn arith(self: *FunctionEmitter, inst: *const ir.Inst, op: ir.ArithOp, lhs: ValueId, rhs: ValueId) Error!void {
    const l = self.name(lhs);
    const r = self.name(rhs);
    switch (self.doxaOf(lhs)) {
        .Int => {
            const lr = self.range(lhs);
            const rr = self.range(rhs);
            const result = switch (op) {
                .Add, .Sub, .Mul => try checkedArith(self, op, .Int, l, r, lr, rr),
                .WrapAdd, .WrapSub, .WrapMul => try self.tmp("{s} i64 {s}, {s}", .{ wrapping(op), l, r }),
                .IntDiv => try flooredDiv(self, l, r, int_range.signFacts(lr, rr)),
                .Mod => try flooredMod(self, l, r, int_range.signFacts(lr, rr)),
                .Div => blk: {
                    const facts = int_range.signFacts(lr, rr);
                    try divisorGuard(self, "i64", r, facts);
                    try quotientGuard(self, l, r, facts);
                    break :blk try self.tmp("sdiv i64 {s}, {s}", .{ l, r });
                },
                .Pow => blk: {
                    self.e.uses_int_pow = true;
                    break :blk try overflowChecked(self, "i64", try self.tmp("call {{ i64, i1 }} @doxa.int.pow(i64 {s}, i64 {s})", .{ l, r }));
                },
                .Min, .Max => try pick(self, if (op == .Min) "icmp slt" else "icmp sgt", "i64", l, r),
            };
            self.names[@intFromEnum(inst.result.?)] = result;
        },
        .Float => switch (op) {
            .Add, .Sub, .Mul, .Div, .Pow => {
                switch (op) {
                    .Add => try self.def(inst, "fadd double {s}, {s}", .{ l, r }),
                    .Sub => try self.def(inst, "fsub double {s}, {s}", .{ l, r }),
                    .Mul => try self.def(inst, "fmul double {s}, {s}", .{ l, r }),
                    .Div => try self.def(inst, "fdiv double {s}, {s}", .{ l, r }),
                    .Pow => try self.def(inst, "call double @llvm.pow.f64(double {s}, double {s})", .{ l, r }),
                    else => unreachable,
                }
                try finiteResult(self, inst.result.?, op, lhs, rhs);
            },
            .IntDiv, .Mod => return self.e.faultf("floor-divides floats", .{}),
            .WrapAdd, .WrapSub, .WrapMul => return self.e.faultf("wraps float arithmetic", .{}),
            .Min, .Max => self.names[@intFromEnum(inst.result.?)] = try pick(self, if (op == .Min) "fcmp olt" else "fcmp ogt", "double", l, r),
        },
        // A byte is unsigned: leaving `[0, 255]` faults like `int` overflow.
        .Byte => switch (op) {
            .Add, .Sub, .Mul => self.names[@intFromEnum(inst.result.?)] = try checkedArith(self, op, .Byte, l, r, self.range(lhs), self.range(rhs)),
            .WrapAdd, .WrapSub, .WrapMul => try self.def(inst, "{s} i8 {s}, {s}", .{ wrapping(op), l, r }),
            // Unsigned, so the quotient and remainder are floored already, and
            // no quotient leaves the type.
            .Div, .IntDiv, .Mod => {
                try divisorGuard(self, "i8", r, int_range.signFacts(self.range(lhs), self.range(rhs)));
                try self.def(inst, "{s} i8 {s}, {s}", .{ if (op == .Mod) "urem" else "udiv", l, r });
            },
            .Pow => {
                self.e.uses_byte_pow = true;
                const pair = try self.tmp("call {{ i8, i1 }} @doxa.byte.pow(i8 {s}, i8 {s})", .{ l, r });
                self.names[@intFromEnum(inst.result.?)] = try overflowChecked(self, "i8", pair);
            },
            .Min, .Max => self.names[@intFromEnum(inst.result.?)] = try pick(self, if (op == .Min) "icmp ult" else "icmp ugt", "i8", l, r),
        },
        else => return self.e.faultf("arithmetic on a {s}", .{@tagName(self.doxaOf(lhs))}),
    }
}

// ── Finite floats ──
//
// A `float` is always a finite number (`docs/math.md`, "Floating point"), so
// arithmetic whose result is infinite or NaN faults. With finite operands a
// quotient fails only by a zero divisor or by overflow, a power by overflow or
// by having no real value, and everything else only by overflow, so which it
// was is worked out after the test has failed.
//
// A branch after every operation would cost most of what it guards, and keep
// LLVM from combining the operations, so the tests are few:
//
// - A result that the operands' magnitudes bound needs none.
// - The rest wait, as `untested`, until something could notice: a side effect,
//   or the end of the block. One branch then tests them all. Stores to the
//   program's own memory may come first, as nothing reads it after a fault.
// - Adding, subtracting, multiplying or dividing a result that is not finite
//   gives another, so testing the last of a chain tests the chain.
//
// The fault is still the first one the program reached, at its own place: a
// failed test looks for the first untested result that is not finite, and so
// does any other fault raised while some are untested (`reportUntested`).

/// A float result not yet known to be finite.
pub const UntestedFloat = struct {
    value: ValueId,
    op: ir.ArithOp,
    /// A quotient's divisor, when it may be zero.
    divisor: ?[]const u8,
    span: ir.SrcSpan,
    /// A later untested result is finite only if this one is.
    implied: bool = false,
};

/// The most results one branch tests: each fault raised before it looks
/// through them all.
const max_untested = 16;

/// Note the float `l op r`, just emitted as `result`, as untested if it may
/// not be finite.
fn finiteResult(self: *FunctionEmitter, result: ValueId, op: ir.ArithOp, lhs: ValueId, rhs: ValueId) Error!void {
    var chained = false;
    for (self.untested_floats.items) |*earlier| {
        const keeps = switch (op) {
            .Add, .Sub, .Mul => earlier.value == lhs or earlier.value == rhs,
            .Div => earlier.value == lhs,
            else => false,
        };
        if (!keeps) continue;
        earlier.implied = true;
        chained = true;
    }
    if (!chained and staysFinite(self.f, op, lhs, rhs)) return;
    try self.untested_floats.append(self.e.alloc, .{
        .value = result,
        .op = op,
        .divisor = if (op == .Div and floatConstant(self.f, rhs) == null) self.name(rhs) else null,
        .span = self.span,
    });
    // An instrumented program checks its reads, and counts what it ran.
    if (self.e.instrument.any() or self.untested_floats.items.len == max_untested) try testFloats(self);
}

/// Test what is untested before `inst`, if that could tell.
pub fn testFloatsBefore(self: *FunctionEmitter, inst: *const ir.Inst) Error!void {
    if (self.untested_floats.items.len != 0 and !goesUnnoticed(self, inst)) try testFloats(self);
}

/// Whether a fault due before `inst` may come after it: all it does is
/// compute, write a number to the program's memory, or raise a fault of its
/// own through `FunctionEmitter.fault`.
fn goesUnnoticed(self: *const FunctionEmitter, inst: *const ir.Inst) bool {
    return switch (inst.op) {
        .constant,
        .debug_value,
        .arith,
        .neg,
        .floor,
        .convert,
        .cmp,
        .cond_not,
        .cond_binary,
        .tetra_not,
        .tetra_from_cond,
        .tetra_holds,
        .tetra_binary,
        .array_len,
        .array_get,
        .field_get,
        .slot_addr,
        .load,
        .global_addr,
        .global_load,
        => true,
        .array_set => |s| isNumber(self, s.value),
        .field_set => |s| isNumber(self, s.value),
        .store => |s| isNumber(self, s.value),
        .global_store => |s| isNumber(self, s.value),
        else => false,
    };
}

fn isNumber(self: *const FunctionEmitter, v: ValueId) bool {
    return self.doxaOf(v).isNumeric();
}

/// Fault unless every untested float is finite.
pub fn testFloats(self: *FunctionEmitter) Error!void {
    if (self.untested_floats.items.len == 0) return;
    const last = self.untested_floats.getLast();
    // Zero times a finite number is zero; times an infinity or NaN it is NaN,
    // and stays so. One multiplication a result, and one compare for them all.
    var product: []const u8 = "0.0";
    for (self.untested_floats.items) |step| {
        if (!step.implied) product = try self.tmp("fmul double {s}, {s}", .{ product, self.name(step.value) });
    }
    const bad = try self.tmp("fcmp uno double {s}, 0.0", .{product});
    const trap = try self.split("finite.trap");
    const cont = try self.split("finite.cont");
    try self.line("br i1 {s}, label %{s}, label %{s}", .{ bad, trap, cont });
    try self.enter(trap);
    _ = self.untested_floats.pop();
    try reportUntested(self);
    try faultFloat(self, last);
    try self.enter(cont);
    self.untested_floats.clearRetainingCapacity();
}

/// On the way to a fault: if an untested float is not finite, its fault came
/// first.
pub fn reportUntested(self: *FunctionEmitter) Error!void {
    for (self.untested_floats.items) |step| {
        const failed = try self.split("finite.step");
        const next = try self.split("finite.next");
        try self.line("br i1 {s}, label %{s}, label %{s}", .{ try notFinite(self, self.name(step.value)), failed, next });
        try self.enter(failed);
        try faultFloat(self, step);
        try self.enter(next);
    }
}

/// Whether the double `v` is infinite or NaN.
fn notFinite(self: *FunctionEmitter, v: []const u8) Error![]const u8 {
    const size = try self.tmp("call double @llvm.fabs.f64(double {s})", .{v});
    return self.tmp("fcmp uge double {s}, 0x7FF0000000000000", .{size});
}

/// End the block in the fault of a step whose result is not finite.
fn faultFloat(self: *FunctionEmitter, step: UntestedFloat) Error!void {
    const span = self.span;
    self.span = step.span;
    defer self.span = span;
    const result = self.name(step.value);
    const other: struct { kind: rt.FaultKind, when: []const u8 } = if (step.divisor) |divisor|
        .{ .kind = .div_by_zero, .when = try self.tmp("fcmp oeq double {s}, 0.0", .{divisor}) }
    else if (step.op == .Pow)
        .{ .kind = .no_real_power, .when = try self.tmp("fcmp uno double {s}, {s}", .{ result, result }) }
    else
        return self.raise(.float_overflow, null, "0", "0");
    const yes = try self.split("finite.other");
    const no = try self.split("finite.ovf");
    try self.line("br i1 {s}, label %{s}, label %{s}", .{ other.when, yes, no });
    try self.enter(yes);
    try self.raise(other.kind, null, "0", "0");
    try self.enter(no);
    try self.raise(.float_overflow, null, "0", "0");
}

const max_float = std.math.floatMax(f64);

/// Whether `l op r` is finite for every pair of values the operands can have.
/// Rounding never reverses an order, so a result is at most the one computed
/// from the operands' largest magnitudes, rounded the same way: `x + 1.0`
/// cannot leave the range of `float`, for any `x`.
fn staysFinite(f: *const ir.Function, op: ir.ArithOp, lhs: ValueId, rhs: ValueId) bool {
    const l = magnitude(f, lhs, 4);
    const r = magnitude(f, rhs, 4);
    return std.math.isFinite(switch (op) {
        .Add, .Sub => l + r,
        .Mul => l * r,
        .Div => l / (floatConstant(f, rhs) orelse return false),
        else => return false,
    });
}

/// The largest magnitude the float `v` can have, as far as its definition
/// says within `depth` steps.
fn magnitude(f: *const ir.Function, v: ValueId, depth: u8) f64 {
    const op = definition(f, v) orelse return max_float;
    if (depth == 0) return max_float;
    return @min(max_float, switch (op) {
        .constant => |c| if (c == .float) @abs(c.float) else max_float,
        .convert => |u| switch (f.typeOf(u.operand).doxa) {
            .Int => 9223372036854775808.0,
            .Byte => 255.0,
            else => max_float,
        },
        .neg => |u| magnitude(f, u.operand, depth - 1),
        .floor => |u| @ceil(magnitude(f, u.operand, depth - 1)),
        .arith => |a| switch (a.op) {
            .Add, .Sub => magnitude(f, a.lhs, depth - 1) + magnitude(f, a.rhs, depth - 1),
            .Mul => magnitude(f, a.lhs, depth - 1) * magnitude(f, a.rhs, depth - 1),
            .Min, .Max => @max(magnitude(f, a.lhs, depth - 1), magnitude(f, a.rhs, depth - 1)),
            .Div => magnitude(f, a.lhs, depth - 1) / (floatConstant(f, a.rhs) orelse return max_float),
            else => max_float,
        },
        else => max_float,
    });
}

/// The magnitude of a float constant that is not zero.
fn floatConstant(f: *const ir.Function, v: ValueId) ?f64 {
    const op = definition(f, v) orelse return null;
    if (op != .constant or op.constant != .float or op.constant.float == 0) return null;
    return @abs(op.constant.float);
}

fn definition(f: *const ir.Function, v: ValueId) ?ir.Op {
    return switch (f.values[@intFromEnum(v)].def) {
        .param => null,
        .inst => |d| f.blocks[@intFromEnum(d.block)].insts[d.index].op,
    };
}

/// Fault when a float, or a float in an array, that a Zig function returned is
/// not finite. `v` is of type `t`; any other type holds nothing to test.
pub fn zigFinite(self: *FunctionEmitter, t: HIRType, v: []const u8) Error!void {
    const bad = switch (t) {
        .Float => try notFinite(self, v),
        .Array => blk: {
            var element = t;
            while (element == .Array) element = element.Array.element.*;
            if (element != .Float) return;
            break :blk try self.tmp("xor i1 {s}, true", .{try self.tmp("call i1 @doxa_floats_finite(ptr {s})", .{v})});
        },
        else => return,
    };
    const trap = try self.split("zig.trap");
    const cont = try self.split("zig.cont");
    try self.line("br i1 {s}, label %{s}, label %{s}", .{ bad, trap, cont });
    try self.enter(trap);
    try self.fault(.zig_not_finite, null, "0", "0");
    try self.enter(cont);
}

/// `l` where `cmp` holds of it and `r`, else `r`: one machine instruction for
/// two floats.
fn pick(self: *FunctionEmitter, cmp: []const u8, ty: []const u8, l: []const u8, r: []const u8) Error![]const u8 {
    const first = try self.tmp("{s} {s} {s}, {s}", .{ cmp, ty, l, r });
    return self.tmp("select i1 {s}, {s} {s}, {s} {s}", .{ first, ty, l, ty, r });
}

/// The bare instruction a wrapping op lowers to: modular by definition.
pub fn wrapping(op: ir.ArithOp) []const u8 {
    return switch (op) {
        .WrapAdd => "add",
        .WrapSub => "sub",
        .WrapMul => "mul",
        else => unreachable,
    };
}

/// `add`, `sub` or `mul` on an `int` (signed `i64`) or a `byte` (unsigned
/// `i8`): bare when the ranges prove the result fits the type, else checked
/// with a fault on overflow or underflow. Wrapping is only ever explicit,
/// through `+%`, `-%` and `*%`.
pub fn checkedArith(self: *FunctionEmitter, op: ir.ArithOp, operand_type: HIRType, l: []const u8, r: []const u8, lr: IntRange, rr: IntRange) Error![]const u8 {
    const bare = switch (op) {
        .Add => "add",
        .Sub => "sub",
        .Mul => "mul",
        else => unreachable,
    };
    const sign, const width = switch (operand_type) {
        .Int => .{ "s", "i64" },
        .Byte => .{ "u", "i8" },
        else => unreachable,
    };
    if (int_range.arithCannotOverflow(op, operand_type, lr, rr)) {
        return self.tmp("{s} {s} {s}, {s}", .{ bare, width, l, r });
    }
    const pair = try self.tmp("call {{ {s}, i1 }} @llvm.{s}{s}.with.overflow.{s}({s} {s}, {s} {s})", .{ width, sign, bare, width, width, l, width, r });
    return overflowChecked(self, width, pair);
}

/// The value of a `{ width, i1 }` result-and-overflow `pair`, faulting
/// with `Integer overflow` when the flag is set.
pub fn overflowChecked(self: *FunctionEmitter, width: []const u8, pair: []const u8) Error![]const u8 {
    const result = try self.tmp("extractvalue {{ {s}, i1 }} {s}, 0", .{ width, pair });
    const overflowed = try self.tmp("extractvalue {{ {s}, i1 }} {s}, 1", .{ width, pair });
    const trap = try self.split("ovf.trap");
    const cont = try self.split("ovf.cont");
    try self.line("br i1 {s}, label %{s}, label %{s}", .{ overflowed, trap, cont });
    try self.enter(trap);
    try self.fault(.overflow, null, "0", "0");
    try self.enter(cont);
    return result;
}

/// Trap when a divisor the ranges do not prove non-zero is zero:
/// a division or remainder by zero is undefined in LLVM. `width` is the
/// divisor's type, `i64` or `i8`.
pub fn divisorGuard(self: *FunctionEmitter, width: []const u8, divisor: []const u8, facts: int_range.SignFacts) Error!void {
    if (facts.divisorNonZero()) return;
    const zero = try self.tmp("icmp eq {s} {s}, 0", .{ width, divisor });
    const trap = try self.split("div0.trap");
    const cont = try self.split("div0.cont");
    try self.line("br i1 {s}, label %{s}, label %{s}", .{ zero, trap, cont });
    try self.enter(trap);
    try self.fault(.div_by_zero, null, "0", "0");
    try self.enter(cont);
}

/// Fault with `Integer overflow` on minInt // -1, the one quotient with no
/// `i64`, unless the ranges rule that pair out: `sdiv` must never see it.
fn quotientGuard(self: *FunctionEmitter, dividend: []const u8, divisor: []const u8, facts: int_range.SignFacts) Error!void {
    if (!facts.min_by_neg_one) return;
    const by_neg_one = try self.tmp("icmp eq i64 {s}, -1", .{divisor});
    const of_min = try self.tmp("icmp eq i64 {s}, -9223372036854775808", .{dividend});
    try overflowGuard(self, try self.tmp("and i1 {s}, {s}", .{ by_neg_one, of_min }));
}

/// The divisor `srem` is given: -1 becomes 1 unless the ranges rule out
/// minInt % -1. A remainder by either is 0, so nothing changes but that
/// `srem`, undefined on minInt and -1, never sees them.
fn remainderDivisor(self: *FunctionEmitter, divisor: []const u8, facts: int_range.SignFacts) Error![]const u8 {
    if (!facts.min_by_neg_one) return divisor;
    const by_neg_one = try self.tmp("icmp eq i64 {s}, -1", .{divisor});
    return self.tmp("select i1 {s}, i64 1, i64 {s}", .{ by_neg_one, divisor });
}

pub fn correction(self: *FunctionEmitter, remainder: []const u8, dividend: []const u8, divisor: []const u8, dividend_sign_decided: bool) Error![]const u8 {
    const non_zero = try self.tmp("icmp ne i64 {s}, 0", .{remainder});
    const sign = if (dividend_sign_decided) dividend else try self.tmp("xor i64 {s}, {s}", .{ dividend, divisor });
    const negative = try self.tmp("icmp slt i64 {s}, 0", .{sign});
    return self.tmp("and i1 {s}, {s}", .{ non_zero, negative });
}

/// Floored `%` in the cheapest exact shape the facts allow
/// (`int_range.planModulo`).
pub fn flooredMod(self: *FunctionEmitter, dividend: []const u8, divisor: []const u8, facts: int_range.SignFacts) Error![]const u8 {
    switch (int_range.planModulo(facts)) {
        .urem_const => |mag| return self.tmp("urem i64 {s}, {d}", .{ dividend, mag }),
        .urem_const_negated => |mag| {
            const residue = try self.tmp("urem i64 {s}, {d}", .{ dividend, mag });
            const non_zero = try self.tmp("icmp ne i64 {s}, 0", .{residue});
            const adjust = try self.tmp("select i1 {s}, i64 {d}, i64 0", .{ non_zero, mag });
            return self.tmp("sub i64 {s}, {s}", .{ residue, adjust });
        },
        .srem_bare => {
            try divisorGuard(self, "i64", divisor, facts);
            return self.tmp("srem i64 {s}, {s}", .{ dividend, try remainderDivisor(self, divisor, facts) });
        },
        .fixup_dividend_sign, .fixup_general => {
            try divisorGuard(self, "i64", divisor, facts);
            const residue = try self.tmp("srem i64 {s}, {s}", .{ dividend, try remainderDivisor(self, divisor, facts) });
            const cond = try correction(self, residue, dividend, divisor, int_range.planModulo(facts) == .fixup_dividend_sign);
            const adjust = try self.tmp("select i1 {s}, i64 {s}, i64 0", .{ cond, divisor });
            return self.tmp("add i64 {s}, {s}", .{ residue, adjust });
        },
    }
}

/// Floored `//` (`int_range.planDiv`).
pub fn flooredDiv(self: *FunctionEmitter, dividend: []const u8, divisor: []const u8, facts: int_range.SignFacts) Error![]const u8 {
    switch (int_range.planDiv(facts)) {
        .shift_floor => |k| {
            const residue = try self.tmp("urem i64 {s}, {d}", .{ dividend, @as(u64, 1) << k });
            const cleared = try self.tmp("sub i64 {s}, {s}", .{ dividend, residue });
            return self.tmp("ashr i64 {s}, {d}", .{ cleared, k });
        },
        .sdiv_bare => {
            try divisorGuard(self, "i64", divisor, facts);
            try quotientGuard(self, dividend, divisor, facts);
            return self.tmp("sdiv i64 {s}, {s}", .{ dividend, divisor });
        },
        .fixup_dividend_sign, .fixup_general => {
            try divisorGuard(self, "i64", divisor, facts);
            try quotientGuard(self, dividend, divisor, facts);
            const quotient = try self.tmp("sdiv i64 {s}, {s}", .{ dividend, divisor });
            const residue = try self.tmp("srem i64 {s}, {s}", .{ dividend, divisor });
            const cond = try correction(self, residue, dividend, divisor, int_range.planDiv(facts) == .fixup_dividend_sign);
            const adjust = try self.tmp("zext i1 {s} to i64", .{cond});
            return self.tmp("sub i64 {s}, {s}", .{ quotient, adjust });
        },
    }
}

pub fn convert(self: *FunctionEmitter, inst: *const ir.Inst, operand: ValueId) Error!void {
    const from = self.doxaOf(operand);
    const to = self.f.typeOf(inst.result.?).doxa;
    const v = self.name(operand);
    switch (to) {
        .Float => switch (from) {
            .Int => try self.def(inst, "sitofp i64 {s} to double", .{v}),
            .Byte => try self.def(inst, "uitofp i8 {s} to double", .{v}),
            else => return self.e.faultf("converts a {s} to a float", .{@tagName(from)}),
        },
        .Int => switch (from) {
            .Byte => try self.def(inst, "zext i8 {s} to i64", .{v}),
            // Truncated toward zero, a float has an int exactly when it lies in
            // `[-2^63, 2^63)` (both ends are doubles, spelled exactly in hex).
            // `fptosi` is undefined outside it.
            .Float => {
                const above = try self.tmp("fcmp oge double {s}, 0xC3E0000000000000", .{v});
                const below = try self.tmp("fcmp olt double {s}, 0x43E0000000000000", .{v});
                const fits = try self.tmp("and i1 {s}, {s}", .{ above, below });
                try overflowGuard(self, try self.tmp("xor i1 {s}, true", .{fits}));
                try self.def(inst, "fptosi double {s} to i64", .{v});
            },
            else => return self.e.faultf("converts a {s} to an int", .{@tagName(from)}),
        },
        // A value with no byte faults like byte arithmetic leaving `[0, 255]`.
        .Byte => switch (from) {
            .Int => {
                const range = self.range(operand);
                const fits = range.isNonNegative() and (if (range.konst) |c| c <= 255 else range.hi_known and range.hi <= 255);
                if (!fits) try overflowGuard(self, try self.tmp("icmp ugt i64 {s}, 255", .{v}));
                try self.def(inst, "trunc i64 {s} to i8", .{v});
            },
            // Truncated toward zero, so `(-1, 256)` has a byte.
            .Float => {
                const above = try self.tmp("fcmp ogt double {s}, -1.0", .{v});
                const below = try self.tmp("fcmp olt double {s}, 256.0", .{v});
                const fits = try self.tmp("and i1 {s}, {s}", .{ above, below });
                try overflowGuard(self, try self.tmp("xor i1 {s}, true", .{fits}));
                try self.def(inst, "fptoui double {s} to i8", .{v});
            },
            else => return self.e.faultf("converts a {s} to a byte", .{@tagName(from)}),
        },
        else => return self.e.faultf("converts to a {s}", .{@tagName(to)}),
    }
}

/// Fault with `Integer overflow` when `overflows`, a verdict that a result has
/// no value of its type, holds.
fn overflowGuard(self: *FunctionEmitter, overflows: []const u8) Error!void {
    const trap = try self.split("range.trap");
    const cont = try self.split("range.cont");
    try self.line("br i1 {s}, label %{s}, label %{s}", .{ overflows, trap, cont });
    try self.enter(trap);
    try self.fault(.overflow, null, "0", "0");
    try self.enter(cont);
}

pub fn compare(self: *FunctionEmitter, inst: *const ir.Inst, op: ir.CompareOp, lhs: ValueId, rhs: ValueId) Error!void {
    const l = self.name(lhs);
    const r = self.name(rhs);
    const signed = [_][]const u8{ "eq", "ne", "slt", "sle", "sgt", "sge" };
    const unsigned = [_][]const u8{ "eq", "ne", "ult", "ule", "ugt", "uge" };
    const ordered = [_][]const u8{ "oeq", "une", "olt", "ole", "ogt", "oge" };
    const i = @intFromEnum(op);
    switch (self.doxaOf(lhs)) {
        .Int, .Enum => try self.def(inst, "icmp {s} i64 {s}, {s}", .{ signed[i], l, r }),
        .Byte => try self.def(inst, "icmp {s} i8 {s}, {s}", .{ unsigned[i], l, r }),
        .Tetra => try self.def(inst, "icmp {s} i2 {s}, {s}", .{ signed[i], l, r }),
        .Float => try self.def(inst, "fcmp {s} double {s}, {s}", .{ ordered[i], l, r }),
        .Nothing => try self.def(inst, "icmp {s} i1 0, 0", .{signed[i]}),
        .String => {
            const a = try self.stringParts(l);
            const b = try self.stringParts(r);
            switch (op) {
                .Eq, .Ne => if (oneByte(self, lhs) != null or oneByte(self, rhs) != null) {
                    try oneByteEquality(self, inst, op == .Ne, lhs, a, rhs, b);
                } else if (op == .Eq) {
                    try self.def(inst, "call i1 @doxa_str_eq(ptr {s}, i64 {s}, ptr {s}, i64 {s})", .{ a.ptr, a.len, b.ptr, b.len });
                } else {
                    const eq = try self.tmp("call i1 @doxa_str_eq(ptr {s}, i64 {s}, ptr {s}, i64 {s})", .{ a.ptr, a.len, b.ptr, b.len });
                    try self.def(inst, "xor i1 {s}, true", .{eq});
                },
                // Byte-wise lexicographic (`docs/strings.md`).
                else => {
                    const order = try self.tmp("call i32 @doxa_str_cmp(ptr {s}, i64 {s}, ptr {s}, i64 {s})", .{ a.ptr, a.len, b.ptr, b.len });
                    try self.def(inst, "icmp {s} i32 {s}, 0", .{ signed[i], order });
                },
            }
        },
        else => |t| return self.e.faultf("compares {s} values", .{@tagName(t)}),
    }
}

/// A string known to be one byte long: a constant's one byte, or a `str_char`
/// view (whose bounds check has already run, so its byte may be loaded).
const OneByte = union(enum) { konst: u8, view };

fn oneByte(self: *const FunctionEmitter, v: ValueId) ?OneByte {
    const d = switch (self.f.values[@intFromEnum(v)].def) {
        .inst => |d| d,
        .param => return null,
    };
    return switch (self.f.blocks[@intFromEnum(d.block)].insts[d.index].op) {
        .constant => |c| switch (c) {
            .string => |s| if (s.len == 1) .{ .konst = s[0] } else null,
            else => null,
        },
        .str_char => .view,
        else => null,
    };
}

fn oneByteValue(self: *FunctionEmitter, known: OneByte, parts: FunctionEmitter.Parts) Error![]const u8 {
    return switch (known) {
        .konst => |c| std.fmt.allocPrint(self.e.alloc, "{d}", .{c}),
        .view => self.tmp("load i8, ptr {s}", .{parts.ptr}),
    };
}

/// `==` (or `!=` when `negate`) of two strings, at least one known to be one
/// byte long: a byte compare, with no call. The other string's byte is read
/// only once its length is known to be 1, so an empty string's `null` pointer
/// is never loaded.
fn oneByteEquality(self: *FunctionEmitter, inst: *const ir.Inst, negate: bool, lhs: ValueId, a: FunctionEmitter.Parts, rhs: ValueId, b: FunctionEmitter.Parts) Error!void {
    const pred = if (negate) "ne" else "eq";
    const l1 = oneByte(self, lhs);
    const r1 = oneByte(self, rhs);
    if (l1 != null and r1 != null) {
        const x = try oneByteValue(self, l1.?, a);
        const y = try oneByteValue(self, r1.?, b);
        return self.def(inst, "icmp {s} i8 {s}, {s}", .{ pred, x, y });
    }
    const known: OneByte, const known_parts, const other = if (l1) |k| .{ k, a, b } else .{ r1.?, b, a };
    const x = try oneByteValue(self, known, known_parts);
    const is_one = try self.tmp("icmp eq i64 {s}, 1", .{other.len});
    const load = try self.split("streq.byte");
    const done = try self.split("streq.done");
    const from = self.label;
    try self.line("br i1 {s}, label %{s}, label %{s}", .{ is_one, load, done });
    try self.enter(load);
    const y = try self.tmp("load i8, ptr {s}", .{other.ptr});
    const same = try self.tmp("icmp {s} i8 {s}, {s}", .{ pred, x, y });
    try self.line("br label %{s}", .{done});
    try self.enter(done);
    try self.def(inst, "phi i1 [ {s}, %{s} ], [ {s}, %{s} ]", .{ if (negate) "true" else "false", from, same, load });
}
