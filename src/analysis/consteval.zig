//! The compile-time evaluator: what a constant expression computes.
//!
//! A *constant expression* is defined by the language, not by what any pass
//! manages to fold: literals, `const` bindings whose initializer is itself
//! constant, and operators and conversions (`@int`, `@float`, `@byte`) over
//! those. Everything else is "not a constant" — its own state, never a
//! stand-in value — and is left to run.
//!
//! The arithmetic here is the program's arithmetic, operation for operation:
//! `int`, `byte` and `float` are checked, `//` and `%` are floored, and the
//! tetra operators read the same truth tables codegen emits. Where the program
//! would trap — an overflow, a division by zero, a conversion with no value,
//! text that names no number — a constant expression has no value, and that is a
//! compile error at the operator (`report`). Text is read by the runtime's own
//! parsers.
//!
//! Two callers: the analyzer, which `evaluate`s a `const` initializer and an
//! array size, and the constant folder, which applies `binary`, `unary` and
//! `convert` to operands it has already folded to literals.

const std = @import("std");
const ast = @import("../ast/ast.zig");
const TokenType = @import("../types/token.zig").TokenType;
const types = @import("../types/types.zig");
const TokenLiteral = types.TokenLiteral;
const Tetra = types.Tetra;
const Reporter = @import("../utils/reporting.zig").Reporter;
const Location = @import("../utils/reporting.zig").Location;
const ErrorCode = @import("../utils/errors.zig").ErrorCode;
const rt = @import("../runtime/doxa_rt.zig");

/// Why a constant expression has no value.
pub const Fault = enum {
    /// An `int` result outside 64 bits.
    overflow,
    /// A `float` result too large to be finite.
    float_overflow,
    /// A negative number to a power that is a fraction.
    no_real_power,
    /// `//`, `%` or `/` by zero.
    division_by_zero,
    /// `@int` of a float outside the range of `int`.
    int_out_of_range,
    /// `@byte` of a number outside 0–255.
    byte_out_of_range,
    /// `@int`, `@float` or `@byte` of text that names no such number.
    unparsable,
};

/// One operation's result.
pub const Outcome = union(enum) {
    value: TokenLiteral,
    /// An operand or an operator outside the constant language.
    not_constant,
    fault: Fault,
};

/// A whole expression's result. A fault names the node it happened at.
pub const Evaluation = union(enum) {
    value: TokenLiteral,
    not_constant,
    fault: struct { fault: Fault, site: *const ast.Expr },
};

/// Report `fault` at `location` as a compile error.
pub fn report(reporter: *Reporter, location: Location, fault: Fault) void {
    switch (fault) {
        .overflow => reporter.reportCompileError(location, ErrorCode.ARITHMETIC_OVERFLOW, "integer overflow in a constant expression", .{}),
        .float_overflow => reporter.reportCompileError(location, ErrorCode.ARITHMETIC_OVERFLOW, "float overflow in a constant expression", .{}),
        .no_real_power => reporter.reportCompileError(location, ErrorCode.NO_REAL_POWER, "power with no real value in a constant expression", .{}),
        .division_by_zero => reporter.reportCompileError(location, ErrorCode.CONSTANT_DIVISION_BY_ZERO, "division by zero in a constant expression", .{}),
        .int_out_of_range => reporter.reportCompileError(location, ErrorCode.INTEGER_VALUE_OUT_OF_RANGE, "@int of a float with no int value (out of range) in a constant expression", .{}),
        .byte_out_of_range => reporter.reportCompileError(location, ErrorCode.BYTE_VALUE_OUT_OF_RANGE, "byte value out of range (must be 0-255) in a constant expression", .{}),
        .unparsable => reporter.reportCompileError(location, ErrorCode.UNPARSABLE_CONVERSION, "the text names no number of the converted type in a constant expression", .{}),
    }
}

/// The value of `expr`, if it is a constant expression. `names` answers for
/// what the walk cannot see itself:
///
/// - `constantOf(*const ast.Expr) ?TokenLiteral` — the value of the binding a
///   name expression reads, when that binding is a constant;
/// - `fixedLengthOf(*const ast.Expr) ?i64` — the length of a fixed-size array
///   an expression denotes.
pub fn evaluate(expr: *const ast.Expr, names: anytype) Evaluation {
    return switch (expr.data) {
        .Literal => |literal| .{ .value = literal },
        .Grouping => |inner| if (inner) |e| evaluate(e, names) else .not_constant,
        .Variable => if (names.constantOf(expr)) |value| .{ .value = value } else .not_constant,
        .Unary => |u| switch (evaluate(u.right.?, names)) {
            .value => |v| at(expr, unary(u.operator.type, v)),
            else => |other| other,
        },
        .Binary => |b| evaluateBinary(expr, b.operator.type, b.left.?, b.right.?, names),
        .Logical => |l| evaluateBinary(expr, l.operator.type, l.left, l.right, names),
        .InternalCall => |call| if (call.method.type == .LENGTH)
            if (names.fixedLengthOf(call.receiver)) |n| .{ .value = .{ .int = n } } else .not_constant
        else switch (evaluate(call.receiver, names)) {
            .value => |v| if (isPick(call.method.type)) switch (evaluate(call.arguments[0], names)) {
                .value => |other| at(expr, pick(call.method.type, v, other)),
                else => |other| other,
            } else at(expr, convert(call.method.type, v)),
            else => |other| other,
        },
        else => .not_constant,
    };
}

/// A deciding left operand skips the right, including its potential faults.
/// Like control flow, `both` holds and `neither` does not.
pub fn shortCircuit(op: TokenType, left: TokenLiteral) ?TokenLiteral {
    if (left != .tetra) return null;
    return switch (op) {
        .AND => if (holds(left.tetra)) null else .{ .tetra = .false },
        .OR => if (holds(left.tetra)) .{ .tetra = .true } else null,
        else => null,
    };
}

fn evaluateBinary(expr: *const ast.Expr, op: TokenType, left: *const ast.Expr, right: *const ast.Expr, names: anytype) Evaluation {
    const l = switch (evaluate(left, names)) {
        .value => |v| v,
        else => |other| return other,
    };
    if (shortCircuit(op, l)) |value| return .{ .value = value };
    const r = switch (evaluate(right, names)) {
        .value => |v| v,
        else => |other| return other,
    };
    return at(expr, binary(op, l, r));
}

/// `outcome` as the evaluation of `expr`: a fault happened there.
fn at(expr: *const ast.Expr, outcome: Outcome) Evaluation {
    return switch (outcome) {
        .value => |v| .{ .value = v },
        .not_constant => .not_constant,
        .fault => |fault| .{ .fault = .{ .fault = fault, .site = expr } },
    };
}

// ── Operators ──

/// `l op r` for a binary arithmetic, comparison or tetra operator.
pub fn binary(op: TokenType, l: TokenLiteral, r: TokenLiteral) Outcome {
    return switch (op) {
        .PLUS, .MINUS, .ASTERISK, .SLASH, .DOUBLE_SLASH, .MODULO, .POWER, .PLUS_WRAP, .MINUS_WRAP, .ASTERISK_WRAP => arithmetic(op, l, r),
        .LESS, .LESS_EQUAL, .GREATER, .GREATER_EQUAL, .EQUALITY, .BANG_EQUAL => compare(op, l, r),
        .AND, .OR, .XOR, .IFF, .NAND, .NOR, .IMPLIES => switch (l) {
            .tetra => |a| switch (r) {
                .tetra => |b| .{ .value = .{ .tetra = tetraBinary(op, a, b) } },
                else => .not_constant,
            },
            else => .not_constant,
        },
        else => .not_constant,
    };
}

/// `op v` for unary minus and tetra `not`.
pub fn unary(op: TokenType, v: TokenLiteral) Outcome {
    return switch (op) {
        .MINUS => switch (v) {
            .int => |i| if (std.math.negate(i)) |n| .{ .value = .{ .int = n } } else |_| .{ .fault = .overflow },
            .float => |f| .{ .value = .{ .float = -f } },
            .byte => |b| if (b == 0) .{ .value = .{ .byte = 0 } } else .{ .fault = .overflow },
            else => .not_constant,
        },
        .MINUS_WRAP => switch (v) {
            .int => |i| .{ .value = .{ .int = 0 -% i } },
            .byte => |b| .{ .value = .{ .byte = 0 -% b } },
            else => .not_constant,
        },
        // `false` and `true` swap; `both` and `neither` are their own negation.
        .NOT => switch (v) {
            .tetra => |t| .{ .value = .{ .tetra = switch (t) {
                .true => .false,
                .false => .true,
                .both, .neither => t,
            } } },
            else => .not_constant,
        },
        else => .not_constant,
    };
}

/// Whether `method` chooses one of two numbers: `@min` or `@max`.
pub fn isPick(method: TokenType) bool {
    return method == .MIN or method == .MAX;
}

/// `@min` or `@max` of two numbers, in their common type: `l` when it is the
/// lesser or the greater, else `r`, as the program computes it.
pub fn pick(method: TokenType, l: TokenLiteral, r: TokenLiteral) Outcome {
    const op: std.math.CompareOperator = if (method == .MIN) .lt else .gt;
    return .{ .value = switch (domainOf(l, r) orelse return .not_constant) {
        .float => .{ .float = if (std.math.compare(asFloat(l), op, asFloat(r))) asFloat(l) else asFloat(r) },
        .int => .{ .int = if (std.math.compare(asInt(l), op, asInt(r))) asInt(l) else asInt(r) },
        .byte => if (std.math.compare(l.byte, op, r.byte)) l else r,
    } };
}

/// An intrinsic of one number or string: a conversion (`@int`, `@float`,
/// `@byte`), whose text is read by the runtime's own parsers, or `@floor`.
pub fn convert(method: TokenType, v: TokenLiteral) Outcome {
    return switch (method) {
        .TOINT => switch (v) {
            .int => .{ .value = v },
            .byte => |b| .{ .value = .{ .int = b } },
            .float => |f| if (rt.truncateToInt(f)) |i| .{ .value = .{ .int = i } } else .{ .fault = .int_out_of_range },
            .string => |text| if (rt.parseIntText(text)) |i| .{ .value = .{ .int = i } } else .{ .fault = .unparsable },
            else => .not_constant,
        },
        .TOFLOAT => switch (v) {
            .float => .{ .value = v },
            .int => |i| .{ .value = .{ .float = @floatFromInt(i) } },
            .byte => |b| .{ .value = .{ .float = @floatFromInt(b) } },
            .string => |text| if (rt.parseFloatText(text)) |f| .{ .value = .{ .float = f } } else .{ .fault = .unparsable },
            else => .not_constant,
        },
        .TOBYTE => switch (v) {
            .byte => .{ .value = v },
            .int => |i| if (std.math.cast(u8, i)) |b| .{ .value = .{ .byte = b } } else .{ .fault = .byte_out_of_range },
            .float => |f| if (std.math.cast(u8, rt.truncateToInt(f) orelse -1)) |b| .{ .value = .{ .byte = b } } else .{ .fault = .byte_out_of_range },
            .string => |text| if (rt.parseByteText(text)) |b| .{ .value = .{ .byte = b } } else .{ .fault = .unparsable },
            else => .not_constant,
        },
        .FLOOR => if (v == .float) .{ .value = .{ .float = @floor(v.float) } } else .not_constant,
        else => .not_constant,
    };
}

/// Whether a tetra condition takes its branch: `true` and `both` hold.
pub fn holds(t: Tetra) bool {
    return t == .true or t == .both;
}

/// The operand kind an arithmetic or comparison operator works in: float
/// dominates, then int; two bytes stay byte (`docs/math.md`).
const Domain = enum { int, float, byte };

fn domainOf(l: TokenLiteral, r: TokenLiteral) ?Domain {
    const numeric = struct {
        fn kind(v: TokenLiteral) ?Domain {
            return switch (v) {
                .int => .int,
                .float => .float,
                .byte => .byte,
                else => null,
            };
        }
    };
    const a = numeric.kind(l) orelse return null;
    const b = numeric.kind(r) orelse return null;
    if (a == .float or b == .float) return .float;
    if (a == .int or b == .int) return .int;
    return .byte;
}

fn asFloat(v: TokenLiteral) f64 {
    return switch (v) {
        .int => |i| @floatFromInt(i),
        .byte => |b| @floatFromInt(b),
        .float => |f| f,
        else => unreachable,
    };
}

fn asInt(v: TokenLiteral) i64 {
    return switch (v) {
        .int => |i| i,
        .byte => |b| b,
        else => unreachable,
    };
}

fn arithmetic(op: TokenType, l: TokenLiteral, r: TokenLiteral) Outcome {
    const domain = domainOf(l, r) orelse return .not_constant;
    // `/` is float division whatever its operands.
    if (op == .SLASH) {
        if (asFloat(r) == 0) return .{ .fault = .division_by_zero };
        return finite(asFloat(l) / asFloat(r));
    }
    return switch (domain) {
        .float => finite(switch (op) {
            .PLUS => asFloat(l) + asFloat(r),
            .MINUS => asFloat(l) - asFloat(r),
            .ASTERISK => asFloat(l) * asFloat(r),
            .POWER => std.math.pow(f64, asFloat(l), asFloat(r)),
            // `//` and `%` take integers; analysis rejects a float operand.
            else => return .not_constant,
        }),
        .int => intArithmetic(op, asInt(l), asInt(r)),
        .byte => byteArithmetic(op, l.byte, r.byte),
    };
}

/// A `float` result, which is always finite. Of finite operands, only a power
/// with no real value is NaN.
fn finite(result: f64) Outcome {
    if (std.math.isNan(result)) return .{ .fault = .no_real_power };
    if (std.math.isInf(result)) return .{ .fault = .float_overflow };
    return .{ .value = .{ .float = result } };
}

fn intArithmetic(op: TokenType, a: i64, b: i64) Outcome {
    const result: i64 = switch (op) {
        .PLUS => std.math.add(i64, a, b) catch return .{ .fault = .overflow },
        .MINUS => std.math.sub(i64, a, b) catch return .{ .fault = .overflow },
        .ASTERISK => std.math.mul(i64, a, b) catch return .{ .fault = .overflow },
        .PLUS_WRAP => a +% b,
        .MINUS_WRAP => a -% b,
        .ASTERISK_WRAP => a *% b,
        .DOUBLE_SLASH => blk: {
            if (b == 0) return .{ .fault = .division_by_zero };
            if (a == std.math.minInt(i64) and b == -1) return .{ .fault = .overflow };
            break :blk @divFloor(a, b);
        },
        .MODULO => blk: {
            if (b == 0) return .{ .fault = .division_by_zero };
            // The floored remainder by -1 is 0, including of minInt.
            if (b == -1) break :blk 0;
            break :blk @mod(a, b);
        },
        .POWER => intPower(a, b) orelse return .{ .fault = .overflow },
        else => return .not_constant,
    };
    return .{ .value = .{ .int = result } };
}

/// `a ** b` exactly, as `@doxa.int.pow`: null when the power has no `int`
/// value. A negative exponent truncates the fraction toward zero, and `0` to
/// one is infinite.
fn intPower(a: i64, b: i64) ?i64 {
    if (b < 0) return switch (a) {
        0 => null,
        1 => 1,
        -1 => if (b & 1 != 0) -1 else 1,
        else => 0,
    };
    var acc: i64 = 1;
    var base = a;
    var exp = b;
    while (exp != 0) {
        if (exp & 1 != 0) acc = std.math.mul(i64, acc, base) catch return null;
        exp >>= 1;
        // Squaring past the range matters only when a later bit uses it.
        if (exp != 0) base = std.math.mul(i64, base, base) catch return null;
    }
    return acc;
}

fn byteArithmetic(op: TokenType, a: u8, b: u8) Outcome {
    const result: u8 = switch (op) {
        .PLUS => std.math.add(u8, a, b) catch return .{ .fault = .overflow },
        .MINUS => std.math.sub(u8, a, b) catch return .{ .fault = .overflow },
        .ASTERISK => std.math.mul(u8, a, b) catch return .{ .fault = .overflow },
        .PLUS_WRAP => a +% b,
        .MINUS_WRAP => a -% b,
        .ASTERISK_WRAP => a *% b,
        .DOUBLE_SLASH => if (b == 0) return .{ .fault = .division_by_zero } else a / b,
        .MODULO => if (b == 0) return .{ .fault = .division_by_zero } else a % b,
        .POWER => blk: {
            // For a base of at least 2 the running product only grows, so
            // the first step past 255 is the power's overflow.
            if (a <= 1) break :blk if (a == 0 and b != 0) 0 else 1;
            var acc: u8 = 1;
            for (0..b) |_| acc = std.math.mul(u8, acc, a) catch return .{ .fault = .overflow };
            break :blk acc;
        },
        else => return .not_constant,
    };
    return .{ .value = .{ .byte = result } };
}

fn compare(op: TokenType, l: TokenLiteral, r: TokenLiteral) Outcome {
    const order: std.math.Order = if (domainOf(l, r)) |domain| switch (domain) {
        .float => std.math.order(asFloat(l), asFloat(r)),
        .int, .byte => std.math.order(asInt(l), asInt(r)),
    } else switch (l) {
        .tetra => |a| switch (r) {
            .tetra => |b| switch (op) {
                .EQUALITY, .BANG_EQUAL => if (a == b) .eq else .lt,
                else => return .not_constant,
            },
            else => return .not_constant,
        },
        else => return .not_constant,
    };
    const result = switch (op) {
        .LESS => order == .lt,
        .LESS_EQUAL => order != .gt,
        .GREATER => order == .gt,
        .GREATER_EQUAL => order != .lt,
        .EQUALITY => order == .eq,
        .BANG_EQUAL => order != .eq,
        else => unreachable,
    };
    return .{ .value = .{ .tetra = if (result) .true else .false } };
}

// ── Tetra truth tables ──

/// A tetra's code in the compiled program: `false` 0, `true` 1, `both` 2,
/// `neither` 3.
pub fn tetraCode(t: Tetra) u2 {
    return switch (t) {
        .false => 0,
        .true => 1,
        .both => 2,
        .neither => 3,
    };
}

fn tetraOfCode(code: u2) Tetra {
    return switch (code) {
        0 => .false,
        1 => .true,
        2 => .both,
        3 => .neither,
    };
}

/// A binary tetra operator's truth table, indexed `[lhs code][rhs code]`.
pub const TruthTable = [4][4]u2;

/// The truth table of every binary tetra operator. First-order logic yields
/// `true` or `false`: an operator reads whether each operand holds (`both`
/// does, `neither` does not) and never makes a contradiction itself
/// (`docs/tetras.md`). Codegen emits these same tables, so a folded operator
/// and a run one cannot disagree.
pub const truth_tables = struct {
    pub const @"and" = truthTable(struct {
        fn f(a: bool, b: bool) bool {
            return a and b;
        }
    }.f);
    pub const @"or" = truthTable(struct {
        fn f(a: bool, b: bool) bool {
            return a or b;
        }
    }.f);
    pub const iff = truthTable(struct {
        fn f(a: bool, b: bool) bool {
            return a == b;
        }
    }.f);
    pub const xor = truthTable(struct {
        fn f(a: bool, b: bool) bool {
            return a != b;
        }
    }.f);
    pub const nand = truthTable(struct {
        fn f(a: bool, b: bool) bool {
            return !(a and b);
        }
    }.f);
    pub const nor = truthTable(struct {
        fn f(a: bool, b: bool) bool {
            return !(a or b);
        }
    }.f);
    pub const implies = truthTable(struct {
        fn f(a: bool, b: bool) bool {
            return !a or b;
        }
    }.f);
};

fn truthTable(comptime op: fn (bool, bool) bool) TruthTable {
    var table: TruthTable = undefined;
    for (0..4) |l| for (0..4) |r| {
        table[l][r] = @intFromBool(op(holds(tetraOfCode(@intCast(l))), holds(tetraOfCode(@intCast(r)))));
    };
    return table;
}

fn tetraBinary(op: TokenType, a: Tetra, b: Tetra) Tetra {
    const table = switch (op) {
        .AND => truth_tables.@"and",
        .OR => truth_tables.@"or",
        .XOR => truth_tables.xor,
        .IFF => truth_tables.iff,
        .NAND => truth_tables.nand,
        .NOR => truth_tables.nor,
        .IMPLIES => truth_tables.implies,
        else => unreachable,
    };
    return tetraOfCode(table[tetraCode(a)][tetraCode(b)]);
}

test "int arithmetic is checked" {
    try std.testing.expectEqual(Outcome{ .fault = .overflow }, binary(.PLUS, .{ .int = std.math.maxInt(i64) }, .{ .int = 1 }));
    try std.testing.expectEqual(Outcome{ .fault = .overflow }, binary(.DOUBLE_SLASH, .{ .int = std.math.minInt(i64) }, .{ .int = -1 }));
    try std.testing.expectEqual(Outcome{ .fault = .division_by_zero }, binary(.MODULO, .{ .int = 7 }, .{ .int = 0 }));
    try std.testing.expectEqual(Outcome{ .value = .{ .int = 0 } }, binary(.MODULO, .{ .int = std.math.minInt(i64) }, .{ .int = -1 }));
    try std.testing.expectEqual(Outcome{ .value = .{ .int = -4 } }, binary(.DOUBLE_SLASH, .{ .int = -7 }, .{ .int = 2 }));
    try std.testing.expectEqual(Outcome{ .value = .{ .int = -1 } }, binary(.MODULO, .{ .int = 7 }, .{ .int = -2 }));
    try std.testing.expectEqual(Outcome{ .fault = .overflow }, unary(.MINUS, .{ .int = std.math.minInt(i64) }));
    try std.testing.expectEqual(Outcome{ .fault = .overflow }, binary(.POWER, .{ .int = std.math.maxInt(i64) }, .{ .int = 2 }));
    try std.testing.expectEqual(Outcome{ .value = .{ .int = 1024 } }, binary(.POWER, .{ .int = 2 }, .{ .int = 10 }));
}

test "byte arithmetic faults on overflow" {
    try std.testing.expectEqual(Outcome{ .fault = .overflow }, binary(.PLUS, .{ .byte = 200 }, .{ .byte = 100 }));
    try std.testing.expectEqual(Outcome{ .fault = .overflow }, binary(.MINUS, .{ .byte = 0 }, .{ .byte = 1 }));
    try std.testing.expectEqual(Outcome{ .value = .{ .byte = 255 } }, binary(.PLUS, .{ .byte = 200 }, .{ .byte = 55 }));
    try std.testing.expectEqual(Outcome{ .value = .{ .byte = 44 } }, binary(.PLUS_WRAP, .{ .byte = 200 }, .{ .byte = 100 }));
    try std.testing.expectEqual(Outcome{ .value = .{ .byte = 255 } }, unary(.MINUS_WRAP, .{ .byte = 1 }));
    try std.testing.expectEqual(Outcome{ .value = .{ .int = std.math.minInt(i64) } }, binary(.PLUS_WRAP, .{ .int = std.math.maxInt(i64) }, .{ .int = 1 }));
    try std.testing.expectEqual(Outcome{ .fault = .overflow }, binary(.POWER, .{ .byte = 2 }, .{ .byte = 8 }));
    try std.testing.expectEqual(Outcome{ .value = .{ .byte = 128 } }, binary(.POWER, .{ .byte = 2 }, .{ .byte = 7 }));
    try std.testing.expectEqual(Outcome{ .value = .{ .byte = 1 } }, binary(.POWER, .{ .byte = 1 }, .{ .byte = 255 }));
    try std.testing.expectEqual(Outcome{ .fault = .division_by_zero }, binary(.DOUBLE_SLASH, .{ .byte = 1 }, .{ .byte = 0 }));
}

test "a float result is finite or a fault" {
    try std.testing.expectEqual(Outcome{ .fault = .division_by_zero }, binary(.SLASH, .{ .int = 1 }, .{ .int = 0 }));
    try std.testing.expectEqual(Outcome{ .fault = .division_by_zero }, binary(.SLASH, .{ .float = 0 }, .{ .float = -0.0 }));
    try std.testing.expectEqual(Outcome{ .fault = .float_overflow }, binary(.SLASH, .{ .float = 1e308 }, .{ .float = 1e-10 }));
    try std.testing.expectEqual(Outcome{ .fault = .float_overflow }, binary(.ASTERISK, .{ .float = -1e308 }, .{ .int = 10 }));
    try std.testing.expectEqual(Outcome{ .fault = .float_overflow }, binary(.POWER, .{ .float = 10 }, .{ .int = 400 }));
    try std.testing.expectEqual(Outcome{ .fault = .no_real_power }, binary(.POWER, .{ .float = -8 }, .{ .float = 0.5 }));
    try std.testing.expectEqual(Outcome{ .value = .{ .float = 0 } }, binary(.SLASH, .{ .float = 5e-324 }, .{ .int = 2 }));
}

test "an int power is exact and faults past the range" {
    try std.testing.expectEqual(Outcome{ .value = .{ .int = 50031545098999707 } }, binary(.POWER, .{ .int = 3 }, .{ .int = 35 }));
    try std.testing.expectEqual(Outcome{ .value = .{ .int = std.math.minInt(i64) } }, binary(.POWER, .{ .int = -2 }, .{ .int = 63 }));
    try std.testing.expectEqual(Outcome{ .fault = .overflow }, binary(.POWER, .{ .int = 2 }, .{ .int = 63 }));
    try std.testing.expectEqual(Outcome{ .value = .{ .int = 0 } }, binary(.POWER, .{ .int = 2 }, .{ .int = -1 }));
    try std.testing.expectEqual(Outcome{ .value = .{ .int = -1 } }, binary(.POWER, .{ .int = -1 }, .{ .int = -3 }));
    try std.testing.expectEqual(Outcome{ .fault = .overflow }, binary(.POWER, .{ .int = 0 }, .{ .int = -1 }));
}

test "conversions without a value fault" {
    try std.testing.expectEqual(Outcome{ .fault = .int_out_of_range }, convert(.TOINT, .{ .float = 1e300 }));
    try std.testing.expectEqual(Outcome{ .fault = .unparsable }, convert(.TOFLOAT, .{ .string = "nan" }));
    try std.testing.expectEqual(Outcome{ .value = .{ .int = -3 } }, convert(.TOINT, .{ .float = -3.9 }));
    try std.testing.expectEqual(Outcome{ .fault = .byte_out_of_range }, convert(.TOBYTE, .{ .int = 256 }));
    try std.testing.expectEqual(Outcome{ .value = .{ .int = 1 } }, convert(.TOINT, .{ .string = "1" }));
    try std.testing.expectEqual(Outcome{ .fault = .unparsable }, convert(.TOINT, .{ .string = "abc" }));
    try std.testing.expectEqual(Outcome{ .fault = .unparsable }, convert(.TOBYTE, .{ .string = "300" }));
}

test "first-order tetra operators yield true or false" {
    try std.testing.expectEqual(Outcome{ .value = .{ .tetra = .true } }, binary(.AND, .{ .tetra = .both }, .{ .tetra = .true }));
    try std.testing.expectEqual(Outcome{ .value = .{ .tetra = .false } }, binary(.AND, .{ .tetra = .both }, .{ .tetra = .neither }));
    try std.testing.expectEqual(Outcome{ .value = .{ .tetra = .true } }, binary(.IMPLIES, .{ .tetra = .neither }, .{ .tetra = .false }));
    try std.testing.expectEqual(Outcome{ .value = .{ .tetra = .both } }, unary(.NOT, .{ .tetra = .both }));
}

/// Shared by semantic evaluation and folding. Dynamic lengths are unknown.
pub fn fixedArrayLength(info: *const ast.TypeInfo) ?i64 {
    if (info.base != .Array or info.array_storage == .dynamic) return null;
    return @intCast(info.array_size orelse return null);
}
