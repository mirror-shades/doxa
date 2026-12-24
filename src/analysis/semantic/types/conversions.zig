//! Check implicit numeric conversions and rewrite contextually typed literals.

const ast = @import("../../../ast/ast.zig");
const SemanticAnalyzer = @import("../semantic.zig").SemanticAnalyzer;
const ErrorCode = @import("../../../utils/errors.zig").ErrorCode;

/// Make the integer literal `literal`, of type `literal_type`, a byte literal
/// when its context is a byte: the other operand of its arithmetic, or the
/// element type of the array it sits in. Returns false after reporting a
/// literal no byte can hold.
pub fn adoptByteLiteral(self: *SemanticAnalyzer, literal: *ast.Expr, literal_type: *ast.TypeInfo, context: *const ast.TypeInfo) bool {
    if (context.base != .Byte or literal_type.base != .Int) return true;
    const value = literal_type.comptime_int orelse return true;
    if (value < 0 or value > 255) {
        self.reporter.reportCompileError(literal.base.location(), ErrorCode.BYTE_VALUE_OUT_OF_RANGE, "byte value out of range (must be 0-255)", .{});
        self.fatal_error = true;
        return false;
    }
    if (literal.data != .Literal) return true;
    literal.data.Literal = .{ .byte = @intCast(value) };
    literal_type.base = .Byte;
    return true;
}

/// Return true when a numeric rule handled the assignment, including
/// a rejected conversion with a diagnostic.
pub fn checkNumeric(self: *SemanticAnalyzer, expected: *const ast.TypeInfo, actual: *ast.TypeInfo, actual_expr: ?*ast.Expr, span: ast.SourceSpan) bool {
    // Widening int/byte -> float: implicit only for comptime numeric literals
    // in value positions (where actual_expr is provided). Operator-like positions
    // (index assignments, binary ops) allow it unconditionally.
    if (expected.base == .Float and (actual.base == .Int or actual.base == .Byte)) {
        if (actual_expr) |expr| {
            if (actual.comptime_int) |lit_val| {
                // A literal widens only when the float holds it exactly:
                // past 2^53 an int rounds, and a literal that would
                // silently change value is an error, not a conversion.
                const widened: f64 = @floatFromInt(lit_val);
                if (@as(i128, @intFromFloat(widened)) != lit_val) {
                    self.reporter.reportCompileError(
                        span.location,
                        ErrorCode.INEXACT_FLOAT_LITERAL,
                        "int literal {d} has no exact float value (the nearest float is {d}.0); write it as a float literal or convert with @float()",
                        .{ lit_val, widened },
                    );
                    self.fatal_error = true;
                    return true;
                }
                widenLiteral(self, expr, widened);
                actual.base = .Float;
                return true;
            }
            self.reporter.reportCompileError(
                span.location,
                ErrorCode.TYPE_MISMATCH,
                "int is not implicitly assignable to float; use @float() to widen",
                .{},
            );
            self.fatal_error = true;
            return true;
        }
        return true;
    }
    // Narrowing int -> byte is implicit only for a literal the byte holds.
    // Runtime ints must be narrowed explicitly with @byte().
    if (expected.base == .Byte and actual.base == .Int) {
        if (actual.comptime_int) |value| {
            if (value < 0 or value > 255) {
                self.reporter.reportCompileError(span.location, ErrorCode.BYTE_VALUE_OUT_OF_RANGE, "byte value out of range (must be 0-255)", .{});
                self.fatal_error = true;
            }
            return true;
        }
        self.reporter.reportCompileError(
            span.location,
            ErrorCode.TYPE_MISMATCH,
            "int is not implicitly assignable to byte; use @byte() to narrow",
            .{},
        );
        self.fatal_error = true;
        return true;
    }
    if (expected.base == .Int and actual.base == .Byte) return true;
    return false;
}

/// Rewrite the int literal `expr`, negated or parenthesized, as the float
/// `value` its context makes it.
fn widenLiteral(self: *SemanticAnalyzer, expr: *ast.Expr, value: f64) void {
    switch (expr.data) {
        .Literal => expr.data.Literal = .{ .float = value },
        .Unary => |unary| if (unary.operator.type == .MINUS) if (unary.right) |right| widenLiteral(self, right, -value),
        .Grouping => |inner| if (inner) |e| widenLiteral(self, e, value),
        else => return,
    }
    if (self.type_cache.get(expr.base.id)) |cached| cached.base = .Float;
}
