const std = @import("std");
const ast = @import("../ast/ast.zig");
const TokenLiteral = @import("../types/types.zig").TokenLiteral;
const Reporter = @import("../utils/reporting.zig").Reporter;
const consteval = @import("consteval.zig");
const semantic = @import("semantic/semantic.zig");

/// Folds constant expressions in place. What an operator computes is
/// `consteval`'s. The folder walks the tree, reads analyzed binding identities
/// and rewrites nodes whose operands are literals.
pub const ConstantFolder = struct {
    allocator: std.mem.Allocator,
    reporter: *Reporter,
    /// Whether a constant expression faulted (overflow, division by zero, a
    /// conversion with no value). Each fault is reported where it happened
    /// and its node left unfolded.
    faulted: bool = false,
    analysis: *semantic.SemanticAnalyzer,

    pub fn init(allocator: std.mem.Allocator, reporter: *Reporter, analysis: *semantic.SemanticAnalyzer) ConstantFolder {
        return .{ .allocator = allocator, .reporter = reporter, .analysis = analysis };
    }

    pub fn foldExpr(self: *ConstantFolder, expr: *ast.Expr) std.mem.Allocator.Error!*ast.Expr {
        switch (expr.data) {
            .Literal, .EnumMember, .DefaultArgPlaceholder, .Unreachable, .Break, .This, .TypeExpr, .EnumDecl, .GroupDecl, .Held => {
                return expr;
            },
            .Variable => {
                const target = self.analysis.getStoreTarget(expr.base.id) orelse return expr;
                if (self.analysis.constants.get(target.storage)) |value| {
                    // An explicitly annotated union may hold a scalar. Its
                    // read still needs the box or the narrowing conversion.
                    if (literalIs(value, target.read)) self.rewrite(expr, value);
                }
                return expr;
            },
            .Binary => |*binary| {
                const folded_left = try self.foldExpr(binary.left.?);
                const folded_right = try self.foldExpr(binary.right.?);

                binary.left = folded_left;
                binary.right = folded_right;

                if (folded_left.data == .Literal and folded_right.data == .Literal) {
                    if (self.apply(expr, consteval.binary(binary.operator.type, folded_left.data.Literal, folded_right.data.Literal))) {
                        folded_left.deinit(self.allocator);
                        self.allocator.destroy(folded_left);
                        folded_right.deinit(self.allocator);
                        self.allocator.destroy(folded_right);
                        return expr;
                    }
                }

                if (binary.operator.type == .PLUS and
                    folded_left.data == .Array and
                    folded_right.data == .Array)
                {
                    const left_array = folded_left.data.Array;
                    const right_array = folded_right.data.Array;
                    const combined_size = left_array.len + right_array.len;

                    // The combined literal takes ownership of every element;
                    // the two emptied literals give up only their slices and
                    // their nodes (`Expr.deinit` would free the elements).
                    const combined_elements = try self.allocator.alloc(*ast.Expr, combined_size);
                    @memcpy(combined_elements[0..left_array.len], left_array);
                    @memcpy(combined_elements[left_array.len..], right_array);

                    self.allocator.free(left_array);
                    self.allocator.destroy(folded_left);
                    self.allocator.free(right_array);
                    self.allocator.destroy(folded_right);

                    expr.data = .{ .Array = combined_elements };
                }

                return expr;
            },
            .Unary => |*unary| {
                const folded_operand = try self.foldExpr(unary.right.?);
                unary.right = folded_operand;

                if (folded_operand.data == .Literal) {
                    if (self.apply(expr, consteval.unary(unary.operator.type, folded_operand.data.Literal))) {
                        folded_operand.deinit(self.allocator);
                        self.allocator.destroy(folded_operand);
                        return expr;
                    }
                }
                return expr;
            },
            .Grouping => |grouping| {
                if (grouping) |inner_expr| {
                    const inner = try self.foldExpr(inner_expr);
                    expr.data.Grouping = inner;
                    // Retain the grouping's node, source range and analyzed
                    // type. Transfer the literal without freeing its payload.
                    if (inner.data == .Literal) {
                        const ty = self.analysis.type_cache.get(expr.base.id) orelse return expr;
                        if (literalIs(inner.data.Literal, ty)) {
                            self.rewrite(expr, inner.data.Literal);
                            self.allocator.destroy(inner);
                        }
                    }
                }
                return expr;
            },
            .If => |*if_expr| {
                if (if_expr.condition) |condition| {
                    const folded_condition = try self.foldExpr(condition);
                    if_expr.condition = folded_condition;

                    if (folded_condition.data == .Literal and folded_condition.data.Literal == .tetra) {
                        const take_then = consteval.holds(folded_condition.data.Literal.tetra);
                        try self.analysis.selected_then.put(self.analysis.allocator, expr.base.id, take_then);
                        const arm = if (take_then) if_expr.then_branch else if_expr.else_branch;
                        if (arm) |chosen| _ = try self.foldExpr(chosen);
                        return expr;
                    }
                }

                if (if_expr.then_branch) |then_branch| {
                    if_expr.then_branch = try self.foldExpr(then_branch);
                }
                if (if_expr.else_branch) |else_branch| {
                    if_expr.else_branch = try self.foldExpr(else_branch);
                }
                return expr;
            },
            .Block => |*block| {
                for (block.statements) |*stmt| {
                    _ = try self.foldStmt(stmt);
                }
                if (block.value) |value| {
                    block.value = try self.foldExpr(value);
                }
                return expr;
            },
            .Array => |elements| {
                for (elements) |element| {
                    _ = try self.foldExpr(element);
                }
                return expr;
            },
            .Index => |*index| {
                index.array = try self.foldExpr(index.array);
                index.index = try self.foldExpr(index.index);
                return expr;
            },
            .IndexAssign => |*assign| {
                assign.array = try self.foldExpr(assign.array);
                assign.index = try self.foldExpr(assign.index);
                assign.value = try self.foldExpr(assign.value);
                return expr;
            },
            .FunctionCall => |*call| {
                call.callee = try self.foldExpr(call.callee);
                for (call.arguments) |*arg| {
                    if (!arg.is_alias) {
                        arg.expr = try self.foldExpr(arg.expr);
                    }
                }
                return expr;
            },
            .Logical => |*logical| {
                const folded_left = try self.foldExpr(logical.left);
                logical.left = folded_left;

                if (folded_left.data == .Literal) {
                    if (consteval.shortCircuit(logical.operator.type, folded_left.data.Literal)) |value| {
                        logical.left.deinit(self.allocator);
                        self.allocator.destroy(logical.left);
                        logical.right.deinit(self.allocator);
                        self.allocator.destroy(logical.right);
                        self.rewrite(expr, value);
                        return expr;
                    }
                }

                const folded_right = try self.foldExpr(logical.right);
                logical.right = folded_right;

                if (folded_left.data == .Literal and folded_right.data == .Literal) {
                    if (self.apply(expr, consteval.binary(logical.operator.type, folded_left.data.Literal, folded_right.data.Literal))) {
                        folded_left.deinit(self.allocator);
                        self.allocator.destroy(folded_left);
                        folded_right.deinit(self.allocator);
                        self.allocator.destroy(folded_right);
                    }
                }

                return expr;
            },
            .FieldAccess => |*access| {
                access.object = try self.foldExpr(access.object);
                return expr;
            },
            .StructDecl => |*struct_decl| {
                for (struct_decl.methods) |method| {
                    for (method.params) |*param| {
                        if (param.default_value) |default_value| {
                            param.default_value = try self.foldExpr(default_value);
                        }
                    }
                    for (method.body) |*inner_stmt| {
                        _ = try self.foldStmt(inner_stmt);
                    }
                }
                return expr;
            },
            .StructLiteral => |*literal| {
                for (literal.fields) |field| {
                    field.value = try self.foldExpr(field.value);
                }
                return expr;
            },
            .FieldAssignment => |*assignment| {
                assignment.object = try self.foldExpr(assignment.object);
                assignment.value = try self.foldExpr(assignment.value);
                return expr;
            },
            .CompoundAssign => |*compound| {
                // The target is a place: only its index and object fold.
                switch (compound.target.data) {
                    .Index => |*index| {
                        index.array = try self.foldExpr(index.array);
                        index.index = try self.foldExpr(index.index);
                    },
                    .FieldAccess => |*access| access.object = try self.foldExpr(access.object),
                    else => {},
                }
                compound.operation = try self.foldExpr(compound.operation);
                return expr;
            },
            .Exists => |*exists| {
                exists.array = try self.foldExpr(exists.array);
                exists.condition = try self.foldExpr(exists.condition);
                return expr;
            },
            .ForAll => |*forall| {
                forall.array = try self.foldExpr(forall.array);
                forall.condition = try self.foldExpr(forall.condition);
                return expr;
            },
            .Match => |*match_expr| {
                match_expr.value = try self.foldExpr(match_expr.value);
                for (match_expr.cases) |*case| {
                    case.body = try self.foldExpr(case.body);
                }
                return expr;
            },
            .InternalCall => |*call| {
                // Only a name can be skipped. A call returning a fixed array
                // can have effects even when its length is known.
                if (call.method.type == .LENGTH and call.receiver.data == .Variable) {
                    if (self.analysis.getStoreTarget(call.receiver.base.id)) |target| {
                        if (consteval.fixedArrayLength(target.read)) |length| {
                            self.rewrite(expr, .{ .int = length });
                            return expr;
                        }
                    }
                }
                call.receiver = try self.foldExpr(call.receiver);
                for (call.arguments) |argument| {
                    _ = try self.foldExpr(argument);
                }
                const receiver = call.receiver;
                if (consteval.isPick(call.method.type)) {
                    const other = call.arguments[0];
                    if (receiver.data != .Literal or other.data != .Literal) return expr;
                    const arguments = call.arguments;
                    if (self.apply(expr, consteval.pick(call.method.type, receiver.data.Literal, other.data.Literal))) {
                        for ([_]*ast.Expr{ receiver, other }) |operand| {
                            operand.deinit(self.allocator);
                            self.allocator.destroy(operand);
                        }
                        self.allocator.free(arguments);
                    }
                    return expr;
                }
                if (receiver.data == .Literal and self.apply(expr, consteval.convert(call.method.type, receiver.data.Literal))) {
                    receiver.deinit(self.allocator);
                    self.allocator.destroy(receiver);
                }
                return expr;
            },
            .Assignment => |*assignment| {
                if (assignment.value) |value| {
                    assignment.value = try self.foldExpr(value);
                }
                return expr;
            },
            .Peek => |*peek| {
                peek.expr = try self.foldExpr(peek.expr);
                return expr;
            },
            .InterpolatedString => |template| {
                for (template.parts) |*part| {
                    switch (part.*) {
                        .Expression => |inner_expr| {
                            part.* = .{ .Expression = try self.foldExpr(inner_expr) };
                        },
                        else => {},
                    }
                }
                return expr;
            },
            .Assert => |*assert_expr| {
                assert_expr.condition = try self.foldExpr(assert_expr.condition);
                if (assert_expr.message) |message| {
                    assert_expr.message = try self.foldExpr(message);
                }
                return expr;
            },
            .Cast => |*cast_expr| {
                cast_expr.value = try self.foldExpr(cast_expr.value);
                if (cast_expr.else_branch) |else_branch| {
                    cast_expr.else_branch = try self.foldExpr(else_branch);
                }
                return expr;
            },
            .ReturnExpr => |*ret| {
                if (ret.value) |value| {
                    ret.value = try self.foldExpr(value);
                }
                return expr;
            },
            .Loop => |*loop| {
                // What the loop iterates belongs to the scope around it.
                if (loop.over) |over| loop.over = try self.foldExpr(over);

                if (loop.var_decl) |var_decl| _ = try self.foldStmt(var_decl);
                if (loop.condition) |condition| {
                    loop.condition = try self.foldExpr(condition);
                }
                if (loop.step) |step| {
                    loop.step = try self.foldExpr(step);
                }
                loop.body = try self.foldExpr(loop.body);
                return expr;
            },
            .Range => |*range| {
                range.start = try self.foldExpr(range.start);
                range.end = try self.foldExpr(range.end);
                return expr;
            },
        }
    }

    pub fn foldStmt(self: *ConstantFolder, stmt: *ast.Stmt) std.mem.Allocator.Error!ast.Stmt {
        switch (stmt.data) {
            .Expression => |maybe_expr| {
                if (maybe_expr) |expr| {
                    stmt.data.Expression = try self.foldExpr(expr);
                }
            },
            .ZigDecl => {},
            .VarDecl => |*var_decl| {
                const folded = if (var_decl.initializer) |initializer| try self.foldExpr(initializer) else null;
                if (folded) |f| {
                    var_decl.initializer = f;
                }
            },
            .Return => |*ret| {
                if (ret.value) |value| {
                    ret.value = try self.foldExpr(value);
                }
            },
            .FunctionDecl => |*func| {
                for (func.params) |*param| {
                    if (param.default_value) |default_value| {
                        param.default_value = try self.foldExpr(default_value);
                    }
                }
                for (func.body) |*inner_stmt| {
                    _ = try self.foldStmt(inner_stmt);
                }
            },
            .EnumDecl => {},
            .GroupDecl => {},
            .Import => {},
            .Continue => {},
            .Break => {},
            .Defer => |defer_expr| {
                stmt.data.Defer = try self.foldExpr(defer_expr);
            },
            .Lift => |*lift| {
                lift.value = try self.foldExpr(lift.value);
            },
        }
        return stmt.*;
    }

    /// Rewrite `expr` to the literal `outcome` computed, and say whether it
    /// did. A fault is a compile error at `expr`, which is left as it is.
    /// Replace `expr` by the literal `value`. The type cache is keyed by
    /// node identity, so the literal must be what analysis typed the node
    /// it replaces.
    fn rewrite(self: *ConstantFolder, expr: *ast.Expr, value: TokenLiteral) void {
        if (std.debug.runtime_safety) {
            if (self.analysis.type_cache.get(expr.base.id)) |analyzed| {
                std.debug.assert(literalIs(value, analyzed));
            }
        }
        expr.data = .{ .Literal = value };
    }

    fn literalIs(value: TokenLiteral, t: *const ast.TypeInfo) bool {
        return switch (value) {
            .int => t.base == .Int,
            .byte => t.base == .Byte,
            .float => t.base == .Float,
            .string => t.base == .String,
            .tetra => t.base == .Tetra,
            .nothing => t.base == .Nothing,
            .array, .template => false,
        };
    }

    fn apply(self: *ConstantFolder, expr: *ast.Expr, outcome: consteval.Outcome) bool {
        switch (outcome) {
            .value => |value| {
                self.rewrite(expr, value);
                return true;
            },
            .not_constant => return false,
            .fault => |fault| {
                consteval.report(self.reporter, expr.base.location(), fault);
                self.faulted = true;
                return false;
            },
        }
    }
};

test "constant folder: recording constants and branch choices propagates allocation failures" {
    const Probe = struct {
        fn run(allocator: std.mem.Allocator) !void {
            var values: semantic.ConstantValues = .empty;
            defer values.deinit(allocator);
            var choices: semantic.BranchChoices = .empty;
            defer choices.deinit(allocator);
            try values.put(allocator, 0, .{ .int = 42 });
            try choices.put(allocator, 1, false);
            try std.testing.expectEqual(@as(i64, 42), values.get(0).?.int);
            try std.testing.expect(!choices.get(1).?);
        }
    };
    try std.testing.checkAllAllocationFailures(std.testing.allocator, Probe.run, .{});
}
