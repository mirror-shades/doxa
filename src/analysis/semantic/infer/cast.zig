//! The `as` narrowing rule and the view bindings it creates.

const std = @import("std");
const ast = @import("../../../ast/ast.zig");
const SemanticAnalyzer = @import("../semantic.zig").SemanticAnalyzer;
const errors = @import("../../../utils/errors.zig");
const ErrorCode = errors.ErrorCode;
const equality = @import("../types/equality.zig");
const exhaustiveness = @import("../exhaustiveness.zig");
const formatting = @import("../types/formatting.zig");
const unions = @import("../types/unions.zig");
const eval = @import("../eval_utils.zig");
const names = @import("../names.zig");
const elements = @import("../elements.zig");
const Scope = @import("../../../utils/memory.zig").Scope;
const infer_type = @import("../infer_type.zig");
const SemanticError = infer_type.SemanticError;

const GroupCast = enum { not_a_group, valid, not_a_member };

pub fn castExpr(self: *SemanticAnalyzer, expr: *ast.Expr, type_info: *ast.TypeInfo, discarded: bool) SemanticError!void {
    const cast = expr.data.Cast;
    if (cast.else_branch == null) {
        self.reporter.reportCompileError(
            expr.base.location(),
            ErrorCode.EXPECTED_CLOSING_BRACE,
            "'as' requires an 'else' block",
            .{},
        );
        self.fatal_error = true;
        type_info.base = .Nothing;
        return;
    }
    const target_type_info = try self.typeExprToTypeInfo(cast.target_type);
    type_info.* = target_type_info.*;
    expr.data.Cast.target = target_type_info;

    const value_type = try infer_type.inferTypeFromExpr(self, cast.value);
    if (value_type.base == .Error) return;
    const group_cast = classifyGroupCast(self, value_type, target_type_info);
    if (value_type.base != .Union and group_cast != .valid) {
        if (group_cast == .not_a_member) {
            self.reporter.reportCompileError(
                expr.base.location(),
                ErrorCode.INVALID_OPERAND_TYPE,
                "'{s}' is not a member of group '{s}', so a value of the group never holds one",
                try formatting.typeLabels(self, target_type_info, value_type),
            );
        } else {
            self.reporter.reportCompileError(
                expr.base.location(),
                ErrorCode.INVALID_OPERAND_TYPE,
                "Type casting 'as' can only be used with union types, got {s}",
                .{try formatting.typeSpelling(self, value_type)},
            );
        }
        self.fatal_error = true;
        type_info.base = .Nothing;
        return;
    }
    if (value_type.base == .Union and !unionMayHold(self, value_type, target_type_info)) {
        self.reporter.reportCompileError(
            expr.base.location(),
            ErrorCode.INVALID_OPERAND_TYPE,
            "'{s}' is not a member of '{s}', so the union never holds one",
            try formatting.typeLabels(self, target_type_info, value_type),
        );
        self.fatal_error = true;
        type_info.base = .Nothing;
        return;
    }

    // When this cast is the initializer of a declaration, the declared
    // name (carried on the cast node) is narrowed to the target type in
    // the then branch and to the remainder in the else branch.
    const cast_decl_name = cast.decl_name;

    // TODO: warn on discarded non-Nothing values in if/as blocks without lift
    // TODO: warn on unused variable when both branches diverge via return
    var then_type: ?*ast.TypeInfo = null;
    if (cast.then_branch) |then_expr| {
        const then_scope = try self.memory.scope_manager.createScope(self.current_scope, self.memory);
        defer then_scope.deinit();

        const prev_scope = self.current_scope;
        self.current_scope = then_scope;
        defer self.current_scope = prev_scope;

        try narrowSubject(self, then_scope, cast.value, target_type_info);
        if (cast_decl_name) |name| expr.data.Cast.decl_then = try declareView(self, then_scope, name, target_type_info, cast.value);

        if (then_expr.data == .Block and then_expr.data.Block.value != null) {
            self.reporter.reportWarning(
                expr.base.location(),
                ErrorCode.CONDITION_ALWAYS_TRUE,
                "lift in 'as' then block has no effect; value comes from the narrowed original",
                .{},
            );
        }

        // A branch's value is the `as`'s: discarded when the `as`'s is.
        self.discarded_grant = discarded;
        const inferred_then = try infer_type.inferTypeFromExpr(self, then_expr);
        if (then_expr.data != .Block) {
            then_type = inferred_then;
        }

        if (cast_decl_name) |name| {
            if (declBindingUsed(then_scope, name)) expr.data.Cast.decl_used = true;
            then_scope.propagateUsedToParent(name);
        }
        if (narrowedViewName(cast.value)) |name| then_scope.propagateUsedToParent(name);
    }

    var else_diverges = false;
    var else_type: ?*ast.TypeInfo = null;
    if (cast.else_branch) |else_expr| {
        const else_scope = try self.memory.scope_manager.createScope(self.current_scope, self.memory);
        defer else_scope.deinit();

        const prev_else_scope = self.current_scope;
        self.current_scope = else_scope;
        defer self.current_scope = prev_else_scope;

        const remainder_type = try unions.subtractTypeFromUnion(self, value_type, target_type_info);
        try narrowSubject(self, else_scope, cast.value, remainder_type);
        if (cast_decl_name) |name| expr.data.Cast.decl_else = try declareView(self, else_scope, name, remainder_type, cast.value);

        // A fallback value stands where the `as`'s value does, so it is typed
        // in that context: `as T[] else []` is an empty `T[]`.
        self.discarded_grant = discarded;
        else_type = try infer_type.inferTypeIn(self, else_expr, then_type orelse target_type_info);
        if (expressionDiverges(else_expr)) {
            else_diverges = true;
            const nothing_type = try ast.TypeInfo.createDefault(self.allocator);
            nothing_type.* = .{ .base = .Nothing };
            else_type = nothing_type;
        }

        if (cast_decl_name) |name| {
            if (declBindingUsed(else_scope, name)) expr.data.Cast.decl_used = true;
            else_scope.propagateUsedToParent(name);
        }
        if (narrowedViewName(cast.value)) |name| else_scope.propagateUsedToParent(name);
    }

    // The `as`'s value is an inline `then`'s, or else the narrowed subject, and
    // a fallback that yields a value yields one of that type.
    const result_type = then_type orelse target_type_info;

    if (else_type) |et| {
        const fallback_matches = !self.block_value_expected or (et.base == .Nothing and else_diverges) or equality.typesEqual(self, result_type, et);
        if (!fallback_matches) {
            self.reporter.reportCompileError(
                expr.base.location(),
                ErrorCode.TYPE_MISMATCH,
                "Fallback for 'as' must produce type {s}, got {s}",
                .{ try formatting.typeSpelling(self, result_type), try formatting.typeSpelling(self, et) },
            );
            self.fatal_error = true;
            type_info.base = .Nothing;
            return;
        }
    }

    type_info.* = result_type.*;

    // Where no value is expected the fallback may yield another type, and the
    // `as` is then either. A fallback that diverges yields nothing to join.
    if (then_type) |tt| {
        if (else_type) |et| {
            if (!else_diverges and !equality.typesEqual(self, tt, et)) {
                var types = [_]*ast.TypeInfo{ tt, et };
                const union_type = try unions.createUnionType(self, &types);
                type_info.* = union_type.*;
            }
        }
    }
}

/// Whether a value of the union `union_type` may be a `target`: a member
/// is the target, or a group member holds it. A union target needs one of
/// its own members held.
fn unionMayHold(self: *SemanticAnalyzer, union_type: *ast.TypeInfo, target: *ast.TypeInfo) bool {
    if (target.base == .Union) {
        for ((target.union_type orelse return true).types) |member| {
            if (unionMayHold(self, union_type, member)) return true;
        }
        return false;
    }
    for ((union_type.union_type orelse return true).types) |member| {
        if (equality.typesEqual(self, member, target)) return true;
        if (classifyGroupCast(self, member, target) == .valid) return true;
    }
    return false;
}

pub fn classifyGroupCast(self: *SemanticAnalyzer, value_type: *ast.TypeInfo, target_type: *ast.TypeInfo) GroupCast {
    const group = exhaustiveness.matchSubjectGroup(self, value_type) orelse return .not_a_group;
    if (target_type.base != .Custom) return .not_a_member;
    const target = (target_type.custom_type orelse return .not_a_member).resolved();
    const group_id = self.group_table.idOf(group) orelse return .not_a_member;
    for (self.group_table.members(group_id) orelse &.{}) |member| {
        if (member.ref.eql(target)) return .valid;
    }
    return .not_a_member;
}

/// The name `narrowSubject` binds a view of for `subject`, so the view's use
/// can be propagated to the variable beneath it when the narrowing scope is
/// torn down. A narrowed field path binds no view: its object is read as
/// itself.
pub fn narrowedViewName(subject: *const ast.Expr) ?[]const u8 {
    return if (subject.data == .Variable) subject.data.Variable.lexeme else null;
}

/// Narrow `subject` to `narrowed` within `scope`, the branch or arm that proved
/// it. A variable is seen through a view at the narrower type. A field path
/// `o.f` is recorded on the scope: reads of `f` through `o` see the narrower
/// type, while `o` keeps its own type, and with it the struct's identity.
/// Any other subject is a value with no name to narrow.
pub fn narrowSubject(self: *SemanticAnalyzer, scope: *Scope, subject: *const ast.Expr, narrowed: *ast.TypeInfo) !void {
    switch (subject.data) {
        .Variable => |name| try bindNarrowedName(scope, name.lexeme, narrowed),
        .FieldAccess => |field_access| {
            // TODO: narrow deeper paths (`a.b.c`) and fields read through `this`.
            if (field_access.object.data != .Variable) return;
            const storage = (try names.storageBeneath(self, field_access.object.data.Variable.lexeme)) orelse return;
            try scope.narrowField(storage, field_access.field.lexeme, narrowed);
        },
        else => {},
    }
}

/// The type a read of `object.field` sees where it is read: the type a
/// narrowing in force proved for that path, or null when none applies.
pub fn narrowedFieldType(self: *SemanticAnalyzer, object: *const ast.Expr, field: []const u8) !?*ast.TypeInfo {
    if (object.data != .Variable) return null;
    const scope = self.current_scope orelse return null;
    const storage = (try names.storageBeneath(self, object.data.Variable.lexeme)) orelse return null;
    return scope.narrowedField(storage, field);
}

pub fn bindNarrowedName(scope: *Scope, name: []const u8, narrowed_type: *ast.TypeInfo) !void {
    const view = scope.createValueBinding(
        name,
        narrowed_type,
        false,
    ) catch return;
    view.is_view = true;
}

/// Bind the name a cast declares inside one of its branches. The declaration
/// has no value until the cast resolves, so inside a branch the name is its own
/// binding, holding the subject narrowed to that branch's type.
pub fn bindCastDeclName(scope: *Scope, name: []const u8, narrowed_type: *ast.TypeInfo) !?ast.CastBinding {
    const binding = scope.createValueBinding(
        name,
        narrowed_type,
        false,
    ) catch |err| switch (err) {
        error.DuplicateVariableName => return null,
        else => |e| return e,
    };
    return .{ .storage = binding.storage_id, .type_info = narrowed_type };
}

/// `bindCastDeclName`, recorded as a view of the subject's storage.
fn declareView(self: *SemanticAnalyzer, scope: *Scope, name: []const u8, narrowed_type: *ast.TypeInfo, subject: *const ast.Expr) !?ast.CastBinding {
    const binding = try bindCastDeclName(scope, name, narrowed_type) orelse return null;
    try elements.view(self, binding.storage, subject);
    return binding;
}

/// Whether a branch's binding for the cast's declared name was read.
fn declBindingUsed(scope: *Scope, name: []const u8) bool {
    const binding = scope.lookupLocalVariable(name) orelse return false;
    return binding.used;
}

/// Whether an expression unconditionally transfers control away and therefore
/// never produces a value (an explicit return, `@panic`, `@exit`, or
/// unreachable). Used to accept diverging `as`/`if` fallback branches.
pub fn expressionDiverges(expr: *ast.Expr) bool {
    return switch (expr.data) {
        .ReturnExpr, .Unreachable => true,
        .InternalCall => |ic| ic.method.type == .PANIC or ic.method.type == .EXIT,
        .Block => |block| blockDiverges(block.statements),
        else => false,
    };
}

pub fn blockDiverges(statements: []ast.Stmt) bool {
    if (statements.len == 0) return false;
    return statementDiverges(statements[statements.len - 1]);
}

pub fn statementDiverges(stmt: ast.Stmt) bool {
    return switch (stmt.data) {
        .Return, .Break, .Continue => true,
        .Expression => |maybe_expr| if (maybe_expr) |e| expressionDiverges(e) else false,
        else => false,
    };
}
