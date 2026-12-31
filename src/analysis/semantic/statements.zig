//! Statement validation: declarations, expressions, returns, and control flow at statement level.

const ast = @import("../../ast/ast.zig");
const TypeInfo = ast.TypeInfo;
const TypeRef = ast.TypeRef;
const memory = @import("../../utils/memory.zig");
const Variable = memory.Variable;
const errors = @import("../../utils/errors.zig");
const ErrorList = errors.ErrorList;
const ErrorCode = errors.ErrorCode;
const completeness = @import("types/completeness.zig");
const unification = @import("types/unification.zig");
const names = @import("names.zig");
const elements = @import("elements.zig");
const eval = @import("eval_utils.zig");
const infer_type = @import("infer_type.zig");
const control = @import("infer/control.zig");
const types = @import("../../types/types.zig");
const TokenLiteral = types.TokenLiteral;
const SemanticAnalyzer = @import("semantic.zig").SemanticAnalyzer;
const declarations = @import("declarations.zig");
const type_ops = @import("type_ops.zig");
const returns = @import("returns.zig");

pub fn validateStatements(self: *SemanticAnalyzer, statements: []ast.Stmt) ErrorList!void {
    var prev_was_terminator = false;
    const at_top_level = self.current_scope == self.moduleScope(self.current_module);
    const outer_code = self.startup.current;
    defer self.startup.current = outer_code;
    for (statements, 0..) |stmt, i| {
        if (at_top_level) _ = self.startup.enterStatement(&stmt);
        if (prev_was_terminator) {
            self.reporter.reportWarning(
                stmt.base.location(),
                ErrorCode.UNREACHABLE_CODE,
                "unreachable code",
                .{},
            );
        }

        switch (stmt.data) {
            .VarDecl => {
                // Resolve non-literal fixed-array sizes (e.g. `byte[n]`, `byte[2+2]`)
                // now that earlier consts in this scope are bound, and persist the
                // result to the AST so codegen creates a correctly sized array.
                if (statements[i].data.VarDecl.type_expr) |te| {
                    type_ops.tryResolveArraySizes(self, &statements[i].data.VarDecl.type_info, te);
                }
                // A module namespace is not a value and cannot be bound to a variable.
                if (try declarations.reportNamespaceBinding(self, statements[i].data.VarDecl, stmt.base)) continue;
                const location = stmt.base.location();
                // The annotation is resolved where it lives, so codegen
                // reads the declared type's identity off the AST.
                if (statements[i].data.VarDecl.type_info.base != .Nothing) {
                    try names.resolveTypeInfo(self, &statements[i].data.VarDecl.type_info, self.current_module, location);
                    if (statements[i].data.VarDecl.type_expr) |type_expr| try names.resolveTypeExpr(self, type_expr, self.current_module);
                }
                const decl = statements[i].data.VarDecl;
                const prev_bve = self.block_value_expected;
                self.block_value_expected = decl.initializer != null;
                defer self.block_value_expected = prev_bve;

                const scope = self.current_scope.?;
                const prev_initializing = self.current_initializing_var;
                self.current_initializing_var = decl.name.lexeme;
                defer self.current_initializing_var = prev_initializing;
                const at_file_scope = scope == self.moduleScope(self.current_module);
                // `collectDeclarations` already bound a global, which is only
                // type-checked here. Nothing binds a local before this, so a
                // local whose name its scope holds is a duplicate.
                if (!at_file_scope or scope.lookupLocalVariable(decl.name.lexeme) == null) {
                    const type_info = try ast.TypeInfo.createDefault(self.allocator);
                    errdefer self.allocator.destroy(type_info);

                    if (decl.type_info.base != .Nothing) {
                        // An incomplete array annotation (no element type) is
                        // completed from the initializer when there is one.
                        if (decl.type_info.base == .Array and decl.type_info.array_type == null and decl.initializer != null) {
                            type_info.* = (try infer_type.inferTypeFromExpr(self, decl.initializer.?)).*;
                        } else {
                            type_info.* = decl.type_info;
                        }
                        // Preserve mutability from the variable declaration (var vs const)
                        type_info.is_mutable = decl.type_info.is_mutable;
                    } else if (decl.initializer) |init_expr| {
                        self.function_name_grant = !decl.type_info.is_mutable;
                        const inferred = try infer_type.inferTypeFromExpr(self, init_expr);
                        // An `each` binding views the element itself; a variable
                        // holds the fixed array a field is.
                        type_info.* = if (decl.place) inferred.* else (try type_ops.writtenForm(self, inferred)).*;
                        // Preserve the mutability from the variable declaration, not from the initializer
                        type_info.is_mutable = decl.type_info.is_mutable;
                    } else {
                        self.reporter.reportCompileError(
                            location,
                            ErrorCode.VARIABLE_DECLARATION_MISSING_ANNOTATION,
                            "Variable declaration requires either type annotation (::) or initializer",
                            .{},
                        );
                        self.fatal_error = true;
                        type_info.* = .{ .base = .Error, .is_mutable = decl.type_info.is_mutable };
                    }
                    type_ops.promoteMutableConstLiteralArray(type_info);

                    if (decl.initializer != null) {
                        if (completeness.hasUninferredElement(type_info)) {
                            self.reporter.reportCompileError(
                                location,
                                ErrorCode.CANNOT_INFER_ARRAY_ELEMENT_TYPE,
                                "cannot infer element type of empty array literal; add an element type annotation (e.g. `int[]`)",
                                .{},
                            );
                            self.fatal_error = true;
                            // Still declared, as poison, so its uses report nothing more.
                            type_info.* = .{ .base = .Error, .is_mutable = decl.type_info.is_mutable };
                        }
                    }

                    var comptime_value: ?TokenLiteral = null;
                    if (decl.initializer) |init_expr| {
                        // Typed in its context; see the module-level
                        // declarations above.
                        if (decl.type_info.base != .Nothing) _ = try infer_type.inferTypeIn(self, init_expr, type_info);
                        comptime_value = type_ops.constantInitializer(self, init_expr, !decl.type_info.is_mutable, type_info);
                    }
                    if (decl.initializer == null) try type_ops.requireDefault(self, type_info, decl.name, location);

                    if (scope.lookupLocalVariable(decl.name.lexeme) != null) {
                        self.reportDuplicateVariable(scope, decl.name);
                        continue;
                    }
                    self.checkFreshName(scope, decl.name);
                    const declared = if (decl.type_expr == null)
                        try scope.createValueBindingAt(decl.name.lexeme, type_info, !type_info.is_mutable, decl.name)
                    else
                        try scope.createValueBinding(decl.name.lexeme, type_info, !type_info.is_mutable);
                    declared.recordDeclLocation(decl.name);
                    names.markUsedByInitializer(declared, decl.initializer);
                    if (comptime_value) |value| try self.constants.put(self.allocator, declared.storage_id, value);
                    try names.recordFunctionAlias(self, declared.storage_id, decl.initializer, !type_info.is_mutable);
                }
                // The declaration stores its binding's type, which an
                // incomplete array annotation completes from the initializer.
                const decl_binding = scope.lookupLocalVariable(decl.name.lexeme);
                try names.recordStoreTarget(self, stmt.base.id, decl_binding, decl_binding, at_file_scope);
                if (decl.place) if (decl_binding) |element| try elements.lend(self, element.storage_id, decl.initializer.?);

                // Type checking
                if (decl.initializer) |init_expr| {
                    const init_type = if (decl.type_info.base != .Nothing)
                        try infer_type.inferTypeIn(self, init_expr, &decl.type_info)
                    else
                        try infer_type.inferTypeFromExpr(self, init_expr);
                    // Without an annotation the type is `nothing` too.
                    if (decl.type_info.base != .Nothing or decl.type_expr != null) {
                        var declared = decl.type_info;
                        try unification.unifyTypesExpr(self, &declared, init_type, init_expr, .{ .location = location });
                    }
                }
            },
            .Expression => |expr| {
                if (expr) |expression| {
                    switch (expression.data) {
                        // A type is declared at file scope; its methods are
                        // checked here, once, with the struct bound as the
                        // receiver context. Without this, unresolved names
                        // inside a method body never error and codegen
                        // silently emits a null-based access.
                        .StructDecl => |*struct_decl| {
                            if (self.current_scope != self.moduleScope(self.current_module)) {
                                try declarations.reportNestedDeclaration(self, "Type", struct_decl.name);
                                continue;
                            }
                            const ref = TypeRef{ .module = self.current_module, .name = struct_decl.name.lexeme };
                            for (struct_decl.methods) |method| {
                                try returns.validateFunctionBodyWithStruct(
                                    self,
                                    method,
                                    .{ .location = expression.base.location() },
                                    method.return_type_info,
                                    .{ .ref = ref, .has_this = !method.is_static },
                                );
                            }
                        },
                        .EnumDecl => |decl| if (self.current_scope != self.moduleScope(self.current_module)) {
                            try declarations.reportNestedDeclaration(self, "Type", decl.name);
                        },
                        .GroupDecl => |decl| if (self.current_scope != self.moduleScope(self.current_module)) {
                            try declarations.reportNestedDeclaration(self, "Type", decl.name);
                        },
                        else => {
                            self.discarded_grant = true;
                            _ = try infer_type.inferTypeFromExpr(self, expression);
                            if (expression.data == .Unreachable) prev_was_terminator = true;
                            if (hasNoEffect(expression)) {
                                self.reporter.reportWarning(
                                    expression.base.location(),
                                    ErrorCode.EXPRESSION_HAS_NO_EFFECT,
                                    "this expression has no effect, and its value is unused",
                                    .{},
                                );
                            }
                        },
                    }
                }
            },
            .Return => |return_stmt| {
                if (return_stmt.value) |value| {
                    _ = try self.checkReturnValue(value, stmt.base.location());
                } else {
                    self.checkBareReturn(stmt.base.location());
                }
                prev_was_terminator = true;
            },
            .FunctionDecl => |func| {
                if (self.current_scope != self.moduleScope(self.current_module)) {
                    try declarations.reportNestedDeclaration(self, "Function", func.name);
                    continue;
                }
                const location = ast.SourceSpan{ .location = stmt.base.location() };
                if (self.function_return_types.get(stmt.base.id)) |return_type| {
                    try returns.validateFunctionBodyWithStruct(self, func, location, return_type.*, null);
                } else {
                    try returns.validateFunctionBodyWithStruct(self, func, location, func.return_type_info, null);
                }
            },
            .Break, .Continue, .Lift => {
                prev_was_terminator = true;
            },
            // A deferred expression runs at scope exit like any other
            // statement, so it is type-checked like one. Lowering reads its
            // operand types from this pass (docs/architecture.md).
            .Defer => |deferred| {
                _ = try infer_type.inferTypeFromExpr(self, deferred);
            },
            .EnumDecl => |decl| if (self.current_scope != self.moduleScope(self.current_module)) {
                try declarations.reportNestedDeclaration(self, "Type", decl.name);
            },
            .GroupDecl => |decl| if (self.current_scope != self.moduleScope(self.current_module)) {
                try declarations.reportNestedDeclaration(self, "Type", decl.name);
            },
            .ZigDecl, .Import => {},
        }
    }
}

/// Whether evaluating `e` does nothing but compute its value: no call, store,
/// output or transfer of control. As a statement it is dropped work (W2012).
fn hasNoEffect(e: *const ast.Expr) bool {
    return switch (e.data) {
        .Literal, .Variable, .EnumMember, .This, .Held => true,
        .Grouping => |inner| if (inner) |x| hasNoEffect(x) else true,
        .Unary => |u| if (u.right) |x| hasNoEffect(x) else true,
        .Binary => |b| (if (b.left) |x| hasNoEffect(x) else true) and (if (b.right) |x| hasNoEffect(x) else true),
        .Logical => |l| hasNoEffect(l.left) and hasNoEffect(l.right),
        .Index => |i| hasNoEffect(i.array) and hasNoEffect(i.index),
        .FieldAccess => |f| hasNoEffect(f.object),
        .Range => |r| hasNoEffect(r.start) and hasNoEffect(r.end),
        .Array => |items| for (items) |x| {
            if (!hasNoEffect(x)) break false;
        } else true,
        .StructLiteral => |l| for (l.fields) |field| {
            if (!hasNoEffect(field.value)) break false;
        } else true,
        .InterpolatedString => |template| for (template.parts) |part| switch (part) {
            .String => {},
            .Expression => |x| if (!hasNoEffect(x)) break false,
        } else true,
        else => false,
    };
}
