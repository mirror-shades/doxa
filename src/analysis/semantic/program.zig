//! The per-record driver: program analysis, module scopes, stage callbacks, and unused-name reporting.

const std = @import("std");
const ast = @import("../../ast/ast.zig");
const memory = @import("../../utils/memory.zig");
const Scope = memory.Scope;
const Variable = memory.Variable;
const errors = @import("../../utils/errors.zig");
const ErrorList = errors.ErrorList;
const ErrorCode = errors.ErrorCode;
const completeness = @import("types/completeness.zig");
const enum_context = @import("types/enum_context.zig");
const registration = @import("types/registration.zig");
const names = @import("names.zig");
const graph_mod = @import("../../module/graph.zig");
const ModuleRecord = graph_mod.ModuleRecord;
const ModuleId = graph_mod.ModuleId;
const effects = @import("effects.zig");
const changes = @import("changes.zig");
const startup = @import("startup.zig");
const borrows = @import("borrows.zig");
const types = @import("../../types/types.zig");
const SemanticAnalyzer = @import("semantic.zig").SemanticAnalyzer;
const Enclosing = SemanticAnalyzer.Enclosing;
const Returning = SemanticAnalyzer.Returning;
const zig_interop = @import("zig_interop.zig");
const declarations = @import("declarations.zig");

const Context = struct {
    module: ModuleId,
    scope: ?*Scope,
    enclosing: ?Enclosing,
    returning: ?Returning,
    initializing_var: ?[]const u8,
    block_value_expected: bool,
    in_loop_scope: bool,
    analyzing: bool,
};
/// Analyze the program: the entry record, then every record a reference
/// materialized (its declarations were collected), until none is left. A
/// record that is only interned — named by a `module` alias nothing reads
/// through — is not part of the program.
pub fn analyzeProgram(self: *SemanticAnalyzer) ErrorList!void {
    const entry_scope = try ensureModuleScope(self, self.entry_module);
    self.memory.scope_manager.root_scope = entry_scope;

    try ensureAnalyzed(self, self.entry_module);
    var progressed = true;
    while (progressed) {
        progressed = false;
        var i: usize = 0;
        while (i < self.graph.records.items.len) : (i += 1) {
            const record = self.graph.records.items[i];
            if (!record.status.atLeast(.DeclarationsCollected)) continue;
            if (record.status.atLeast(.Analyzed)) continue;
            try ensureAnalyzed(self, record.id);
            progressed = true;
        }
    }
    try settleMemberLoans(self);
    try self.effects.settle(self.allocator, &self.checked_signatures);
    self.elements.settle(&self.effects, &self.checked_signatures);
    try settleGuardedReceivers(self);
    try self.changes.settle();
    try self.changes.settleTaken(&self.effects.overlapping);
    try changes.report(self);
    if (self.fatal_error) return error.SemanticError;
    try startup.settle(self);
    if (self.fatal_error) return error.SemanticError;

    try reportUnused(self, entry_scope);
    reportUnusedImports(self);
}

/// The effects are settled: a method that writes its receiver, itself or
/// through another call, cannot be called on what a `const` holds, or on what
/// an enclosing `each` borrows.
fn settleGuardedReceivers(self: *SemanticAnalyzer) ErrorList!void {
    for (self.guarded_receivers.items) |call| {
        if (!self.effects.written.contains(.{ .signature = call.signature, .index = null })) continue;
        switch (call.guard) {
            .constant => |name| self.reporter.reportCompileError(
                call.location,
                ErrorCode.INVALID_ASSIGNMENT_TARGET,
                "Cannot call '{s}' on immutable '{s}': the method changes its receiver; copy it into a `var` first",
                .{ call.method, name },
            ),
            .borrow => |borrow| try borrows.reportReceiver(self, call.method, borrow.receiver, borrow.source, call.location),
        }
        self.fatal_error = true;
    }
}

/// Every body is analyzed, so whether a union `^` parameter preserves its
/// member is known: a parameter lent on to one that stores another member
/// stores it too. A member-typed variable lent to a parameter that does
/// not preserve its member is an error.
pub fn settleMemberLoans(self: *SemanticAnalyzer) ErrorList!void {
    var changed = true;
    while (changed) {
        changed = false;
        for (self.member_relays.items) |relay| {
            if (self.member_mutators.contains(relay.from)) continue;
            if (self.checked_signatures.contains(relay.to.signature) and !self.member_mutators.contains(relay.to)) continue;
            try self.member_mutators.put(relay.from, {});
            changed = true;
        }
    }
    for (self.member_loans.items) |loan| {
        if (!self.checked_signatures.contains(loan.param.signature)) {
            self.reporter.reportCompileError(
                loan.location,
                ErrorCode.INVALID_ALIAS_ARGUMENT,
                "An alias argument lends its storage, so its type must be exactly the parameter's: this call's body is not known, so it may store a different member of its union",
                .{},
            );
        } else if (self.member_mutators.contains(loan.param)) {
            self.reporter.reportCompileError(
                loan.location,
                ErrorCode.INVALID_ALIAS_ARGUMENT,
                "An alias argument lends its storage, so its type must be exactly the parameter's: this parameter may store a different member of its union",
                .{},
            );
        } else continue;
        self.fatal_error = true;
    }
}

/// The signature analysis registered for the function or method `name`:
/// a method's from its struct's table, a function's from its binding.
pub fn registeredSignature(self: *SemanticAnalyzer, name: []const u8, enclosing: ?Enclosing) ?*const ast.FunctionType {
    if (enclosing) |e| {
        const methods = self.struct_methods.getPtr(e.ref) orelse return null;
        return (methods.get(name) orelse return null).signature;
    }
    const binding = self.moduleScope(self.current_module).lookupLocalVariable(name) orelse return null;
    const storage = self.memory.scope_manager.value_storage.get(binding.storage_id) orelse return null;
    return storage.type_info.function_type;
}

/// Fix the program's link identities: every record's mangling tag and
/// every type's canonical key. Lowering calls this once, before it reads
/// either; no record may join the graph afterwards. Analysis alone (the
/// language server) never fixes them, so it may keep loading records.
pub fn finalizeLinkIdentities(self: *SemanticAnalyzer) !void {
    try self.graph.finalizeMangling();
    try self.struct_table.assignKeys(self.graph);
    try self.enum_table.assignKeys(self.graph);
    try self.group_table.assignKeys(self.graph);
    try registration.lowerStructFieldTypes(self);
}

/// Register `id`'s declarations in its module scope (collecting its
/// declarations first). A record whose registration is active yields the
/// placeholders registered so far.
pub fn ensureTypes(self: *SemanticAnalyzer, id: ModuleId) ErrorList!void {
    const record = try self.loader.ensureDeclarations(self.graph.record(id));
    switch (self.graph.runStage(record, .Types, self.reporter, self, typesStage)) {
        .ready, .in_progress => {},
        .failed => {
            self.fatal_error = true;
            return error.SemanticError;
        },
    }
}

/// Check `id`'s bodies. Only the program driver calls this: body analysis
/// never reaches another record's bodies.
pub fn ensureAnalyzed(self: *SemanticAnalyzer, id: ModuleId) ErrorList!void {
    std.debug.assert(!self.analyzing);
    try self.ensureTypes(id);
    switch (self.graph.runStage(self.graph.record(id), .Analysis, self.reporter, self, analysisStage)) {
        .ready => {},
        .in_progress => unreachable,
        .failed => {
            self.fatal_error = true;
            return error.SemanticError;
        },
    }
}

pub fn typesStage(ctx: *anyopaque, record: *ModuleRecord) anyerror!void {
    const self: *SemanticAnalyzer = @ptrCast(@alignCast(ctx));
    const saved = try enterModule(self, record.id);
    defer leaveModule(self, saved);
    return switch (record.kind) {
        .doxa => declarations.collectDeclarations(self, record.statements(), self.moduleScope(record.id)),
        .inline_zig, .zig_file => zig_interop.registerZigFunctions(self, record),
    };
}

pub fn analysisStage(ctx: *anyopaque, record: *ModuleRecord) anyerror!void {
    const self: *SemanticAnalyzer = @ptrCast(@alignCast(ctx));
    if (record.kind != .doxa) return;
    const saved = try enterModule(self, record.id);
    defer leaveModule(self, saved);
    self.analyzing = true;
    defer self.analyzing = false;
    const start = self.reporter.diagnostics.items.len;
    const result = self.validateStatements(record.statements());
    reportUntypedVariants(self);
    reportIncompleteTypes(self, start);
    return result;
}

/// Every recorded type is complete: codegen lowers what analysis recorded
/// and never completes a type itself. An expression whose type stayed
/// incomplete (`[] + []`, nothing ever saying what it holds) is an error
/// where it is written, unless the record already failed: an incomplete
/// type under a reported error is that error's cascade.
pub fn reportIncompleteTypes(self: *SemanticAnalyzer, start: usize) void {
    defer self.incomplete.clearRetainingCapacity();
    if (self.reporter.firstErrorSince(start) != null) return;
    for (self.incomplete.items) |expr| {
        const location = expr.base.location();
        const issue = completeness.incompleteness(self.type_cache.get(expr.base.id).?);
        switch (issue) {
            .complete => continue,
            .fixed_row, .fixed_member, .fixed_length => self.reporter.reportCompileError(location, ErrorCode.INVALID_ARRAY_TYPE, "{s}", .{issue.storageError().?}),
            .array_element => self.reporter.reportCompileError(
                location,
                ErrorCode.CANNOT_INFER_ARRAY_ELEMENT_TYPE,
                "cannot infer element type of empty array literal; add an element type annotation (e.g. `int[]`)",
                .{},
            ),
            .named => self.reporter.reportCompileError(location, ErrorCode.UNKNOWN_TYPE, "the type of this expression names no declared type", .{}),
            .union_members => self.reporter.reportCompileError(location, ErrorCode.UNKNOWN_TYPE, "the type of this expression is a union with no members", .{}),
        }
        self.fatal_error = true;
        return;
    }
}

/// A `.Variant` shorthand is typed only by an explicit context: a
/// parameter, an annotated variable, an assignment, a return, or the other
/// side of a comparison. Nothing is searched; one its context left untyped
/// is an error where it is written.
pub fn reportUntypedVariants(self: *SemanticAnalyzer) void {
    defer self.bare_variants.clearRetainingCapacity();
    for (self.bare_variants.items) |expr| {
        if (!enum_context.isUntypedVariant(self.type_cache.get(expr.base.id).?)) continue;
        const variant = expr.data.EnumMember;
        self.reporter.reportCompileError(
            ast.SourceSpan.fromToken(variant).location,
            ErrorCode.UNKNOWN_TYPE,
            "'.{s}' needs its enum from context; annotate the target or write it through its enum (`Enum.{s}`)",
            .{ variant.lexeme, variant.lexeme },
        );
        self.fatal_error = true;
    }
}

pub fn enterModule(self: *SemanticAnalyzer, id: ModuleId) ErrorList!Context {
    const saved = Context{
        .module = self.current_module,
        .scope = self.current_scope,
        .enclosing = self.enclosing,
        .returning = self.returning,
        .initializing_var = self.current_initializing_var,
        .block_value_expected = self.block_value_expected,
        .in_loop_scope = self.in_loop_scope,
        .analyzing = self.analyzing,
    };
    self.current_module = id;
    self.current_scope = try ensureModuleScope(self, id);
    self.enclosing = null;
    self.returning = null;
    self.current_initializing_var = null;
    self.block_value_expected = false;
    self.in_loop_scope = false;
    self.analyzing = false;
    return saved;
}

pub fn leaveModule(self: *SemanticAnalyzer, saved: Context) void {
    self.current_module = saved.module;
    self.current_scope = saved.scope;
    self.enclosing = saved.enclosing;
    self.returning = saved.returning;
    self.current_initializing_var = saved.initializing_var;
    self.block_value_expected = saved.block_value_expected;
    self.in_loop_scope = saved.in_loop_scope;
    self.analyzing = saved.analyzing;
}

pub fn ensureModuleScope(self: *SemanticAnalyzer, id: ModuleId) ErrorList!*Scope {
    if (self.module_scopes.get(id)) |scope| return scope;
    const scope = try self.memory.scope_manager.createScope(null, self.memory);
    try self.module_scopes.put(id, scope);
    return scope;
}

/// The unused declarations of every scope still alive once the program is
/// analyzed: the module and function scopes. A block reports its own as it
/// closes (`closeBlockScope`), since it is gone by then.
pub fn reportUnused(self: *SemanticAnalyzer, scope: *Scope) ErrorList!void {
    if (scope.is_deinited) return;
    reportUnusedIn(self, scope);
    for (scope.children.items) |child| {
        try reportUnused(self, child);
    }
}

/// Close a block's scope, reporting the declarations nothing used. Every use
/// in the block, its nested scopes included, is recorded by now.
pub fn closeBlockScope(self: *SemanticAnalyzer, scope: *Scope) void {
    reportUnusedIn(self, scope);
    scope.deinit();
}

fn reportUnusedIn(self: *SemanticAnalyzer, scope: *Scope) void {
    if (scope.is_deinited) return;
    // The map has no order, so each pass takes the next one in the source.
    var last: ?*const Variable = null;
    while (nextUnused(self, scope, last)) |variable| : (last = variable) {
        const storage = self.memory.scope_manager.value_storage.get(variable.storage_id).?;
        const location = variable.decl_location;
        if (storage.type_info.base == .Function) {
            self.reporter.reportWarning(location, ErrorCode.UNUSED_FUNCTION, "unused function '{s}'", .{variable.name});
        } else if (variable.is_param) {
            self.reporter.reportWarning(location, ErrorCode.UNUSED_PARAMETER, "unused parameter '{s}'", .{variable.name});
        } else if (variable.is_type) {
            self.reporter.reportWarning(location, ErrorCode.UNUSED_VARIABLE, "unused type '{s}'", .{variable.name});
        } else {
            self.reporter.reportWarning(location, ErrorCode.UNUSED_VARIABLE, "unused variable '{s}'", .{variable.name});
        }
    }
}

/// The unused declaration of `scope` that follows `last` in the source, or the
/// first when `last` is null.
fn nextUnused(self: *SemanticAnalyzer, scope: *Scope, last: ?*const Variable) ?*const Variable {
    var next: ?*const Variable = null;
    var it = scope.variables.valueIterator();
    while (it.next()) |variable_ptr| {
        const variable = variable_ptr.*;
        if (variable.used or variable.is_alias) continue;
        // A narrowing view declares nothing: it is the variable it narrows.
        if (variable.is_view) continue;
        if (self.entry_point_name) |entry| if (std.mem.eql(u8, variable.name, entry)) {
            const storage = self.memory.scope_manager.value_storage.get(variable.storage_id).?;
            if (storage.type_info.base == .Function) continue;
        };
        if (last) |previous| if (!declaredBefore(previous, variable)) continue;
        if (next) |best| if (!declaredBefore(variable, best)) continue;
        next = variable;
    }
    return next;
}

fn declaredBefore(a: *const Variable, b: *const Variable) bool {
    const a_start = declarationStart(a);
    const b_start = declarationStart(b);
    if (a_start[0] != b_start[0]) return a_start[0] < b_start[0];
    if (a_start[1] != b_start[1]) return a_start[1] < b_start[1];
    return a.id < b.id;
}

fn declarationStart(variable: *const Variable) [2]usize {
    const location = variable.decl_location orelse return .{ 0, 0 };
    return .{ location.range.start_line, location.range.start_col };
}

/// An `import` in the entry file whose name is never referenced. Unused
/// reporting is a statement about the unit being compiled, so a library's
/// imports are not reported.
pub fn reportUnusedImports(self: *SemanticAnalyzer) void {
    for (self.graph.record(self.entry_module).statements()) |stmt| {
        if (stmt.data != .Import) continue;
        const import_info = stmt.data.Import;
        if (import_info.import_type != .Specific) continue;
        for (import_info.names) |name| {
            if (self.used_bindings.contains(.{ .module = self.entry_module, .name = name.lexeme })) continue;
            self.reporter.reportWarning(ast.SourceSpan.fromToken(name).location, ErrorCode.UNUSED_IMPORT, "unused import '{s}'", .{name.lexeme});
        }
    }
}
