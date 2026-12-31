//! Name resolution: the one model by which semantic analysis turns a spelling
//! into an entity.
//!
//! A bare name resolves through the current scope chain (locals, then the
//! record's own top-level declarations in its module scope) and then through
//! the current record's bindings — imports and namespace aliases. There is no
//! global fallback. A qualified chain steps from a binding through public
//! surfaces only. Whatever a name resolves to outside the local scope is
//! recorded as a `Resolution` on the expression, so codegen never resolves a
//! spelling again.

const std = @import("std");
const ast = @import("../../ast/ast.zig");
const graph_mod = @import("../../module/graph.zig");
const ModuleId = graph_mod.ModuleId;
const SymbolRef = graph_mod.SymbolRef;
const BoundName = graph_mod.BoundName;
const memory = @import("../../utils/memory.zig");
const Variable = memory.Variable;
const Scope = memory.Scope;
const reporting = @import("../../utils/reporting.zig");
const Location = reporting.Location;
const errors = @import("../../utils/errors.zig");
const ErrorList = errors.ErrorList;
const ErrorCode = errors.ErrorCode;
const SemanticAnalyzer = @import("semantic.zig").SemanticAnalyzer;
const eval = @import("eval_utils.zig");
const completeness = @import("types/completeness.zig");
const Resolution = @import("resolution.zig").Resolution;

/// The variable `name` denotes in the current record, or null. A namespace is
/// not a value and yields null; callers that accept one ask `namespaceOf`.
pub fn lookupVariable(self: *SemanticAnalyzer, name: []const u8) ErrorList!?*Variable {
    return (try resolveName(self, name)).variable;
}

pub const NameResult = struct {
    /// What the name denotes here: a narrowing view where one is active.
    variable: ?*Variable = null,
    /// The storage beneath every view: what a store to the name writes.
    binding: ?*Variable = null,
    /// Set when the name denotes a module-level entity: a top-level
    /// declaration of the current record or anything reached through its
    /// bindings.
    symbol: ?SymbolRef = null,
    /// The binding is module-level storage: a global of this record or of
    /// one it imports.
    global: bool = false,
};

/// Resolve a bare name to its variable and, for a module-level entity, its
/// defining symbol. A narrowing view is the variable it narrows: the view
/// supplies the type, the binding beneath every view the identity.
pub fn resolveName(self: *SemanticAnalyzer, name: []const u8) ErrorList!NameResult {
    if (self.current_scope) |scope| {
        if (scope.lookupVariable(name)) |variable| {
            scope.markUsed(name);
            const binding = underlyingBinding(scope, name) orelse {
                // A view of a name no scope binds: an imported global.
                const imported = try resolveBinding(self, name);
                return .{ .variable = variable, .binding = imported.binding, .symbol = imported.symbol, .global = imported.global };
            };
            const module_scope = self.moduleScope(self.current_module);
            if (module_scope.lookupLocalVariable(name) != binding) return .{ .variable = variable, .binding = binding };
            const bound = self.graph.record(self.current_module).bindings.get(name);
            return .{
                .variable = variable,
                .binding = binding,
                .symbol = if (bound) |b| switch (b.binding) {
                    .symbol => |symbol| symbol,
                    .namespace => null,
                } else null,
                .global = true,
            };
        }
    }
    return resolveBinding(self, name);
}

/// The storage beneath every view of `name` where it is read now: the
/// identity a narrowed field path is keyed by.
pub fn storageBeneath(self: *SemanticAnalyzer, name: []const u8) ErrorList!?u32 {
    const binding = (try resolveName(self, name)).binding orelse return null;
    return binding.storage_id;
}

/// The nearest binding of `name` in the scope chain that is not a view.
fn underlyingBinding(scope: *Scope, name: []const u8) ?*Variable {
    var current: ?*Scope = scope;
    while (current) |s| : (current = s.parent) {
        if (s.lookupLocalVariable(name)) |variable| if (!variable.is_view) return variable;
    }
    return null;
}

/// A bare name the current record binds outside every scope: an import.
fn resolveBinding(self: *SemanticAnalyzer, name: []const u8) ErrorList!NameResult {
    const bound = self.graph.record(self.current_module).bindings.get(name) orelse return .{};
    const symbol = switch (bound.binding) {
        .symbol => |symbol| symbol,
        .namespace => return .{},
    };
    // An own declaration not yet in the module scope is a forward reference
    // to a later global, which a declaration cannot see.
    if (symbol.module == self.current_module) return .{};
    markUsed(self, self.current_module, name);
    const variable = try declaredVariable(self, symbol);
    return .{ .variable = variable, .binding = variable, .symbol = symbol, .global = true };
}

/// Resolve a `Variable` expression and record what it denotes when it names a
/// module-level entity — the record's own globals included, which become
/// global sites. Locals are left to codegen's own storage tracking. Every
/// resolved name is recorded as a store target: a read-modify-write of the
/// name stores the type beneath its view, not the view's.
pub fn resolveVariableExpr(self: *SemanticAnalyzer, expr: *ast.Expr) ErrorList!?*Variable {
    const result = try resolveName(self, expr.data.Variable.lexeme);
    if (result.symbol) |symbol| {
        const resolved = symbolResolution(self, symbol).?;
        try annotate(self, expr, resolved);
        if (resolved == .global) {
            try self.recordGlobalSite(.{ .symbol = symbol, .place = .{ .name = &expr.data.Variable } });
        }
    }
    try recordStoreTarget(self, expr.base.id, result.variable, result.binding, result.global);
    return result.variable;
}

/// Resolve the target of an assignment (`x is ...`, `x += ...`), recording
/// it as the assignment's store target. A module-level global is recorded as
/// a global site.
pub fn resolveAssignmentTarget(self: *SemanticAnalyzer, assignment: *const ast.Expr, target: *ast.Token) ErrorList!?*Variable {
    const result = try resolveName(self, target.lexeme);
    if (result.symbol) |symbol| {
        if (symbol.kind == .Variable or symbol.kind == .Constant) {
            try self.recordGlobalSite(.{ .symbol = symbol, .place = .{ .name = target } });
        }
    }
    try recordStoreTarget(self, assignment.base.id, result.variable, result.binding, result.global);
    return result.variable;
}

/// Record what a store through `node` writes — the storage beneath every
/// view, `binding` — and what the name reads there, `variable`. `global` says
/// the binding is module-level storage.
pub fn recordStoreTarget(self: *SemanticAnalyzer, node: ast.NodeId, variable: ?*Variable, binding: ?*Variable, global: bool) ErrorList!void {
    const storages = &self.memory.scope_manager.value_storage;
    const storage = (binding orelse return).storage_id;
    const slot = storages.get(storage) orelse return;
    const read = storages.get((variable orelse return).storage_id) orelse return;
    try self.store_targets.put(node, .{ .slot = slot.type_info, .read = read.type_info, .storage = storage, .global = global });
}

/// The resolution a module-level symbol earns at a use site.
pub fn symbolResolution(self: *SemanticAnalyzer, symbol: SymbolRef) ?Resolution {
    return switch (symbol.kind) {
        .Function => if (self.graph.record(symbol.module).kind == .doxa)
            .{ .function = symbol }
        else
            .{ .zig_function = symbol },
        .Type => .{ .type = symbol.typeRef() },
        .Variable, .Constant => .{ .global = symbol },
    };
}

/// The variable a module-level symbol is bound to in its defining record's
/// module scope. The defining record's types are registered first; a record
/// whose registration is active (a declaration cycle) yields its placeholders.
pub fn declaredVariable(self: *SemanticAnalyzer, symbol: SymbolRef) ErrorList!?*Variable {
    try self.ensureTypes(symbol.module);
    return self.moduleScope(symbol.module).lookupLocalVariable(symbol.name);
}

/// The record a pure module path denotes (`std`, `std.io`), or null. The
/// expression and each namespace step on the way are recorded as namespace
/// resolutions. A local of the same name shadows a namespace alias.
pub fn namespaceOf(self: *SemanticAnalyzer, expr: *ast.Expr) ErrorList!?ModuleId {
    switch (expr.data) {
        .Variable => |tok| {
            if (self.current_scope) |scope| {
                if (scope.lookupVariable(tok.lexeme) != null) return null;
            }
            const bound = self.graph.record(self.current_module).bindings.get(tok.lexeme) orelse return null;
            switch (bound.binding) {
                .namespace => |id| {
                    markUsed(self, self.current_module, tok.lexeme);
                    try annotate(self, expr, .{ .namespace = id });
                    return id;
                },
                .symbol => return null,
            }
        },
        .FieldAccess => |field| {
            const parent = (try namespaceOf(self, field.object)) orelse return null;
            const bound = (try self.loader.member(parent, field.field.lexeme)) orelse return null;
            switch (bound.binding) {
                .namespace => |id| {
                    try annotate(self, expr, .{ .namespace = id });
                    return id;
                },
                .symbol => return null,
            }
        },
        else => return null,
    }
}

/// What `namespace` publicly binds under `name`, or a located error naming
/// the namespace and the missing member.
pub fn member(self: *SemanticAnalyzer, namespace: ModuleId, name: ast.Token) ErrorList!BoundName {
    return (try self.loader.member(namespace, name.lexeme)) orelse {
        self.reporter.reportCompileError(
            ast.SourceSpan.fromToken(name).location,
            ErrorCode.FIELD_NOT_FOUND,
            "'{s}' has no public declaration '{s}'",
            .{ self.graph.moduleName(namespace), name.lexeme },
        );
        self.fatal_error = true;
        return error.FieldNotFound;
    };
}

/// The type a written name denotes in `module`: a type declared or imported
/// there, or a type reached through a namespace chain (`std.json.Node`). The
/// defining record's types are registered first, so every `TypeRef` analysis
/// hands out names a registered type (or, inside a declaration cycle, its
/// placeholder).
pub fn resolveTypeName(self: *SemanticAnalyzer, written: []const u8, module: ModuleId) ErrorList!?ast.TypeRef {
    var segments = std.mem.splitScalar(u8, written, '.');
    const first = segments.first();
    var bound = self.graph.record(module).bindings.get(first) orelse return null;
    markUsed(self, module, first);
    while (segments.next()) |segment| {
        const namespace = switch (bound.binding) {
            .namespace => |id| id,
            .symbol => return null,
        };
        bound = (try self.loader.member(namespace, segment)) orelse return null;
    }
    const symbol = switch (bound.binding) {
        .symbol => |symbol| symbol,
        .namespace => return null,
    };
    if (symbol.kind != .Type) return null;
    try self.ensureTypes(symbol.module);
    return symbol.typeRef();
}

/// Resolve every written type name in `type_info` against `module`, in place.
/// Declarations and annotations are resolved where they live, so codegen reads
/// identities straight off the AST.
pub fn resolveTypeInfo(self: *SemanticAnalyzer, type_info: *ast.TypeInfo, module: ModuleId, location: ?Location) ErrorList!void {
    try completeness.checkArrayStorage(self, type_info, location);
    if (type_info.custom_type) |custom| switch (custom) {
        .written => |name| type_info.custom_type = .{ .ref = try requireType(self, name, module, location) },
        .ref => {},
    };
    if (type_info.array_type) |element| try resolveTypeInfo(self, element, module, location);
    if (type_info.struct_fields) |fields| {
        for (fields) |field| try resolveTypeInfo(self, field.type_info, module, location);
    }
    if (type_info.function_type) |function_type| {
        for (function_type.params) |*param| try resolveTypeInfo(self, param, module, location);
        try resolveTypeInfo(self, function_type.return_type, module, location);
    }
    if (type_info.union_type) |union_type| {
        for (union_type.types) |member_type| try resolveTypeInfo(self, member_type, module, location);
    }
}

/// Resolve every named type in an annotation against `module`, recording the
/// identity on the node.
pub fn resolveTypeExpr(self: *SemanticAnalyzer, type_expr: *ast.TypeExpr, module: ModuleId) ErrorList!void {
    switch (type_expr.data) {
        .Custom => |*custom| {
            if (custom.ref == null) {
                custom.ref = try requireType(self, custom.name.lexeme, module, ast.SourceSpan.fromToken(custom.name).location);
            }
        },
        .Array => |array| try resolveTypeExpr(self, array.element_type, module),
        .Struct => |fields| for (fields) |field| try resolveTypeExpr(self, field.type_expr, module),
        .Union => |types| for (types) |member_type| try resolveTypeExpr(self, member_type, module),
        .Basic => {},
    }
}

fn requireType(self: *SemanticAnalyzer, name: []const u8, module: ModuleId, location: ?Location) ErrorList!ast.TypeRef {
    return (try resolveTypeName(self, name, module)) orelse {
        self.reporter.reportCompileError(location, ErrorCode.UNKNOWN_TYPE, "Unknown type '{s}'", .{name});
        self.fatal_error = true;
        return error.UndefinedType;
    };
}

/// Record what `expr` denotes. A node is resolved once; a second, different
/// resolution of the same node is a compiler bug.
pub fn annotate(self: *SemanticAnalyzer, expr: *const ast.Expr, resolution: Resolution) ErrorList!void {
    const entry = try self.resolutions.getOrPut(expr.base.id);
    if (entry.found_existing) std.debug.assert(entry.value_ptr.eql(resolution));
    entry.value_ptr.* = resolution;
}

/// The function `e` names: a Doxa or Zig function by its own name, or a
/// `const` bound to one (`const op is add`), which is another name for it.
/// Null for any other value of a function type.
pub fn functionNamed(self: *SemanticAnalyzer, e: *const ast.Expr) ErrorList!?Resolution {
    switch (e.data) {
        .Variable, .FieldAccess => {},
        .Grouping => |inner| return functionNamed(self, inner orelse return null),
        else => return null,
    }
    if (self.resolutions.get(e.base.id)) |r| switch (r) {
        .function, .zig_function => return r,
        // A module-level `const` of another record (`lib.double`).
        .global => |symbol| {
            const variable = try declaredVariable(self, symbol) orelse return null;
            return self.function_aliases.get(variable.storage_id);
        },
        else => {},
    };
    const target = self.store_targets.get(e.base.id) orelse return null;
    return self.function_aliases.get(target.storage);
}

/// Mark a declaration used when its initializer is an `as` cast whose
/// branches read the declared name. The branches are analyzed before the
/// declaration's binding exists, so the cast carries their use. So is the name
/// an `each` gives its counter: `each i in 1 to 3` says how many times.
pub fn markUsedByInitializer(variable: *Variable, initializer: ?*const ast.Expr) void {
    const expr = initializer orelse return;
    const used = switch (expr.data) {
        .Cast => |cast| cast.decl_used,
        .Variable => |name| name.synthetic,
        .Binary => |b| b.left.?.data == .Variable and b.left.?.data.Variable.synthetic,
        else => false,
    };
    if (used) variable.used = true;
}

/// Record that the binding `storage` names the function its initializer
/// does, when it is a `const`: a `var` may be given another function, so a
/// call through it is not a call of one known function.
pub fn recordFunctionAlias(self: *SemanticAnalyzer, storage: u32, initializer: ?*const ast.Expr, is_const: bool) ErrorList!void {
    if (!is_const) return;
    const target = try functionNamed(self, initializer orelse return) orelse return;
    try self.function_aliases.put(self.allocator, storage, target);
}

/// The signature of the function `target` resolves to, as its declaration
/// registered it: the one its body's analysis describes.
pub fn signatureOf(self: *SemanticAnalyzer, target: Resolution) ErrorList!?*ast.FunctionType {
    const symbol = switch (target) {
        .function, .zig_function => |s| s,
        else => return null,
    };
    const variable = try declaredVariable(self, symbol) orelse return null;
    const storage = self.memory.scope_manager.value_storage.get(variable.storage_id) orelse return null;
    return storage.type_info.function_type;
}

/// Record that the call target `expr` is the function `target` names: a
/// `const` bound to a function calls that function. Replaces what the name
/// alone resolved to (a local, or a module-level constant).
pub fn retarget(self: *SemanticAnalyzer, expr: *const ast.Expr, target: Resolution) ErrorList!void {
    try self.resolutions.put(expr.base.id, target);
}

/// A binding of `module` was referenced: it is not an unused import, and a
/// declaration of `module` by that name is not unused either.
pub fn markUsed(self: *SemanticAnalyzer, module: ModuleId, name: []const u8) void {
    self.used_bindings.put(.{ .module = module, .name = name }, {}) catch {};
    if (self.module_scopes.get(module)) |scope| scope.markUsed(name);
}

/// The closest visible name to an undefined `name`, for a "did you mean"
/// hint: scope names first, then the current record's bindings.
pub fn suggestName(self: *SemanticAnalyzer, name: []const u8) ?[]const u8 {
    var best: ?[]const u8 = null;
    var best_score: usize = std.math.maxInt(usize);

    var scope = self.current_scope;
    while (scope) |s| : (scope = s.parent) {
        var it = s.name_map.keyIterator();
        while (it.next()) |candidate| eval.updateBestSuggestion(name, candidate.*, &best, &best_score);
    }
    var bindings = self.graph.record(self.current_module).bindings.keyIterator();
    while (bindings.next()) |candidate| eval.updateBestSuggestion(name, candidate.*, &best, &best_score);

    const suggested = best orelse return null;
    const max_acceptable = @max(@as(usize, 2), name.len / 3);
    return if (best_score <= max_acceptable) suggested else null;
}

/// One name, one meaning: a declaration inside a function, a block or a
/// pattern may not reuse a name already visible where it appears — an
/// enclosing local or parameter, or a top-level name of the file (its
/// declarations, imports and aliases). A sibling scope's binding is not
/// visible, so it does not conflict. A duplicate within one scope is
/// `DUPLICATE_VARIABLE`'s, and top-level names are checked against each
/// other by the loader. The declaration still binds, so its uses resolve.
pub fn checkFreshName(self: *SemanticAnalyzer, scope: *Scope, name: ast.Token) void {
    if (scope == self.moduleScope(self.current_module)) return;
    // A desugaring's own name (a nested `each` index) is no name the
    // program spells, so it means nothing to the reader.
    if (name.synthetic) return;
    const visible = if (scope.parent) |parent| parent.lookupVariable(name.lexeme) != null else false;
    if (!visible and !self.graph.record(self.current_module).bindings.contains(name.lexeme)) return;
    self.reporter.reportCompileError(
        ast.SourceSpan.fromToken(name).location,
        ErrorCode.SHADOWED_NAME,
        "'{s}' is already declared where this declaration is visible; a name has one meaning wherever it can be seen",
        .{name.lexeme},
    );
    self.fatal_error = true;
}

/// Report a variable declared under a name `scope` itself already holds (an
/// earlier local, or a parameter in a function's own scope), with the
/// previous site attached. The earlier declaration keeps the name.
pub fn reportDuplicateVariable(self: *SemanticAnalyzer, scope: *Scope, name: ast.Token) void {
    const location = ast.SourceSpan.fromToken(name).location;
    const message = "Duplicate variable name '{s}' in current scope";
    const previous = scope.lookupLocalVariable(name.lexeme);
    if (if (previous) |variable| variable.decl_location else null) |previous_location| {
        const related = [_]reporting.RelatedInformation{.{
            .message = "previous declaration here",
            .location = previous_location,
        }};
        self.reporter.reportWithRelated(.CompileTime, .Error, location, ErrorCode.DUPLICATE_VARIABLE, &related, message, .{name.lexeme});
    } else {
        self.reporter.reportCompileError(location, ErrorCode.DUPLICATE_VARIABLE, message, .{name.lexeme});
    }
    self.fatal_error = true;
}
