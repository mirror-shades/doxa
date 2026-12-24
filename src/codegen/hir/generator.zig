//! Lowers the analyzed program to the register HIR (`plan/register-hir.md`).
//!
//! The generator walks each function's analyzed AST once and emits into a
//! `FunctionBuilder`. A local is an SSA variable unless it is lent as `^`, in
//! which case it is a slot; merges are block parameters. Every allocation
//! names the arena it is made in: a function's body arena (a child of its
//! `@caller`), a loop's arenas, or the root arena for top-level code. A heap
//! value stored somewhere that may outlive it is passed through `rehome` (or
//! `clone`); the arena pass (`register/arenas.zig`) decides which of those a
//! static region makes unnecessary.
//!
//! Types are the analyzer's (`plan/type-authority.md`): an expression's type
//! is read through `typeOf`, a store's through `bindingTypeOf`, and every
//! value is brought to the type of its destination by `convert`.

const std = @import("std");
const ast = @import("../../ast/ast.zig");
const reporting = @import("../../utils/reporting.zig");
const Reporter = reporting.Reporter;
const Location = reporting.Location;
const errors = @import("../../utils/errors.zig");
const ErrorList = errors.ErrorList;
const ErrorCode = errors.ErrorCode;
const semantic_module = @import("../../analysis/semantic/semantic.zig");
const SemanticAnalyzer = semantic_module.SemanticAnalyzer;
const StoreTarget = semantic_module.StoreTarget;
const Resolution = @import("../../analysis/semantic/resolution.zig").Resolution;
const module_graph = @import("../../module/graph.zig");
const inline_zig = @import("../../inline_zig/compiler.zig");
const TypeSystem = @import("type_system.zig").TypeSystem;
const ir = @import("register/ir.zig");
const builder_mod = @import("register/builder.zig");
const hir_print = @import("register/print.zig");
const lower_expr = @import("lower_expr.zig");
const lower_control = @import("lower_control.zig");

const FunctionBuilder = builder_mod.FunctionBuilder;
const Var = builder_mod.Var;
pub const HIRType = ir.HIRType;
const Type = ir.Type;
const ValueId = ir.ValueId;
const BlockId = ir.BlockId;
const TypeRef = ast.TypeRef;

pub const Error = std.mem.Allocator.Error || ErrorList || builder_mod.Error;

/// A Doxa function or method of the program, as a call site and the lowering
/// of its body see it.
const FunctionDecl = struct {
    link_name: []const u8,
    module: module_graph.ModuleId,
    /// The struct whose instance method this is; its receiver is parameter 1.
    receiver: ?ir.StructId,
    params: []const ast.FunctionParam,
    /// The analyzed type of each declared parameter.
    param_types: []const HIRType,
    /// Whether the body writes through each by-value parameter, so it must
    /// own a copy: analysis decides it (`analysis/semantic/effects.zig`).
    param_mutated: []const bool,
    body: []ast.Stmt,
    /// Where the function is declared: its name.
    location: Location,
    /// The name as the program spells it: `f`, or `Point.norm` for a method.
    /// Filled from the function's key by `addFunction`.
    display_name: []const u8 = "",
    signature: ir.Signature,
    is_entry: bool,
};

/// The program-level half of lowering: function, global and inline-Zig tables
/// shared by every function, and the module the lowering produces.
pub const Generator = struct {
    /// An arena: the lowered module lives as long as it.
    alloc: std.mem.Allocator,
    reporter: *Reporter,
    semantic: *const SemanticAnalyzer,
    graph: *module_graph.ModuleGraph,
    type_system: TypeSystem,

    functions: std.ArrayListUnmanaged(FunctionDecl) = .empty,
    function_ids: std.HashMapUnmanaged(module_graph.SymbolKey, ir.FunctionId, module_graph.SymbolKeyContext, std.hash_map.default_max_load_percentage) = .empty,
    zig_functions: std.ArrayListUnmanaged(ZigDecl) = .empty,
    zig_ids: std.StringHashMapUnmanaged(ir.ZigFunctionId) = .empty,
    globals: std.ArrayListUnmanaged(ir.Global) = .empty,
    global_ids: std.StringHashMapUnmanaged(ir.GlobalId) = .empty,
    /// The name each global's link name was declared under, for debug info.
    global_display: std.StringHashMapUnmanaged([]const u8) = .empty,

    /// Struct types that reach a reflection site (`"{x}"`, `@string`, a peek)
    /// keep their runtime descriptor; a group or unresolved reflection target
    /// keeps every one (`force_struct_descriptors`).
    reflected_structs: std.StringHashMapUnmanaged(void) = .empty,
    force_struct_descriptors: bool = false,

    /// Each `.doxa` record by the file name its tokens carry
    /// (`ModuleRecord.source_name`): how a node's location names its record.
    source_files: std.StringHashMapUnmanaged(module_graph.ModuleId) = .empty,
    /// The record `spanOf` last resolved a file to: every token of a file
    /// shares one path slice, so consecutive spans rarely look it up.
    span_file: []const u8 = "",
    span_module: module_graph.ModuleId = 0,

    const ZigDecl = struct {
        link_name: []const u8,
        sig: *const ast.ZigFnSig,
        signature: ir.Signature,
    };

    /// A generator for the analyzed program. The module graph's link names
    /// are final, and every global site is given its global's link name.
    pub fn init(alloc: std.mem.Allocator, reporter: *Reporter, semantic: *SemanticAnalyzer) !Generator {
        var self = Generator{
            .alloc = alloc,
            .reporter = reporter,
            .semantic = semantic,
            .graph = semantic.graph,
            .type_system = TypeSystem.init(alloc, reporter, semantic, &semantic.union_table),
        };
        try self.bindGlobalLinkNames();
        for (self.graph.records.items) |record| {
            if (record.source_name) |name| try self.source_files.put(alloc, name, record.id);
        }
        return self;
    }

    /// Give every declaration of and reference to a module-level global the
    /// global's link name, so two modules' same-named globals can never share
    /// storage, and a namespace member access (`ns.counter`) is a plain
    /// reference to the global it resolved to.
    fn bindGlobalLinkNames(self: *Generator) !void {
        for (self.semantic.global_sites.values()) |site| {
            const link = try self.graph.mangle(self.alloc, site.symbol.module, .global, &.{site.symbol.name});
            try self.global_display.put(self.alloc, link, site.symbol.name);
            switch (site.place) {
                .name => |token| token.lexeme = link,
                .member => |expr| {
                    var tok = expr.data.FieldAccess.field;
                    tok.lexeme = link;
                    expr.data = .{ .Variable = tok };
                },
            }
        }
    }

    pub fn generate(self: *Generator) Error!ir.Module {
        const records = try self.programRecords();
        for (records) |record| try self.collectSignatures(record);

        const init_id: ir.FunctionId = @enumFromInt(self.functions.items.len);
        const functions = try self.alloc.alloc(ir.Function, self.functions.items.len + 1);
        for (self.functions.items, 0..) |_, i| {
            functions[i] = try self.lowerFunction(@enumFromInt(i));
        }
        functions[@intFromEnum(init_id)] = try self.lowerInit(records);

        return .{
            .program = try self.program(init_id),
            .functions = functions,
            .zig_takes_arena = try self.zigTakesArena(),
            .init = init_id,
            .entry = self.entryId(),
            .reflected_structs = try self.reflectedStructs(),
            .force_struct_descriptors = self.force_struct_descriptors,
        };
    }

    /// The Doxa records whose code is part of the program, in stable-key
    /// order, so the output never depends on the order modules were found in.
    fn programRecords(self: *Generator) ![]*module_graph.ModuleRecord {
        var records: std.ArrayListUnmanaged(*module_graph.ModuleRecord) = .empty;
        for (self.graph.records.items) |record| {
            if (record.kind != .doxa or record.status != .Analyzed) continue;
            try records.append(self.alloc, record);
        }
        std.sort.pdq(*module_graph.ModuleRecord, records.items, {}, struct {
            fn lessThan(_: void, a: *module_graph.ModuleRecord, b: *module_graph.ModuleRecord) bool {
                return std.mem.lessThan(u8, a.stable_module_key, b.stable_module_key);
            }
        }.lessThan);
        return records.items;
    }

    // ── Signatures ──

    fn collectSignatures(self: *Generator, record: *module_graph.ModuleRecord) Error!void {
        for (record.statements()) |*stmt| {
            switch (stmt.data) {
                .FunctionDecl => |*func| try self.registerFunction(record.id, stmt.base.id, func),
                .Expression => |maybe| if (maybe) |expr| {
                    if (expr.data == .StructDecl) try self.registerMethods(record.id, &expr.data.StructDecl);
                },
                else => {},
            }
        }
    }

    fn registerFunction(self: *Generator, module: module_graph.ModuleId, id: ast.NodeId, func: *ast.FunctionDecl) Error!void {
        const variable = self.semantic.moduleScope(module).lookupLocalVariable(func.name.lexeme).?;
        const storage = self.semantic.memory.scope_manager.value_storage.get(variable.storage_id).?;
        const signature = storage.type_info.function_type.?;

        // A function without `returns` takes the analyzer's inferred type.
        var ret = try self.lowerType(&func.return_type_info);
        if (func.return_type_info.base == .Nothing) {
            if (self.semantic.function_return_types.get(id)) |inferred| ret = try self.lowerType(inferred);
        }
        try self.addFunction(.{ .module = module, .name = func.name.lexeme }, .{
            .link_name = try self.graph.mangle(self.alloc, module, .function, &.{func.name.lexeme}),
            .module = module,
            .receiver = null,
            .params = func.params,
            .param_types = try self.lowerTypes(signature.params),
            .param_mutated = try self.writtenParams(signature),
            .body = func.body,
            .location = ast.SourceSpan.fromToken(func.name).location,
            .signature = undefined,
            .is_entry = func.is_entry,
        }, ret);
    }

    fn registerMethods(self: *Generator, module: module_graph.ModuleId, decl: *ast.StructDecl) Error!void {
        const ref = TypeRef{ .module = module, .name = decl.name.lexeme };
        const methods = self.semantic.struct_methods.get(ref).?;
        const struct_id = self.semantic.struct_table.idOf(ref).?;
        for (decl.methods) |method| {
            const info = methods.get(method.name.lexeme).?;
            try self.addFunction(.{ .module = module, .name = try methodKeyName(self.alloc, decl.name.lexeme, method.name.lexeme) }, .{
                .link_name = try self.graph.mangle(self.alloc, module, .method, &.{ decl.name.lexeme, method.name.lexeme }),
                .module = module,
                .receiver = if (method.is_static) null else struct_id,
                .params = method.params,
                .param_types = try self.lowerTypes(info.signature.params),
                .param_mutated = try self.writtenParams(info.signature),
                .body = method.body,
                .location = ast.SourceSpan.fromToken(method.name).location,
                .signature = undefined,
                .is_entry = false,
            }, try self.lowerType(info.signature.return_type));
        }
    }

    /// Register `decl` under `key`, with the signature a call site passes:
    /// `@caller`, the receiver of a method, then each parameter — a `^`
    /// parameter as its address and the arena that owns it.
    fn addFunction(self: *Generator, key: module_graph.SymbolKey, decl: FunctionDecl, ret: HIRType) Error!void {
        var params: std.ArrayListUnmanaged(Type) = .empty;
        var roles: std.ArrayListUnmanaged(ir.ParamRole) = .empty;
        try params.append(self.alloc, .arena);
        try roles.append(self.alloc, .caller_arena);
        if (decl.receiver) |sid| {
            try params.append(self.alloc, .of(.{ .Struct = sid }));
            try roles.append(self.alloc, .value);
        }
        for (decl.params, decl.param_types) |param, t| {
            if (param.is_alias) {
                try params.append(self.alloc, .{ .ref = t });
                try roles.append(self.alloc, .{ .alias = .{ .arena = @intCast(params.items.len) } });
                try params.append(self.alloc, .arena);
                try roles.append(self.alloc, .alias_arena);
            } else {
                try params.append(self.alloc, .of(t));
                try roles.append(self.alloc, .value);
            }
        }
        var full = decl;
        full.display_name = key.name;
        full.signature = .{ .params = params.items, .roles = roles.items, .ret = ret };
        const id: ir.FunctionId = @enumFromInt(self.functions.items.len);
        try self.functions.append(self.alloc, full);
        try self.function_ids.put(self.alloc, key, id);
    }

    /// Which by-value parameters a call can change, so the body copies them on
    /// entry: those it writes through, or every one when it writes storage an
    /// argument may have been read from (a global, its receiver, a `^`
    /// argument; `effects.writesShared`, B080).
    fn writtenParams(self: *Generator, signature: *const ast.FunctionType) ![]const bool {
        const effects = &self.semantic.effects;
        const shared = effects.writesShared(signature);
        const out = try self.alloc.alloc(bool, signature.params.len);
        for (out, 0..) |*w, i| w.* = shared or effects.paramWritten(signature, @intCast(i));
        return out;
    }

    fn lowerTypes(self: *Generator, infos: []const ast.TypeInfo) Error![]const HIRType {
        const out = try self.alloc.alloc(HIRType, infos.len);
        for (infos, out) |*info, *t| t.* = try self.lowerType(info);
        return out;
    }

    // ── Callees ──

    /// The Doxa function or method `key` names.
    pub fn functionId(self: *Generator, key: module_graph.SymbolKey) ir.FunctionId {
        return self.function_ids.get(key).?;
    }

    pub fn methodId(self: *Generator, method: Resolution.Method) Error!ir.FunctionId {
        return self.functionId(.{ .module = method.owner.module, .name = try methodKeyName(self.alloc, method.owner.name, method.name) });
    }

    pub fn functionDecl(self: *const Generator, id: ir.FunctionId) *const FunctionDecl {
        return &self.functions.items[@intFromEnum(id)];
    }

    /// The wrapper the inline-Zig compiler exports for `symbol`, registered
    /// the first time a call names it.
    pub fn zigId(self: *Generator, symbol: module_graph.SymbolRef) Error!ir.ZigFunctionId {
        const link_name = try self.graph.mangle(self.alloc, symbol.module, .function, &.{symbol.name});
        if (self.zig_ids.get(link_name)) |id| return id;
        const sig = self.graph.declOf(symbol).?.zig_function;
        var params: std.ArrayListUnmanaged(Type) = .empty;
        var roles: std.ArrayListUnmanaged(ir.ParamRole) = .empty;
        if (inline_zig.takesArena(sig)) {
            try params.append(self.alloc, .arena);
            try roles.append(self.alloc, .caller_arena);
        }
        for (sig.param_types) |*param| {
            try params.append(self.alloc, .of(try self.lowerType(param)));
            try roles.append(self.alloc, .value);
        }
        const id: ir.ZigFunctionId = @enumFromInt(self.zig_functions.items.len);
        try self.zig_functions.append(self.alloc, .{
            .link_name = link_name,
            .sig = sig,
            .signature = .{ .params = params.items, .roles = roles.items, .ret = try self.lowerType(&sig.return_type), .zig_error = if (sig.return_type.zigFallible()) |parts| try self.lowerType(parts.failure) else null },
        });
        try self.zig_ids.put(self.alloc, link_name, id);
        return id;
    }

    pub fn zigSignature(self: *const Generator, id: ir.ZigFunctionId) ir.Signature {
        return self.zig_functions.items[@intFromEnum(id)].signature;
    }

    // ── Globals ──

    /// The global a module-level binding names, by its link name and the
    /// type of its storage. `span` is where it is read or written; the
    /// declaration overwrites it (`declareGlobal`).
    pub fn globalId(self: *Generator, link_name: []const u8, ty: HIRType, span: ir.SrcSpan) Error!ir.GlobalId {
        if (self.global_ids.get(link_name)) |id| return id;
        const id: ir.GlobalId = @enumFromInt(self.globals.items.len);
        try self.globals.append(self.alloc, .{
            .name = link_name,
            .display_name = self.global_display.get(link_name) orelse link_name,
            .ty = ty,
            .span = span,
        });
        try self.global_ids.put(self.alloc, link_name, id);
        return id;
    }

    /// A module-level `var`: the global's own declaration, whose line a
    /// debugger's "go to definition" lands on. A use registers the global
    /// first, so the span is set here rather than at first mention.
    pub fn declareGlobal(self: *Generator, link_name: []const u8, ty: HIRType, span: ir.SrcSpan) Error!ir.GlobalId {
        const id = try self.globalId(link_name, ty, span);
        self.globals.items[@intFromEnum(id)].span = span;
        return id;
    }

    // ── Functions ──

    fn lowerFunction(self: *Generator, id: ir.FunctionId) Error!ir.Function {
        const decl = self.functionDecl(id).*;
        var l = try Lowering.init(self, decl.link_name, decl.signature.ret, decl.module, try self.spanOf(decl.location));
        l.b.display_name = decl.display_name;

        // Parameters, in the signature's order.
        const caller = try l.b.addParam(.arena, .caller_arena);
        var values = try self.alloc.alloc(ValueId, decl.signature.params.len);
        values[0] = caller;
        for (decl.signature.params[1..], decl.signature.roles[1..], 1..) |ty, role, i| values[i] = try l.b.addParam(ty, role);

        l.caller = caller;
        try l.start();
        const body = try l.b.define(.{ .scope_enter = .{ .parent = caller } }, .arena);
        try l.pushArena(body, .owned);

        var next: usize = 1;
        // Each parameter's number as a debugger shows it: `this` first.
        var arg: u32 = 0;
        if (decl.receiver != null) {
            l.this = values[1];
            arg += 1;
            try l.nameValue("this", values[1], arg);
            next = 2;
        }
        for (decl.params, decl.param_types, decl.param_mutated) |param, ty, mutated| {
            const storage = try self.paramStorage(param);
            arg += 1;
            if (param.is_alias) {
                try l.locals.put(self.alloc, storage, .{ .alias = .{ .ref = values[next], .arena = values[next + 1] } });
                try l.nameValue(param.name.lexeme, values[next], arg);
                next += 2;
            } else {
                var value = values[next];
                // A by-value heap parameter the body writes through is copied,
                // so the caller's object is not changed (`docs/alias.md`). A
                // string needs no copy: its buffer starts with no spare room,
                // so the first append moves it into this function's arena.
                if (mutated and ir.isHeapType(ty) and ty != .String) value = try l.b.define(.{ .clone = .{ .arena = body, .operand = value } }, .of(ty));
                try l.declareLocal(storage, param.name.lexeme, ty, value, arg, true);
                next += 1;
            }
        }

        try lower_control.functionBody(&l, decl.body);
        return l.finish();
    }

    /// `__doxa_init`: the imported records' globals, in stable-key order, then
    /// the entry record's top-level code, then the entry function. Top-level
    /// code allocates in the root arena, where globals live.
    fn lowerInit(self: *Generator, records: []const *module_graph.ModuleRecord) Error!ir.Function {
        const entry = self.semantic.entry_module;
        // Its prologue (the root arena) belongs to no statement: the entry
        // file's start.
        var l = try Lowering.init(self, "__doxa_init", .Nothing, entry, .{ .module = entry, .line = 1, .column = 1 });
        // What a debugger and a backtrace call it: no program spells it.
        l.b.display_name = "<globals>";
        try l.start();
        try l.pushArena(l.root, .borrowed);
        try l.pushDefers();

        for (records) |record| {
            if (record.id == entry) continue;
            l.module = record.id;
            for (record.statements()) |stmt| {
                if (stmt.data != .VarDecl) continue;
                if (!try lower_control.statement(&l, stmt)) return l.finish();
            }
        }
        l.module = entry;
        for (self.graph.record(entry).statements()) |stmt| {
            if (!try lower_control.statement(&l, stmt)) return l.finish();
        }

        // The call into the entry stands for no line, so a debugger never
        // steps onto it. A backtrace ends at the entry: the emitter makes
        // this call through `__doxa_enter`, where the runtime's walk stops.
        if (self.entryId()) |id| {
            var span = l.b.span;
            span.artificial = true;
            const saved = l.b.at(span);
            _ = try l.call(id, &.{l.root});
            l.b.restore(saved);
        }
        if (!try l.popDefers()) return l.finish();
        try l.b.ret(null);
        return l.finish();
    }

    // ── The module ──

    /// The entry file's `entry` function. An imported file's never runs on its
    /// own: it is a plain function there.
    fn entryId(self: *const Generator) ?ir.FunctionId {
        for (self.functions.items, 0..) |decl, i| {
            if (decl.is_entry and decl.module == self.semantic.entry_module) return @enumFromInt(i);
        }
        return null;
    }

    fn program(self: *Generator, init_id: ir.FunctionId) Error!ir.Program {
        const count = self.functions.items.len + 1;
        const signatures = try self.alloc.alloc(ir.Signature, count);
        const names = try self.alloc.alloc([]const u8, count);
        for (self.functions.items, signatures[0..self.functions.items.len], names[0..self.functions.items.len]) |decl, *sig, *name| {
            sig.* = decl.signature;
            name.* = decl.link_name;
        }
        signatures[@intFromEnum(init_id)] = .{ .params = &.{}, .roles = &.{}, .ret = .Nothing };
        names[@intFromEnum(init_id)] = "__doxa_init";

        const files = try self.alloc.alloc([]const u8, self.graph.count());
        for (files, 0..) |*file, id| file.* = self.graph.displayPath(@intCast(id));

        const zig_sigs = try self.alloc.alloc(ir.Signature, self.zig_functions.items.len);
        const zig_names = try self.alloc.alloc([]const u8, self.zig_functions.items.len);
        for (self.zig_functions.items, zig_sigs, zig_names) |decl, *sig, *name| {
            sig.* = decl.signature;
            name.* = decl.link_name;
        }

        const structs = &self.semantic.struct_table;
        const struct_count = structs.table.entries.items.len + 1;
        const struct_fields = try self.alloc.alloc([]const HIRType, struct_count);
        const struct_names = try self.alloc.alloc([]const u8, struct_count);
        const struct_keys = try self.alloc.alloc([]const u8, struct_count);
        const struct_field_names = try self.alloc.alloc([]const []const u8, struct_count);
        // `StructId` 0 is no struct.
        struct_fields[0] = &.{};
        struct_names[0] = "?struct";
        struct_keys[0] = "";
        struct_field_names[0] = &.{};
        for (structs.table.entries.items) |entry| {
            const types = try self.alloc.alloc(HIRType, entry.fields.len);
            const field_names = try self.alloc.alloc([]const u8, entry.fields.len);
            for (entry.fields, types, field_names) |field, *t, *field_name| {
                t.* = field.hir_type;
                field_name.* = field.name;
            }
            struct_fields[entry.id] = types;
            struct_names[entry.id] = entry.ref.name;
            struct_keys[entry.id] = entry.key.?;
            struct_field_names[entry.id] = field_names;
        }

        const enums = &self.semantic.enum_table;
        const enum_names = try self.alloc.alloc([]const u8, enums.table.entries.items.len);
        const enum_variants = try self.alloc.alloc([]const []const u8, enums.table.entries.items.len);
        for (enums.table.entries.items, enum_names, enum_variants) |entry, *name, *variants| {
            name.* = entry.ref.name;
            const variant_names = try self.alloc.alloc([]const u8, entry.variants.len);
            for (entry.variants) |v| variant_names[v.index] = v.name;
            variants.* = variant_names;
        }

        const groups = &self.semantic.group_table;
        const group_members = try self.alloc.alloc([]const HIRType, groups.table.entries.items.len);
        const group_names = try self.alloc.alloc([]const u8, groups.table.entries.items.len);
        for (groups.table.entries.items, group_members, group_names) |entry, *members, *name| {
            const types = try self.alloc.alloc(HIRType, entry.members.len);
            for (entry.members, types) |member, *t| t.* = groupMemberType(member);
            members.* = types;
            name.* = entry.ref.name;
        }

        return .{
            .functions = signatures,
            .function_names = names,
            .zig_functions = zig_sigs,
            .zig_function_names = zig_names,
            .globals = self.globals.items,
            .struct_fields = struct_fields,
            .group_members = group_members,
            .struct_names = struct_names,
            .enum_names = enum_names,
            .group_names = group_names,
            .struct_keys = struct_keys,
            .struct_field_names = struct_field_names,
            .enum_variants = enum_variants,
            .files = files,
        };
    }

    fn zigTakesArena(self: *Generator) Error![]const bool {
        const out = try self.alloc.alloc(bool, self.zig_functions.items.len);
        for (self.zig_functions.items, out) |decl, *takes| takes.* = inline_zig.takesArena(decl.sig);
        return out;
    }

    fn reflectedStructs(self: *Generator) Error![]const []const u8 {
        const out = try self.alloc.alloc([]const u8, self.reflected_structs.count());
        var it = self.reflected_structs.keyIterator();
        var i: usize = 0;
        while (it.next()) |key| : (i += 1) out[i] = key.*;
        std.sort.pdq([]const u8, out, {}, struct {
            fn lessThan(_: void, a: []const u8, b: []const u8) bool {
                return std.mem.lessThan(u8, a, b);
            }
        }.lessThan);
        return out;
    }

    /// Record that a value of type `t` reaches a reflection site, through the
    /// containers it can be printed as part of.
    pub fn markReflected(self: *Generator, t: HIRType) Error!void {
        switch (t) {
            .Struct => |sid| {
                const key = self.semantic.struct_table.keyOf(sid) orelse {
                    self.force_struct_descriptors = true;
                    return;
                };
                try self.reflected_structs.put(self.alloc, key, {});
            },
            .Array => |a| try self.markReflected(a.element.*),
            .Union => |u| for (u.members) |m| try self.markReflected(m.*),
            .Group, .Unknown, .Poison => self.force_struct_descriptors = true,
            .Int, .Byte, .Float, .String, .Tetra, .Nothing, .Enum, .Function => {},
        }
    }

    // ── The analyzer's answers ──

    pub fn lowerType(self: *const Generator, info: *const ast.TypeInfo) Error!HIRType {
        return self.type_system.lowerType(info);
    }

    pub fn typeForRef(self: *const Generator, ref: TypeRef) Error!HIRType {
        return self.type_system.typeForRef(ref);
    }

    /// The analyzer's type for `expr` as written: the names `@type` or a
    /// peek shows. Every read of the analyzer's per-node types in codegen goes
    /// through here or `storeTarget`.
    pub fn typeInfoOf(self: *const Generator, expr: *const ast.Expr) Error!*const ast.TypeInfo {
        if (self.semantic.getCachedExprType(expr)) |info| return info;
        const location = expr.base.location();
        self.reporter.reportInternal(
            "no analyzed type for the {s} expression at {s}:{d}:{d}. This is a compiler bug, not an error in the program",
            .{ @tagName(std.meta.activeTag(expr.data)), location.file, location.range.start_line, location.range.start_col },
            @src(),
        );
        return ErrorList.MissingExpressionType;
    }

    /// The type of `expr`, as the analyzer inferred it, with narrowing
    /// applied to this occurrence.
    pub fn typeOf(self: *const Generator, expr: *const ast.Expr) Error!HIRType {
        return self.lowerType(try self.typeInfoOf(expr));
    }

    /// The storage a name, an assignment or a declaration at `node` denotes.
    pub fn storeTarget(self: *const Generator, node: *const ast.Base) Error!StoreTarget {
        if (self.semantic.getStoreTarget(node.id)) |target| return target;
        const location = node.location();
        self.reporter.reportInternal(
            "no analyzed binding for the store at {s}:{d}:{d}. This is a compiler bug, not an error in the program",
            .{ location.file, location.range.start_line, location.range.start_col },
            @src(),
        );
        return ErrorList.MissingBindingType;
    }

    pub fn resolutionOf(self: *const Generator, expr: *const ast.Expr) ?Resolution {
        return self.semantic.resolutionOf(expr);
    }

    pub fn paramStorage(self: *const Generator, param: ast.FunctionParam) Error!u32 {
        if (param.storage) |storage| return storage;
        self.reporter.reportInternal(
            "no analyzed binding for parameter '{s}' at {s}:{d}:{d}. This is a compiler bug, not an error in the program",
            .{ param.name.lexeme, param.name.file, param.name.line, param.name.column },
            @src(),
        );
        return ErrorList.MissingBindingType;
    }

    /// The members a box of type `boxed` holds, in the order its member index
    /// names them.
    pub fn boxMembers(self: *const Generator, boxed: HIRType) Error![]const HIRType {
        switch (boxed) {
            .Union => |u| {
                const out = try self.alloc.alloc(HIRType, u.members.len);
                for (u.members, out) |m, *t| t.* = m.*;
                return out;
            },
            .Group => |gid| {
                const members = self.semantic.group_table.members(gid) orelse &.{};
                const out = try self.alloc.alloc(HIRType, members.len);
                for (members, out) |m, *t| t.* = groupMemberType(m);
                return out;
            },
            else => unreachable, // only a union or a group is boxed
        }
    }

    /// Whether a box member of type `member` is a value of `named`: the type
    /// itself, or for a group, one of the members it flattened into.
    pub fn memberIsNamed(self: *const Generator, member: HIRType, named: HIRType) bool {
        if (member.eql(named)) return true;
        if (named != .Group) return false;
        for (self.semantic.group_table.members(named.Group) orelse &.{}) |group_member| {
            if (member.eql(groupMemberType(group_member))) return true;
        }
        return false;
    }

    /// Whether a value of `t` can be changed in place: an array, a struct, or
    /// a union or group that can hold one. A string is immutable, so a copy
    /// of one is never observable.
    pub fn isMutable(self: *const Generator, t: HIRType) bool {
        return switch (t) {
            .Array, .Struct => true,
            .Union => |u| for (u.members) |m| {
                if (self.isMutable(m.*)) break true;
            } else false,
            .Group => |gid| for (self.semantic.group_table.members(gid) orelse &.{}) |m| {
                if (self.isMutable(groupMemberType(m))) break true;
            } else false,
            else => false,
        };
    }

    /// The indexes of every member of `boxed` that is a `named`.
    pub fn membersNamed(self: *const Generator, boxed: HIRType, named: HIRType) Error![]const u32 {
        var out: std.ArrayListUnmanaged(u32) = .empty;
        for (try self.boxMembers(boxed), 0..) |member, i| {
            if (self.memberIsNamed(member, named)) try out.append(self.alloc, @intCast(i));
        }
        return out.items;
    }

    pub fn report(self: *const Generator, location: Location, code: []const u8, comptime fmt: []const u8, args: anytype) void {
        self.reporter.reportCompileError(location, code, fmt, args);
    }

    /// The span of `location`, in the record of the file it names. A node
    /// with no position, or one outside every record, is a lowering bug.
    pub fn spanOf(self: *Generator, location: Location) Error!ir.SrcSpan {
        const line = location.range.start_line;
        const column = location.range.start_col;
        if (line == 0 or column == 0) {
            self.reporter.reportInternal("lowered a node with no source position. This is a compiler bug, not an error in the program", .{}, @src());
            return ErrorList.InternalParserError;
        }
        const file = location.file;
        if (file.ptr != self.span_file.ptr or file.len != self.span_file.len) {
            self.span_module = self.source_files.get(file) orelse {
                self.reporter.reportInternal("lowered a node from '{s}', which is no module of the program. This is a compiler bug, not an error in the program", .{file}, @src());
                return ErrorList.InternalParserError;
            };
            self.span_file = file;
        }
        return .{ .module = self.span_module, .line = @intCast(line), .column = @intCast(column) };
    }
};

/// Whether `e`'s value can be one a binding already holds: a read of a
/// variable, a field or an element, `this`, an `as` view of one, or an `if`,
/// `match` or block that can yield one. Anything else is a fresh value.
pub fn readsStorage(e: *const ast.Expr) bool {
    return switch (e.data) {
        .Variable, .FieldAccess, .Index, .This => true,
        .Grouping => |inner| if (inner) |x| readsStorage(x) else false,
        .Cast => |c| readsStorage(c.value) or
            (if (c.then_branch) |b| readsStorage(b) else false) or
            (if (c.else_branch) |b| readsStorage(b) else false),
        .If => |i| (if (i.then_branch) |b| readsStorage(b) else false) or
            (if (i.else_branch) |b| readsStorage(b) else false),
        .Match => |m| for (m.cases) |case| {
            if (readsStorage(case.body)) break true;
        } else false,
        .Block => |b| if (b.value) |v| readsStorage(v) else false,
        else => false,
    };
}

/// The type a group's flattened member names.
pub fn groupMemberType(member: anytype) HIRType {
    return switch (member.kind) {
        .Enum => .{ .Enum = member.id },
        .Struct => .{ .Struct = member.id },
        .Group => .{ .Group = member.id },
    };
}

/// The internal key name of a method: `Struct.method`. `.` cannot occur in an
/// identifier, so a method key never meets a top-level function's.
fn methodKeyName(alloc: std.mem.Allocator, struct_name: []const u8, method_name: []const u8) ![]const u8 {
    return std.fmt.allocPrint(alloc, "{s}.{s}", .{ struct_name, method_name });
}

/// What a local binding of the function being lowered is.
pub const Local = union(enum) {
    /// An SSA variable, and the arena its heap value must live in: the arena
    /// innermost where it was declared.
    ssa: struct { v: Var, home: Var },
    /// A local lent as `^`: addressable storage.
    slot: ir.SlotId,
    /// A `^` parameter: its address and the arena that owns it.
    alias: struct { ref: ValueId, arena: ValueId },
    /// The element of `each n in ^path`: a place, the `Index` expression
    /// naming it, read and written afresh on every use. Never a cached
    /// address, so a body that changes the array's length (through a callee
    /// the borrow check cannot see) meets a bounds check, not a stale buffer.
    /// `debug` is the name a debugger shows for it, re-pointed at each write.
    element: struct { at: *ast.Expr, debug: ?ir.LocalId },
};

/// An open arena of the function being lowered, innermost last.
const ArenaFrame = struct {
    /// The arena's current value: a loop body arena changes each iteration.
    v: Var,
    /// Whether this function opened it, and must close it on every exit.
    owned: bool,
};

pub const Ownership = enum { owned, borrowed };

/// A loop being lowered: where `break` and `continue` go, and how many
/// arenas and defer frames are open outside it.
pub const LoopContext = struct {
    break_block: BlockId,
    continue_block: BlockId,
    arena_depth: usize,
    defer_depth: usize,
};

/// The lowering of one function: the builder, and the generator's view of
/// its locals, open arenas, loops and pending `defer`s.
pub const Lowering = struct {
    g: *Generator,
    b: FunctionBuilder,
    module: module_graph.ModuleId,
    ret: HIRType,
    /// `@caller`; null for `__doxa_init`, which runs in the root arena.
    caller: ?ValueId = null,
    /// `@root`, defined at the top of the entry block by `start`.
    root: ValueId = undefined,
    this: ?ValueId = null,
    locals: std.AutoHashMapUnmanaged(u32, Local) = .empty,
    arenas: std.ArrayListUnmanaged(ArenaFrame) = .empty,
    loops: std.ArrayListUnmanaged(LoopContext) = .empty,
    /// What each owner of a `Held` computed once, by owner node id: a
    /// `CompoundAssign`'s current target value, a `Loop`'s `over`.
    held: std.AutoHashMapUnmanaged(ast.NodeId, ValueId) = .empty,
    defers: std.ArrayListUnmanaged(std.ArrayListUnmanaged(*ast.Expr)) = .empty,
    /// The node being lowered, for diagnostics; its span is the builder's.
    location: ?Location = null,

    pub const expr = lower_expr.expr;
    pub const cond = lower_expr.cond;
    pub const call = lower_expr.callDoxa;

    fn init(g: *Generator, name: []const u8, ret: HIRType, module: module_graph.ModuleId, span: ir.SrcSpan) Error!Lowering {
        return .{ .g = g, .b = try FunctionBuilder.init(g.alloc, name, ret, span), .module = module, .ret = ret };
    }

    /// What `leave` restores.
    pub const Position = struct { span: ir.SrcSpan, location: ?Location };

    /// Lower what follows at `location`, until `leave`.
    pub fn enter(self: *Lowering, location: Location) Error!Position {
        const span = try self.g.spanOf(location);
        const saved = Position{ .span = self.b.at(span), .location = self.location };
        self.location = location;
        return saved;
    }

    pub fn leave(self: *Lowering, saved: Position) void {
        self.b.restore(saved.span);
        self.location = saved.location;
    }

    /// Begin the body, once every parameter is added.
    fn start(self: *Lowering) Error!void {
        self.root = try self.b.define(.root_arena, .arena);
    }

    fn finish(self: *Lowering) Error!ir.Function {
        return self.b.finish();
    }

    // ── Arenas ──

    pub fn pushArena(self: *Lowering, opened: ValueId, ownership: Ownership) Error!void {
        const v = try self.b.declareVar(.arena);
        try self.b.defVar(v, opened);
        try self.arenas.append(self.g.alloc, .{ .v = v, .owned = ownership == .owned });
    }

    /// The innermost open arena: where the code being lowered allocates.
    pub fn arena(self: *Lowering) Error!ValueId {
        return self.b.useVar(self.arenas.items[self.arenas.items.len - 1].v);
    }

    pub fn innermostArenaVar(self: *const Lowering) Var {
        return self.arenas.items[self.arenas.items.len - 1].v;
    }

    /// Close every arena this function opened above `depth`, innermost
    /// first: the edge leaves them.
    pub fn exitArenas(self: *Lowering, depth: usize) Error!void {
        var i = self.arenas.items.len;
        while (i > depth) {
            i -= 1;
            const frame = self.arenas.items[i];
            if (!frame.owned) continue;
            try self.b.effect(.{ .scope_exit = .{ .arena = try self.b.useVar(frame.v) } });
        }
    }

    // ── Defers ──

    pub fn pushDefers(self: *Lowering) Error!void {
        try self.defers.append(self.g.alloc, .empty);
    }

    /// Pop the innermost defer frame and run its actions, last first. False
    /// when one of them leaves the block.
    pub fn popDefers(self: *Lowering) Error!bool {
        const frame = self.defers.pop().?;
        return self.runDeferred(frame.items);
    }

    pub fn addDefer(self: *Lowering, action: *ast.Expr) Error!void {
        try self.defers.items[self.defers.items.len - 1].append(self.g.alloc, action);
    }

    /// Run every pending defer above `depth`, innermost first: what an edge
    /// out of those frames does before it leaves.
    pub fn runDefersTo(self: *Lowering, depth: usize) Error!bool {
        var i = self.defers.items.len;
        while (i > depth) {
            i -= 1;
            if (!try self.runDeferred(self.defers.items[i].items)) return false;
        }
        return true;
    }

    fn runDeferred(self: *Lowering, actions: []const *ast.Expr) Error!bool {
        var j = actions.len;
        while (j > 0) {
            j -= 1;
            if (try self.expr(actions[j]) == null) return false;
        }
        return true;
    }

    // ── Locals ──

    /// A parameter a debugger shows (`this`, a `^` parameter): its value is
    /// named where the parameter arrives.
    pub fn nameValue(self: *Lowering, name: []const u8, value: ValueId, arg: u32) Error!void {
        const id = try self.b.addLocal(name, self.b.span, null, arg);
        try self.b.effect(.{ .debug_value = .{ .local = id, .value = value } });
    }

    /// A ref(string) always points to a buffer, including temporary slots
    /// used to lend an element. Only its view crosses the slot boundary.
    pub fn readRef(self: *Lowering, ref: ValueId, ty: HIRType) Error!ValueId {
        if (ty == .String) return self.define(.{ .str_view = .{ .buffer = ref } }, ty);
        return self.define(.{ .load = .{ .operand = ref } }, ty);
    }

    pub fn writeRef(self: *Lowering, ref: ValueId, ty: HIRType, value: ValueId) Error!void {
        if (ty == .String) return self.effect(.{ .str_set = .{ .buffer = ref, .value = value } });
        return self.effect(.{ .store = .{ .ref = ref, .value = value } });
    }

    /// Bind a new local of `ty`, initialized to `value`, in the innermost
    /// arena. A string variable (`variable`: a `var` or a parameter) and a
    /// local lent as `^` are slots; any other is an SSA variable. A string
    /// slot is a buffer (`plan/strings.md`): the value starts with no spare
    /// room. A `name` is one a debugger shows; a null one is a desugaring's
    /// binding. `arg` is the parameter it is, or 0 (`LocalInfo.arg`).
    pub fn declareLocal(self: *Lowering, storage: u32, name: ?[]const u8, ty: HIRType, value: ValueId, arg: u32, variable: bool) Error!void {
        const lent = self.g.semantic.effects.isLent(storage);
        if (lent or (ty == .String and variable)) {
            const home = try self.arena();
            const slot = try self.b.addSlot(ty, home);
            if (name) |n| _ = try self.b.addLocal(n, self.b.span, slot, arg);
            const ref = try self.b.define(.{ .slot_addr = slot }, .{ .ref = ty });
            try self.writeRef(ref, ty, try self.rehome(home, value, ty));
            try self.locals.put(self.g.alloc, storage, .{ .slot = slot });
            return;
        }
        const v = try self.b.declareVar(.of(ty));
        if (name) |n| try self.b.nameVar(v, try self.b.addLocal(n, self.b.span, null, arg));
        try self.b.defineVar(v, value);
        try self.locals.put(self.g.alloc, storage, .{ .ssa = .{ .v = v, .home = self.innermostArenaVar() } });
    }

    /// A module-level `var`: `value` initializes the global `target` names, and
    /// this is its declaration. `copy` as `writeStorage`'s.
    pub fn declareGlobalStorage(self: *Lowering, target: StoreTarget, name: []const u8, value: ValueId, copy: bool) Error!void {
        const ty = try self.g.lowerType(target.slot);
        try self.storeGlobal(try self.g.declareGlobal(name, ty, self.b.span), ty, value, copy);
    }

    /// A string buffer: the address of a string variable's storage, and the
    /// arena that owns it, where an append grows it.
    pub const Buffer = struct { ref: ValueId, arena: ValueId };

    /// The buffer `target` names: a string global, slot or `^` parameter.
    /// Null for any other storage, which holds its value.
    pub fn bufferOf(self: *Lowering, target: StoreTarget, name: []const u8) Error!?Buffer {
        const ty = try self.g.lowerType(target.slot);
        if (ty != .String) return null;
        if (target.global) return try self.globalBuffer(try self.g.globalId(name, ty, self.b.span));
        return switch (self.local(target.storage)) {
            .slot => |slot| .{
                .ref = try self.b.define(.{ .slot_addr = slot }, .{ .ref = ty }),
                .arena = self.b.slots.items[@intFromEnum(slot)].arena.?,
            },
            .alias => |a| .{ .ref = a.ref, .arena = a.arena },
            .ssa, .element => null,
        };
    }

    /// A string global's buffer, in the root arena.
    fn globalBuffer(self: *Lowering, id: ir.GlobalId) Error!Buffer {
        return .{ .ref = try self.b.define(.{ .global_addr = .{ .global = id, .root = self.root } }, .{ .ref = .String }), .arena = self.root };
    }

    /// Read the storage `target` names, of its slot type.
    pub fn readStorage(self: *Lowering, target: StoreTarget, name: []const u8) Error!ValueId {
        const ty = try self.g.lowerType(target.slot);
        if (target.global) {
            const id = try self.g.globalId(name, ty, self.b.span);
            if (ty == .String) return self.readRef((try self.globalBuffer(id)).ref, ty);
            return self.b.define(.{ .global_load = id }, .of(ty));
        }
        return switch (self.local(target.storage)) {
            .ssa => |s| self.b.useVar(s.v),
            .slot => |slot| self.readRef(try self.b.define(.{ .slot_addr = slot }, .{ .ref = ty }), ty),
            .alias => |a| self.readRef(a.ref, ty),
            // A path indexed by a variable cannot diverge.
            .element => |el| (try self.expr(el.at)).?,
        };
    }

    /// Write `value`, already of the storage's slot type, into the storage
    /// `target` names. A heap value is placed in the arena that owns the
    /// storage: copied there when `copy` (`mustCopy`), else re-homed.
    pub fn writeStorage(self: *Lowering, target: StoreTarget, name: []const u8, value: ValueId, copy: bool) Error!void {
        const ty = try self.g.lowerType(target.slot);
        if (target.global) {
            try self.storeGlobal(try self.g.globalId(name, ty, self.b.span), ty, value, copy);
            return;
        }
        switch (self.local(target.storage)) {
            .ssa => |s| try self.b.defineVar(s.v, try self.place(try self.b.useVar(s.home), value, ty, copy)),
            .slot => |slot| {
                const ref = try self.b.define(.{ .slot_addr = slot }, .{ .ref = ty });
                const home = self.b.slots.items[@intFromEnum(slot)].arena.?;
                try self.writeRef(ref, ty, try self.place(home, value, ty, copy));
            },
            .alias => |a| try self.writeRef(a.ref, ty, try self.place(a.arena, value, ty, copy)),
            // An element store, as `a[i] is v`: the value is placed in the
            // array's arena first.
            .element => |el| {
                const array = (try self.expr(el.at.data.Index.array)).?;
                const i = (try self.exprAs(el.at.data.Index.index, .Int)).?;
                const kept = try self.placeIn(array, value, ty, copy);
                try self.b.effect(.{ .array_set = .{ .array = array, .index = i, .value = kept } });
                if (el.debug) |id| try self.b.effect(.{ .debug_value = .{ .local = id, .value = kept } });
            },
        }
    }

    /// Bind `storage` to the element `at` (an `Index`) names: the binding of
    /// `each n in ^path` (`Local.element`). A debugger shows `name` as the
    /// element read where the binding begins, each iteration, and as what
    /// each write through it stores; a field write changes the element the
    /// name already shows.
    pub fn declareElement(self: *Lowering, storage: u32, name: []const u8, at: *ast.Expr) Error!void {
        const id = try self.b.addLocal(name, self.b.span, null, 0);
        try self.locals.put(self.g.alloc, storage, .{ .element = .{ .at = at, .debug = id } });
        try self.b.effect(.{ .debug_value = .{ .local = id, .value = (try self.expr(at)).? } });
    }

    /// Store `value` into the global `id`, in the root arena. A string
    /// global is a buffer.
    fn storeGlobal(self: *Lowering, id: ir.GlobalId, ty: HIRType, value: ValueId, copy: bool) Error!void {
        const placed = try self.place(self.root, value, ty, copy);
        if (ty == .String) {
            try self.writeRef((try self.globalBuffer(id)).ref, ty, placed);
        } else {
            try self.b.effect(.{ .global_store = .{ .global = id, .value = placed } });
        }
    }

    /// `value` placed in `into` for a store: a copy there when `copy`, else
    /// re-homed (`rehome`).
    pub fn place(self: *Lowering, into: ValueId, value: ValueId, ty: HIRType, copy: bool) Error!ValueId {
        if (copy) return self.b.define(.{ .clone = .{ .arena = into, .operand = value } }, .of(ty));
        return self.rehome(into, value, ty);
    }

    /// Whether storing `source`'s value, of `ty`, must copy it (B: plain
    /// stores copy; only `^` shares, `plan/plain-store-copies.md`): the value
    /// can be changed in place, and it is one a binding already holds. A
    /// fresh value (a literal, a call's result) is moved, with no copy.
    pub fn mustCopy(self: *Lowering, source: *ast.Expr, ty: HIRType) bool {
        return self.g.isMutable(ty) and readsStorage(source);
    }

    /// `source` lowered as `ty` for a store into `container`: living in the
    /// container's arena (`placedAs`).
    pub fn stored(self: *Lowering, container: ValueId, source: *ast.Expr, ty: HIRType) Error!?ValueId {
        if (!ir.isHeapType(ty)) return self.exprAs(source, ty);
        const into = self.b.values.items[@intFromEnum(container)].ty.doxa;
        if (into == .Array and into.Array.size != null) {
            // A fixed array may store the element inline, as its bytes (a
            // flat struct, a nested fixed array): a literal is then a
            // temporary, built here, and its placement is the store's copy
            // (the emitter drops it). Only the emitter's layout knows which.
            const v = try self.exprAs(source, ty) orelse return null;
            return try self.placeIn(container, v, ty, self.mustCopy(source, ty));
        }
        return self.placedAs(source, ty, try self.arenaOf(container));
    }

    /// The arena `container` lives in: read from its header, or, for a fixed
    /// array, which has none, named by the arena pass from where it was made.
    pub fn arenaOf(self: *Lowering, container: ValueId) Error!ValueId {
        return self.b.define(.{ .arena_of = .{ .operand = container } }, .arena);
    }

    /// `value`, of `ty`, placed for a store into `container`: in the arena
    /// the container lives in (`arenaOf`), copied there when `copy`, else
    /// re-homed. The store then keeps it as given.
    pub fn placeIn(self: *Lowering, container: ValueId, value: ValueId, ty: HIRType, copy: bool) Error!ValueId {
        if (!ir.isHeapType(ty)) return value;
        return self.place(try self.arenaOf(container), value, ty, copy);
    }

    /// The local `storage` names. Analysis bound every name lowering reads.
    pub fn local(self: *const Lowering, storage: u32) Local {
        return self.locals.get(storage).?;
    }

    /// `value` placed so it outlives `arena`: itself for a value that is not
    /// heap, else a `rehome` the arena pass removes where a static region
    /// already outlives `arena`.
    pub fn rehome(self: *Lowering, into: ValueId, value: ValueId, ty: HIRType) Error!ValueId {
        if (!ir.isHeapType(ty)) return value;
        return self.b.define(.{ .rehome = .{ .arena = into, .operand = value } }, .of(ty));
    }

    // ── Values ──

    pub fn constant(self: *Lowering, c: ir.Constant, ty: HIRType) Error!ValueId {
        return self.b.define(.{ .constant = c }, .of(ty));
    }

    pub fn nothing(self: *Lowering) Error!ValueId {
        return self.constant(.nothing, .Nothing);
    }

    pub fn define(self: *Lowering, op: ir.Op, ty: HIRType) Error!ValueId {
        return self.b.define(op, .of(ty));
    }

    pub fn effect(self: *Lowering, op: ir.Op) Error!void {
        return self.b.effect(op);
    }

    /// Bring `value`, of type `from`, to `to`: the type of the storage it
    /// lands in or of the expression it becomes. A member becoming a union or
    /// a group is boxed, a box of another box type is re-packed, a box a check
    /// proved is read as its member, a number is converted, and a fixed array
    /// admitted as a dynamic one is copied into a header (`array.from_fixed`).
    /// `nothing` becoming a value is the program's error (a value with no
    /// value on some path), reported as one. Anything else reaching here is
    /// a compiler bug.
    pub fn convert(self: *Lowering, value: ValueId, from: HIRType, to: HIRType) Error!ValueId {
        if (from.eql(to)) return value;
        if (to.isBoxed()) {
            // Array payloads are always headers, including when a fixed
            // array supplies a dynamic member of a union.
            if (from == .Array and from.Array.size != null) {
                const dynamic = try self.dynamicOf(from);
                return self.convert(try self.convert(value, from, dynamic), dynamic, to);
            }
            const op: ir.Op = if (from.isBoxed()) .{ .repack = .{ .operand = value } } else .{ .box = .{ .operand = value } };
            return self.define(op, to);
        }
        if (from.isBoxed()) return self.define(.{ .unbox = .{ .operand = value } }, to);
        if (from.isNumeric() and to.isNumeric()) return self.define(.{ .convert = .{ .operand = value } }, to);
        if (from.hasDynamicForm(to)) {
            return self.define(.{ .array_from_fixed = .{ .arena = try self.arena(), .operand = value } }, to);
        }
        if (to.hasDynamicForm(from)) {
            const home = try self.arena();
            const fixed = try self.define(.{ .array_new = .{ .arena = home, .length = null } }, to);
            try self.effect(.{ .array_copy_to_fixed = .{ .fixed = fixed, .array = value, .arena = home, .mode = .exact } });
            return fixed;
        }
        // A fixed array whose rows change storage goes through the common
        // dynamic representation. Each fixed destination row is checked.
        if (from == .Array and from.Array.size != null and to == .Array and to.Array.size != null) {
            const dynamic = try self.dynamicOf(from);
            if (to.hasDynamicForm(dynamic)) return self.convert(try self.convert(value, from, dynamic), dynamic, to);
        }
        if (from == .Nothing and to != .Nothing) {
            const no_names = ir.Program{ .functions = &.{}, .function_names = &.{}, .zig_functions = &.{}, .zig_function_names = &.{}, .globals = &.{}, .struct_fields = &.{}, .group_members = &.{} };
            var to_text = std.Io.Writer.Allocating.init(self.g.alloc);
            hir_print.writeHIRType(&to_text.writer, &no_names, to) catch {};
            const at = self.location orelse Location{ .file = "?", .file_uri = null, .range = .{ .start_line = 0, .start_col = 0, .end_line = 0, .end_col = 0 } };
            self.g.report(at, ErrorCode.TYPE_MISMATCH, "a `nothing` value cannot be used as a {s}", .{to_text.written()});
            return ErrorList.TypeMismatch;
        }
        const no_names = ir.Program{ .functions = &.{}, .function_names = &.{}, .zig_functions = &.{}, .zig_function_names = &.{}, .globals = &.{}, .struct_fields = &.{}, .group_members = &.{} };
        var from_text = std.Io.Writer.Allocating.init(self.g.alloc);
        var to_text = std.Io.Writer.Allocating.init(self.g.alloc);
        hir_print.writeHIRType(&from_text.writer, &no_names, from) catch {};
        hir_print.writeHIRType(&to_text.writer, &no_names, to) catch {};
        const at = self.location orelse Location{ .file = "?", .file_uri = null, .range = .{ .start_line = 0, .start_col = 0, .end_line = 0, .end_col = 0 } };
        self.g.reporter.reportInternal("cannot convert a {s} to a {s} at {s}:{d}:{d}. This is a compiler bug, not an error in the program", .{ from_text.written(), to_text.written(), at.file, at.range.start_line, at.range.start_col }, @src());
        return ErrorList.TypeMismatch;
    }

    /// Lower `e` and bring it to `to`; null when control leaves it. An array
    /// literal is built as the array its context expects.
    pub fn exprAs(self: *Lowering, e: *ast.Expr, to: HIRType) Error!?ValueId {
        if (try self.literalAs(e, to)) |ty| return lower_expr.arrayLiteralIn(self, e, ty, try self.arena());
        const v = try self.expr(e) orelse return null;
        return try self.convert(v, try self.g.typeOf(e), to);
    }

    /// The type an array literal `e` is built as where `to` is expected:
    /// `to` itself, or a fixed array at least the literal's length. Null for any
    /// other expression, or a literal that converts.
    fn literalAs(self: *Lowering, e: *ast.Expr, to: HIRType) Error!?HIRType {
        if (e.data != .Array or to != .Array) return null;
        const literal = try self.g.typeOf(e);
        if (literal.eql(to)) return to;
        if (literal == .Array and literal.Array.size == null and to.Array.size != null and to.Array.size.? >= e.data.Array.len) return to;
        return null;
    }

    /// Whether `e` is a literal `placedAs` builds in place as `to`, or as the
    /// member of `to` it becomes.
    pub fn builtInPlace(self: *Lowering, e: *ast.Expr, to: HIRType) Error!bool {
        if (to.isBoxed()) return switch (e.data) {
            .Grouping => |inner| if (inner) |x| self.builtInPlace(x, to) else false,
            .StructLiteral, .Array, .InterpolatedString, .Binary => blk: {
                const member = try self.g.typeOf(e);
                // A fixed array becomes a dynamic one first (`convert`).
                if (member.isBoxed() or (member == .Array and member.Array.size != null)) break :blk false;
                break :blk self.builtInPlace(e, member);
            },
            else => false,
        };
        return switch (e.data) {
            .Grouping => |inner| if (inner) |x| self.builtInPlace(x, to) else false,
            .StructLiteral => (try self.g.typeOf(e)).eql(to),
            .Array => try self.literalAs(e, to) != null,
            // A template or a `+` of strings is one allocation, made where
            // its value goes (`plan/strings.md`, Phase 3).
            .InterpolatedString => to == .String,
            .Binary => to == .String and lower_expr.isStringSum(self, e),
            else => false,
        };
    }

    /// Lower `e` as `to`, living in `into`. A struct or array literal is
    /// built there, and so are the literals nested in it, so it needs no
    /// copy, and so is a string concatenation; any other value is placed
    /// there (`place`), a copy when it is one a binding holds.
    pub fn placedAs(self: *Lowering, e: *ast.Expr, to: HIRType, into: ValueId) Error!?ValueId {
        if (try self.builtInPlace(e, to)) {
            var at = e;
            while (at.data == .Grouping) at = at.data.Grouping.?;
            if (to.isBoxed()) {
                const member = try self.g.typeOf(at);
                return try self.convert(try self.placedAs(at, member, into) orelse return null, member, to);
            }
            return switch (at.data) {
                .StructLiteral => lower_expr.structLiteralIn(self, at, into),
                .Array => lower_expr.arrayLiteralIn(self, at, (try self.literalAs(at, to)).?, into),
                .InterpolatedString, .Binary => lower_expr.textIn(self, at, into),
                else => unreachable,
            };
        }
        const v = try self.exprAs(e, to) orelse return null;
        return try self.place(into, v, to, self.mustCopy(e, to));
    }

    /// `t` with every fixed size dropped: the dynamic array a fixed one
    /// converts to.
    pub fn dynamicOf(self: *Lowering, t: HIRType) Error!HIRType {
        if (t != .Array) return t;
        const element = try self.g.alloc.create(HIRType);
        element.* = try self.dynamicOf(t.Array.element.*);
        return .{ .Array = .{ .element = element } };
    }
};
