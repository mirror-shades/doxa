//! The order a program's globals are set in, and that nothing uses one before
//! it is (E3007, `docs/modules.md`).
//!
//! What runs before the entry function is a list of top-level statements: the
//! imported files' declarations, and all of the entry file's. Until its own
//! runs, a global holds no value, so one reached before that would be a null
//! array or struct. The compiler keeps three rules, and `lowerInit` follows
//! the order they give:
//!
//! - A global whose value is constant is set before any code runs, so it is
//!   never early, wherever it is declared.
//! - A file is set up after the files its initializers reach a global of,
//!   through any number of calls. The entry file is last.
//! - What is still used before it is set is an error, at the statement that
//!   leads to the use.
//!
//! A use counts whether or not the path to it is taken: a function that reads
//! a global under an `if` uses it.

const std = @import("std");
const ast = @import("../../ast/ast.zig");
const Location = @import("../../utils/reporting.zig").Location;
const ErrorCode = @import("../../utils/errors.zig").ErrorCode;
const graph_mod = @import("../../module/graph.zig");
const ModuleId = graph_mod.ModuleId;
const SymbolRef = graph_mod.SymbolRef;
const program = @import("program.zig");
const type_ops = @import("type_ops.zig");
const SemanticAnalyzer = @import("semantic.zig").SemanticAnalyzer;

const Signature = *const ast.FunctionType;

/// Code that runs as one: a top-level statement, by its node, or a body.
const Code = union(enum) { statement: ast.NodeId, body: Signature };

const Use = struct { symbol: SymbolRef, location: Location };
const Call = struct { to: Signature, location: Location };
const Reads = struct {
    uses: std.ArrayListUnmanaged(Use) = .empty,
    calls: std.ArrayListUnmanaged(Call) = .empty,
};

/// A top-level statement to run: `index` in its module's statements.
pub const Step = struct { module: ModuleId, index: u32 };

/// A global a step leads to: where in the step, and where it is used.
const Reached = struct { global: u32, at: Location, used: Location, direct: bool };

const Node = struct {
    step: Step,
    /// The global it declares, by storage.
    declares: ?u32,
    constant: bool,
    reached: []const Reached = &.{},
    placed: bool = false,
};

pub const Startup = struct {
    arena: std.heap.ArenaAllocator,
    /// The code being analyzed; null for what no startup step runs, such as a
    /// top-level `defer`.
    current: ?Code = null,
    reads: std.AutoHashMapUnmanaged(Code, Reads) = .empty,
    /// Every statement that runs before the entry function, in order.
    order: std.ArrayListUnmanaged(Step) = .empty,

    pub fn init(alloc: std.mem.Allocator) Startup {
        return .{ .arena = .init(alloc) };
    }

    pub fn deinit(self: *Startup) void {
        self.arena.deinit();
    }

    /// Analysis enters `code`; the caller puts back what this returns.
    pub fn enter(self: *Startup, code: ?Code) ?Code {
        defer self.current = code;
        return self.current;
    }

    pub fn enterStatement(self: *Startup, stmt: *const ast.Stmt) ?Code {
        return self.enter(if (stmt.data == .Defer) null else .{ .statement = stmt.base.id });
    }

    fn entry(self: *Startup) !?*Reads {
        const code = self.current orelse return null;
        return (try self.reads.getOrPutValue(self.arena.allocator(), code, .{})).value_ptr;
    }

    pub fn use(self: *Startup, symbol: SymbolRef, location: Location) !void {
        const reads = try self.entry() orelse return;
        try reads.uses.append(self.arena.allocator(), .{ .symbol = symbol, .location = location });
    }

    pub fn call(self: *Startup, to: Signature, location: Location) !void {
        const reads = try self.entry() orelse return;
        try reads.calls.append(self.arena.allocator(), .{ .to = to, .location = location });
    }
};

/// Every body is analyzed: order the steps, and report each use of a global
/// before the step that sets it.
pub fn settle(self: *SemanticAnalyzer) !void {
    var s = Settling{ .self = self, .alloc = self.startup.arena.allocator() };
    try s.collect();
    for (s.nodes.items, 0..) |node, i| if (node.constant) try s.placeConstant(@intCast(i));
    for (s.modules.items) |id| try s.placeModule(id);
    try s.check();
}

const Settling = struct {
    self: *SemanticAnalyzer,
    alloc: std.mem.Allocator,
    nodes: std.ArrayListUnmanaged(Node) = .empty,
    /// The step that sets each global, by storage.
    setters: std.AutoHashMapUnmanaged(u32, u32) = .empty,
    /// In stable-key order, the entry file last.
    modules: std.ArrayListUnmanaged(ModuleId) = .empty,
    visited: std.AutoHashMapUnmanaged(ModuleId, void) = .empty,
    /// The steps in order, as indexes of `nodes`.
    sequence: std.ArrayListUnmanaged(u32) = .empty,

    fn collect(s: *Settling) !void {
        const self = s.self;
        const entry = self.entry_module;
        for (self.graph.records.items) |record| {
            if (record.kind == .doxa and record.status == .Analyzed and record.id != entry) try s.modules.append(s.alloc, record.id);
        }
        std.sort.pdq(ModuleId, s.modules.items, self.graph, struct {
            fn lessThan(graph: *graph_mod.ModuleGraph, a: ModuleId, b: ModuleId) bool {
                return std.mem.lessThan(u8, graph.record(a).stable_module_key, graph.record(b).stable_module_key);
            }
        }.lessThan);
        try s.modules.append(s.alloc, entry);

        for (s.modules.items) |id| {
            const saved = try program.enterModule(self, id);
            defer program.leaveModule(self, saved);
            for (self.graph.record(id).statements(), 0..) |*stmt, i| {
                if (id != entry and stmt.data != .VarDecl) continue;
                var node: Node = .{ .step = .{ .module = id, .index = @intCast(i) }, .declares = null, .constant = false };
                if (stmt.data == .VarDecl) {
                    const decl = &stmt.data.VarDecl;
                    if (self.moduleScope(id).lookupLocalVariable(decl.name.lexeme)) |variable| {
                        node.declares = variable.storage_id;
                        try s.setters.put(s.alloc, variable.storage_id, @intCast(s.nodes.items.len));
                    }
                    node.constant = if (decl.initializer) |init| isConstant(self, init) else true;
                }
                if (!node.constant) node.reached = try s.reach(stmt.base.id);
                try s.nodes.append(s.alloc, node);
            }
        }
    }

    fn storageOf(s: *Settling, symbol: SymbolRef) ?u32 {
        const variable = s.self.moduleScope(symbol.module).lookupLocalVariable(symbol.name) orelse return null;
        return variable.storage_id;
    }

    /// The globals the statement `id` leads to, each by its first use.
    fn reach(s: *Settling, id: ast.NodeId) ![]const Reached {
        const reads = &s.self.startup.reads;
        const own = reads.getPtr(.{ .statement = id }) orelse return &.{};
        var out: std.ArrayListUnmanaged(Reached) = .empty;
        var globals: std.AutoHashMapUnmanaged(u32, void) = .empty;
        var bodies: std.AutoHashMapUnmanaged(Signature, void) = .empty;
        var pending: std.ArrayListUnmanaged(Call) = .empty;
        for (own.uses.items) |used| {
            const global = s.storageOf(used.symbol) orelse continue;
            if ((try globals.getOrPut(s.alloc, global)).found_existing) continue;
            try out.append(s.alloc, .{ .global = global, .at = used.location, .used = used.location, .direct = true });
        }
        for (own.calls.items) |first| {
            // Each call the statement makes, then what that leads to, so the
            // error lands on the call that does.
            try pending.append(s.alloc, first);
            while (pending.pop()) |next| {
                if ((try bodies.getOrPut(s.alloc, next.to)).found_existing) continue;
                const body = reads.getPtr(.{ .body = next.to }) orelse continue;
                for (body.uses.items) |used| {
                    const global = s.storageOf(used.symbol) orelse continue;
                    if ((try globals.getOrPut(s.alloc, global)).found_existing) continue;
                    try out.append(s.alloc, .{ .global = global, .at = first.location, .used = used.location, .direct = false });
                }
                try pending.appendSlice(s.alloc, body.calls.items);
            }
        }
        return out.items;
    }

    fn place(s: *Settling, index: u32) !void {
        const node = &s.nodes.items[index];
        node.placed = true;
        try s.sequence.append(s.alloc, index);
        try s.self.startup.order.append(s.alloc, node.step);
    }

    /// Place a constant after the constants it names.
    fn placeConstant(s: *Settling, index: u32) !void {
        const node = &s.nodes.items[index];
        if (node.placed) return;
        // A `const` cannot name itself, so this ends.
        node.placed = true;
        const step = node.step;
        const id = s.self.graph.record(step.module).statements()[step.index].base.id;
        if (s.self.startup.reads.getPtr(.{ .statement = id })) |reads| for (reads.uses.items) |used| {
            const setter = s.setters.get(s.storageOf(used.symbol) orelse continue) orelse continue;
            if (s.nodes.items[setter].constant) try s.placeConstant(setter);
        };
        try s.place(index);
    }

    /// Place a file's steps after those of the files they reach. Files that
    /// reach each other keep their order, and `check` finds what that breaks.
    fn placeModule(s: *Settling, id: ModuleId) !void {
        if ((try s.visited.getOrPut(s.alloc, id)).found_existing) return;
        for (s.nodes.items) |node| {
            if (node.step.module != id) continue;
            for (node.reached) |r| {
                const setter = s.nodes.items[s.setters.get(r.global) orelse continue];
                if (!setter.constant and setter.step.module != s.self.entry_module) try s.placeModule(setter.step.module);
            }
        }
        for (s.nodes.items, 0..) |node, i| {
            if (node.step.module == id and !node.constant) try s.place(@intCast(i));
        }
    }

    fn check(s: *Settling) !void {
        const self = s.self;
        var set: std.AutoHashMapUnmanaged(u32, void) = .empty;
        for (s.sequence.items) |index| {
            const node = s.nodes.items[index];
            for (node.reached) |r| {
                const setter = s.nodes.items[s.setters.get(r.global) orelse continue];
                if (setter.constant or set.contains(r.global)) continue;
                self.fatal_error = true;
                const name = self.graph.record(setter.step.module).statements()[setter.step.index].data.VarDecl.name.lexeme;
                const advice = if (r.global == node.declares)
                    "it is the global being set"
                else if (setter.step.module == node.step.module)
                    "declare it above this, or give it a constant value"
                else if (setter.step.module == self.entry_module)
                    "the entry file's globals are set after those of the files it imports"
                else
                    "these files' globals need each other, so neither file can be set up first";
                if (r.direct) {
                    self.reporter.reportCompileError(r.at, ErrorCode.GLOBAL_USED_BEFORE_SET, "this uses the global '{s}' before it is set: {s}", .{ name, advice });
                } else {
                    self.reporter.reportCompileError(
                        r.at,
                        ErrorCode.GLOBAL_USED_BEFORE_SET,
                        "this call leads to {s}:{d}, which uses the global '{s}' before it is set: {s}",
                        .{ std.fs.path.basename(r.used.file), r.used.range.start_line, name, advice },
                    );
                }
            }
            if (node.declares) |global| try set.put(s.alloc, global, {});
        }
    }
};

/// Whether `init` is a value the program need run nothing to know: a constant
/// expression, a function's name, or an array or a struct of such values.
fn isConstant(self: *SemanticAnalyzer, init: *const ast.Expr) bool {
    switch (init.data) {
        .Array => |items| {
            for (items) |item| if (!isConstant(self, item)) return false;
            return true;
        },
        .StructLiteral => |literal| {
            for (literal.fields) |field| if (!isConstant(self, field.value)) return false;
            return true;
        },
        .Grouping => |inner| return if (inner) |e| isConstant(self, e) else false,
        .EnumMember => return true,
        .FieldAccess, .Variable => {
            if (self.resolutions.get(init.base.id)) |resolved| switch (resolved) {
                .function, .zig_function, .group_variant => return true,
                else => {},
            };
            // `Enum.Variant`: only an enum's name has a member that is a value.
            if (init.data == .FieldAccess) if (self.resolutions.get(init.data.FieldAccess.object.base.id)) |of| {
                if (of == .type) return true;
            };
        },
        else => {},
    }
    return type_ops.isConstantExpression(self, init);
}
