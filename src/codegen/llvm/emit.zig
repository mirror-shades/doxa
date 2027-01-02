//! The LLVM emitter: a one-pass lowering of the register HIR
//! (`docs/architecture.md`, "The emitter"). Each HIR block is one LLVM block
//! (plus the blocks a trap or a guard splits off it), each block parameter one
//! `phi`, each value one SSA name. Nothing is reconstructed: a value's type,
//! arena and identity are read off the HIR.
//!
//! This file is the module around the functions: runtime declarations,
//! interned strings, struct and enum descriptors, the box registry, globals,
//! and `doxa_program_main`. `function.zig` lowers each function.

const std = @import("std");
const ir = @import("../hir/register/ir.zig");
const rt = @import("../../runtime/doxa_rt.zig");
const instrument = @import("../../runtime/instrument.zig");
const alias = @import("alias.zig");
const layout_mod = @import("layout.zig");
const Ranges = @import("ranges.zig").Ranges;
const function = @import("function.zig");
pub const debug = @import("debug.zig");
const consteval = @import("../../analysis/consteval.zig");
const writeEscaped = @import("escape.zig").write;

const HIRType = ir.HIRType;
const Layout = layout_mod.Layout;

pub const Error = std.mem.Allocator.Error || std.Io.Writer.Error || error{EmitFault};

pub const Emitter = struct {
    alloc: std.mem.Allocator,
    module: *const ir.Module,
    layout: Layout,
    ranges: Ranges,

    /// Module-level definitions made while functions are lowered: strings,
    /// descriptors, peek member lists. Written after the functions.
    globals: std.Io.Writer.Allocating,
    strings: std.StringHashMapUnmanaged(u32) = .empty,
    struct_descs: std.AutoHashMapUnmanaged(ir.StructId, []const u8) = .empty,
    enum_descs: std.AutoHashMapUnmanaged(ir.EnumId, []const u8) = .empty,
    /// The constant empty arrays made so far, by name (`emptyArray`).
    empty_arrays: std.StringHashMapUnmanaged(void) = .empty,
    /// The box id of each union and group type the program boxes, in the
    /// order they were first boxed (`DoxaBoxMeta`).
    box_ids: std.AutoHashMapUnmanaged(BoxKey, u32) = .empty,
    /// The `**` helpers a function called, so a program without them carries
    /// neither.
    uses_int_pow: bool = false,
    uses_byte_pow: bool = false,
    boxed: std.ArrayListUnmanaged(HIRType) = .empty,
    /// One `%DoxaFaultSite` constant per kind of fault at each place.
    fault_sites: std.AutoHashMapUnmanaged(FaultSiteKey, []const u8) = .empty,
    next_global: u32 = 0,
    /// A fault in the HIR the emitter was handed: a compiler bug.
    fault: ?[]const u8 = null,
    /// Debug metadata, unless `--strip`.
    debug: ?debug.Debug = null,
    /// What the target's code generation allows.
    target: Target,
    /// What `--instrument=` asks the program to count.
    instrument: instrument.Members = .{},
    /// The instrumented sites, one `.profmap` line each, numbered by their
    /// order: the counter a site increments is `@.doxa.counts[id]`.
    sites: std.Io.Writer.Allocating,
    site_count: u32 = 0,

    /// The target traits the emitted IR depends on.
    pub const Target = struct {
        /// Every function keeps a frame record (`"frame-pointer"="non-leaf"`):
        /// the platform ABI requires it on Darwin, where unwinders, profilers
        /// and the runtime's backtrace walk the frame-pointer chain. Clang
        /// sets the same for C there. Linux arm64 needs the chain for
        /// overflow reports. Elsewhere it is off: it cost a
        /// call-bound benchmark about 5%.
        frame_pointers: bool,
        /// The program can read a return address (`llvm.returnaddress`),
        /// which `__doxa_enter` records so a backtrace stops at the entry.
        /// WebAssembly keeps none, and has no frames for a backtrace to walk.
        return_addresses: bool,
        /// A word's first byte is its most significant one.
        big_endian: bool,
    };

    const BoxKey = struct { group: bool, id: u32 };
    const FaultSiteKey = struct { kind: rt.FaultKind, module: ir.ModuleId, line: u32, column: u32 };

    /// `debug_options` asks for debug metadata (`-g`); without it the IR
    /// carries none. Without an `instrument` member it carries no counter.
    pub fn init(alloc: std.mem.Allocator, module: *const ir.Module, debug_options: ?debug.Options, members: instrument.Members, target: Target) !Emitter {
        const entry = module.functions[@intFromEnum(module.init)].span.module;
        const layout = try Layout.init(alloc, module);
        return .{
            .alloc = alloc,
            .module = module,
            .layout = layout,
            .ranges = Ranges.init(alloc, module),
            .globals = std.Io.Writer.Allocating.init(alloc),
            .instrument = members,
            .target = target,
            .sites = std.Io.Writer.Allocating.init(alloc),
            .debug = if (debug_options) |options| try debug.Debug.init(alloc, &module.program, layout, entry, options) else null,
        };
    }

    /// Whether a fault prints the program's frames: they carry lines only
    /// under `-g`, and the walk stops at the entry only where `__doxa_enter`
    /// can record its return address. Without it a fault prints its line.
    pub fn backtraces(self: *const Emitter) bool {
        return self.debug != null and self.target.return_addresses;
    }

    pub fn emit(self: *Emitter, w: *std.Io.Writer) Error!void {
        try w.writeAll(prelude);
        if (self.debug != null) try w.writeAll(debug_prelude);
        if (self.instrument.any()) try w.writeAll(instrument_prelude);
        if (self.instrument.memtrace) try w.writeAll("@doxa_memtrace_site = external global i32\n");
        if (self.instrument.memcheck) try w.writeAll(
            \\declare void @doxa_memcheck(ptr, ptr)
            \\@doxa_memcheck_site = external global ptr
            \\declare i64 @doxa_hash_string(ptr, i64)
            \\declare i64 @doxa_hash_array(ptr)
            \\declare void @doxa_check_unwritten(i64, i64, ptr)
            \\
        );
        try self.declareZigFunctions(w);

        for (self.module.functions, 0..) |*f, i| {
            try function.emitFunction(self, w, @enumFromInt(i), f);
        }
        try self.emitMain(w);
        try self.emitEnter(w);
        try self.emitGlobals(w);
        try self.emitBoxRegistry();
        try w.writeAll(self.globals.written());
        if (self.uses_int_pow) try w.writeAll(int_pow);
        if (self.uses_byte_pow) try w.writeAll(byte_pow);
        try w.writeAll(if (self.target.frame_pointers)
            "\nattributes #0 = { \"tune-cpu\"=\"generic\" \"frame-pointer\"=\"non-leaf\" }\n"
        else
            "\nattributes #0 = { \"tune-cpu\"=\"generic\" }\n");
        try w.writeAll(alias.nodes);
        if (self.debug) |*d| try d.write(w);
    }

    pub fn faultf(self: *Emitter, comptime fmt: []const u8, args: anytype) Error {
        self.fault = try std.fmt.allocPrint(self.alloc, fmt, args);
        return error.EmitFault;
    }

    fn declareZigFunctions(self: *Emitter, w: *std.Io.Writer) Error!void {
        for (self.module.program.zig_functions, self.module.program.zig_function_names) |sig, name| {
            try w.print("declare {s} @{s}(", .{ zigReturnType(sig.ret), name });
            var first = true;
            for (sig.params, sig.roles) |param, role| {
                if (!first) try w.writeAll(", ");
                first = false;
                if (role == .caller_arena) {
                    try w.writeAll("ptr");
                    continue;
                }
                try w.writeAll(zigParamType(param.doxa));
            }
            for (zigOutParams(sig.ret)) |out| {
                if (!first) try w.writeAll(", ");
                first = false;
                try w.writeAll(out);
            }
            try w.writeAll(")\n");
        }
    }

    /// `doxa_program_main`: register the runtime's box registry, take the
    /// root arena, and run `__doxa_init`. Under `-g` a fault also prints the
    /// program's frames, which only then carry their lines.
    fn emitMain(self: *Emitter, w: *std.Io.Writer) Error!void {
        try w.writeAll("\ndefine void @doxa_program_main() #0 {\nentry:\n");
        if (self.backtraces()) try w.writeAll("  call void @doxa_enable_backtrace()\n");
        if (self.instrument.any()) {
            try w.print("  call void @doxa_instrument_register(ptr @.doxa.counts, i64 {d}, i64 {d})\n", .{ self.site_count, @as(i64, @bitCast(self.buildHash())) });
        }
        try w.writeAll("  call void @doxa_box_registry_init(ptr @.doxa.boxes, ptr @.doxa.box.count)\n");
        try w.print("  call void {s}()\n  ret void\n}}\n", .{try self.functionSymbol(self.module.init)});
    }

    /// `__doxa_enter`, under debug info: the entry's own signature, through
    /// which `__doxa_init` calls it. It records its return address, the
    /// return into `__doxa_init`, in `doxa_entry_return`, where the
    /// runtime's backtrace stops (`fault.zig`): every frame past it is the
    /// compiler's. It has no debug information of its own, so it shows no
    /// frame, and the entry is called out of line so it keeps its own.
    fn emitEnter(self: *Emitter, w: *std.Io.Writer) Error!void {
        if (!self.backtraces()) return;
        const entry = self.module.entry orelse return;
        const sig = self.module.program.functions[@intFromEnum(entry)];
        const ret = try self.returnType(entry);
        var params: std.ArrayListUnmanaged(u8) = .empty;
        var args: std.ArrayListUnmanaged(u8) = .empty;
        for (sig.params, 0..) |param, i| {
            const sep = if (i == 0) "" else ", ";
            try params.print(self.alloc, "{s}{s} %a{d}", .{ sep, layout_mod.llvmType(param), i });
            try args.print(self.alloc, "{s}{s} %a{d}", .{ sep, layout_mod.llvmType(param), i });
        }
        try w.print("\ndefine internal {s} @__doxa_enter({s}) noinline #0 {{\nentry:\n", .{ ret, params.items });
        try w.writeAll("  %ra = call ptr @llvm.returnaddress(i32 0)\n  store ptr %ra, ptr @doxa_entry_return\n");
        const callee = try self.functionSymbol(entry);
        if (sig.ret == .Nothing) {
            try w.print("  call void {s}({s}) noinline\n  ret void\n}}\n", .{ callee, args.items });
        } else {
            try w.print("  %r = call {s} {s}({s}) noinline\n  ret {s} %r\n}}\n", .{ ret, callee, args.items, ret });
        }
    }

    /// What the function `id` returns: a struct returned by value is its words
    /// (`frame.zig`).
    pub fn returnType(self: *Emitter, id: ir.FunctionId) Error![]const u8 {
        const sig = self.module.program.functions[@intFromEnum(id)];
        if (sig.by_value) return self.layout.structType(self.alloc, sig.ret.Struct);
        return if (sig.ret == .Nothing) "void" else layout_mod.doxaType(sig.ret);
    }

    // ── Instrumentation ──

    /// A counted site of `kind` in `f` at `span`: its counter's index. The
    /// `.profmap` line written here is all a report knows of the site.
    pub fn site(self: *Emitter, kind: []const u8, f: *const ir.Function, span: ir.SrcSpan) Error!u32 {
        const id = self.site_count;
        self.site_count += 1;
        try self.sites.writer.print("{s}\t{s}\t{s}\t{d}\t{d}\n", .{ kind, f.display_name, self.module.program.files[span.module], span.line, span.column });
        return id;
    }

    /// The `.profmap` site lines, once every function is emitted.
    pub fn siteTable(self: *Emitter) []const u8 {
        return self.sites.written();
    }

    pub fn buildHash(self: *Emitter) u64 {
        return instrument.buildHash(self.siteTable());
    }

    fn emitGlobals(self: *Emitter, w: *std.Io.Writer) Error!void {
        if (self.instrument.any()) {
            // TODO: a counter is a plain increment because a program has one
            // thread; with threads they become per-thread, merged at flush.
            try w.print("@.doxa.counts = internal global [{d} x i64] zeroinitializer\n", .{self.site_count});
        }
        for (self.module.program.globals) |g| {
            try w.print("@{s} = internal global {s} zeroinitializer", .{ g.name, layout_mod.storageType(g.ty) });
            // Under `-g`, the global is described where it is defined.
            if (self.debug) |*d| try w.print(", !dbg !{d}", .{try d.global(g)});
            try w.writeAll("\n");
        }
    }

    pub fn functionSymbol(self: *Emitter, id: ir.FunctionId) Error![]const u8 {
        return std.fmt.allocPrint(self.alloc, "@{s}", .{self.module.program.function_names[@intFromEnum(id)]});
    }

    pub fn globalSymbol(self: *Emitter, id: ir.GlobalId) Error![]const u8 {
        return std.fmt.allocPrint(self.alloc, "@{s}", .{self.module.program.globals[@intFromEnum(id)].name});
    }

    // ── Strings ──

    /// A NUL-terminated constant holding `bytes`, as the name of its first
    /// byte. Equal strings share one global.
    pub fn string(self: *Emitter, bytes: []const u8) Error![]const u8 {
        const entry = try self.strings.getOrPut(self.alloc, bytes);
        if (!entry.found_existing) {
            entry.key_ptr.* = try self.alloc.dupe(u8, bytes);
            entry.value_ptr.* = self.next_global;
            self.next_global += 1;
            const g = &self.globals.writer;
            try g.print("@.s.{d} = private unnamed_addr constant [{d} x i8] c\"", .{ entry.value_ptr.*, bytes.len + 1 });
            try writeEscaped(bytes, g);
            try g.writeAll("\\00\"\n");
        }
        return std.fmt.allocPrint(self.alloc, "@.s.{d}", .{entry.value_ptr.*});
    }

    /// Each of `texts` interned (`string`).
    fn internAll(self: *Emitter, texts: []const []const u8) Error![]const []const u8 {
        const refs = try self.alloc.alloc([]const u8, texts.len);
        for (texts, refs) |t, *r| r.* = try self.string(t);
        return refs;
    }

    /// `bytes` as a `%DoxaString` constant operand.
    pub fn stringConstant(self: *Emitter, bytes: []const u8) Error![]const u8 {
        return std.fmt.allocPrint(self.alloc, "{{ ptr {s}, i64 {d} }}", .{ try self.string(bytes), bytes.len });
    }

    fn nextGlobal(self: *Emitter, comptime prefix: []const u8) Error![]const u8 {
        defer self.next_global += 1;
        return std.fmt.allocPrint(self.alloc, "@.doxa." ++ prefix ++ ".{d}", .{self.next_global});
    }

    // ── Faults ──

    /// The `%DoxaFaultSite` constant for a `kind` fault at `span`, which
    /// `doxa_fault` reports; a program's sites are its own data, so the runtime
    /// stays program-independent.
    pub fn faultSite(self: *Emitter, kind: rt.FaultKind, span: ir.SrcSpan) Error![]const u8 {
        const key = FaultSiteKey{ .kind = kind, .module = span.module, .line = span.line, .column = span.column };
        if (self.fault_sites.get(key)) |name| return name;
        const file = try self.string(self.module.program.files[span.module]);
        const name = try self.nextGlobal("fault");
        try self.globals.writer.print("{s} = private unnamed_addr constant %DoxaFaultSite {{ i32 {d}, i32 {d}, i32 {d}, ptr {s} }}\n", .{ name, @intFromEnum(kind), span.line, span.column, file });
        try self.fault_sites.put(self.alloc, key, name);
        return name;
    }

    // ── Descriptors ──

    /// The runtime descriptor of struct `id`: its display name, field names,
    /// field tags, the enum each field shows (`shownEnum`), and the word count of each
    /// descriptor-free nested struct field.
    pub fn structDesc(self: *Emitter, id: ir.StructId) Error![]const u8 {
        if (self.struct_descs.get(id)) |name| return name;
        const p = &self.module.program;
        const fields = p.struct_fields[id];
        const names = p.struct_field_names[id];
        const g = &self.globals.writer;

        // Every string is interned before a definition is begun: interning
        // writes a global of its own.
        const name_refs = try self.internAll(names);
        const enum_refs = try self.alloc.alloc([]const u8, fields.len);
        for (fields, enum_refs) |t, *r| r.* = try self.shownEnum(t);
        const type_name = try self.string(p.struct_names[id]);

        const name_list = try self.nextGlobal("struct.names");
        const tag_list = try self.nextGlobal("struct.tags");
        const enum_list = try self.nextGlobal("struct.enums");
        try g.print("{s} = private constant [{d} x ptr] [", .{ name_list, fields.len });
        for (name_refs, 0..) |name, i| {
            if (i != 0) try g.writeAll(", ");
            try g.print("ptr {s}", .{name});
        }
        try g.print("]\n{s} = private constant [{d} x i64] [", .{ tag_list, fields.len });
        for (fields, 0..) |t, i| {
            if (i != 0) try g.writeAll(", ");
            try g.print("i64 {d}", .{layout_mod.fieldTag(t)});
        }
        try g.print("]\n{s} = private constant [{d} x ptr] [", .{ enum_list, fields.len });
        for (enum_refs, 0..) |r, i| {
            if (i != 0) try g.writeAll(", ");
            try g.print("ptr {s}", .{r});
        }
        try g.writeAll("]\n");

        var words_ref: []const u8 = "ptr null";
        for (fields) |t| {
            if (self.layout.skippedWords(t) == 0) continue;
            const words = try self.nextGlobal("struct.words");
            try g.print("{s} = private constant [{d} x i64] [", .{ words, fields.len });
            for (fields, 0..) |ft, i| {
                if (i != 0) try g.writeAll(", ");
                try g.print("i64 {d}", .{self.layout.skippedWords(ft)});
            }
            try g.writeAll("]\n");
            words_ref = try std.fmt.allocPrint(self.alloc, "ptr {s}", .{words});
            break;
        }

        const desc = try self.nextGlobal("struct.desc");
        try g.print("{s} = private constant {{ ptr, i64, ptr, ptr, ptr, ptr }} {{ ptr {s}, i64 {d}, ptr {s}, ptr {s}, ptr {s}, {s} }}\n", .{
            desc, type_name, fields.len, name_list, tag_list, enum_list, words_ref,
        });
        try self.struct_descs.put(self.alloc, id, desc);
        return desc;
    }

    /// The constant header of an empty array of `element`: no buffer, no room
    /// for an element, and no arena.
    pub fn emptyArray(self: *Emitter, element: HIRType) Error![]const u8 {
        const size = layout_mod.elementSize(element);
        const tag = layout_mod.elementTag(element);
        const words = self.layout.skippedWords(element);
        const name = try std.fmt.allocPrint(self.alloc, "@.doxa.empty.{d}.{d}.{d}", .{ size, tag, words });
        if (!(try self.empty_arrays.getOrPut(self.alloc, name)).found_existing) {
            try self.globals.writer.print("{s} = private constant %ArrayHeader {{ ptr null, i64 0, i64 0, i64 {d}, i64 {d}, ptr null, i64 {d} }}\n", .{ name, size, tag, words });
        }
        return name;
    }

    /// The runtime descriptor of enum `id`: its variant names, in order.
    pub fn enumDesc(self: *Emitter, id: ir.EnumId) Error![]const u8 {
        if (self.enum_descs.get(id)) |name| return name;
        const p = &self.module.program;
        const variants = p.enum_variants[id];
        const g = &self.globals.writer;
        const refs = try self.internAll(variants);
        const names = try self.nextGlobal("enum.names");
        try g.print("{s} = private constant [{d} x ptr] [", .{ names, variants.len });
        for (refs, 0..) |r, i| {
            if (i != 0) try g.writeAll(", ");
            try g.print("ptr {s}", .{r});
        }
        try g.writeAll("]\n");
        const desc = try self.nextGlobal("enum.desc");
        try g.print("{s} = private constant {{ i64, ptr }} {{ i64 {d}, ptr {s} }}\n", .{ desc, variants.len, names });
        try self.enum_descs.put(self.alloc, id, desc);
        return desc;
    }

    /// The descriptor the runtime names variants by when it renders a `t`: the
    /// enum `t` is, or the one its elements are at any depth; else `null`.
    pub fn shownEnum(self: *Emitter, t: HIRType) Error![]const u8 {
        return switch (t) {
            .Enum => |id| self.enumDesc(id),
            .Array => |a| self.shownEnum(a.element.*),
            else => "null",
        };
    }

    // ── Boxes ──

    /// The `reserved` word of a box of type `boxed` before its member index
    /// is or-ed in: the boxed flag and the type's box id, numbered the first
    /// time the type is boxed.
    pub fn boxHeader(self: *Emitter, boxed: HIRType) Error!u32 {
        const key: BoxKey = switch (boxed) {
            .Union => |u| .{ .group = false, .id = u.id },
            .Group => |gid| .{ .group = true, .id = gid },
            else => return self.faultf("boxes a {s}, which is not a union or a group", .{@tagName(boxed)}),
        };
        const entry = try self.box_ids.getOrPut(self.alloc, key);
        if (!entry.found_existing) {
            const id: u32 = @intCast(self.boxed.items.len);
            if (id > rt.DoxaBoxMeta.max_box_id) return self.faultf("boxes more than {d} union and group types", .{rt.DoxaBoxMeta.max_box_id + 1});
            try self.boxed.append(self.alloc, boxed);
            entry.value_ptr.* = id;
        }
        return rt.DoxaBoxMeta.is_boxed_bit | (entry.value_ptr.* << rt.DoxaBoxMeta.box_id_shift);
    }

    /// The members of a box of type `boxed`, in member-index order.
    pub fn boxMembers(self: *Emitter, boxed: HIRType) Error![]const HIRType {
        var buf: [256]HIRType = undefined;
        const members = self.module.program.boxMembers(boxed, &buf) orelse return self.faultf("a box type with no member list", .{});
        return self.alloc.dupe(HIRType, members);
    }

    /// The box registry: one `BoxDesc` per box id, naming each enum member so
    /// the runtime prints a boxed enum `Type.Variant`.
    fn emitBoxRegistry(self: *Emitter) Error!void {
        const g = &self.globals.writer;
        const p = &self.module.program;
        for (self.boxed.items, 0..) |boxed, box_id| {
            const members = try self.boxMembers(boxed);
            const names = try self.alloc.alloc([]const u8, members.len);
            const enums = try self.alloc.alloc([]const u8, members.len);
            for (members, names, enums) |m, *n, *d| {
                n.* = if (m == .Enum) try self.string(p.enum_names[m.Enum]) else "null";
                d.* = try self.shownEnum(m);
            }
            try g.print("@.doxa.box.names.{d} = private constant [{d} x ptr] [", .{ box_id, members.len });
            for (names, 0..) |n, i| {
                if (i != 0) try g.writeAll(", ");
                try g.print("ptr {s}", .{n});
            }
            try g.print("]\n@.doxa.box.enums.{d} = private constant [{d} x ptr] [", .{ box_id, members.len });
            for (enums, 0..) |d, i| {
                if (i != 0) try g.writeAll(", ");
                try g.print("ptr {s}", .{d});
            }
            try g.print("]\n@.doxa.box.desc.{d} = private constant {{ i64, ptr, ptr }} {{ i64 {d}, ptr @.doxa.box.names.{d}, ptr @.doxa.box.enums.{d} }}\n", .{ box_id, members.len, box_id, box_id });
        }
        try g.print("@.doxa.boxes = private constant [{d} x ptr] [", .{self.boxed.items.len});
        for (self.boxed.items, 0..) |_, i| {
            if (i != 0) try g.writeAll(", ");
            try g.print("ptr @.doxa.box.desc.{d}", .{i});
        }
        try g.print("]\n@.doxa.box.count = private constant i64 {d}\n", .{self.boxed.items.len});
    }

    /// A peek's member list, as a global array of names.
    pub fn nameList(self: *Emitter, names: []const []const u8) Error![]const u8 {
        const refs = try self.internAll(names);
        const list = try self.nextGlobal("peek.members");
        const g = &self.globals.writer;
        try g.print("{s} = private constant [{d} x ptr] [", .{ list, names.len });
        for (refs, 0..) |r, i| {
            if (i != 0) try g.writeAll(", ");
            try g.print("ptr {s}", .{r});
        }
        try g.writeAll("]\n");
        return list;
    }
};

// ── The inline-Zig ABI (`docs/zig.md`) ──

fn zigReturnType(t: HIRType) []const u8 {
    return switch (t) {
        // A string is written through out-parameters; a fallible result
        // crosses as an `i64` (-1 for success, else the error's variant).
        .String, .Nothing => "void",
        .Union => "i64",
        .Tetra => "i1",
        else => layout_mod.doxaType(t),
    };
}

fn zigParamType(t: HIRType) []const u8 {
    return switch (t) {
        .String => "ptr, i64",
        .Tetra => "i1",
        else => layout_mod.doxaType(t),
    };
}

/// The trailing out-parameters a Zig wrapper returning `t` writes through.
pub fn zigOutParams(t: HIRType) []const []const u8 {
    return switch (t) {
        .String => &.{ "ptr", "ptr" },
        else => &.{},
    };
}

const prelude =
    \\%DoxaString = type { ptr, i64 }
    \\%DoxaStringBuffer = type { ptr, i64, i64 }
    \\%DoxaValue = type { i32, i32, i64, i64 }
    \\%ArrayHeader = type { ptr, i64, i64, i64, i64, ptr, i64 }
    \\%DoxaPeekInfo = type { ptr, ptr, ptr, ptr, i32, i32, i32, i32, i32 }
    \\%DoxaFaultSite = type { i32, i32, i32, ptr }
    \\
    \\declare ptr @doxa_scope_root()
    \\declare ptr @doxa_scope_enter(ptr)
    \\declare void @doxa_scope_exit(ptr)
    \\declare void @doxa_scope_reset(ptr)
    \\declare ptr @doxa_scope_alloc(ptr, i64, i64)
    \\declare void @doxa_write_cstr(ptr, i64)
    \\declare void @doxa_exit(i64) noreturn
    \\declare void @doxa_fault(ptr, ptr, i64, i64, i64) noreturn nomerge
    \\declare { i64, i1 } @llvm.sadd.with.overflow.i64(i64, i64)
    \\declare { i64, i1 } @llvm.ssub.with.overflow.i64(i64, i64)
    \\declare { i64, i1 } @llvm.smul.with.overflow.i64(i64, i64)
    \\declare { i64, i1 } @llvm.uadd.with.overflow.i64(i64, i64)
    \\declare i64 @llvm.sadd.sat.i64(i64, i64)
    \\declare { i8, i1 } @llvm.uadd.with.overflow.i8(i8, i8)
    \\declare { i8, i1 } @llvm.usub.with.overflow.i8(i8, i8)
    \\declare { i8, i1 } @llvm.umul.with.overflow.i8(i8, i8)
    \\declare void @doxa_print_i64(i64)
    \\declare void @doxa_print_f64(double)
    \\declare void @doxa_print_byte(i64)
    \\declare void @doxa_print_tetra(i64)
    \\declare void @doxa_peek_string(ptr, i64)
    \\declare void @doxa_peek_end()
    \\declare void @doxa_debug_peek(ptr)
    \\declare void @doxa_print_value(ptr)
    \\declare void @doxa_print_array_hdr(ptr, ptr)
    \\declare void @doxa_print_enum(ptr, i64)
    \\declare i1 @doxa_str_eq(ptr, i64, ptr, i64)
    \\declare i32 @doxa_str_cmp(ptr, i64, ptr, i64)
    \\declare void @doxa_str_concat(ptr, ptr, i64, ptr, ptr)
    \\declare void @doxa_str_clone(ptr, ptr, i64, ptr, ptr)
    \\declare void @doxa_str_append(ptr, ptr, ptr, i64, ptr, i64)
    \\declare void @doxa_str_append_string(ptr, ptr, ptr, i64, ptr, i64)
    \\declare void @doxa_str_insert(ptr, ptr, i64, i64, ptr, i64, ptr, ptr)
    \\declare void @doxa_str_remove(ptr, ptr, i64, i64, ptr, ptr)
    \\declare i64 @doxa_find_str(ptr, i64, ptr, i64)
    \\declare i64 @llvm.cttz.i64(i64, i1 immarg)
    \\declare i64 @doxa_int_from_string(ptr, i64, ptr)
    \\declare double @doxa_float_from_string(ptr, i64, ptr)
    \\declare i64 @doxa_byte_from_string(ptr, i64, ptr)
    \\declare void @doxa_int_to_string(ptr, i64, ptr, ptr)
    \\declare void @doxa_float_to_string(ptr, double, ptr, ptr)
    \\declare void @doxa_byte_to_string(ptr, i64, ptr, ptr)
    \\declare void @doxa_tetra_to_string(ptr, i64, ptr, ptr)
    \\declare void @doxa_nothing_to_string(ptr, ptr, ptr)
    \\declare void @doxa_enum_to_string(ptr, ptr, i64, ptr, ptr)
    \\declare void @doxa_struct_to_string(ptr, ptr, ptr, ptr)
    \\declare void @doxa_array_to_string(ptr, ptr, ptr, ptr, ptr)
    \\declare void @doxa_value_to_string(ptr, ptr, ptr, ptr)
    \\declare void @doxa_pack_bytes(ptr, ptr, ptr, ptr)
    \\declare ptr @doxa_unpack_bytes(ptr, ptr, i64)
    \\declare ptr @doxa_array_new(ptr, i64, i64, i64)
    \\declare void @doxa_array_set_elem_words(ptr, i64)
    \\declare ptr @doxa_array_range(ptr, i64, i64)
    \\declare ptr @doxa_array_from_fixed(ptr, ptr, ptr, i64, i64, i64)
    \\declare ptr @doxa_array_from_fixed_structs(ptr, ptr, i64, i64)
    \\declare ptr @doxa_array_clone(ptr, ptr)
    \\declare ptr @doxa_array_rehome(ptr, ptr)
    \\declare void @doxa_array_set_i64(ptr, i64, i64)
    \\declare void @doxa_array_set_str(ptr, i64, ptr, i64)
    \\declare void @doxa_array_set_value(ptr, i64, ptr)
    \\declare ptr @doxa_array_concat(ptr, ptr, ptr)
    \\declare void @doxa_array_open_gap(ptr, i64)
    \\declare void @doxa_array_close_gap(ptr, i64)
    \\declare ptr @doxa_array_slice(ptr, ptr, i64, i64)
    \\declare i64 @doxa_find_array(ptr, i64)
    \\declare i64 @doxa_find_array_str(ptr, ptr, i64)
    \\declare void @doxa_fixed_structs_default(ptr, ptr, i64, ptr)
    \\declare void @doxa_fixed_arrays_default(ptr, ptr, i64, ptr)
    \\declare void @doxa_array_copy_to_fixed(ptr, ptr, ptr, i64, i64, i64, ptr)
    \\declare ptr @doxa_struct_new(ptr, ptr)
    \\declare ptr @doxa_struct_clone(ptr, ptr)
    \\declare ptr @doxa_struct_clone_scalar(ptr, i64, ptr)
    \\declare ptr @doxa_struct_rehome(ptr, ptr)
    \\declare ptr @doxa_struct_rehome_scalar(ptr, i64, ptr)
    \\declare void @doxa_clone_doxa_value(ptr, ptr)
    \\declare void @doxa_box_registry_init(ptr, ptr)
    \\declare double @llvm.pow.f64(double, double)
    \\declare double @llvm.floor.f64(double)
    \\declare double @llvm.fabs.f64(double)
    \\declare i1 @doxa_floats_finite(ptr)
    \\declare void @llvm.memset.p0.i64(ptr, i8, i64, i1)
    \\declare void @llvm.memcpy.p0.p0.i64(ptr, ptr, i64, i1)
    \\
++ tetraTables();

/// The binary tetra operators' truth tables, from `consteval`'s: what the
/// folder computes for an operator is what the program computes.
fn tetraTables() []const u8 {
    comptime {
        var text: []const u8 = "";
        for (.{ "and", "or", "iff", "xor", "nand", "nor", "implies" }) |name| {
            const table = @field(consteval.truth_tables, name);
            var rows: []const u8 = "";
            for (table, 0..) |row, i| {
                rows = rows ++ (if (i == 0) "" else ", ") ++ std.fmt.comptimePrint("[4 x i8] [i8 {d}, i8 {d}, i8 {d}, i8 {d}]", .{ row[0], row[1], row[2], row[3] });
            }
            text = text ++ "@tetra_" ++ name ++ "_lut = private constant [4 x [4 x i8]] [" ++ rows ++ "]\n";
        }
        return text;
    }
}

/// Under `--instrument=` only.
const instrument_prelude =
    \\declare void @doxa_instrument_register(ptr, i64, i64)
    \\
;

/// Under `-g` only, so an uninstrumented build's IR is unchanged.
const debug_prelude =
    \\declare void @llvm.dbg.declare(metadata, metadata)
    \\declare void @llvm.dbg.value(metadata, metadata)
    \\declare void @doxa_enable_backtrace()
    \\declare ptr @llvm.returnaddress(i32)
    \\@doxa_entry_return = external global ptr
    \\
;

/// `int ** int`, exact, paired with the overflow flag of the whole power. A
/// non-negative exponent squares and multiplies like `byte_pow`; a squaring
/// that overflows counts only when a later exponent bit uses it, since that
/// factor alone then passes `maxInt`. A negative exponent truncates the
/// fraction toward zero: `1` and `-1` keep a unit, any other base gives `0`,
/// and `0` (an infinite power) overflows.
const int_pow =
    \\
    \\define internal { i64, i1 } @doxa.int.pow(i64 %base, i64 %exp) #0 {
    \\entry:
    \\  %negative = icmp slt i64 %exp, 0
    \\  br i1 %negative, label %fraction, label %loop
    \\fraction:
    \\  %is_zero = icmp eq i64 %base, 0
    \\  %is_one = icmp eq i64 %base, 1
    \\  %is_minus_one = icmp eq i64 %base, -1
    \\  %parity = and i64 %exp, 1
    \\  %odd = icmp ne i64 %parity, 0
    \\  %unit = select i1 %odd, i64 -1, i64 1
    \\  %signed_one = select i1 %is_minus_one, i64 %unit, i64 0
    \\  %frac = select i1 %is_one, i64 1, i64 %signed_one
    \\  %f0 = insertvalue { i64, i1 } undef, i64 %frac, 0
    \\  %f1 = insertvalue { i64, i1 } %f0, i1 %is_zero, 1
    \\  ret { i64, i1 } %f1
    \\loop:
    \\  %b = phi i64 [ %base, %entry ], [ %b2, %next ]
    \\  %e = phi i64 [ %exp, %entry ], [ %e2, %next ]
    \\  %acc = phi i64 [ 1, %entry ], [ %acc2, %next ]
    \\  %ovf = phi i1 [ false, %entry ], [ %ovf2, %next ]
    \\  %done = icmp eq i64 %e, 0
    \\  br i1 %done, label %exit, label %next
    \\next:
    \\  %bit = and i64 %e, 1
    \\  %is_odd = icmp ne i64 %bit, 0
    \\  %m = call { i64, i1 } @llvm.smul.with.overflow.i64(i64 %acc, i64 %b)
    \\  %mul = extractvalue { i64, i1 } %m, 0
    \\  %m_ovf = extractvalue { i64, i1 } %m, 1
    \\  %acc2 = select i1 %is_odd, i64 %mul, i64 %acc
    \\  %used_ovf = and i1 %is_odd, %m_ovf
    \\  %sq = call { i64, i1 } @llvm.smul.with.overflow.i64(i64 %b, i64 %b)
    \\  %b2 = extractvalue { i64, i1 } %sq, 0
    \\  %sq_ovf = extractvalue { i64, i1 } %sq, 1
    \\  %e2 = lshr i64 %e, 1
    \\  %more = icmp ne i64 %e2, 0
    \\  %live_sq_ovf = and i1 %sq_ovf, %more
    \\  %ovf1 = or i1 %ovf, %used_ovf
    \\  %ovf2 = or i1 %ovf1, %live_sq_ovf
    \\  br label %loop
    \\exit:
    \\  %r0 = insertvalue { i64, i1 } undef, i64 %acc, 0
    \\  %r = insertvalue { i64, i1 } %r0, i1 %ovf, 1
    \\  ret { i64, i1 } %r
    \\}
    \\
;

/// `byte ** byte` by square and multiply over the exponent's bits, paired
/// with the overflow flag of the whole power. A squaring that overflows
/// counts only when a later bit uses it: the base is then at least 16, so any
/// later factor alone exceeds 255 and the flag is exact.
const byte_pow =
    \\
    \\define internal { i8, i1 } @doxa.byte.pow(i8 %base, i8 %exp) #0 {
    \\entry:
    \\  br label %loop
    \\loop:
    \\  %b = phi i8 [ %base, %entry ], [ %b2, %next ]
    \\  %e = phi i8 [ %exp, %entry ], [ %e2, %next ]
    \\  %acc = phi i8 [ 1, %entry ], [ %acc2, %next ]
    \\  %ovf = phi i1 [ false, %entry ], [ %ovf2, %next ]
    \\  %done = icmp eq i8 %e, 0
    \\  br i1 %done, label %exit, label %next
    \\next:
    \\  %odd = and i8 %e, 1
    \\  %is_odd = icmp ne i8 %odd, 0
    \\  %m = call { i8, i1 } @llvm.umul.with.overflow.i8(i8 %acc, i8 %b)
    \\  %mul = extractvalue { i8, i1 } %m, 0
    \\  %m_ovf = extractvalue { i8, i1 } %m, 1
    \\  %acc2 = select i1 %is_odd, i8 %mul, i8 %acc
    \\  %used_ovf = and i1 %is_odd, %m_ovf
    \\  %sq = call { i8, i1 } @llvm.umul.with.overflow.i8(i8 %b, i8 %b)
    \\  %b2 = extractvalue { i8, i1 } %sq, 0
    \\  %sq_ovf = extractvalue { i8, i1 } %sq, 1
    \\  %e2 = lshr i8 %e, 1
    \\  %more = icmp ne i8 %e2, 0
    \\  %live_sq_ovf = and i1 %sq_ovf, %more
    \\  %ovf1 = or i1 %ovf, %used_ovf
    \\  %ovf2 = or i1 %ovf1, %live_sq_ovf
    \\  br label %loop
    \\exit:
    \\  %r0 = insertvalue { i8, i1 } undef, i8 %acc, 0
    \\  %r = insertvalue { i8, i1 } %r0, i1 %ovf, 1
    \\  ret { i8, i1 } %r
    \\}
    \\
;
