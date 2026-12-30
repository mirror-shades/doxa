const std = @import("std");
const ir = @import("../../hir/register/ir.zig");
const rt = @import("../../../runtime/doxa_rt.zig");
const layout = @import("../layout.zig");
const boxes = @import("boxes.zig");
const FunctionEmitter = @import("../function.zig").FunctionEmitter;
const Error = @import("../function.zig").Error;
const HIRType = ir.HIRType;
const ValueId = ir.ValueId;

/// Give each pointer element of the fixed array at `buffer` its own copy of
/// `fill`, in `arena`. Structs with a descriptor and dynamic arrays are held
/// by pointer; a struct without `fill` starts zeroed.
/// Nested fixed arrays are inline, so the pointers of every dimension are one
/// contiguous run.
pub fn fillFixed(self: *FunctionEmitter, buffer: []const u8, arena: []const u8, ty: HIRType, fill: ?[]const u8) Error!void {
    var count: u64 = 1;
    var cursor = ty;
    while (cursor == .Array and cursor.Array.size != null) : (cursor = cursor.Array.element.*) count *= cursor.Array.size.?;
    switch (cursor) {
        .Struct => |id| {
            if (self.e.layout.isFlat(id)) return;
            const template = fill orelse try zeroedStruct(self, arena, id);
            try self.line("call void @doxa_fixed_structs_default(ptr {s}, ptr {s}, i64 {d}, ptr {s})", .{ arena, buffer, count, template });
        },
        .Array => if (fill) |template| {
            try self.line("call void @doxa_fixed_arrays_default(ptr {s}, ptr {s}, i64 {d}, ptr {s})", .{ arena, buffer, count, template });
        },
        else => if (fill != null) return self.e.faultf("fills a fixed array of {s}", .{@tagName(cursor)}),
    }
}

/// A zeroed struct in `arena`. A described struct comes from the runtime
/// behind its header (its descriptor and owning arena); a
/// descriptor-skipped one is its bare words.
pub fn zeroedStruct(self: *FunctionEmitter, arena: []const u8, id: ir.StructId) Error![]const u8 {
    if (!self.e.layout.skip_descriptor[id]) {
        return self.tmp("call ptr @doxa_struct_new(ptr {s}, ptr {s})", .{ arena, try self.e.structDesc(id) });
    }
    const bytes = @as(u64, @max(1, layout.structWords(self.e.layout.struct_fields[id]))) * 8;
    const object = try self.tmp("call ptr @doxa_scope_alloc(ptr {s}, i64 {d}, i64 8)", .{ arena, bytes });
    try self.line("call void @llvm.memset.p0.i64(ptr align 8 {s}, i8 0, i64 {d}, i1 false)", .{ object, bytes });
    return object;
}

// ── Structs ──

pub fn structType(self: *FunctionEmitter, id: ir.StructId) Error![]const u8 {
    return self.e.layout.structType(self.e.alloc, id);
}

pub fn fieldPtr(self: *FunctionEmitter, object: []const u8, id: ir.StructId, word: u32) Error![]const u8 {
    return self.tmp("getelementptr inbounds {s}, ptr {s}, i64 0, i64 {d}", .{ try structType(self, id), object, word });
}

pub fn structNew(self: *FunctionEmitter, inst: *const ir.Inst, arena: ValueId, fields: []const ValueId) Error!void {
    const id = self.f.typeOf(inst.result.?).doxa.Struct;
    const object = try newStruct(self, self.name(arena), id);
    self.names[@intFromEnum(inst.result.?)] = object;
    for (fields, self.e.layout.struct_fields[id], 0..) |v, t, i| {
        try storeField(self, object, self.name(arena), id, @intCast(i), t, self.name(v));
    }
}

/// A struct of `id` in `arena`, its fields still to be stored: what a struct
/// literal and a struct crossing from Zig (`calls.zigStruct`) both build.
pub fn newStruct(self: *FunctionEmitter, arena: []const u8, id: ir.StructId) Error![]const u8 {
    if (self.e.layout.skip_descriptor[id]) {
        const words = @max(1, layout.structWords(self.e.layout.struct_fields[id]));
        return self.tmp("call ptr @doxa_scope_alloc(ptr {s}, i64 {d}, i64 8)", .{ arena, words * 8 });
    }
    return self.tmp("call ptr @doxa_struct_new(ptr {s}, ptr {s})", .{ arena, try self.e.structDesc(id) });
}

/// A struct made in the frame (`frame.zig`).
pub fn frameNew(self: *FunctionEmitter, inst: *const ir.Inst, fields: []const ValueId) Error!void {
    const id = self.f.typeOf(inst.result.?).doxa.Struct;
    const object = try frameStruct(self, id);
    self.names[@intFromEnum(inst.result.?)] = object;
    for (fields, self.e.layout.struct_fields[id], 0..) |v, t, i| {
        try storeField(self, object, "null", id, @intCast(i), t, self.name(v));
    }
}

// A struct's words are copied one at a time. LLVM's `-O0` selection does not
// take a load or store of the whole aggregate, and gives up on the rest of the
// block at one, which can lose a debugger a parameter it should see.

/// A copy in the frame of the struct `operand`.
pub fn frameCopy(self: *FunctionEmitter, inst: *const ir.Inst, operand: ValueId) Error!void {
    const id = self.doxaOf(operand).Struct;
    const object = try frameStruct(self, id);
    self.names[@intFromEnum(inst.result.?)] = object;
    for (0..self.e.layout.structWordsOf(id)) |i| {
        const word = try self.tmp("load i64, ptr {s}", .{try fieldPtr(self, self.name(operand), id, @intCast(i))});
        try self.line("store i64 {s}, ptr {s}", .{ word, try fieldPtr(self, object, id, @intCast(i)) });
    }
}

/// The struct a call returned by value as `words`, in the frame.
pub fn frameResult(self: *FunctionEmitter, inst: *const ir.Inst, words: []const u8) Error!void {
    const id = self.doxaOf(inst.result.?).Struct;
    const object = try frameStruct(self, id);
    self.names[@intFromEnum(inst.result.?)] = object;
    for (0..self.e.layout.structWordsOf(id)) |i| {
        const word = try self.tmp("extractvalue {s} {s}, {d}", .{ try structType(self, id), words, i });
        try self.line("store i64 {s}, ptr {s}", .{ word, try fieldPtr(self, object, id, @intCast(i)) });
    }
}

/// The words of the struct `object`, to return it by value.
pub fn structWords(self: *FunctionEmitter, object: ValueId) Error![]const u8 {
    const id = self.doxaOf(object).Struct;
    var words: []const u8 = "undef";
    for (0..self.e.layout.structWordsOf(id)) |i| {
        const word = try self.tmp("load i64, ptr {s}", .{try fieldPtr(self, self.name(object), id, @intCast(i))});
        words = try self.tmp("insertvalue {s} {s}, i64 {s}, {d}", .{ try structType(self, id), words, word, i });
    }
    return words;
}

/// Storage in the frame for a struct of `id`. A described struct has its header
/// there too, for the runtime functions that read one; it names no arena.
fn frameStruct(self: *FunctionEmitter, id: ir.StructId) Error![]const u8 {
    if (self.e.layout.skip_descriptor[id]) return self.alloca(try structType(self, id));
    const block = try self.alloca(try std.fmt.allocPrint(self.e.alloc, "{{ ptr, ptr, {s} }}", .{try structType(self, id)}));
    const object = try self.temp();
    try self.entry.writer.print("  store ptr {s}, ptr {s}\n", .{ try self.e.structDesc(id), block });
    const scope = try self.temp();
    try self.entry.writer.print("  {s} = getelementptr inbounds i8, ptr {s}, i64 8\n  store ptr null, ptr {s}\n", .{ scope, block, scope });
    try self.entry.writer.print("  {s} = getelementptr inbounds i8, ptr {s}, i64 16\n", .{ object, block });
    return object;
}

/// Store `v` into field `index` of `object`, which lives in `scope`: a
/// string is copied there, a box is given a cell there.
pub fn storeField(self: *FunctionEmitter, object: []const u8, scope: []const u8, id: ir.StructId, index: u32, t: HIRType, v: []const u8) Error!void {
    const field_types = self.e.layout.struct_fields[id];
    const word = layout.fieldOffset(field_types, index);
    switch (t) {
        .String => {
            const s = try self.stringParts(v);
            try self.line("store ptr {s}, ptr {s}", .{ s.ptr, try fieldPtr(self, object, id, word) });
            try self.line("store i64 {s}, ptr {s}", .{ s.len, try fieldPtr(self, object, id, word + 1) });
        },
        .Union, .Group => {
            const cell = try self.tmp("call ptr @doxa_scope_alloc(ptr {s}, i64 24, i64 8)", .{scope});
            try self.line("store %DoxaValue {s}, ptr {s}", .{ v, cell });
            const bits = try self.tmp("ptrtoint ptr {s} to i64", .{cell});
            try self.line("store i64 {s}, ptr {s}", .{ bits, try fieldPtr(self, object, id, word) });
        },
        else => try self.line("store i64 {s}, ptr {s}", .{ try boxes.storageBits(self, v, t), try fieldPtr(self, object, id, word) }),
    }
}

pub fn fieldGet(self: *FunctionEmitter, inst: *const ir.Inst, object: ValueId, index: u32) Error!void {
    self.names[@intFromEnum(inst.result.?)] = try fieldValue(self, self.name(object), self.doxaOf(object).Struct, index);
}

/// The value of field `index` of `object`, a struct of `id`: what a field
/// read and a struct crossing into Zig (`calls.structLeafArgs`) both load.
pub fn fieldValue(self: *FunctionEmitter, object: []const u8, id: ir.StructId, index: u32) Error![]const u8 {
    const t = self.e.layout.struct_fields[id][index];
    const word = layout.fieldOffset(self.e.layout.struct_fields[id], index);
    switch (t) {
        .String => {
            const p = try self.tmp("load ptr, ptr {s}", .{try fieldPtr(self, object, id, word)});
            const l = try self.tmp("load i64, ptr {s}", .{try fieldPtr(self, object, id, word + 1)});
            return self.makeString(p, l);
        },
        .Union, .Group => {
            const bits = try self.tmp("load i64, ptr {s}", .{try fieldPtr(self, object, id, word)});
            const cell = try self.tmp("inttoptr i64 {s} to ptr", .{bits});
            return self.tmp("load %DoxaValue, ptr {s}", .{cell});
        },
        else => {
            const bits = try self.tmp("load i64, ptr {s}", .{try fieldPtr(self, object, id, word)});
            return boxes.fromBits(self, bits, t);
        },
    }
}

/// A field store after construction. The value is already placed in the
/// struct's arena. A union field keeps its cell, which no other struct has:
/// reading the field loads it and copying the struct makes another.
pub fn fieldSet(self: *FunctionEmitter, object: ValueId, index: u32, value: ValueId) Error!void {
    const id = self.doxaOf(object).Struct;
    const t = self.e.layout.struct_fields[id][index];
    const o = self.name(object);
    if (t == .Union or t == .Group) {
        const word = layout.fieldOffset(self.e.layout.struct_fields[id], index);
        const bits = try self.tmp("load i64, ptr {s}", .{try fieldPtr(self, o, id, word)});
        const cell = try self.tmp("inttoptr i64 {s} to ptr", .{bits});
        return self.line("store %DoxaValue {s}, ptr {s}", .{ self.name(value), cell });
    }
    try storeField(self, o, "null", id, index, t, self.name(value));
}
