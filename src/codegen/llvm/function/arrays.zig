const std = @import("std");
const ir = @import("../../hir/register/ir.zig");
const rt = @import("../../../runtime/doxa_rt.zig");
const alias = @import("../alias.zig");
const layout = @import("../layout.zig");
const boxes = @import("boxes.zig");
const structs = @import("structs.zig");
const copies = @import("copies.zig");
const FunctionEmitter = @import("../function.zig").FunctionEmitter;
const Error = @import("../function.zig").Error;
const ValueId = ir.ValueId;

// ── Arrays ──

pub fn arrayLen(self: *FunctionEmitter, array: []const u8) Error![]const u8 {
    const slot = try self.tmp("getelementptr inbounds %ArrayHeader, ptr {s}, i32 0, i32 1", .{array});
    return self.tmp("load i64, ptr {s}" ++ alias.header, .{slot});
}

pub fn arrayNew(self: *FunctionEmitter, inst: *const ir.Inst, arena: ValueId, length: ?ValueId, fill: ?ValueId) Error!void {
    const ty = self.f.typeOf(inst.result.?).doxa;
    const element = ty.Array.element.*;
    if (ty.Array.size != null) {
        // A fixed array is a flat buffer in its arena, zeroed, then filled
        // where an element is a pointer.
        const bytes = layout.fixedBytes(&self.e.layout, ty);
        try self.def(inst, "call ptr @doxa_scope_alloc(ptr {s}, i64 {d}, i64 8)", .{ self.name(arena), bytes });
        try self.line("call void @llvm.memset.p0.i64(ptr align 8 {s}, i8 0, i64 {d}, i1 false)", .{ self.name(inst.result.?), bytes });
        try structs.fillFixed(self, self.name(inst.result.?), self.name(arena), ty, if (fill) |f| self.name(f) else null);
        return;
    }
    try self.def(inst, "call ptr @doxa_array_new(ptr {s}, i64 {d}, i64 {d}, i64 {s})", .{
        self.name(arena), layout.elementSize(element), layout.elementTag(element), self.name(length.?),
    });
    const words = self.e.layout.skippedWords(element);
    if (words != 0) try self.line("call void @doxa_array_set_elem_words(ptr {s}, i64 {d})", .{ self.name(inst.result.?), words });
}

pub fn arrayFromFixed(self: *FunctionEmitter, inst: *const ir.Inst, arena: ValueId, operand: ValueId) Error!void {
    const from = self.doxaOf(operand);
    // Dimensions, outermost first, and the innermost element.
    var sizes: std.ArrayListUnmanaged(u64) = .empty;
    var cursor = from;
    while (cursor == .Array and cursor.Array.size != null) : (cursor = cursor.Array.element.*) {
        try sizes.append(self.e.alloc, cursor.Array.size.?);
    }
    const element = cursor;
    if (element == .Struct and self.e.layout.isFlat(element.Struct)) {
        if (sizes.items.len != 1) return self.e.faultf("converts a nested fixed array of flat structs", .{});
        try self.def(inst, "call ptr @doxa_array_from_fixed_structs(ptr {s}, ptr {s}, i64 {d}, i64 {d})", .{
            self.name(arena), self.name(operand), sizes.items[0], self.e.layout.structWordsOf(element.Struct),
        });
        return;
    }
    const dims = try self.alloca(try std.fmt.allocPrint(self.e.alloc, "[{d} x i64]", .{sizes.items.len}));
    for (sizes.items, 0..) |n, i| {
        const at = try self.tmp("getelementptr inbounds [{d} x i64], ptr {s}, i64 0, i64 {d}", .{ sizes.items.len, dims, i });
        try self.line("store i64 {d}, ptr {s}", .{ n, at });
    }
    try self.def(inst, "call ptr @doxa_array_from_fixed(ptr {s}, ptr {s}, ptr {s}, i64 {d}, i64 {d}, i64 {d})", .{
        self.name(arena), self.name(operand), dims, sizes.items.len, layout.elementSize(element), layout.elementTag(element),
    });
}

/// Copy into fixed storage, checking each dimension's length: a conversion
/// faults as a length mismatch, a loan's write-back as a length the callee
/// changed.
pub fn arrayCopyToFixed(self: *FunctionEmitter, fixed: ValueId, array: ValueId, arena: ValueId, exact: bool) Error!void {
    const t = self.doxaOf(fixed);
    var sizes: std.ArrayListUnmanaged(u64) = .empty;
    var element = t;
    while (element == .Array and element.Array.size != null) : (element = element.Array.element.*) {
        try sizes.append(self.e.alloc, element.Array.size.?);
    }
    const dims = try self.alloca(try std.fmt.allocPrint(self.e.alloc, "[{d} x i64]", .{sizes.items.len}));
    for (sizes.items, 0..) |n, i| {
        const at = try self.tmp("getelementptr inbounds [{d} x i64], ptr {s}, i64 0, i64 {d}", .{ sizes.items.len, dims, i });
        try self.line("store i64 {d}, ptr {s}", .{ n, at });
    }
    const site = try self.e.faultSite(if (exact) .array_length_mismatch else .loan_length_changed, self.span);
    try self.line("call void @doxa_array_copy_to_fixed(ptr {s}, ptr {s}, ptr {s}, i64 {d}, i64 {d}, i64 {d}, ptr {s})", .{
        self.name(array), self.name(fixed), dims, sizes.items.len, layout.fixedElementBytes(&self.e.layout, element), self.e.layout.skippedWords(element), site,
    });
    if (copies.holdsHeap(&self.e.layout, t)) try copies.deepenFixed(self, self.name(fixed), t, self.name(arena));
}

/// The address of element `index` of `array`.
/// Which indexes a bounds check admits: an element's, `0 <= i < length`,
/// or an insertion point's, `0 <= i <= length`. `last` is the element
/// `@pop` takes, `length - 1`: outside only an empty string.
pub const Bound = enum { element, insertion, last };

/// Fault unless `index` is in bounds for `length` (`fixed`, when the
/// length is a constant). One unsigned compare also rejects a negative
/// index. Out-of-bounds access is defined in every mode
/// (`docs/performance.md`); the check is dropped only where the ranges
/// prove the index in bounds.
pub fn boundsCheck(self: *FunctionEmitter, index: ValueId, length: []const u8, fixed: ?u64, bound: Bound) Error!void {
    const r = self.range(index);
    if (fixed) |n| {
        const limit: i64 = @intCast(if (bound == .insertion) n + 1 else n);
        if (r.lo >= 0 and r.hi < limit) return;
    }
    const i = self.name(index);
    const out = try self.tmp("icmp {s} i64 {s}, {s}", .{ if (bound == .insertion) "ugt" else "uge", i, length });
    const fault_label = try self.split("oob.fault");
    const cont = try self.split("oob.cont");
    try self.line("br i1 {s}, label %{s}, label %{s}", .{ out, fault_label, cont });
    try self.enter(fault_label);
    try self.fault(if (bound == .last) .pop_empty_string else .index_out_of_bounds, null, i, length);
    try self.enter(cont);
}

/// Fault as `kind` unless the `length` elements from `start` lie in a
/// collection of `total`. Compared unsigned, so a negative `start` or
/// `length` is too great; the room left after `start` cannot overflow where
/// the first compare lets it matter. The index reported is the first outside:
/// `start`, or where the range ends.
pub fn rangeCheck(self: *FunctionEmitter, start: []const u8, length: []const u8, total: []const u8, kind: rt.FaultKind) Error!void {
    const outside = try self.tmp("icmp ugt i64 {s}, {s}", .{ start, total });
    const room = try self.tmp("sub i64 {s}, {s}", .{ total, start });
    const long = try self.tmp("icmp ugt i64 {s}, {s}", .{ length, room });
    const bad = try self.tmp("or i1 {s}, {s}", .{ outside, long });
    const fault_label = try self.split("range.fault");
    const cont = try self.split("range.cont");
    try self.line("br i1 {s}, label %{s}, label %{s}", .{ bad, fault_label, cont });
    try self.enter(fault_label);
    const end = try self.tmp("call i64 @llvm.sadd.sat.i64(i64 {s}, i64 {s})", .{ start, length });
    const index = try self.tmp("select i1 {s}, i64 {s}, i64 {s}", .{ outside, start, end });
    try self.fault(kind, null, index, total);
    try self.enter(cont);
}

/// The bounds check of an element access to `array` at `index`, unless this
/// block has made it already and nothing since could shorten the array: the
/// write of `a[i] += v` relies on its read's.
pub fn elementCheck(self: *FunctionEmitter, array: ValueId, index: ValueId) Error!void {
    if ((try self.checked.getOrPut(self.e.alloc, .{ .array = array, .index = index })).found_existing) return;
    const t = self.doxaOf(array);
    if (t.Array.size) |n| {
        return boundsCheck(self, index, try std.fmt.allocPrint(self.e.alloc, "{d}", .{n}), n, .element);
    }
    return boundsCheck(self, index, try arrayLen(self, self.name(array)), null, .element);
}

pub fn elementPtr(self: *FunctionEmitter, array: ValueId, index: []const u8) Error![]const u8 {
    const t = self.doxaOf(array);
    if (t.Array.size != null) {
        return self.tmp("getelementptr inbounds {s}, ptr {s}, i64 0, i64 {s}", .{ try layout.fixedStorageType(self.e.alloc, &self.e.layout, t), self.name(array), index });
    }
    const data_slot = try self.tmp("getelementptr inbounds %ArrayHeader, ptr {s}, i32 0, i32 0", .{self.name(array)});
    const data = try self.tmp("load ptr, ptr {s}" ++ alias.header, .{data_slot});
    return self.tmp("getelementptr inbounds {s}, ptr {s}, i64 {s}", .{ layout.elementStorageType(t.Array.element.*), data, index });
}

/// The address is computed in the IR, behind an in-IR bounds check, so
/// LLVM can hoist, unroll and vectorize the loop.
pub fn arrayGet(self: *FunctionEmitter, inst: *const ir.Inst, array: ValueId, index: ValueId) Error!void {
    try elementCheck(self, array, index);
    try loadElement(self, inst, array, self.name(index));
}

/// Define `inst`'s result as element `index` of `array`, which holds it.
fn loadElement(self: *FunctionEmitter, inst: *const ir.Inst, array: ValueId, index: []const u8) Error!void {
    const t = self.doxaOf(array);
    const element = t.Array.element.*;
    // A nothing[] still checks the index, but has no element address.
    if (element == .Nothing) {
        self.names[@intFromEnum(inst.result.?)] = "0";
        return;
    }
    const at = try elementPtr(self, array, index);
    const fixed = t.Array.size != null;
    // An inline element — a nested fixed array, a flat struct — is its
    // address.
    if (fixed and ((element == .Array and element.Array.size != null) or (element == .Struct and self.e.layout.isFlat(element.Struct)))) {
        self.names[@intFromEnum(inst.result.?)] = at;
        return;
    }
    switch (element) {
        .Tetra => {
            const byte = try self.tmp("load i8, ptr {s}" ++ alias.element, .{at});
            try self.def(inst, "trunc i8 {s} to i2", .{byte});
        },
        else => try self.def(inst, "load {s}, ptr {s}" ++ alias.element, .{ layout.elementStorageType(element), at }),
    }
}

/// Stored in the IR behind the same check as a read: the element exists, so
/// the array need not grow, and a heap value is already in its arena. An
/// `in_bounds` store needs no check.
pub fn arraySet(self: *FunctionEmitter, array: ValueId, index: ValueId, value: ValueId, in_bounds: bool) Error!void {
    if (!in_bounds) try elementCheck(self, array, index);
    try storeElement(self, array, self.name(index), value);
}

/// Store `value` as element `index` of `array`, whose buffer holds it.
fn storeElement(self: *FunctionEmitter, array: ValueId, index: []const u8, value: ValueId) Error!void {
    const t = self.doxaOf(array);
    const fixed = t.Array.size != null;
    const element = t.Array.element.*;
    if (element == .Nothing) return;
    const at = try elementPtr(self, array, index);
    const v = self.name(value);
    if (fixed and element == .Array and element.Array.size != null) {
        try self.line("call void @llvm.memcpy.p0.p0.i64(ptr {s}, ptr {s}, i64 {d}, i1 false)", .{ at, v, layout.fixedBytes(&self.e.layout, element) });
    } else if (fixed and element == .Struct and self.e.layout.isFlat(element.Struct)) {
        try self.line("call void @llvm.memcpy.p0.p0.i64(ptr {s}, ptr {s}, i64 {d}, i1 false)", .{ at, v, @as(u64, self.e.layout.structWordsOf(element.Struct)) * 8 });
    } else switch (element) {
        .Tetra => try self.line("store i8 {s}, ptr {s}" ++ alias.element, .{ try self.tmp("zext i2 {s} to i8", .{v}), at }),
        else => try self.line("store {s} {s}, ptr {s}" ++ alias.element, .{ layout.elementStorageType(element), v, at }),
    }
}

/// `@push`: stored in the IR while the array's buffer has room for one more,
/// and through the runtime when it must grow.
pub fn arrayPush(self: *FunctionEmitter, array: ValueId, value: ValueId) Error!void {
    const a = self.name(array);
    const len = try arrayLen(self, a);
    const cap_slot = try self.tmp("getelementptr inbounds %ArrayHeader, ptr {s}, i32 0, i32 2", .{a});
    const cap = try self.tmp("load i64, ptr {s}" ++ alias.header, .{cap_slot});
    const room = try self.tmp("icmp ult i64 {s}, {s}", .{ len, cap });
    const store = try self.split("push.store");
    const grow = try self.split("push.grow");
    const done = try self.split("push.done");
    try self.line("br i1 {s}, label %{s}, label %{s}", .{ room, store, grow });
    try self.enter(store);
    try storeElement(self, array, len, value);
    try setArrayLen(self, a, try self.tmp("add i64 {s}, 1", .{len}));
    try self.line("br label %{s}", .{done});
    try self.enter(grow);
    try arrayGrow(self, a, len, value);
    try self.line("br label %{s}", .{done});
    try self.enter(done);
}

/// Append `value` at `index`, the array's length, through the runtime, which
/// grows the array. A heap value is already in the array's arena.
fn arrayGrow(self: *FunctionEmitter, array: []const u8, index: []const u8, value: ValueId) Error!void {
    const element = self.doxaOf(value);
    const v = self.name(value);
    switch (element) {
        .String => {
            const s = try self.stringParts(v);
            try self.line("call void @doxa_array_set_str(ptr {s}, i64 {s}, ptr {s}, i64 {s})", .{ array, index, s.ptr, s.len });
        },
        .Union, .Group => try self.line("call void @doxa_array_set_value(ptr {s}, i64 {s}, ptr {s})", .{ array, index, try self.spillValue(v) }),
        else => try self.line("call void @doxa_array_set_i64(ptr {s}, i64 {s}, i64 {s})", .{ array, index, try boxes.storageBits(self, v, element) }),
    }
}

pub fn arrayPop(self: *FunctionEmitter, inst: *const ir.Inst, operand: ValueId) Error!void {
    const array = self.name(operand);
    const len = try arrayLen(self, array);
    const empty = try self.tmp("icmp eq i64 {s}, 0", .{len});
    const fault_label = try self.split("pop.fault");
    const cont = try self.split("pop.cont");
    try self.line("br i1 {s}, label %{s}, label %{s}", .{ empty, fault_label, cont });
    try self.enter(fault_label);
    try self.fault(.pop_empty, null, "0", "0");
    try self.enter(cont);
    const last = try self.tmp("sub i64 {s}, 1", .{len});
    try loadElement(self, inst, operand, last);
    try setArrayLen(self, array, last);
}

/// A shorter array keeps its buffer: only its length says what it holds.
pub fn setArrayLen(self: *FunctionEmitter, array: []const u8, len: []const u8) Error!void {
    const slot = try self.tmp("getelementptr inbounds %ArrayHeader, ptr {s}, i32 0, i32 1", .{array});
    try self.line("store i64 {s}, ptr {s}" ++ alias.header, .{ len, slot });
}

pub fn arrayRemove(self: *FunctionEmitter, inst: *const ir.Inst, array: ValueId, index: ValueId) Error!void {
    try boundsCheck(self, index, try arrayLen(self, self.name(array)), null, .element);
    try loadElement(self, inst, array, self.name(index));
    try self.line("call void @doxa_array_close_gap(ptr {s}, i64 {s})", .{ self.name(array), self.name(index) });
}

/// `@pack` of a fresh `byte[]`, which nothing else holds: its own bytes, now a
/// string's, never written again (`plan/strings.md`, Phase 4).
pub fn bytesView(self: *FunctionEmitter, inst: *const ir.Inst, bytes: ValueId) Error!void {
    const array = self.name(bytes);
    const slot = try self.tmp("getelementptr inbounds %ArrayHeader, ptr {s}, i32 0, i32 0", .{array});
    const data = try self.tmp("load ptr, ptr {s}" ++ alias.header, .{slot});
    try self.defString(inst, try self.makeString(data, try arrayLen(self, array)));
}

pub fn arrayInsert(self: *FunctionEmitter, array: ValueId, index: ValueId, value: ValueId) Error!void {
    try boundsCheck(self, index, try arrayLen(self, self.name(array)), null, .insertion);
    try self.line("call void @doxa_array_open_gap(ptr {s}, i64 {s})", .{ self.name(array), self.name(index) });
    try storeElement(self, array, self.name(index), value);
}
