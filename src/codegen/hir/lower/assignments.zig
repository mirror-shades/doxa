//! Storage updates, compound assignment and in-place string appends.

const ast = @import("../../../ast/ast.zig");
const generator = @import("../generator.zig");
const lower_control = @import("../lower_control.zig");
const ir = @import("../register/ir.zig");
const Lowering = generator.Lowering;
const StoreTarget = @import("../../../analysis/semantic/semantic.zig").StoreTarget;
const Error = generator.Error;
const HIRType = ir.HIRType;
const ValueId = ir.ValueId;
const lower_expr = @import("../lower_expr.zig");
const strings = @import("strings.zig");
const structs = @import("structs.zig");
const overwrite = @import("overwrite.zig");
const patterns = @import("patterns.zig");
const places = @import("places.zig");

pub fn assignment(l: *Lowering, e: *ast.Expr) Error!?ValueId {
    const assign = e.data.Assignment;
    const target = try l.g.storeTarget(&e.base);
    const slot_type = try l.g.lowerType(target.slot);
    if (leadingRead(l, target, assign.value.?)) |lead| if (try l.bufferOf(target, assign.name.lexeme)) |buffer| {
        // `s is s + a` or `s is "{s}a"`: `s` is read first, as before, then
        // what follows it, then appended.
        const from = try lower_expr.readName(l, lead.read) orelse return null;
        var parts: strings.Parts = .empty;
        defer parts.deinit(l.g.alloc);
        const complete = switch (lead.rest) {
            .sum => |chain| try strings.sumParts(l, chain, true, &parts),
            .text => |rest| try strings.templateParts(l, rest, &parts),
        };
        if (!complete) return null;
        try appendParts(l, buffer, from, parts.items);
        const now = try l.define(.{ .str_view = .{ .buffer = buffer.ref } }, .String);
        return try lower_expr.result(l, e, now, slot_type);
    };
    if (slot_type == .Struct) if (try l.homeOf(target)) |home| {
        const parts = try overwrite.partsOf(l, assign.value.?, slot_type, home) orelse return null;
        try overwrite.write(l, try l.readStorage(target, assign.name.lexeme), slot_type, parts);
        return try lower_expr.result(l, e, try l.readStorage(target, assign.name.lexeme), slot_type);
    };
    // A string stored into a variable is built in the variable's arena.
    const v = if (try l.bufferOf(target, assign.name.lexeme)) |buffer|
        try l.placedAs(assign.value.?, slot_type, buffer.arena) orelse return null
    else
        try l.exprAs(assign.value.?, slot_type) orelse return null;
    try l.writeStorage(target, assign.name.lexeme, v, l.mustCopy(assign.value.?, slot_type));
    return try lower_expr.result(l, e, v, slot_type);
}

/// Append `parts` to `buffer`, which held `from` when it was read.
pub fn appendParts(l: *Lowering, buffer: Lowering.Buffer, from: ValueId, parts: []const ValueId) Error!void {
    if (parts.len == 0) return;
    try l.effect(.{ .str_append = .{ .buffer = buffer.ref, .arena = buffer.arena, .from = from, .parts = try l.g.alloc.dupe(ValueId, parts) } });
}

/// A string value that begins by reading the variable it is stored into:
/// `s + a + …`, or a template whose first piece is `{s}`. `read` is that
/// read; `rest`, what follows it.
const LeadingRead = struct {
    read: *ast.Expr,
    rest: union(enum) {
        /// The `+` chain whose leftmost operand is `read`.
        sum: *ast.Expr,
        /// The template's parts after `{s}`.
        text: []const ast.FormatPart,
    },
};

/// `value`'s leading read of `target`'s storage, or null when it has none.
fn leadingRead(l: *Lowering, target: StoreTarget, value: *ast.Expr) ?LeadingRead {
    switch (value.data) {
        .Binary => {
            var leftmost = value;
            while (strings.isStringSum(l, leftmost)) leftmost = leftmost.data.Binary.left.?;
            if (leftmost == value or !readsTarget(l, target, leftmost)) return null;
            return .{ .read = leftmost, .rest = .{ .sum = value } };
        },
        .InterpolatedString => |template| {
            var first: usize = 0;
            while (first < template.parts.len and template.parts[first] == .String and template.parts[first].String.len == 0) first += 1;
            if (first == template.parts.len or template.parts[first] != .Expression) return null;
            const read = template.parts[first].Expression;
            if (!readsTarget(l, target, read)) return null;
            return .{ .read = read, .rest = .{ .text = template.parts[first + 1 ..] } };
        },
        else => return null,
    }
}

/// Whether `e` is a plain read of `target`'s storage.
fn readsTarget(l: *Lowering, target: StoreTarget, e: *ast.Expr) bool {
    if (e.data != .Variable) return false;
    const read = l.g.storeTarget(&e.base) catch return false;
    return read.global == target.global and read.storage == target.storage;
}

/// A read-modify-write reads its destination before its other operands, and
/// writes the one its path names after them (`places.zig`). Keep the place and
/// index, never a pointer into resizable array data.
const Mutation = struct {
    current: ValueId,
    slot: HIRType,
    /// The fixed array the stored value must be, where the slot is an array
    /// field, or a row of one, written with a length.
    fixed: ?HIRType = null,
    dest: union(enum) {
        variable: struct { target: StoreTarget, name: []const u8 },
        element: struct { array: places.Place, index: ValueId },
        field: struct { object: places.Place, index: u32 },
        temporary,
    },

    pub fn buffer(self: Mutation, l: *Lowering) Error!?Lowering.Buffer {
        if (self.dest != .variable) return null;
        const v = self.dest.variable;
        return l.bufferOf(v.target, v.name);
    }

    pub fn write(self: Mutation, l: *Lowering, value: ValueId) Error!void {
        var v = try l.convert(value, l.b.values.items[@intFromEnum(value)].ty.doxa, self.slot);
        if (self.fixed) |fixed| v = try l.convert(try l.convert(v, self.slot, fixed), fixed, self.slot);
        switch (self.dest) {
            .variable => |var_ref| try l.writeStorage(var_ref.target, var_ref.name, v, false),
            .element => |el| {
                const array = try el.array.now(l);
                const placed = try l.placeIn(array, v, self.slot, false);
                try l.effect(.{ .array_set = .{ .array = array, .index = el.index, .value = placed } });
            },
            .field => |f| {
                const object = try f.object.now(l);
                const placed = try l.placeIn(object, v, self.slot, false);
                try l.effect(.{ .field_set = .{ .object = object, .index = f.index, .value = placed } });
            },
            .temporary => {},
        }
    }
};

fn fixedSlot(l: *Lowering, ty: HIRType, info: ?*const ast.TypeInfo) Error!?HIRType {
    const fixed = try lower_control.writtenForm(l, ty, info orelse return null);
    return if (fixed.eql(ty)) null else fixed;
}

/// `target`, to be written once `operands` are evaluated.
pub fn mutation(l: *Lowering, target: *ast.Expr, operands: []const *const ast.Expr) Error!?Mutation {
    const saved = try l.enter(target.base.location());
    defer l.leave(saved);
    const ty = try l.g.typeOf(target);
    switch (target.data) {
        .Grouping => |inner| if (inner) |e| return mutation(l, e, operands),
        .Variable => |name| {
            const store = try l.g.storeTarget(&target.base);
            return .{
                .current = try lower_expr.readName(l, target) orelse return null,
                .slot = try l.g.lowerType(store.slot),
                .dest = .{ .variable = .{ .target = store, .name = name.lexeme } },
            };
        },
        .Index => |idx| {
            const container_type = try l.g.typeOf(idx.array);
            if (container_type == .Array) {
                const element = container_type.Array.element.*;
                const array = try places.find(l, idx.array, null, operands) orelse return null;
                const i = try l.exprAs(idx.index, .Int) orelse return null;
                const current = try l.define(.{ .array_get = .{ .array = array.before, .index = i } }, element);
                return .{
                    .current = try l.convert(current, element, ty),
                    .slot = element,
                    .fixed = try fixedSlot(l, element, (try l.g.typeInfoOf(idx.array)).array_type),
                    .dest = .{ .element = .{ .array = array, .index = i } },
                };
            }
        },
        .FieldAccess => |fa| {
            const field = try structs.fieldSlot(l, fa.object, fa.field);
            const object = try places.find(l, fa.object, field.struct_id, operands) orelse return null;
            const current = try l.define(.{ .field_get = .{ .object = object.before, .index = field.index } }, field.ty);
            return .{
                .current = try patterns.readNarrowed(l, current, field.ty, ty, try l.g.typeInfoOf(target)),
                .slot = field.ty,
                .fixed = try fixedSlot(l, field.ty, field.info),
                .dest = .{ .field = .{ .object = object, .index = field.index } },
            };
        },
        else => {},
    }
    // A string expression such as @pop("abc") has no storage to update.
    return .{ .current = try l.expr(target) orelse return null, .slot = ty, .dest = .temporary };
}

pub fn compoundAssign(l: *Lowering, e: *ast.Expr) Error!?ValueId {
    const compound = e.data.CompoundAssign;
    const target = try mutation(l, compound.target, &.{compound.operation}) orelse return null;
    try l.held.put(l.g.alloc, e.base.id, target.current);
    if (heldSum(compound.operation, e.base.id)) |added| if (try target.buffer(l)) |buffer| {
        const tail = try l.exprAs(added, .String) orelse return null;
        try appendParts(l, buffer, target.current, &.{tail});
        return try l.nothing();
    };
    try target.write(l, try l.exprAs(compound.operation, target.slot) orelse return null);
    return try l.nothing();
}

/// The right operand of `operation` when it is `+` of the current value its
/// owner `owner` holds: what `s += t` adds.
fn heldSum(operation: *ast.Expr, owner: ast.NodeId) ?*ast.Expr {
    if (operation.data != .Binary) return null;
    const bin = operation.data.Binary;
    if (bin.operator.type != .PLUS) return null;
    const left = bin.left orelse return null;
    if (left.data != .Held or left.data.Held != owner) return null;
    return bin.right;
}
