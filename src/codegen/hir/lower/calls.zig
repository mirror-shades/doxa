//! Doxa and inline Zig calls, including loans of alias arguments.

const std = @import("std");
const ast = @import("../../../ast/ast.zig");
const errors = @import("../../../utils/errors.zig");
const ErrorCode = errors.ErrorCode;
const ErrorList = errors.ErrorList;
const module_graph = @import("../../../module/graph.zig");
const generator = @import("../generator.zig");
const ir = @import("../register/ir.zig");
const Lowering = generator.Lowering;
const Error = generator.Error;
const HIRType = ir.HIRType;
const ValueId = ir.ValueId;
const lower_expr = @import("../lower_expr.zig");
const structs = @import("structs.zig");
const places = @import("places.zig");

/// Call the Doxa function `id` with `args`, `@caller` included; its value, or
/// `nothing` for a function that returns none.
pub fn callDoxa(l: *Lowering, id: ir.FunctionId, args: []const ValueId) Error!ValueId {
    const ret = l.g.functionDecl(id).signature.ret;
    const op: ir.Op = .{ .call = .{ .callee = id, .args = try l.g.alloc.dupe(ValueId, args) } };
    if (ret == .Nothing) {
        try l.effect(op);
        return l.nothing();
    }
    return l.define(op, ret);
}

pub fn functionCall(l: *Lowering, e: *ast.Expr) Error!?ValueId {
    const call_data = e.data.FunctionCall;
    const resolution = l.g.resolutionOf(call_data.callee) orelse {
        l.g.report(call_data.callee.base.location(), ErrorCode.INTERNAL_ERROR, "call target was not resolved by analysis. This is a compiler bug, not an error in the program", .{});
        return ErrorList.UnsupportedFunctionCallType;
    };
    const v: ?ValueId, const ty: HIRType = switch (resolution) {
        .function => |symbol| blk: {
            const id = l.g.functionId(.{ .module = symbol.module, .name = symbol.name });
            break :blk .{ try doxaCall(l, id, null, call_data.arguments), l.g.functionDecl(id).signature.ret };
        },
        .static_method => |method| blk: {
            const id = try l.g.methodId(method);
            break :blk .{ try doxaCall(l, id, null, call_data.arguments), l.g.functionDecl(id).signature.ret };
        },
        .method => |method| blk: {
            const id = try l.g.methodId(method);
            break :blk .{ try doxaCall(l, id, call_data.callee.data.FieldAccess.object, call_data.arguments), l.g.functionDecl(id).signature.ret };
        },
        .zig_function => |symbol| blk: {
            const id = try l.g.zigId(symbol);
            break :blk .{ try zigCall(l, id, call_data.arguments), l.g.zigSignature(id).ret };
        },
        .namespace, .global, .type, .group_variant => return lower_expr.unexpected(l, e),
    };
    return try lower_expr.result(l, e, v orelse return null, ty);
}

/// A converted argument or borrowed element has no directly lendable slot.
/// Lend a temporary and write its value back after the call.
const MemberLoan = struct {
    ref: ValueId,
    target: *ast.Expr,
    box_type: HIRType,
};

fn doxaCall(l: *Lowering, id: ir.FunctionId, receiver: ?*ast.Expr, arguments: []const ast.CallArgument) Error!?ValueId {
    const decl = l.g.functionDecl(id);
    var args: std.ArrayListUnmanaged(ValueId) = .empty;
    var loans: std.ArrayListUnmanaged(MemberLoan) = .empty;
    var copied: std.ArrayListUnmanaged(struct { arg: usize, ty: HIRType }) = .empty;
    try args.append(l.g.alloc, try l.arena());
    // A method reaches the struct its receiver names once every argument is
    // evaluated, as a store does (`places.zig`).
    var place: ?places.Place = null;
    if (receiver) |r| {
        const values = try l.g.alloc.alloc(*const ast.Expr, arguments.len);
        for (arguments, values) |arg, *value| value.* = arg.expr;
        place = try places.find(l, r, decl.receiver.?, values) orelse return null;
        try args.append(l.g.alloc, place.?.before);
    }
    for (arguments, 0..) |arg, i| {
        const param_type = decl.param_types[i];
        if (!arg.is_alias and !decl.param_mutated[i]) {
            const source = if (arg.expr.data == .DefaultArgPlaceholder) decl.params[i].default_value else arg.expr;
            if (source) |s| if (l.mustCopy(s, param_type) and l.g.semantic.effects.copiesArgument(decl.type, arg.expr.base.id))
                try copied.append(l.g.alloc, .{ .arg = args.items.len, .ty = param_type });
        }
        if (arg.expr.data == .DefaultArgPlaceholder) {
            const default = decl.params[i].default_value orelse {
                l.g.report(arg.expr.base.location(), ErrorCode.NO_DEFAULT_VALUE_FOR_PARAMETER, "No default value for parameter {} in function '{s}'", .{ i, module_graph.displayName(decl.link_name) });
                return ErrorList.InvalidArgumentCount;
            };
            try args.append(l.g.alloc, try l.exprAs(default, param_type) orelse return null);
        } else if (arg.is_alias) {
            try lendArgument(l, arg.expr, param_type, &args, &loans);
        } else {
            try args.append(l.g.alloc, try valueArgument(l, arg.expr, param_type, arguments[i + 1 ..]) orelse return null);
        }
    }
    if (place) |p| args.items[1] = try p.now(l);
    // An argument the callee only reads, but the call can change through
    // storage it lends or a global, is copied once every argument is known
    // (`effects.hand`). The copy lives where the result does: a callee takes
    // each of its parameters to outlive what it returns.
    for (copied.items) |c| args.items[c.arg] = try l.define(.{ .clone = .{ .arena = args.items[0], .operand = args.items[c.arg] } }, c.ty);
    const v = try callDoxa(l, id, args.items);
    for (loans.items) |loan| {
        const lent = try l.readRef(loan.ref, loan.box_type);
        const target = try l.g.storeTarget(&loan.target.base);
        const member = try l.g.lowerType(target.slot);
        if (member.hasDynamicForm(loan.box_type)) {
            // A fixed array keeps its buffer: the elements are copied back.
            const fixed = try l.readStorage(target, loan.target.data.Variable.lexeme);
            // What the callee stored belongs where the fixed array lives.
            try l.effect(.{ .array_copy_to_fixed = .{ .fixed = fixed, .array = lent, .arena = try l.arenaOf(fixed), .mode = .write_back } });
            continue;
        }
        try l.writeStorage(target, loan.target.data.Variable.lexeme, try l.convert(lent, loan.box_type, member), false);
    }
    return v;
}

/// A by-value argument of type `to`. A struct read from storage, or a union
/// that may hold one, is copied when evaluating an argument in `later` could
/// write over it before the call.
fn valueArgument(l: *Lowering, e: *ast.Expr, to: HIRType, later: []const ast.CallArgument) Error!?ValueId {
    const ty = try l.g.typeOf(e);
    if (ty == .Array or !l.mustCopy(e, ty)) return l.exprAs(e, to);
    for (later) |arg| {
        if (try onlyReads(l, arg.expr)) continue;
        const v = try l.expr(e) orelse return null;
        return try l.convert(try l.place(try l.arena(), v, ty, true), ty, to);
    }
    return l.exprAs(e, to);
}

/// Whether evaluating `e` plainly writes no storage a struct can be read from.
fn onlyReads(l: *Lowering, e: *const ast.Expr) Error!bool {
    return switch (e.data) {
        .Literal, .Variable, .This, .EnumMember => true,
        .Grouping => |inner| if (inner) |x| onlyReads(l, x) else true,
        .FieldAccess => |fa| onlyReads(l, fa.object),
        .Index => |idx| try onlyReads(l, idx.array) and try onlyReads(l, idx.index),
        .Unary => |u| if (u.right) |x| onlyReads(l, x) else true,
        .Binary => |b| (if (b.left) |x| try onlyReads(l, x) else true) and (if (b.right) |x| try onlyReads(l, x) else true),
        .InterpolatedString => |template| for (template.parts) |part| {
            if (part == .Expression and !try onlyReads(l, part.Expression)) break false;
        } else true,
        .StructLiteral => |literal| for (literal.fields) |field| {
            if (!try onlyReads(l, field.value)) break false;
        } else true,
        .Array => |elements| for (elements) |element| {
            if (!try onlyReads(l, element)) break false;
        } else true,
        .FunctionCall => |c| {
            const id = switch (l.g.resolutionOf(c.callee) orelse return false) {
                .function => |symbol| l.g.functionId(.{ .module = symbol.module, .name = symbol.name }),
                .static_method => |method| try l.g.methodId(method),
                .method => |method| blk: {
                    if (!try onlyReads(l, c.callee.data.FieldAccess.object)) return false;
                    break :blk try l.g.methodId(method);
                },
                else => return false,
            };
            if (l.g.functionDecl(id).writes_shared) return false;
            for (c.arguments) |arg| if (!try onlyReads(l, arg.expr)) return false;
            return true;
        },
        else => false,
    };
}

/// Pass the variable `e` names as a `^` argument of type `param_type`: its
/// slot's address and arena, or a `^` parameter's own.
fn lendArgument(l: *Lowering, e: *ast.Expr, param_type: HIRType, args: *std.ArrayListUnmanaged(ValueId), loans: *std.ArrayListUnmanaged(MemberLoan)) Error!void {
    if (e.data != .Variable) {
        l.g.report(e.base.location(), ErrorCode.INVALID_ALIAS_ARGUMENT, "Alias argument must be a variable (e.g., ^myVar)", .{});
        return ErrorList.InvalidAliasArgument;
    }
    const target = try l.g.storeTarget(&e.base);
    const slot_type = try l.g.lowerType(target.slot);
    const element = !target.global and l.local(target.storage) == .element;
    if (!slot_type.eql(param_type) or element) {
        // A member lent to a union parameter, or a fixed array to a dynamic
        // one, goes through a converted temporary that is read back after;
        // so does an `each` element, which has no address of its own. The
        // temporary lives where the element does, the array's arena: what
        // the callee stores through it is placed there, and the write-back
        // keeps it as it is, no copy per call.
        const arena_value = if (element)
            try l.arenaOf((try l.expr(l.local(target.storage).element.at.data.Index.array)).?)
        else
            try l.arena();
        const slot = try l.b.addSlot(param_type, arena_value);
        const ref = try l.b.define(.{ .slot_addr = slot }, .{ .ref = param_type });
        const current = try l.readStorage(target, e.data.Variable.lexeme);
        const converted = try l.convert(current, slot_type, param_type);
        try l.writeRef(ref, param_type, try l.rehome(arena_value, converted, param_type));
        try args.append(l.g.alloc, ref);
        try args.append(l.g.alloc, arena_value);
        try loans.append(l.g.alloc, .{ .ref = ref, .target = e, .box_type = param_type });
        return;
    }
    if (target.global) {
        const id = try l.g.globalId(e.data.Variable.lexeme, slot_type, l.b.span);
        try args.append(l.g.alloc, try l.b.define(.{ .global_addr = .{ .global = id, .root = l.root } }, .{ .ref = slot_type }));
        try args.append(l.g.alloc, l.root);
        return;
    }
    switch (l.local(target.storage)) {
        .slot => |slot| {
            try args.append(l.g.alloc, try l.b.define(.{ .slot_addr = slot }, .{ .ref = slot_type }));
            try args.append(l.g.alloc, l.b.slots.items[@intFromEnum(slot)].arena.?);
        },
        .alias => |a| {
            try args.append(l.g.alloc, a.ref);
            try args.append(l.g.alloc, a.arena);
        },
        // Analysis records every local lent as `^` (`effects.lend`), and
        // `declareLocal` makes it a slot; an element went through a
        // temporary above.
        .ssa, .element => {
            l.g.reporter.reportInternal("'{s}' is lent as `^` but analysis did not record it as lent", .{e.data.Variable.lexeme}, @src());
            return ErrorList.TypeMismatch;
        },
    }
}

fn zigCall(l: *Lowering, id: ir.ZigFunctionId, arguments: []const ast.CallArgument) Error!?ValueId {
    const sig = l.g.zigSignature(id);
    var args: std.ArrayListUnmanaged(ValueId) = .empty;
    var first: usize = 0;
    if (sig.callerArena() != null) {
        try args.append(l.g.alloc, try l.arena());
        first = 1;
    }
    for (arguments, sig.params[first..], 1..) |arg, param, next| {
        try args.append(l.g.alloc, try valueArgument(l, arg.expr, param.doxa, arguments[next..]) orelse return null);
    }
    const op: ir.Op = .{ .call_zig = .{ .callee = id, .args = args.items } };
    if (sig.ret == .Nothing) {
        try l.effect(op);
        return try l.nothing();
    }
    return try l.define(op, sig.ret);
}
