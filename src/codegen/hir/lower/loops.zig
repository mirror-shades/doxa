//! Loop control flow, iteration arenas and quantifiers.

const ast = @import("../../../ast/ast.zig");
const generator = @import("../generator.zig");
const lower_control = @import("../lower_control.zig");
const ir = @import("../register/ir.zig");
const Lowering = generator.Lowering;
const Error = generator.Error;
const ValueId = ir.ValueId;

/// A loop opens an arena for its own state and, inside it, one for its body,
/// reset at the start of every iteration and again before the step. The
/// condition-false exit and every `break` close both.
pub fn loop(l: *Lowering, e: *ast.Expr) Error!?ValueId {
    const lp = e.data.Loop;
    const outer_depth = l.arenas.items.len;
    const state = try l.b.define(.{ .scope_enter = .{ .parent = try l.arena() } }, .arena);
    try l.pushArena(state, .owned);
    defer l.arenas.shrinkRetainingCapacity(outer_depth);

    if (lp.var_decl) |init| {
        if (!try lower_control.statement(l, init.*)) return null;
    }
    // What the loop iterates, once, in its own arena.
    if (lp.over) |over| try l.held.put(l.g.alloc, e.base.id, try l.expr(over) orelse return null);
    const body_arena = try l.b.define(.{ .scope_enter = .{ .parent = state } }, .arena);
    try l.pushArena(body_arena, .owned);
    const body_var = l.innermostArenaVar();

    const header = try l.b.createBlock();
    const body = try l.b.createBlock();
    const latch = try l.b.createBlock();
    const exit = try l.b.createBlock();
    try l.b.jump(.{ .block = header });

    // The header, the body and the step run every iteration.
    const outer_loop = try l.b.enterLoop(body_arena);
    l.b.switchTo(header);
    const c = if (lp.condition) |condition| try l.cond(condition) else try l.b.define(.{ .tetra_holds = .{ .operand = try l.constant(.{ .tetra = .true }, .Tetra) } }, .cond);
    if (c) |go| try l.b.branch(go, .{ .block = body }, .{ .block = exit });
    try l.b.seal(body);

    l.b.switchTo(body);
    if (!l.b.isDead(body)) {
        try l.b.defVar(body_var, try l.b.define(.{ .scope_reset = .{ .arena = try l.b.useVar(body_var) } }, .arena));
        try l.loops.append(l.g.alloc, .{
            .break_block = exit,
            .continue_block = latch,
            .arena_depth = l.arenas.items.len,
            .defer_depth = l.defers.items.len,
        });
        const reached = switch (lp.body.data) {
            .Block => try lower_control.blockBody(l, lp.body, false),
            else => try lower_control.effect(l, lp.body),
        };
        _ = l.loops.pop();
        if (reached != null) try l.b.jump(.{ .block = latch });
    }

    try l.b.seal(latch);
    l.b.switchTo(latch);
    if (!l.b.isDead(latch)) {
        try l.b.defVar(body_var, try l.b.define(.{ .scope_reset = .{ .arena = try l.b.useVar(body_var) } }, .arena));
        if (lp.range) {
            const bounds = lp.condition.?.data.Binary;
            const at = (try l.exprAs(bounds.left.?, .Int)).?;
            const last = (try l.exprAs(bounds.right.?, .Int)).?;
            const below = try l.b.define(.{ .cmp = .{ .op = .Lt, .lhs = at, .rhs = last } }, .cond);
            const step = try l.b.createBlock();
            try l.b.branch(below, .{ .block = step }, .{ .block = exit });
            try l.b.seal(step);
            l.b.switchTo(step);
        }
        const stepped = if (lp.step) |step| try lower_control.effect(l, step) else try l.nothing();
        if (stepped != null) try l.b.jump(.{ .block = header });
    }
    try l.b.seal(header);
    l.b.leaveLoop(outer_loop);

    try l.b.seal(exit);
    if (l.b.isDead(exit)) return null;
    l.b.switchTo(exit);
    try l.exitArenas(outer_depth);
    return try l.nothing();
}

pub const Quantifier = enum { exists, forall };

/// `exists x in a : p` / `forall x in a : p`: a loop over `a` binding each
/// element to `x`. `exists` is `true` at the first element `p` holds for and
/// `false` after the last; `forall` is `false` at the first it does not and
/// `true` after the last.
pub fn quantifier(l: *Lowering, variable: ast.Token, array: *ast.Expr, condition: *ast.Expr, storage: ?u32, kind: Quantifier) Error!?ValueId {
    const array_type = try l.g.typeOf(array);
    const element = array_type.Array.element.*;
    const items = try l.expr(array) orelse return null;
    const count = try l.define(.{ .array_len = .{ .operand = items } }, .Int);
    const index = try l.b.declareVar(.of(.Int));
    try l.b.defVar(index, try l.constant(.{ .int = 0 }, .Int));

    const header = try l.b.createBlock();
    const body = try l.b.createBlock();
    const next = try l.b.createBlock();
    const done = try l.b.createBlock();
    const answer = try l.b.blockParam(done, .of(.Tetra));
    const exhausted = try l.constant(.{ .tetra = if (kind == .exists) .false else .true }, .Tetra);
    const decided = try l.constant(.{ .tetra = if (kind == .exists) .true else .false }, .Tetra);
    try l.b.jump(.{ .block = header });

    const outer_loop = try l.b.enterLoop(null);
    l.b.switchTo(header);
    const i = try l.b.useVar(index);
    const more = try l.b.define(.{ .cmp = .{ .op = .Lt, .lhs = i, .rhs = count } }, .cond);
    try l.b.branch(more, .{ .block = body }, .{ .block = done, .args = &.{exhausted} });
    try l.b.seal(body);

    l.b.switchTo(body);
    const item = try l.define(.{ .array_get = .{ .array = items, .index = i } }, element);
    if (storage) |s| try l.declareLocal(s, variable.lexeme, element, item, 0, false);
    if (try l.cond(condition)) |holds| {
        if (kind == .exists) {
            try l.b.branch(holds, .{ .block = done, .args = &.{decided} }, .{ .block = next });
        } else {
            try l.b.branch(holds, .{ .block = next }, .{ .block = done, .args = &.{decided} });
        }
    }
    try l.b.seal(next);
    l.b.switchTo(next);
    if (!l.b.isDead(next)) {
        const one = try l.constant(.{ .int = 1 }, .Int);
        try l.b.defVar(index, try l.define(.{ .arith = .{ .op = .Add, .lhs = i, .rhs = one } }, .Int));
        try l.b.jump(.{ .block = header });
    }
    try l.b.seal(header);
    l.b.leaveLoop(outer_loop);
    try l.b.seal(done);
    l.b.switchTo(done);
    return answer;
}
