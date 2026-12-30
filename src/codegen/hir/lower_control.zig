//! Statements, scope exits and branch joins. A null result means control left the expression.

const ast = @import("../../ast/ast.zig");
const Location = @import("../../utils/reporting.zig").Location;
const errors = @import("../../utils/errors.zig");
const ErrorCode = errors.ErrorCode;
const ErrorList = errors.ErrorList;
const generator = @import("generator.zig");
const ir = @import("register/ir.zig");
const Lowering = generator.Lowering;
const Error = generator.Error;
const HIRType = ir.HIRType;
const ValueId = ir.ValueId;
const BlockId = ir.BlockId;
const defaults = @import("lower/defaults.zig");
const loops = @import("lower/loops.zig");
const patterns = @import("lower/patterns.zig");

pub const fixedFill = defaults.fixedFill;
pub const writtenForm = defaults.writtenForm;
pub const loop = loops.loop;
pub const Quantifier = loops.Quantifier;
pub const quantifier = loops.quantifier;
pub const cast = patterns.cast;
pub const matchExpr = patterns.matchExpr;

// ── Functions and statements ──

/// Lower a function's body. Falling off its end returns `nothing`; analysis
/// proves a function with a value returns on every path.
pub fn functionBody(l: *Lowering, body: []const ast.Stmt) Error!void {
    try l.pushDefers();
    for (body) |stmt| {
        if (!try statement(l, stmt)) return;
    }
    if (!try l.popDefers()) return;
    // Analysis proves a function whose type cannot hold `nothing` returns on
    // every path.
    if (!holdsNothing(l)) return l.b.unreachableTerm();
    try l.exitArenas(0);
    try l.b.ret(try fallOffValue(l));
}

fn holdsNothing(l: *Lowering) bool {
    if (l.ret == .Nothing) return true;
    if (!l.ret.isBoxed()) return false;
    return (l.g.membersNamed(l.ret, .Nothing) catch return false).len > 0;
}

/// What a function returns when control reaches its end, or a `return`
/// carries no value: `nothing`, as its return type holds it.
fn fallOffValue(l: *Lowering) Error!?ValueId {
    if (l.ret == .Nothing) return null;
    return try l.convert(try l.nothing(), .Nothing, l.ret);
}

/// Lower one statement. False when control does not reach its end, so the
/// statements after it are dead.
pub fn statement(l: *Lowering, stmt: ast.Stmt) Error!bool {
    // Declarations and imports are compile time only: no statement, so no
    // step stop or line count is left pending for the code after them.
    switch (stmt.data) {
        .FunctionDecl, .ZigDecl, .EnumDecl, .GroupDecl, .Import => return true,
        // A `const` bound to a function is another name for it, which a
        // call through it resolves to: nothing is stored.
        .VarDecl => if (l.g.semantic.isFunctionAlias(stmt.base.id)) return true,
        else => {},
    }
    const saved = try l.enter(stmt.base.location());
    defer l.leave(saved);
    try l.b.beginStatement();

    switch (stmt.data) {
        .Expression => |maybe| if (maybe) |e| return try effect(l, e) != null,
        .VarDecl => |decl| {
            if (decl.place) {
                try l.declareElement((try l.g.storeTarget(&stmt.base)).storage, decl.name.lexeme, decl.initializer.?);
                return true;
            }
            return varDecl(l, stmt, decl.name, decl.initializer, decl.type_info.is_mutable);
        },
        .Return => |r| {
            _ = try returnFrom(l, r.value);
            return false;
        },
        .Break => return try breakLoop(l) != null,
        .Continue => return try continueLoop(l) != null,
        .Defer => |action| {
            if (l.defers.items.len > 0) {
                try l.addDefer(action);
            } else if (try effect(l, action) == null) return false;
        },
        .Lift => |lift| return try effect(l, lift.value) != null,
        .FunctionDecl, .ZigDecl, .EnumDecl, .GroupDecl, .Import => unreachable,
    }
    return true;
}

/// Lower `e` for its effect: an `if`, `match`, block or `as` whose value is
/// unused merges none. Null when control leaves it.
pub fn effect(l: *Lowering, e: *ast.Expr) Error!?ValueId {
    return switch (e.data) {
        .If => ifExpr(l, e, false),
        .Match => patterns.matchExpr(l, e, false),
        .Block => blockExpr(l, e, false),
        .Cast => patterns.cast(l, e, false),
        else => l.expr(e),
    };
}

/// `variable`: a `var`, which may change, not a `const`.
fn varDecl(l: *Lowering, stmt: ast.Stmt, name: ast.Token, initializer: ?*ast.Expr, variable: bool) Error!bool {
    const target = try l.g.storeTarget(&stmt.base);
    const ty = try l.g.lowerType(target.slot);
    const value = if (initializer) |init| blk: {
        // `is []` of a fixed array gives each element its default.
        if (init.data == .Array and init.data.Array.len == 0 and ty == .Array) break :blk try defaults.defaultArray(l, ty, target.slot);
        break :blk try l.exprAs(init, ty) orelse return false;
    } else try defaults.defaultValue(l, ty, target.slot);
    // B: a value another binding holds is copied, never shared, except an
    // `each` element whose copy nothing in the loop could tell from it.
    const shared = l.g.semantic.elements.isShared(.{ .element = stmt.base.id });
    const copy = if (initializer) |init| !shared and l.mustCopy(init, ty) else false;

    if (target.global) {
        try l.declareGlobalStorage(target, name.lexeme, value, copy);
    } else {
        // A token the parser synthesized (an `each` index) is not a name the
        // program spells.
        const owned = if (copy) try l.place(try l.arena(), value, ty, true) else value;
        try l.declareLocal(target.storage, if (name.synthetic) null else name.lexeme, ty, owned, 0, variable);
        if (!shared) try l.owned.put(l.g.alloc, target.storage, {});
    }
    return true;
}

// ── Edges out ──

/// `return v`: run every pending `defer`, place a heap result in the
/// caller's arena, close every arena this function opened, and return.
pub fn returnFrom(l: *Lowering, value: ?*ast.Expr) Error!?ValueId {
    var v: ?ValueId = null;
    if (value) |e| {
        if (l.ret == .Nothing) {
            if (try l.expr(e) == null) return null;
        } else if (l.caller != null and try l.builtInPlace(e, l.ret)) {
            // A literal is built where it is returned to, the caller's arena,
            // also as a member of the union returned.
            v = try l.placedAs(e, l.ret, l.caller.?) orelse return null;
        } else {
            v = try l.exprAs(e, l.ret) orelse return null;
        }
    } else {
        v = try fallOffValue(l);
    }
    // B: returning a value a binding holds (a parameter, a global) copies
    // it, so the caller never receives another binding's storage. The copy
    // comes before the `defer`s, which may write what it was read from.
    const copy = if (value) |e| l.mustCopy(e, l.ret) else false;
    if (copy) if (l.caller) |caller| {
        v = try l.place(caller, v.?, l.ret, true);
    };
    if (!try l.runDefersTo(0)) return null;
    if (!copy) if (v) |result| if (l.caller) |caller| {
        v = try l.place(caller, result, l.ret, false);
    };
    try l.exitArenas(0);
    try l.b.ret(v);
    return null;
}

pub fn breakLoop(l: *Lowering) Error!?ValueId {
    const loop_ctx = l.loops.getLastOrNull() orelse return outsideLoop(l, "break", ErrorCode.BREAK_USED_OUTSIDE_OF_LOOP);
    if (!try l.runDefersTo(loop_ctx.defer_depth)) return null;
    try l.exitArenas(loop_ctx.arena_depth);
    try l.b.jump(.{ .block = loop_ctx.break_block });
    return null;
}

pub fn continueLoop(l: *Lowering) Error!?ValueId {
    const loop_ctx = l.loops.getLastOrNull() orelse return outsideLoop(l, "continue", ErrorCode.CONTINUE_USED_OUTSIDE_OF_LOOP);
    if (!try l.runDefersTo(loop_ctx.defer_depth)) return null;
    try l.exitArenas(loop_ctx.arena_depth);
    try l.b.jump(.{ .block = loop_ctx.continue_block });
    return null;
}

fn outsideLoop(l: *Lowering, comptime keyword: []const u8, code: []const u8) Error!?ValueId {
    l.g.report(l.location.?, code, "'" ++ keyword ++ "' used outside of a loop", .{});
    return ErrorList.UnsupportedOperator;
}

/// An `unreachable` expression: reaching it is a runtime trap.
pub fn unreachableAt(l: *Lowering) Error!?ValueId {
    try l.b.unreachableTerm();
    return null;
}

pub fn assert(l: *Lowering, condition: *ast.Expr, message: ?*ast.Expr, location: Location) Error!?ValueId {
    const c = try l.cond(condition) orelse return null;
    const fail = try l.b.createBlock();
    const ok = try l.b.createBlock();
    try l.b.branch(c, .{ .block = ok }, .{ .block = fail });
    try l.b.seal(fail);
    try l.b.seal(ok);
    l.b.switchTo(fail);
    const text: ?ValueId = if (message) |m| try l.exprAs(m, .String) else null;
    if (message == null or text != null) {
        const saved = try l.enter(location);
        defer l.leave(saved);
        try l.b.assertFail(text);
    }
    l.b.switchTo(ok);
    return try l.nothing();
}

// ── Blocks and branches ──

/// A braced block is a lifetime: it opens an arena, a child of the innermost
/// one, that its `}` and every edge out of it close. Its value is re-homed
/// into the arena around it. The arena pass drops the arena of a block that
/// allocates nothing.
pub fn blockExpr(l: *Lowering, e: *ast.Expr, want: bool) Error!?ValueId {
    if (!e.data.Block.braced) return blockBody(l, e, want);
    const outer_depth = l.arenas.items.len;
    const outer = try l.arena();
    try l.pushArena(try l.b.define(.{ .scope_enter = .{ .parent = outer } }, .arena), .owned);
    defer l.arenas.shrinkRetainingCapacity(outer_depth);

    var value = try blockBody(l, e, want) orelse return null;
    if (want) value = try l.rehome(outer, value, try l.g.typeOf(e));
    // Falling off the end closes it at its `}`.
    const saved = try l.enter(closingBrace(e.base.location()));
    defer l.leave(saved);
    try l.exitArenas(outer_depth);
    return value;
}

/// The `}` that ends a node spanning `{ … }`.
fn closingBrace(span: Location) Location {
    var at = span;
    at.range.start_line = span.range.end_line;
    at.range.start_col = span.range.end_col - 1;
    return at;
}

/// A block's statements and value, in the arena already innermost: a loop's
/// body runs in the loop's own body arena.
pub fn blockBody(l: *Lowering, e: *ast.Expr, want: bool) Error!?ValueId {
    const data = e.data.Block;
    try l.pushDefers();
    for (data.statements) |stmt| {
        if (!try statement(l, stmt)) {
            // The edge that left ran the frame's defers itself.
            _ = l.defers.pop();
            return null;
        }
    }
    var value: ?ValueId = null;
    if (data.value) |v| {
        value = (if (want) try l.expr(v) else try effect(l, v)) orelse {
            _ = l.defers.pop();
            return null;
        };
    }
    // A value a binding holds is copied before a `defer` that may write it.
    if (want and l.defers.getLast().items.len != 0) if (data.value) |v| {
        const ty = try l.g.typeOf(v);
        if (value != null and l.mustCopy(v, ty)) value = try l.place(try l.arena(), value.?, ty, true);
    };
    if (!try l.popDefers()) return null;
    if (!want) return try l.nothing();
    if (value) |v| return try l.convert(v, try l.g.typeOf(data.value.?), try l.g.typeOf(e));
    return try l.convert(try l.nothing(), .Nothing, try l.g.typeOf(e));
}

/// The join of a value-producing branch: its block, and the parameter that
/// is the value, when one is wanted.
pub const Join = struct {
    block: BlockId,
    value: ?ValueId,
    ty: HIRType,

    pub fn init(l: *Lowering, e: *ast.Expr, want: bool) Error!Join {
        const ty: HIRType = if (want) try l.g.typeOf(e) else .Nothing;
        const block = try l.b.createBlock();
        const value: ?ValueId = if (ty != .Nothing) try l.b.blockParam(block, .of(ty)) else null;
        return .{ .block = block, .value = value, .ty = ty };
    }

    /// Jump to the join with `v`, of type `from`, as the branch's value.
    pub fn arrive(self: Join, l: *Lowering, v: ValueId, from: HIRType) Error!void {
        if (self.value == null) return l.b.jump(.{ .block = self.block });
        try l.b.jump(.{ .block = self.block, .args = &.{try l.convert(v, from, self.ty)} });
    }

    /// Lower `arm` and jump to the join with its value; nothing when control
    /// leaves the arm.
    pub fn arm(self: Join, l: *Lowering, e: *ast.Expr) Error!void {
        const v = (if (self.value != null) try l.expr(e) else try effect(l, e)) orelse return;
        try self.arrive(l, v, if (self.value != null) try l.g.typeOf(e) else .Nothing);
    }

    /// Continue after the join; null when no branch reaches it.
    pub fn finish(self: Join, l: *Lowering) Error!?ValueId {
        try l.b.seal(self.block);
        if (l.b.isDead(self.block)) return null;
        l.b.switchTo(self.block);
        return self.value orelse try l.nothing();
    }
};

pub fn ifExpr(l: *Lowering, e: *ast.Expr, want: bool) Error!?ValueId {
    const data = e.data.If;
    // A folded condition selects control flow, not the expression's type.
    if (l.g.semantic.selected_then.get(e.base.id)) |take_then| {
        const arm = (if (take_then) data.then_branch else data.else_branch) orelse return try l.nothing();
        const ty: HIRType = if (want) try l.g.typeOf(e) else .Nothing;
        if (ty == .Nothing) return effect(l, arm);
        const value = try l.expr(arm) orelse return null;
        return try l.convert(value, try l.g.typeOf(arm), ty);
    }
    const c = try l.cond(data.condition.?) orelse return null;
    const then = try l.b.createBlock();
    const otherwise = try l.b.createBlock();
    const join = try Join.init(l, e, want);
    try l.b.branch(c, .{ .block = then }, .{ .block = otherwise });
    try l.b.seal(then);
    try l.b.seal(otherwise);

    l.b.switchTo(then);
    try join.arm(l, data.then_branch.?);
    l.b.switchTo(otherwise);
    if (data.else_branch) |else_branch| {
        try join.arm(l, else_branch);
    } else {
        try join.arrive(l, try l.nothing(), .Nothing);
    }
    return join.finish(l);
}
