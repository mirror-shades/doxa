//! Casts, match dispatch and pattern bindings.

const std = @import("std");
const ast = @import("../../../ast/ast.zig");
const generator = @import("../generator.zig");
const lower_control = @import("../lower_control.zig");
const ir = @import("../register/ir.zig");
const Lowering = generator.Lowering;
const Error = generator.Error;
const HIRType = ir.HIRType;
const ValueId = ir.ValueId;
const lower_expr = @import("../lower_expr.zig");
const builder_mod = @import("../register/builder.zig");
const BlockId = ir.BlockId;
const ErrorList = @import("../../../utils/errors.zig").ErrorList;
const formatting = @import("../../../analysis/semantic/types/formatting.zig");

// ── `as` ──

/// `v as T then a else b`: the subject narrowed to `T` when it holds one,
/// else the `else` branch, which analysis requires.
pub fn cast(l: *Lowering, e: *ast.Expr, want: bool) Error!?ValueId {
    const data = e.data.Cast;
    const subject_type = try l.g.typeOf(data.value);
    const subject = try l.expr(data.value) orelse return null;
    const target = try l.g.lowerType(data.target.?);
    const join = try lower_control.Join.init(l, e, want);

    const ok = try l.b.createBlock();
    const fail = try l.b.createBlock();
    switch (try typeTest(l, subject, subject_type, target)) {
        .always => try l.b.jump(.{ .block = ok }),
        .never => try l.b.jump(.{ .block = fail }),
        .cond => |c| try l.b.branch(c, .{ .block = ok }, .{ .block = fail }),
    }
    try l.b.seal(ok);
    try l.b.seal(fail);

    l.b.switchTo(fail);
    if (!l.b.isDead(fail)) {
        if (data.decl_else) |binding| try bindCast(l, data.decl_name.?, binding, subject, subject_type);
        try join.arm(l, data.else_branch.?);
    }

    l.b.switchTo(ok);
    if (!l.b.isDead(ok)) {
        if (data.decl_then) |binding| try bindCast(l, data.decl_name.?, binding, subject, subject_type);
        if (data.then_branch) |then| {
            // A block `then` runs for its effect; the cast's value is the
            // narrowed subject.
            if (then.data == .Block) {
                if (try lower_control.effect(l, then) != null) try join.arrive(l, try l.convert(subject, subject_type, target), target);
            } else {
                try join.arm(l, then);
            }
        } else {
            try join.arrive(l, try l.convert(subject, subject_type, target), target);
        }
    }
    return join.finish(l);
}

/// Bind the name a cast declares for one branch to the subject, read as the
/// branch's narrowed type.
fn bindCast(l: *Lowering, name: []const u8, binding: ast.CastBinding, subject: ValueId, subject_type: HIRType) Error!void {
    const narrowed = try l.g.lowerType(binding.type_info);
    try l.declareLocal(binding.storage, name, narrowed, try l.convert(subject, subject_type, narrowed), 0, false);
}

const Test = union(enum) {
    always,
    never,
    cond: ValueId,
};

/// Whether `subject`, of `subject_type`, holds a `target`: decided statically
/// for an unboxed subject, by its member for a box.
fn typeTest(l: *Lowering, subject: ValueId, subject_type: HIRType, target: HIRType) Error!Test {
    if (!subject_type.isBoxed()) return if (subject_type.eql(target)) .always else .never;
    var indices: []const u32 = undefined;
    if (target.isBoxed()) {
        // Narrowing to a smaller box: every member of the target.
        var all: std.ArrayListUnmanaged(u32) = .empty;
        for (try l.g.boxMembers(target)) |member| {
            for (try l.g.membersNamed(subject_type, member)) |i| try all.append(l.g.alloc, i);
        }
        indices = all.items;
    } else {
        indices = try l.g.membersNamed(subject_type, target);
    }
    if (indices.len == 0) return .never;
    if (indices.len == (try l.g.boxMembers(subject_type)).len) return .always;
    return .{ .cond = try l.b.define(.{ .member_test = .{ .operand = subject, .members = indices } }, .cond) };
}

/// `value`, just read from a place of type `from`, as the `to` a narrowing in
/// force proved the place holds. The proof is as old as the branch, and a call
/// or a store since may have put another member there: through a `^` loan, a
/// global, or the struct that holds the place. So the member is tested again,
/// and a read of another one faults. `info` is `to` as analysis spells it.
///
/// Every such read is tested; the optimizer drops a test that nothing written
/// since the narrowing could change.
pub fn readNarrowed(l: *Lowering, value: ValueId, from: HIRType, to: HIRType, info: *const ast.TypeInfo) Error!ValueId {
    if (from.isBoxed() and !from.eql(to)) switch (try typeTest(l, value, from, to)) {
        .always => {},
        .never => {
            l.g.reporter.reportInternal("a narrowing reads a place as {s}, which it never holds", .{try formatting.typeSpelling(l.g.semantic, info)}, @src());
            return ErrorList.TypeMismatch;
        },
        .cond => |holds| {
            const ok = try l.b.createBlock();
            const stale = try l.b.createBlock();
            try l.b.branch(holds, .{ .block = ok }, .{ .block = stale });
            try l.b.seal(ok);
            try l.b.seal(stale);
            l.b.switchTo(stale);
            const text = try std.fmt.allocPrint(l.g.alloc, "it no longer holds {s}", .{try formatting.typeSpelling(l.g.semantic, info)});
            try l.b.staleNarrowing(try l.constant(.{ .string = text }, .String));
            l.b.switchTo(ok);
        },
    };
    return l.convert(value, from, to);
}

// ── `match` ──

/// A `match` over an enum's variants or a box's members is one `switch`;
/// any other is a chain of tests, arm by arm, pattern by pattern.
pub fn matchExpr(l: *Lowering, e: *ast.Expr, want: bool) Error!?ValueId {
    const data = e.data.Match;
    const subject_type = try l.g.typeOf(data.value);
    const subject = try l.expr(data.value) orelse return null;
    const join = try lower_control.Join.init(l, e, want);

    const bodies = try l.g.alloc.alloc(BlockId, data.cases.len);
    for (bodies) |*b| b.* = try l.b.createBlock();
    const fail = try l.b.createBlock();

    if (try switchCases(l, data.cases, subject, subject_type)) |plan| {
        const cases = try l.g.alloc.alloc(builder_mod.Case, plan.cases.len);
        for (plan.cases, cases) |case, *out| out.* = .{ .value = case.value, .target = .{ .block = bodies[case.arm] } };
        const default: BlockId = if (plan.default) |arm| bodies[arm] else fail;
        try l.b.switchOn(plan.operand, cases, .{ .block = default });
    } else {
        for (data.cases, bodies) |case, body| {
            if (try armChecks(l, case, subject, subject_type, body)) break;
        }
        if (!l.b.isTerminated()) try l.b.jump(.{ .block = fail });
    }

    try l.b.seal(fail);
    l.b.switchTo(fail);
    if (!l.b.isDead(fail)) {
        // No arm matched: a value match has no value to give.
        if (join.value != null) try l.b.unreachableTerm() else try join.arrive(l, try l.nothing(), .Nothing);
    }

    for (data.cases, bodies) |case, body| {
        try l.b.seal(body);
        if (l.b.isDead(body)) continue;
        l.b.switchTo(body);
        try bindDestructured(l, case, subject, subject_type);
        try join.arm(l, case.body);
    }
    return join.finish(l);
}

fn isElse(pattern: ast.Token) bool {
    return pattern.type == .ELSE or std.mem.eql(u8, pattern.lexeme, "else");
}

/// The path pattern spelling `case.patterns[i]`, if it has one.
fn pathOf(case: ast.MatchCase, i: usize) ?ast.MatchCase.PathPattern {
    for (case.path_patterns) |path| {
        if (path.pattern == i) return path;
    }
    return null;
}

const SwitchPlan = struct {
    operand: ValueId,
    cases: []const struct { value: i64, arm: usize },
    default: ?usize,
};

/// A `switch` for a match whose every pattern is a variant of the subject's
/// enum, or a member of the subject's box naming no variant, or `else`.
fn switchCases(l: *Lowering, cases: []const ast.MatchCase, subject: ValueId, subject_type: HIRType) Error!?SwitchPlan {
    if (subject_type != .Enum and !subject_type.isBoxed()) return null;
    const Entry = @typeInfo(@FieldType(SwitchPlan, "cases")).pointer.child;
    var entries: std.ArrayListUnmanaged(Entry) = .empty;
    var default: ?usize = null;
    for (cases, 0..) |case, arm| {
        for (case.patterns, 0..) |pattern, i| {
            if (isElse(pattern)) {
                if (default == null) default = arm;
                continue;
            }
            const resolved = if (i < case.resolved.len) case.resolved[i] else return null;
            const values: []const u32 = switch (subject_type) {
                .Enum => |id| switch (resolved) {
                    .variant => |ref| if (l.g.semantic.enum_table.idOf(ref) == id) &.{try lower_expr.variantIndex(l, id, pattern)} else return null,
                    else => return null,
                },
                else => switch (resolved) {
                    // A path naming a variant inside the member narrows it
                    // further than the box index can.
                    .type => |ref| blk: {
                        if (pathOf(case, i)) |path| {
                            if (path.variant != null) return null;
                        }
                        break :blk try l.g.membersNamed(subject_type, try l.g.typeForRef(ref));
                    },
                    .token => blk: {
                        const named = try tokenType(l, pattern, subject_type) orelse return null;
                        break :blk try l.g.membersNamed(subject_type, named);
                    },
                    .variant => return null,
                },
            };
            for (values) |v| {
                const taken = for (entries.items) |entry| {
                    if (entry.value == v) break true;
                } else false;
                if (!taken) try entries.append(l.g.alloc, .{ .value = v, .arm = arm });
            }
        }
    }
    const operand = if (subject_type == .Enum) subject else try l.define(.{ .member_index = .{ .operand = subject } }, .Int);
    return .{ .operand = operand, .cases = entries.items, .default = default };
}

/// The type a builtin type pattern names against a box subject (`int`,
/// `string[]`, `nothing`), by the name it is shown with; null for a token
/// that names no type.
fn tokenType(l: *Lowering, pattern: ast.Token, subject_type: HIRType) Error!?HIRType {
    const names_type = switch (pattern.type) {
        .INT_TYPE, .FLOAT_TYPE, .STRING_TYPE, .BYTE_TYPE, .TETRA_TYPE, .NOTHING_TYPE => true,
        .NOTHING => subject_type.isBoxed(),
        else => std.mem.indexOf(u8, pattern.lexeme, "[]") != null,
    };
    if (!names_type) return null;
    const spelled = if (pattern.type == .NOTHING) "nothing" else pattern.lexeme;
    if (!subject_type.isBoxed()) return null;
    for (try l.g.boxMembers(subject_type)) |member| {
        if (std.mem.eql(u8, try lower_expr.displayName(l, member), spelled)) return member;
    }
    // The box holds no such type: the pattern names one it can never be.
    return .Unknown;
}

/// Emit the tests of one arm, each jumping to `body` when it matches.
/// True when the arm always matches, so no later arm can run.
fn armChecks(l: *Lowering, case: ast.MatchCase, subject: ValueId, subject_type: HIRType, body: BlockId) Error!bool {
    for (case.patterns, 0..) |pattern, i| {
        const t = try patternTest(l, case, i, pattern, subject, subject_type);
        switch (t) {
            .always => {
                try l.b.jump(.{ .block = body });
                return true;
            },
            .never => {},
            .cond => |c| {
                const next = try l.b.createBlock();
                try l.b.branch(c, .{ .block = body }, .{ .block = next });
                try l.b.seal(next);
                l.b.switchTo(next);
            },
        }
    }
    return false;
}

fn patternTest(l: *Lowering, case: ast.MatchCase, i: usize, pattern: ast.Token, subject: ValueId, subject_type: HIRType) Error!Test {
    if (isElse(pattern)) return .always;
    const resolved: ast.MatchCase.Resolved = if (i < case.resolved.len) case.resolved[i] else .token;
    switch (resolved) {
        .type => |ref| {
            const named = try l.g.typeForRef(ref);
            const t = try typeTest(l, subject, subject_type, named);
            // A path naming a variant inside a group's enum member narrows to
            // that variant.
            if (pathOf(case, i)) |path| {
                if (subject_type == .Group and named == .Enum) {
                    if (path.variant) |variant| {
                        return memberEquals(l, t, subject, named, .{ .enum_variant = try lower_expr.variantIndex(l, named.Enum, variant) });
                    }
                }
            }
            return t;
        },
        .variant => |ref| {
            const id = l.g.semantic.enum_table.idOf(ref).?;
            const named: HIRType = .{ .Enum = id };
            const c: ir.Constant = .{ .enum_variant = try lower_expr.variantIndex(l, id, pattern) };
            return memberEquals(l, try typeTest(l, subject, subject_type, named), subject, named, c);
        },
        .token => {
            if (subject_type.isBoxed()) {
                if (try tokenType(l, pattern, subject_type)) |named| {
                    if (named == .Unknown) return .never;
                    return typeTest(l, subject, subject_type, named);
                }
            } else if (try staticTokenType(pattern)) |named| {
                return if (named.eql(subject_type)) .always else .never;
            }
            const lit = lower_expr.literalConstant(pattern.literal) orelse return .never;
            if (subject_type.isBoxed()) return memberEquals(l, try typeTest(l, subject, subject_type, lit.ty), subject, lit.ty, lit.c);
            const value = try l.convert(try l.constant(lit.c, lit.ty), lit.ty, subject_type);
            return .{ .cond = try l.b.define(.{ .cmp = .{ .op = .Eq, .lhs = subject, .rhs = value } }, .cond) };
        },
    }
}

/// A builtin type pattern over an unboxed subject: decided by its type.
fn staticTokenType(pattern: ast.Token) Error!?HIRType {
    return switch (pattern.type) {
        .INT_TYPE => .Int,
        .FLOAT_TYPE => .Float,
        .STRING_TYPE => .String,
        .BYTE_TYPE => .Byte,
        .TETRA_TYPE => .Tetra,
        .NOTHING_TYPE => .Nothing,
        else => null,
    };
}

/// `holds` and, when the subject is that member, its value equals `c`: a
/// subject that is the member compares directly; a box compares its payload
/// once it is known to hold the member.
fn memberEquals(l: *Lowering, holds: Test, subject: ValueId, member: HIRType, c: ir.Constant) Error!Test {
    const expected = try l.constant(c, member);
    switch (holds) {
        .never => return .never,
        .always => {
            const value = if (l.b.values.items[@intFromEnum(subject)].ty.eql(.of(member))) subject else try l.define(.{ .unbox = .{ .operand = subject } }, member);
            return .{ .cond = try l.b.define(.{ .cmp = .{ .op = .Eq, .lhs = value, .rhs = expected } }, .cond) };
        },
        .cond => |is_member| {
            const payload_block = try l.b.createBlock();
            const join = try l.b.createBlock();
            const answer = try l.b.blockParam(join, .cond);
            try l.b.branch(is_member, .{ .block = payload_block }, .{ .block = join, .args = &.{is_member} });
            try l.b.seal(payload_block);
            l.b.switchTo(payload_block);
            const payload = try l.define(.{ .unbox = .{ .operand = subject } }, member);
            const equal = try l.b.define(.{ .cmp = .{ .op = .Eq, .lhs = payload, .rhs = expected } }, .cond);
            try l.b.jump(.{ .block = join, .args = &.{equal} });
            try l.b.seal(join);
            l.b.switchTo(join);
            return .{ .cond = answer };
        },
    }
}

/// Bind each field a destructuring arm names: the arm's struct, read out of
/// the subject, field by field. Each is a copy, as a plain store of it would
/// be, unless nothing in the arm could tell (`elements.zig`).
fn bindDestructured(l: *Lowering, case: ast.MatchCase, subject: ValueId, subject_type: HIRType) Error!void {
    if (case.path_patterns.len == 0 or case.path_patterns[0].field_names.len == 0) return;
    const path = case.path_patterns[0];
    const struct_id = switch (case.resolved[path.pattern]) {
        .type => |ref| l.g.semantic.struct_table.idOf(ref).?,
        .token, .variant => unreachable, // analysis reports a non-struct destructure
    };
    const object = try l.convert(subject, subject_type, .{ .Struct = struct_id });
    const fields = l.g.semantic.struct_table.fields(struct_id).?;
    for (path.field_names, path.field_storages) |name, storage| {
        const field = for (fields) |f| {
            if (std.mem.eql(u8, f.name, name.lexeme)) break f;
        } else unreachable; // analysis bound only declared fields
        const v = try l.define(.{ .field_get = .{ .object = object, .index = field.index } }, field.hir_type);
        const shared = l.g.semantic.elements.isShared(.{ .field = storage });
        const owned = if (!shared and l.g.isMutable(field.hir_type)) try l.place(try l.arena(), v, field.hir_type, true) else v;
        try l.declareLocal(storage, name.lexeme, field.hir_type, owned, 0, false);
        if (!shared) try l.owned.put(l.g.alloc, storage, {});
    }
}
