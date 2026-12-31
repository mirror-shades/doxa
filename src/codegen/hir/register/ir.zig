//! The register HIR (`docs/architecture.md`). A function is a set of basic
//! blocks; every value is defined once — by a block parameter or by one
//! instruction — and has one type. Merges are block parameters: a jump states
//! the arguments its target receives. Nothing downstream reconstructs a
//! value's identity, type, or arena; it reads them here.
//!
//! Every slice in a `Function` is owned by the arena it was built in
//! (`FunctionBuilder.finish`), so a function is freed as a whole.

const std = @import("std");
const hir_types = @import("../types.zig");
const ids = @import("../../../module/ids.zig");

pub const HIRType = hir_types.HIRType;
pub const StructId = hir_types.StructId;
pub const EnumId = hir_types.EnumId;

/// `IntDiv` and `Mod` are floored (`docs/math.md`); `Div` of two ints is a
/// float division the generator converts into.
/// `WrapAdd`, `WrapSub` and `WrapMul` are `+%`, `-%` and `*%`: modular, never
/// checked. Every other `int` or `byte` `Add` / `Sub` / `Mul` faults on overflow.
pub const ArithOp = enum { Add, Sub, Mul, Div, IntDiv, Mod, Pow, WrapAdd, WrapSub, WrapMul, Min, Max };
pub const CompareOp = enum { Eq, Ne, Lt, Le, Gt, Ge };
pub const ModuleId = ids.ModuleId;

/// Where an instruction came from: the expression it was lowered from, or for
/// an instruction lowering synthesizes (an arena, a conversion, a re-run
/// `defer`), the nearest enclosing one. Lines and columns are 1-based; every
/// instruction and terminator has one.
pub const SrcSpan = struct {
    module: ModuleId,
    line: u32,
    column: u32,
    /// The first instruction of a statement: where a debugger's step stops
    /// and a line counter counts.
    is_stmt: bool = false,
    /// The statement this belongs to: an index into its function's
    /// `statements`. Statement 0 is the prologue, at the declaration.
    stmt: u32 = 0,
    /// Code the compiler made that no source line stands for (the call from
    /// `__doxa_init` into the entry): a debugger shows it at line 0, so a
    /// step never stops on it and a backtrace omits its frame. `line` and
    /// `column` still name the place, for a fault there.
    artificial: bool = false,
    /// The innermost loop this runs in, every iteration: a `LoopId` into its
    /// function's `loops`, or `.none` outside every loop. A loop's set-up (its
    /// counter's declaration, its arenas' entry) and its exit are outside it.
    loop: LoopId = .none,
};

/// A loop of a function, by `SrcSpan.loop`. Lowering records it; nothing
/// reconstructs it from the control-flow graph.
pub const LoopId = enum(u32) {
    none = 0,
    _,
};

pub const LoopInfo = struct {
    /// The loop's own statement.
    span: SrcSpan,
    /// The loop it is nested in.
    parent: LoopId,
    /// The arena its body allocates in, reset every iteration; null for a
    /// loop that opens none (a quantifier), or once the arena pass finds it
    /// unused.
    arena: ?ValueId,
};

pub const ValueId = enum(u32) { _ };
pub const BlockId = enum(u32) {
    entry = 0,
    _,
};
pub const SlotId = enum(u32) { _ };
pub const LocalId = enum(u32) { _ };
pub const GlobalId = enum(u32) { _ };
pub const FunctionId = enum(u32) { _ };
pub const ZigFunctionId = enum(u32) { _ };

/// The type of a value. A Doxa type, or one of three types only the HIR has:
/// a branch condition, an arena, and the address of a slot.
pub const Type = union(enum) {
    doxa: HIRType,
    /// A two-valued branch condition (`i1`). Produced by comparisons and
    /// `tetra.holds`; never a Doxa type, never stored, never passed to a call.
    cond,
    /// A scope arena (`*Scope` at runtime).
    arena,
    /// The address of a slot holding a value of this Doxa type: a `^`
    /// argument or parameter. The storage a `ref` to a string addresses is a
    /// string buffer (`docs/strings.md`): `str_view`, `str_set` and
    /// `str_append` reach it, never `load` or `store`.
    ref: HIRType,

    pub fn eql(a: Type, b: Type) bool {
        if (std.meta.activeTag(a) != std.meta.activeTag(b)) return false;
        return switch (a) {
            .doxa => |t| t.eql(b.doxa),
            .ref => |t| t.eql(b.ref),
            .cond, .arena => true,
        };
    }

    pub fn of(t: HIRType) Type {
        return .{ .doxa = t };
    }

    /// A value of this type owns heap storage in some arena, so where it lives
    /// is part of its meaning.
    pub fn isHeap(self: Type) bool {
        return switch (self) {
            .doxa => |t| isHeapType(t),
            .cond, .arena, .ref => false,
        };
    }
};

pub fn isHeapType(t: HIRType) bool {
    return switch (t) {
        .String, .Array, .Struct, .Union, .Group => true,
        .Int, .Byte, .Float, .Tetra, .Nothing, .Enum, .Function, .Unknown, .Poison => false,
    };
}

/// Whether every field of a struct is a scalar, one word each: such a struct is
/// copied word for word, with nothing to re-home.
pub fn allScalar(fields: []const HIRType) bool {
    if (fields.len == 0) return false;
    for (fields) |t| switch (t) {
        .Int, .Byte, .Float, .Tetra, .Enum, .Nothing => {},
        else => return false,
    };
    return true;
}

pub const Tetra = enum(u2) { false = 0, true = 1, both = 2, neither = 3 };

pub const Constant = union(enum) {
    int: i64,
    byte: u8,
    float: f64,
    tetra: Tetra,
    nothing,
    /// A variant of the enum the value's type names.
    enum_variant: u32,
    /// A string literal: static storage, outliving every arena.
    string: []const u8,
    /// A Doxa function, by its program index.
    function: FunctionId,
};

pub const TetraOp = enum { @"and", @"or", iff, xor, nand, nor, implies };
pub const CondOp = enum { @"and", @"or" };

/// One operand.
pub const Unary = struct { operand: ValueId };

/// A string, a byte index into it, and the arena the result is allocated in.
pub const StringIndex = struct { arena: ValueId, string: ValueId, index: ValueId };

/// A value and the arena a copy or conversion of it is allocated in.
pub const ArenaOperand = struct { arena: ValueId, operand: ValueId };

/// An instruction. Operands are `ValueId`s; a payload field of type `ValueId`,
/// `?ValueId` or `[]const ValueId` is an operand and nothing else is, which is
/// what `forEachOperand` relies on.
pub const Op = union(enum) {
    constant: Constant,

    // ── Numbers ──
    arith: struct { op: ArithOp, lhs: ValueId, rhs: ValueId },
    neg: Unary,
    /// The greatest whole float not above a `float`.
    floor: Unary,
    /// A numeric conversion to the result type (int, byte, float).
    convert: Unary,

    // ── Comparison and logic ──
    /// Yields `cond`.
    cmp: struct { op: CompareOp, lhs: ValueId, rhs: ValueId },
    tetra_binary: struct { op: TetraOp, lhs: ValueId, rhs: ValueId },
    tetra_not: Unary,
    /// A comparison used as a value: `true` or `false`.
    tetra_from_cond: Unary,
    /// A tetra used as a condition: `true` and `both` hold; `false` and
    /// `neither` do not (`docs/tetras.md`).
    tetra_holds: Unary,
    cond_not: Unary,
    cond_binary: struct { op: CondOp, lhs: ValueId, rhs: ValueId },

    // ── Boxes (unions and groups) ──
    /// Box a member as the result's union or group type.
    box: Unary,
    /// Read a box as the member the result type names; a check has proved it.
    unbox: Unary,
    /// Re-pack a box for another box type holding the same member.
    repack: Unary,
    /// Whether the box holds any of `members` (indexes into its type's
    /// members). Yields `cond`.
    member_test: struct { operand: ValueId, members: []const u32 },
    /// The index of the member a box holds, as an `int`: a `switch` subject.
    member_index: Unary,

    // ── Strings ──
    /// One string of `parts` in order, measured, allocated in `arena` once
    /// and written once. A part is a string or a
    /// scalar (`int`, `float`, `byte`, `tetra`) written as `to_string` writes it.
    str_concat: struct { arena: ValueId, parts: []const ValueId },
    str_len: Unary,
    /// A view of `string`'s bytes from `start`, `length` long; allocates
    /// nothing. Faults when the range does not lie
    /// in the string, as popping an empty string when `pop`: `@pop`'s last byte
    /// is a `str_char` and the rest this, and each checks for itself, since
    /// either may go unused and be dropped.
    str_substring: struct { string: ValueId, start: ValueId, length: ValueId, pop: bool = false },
    /// The value a string buffer holds. `buffer` is a `ref` to a string.
    str_view: struct { buffer: ValueId },
    /// Store `value` into a string buffer, which keeps no spare room.
    str_set: struct { buffer: ValueId, value: ValueId },
    /// The buffer becomes `from` followed by `parts`, which are as
    /// `str_concat`'s: in place when it still holds `from` and the parts fit
    /// in its spare room, else in a new buffer in `arena`, the buffer's own
    /// (`doxa_str_append`).
    str_append: struct { buffer: ValueId, arena: ValueId, from: ValueId, parts: []const ValueId },
    str_find: struct { string: ValueId, needle: ValueId },
    /// `string` with `insert` placed before byte `index`. Faults unless
    /// `0 <= index <= length`.
    str_insert: struct { arena: ValueId, string: ValueId, index: ValueId, insert: ValueId },
    /// `string` without the byte at `index`. Bounds-checked. A view when the byte is the first or the last; otherwise a new
    /// string in `arena`.
    str_remove: StringIndex,
    /// A view of the byte at `index`, a one-byte string. Bounds-checked, like
    /// an array element read; `pop` as in `str_substring`.
    str_char: struct { string: ValueId, index: ValueId, pop: bool = false },
    str_to_int: Unary,
    str_to_float: Unary,
    str_to_byte: Unary,
    /// `@pack`: a copy of a `byte[]`'s bytes in `arena`.
    str_pack: struct { arena: ValueId, bytes: ValueId },
    /// `@pack` of a fresh `byte[]`, which nothing else holds: the string is
    /// the array's own bytes.
    str_pack_move: struct { bytes: ValueId },
    str_unpack: struct { arena: ValueId, string: ValueId },
    to_string: ArenaOperand,

    // ── Arrays ──
    // An element or field store keeps the value as given: lowering places a
    // heap value in the container's arena first (`arena_of`), a `clone` or
    // a `rehome` there.
    /// `fill`: what each innermost element of a fixed array starts as, copied
    /// per element; null where zeroed storage already is that value, or where
    /// every element is about to be stored.
    array_new: struct { arena: ValueId, length: ?ValueId, fill: ?ValueId = null },
    /// The one constant empty array of the result's type, which nothing may
    /// change or keep (`empty.zig`).
    array_empty,
    array_from_fixed: ArenaOperand,
    array_range: struct { arena: ValueId, start: ValueId, end: ValueId },
    array_get: struct { array: ValueId, index: ValueId },
    /// `in_bounds`: lowering made the array long enough itself (a literal's
    /// own elements), so the store needs no bounds check.
    array_set: struct { array: ValueId, index: ValueId, value: ValueId, in_bounds: bool = false },
    array_len: Unary,
    array_push: struct { array: ValueId, value: ValueId },
    array_pop: Unary,
    array_insert: struct { array: ValueId, index: ValueId, value: ValueId },
    array_remove: struct { array: ValueId, index: ValueId },
    array_clear: Unary,
    /// `length` elements from `start`. Faults when the range does not lie in
    /// the array.
    array_slice: struct { arena: ValueId, array: ValueId, start: ValueId, length: ValueId },
    array_concat: struct { arena: ValueId, lhs: ValueId, rhs: ValueId },
    array_find: struct { array: ValueId, value: ValueId },
    /// Every dimension's length is checked: a conversion faults as a length
    /// mismatch, the write-back after a loan to a dynamic `^` parameter as a
    /// length its callee changed. Heap elements are copied into the fixed
    /// array's arena in either case.
    array_copy_to_fixed: struct { fixed: ValueId, array: ValueId, arena: ValueId, mode: enum { exact, write_back } },

    // ── Structs ──
    struct_new: struct { arena: ValueId, fields: []const ValueId },
    /// A struct in this function's frame, and a copy of one there: made in the
    /// same storage every time the instruction runs (`frame.zig`).
    frame_new: struct { fields: []const ValueId },
    frame_copy: Unary,
    /// The arena a dynamic array or a described struct lives in, read from
    /// its header: where a value stored into it must live. The container
    /// may have come from a caller whose arena this function cannot name;
    /// the arena pass names it when the container was allocated here.
    arena_of: Unary,
    field_get: struct { object: ValueId, index: u32 },
    field_set: struct { object: ValueId, index: u32, value: ValueId },

    // ── Slots and globals ──
    slot_addr: SlotId,
    load: Unary,
    store: struct { ref: ValueId, value: ValueId },
    global_load: GlobalId,
    /// The address of a global, lent as `^`: a ref whose storage lives in
    /// `root`, the root arena.
    global_addr: struct { global: GlobalId, root: ValueId },
    global_store: struct { global: GlobalId, value: ValueId },

    // ── Arenas ──
    root_arena,
    /// Open a child of `parent`, which must be the innermost open arena.
    scope_enter: struct { parent: ValueId },
    /// Close the innermost open arena.
    scope_exit: struct { arena: ValueId },
    /// Close the innermost open arena and open a fresh one in its place,
    /// reusing its memory. The result is the new arena; nothing allocated in
    /// the old one is live after it.
    scope_reset: struct { arena: ValueId },
    /// A deep copy of `operand` in `arena`.
    clone: ArenaOperand,
    /// `operand` itself when it already lives in `arena` or an ancestor of
    /// it, else a deep copy there: the one runtime-checked copy, for an arena
    /// the verifier cannot name.
    rehome: ArenaOperand,

    // ── Calls ──
    call: struct { callee: FunctionId, args: []const ValueId },
    call_zig: struct { callee: ZigFunctionId, args: []const ValueId },

    // ── Input and output ──
    print: Unary,
    peek: struct { operand: ValueId, display: PeekDisplay },

    // ── Debug names ──
    /// The value a named binding holds, here. An effect, and not a use: a
    /// value a debugger names is still dead if nothing else reads it
    /// (`arenas.zig`). Lowered to `#dbg_value` under `-g`, nothing otherwise.
    debug_value: struct { local: LocalId, value: ValueId },
};

/// What a peek shows beside the value.
pub const PeekDisplay = struct {
    path: ?[]const u8,
    /// A union's or group's members as written, with the marker slot each
    /// member maps to (`Peek.member_slots` today).
    members: ?[]const []const u8 = null,
    member_slots: ?[]const u32 = null,
};

pub const Inst = struct {
    op: Op,
    /// The value this instruction defines; null for one that defines none
    /// (a store, a print, a call returning `nothing`).
    result: ?ValueId,
    span: SrcSpan,
};

pub const BlockCall = struct {
    block: BlockId,
    args: []const ValueId,
};

pub const SwitchCase = struct {
    value: i64,
    target: BlockCall,
};

pub const Terminator = union(enum) {
    jump: BlockCall,
    branch: struct { cond: ValueId, then: BlockCall, @"else": BlockCall },
    @"switch": struct { operand: ValueId, cases: []const SwitchCase, default: BlockCall },
    @"return": ?ValueId,
    @"unreachable",
    panic: ValueId,
    exit: ValueId,
    assert_fail: struct { message: ?ValueId },
    /// A read of a narrowed place found another member there: the message.
    stale_narrowing: ValueId,

    /// Call `f` with each block this terminator can transfer to.
    pub fn forEachSuccessor(self: *const Terminator, ctx: anytype, comptime f: anytype) ReturnOf(f) {
        switch (self.*) {
            .jump => |call| try f(ctx, call),
            .branch => |b| {
                try f(ctx, b.then);
                try f(ctx, b.@"else");
            },
            .@"switch" => |s| {
                for (s.cases) |case| try f(ctx, case.target);
                try f(ctx, s.default);
            },
            .@"return", .@"unreachable", .panic, .exit, .assert_fail, .stale_narrowing => {},
        }
    }
};

pub const Def = union(enum) {
    param: struct { block: BlockId, index: u32 },
    inst: struct { block: BlockId, index: u32 },
};

pub const ValueInfo = struct {
    ty: Type,
    def: Def,
};

pub const Block = struct {
    params: []const ValueId,
    insts: []const Inst,
    term: Terminator,
    term_span: SrcSpan,
};

/// Addressable storage: a local lent as `^`, a string variable's buffer, or a
/// narrowed receiver read through its box. Its heap contents live in `arena`,
/// which every value stored in it must outlive. A string slot whose arena the
/// arena pass dropped (nothing allocates in it) moves to the nearest arena
/// still open around it, or has none when there is none in this function:
/// every value it holds then outlives every arena the function opens. A slot
/// a program binds is named by the `LocalInfo` that holds it; a slot lowering
/// makes for itself (a converted loan) has no name.
pub const SlotInfo = struct {
    ty: HIRType,
    arena: ?ValueId,
};

/// A name a debugger shows for one binding. The slot a lent local holds is
/// named here, never on `SlotInfo`: a slot a program binds has one, a slot
/// lowering makes for itself does not.
pub const LocalInfo = struct {
    name: []const u8,
    /// Where the name is written.
    span: SrcSpan,
    /// The addressable storage the name holds (`#dbg_declare`), or null when
    /// it is an SSA value named by a `debug_value` (`#dbg_value`).
    slot: ?SlotId,
    /// The parameter it is, 1-based over the parameters the program declares
    /// (`this` first), or 0 for a local. A property of the binding, never of
    /// the value it holds: `var current is x` holds `x`'s value and is no
    /// parameter.
    arg: u32 = 0,
};

/// What a function parameter is, beyond its type.
pub const ParamRole = union(enum) {
    value,
    /// `@caller`: the caller's innermost open arena. The body arena is
    /// entered as its child, and a returned heap value lives in it.
    caller_arena,
    /// A `^` parameter's address; `arena` is the index of the parameter
    /// holding the arena that owns the slot.
    alias: struct { arena: u32 },
    /// The arena that owns a `^` parameter's slot.
    alias_arena,
};

pub const Function = struct {
    name: []const u8,
    /// The name as the program spells it (`f`, `Point.norm`), for debug info.
    display_name: []const u8,
    /// Where the function is declared.
    span: SrcSpan,
    /// Each statement's own start, by `SrcSpan.stmt`: where a debugger stops
    /// when it steps onto the statement.
    statements: []const SrcSpan,
    /// The entry block's parameters are the function's; `roles[i]` says what
    /// parameter `i` is.
    roles: []const ParamRole,
    ret: HIRType,
    values: []const ValueInfo,
    blocks: []const Block,
    slots: []const SlotInfo,
    /// Every name the program binds and a debugger shows: a visible parameter,
    /// `this`, a `^` parameter, a local, an `as` or match binding. A compiler
    /// temporary is not here.
    locals: []const LocalInfo,
    /// Every loop, by `SrcSpan.loop`: `loops[id - 1]`.
    loops: []const LoopInfo = &.{},

    pub fn params(self: *const Function) []const ValueId {
        return self.blocks[0].params;
    }

    pub fn typeOf(self: *const Function, value: ValueId) Type {
        return self.values[@intFromEnum(value)].ty;
    }

    pub fn callerArena(self: *const Function) ?u32 {
        for (self.roles, 0..) |role, i| {
            if (role == .caller_arena) return @intCast(i);
        }
        return null;
    }

    pub fn loop(self: *const Function, id: LoopId) ?*const LoopInfo {
        if (id == .none) return null;
        return &self.loops[@intFromEnum(id) - 1];
    }
};

/// A callee's signature, as a call site sees it.
pub const Signature = struct {
    params: []const Type,
    roles: []const ParamRole,
    ret: HIRType,
    /// The member of `ret` that is a fallible Zig function's error: its
    /// payload may be an enum too.
    zig_error: ?HIRType = null,
    /// `ret` is a struct returned as its words. The result is a struct in the
    /// caller's frame (`frame.zig`).
    by_value: bool = false,
    /// By parameter: a struct the callee keeps no pointer to, so the caller
    /// may pass one from its frame. Empty when it borrows none.
    borrows: []const bool = &.{},
    /// By parameter: a dynamic array the callee neither changes nor keeps, so
    /// the caller may pass a constant one (`empty.zig`). Empty when no call
    /// needs to know.
    reads: []const bool = &.{},

    pub fn callerArena(self: Signature) ?u32 {
        for (self.roles, 0..) |role, i| {
            if (role == .caller_arena) return @intCast(i);
        }
        return null;
    }
};

pub const Global = struct {
    /// The link name the global's storage is emitted under (mangled).
    name: []const u8,
    /// The name as the program spells it, for debug info.
    display_name: []const u8,
    ty: HIRType,
    /// Where the global is declared. A use registers the global first (in
    /// whatever function reaches it), and the declaration overwrites this.
    span: SrcSpan,
};

/// What the verifier and the printer need to know about the program around a
/// function: callee signatures, globals, and the shapes of named types.
pub const Program = struct {
    functions: []const Signature,
    function_names: []const []const u8,
    zig_functions: []const Signature,
    zig_function_names: []const []const u8,
    globals: []const Global,
    /// Field types by `StructId`.
    struct_fields: []const []const HIRType,
    /// Flattened members by `GroupId`, in the group's member order.
    group_members: []const []const HIRType,
    /// The file each `SrcSpan.module` names, by `ModuleId`: its display path
    /// (`ModuleGraph.displayPath`), never a path on this machine.
    files: []const []const u8 = &.{},
    /// Display names by id, for the textual form; an id past the end prints
    /// as the id.
    struct_names: []const []const u8 = &.{},
    enum_names: []const []const u8 = &.{},
    group_names: []const []const u8 = &.{},
    /// Canonical keys (`ModuleGraph.typeKey`) by id: the identity a runtime
    /// lookup by type uses.
    struct_keys: []const []const u8 = &.{},
    /// Field names by `StructId`, in declaration order.
    struct_field_names: []const []const []const u8 = &.{},
    /// Variant names by `EnumId`, by variant index.
    enum_variants: []const []const []const u8 = &.{},

    /// The members of a union or group, in the order its box indexes them.
    pub fn boxMembers(self: *const Program, boxed: HIRType, buf: []HIRType) ?[]const HIRType {
        switch (boxed) {
            .Union => |u| {
                if (u.members.len > buf.len) return null;
                for (u.members, 0..) |member, i| buf[i] = member.*;
                return buf[0..u.members.len];
            },
            .Group => |gid| return if (gid < self.group_members.len) self.group_members[gid] else null,
            else => return null,
        }
    }
};

/// A lowered program: every function, the program around them, and what the
/// emitter needs beyond the functions.
pub const Module = struct {
    program: Program,
    /// By `FunctionId`; `program.functions[i]` is `functions[i]`'s signature.
    functions: []const Function,
    /// By `ZigFunctionId`: whether the wrapper takes the caller's arena as a
    /// hidden first argument (`inline_zig.takesArena`).
    zig_takes_arena: []const bool,
    /// `__doxa_init`: the globals' initializers and the entry program.
    init: FunctionId,
    /// The `entry` function `__doxa_init` calls last, if the program has one:
    /// where a backtrace ends (the emitter's `__doxa_enter`).
    entry: ?FunctionId = null,
    /// Canonical keys of the struct types a reflection site reaches, sorted;
    /// those keep their runtime descriptor.
    reflected_structs: []const []const u8,
    /// A reflection site whose struct types cannot be enumerated: every
    /// struct keeps its descriptor.
    force_struct_descriptors: bool,
    /// What the arena pass removed, recorded where it decided
    /// (`arenas.zig`); `--emit-memory` reads it, and never re-derives it.
    arena_decisions: ArenaDecisions = .{},
};

/// The arena pass's removals. What it keeps is the HIR itself.
pub const ArenaDecisions = struct {
    removed_copies: []const RemovedCopy = &.{},
    dropped_arenas: []const DroppedArena = &.{},
    /// Functions whose `@caller` parameter was dropped.
    dropped_callers: []const FunctionId = &.{},
};

/// What a copy's result was for: why lowering placed a copy there.
pub const CopyReason = enum { store, global, element, argument, @"return", merge, other };

pub const RemovedCopy = struct {
    function: FunctionId,
    span: SrcSpan,
    ty: HIRType,
    why: enum {
        /// The value already lived where it was going: the copy is the value.
        outlives,
        /// Nothing used the copy.
        dead,
    },
    reason: CopyReason,
};

/// What an arena a function opens is for.
pub const ArenaRole = enum { body, loop_state, loop_body, block };

pub const DroppedArena = struct {
    function: FunctionId,
    /// Its `scope_enter`'s.
    span: SrcSpan,
    role: ArenaRole,
};

/// Call `f` with every operand of `op`, in field order.
pub fn forEachOperand(op: *const Op, ctx: anytype, comptime f: anytype) ReturnOf(f) {
    switch (op.*) {
        inline else => |payload| {
            const P = @TypeOf(payload);
            if (P == ValueId) return f(ctx, payload);
            if (@typeInfo(P) != .@"struct") return;
            inline for (std.meta.fields(P)) |field| {
                const value = @field(payload, field.name);
                switch (field.type) {
                    ValueId => try f(ctx, value),
                    ?ValueId => if (value) |v| try f(ctx, v),
                    []const ValueId => for (value) |v| try f(ctx, v),
                    else => {},
                }
            }
        },
    }
}

/// Whether `op` may leave some existing array shorter than it was. An op not
/// listed may: a call runs code this function cannot see.
pub fn mayShrinkArray(op: *const Op) bool {
    return switch (op.*) {
        .constant,
        .arith,
        .neg,
        .floor,
        .convert,
        .cmp,
        .tetra_binary,
        .tetra_not,
        .tetra_from_cond,
        .tetra_holds,
        .cond_not,
        .cond_binary,
        .box,
        .unbox,
        .repack,
        .member_test,
        .member_index,
        .str_concat,
        .str_len,
        .str_substring,
        .str_view,
        .str_set,
        .str_append,
        .str_find,
        .str_insert,
        .str_remove,
        .str_char,
        .str_to_int,
        .str_to_float,
        .str_to_byte,
        .to_string,
        .array_new,
        .array_empty,
        .array_get,
        .array_set,
        .array_len,
        .array_push,
        .array_insert,
        .array_slice,
        .array_concat,
        .array_find,
        .struct_new,
        .frame_new,
        .frame_copy,
        .arena_of,
        .field_get,
        .field_set,
        .slot_addr,
        .load,
        .store,
        .global_load,
        .global_addr,
        .global_store,
        .clone,
        .rehome,
        .debug_value,
        => false,
        else => true,
    };
}

/// `op` with every operand replaced by `map(ctx, operand)`. Operand slices are
/// copied into `alloc`.
pub fn mapOperands(alloc: std.mem.Allocator, op: Op, ctx: anytype, comptime map: anytype) (std.mem.Allocator.Error || ErrorOf(map))!Op {
    var result = op;
    switch (result) {
        inline else => |*payload| {
            const P = @TypeOf(payload.*);
            if (P == ValueId) {
                payload.* = try map(ctx, payload.*);
            } else if (@typeInfo(P) == .@"struct") {
                inline for (std.meta.fields(P)) |field| {
                    const slot = &@field(payload.*, field.name);
                    switch (field.type) {
                        ValueId => slot.* = try map(ctx, slot.*),
                        ?ValueId => if (slot.*) |v| {
                            slot.* = try map(ctx, v);
                        },
                        []const ValueId => {
                            const out = try alloc.alloc(ValueId, slot.len);
                            for (slot.*, out) |v, *o| o.* = try map(ctx, v);
                            slot.* = out;
                        },
                        else => {},
                    }
                }
            }
        },
    }
    return result;
}

fn ErrorOf(comptime f: anytype) type {
    return @typeInfo(@typeInfo(@TypeOf(f)).@"fn".return_type.?).error_union.error_set;
}

/// Call `f` with every operand of `term`, block arguments included.
pub fn forEachTermOperand(term: *const Terminator, ctx: anytype, comptime f: anytype) ReturnOf(f) {
    switch (term.*) {
        .jump => |call| for (call.args) |v| try f(ctx, v),
        .branch => |b| {
            try f(ctx, b.cond);
            for (b.then.args) |v| try f(ctx, v);
            for (b.@"else".args) |v| try f(ctx, v);
        },
        .@"switch" => |s| {
            try f(ctx, s.operand);
            for (s.cases) |case| for (case.target.args) |v| try f(ctx, v);
            for (s.default.args) |v| try f(ctx, v);
        },
        .@"return" => |v| if (v) |value| try f(ctx, value),
        .@"unreachable" => {},
        .panic, .exit, .stale_narrowing => |v| try f(ctx, v),
        .assert_fail => |a| if (a.message) |m| try f(ctx, m),
    }
}

/// The return type of a visitor passed to the `forEach*` functions, which
/// return what it returns.
fn ReturnOf(comptime f: anytype) type {
    return @typeInfo(@TypeOf(f)).@"fn".return_type.?;
}
