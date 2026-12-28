const std = @import("std");
const root_file = @import("root");
const instrument = @import("instrument.zig");
const fault = @import("fault.zig");

/// Scope arenas, the runtime half of the arena memory model
/// (`docs/memory.md`). A scope is a value the program holds: `enter(parent)`
/// opens a child of `parent`, `exit` reclaims it in O(1), and `reset` reclaims
/// everything allocated in it while keeping it open (a loop body). Every
/// allocation names the scope it is made in; there is no implicit current
/// scope. The register HIR states each arena (`docs/architecture.md`, "Arenas")
/// and its verifier checks that scopes open and close innermost first.
///
/// Under `--instrument=memcheck`, a reset or exit does not reclaim an arena's
/// buffers for reuse: it poisons them and keeps them aside (`reclaimed`), so a
/// read of a value that lived there is caught (`isReclaimed`) rather than
/// passing on reused pages. The kept bytes are capped at `reclaimed_limit`,
/// oldest freed first; a stale read into a freed buffer is not caught.
///
/// A large array buffer is not in the arena but in pages of its own
/// (`LargeBuffer`), so growing the array gives its old pages back to the
/// system at once. The scope still owns it, and frees it on reset or exit.
///
/// Entering and leaving a scope is on the path of every call that may allocate,
/// so both do little but link the node and rewind its arena. What is rare (a
/// fresh node, a second buffer, a large array) is in functions of its own,
/// called last, which spares the common path a stack frame.
///
/// Exited nodes are kept on a spare list instead of being returned to the OS,
/// so a scoped call costs no page-allocator round trip. A spare node's arena is
/// rewound and keeps at most `retained_bytes` of its buffers, and at most
/// `max_spare_nodes` nodes are kept, so the memory held for reuse is bounded
/// by their product however deep the program once recursed.
const ScopeNode = struct {
    arena: std.heap.ArenaAllocator,
    /// The large array buffers this scope owns.
    large: ?*LargeBuffer,
    /// The scope this one was opened in; null for the root. The next spare
    /// node while it is on that list.
    parent: ?*ScopeNode,
    /// The scope that was the innermost open one when this was opened.
    below: ?*ScopeNode,
    /// Under `--instrument=memtrace`, what was allocated in it and by whom.
    trace: if (instrument.memtrace) instrument.ArenaTrace else void,
};

/// One Windows allocation granule; the page allocator reserves no less.
const retained_bytes = 64 * 1024;
/// Comfortably past ordinary call depth.
const max_spare_nodes = 64;

var spare: ?*ScopeNode = null;
var spare_count: usize = 0;
/// The innermost open scope. Scopes close innermost first, so the open ones
/// are the chain from here through `below`.
var live: ?*ScopeNode = null;
var root_node: ?*ScopeNode = null;

/// Opaque handle to a scope: what an `Arena` value of the register HIR is at
/// runtime. Containers record the scope they were allocated in, so a heap
/// element stored into them can be re-homed to the same arena.
pub const Scope = opaque {};

fn nodeOf(scope: *Scope) *ScopeNode {
    return @ptrCast(@alignCast(scope));
}

fn scopeOf(node: *ScopeNode) *Scope {
    return @ptrCast(node);
}

/// The program root scope, where globals live. Created on first use and never
/// exited.
pub fn root() *Scope {
    if (root_node == null) root_node = nodeOf(openFresh(null));
    return scopeOf(root_node.?);
}

/// Open a child of `parent`.
pub inline fn enter(parent: *Scope) *Scope {
    const node = spare orelse return openFresh(nodeOf(parent));
    spare = node.parent;
    spare_count -= 1;
    return open(node, nodeOf(parent));
}

noinline fn openFresh(parent: ?*ScopeNode) *Scope {
    const node = std.heap.page_allocator.create(ScopeNode) catch fault.outOfMemory();
    node.arena = std.heap.ArenaAllocator.init(std.heap.page_allocator);
    node.large = null;
    if (instrument.memtrace) node.trace = .{};
    return open(node, parent);
}

inline fn open(node: *ScopeNode, parent: ?*ScopeNode) *Scope {
    if (instrument.memtrace) node.trace.open(parent == null);
    node.parent = parent;
    node.below = live;
    live = node;
    return scopeOf(node);
}

/// Close `scope`, the innermost open one, reclaiming everything allocated in
/// it.
pub inline fn exit(scope: *Scope) void {
    const node = nodeOf(scope);
    std.debug.assert(live == node);
    live = node.below;
    if (instrument.memtrace) node.trace.reclaimed(capacityOf(node), .exit);
    if (instrument.memcheck or node.large != null or spare_count == max_spare_nodes or !rewind(&node.arena, retained_bytes)) return retire(node);
    keepSpare(node);
}

inline fn keepSpare(node: *ScopeNode) void {
    node.parent = spare;
    spare = node;
    spare_count += 1;
}

/// The rest of `exit` for a node that needs more than its buffer rewound.
noinline fn retire(node: *ScopeNode) void {
    freeLargeBuffers(node);
    if (instrument.memcheck) bury(node);
    if (spare_count == max_spare_nodes) {
        node.arena.deinit();
        std.heap.page_allocator.destroy(node);
        return;
    }
    _ = node.arena.reset(.{ .retain_with_limit = retained_bytes });
    keepSpare(node);
}

/// Reclaim every allocation in `scope` while keeping it open, with its
/// arena's buffers, for reuse: the physical form of a scope whose lifetime repeats
/// (a loop body).
pub inline fn reset(scope: *Scope) void {
    const node = nodeOf(scope);
    if (instrument.memtrace) node.trace.reclaimed(capacityOf(node), .reset);
    if (instrument.memcheck or node.large != null or !rewind(&node.arena, null)) clear(node);
}

/// The rest of `reset` for a node that needs more than its buffer rewound.
noinline fn clear(node: *ScopeNode) void {
    freeLargeBuffers(node);
    if (instrument.memcheck) return bury(node);
    _ = node.arena.reset(.retain_capacity);
}

/// The poison a reclaimed buffer is filled with.
pub const poison: u8 = 0xDD;
const reclaimed_limit = 256 * 1024 * 1024;

const Reclaimed = struct { start: usize, len: usize };
/// Oldest first.
var reclaimed: std.ArrayListUnmanaged(Reclaimed) = .empty;
var reclaimed_bytes: usize = 0;

/// Take every buffer `node`'s arena has handed out, poison it, and keep it
/// aside; the arena starts over with fresh ones.
fn bury(node: *ScopeNode) void {
    var buf = node.arena.state.used_list;
    node.arena.state.used_list = null;
    while (buf) |b| {
        const next = b.next;
        const size = bufferSize(b);
        const bytes = @as([*]u8, @ptrCast(b))[0..size];
        buryBytes(bytes);
        buf = next;
    }
}

/// Poison page-allocated `bytes` and keep them aside, freeing the oldest kept
/// bytes past the limit.
fn buryBytes(bytes: []u8) void {
    @memset(bytes, poison);
    reclaimed.append(std.heap.page_allocator, .{ .start = @intFromPtr(bytes.ptr), .len = bytes.len }) catch fault.outOfMemory();
    reclaimed_bytes += bytes.len;
    while (reclaimed_bytes > reclaimed_limit) {
        const oldest = reclaimed.orderedRemove(0);
        reclaimed_bytes -= oldest.len;
        std.heap.page_allocator.rawFree(@as([*]u8, @ptrFromInt(oldest.start))[0..oldest.len], .of(usize), @returnAddress());
    }
}

/// Whether `ptr` points into memory an arena has reclaimed (memcheck only).
pub fn isReclaimed(ptr: *const anyopaque) bool {
    const addr = @intFromPtr(ptr);
    var i = reclaimed.items.len;
    while (i > 0) {
        i -= 1;
        const r = reclaimed.items[i];
        if (addr >= r.start and addr < r.start + r.len) return true;
    }
    return false;
}

/// Do what `arena.reset` would when that is only to rewind the one buffer the
/// arena has, of at most `limit` bytes: nothing was allocated since the last
/// reset, or it all fit in that buffer. False, with nothing done, when there
/// is more to it. Most scopes allocate little or nothing, and this spares them
/// the reset's walks of both buffer lists.
inline fn rewind(arena: *std.heap.ArenaAllocator, limit: ?usize) bool {
    if (arena.state.free_list != null) return false;
    const first = arena.state.used_list orelse return true;
    if (first.next != null) return false;
    // `limit` is what a reset keeps, which does not count the buffer's header.
    if (limit) |most| if (bufferSize(first) > most + @sizeOf(@TypeOf(first.*))) return false;
    first.end_index = 0;
    return true;
}

/// The bytes of an arena's buffer, header included. The low bit of its `size`
/// is the arena's resize flag, not size.
inline fn bufferSize(buffer: anytype) usize {
    return @as(usize, @bitCast(buffer.size)) & ~@as(usize, 1);
}

pub fn allocator(scope: *Scope) std.mem.Allocator {
    if (instrument.memtrace) return .{ .ptr = nodeOf(scope), .vtable = &traced };
    return nodeOf(scope).arena.allocator();
}

/// The bytes the root arena holds from the system: what globals retain.
pub fn rootCapacity() usize {
    return capacityOf(nodeOf(root()));
}

/// The bytes `node` holds from the system: its arena's and its large buffers'.
fn capacityOf(node: *const ScopeNode) usize {
    var bytes = node.arena.queryCapacity();
    var it = node.large;
    while (it) |buffer| : (it = buffer.next) bytes += buffer.size;
    return bytes;
}

/// Under memtrace, an arena's allocator counts what it hands out, however it
/// is reached (an allocation, a buffer grown or shrunk in place), to the
/// running site.
/// A free is the arena's no-op and is not counted: an arena gives back only
/// on reset or exit. A large array buffer is counted where it is made and
/// freed (`growBuffer`).
const traced: std.mem.Allocator.VTable = .{
    .alloc = struct {
        fn f(ctx: *anyopaque, len: usize, alignment: std.mem.Alignment, ret_addr: usize) ?[*]u8 {
            const node: *ScopeNode = @ptrCast(@alignCast(ctx));
            const mem = node.arena.allocator().rawAlloc(len, alignment, ret_addr) orelse return null;
            node.trace.allocated(len, .new);
            return mem;
        }
    }.f,
    .resize = struct {
        fn f(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ret_addr: usize) bool {
            const node: *ScopeNode = @ptrCast(@alignCast(ctx));
            if (!node.arena.allocator().rawResize(memory, alignment, new_len, ret_addr)) return false;
            if (new_len > memory.len) node.trace.allocated(new_len - memory.len, .grown) else node.trace.shrunk(memory.len - new_len);
            return true;
        }
    }.f,
    .remap = struct {
        fn f(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, new_len: usize, ret_addr: usize) ?[*]u8 {
            const node: *ScopeNode = @ptrCast(@alignCast(ctx));
            const mem = node.arena.allocator().rawRemap(memory, alignment, new_len, ret_addr) orelse return null;
            if (new_len > memory.len) node.trace.allocated(new_len - memory.len, .grown) else node.trace.shrunk(memory.len - new_len);
            return mem;
        }
    }.f,
    .free = struct {
        fn f(ctx: *anyopaque, memory: []u8, alignment: std.mem.Alignment, ret_addr: usize) void {
            const node: *ScopeNode = @ptrCast(@alignCast(ctx));
            node.arena.allocator().rawFree(memory, alignment, ret_addr);
        }
    }.f,
};

/// True when `child` is `ancestor` or a scope opened inside it: a value in
/// `ancestor` outlives `child`. This is `rehome`'s test, the one copy decided
/// at runtime — for a value whose arena the compiler cannot name.
pub fn isEqualOrDescendant(child: *Scope, ancestor: ?*Scope) bool {
    const anc = nodeOf(ancestor orelse return false);
    var node: ?*ScopeNode = nodeOf(child);
    while (node) |n| : (node = n.parent) {
        if (n == anc) return true;
    }
    return false;
}

/// The open scope whose arena holds `ptr`, or null when none does (the
/// address is on the stack, in a global, or inside an allocation such as a
/// fixed array's buffer that was not handed out by an arena). Walks every open
/// scope's buffers, so it is for the rare paths that need an owner they were
/// not told, not for every allocation.
pub fn ownerOf(ptr: *const anyopaque) ?*Scope {
    const addr = @intFromPtr(ptr);
    var node = live;
    while (node) |n| : (node = n.below) {
        var large = n.large;
        while (large) |b| : (large = b.next) {
            const start = @intFromPtr(b);
            if (addr >= start and addr < start + b.size) return scopeOf(n);
        }
        var buf = n.arena.state.used_list;
        while (buf) |b| : (buf = b.next) {
            const size = bufferSize(b);
            const start = @intFromPtr(b);
            if (addr >= start and addr < start + size) return scopeOf(n);
        }
    }
    return null;
}

/// `len` bytes from the buffer in use, or null when it has no room for them.
/// The arena's own `alloc` does the same with atomic instructions, which a
/// program of one thread has no need of.
inline fn bump(arena: *std.heap.ArenaAllocator, len: usize, alignment: std.mem.Alignment) ?[*]u8 {
    const buffer = arena.state.used_list orelse return null;
    const bytes = @intFromPtr(buffer) + @sizeOf(@TypeOf(buffer.*));
    const end = @intFromPtr(buffer) + bufferSize(buffer);
    const start = alignment.forward(bytes + buffer.end_index);
    // `end_index` may lie past the end after an allocation that did not fit.
    if (start >= end or len > end - start) return null;
    buffer.end_index = start + len - bytes;
    return @ptrFromInt(start);
}

pub fn alloc(scope: *Scope, len: usize, alignment: std.mem.Alignment, ret_addr: usize) [*]u8 {
    // An empty allocation owns no bytes: any aligned, non-null address will
    // do, and the arena is not asked for one.
    if (len == 0) return @ptrFromInt(alignment.toByteUnits());
    if (!instrument.memtrace) if (bump(&nodeOf(scope).arena, len, alignment)) |mem| return mem;
    return allocator(scope).rawAlloc(len, alignment, ret_addr) orelse fault.outOfMemory();
}

pub fn create(scope: *Scope, comptime T: type) *T {
    return @ptrCast(@alignCast(alloc(scope, @sizeOf(T), .fromByteUnits(@alignOf(T)), @returnAddress())));
}

pub fn allocSlice(scope: *Scope, comptime T: type, n: usize) []T {
    const raw = alloc(scope, @sizeOf(T) * n, .fromByteUnits(@alignOf(T)), @returnAddress());
    return @as([*]T, @ptrCast(@alignCast(raw)))[0..n];
}

/// The default of `--large-array-kib=`. A lower one frees the old buffers of
/// growing arrays sooner, but a loop that builds an array past it takes fresh
/// pages every iteration instead of reusing its arena's.
pub const default_large_array_kib = 1024;
/// What `--large-array-kib=` accepts; the most still fits a 32-bit `usize`.
pub const max_large_array_kib = 1024 * 1024;

/// An array buffer of at least this many bytes gets pages of its own. The
/// generated root declares the size when the build chose one.
pub const large_buffer_bytes: usize = 1024 * @as(usize, if (@hasDecl(root_file, "doxa_large_array_kib")) root_file.doxa_large_array_kib else default_large_array_kib);

/// The header of a large array buffer, at the start of its pages; the elements
/// follow it.
const LargeBuffer = struct {
    /// The scope's other large buffers.
    prev: ?*LargeBuffer,
    next: ?*LargeBuffer,
    /// The bytes allocated, this header included.
    size: usize,
    /// Under `--instrument=memtrace`, the site its bytes are counted to.
    site: if (instrument.memtrace) u32 else void,

    fn of(elements: [*]u8) *LargeBuffer {
        return @ptrCast(@alignCast(elements - @sizeOf(LargeBuffer)));
    }

    fn pages(self: *LargeBuffer) []u8 {
        return @as([*]u8, @ptrCast(self))[0..self.size];
    }

    fn link(self: *LargeBuffer, node: *ScopeNode) void {
        self.prev = null;
        self.next = node.large;
        if (node.large) |first| first.prev = self;
        node.large = self;
    }

    fn unlink(self: *LargeBuffer, node: *ScopeNode) void {
        if (self.prev) |prev| prev.next = self.next else node.large = self.next;
        if (self.next) |next| next.prev = self.prev;
    }

    fn free(self: *LargeBuffer) void {
        if (instrument.memcheck) return buryBytes(self.pages());
        std.heap.page_allocator.rawFree(self.pages(), .of(LargeBuffer), @returnAddress());
    }
};

/// An array's element buffer of `len` bytes in `scope`, 8-byte aligned so that
/// string and box elements are too. Its bytes are not initialized. Only
/// `growBuffer` may replace it.
pub fn allocBuffer(scope: *Scope, len: usize, ret_addr: usize) [*]u8 {
    if (len < large_buffer_bytes) return alloc(scope, len, .@"8", ret_addr);
    const size = std.math.add(usize, len, @sizeOf(LargeBuffer)) catch fault.outOfMemory();
    const raw = std.heap.page_allocator.rawAlloc(size, .of(LargeBuffer), ret_addr) orelse fault.outOfMemory();
    return adoptPages(nodeOf(scope), raw, size);
}

/// Make `size` bytes of pages at `raw` a large buffer of `node`, and return
/// where its elements go.
fn adoptPages(node: *ScopeNode, raw: [*]u8, size: usize) [*]u8 {
    const buffer: *LargeBuffer = @ptrCast(@alignCast(raw));
    buffer.size = size;
    if (instrument.memtrace) {
        buffer.site = instrument.currentSite();
        node.trace.allocated(size - @sizeOf(LargeBuffer), .new);
    }
    buffer.link(node);
    return raw + @sizeOf(LargeBuffer);
}

/// Move the array buffer `old`, made by `allocBuffer` in `scope`, to one of
/// `new_len` bytes, keeping its first `used` bytes; the rest are not
/// initialized. A large `old` goes back to the system, so nothing may still
/// point into it. The system moves its pages without a copy where it can.
pub fn growBuffer(scope: *Scope, old: []u8, used: usize, new_len: usize, ret_addr: usize) [*]u8 {
    if (old.len < large_buffer_bytes) {
        const new = allocBuffer(scope, new_len, ret_addr);
        @memcpy(new[0..used], old[0..used]);
        return new;
    }
    const node = nodeOf(scope);
    const buffer = LargeBuffer.of(old.ptr);
    buffer.unlink(node);
    const site = buffer.site;
    // Memcheck keeps the old bytes, poisoned, so they cannot move.
    if (!instrument.memcheck) {
        const size = std.math.add(usize, new_len, @sizeOf(LargeBuffer)) catch fault.outOfMemory();
        if (std.heap.page_allocator.rawRemap(buffer.pages(), .of(LargeBuffer), size, ret_addr)) |raw| {
            if (instrument.memtrace) node.trace.freed(site, old.len);
            return adoptPages(node, raw, size);
        }
    }
    const new = allocBuffer(scope, new_len, ret_addr);
    @memcpy(new[0..used], old[0..used]);
    buffer.free();
    if (instrument.memtrace) node.trace.freed(site, old.len);
    return new;
}

fn freeLargeBuffers(node: *ScopeNode) void {
    var it = node.large;
    node.large = null;
    while (it) |buffer| {
        it = buffer.next;
        buffer.free();
    }
}

/// The least capacity a growable buffer (an array, a string buffer) is given.
pub const min_capacity: u64 = 8;

/// The capacity a growable buffer of `current` moves to when it must hold
/// `required`: the least doubling of `current` (at least `min_capacity`) that
/// does. An old buffer in the arena is abandoned until the scope is reclaimed,
/// so the bytes a buffer leaves behind stay below what it holds. A large
/// array buffer leaves none behind (`growBuffer`).
pub fn grownCapacity(current: u64, required: u64) u64 {
    var cap: u64 = if (current == 0) min_capacity else current;
    while (cap < required) cap = std.math.mul(u64, cap, 2) catch return required;
    return cap;
}

test "memcheck: a buried arena's memory is poisoned, kept and recognised" {
    const scope = enter(root());
    defer exit(scope);
    const before = allocSlice(scope, u8, 64);
    @memset(before, 7);
    try std.testing.expect(!isReclaimed(before.ptr));

    bury(nodeOf(scope));
    try std.testing.expect(isReclaimed(before.ptr));
    try std.testing.expectEqual(poison, before[0]);
    // The arena carries on with fresh memory, which is live.
    const after = allocSlice(scope, u8, 64);
    try std.testing.expect(!isReclaimed(after.ptr));
}

test "allocations are aligned, apart, and move on to a new buffer when one is full" {
    const scope = enter(root());
    defer exit(scope);
    var last: usize = 0;
    for (0..2000) |i| {
        const bytes = allocSlice(scope, u8, 1 + i % 7);
        @memset(bytes, @truncate(i));
        const word = create(scope, u64);
        word.* = i;
        try std.testing.expect(std.mem.isAligned(@intFromPtr(word), 8));
        for (bytes) |b| try std.testing.expectEqual(@as(u8, @truncate(i)), b);
        if (last != 0) try std.testing.expectEqual(i - 1, @as(*const u64, @ptrFromInt(last)).*);
        last = @intFromPtr(word);
        try std.testing.expectEqual(@as(?*Scope, scope), ownerOf(word));
    }
}

test "reset keeps the scope open for reuse" {
    const scope = enter(root());
    defer exit(scope);

    _ = allocSlice(scope, u8, 128);
    reset(scope);
    try std.testing.expectEqual(@as(usize, 0), nodeOf(scope).arena.state.used_list.?.end_index);
    _ = allocSlice(scope, u8, 128);
}

test "a reset gathers several buffers into one, which the next rewinds in place" {
    const scope = enter(root());
    defer exit(scope);
    const arena = &nodeOf(scope).arena;
    const allocateAll = struct {
        fn f(s: *Scope) [*]u8 {
            const first = allocSlice(s, u8, 3000);
            for (0..40) |_| @memset(allocSlice(s, u8, 5000), 1);
            return first.ptr;
        }
    }.f;
    _ = allocateAll(scope);
    reset(scope);
    const kept = arena.queryCapacity();
    try std.testing.expect(rewind(arena, null));
    try std.testing.expectEqual(kept, arena.queryCapacity());
    // The arena's own bytes are handed out again.
    const again = allocateAll(scope);
    reset(scope);
    try std.testing.expectEqual(again, allocSlice(scope, u8, 3000).ptr);
}

test "a grown large buffer keeps its elements and leaves nothing behind" {
    const scope = enter(root());
    const node = nodeOf(scope);
    var len: usize = large_buffer_bytes / 2;
    var buf = allocBuffer(scope, len, @returnAddress())[0..len];
    try std.testing.expectEqual(@as(?*LargeBuffer, null), node.large);
    // Neighbours in the list, which a moved buffer must stay linked to.
    const before = allocBuffer(scope, large_buffer_bytes, @returnAddress());
    @memset(buf, 7);
    while (len < 16 * large_buffer_bytes) : (len *= 2) {
        buf = growBuffer(scope, buf, len, 2 * len, @returnAddress())[0 .. 2 * len];
        for (buf[0..len]) |b| try std.testing.expectEqual(@as(u8, 7), b);
        @memset(buf[len..], 7);
        if (len == large_buffer_bytes) _ = allocBuffer(scope, large_buffer_bytes, @returnAddress());
    }
    _ = growBuffer(scope, before[0..large_buffer_bytes], 0, 2 * large_buffer_bytes, @returnAddress());

    var count: usize = 0;
    var bytes: usize = 0;
    var it = node.large;
    while (it) |b| : (it = b.next) {
        count += 1;
        bytes += b.size - @sizeOf(LargeBuffer);
    }
    try std.testing.expectEqual(@as(usize, 3), count);
    try std.testing.expectEqual(@as(usize, (16 + 1 + 2) * large_buffer_bytes), bytes);
    try std.testing.expectEqual(@as(?*Scope, scope), ownerOf(&buf[len - 1]));

    reset(scope);
    try std.testing.expectEqual(@as(?*LargeBuffer, null), node.large);
    _ = allocBuffer(scope, large_buffer_bytes, @returnAddress());
    exit(scope);
    try std.testing.expectEqual(@as(?*LargeBuffer, null), node.large);
}

test "ownerOf finds the scope whose arena holds an allocation" {
    const outer = enter(root());
    defer exit(outer);
    const in_outer = create(outer, u64);

    const inner = enter(outer);
    defer exit(inner);
    const in_inner = create(inner, u64);

    try std.testing.expectEqual(@as(?*Scope, outer), ownerOf(in_outer));
    try std.testing.expectEqual(@as(?*Scope, inner), ownerOf(in_inner));
    var on_stack: u64 = 0;
    try std.testing.expectEqual(@as(?*Scope, null), ownerOf(&on_stack));
}

test "an exited scope is not an owner" {
    const outer = enter(root());
    defer exit(outer);
    const inner = enter(outer);
    const in_inner = create(inner, u64);
    exit(inner);
    // The exited node keeps its rewound buffer on the spare list, but it is
    // no longer open, so nothing in it has an owner.
    try std.testing.expectEqual(@as(?*Scope, null), ownerOf(in_inner));
}

test "a child descends from its parent and the root" {
    const outer = enter(root());
    defer exit(outer);
    const inner = enter(outer);
    defer exit(inner);

    try std.testing.expect(isEqualOrDescendant(inner, outer));
    try std.testing.expect(isEqualOrDescendant(inner, root()));
    try std.testing.expect(isEqualOrDescendant(inner, inner));
    try std.testing.expect(!isEqualOrDescendant(outer, inner));
}

test "an exited scope node is reused by the next enter" {
    const first = enter(root());
    exit(first);

    const second = enter(root());
    defer exit(second);
    try std.testing.expectEqual(first, second);
}

test "a reused scope keeps at most retained_bytes" {
    const first = enter(root());
    _ = allocSlice(first, u8, 4 * retained_bytes);
    exit(first);

    const second = enter(root());
    defer exit(second);
    try std.testing.expect(nodeOf(second).arena.queryCapacity() <= retained_bytes);
}

test "a scope rewound by a loop reset still sheds its excess on exit" {
    const first = enter(root());
    _ = allocSlice(first, u8, 4 * retained_bytes);
    reset(first);
    exit(first);

    const second = enter(root());
    defer exit(second);
    try std.testing.expect(nodeOf(second).arena.queryCapacity() <= retained_bytes);
}

test "the spare list never grows past max_spare_nodes" {
    const depth = max_spare_nodes + 16;
    var scopes: [depth]*Scope = undefined;
    var parent = root();
    for (&scopes) |*scope| {
        scope.* = enter(parent);
        parent = scope.*;
    }
    var i: usize = depth;
    while (i > 0) {
        i -= 1;
        exit(scopes[i]);
    }

    try std.testing.expectEqual(@as(usize, max_spare_nodes), spare_count);
}
