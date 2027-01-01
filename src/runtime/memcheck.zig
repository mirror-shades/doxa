//! `--instrument=memcheck` (`docs/debugging.md`, "Checking memory"): finds a
//! use of memory after its arena reclaimed it.
//!
//! An arena's buffers are not reused when it is reclaimed. They go into a
//! quarantine, where their pages give their memory back to the system but keep
//! their addresses, and any access traps. So a stale use is caught wherever it
//! happens: in the program, in the runtime, or in a Zig function that kept a
//! slice it was only lent. The program also asks before each read of a string,
//! array or struct (`doxa_memcheck`), which names the read exactly and is all
//! there is on a target whose pages cannot be protected.
//!
//! The program names the site it is running (`doxa_memcheck_site`), so each
//! allocation, and each reclaim, is known by its place in the source. A report
//! then says where the memory was used, where it was allocated, and what
//! reclaimed it.

const std = @import("std");
const builtin = @import("builtin");
const instrument = @import("instrument.zig");
const fault = @import("fault.zig");
const Allocator = std.mem.Allocator;
const Site = fault.DoxaFaultSite;

const enabled = instrument.memcheck;

/// The site whose work is running, stored by the program before each
/// instruction that may allocate, reclaim or read.
var doxa_memcheck_site: ?*const Site = null;

comptime {
    if (enabled) {
        @export(&doxa_memcheck_site, .{ .name = "doxa_memcheck_site" });
        @export(&checkRead, .{ .name = "doxa_memcheck" });
    }
}

/// The running site, for a fault the runtime raises itself.
pub fn site() ?*const Site {
    return if (enabled) doxa_memcheck_site else null;
}

/// Why an arena gave its memory up.
pub const How = enum {
    /// It was closed: its function or block ended.
    exit,
    /// It was reset: an iteration of its loop ended.
    reset,
    /// Nothing was reclaimed but the old buffer of an array that grew.
    grown,

    pub fn words(how: How) []const u8 {
        return switch (how) {
            .exit => "when the function or block it belonged to ended",
            .reset => "when an iteration of its loop ended",
            .grown => "when the array it held grew",
        };
    }
};

/// Allocations from `address` on, until the next entry of the same buffer, were
/// made by `made`.
const Made = struct { address: usize, made: ?*const Site };

/// What an open arena remembers of its allocations.
pub const ArenaLog = struct {
    entries: std.ArrayList(Made) = .empty,

    /// `address` was allocated by the running site, in a buffer spanning
    /// `[start, end)`. Allocations of a buffer go upwards, so a run of one
    /// site's is one entry.
    pub fn allocated(log: *ArenaLog, address: usize, start: usize, end: usize) void {
        if (log.entries.items.len > 0) {
            const last = log.entries.items[log.entries.items.len - 1];
            if (last.made == doxa_memcheck_site and last.address >= start and last.address <= address and address < end) return;
        }
        log.entries.append(std.heap.page_allocator, .{ .address = address, .made = doxa_memcheck_site }) catch fault.outOfMemory();
    }

    pub fn deinit(log: *ArenaLog) void {
        log.entries.deinit(std.heap.page_allocator);
        log.* = .{};
    }
};

/// What a buffer holds where its pages could not be made to trap.
const poison: u8 = 0xDD;

/// What the quarantine may hold. Past any of these the oldest buffers go back
/// to the system, and a later use of one is not caught.
const Limits = struct {
    /// Address space, not memory: a quarantined page holds none.
    bytes: usize = if (@bitSizeOf(usize) < 64) 64 << 20 else 1 << 30,
    /// Each buffer may split a mapping, and Linux allows a process 65,530.
    buffers: usize = 30_000,
    /// The record of who allocated what.
    entries: usize = 4 << 20,
};

/// A first-in, first-out list whose items keep their number as others leave.
fn Queue(comptime T: type) type {
    return struct {
        const Self = @This();

        items: std.ArrayList(T) = .empty,
        /// Items at the front of `items` that have left.
        left: usize = 0,
        /// The number of `items[0]`.
        first: usize = 0,

        fn len(queue: *const Self) usize {
            return queue.items.items.len - queue.left;
        }

        /// The number the next item will have.
        fn next(queue: *const Self) usize {
            return queue.first + queue.items.items.len;
        }

        fn at(queue: *Self, number: usize) *T {
            return &queue.items.items[number - queue.first];
        }

        fn front(queue: *Self) *T {
            return &queue.items.items[queue.left];
        }

        fn append(queue: *Self, gpa: Allocator, new: []const T) Allocator.Error!void {
            try queue.items.appendSlice(gpa, new);
        }

        fn drop(queue: *Self, count: usize) void {
            queue.left += count;
            // Moving what stays costs no more than what has left did.
            if (queue.left < 1024 or queue.left * 2 < queue.items.items.len) return;
            const kept = queue.len();
            std.mem.copyForwards(T, queue.items.items[0..kept], queue.items.items[queue.left..]);
            queue.items.shrinkRetainingCapacity(kept);
            queue.first += queue.left;
            queue.left = 0;
        }

        fn deinit(queue: *Self, gpa: Allocator) void {
            queue.items.deinit(gpa);
        }
    };
}

pub const Quarantine = struct {
    gpa: Allocator = std.heap.page_allocator,
    limits: Limits = .{},
    buffers: Queue(Buffer) = .{},
    burials: Queue(Burial) = .{},
    entries: Queue(Made) = .{},
    /// The number of the buffer each quarantined page belongs to.
    pages: std.AutoHashMapUnmanaged(usize, usize) = .empty,
    bytes: usize = 0,
    /// Buffers given back to the system to stay within `limits`.
    forgotten: u64 = 0,

    const Buffer = struct {
        bytes: []u8,
        burial: usize,

        /// The whole pages it was given: no other allocation shares them.
        fn span(buffer: Buffer) usize {
            return std.mem.alignForward(usize, buffer.bytes.len, std.heap.pageSize());
        }
    };

    /// What was reclaimed together: some buffers, and who allocated in them.
    const Burial = struct {
        entries: usize,
        entry_count: usize,
        buffers: usize = 0,
        reclaimed: ?*const Site,
        how: How,
    };

    /// Start a burial, which each `bury` until the next adds a buffer to.
    fn open(q: *Quarantine, log: []const Made, how: How) Allocator.Error!void {
        const first = q.entries.next();
        try q.entries.append(q.gpa, log);
        try q.burials.append(q.gpa, &.{.{ .entries = first, .entry_count = log.len, .reclaimed = doxa_memcheck_site, .how = how }});
    }

    /// Take `bytes`, whole pages from the page allocator.
    fn bury(q: *Quarantine, bytes: []u8) Allocator.Error!void {
        const number = q.buffers.next();
        const buffer: Buffer = .{ .bytes = bytes, .burial = q.burials.next() - 1 };
        try q.buffers.append(q.gpa, &.{buffer});
        q.burials.at(buffer.burial).buffers += 1;
        var page: usize = @intFromPtr(bytes.ptr);
        const end = page + buffer.span();
        while (page < end) : (page += std.heap.pageSize()) try q.pages.put(q.gpa, page, number);
        q.bytes += buffer.span();
        if (!protect(bytes.ptr, buffer.span())) @memset(bytes, poison);
    }

    /// Give back the oldest buffers until the rest are within `limits`.
    fn trim(q: *Quarantine) void {
        while (q.buffers.len() > 0 and
            (q.bytes > q.limits.bytes or q.buffers.len() > q.limits.buffers or q.entries.len() > q.limits.entries))
        {
            const buffer = q.buffers.front().*;
            q.buffers.drop(1);
            q.bytes -= buffer.span();
            q.forgotten += 1;
            var page: usize = @intFromPtr(buffer.bytes.ptr);
            const end = page + buffer.span();
            while (page < end) : (page += std.heap.pageSize()) _ = q.pages.remove(page);
            std.heap.page_allocator.rawFree(buffer.bytes, .fromByteUnits(std.heap.page_size_min), @returnAddress());
            const burial = q.burials.at(buffer.burial);
            burial.buffers -= 1;
            // Buffers leave in the order they came, and so do burials.
            if (burial.buffers == 0) {
                q.entries.drop(burial.entry_count);
                q.burials.drop(1);
            }
        }
    }

    fn holds(q: *const Quarantine, address: usize) bool {
        return q.pages.contains(std.mem.alignBackward(usize, address, std.heap.pageSize()));
    }

    /// Who allocated the reclaimed memory at `address`, and what reclaimed it.
    fn find(q: *Quarantine, address: usize) ?Use {
        const number = q.pages.get(std.mem.alignBackward(usize, address, std.heap.pageSize())) orelse return null;
        const buffer = q.buffers.at(number);
        const burial = q.burials.at(buffer.burial);
        var use: Use = .{ .made = null, .reclaimed = burial.reclaimed, .how = burial.how };
        var nearest = @intFromPtr(buffer.bytes.ptr);
        for (0..burial.entry_count) |i| {
            const entry = q.entries.at(burial.entries + i);
            // The later of two at one address: the first was given back.
            if (entry.address < nearest or entry.address > address) continue;
            nearest = entry.address;
            use.made = entry.made;
        }
        return use;
    }

    fn deinit(q: *Quarantine) void {
        q.limits.buffers = 0;
        q.trim();
        q.buffers.deinit(q.gpa);
        q.burials.deinit(q.gpa);
        q.entries.deinit(q.gpa);
        q.pages.deinit(q.gpa);
    }
};

/// Make any access to these pages trap, and give back the memory behind them.
/// False when the system will not, or this target has no such thing.
fn protect(ptr: [*]u8, len: usize) bool {
    switch (builtin.os.tag) {
        .linux, .macos => {
            // A new mapping in place of the old one, in one step.
            const placed = std.posix.mmap(@alignCast(ptr), len, .{}, .{ .TYPE = .PRIVATE, .ANONYMOUS = true, .FIXED = true }, -1, 0) catch return false;
            std.debug.assert(placed.ptr == ptr);
            return true;
        },
        .windows => {
            const windows = std.os.windows;
            var base: ?*anyopaque = ptr;
            var size: windows.SIZE_T = len;
            return windows.ntdll.NtFreeVirtualMemory(windows.GetCurrentProcess(), @ptrCast(&base), &size, .{ .DECOMMIT = true }) == .SUCCESS;
        },
        else => return false,
    }
}

/// The program's quarantine. Only the thread that runs the program allocates
/// in arenas, so only it changes this.
var quarantine: Quarantine = .{};
var reads: u64 = 0;
var reclaims: u64 = 0;

/// An arena is being reclaimed. Each of its buffers follows, through `bury`,
/// and then `trim`.
pub fn reclaim(log: *ArenaLog, how: How) void {
    reclaims += 1;
    quarantine.open(log.entries.items, how) catch fault.outOfMemory();
    log.entries.clearRetainingCapacity();
}

/// The old buffer of an array that grew, allocated by `made`.
pub fn outgrown(bytes: []u8, made: ?*const Site) void {
    quarantine.open(&.{.{ .address = @intFromPtr(bytes.ptr), .made = made }}, .grown) catch fault.outOfMemory();
    bury(bytes);
    trim();
}

pub fn bury(bytes: []u8) void {
    quarantine.bury(bytes) catch fault.outOfMemory();
}

pub fn trim() void {
    quarantine.trim();
}

/// The program is about to read through `ptr`, at `at`.
fn checkRead(ptr: ?*const anyopaque, at: *const Site) callconv(.c) void {
    doxa_memcheck_site = at;
    reads += 1;
    const address = @intFromPtr(ptr orelse return);
    if (!quarantine.holds(address)) return;
    failed = quarantine.find(address);
    fault.doxa_fault(at, null, 0, 0, 0);
}

/// A trap at `address`: when it was a use of reclaimed memory, what is known of
/// it is kept for the report. `on_program_thread` says whether the running site
/// is the trapped thread's.
pub fn trapped(address: usize, on_program_thread: bool) ?Trapped {
    if (!enabled) return null;
    failed = quarantine.find(address) orelse return null;
    const at = if (on_program_thread) doxa_memcheck_site else null;
    // Off the program's thread, only Zig runs.
    return .{ .site = at, .kind = if (at) |s| @enumFromInt(s.kind) else .zig_use_after_reclaim };
}

pub const Trapped = struct { site: ?*const Site, kind: fault.FaultKind };

const Use = struct {
    made: ?*const Site,
    reclaimed: ?*const Site,
    how: How,
};

/// The use of reclaimed memory that ended the program.
var failed: ?Use = null;
var failed_at: ?*const Site = null;
var failed_kind: ?fault.FaultKind = null;

/// After a fault's line: where the memory came from, and whose fault it is.
pub fn explain(kind: fault.FaultKind, at: ?*const Site) void {
    if (!enabled) return;
    switch (kind) {
        .use_after_reclaim, .zig_use_after_reclaim, .string_rewritten, .zig_wrote_argument => {},
        else => return,
    }
    failed_kind = kind;
    failed_at = at;
    if (failed) |use| {
        if (use.made) |made| line("  allocated at ", made, "\n");
        if (use.reclaimed) |reclaimed| {
            line("  reclaimed at ", reclaimed, ", ");
            fault.writeStderr(use.how.words());
            fault.writeStderr("\n");
        }
    }
    fault.writeStderr("  ");
    fault.writeStderr(advice(kind, if (at) |s| std.mem.span(s.file) else ""));
    fault.writeStderr("\n");
}

/// What to do about a fault of `kind` in `file`.
pub fn advice(kind: fault.FaultKind, file: []const u8) []const u8 {
    if (!std.mem.startsWith(u8, file, "std//")) switch (kind) {
        .zig_use_after_reclaim => return "A Zig function may use what it is given only until it returns. Copy what it keeps.",
        .zig_wrote_argument => return "A Zig function may only read the strings and arrays it is given. Copy what it changes.",
        else => {},
    };
    return "This is a bug in Doxa, not in the program. Please report it.";
}

fn line(before: []const u8, at: *const Site, after: []const u8) void {
    var buffer: [48]u8 = undefined;
    fault.writeStderr(before);
    fault.writeStderr(std.mem.span(at.file));
    fault.writeStderr(std.fmt.bufPrint(&buffer, ":{d}:{d}", .{ at.line, at.column }) catch unreachable);
    fault.writeStderr(after);
}

/// The `.profdata` lines a report reads the result from
/// (`src/instrument/report.zig`): what was checked, then the fault that ended
/// the program, if one of memcheck's did.
pub fn writeResult(w: *std.Io.Writer) std.Io.Writer.Error!void {
    if (!enabled) return;
    try w.print("memcheck\t{d}\t{d}\t{d}\n", .{ reads, reclaims, quarantine.forgotten });
    const kind = failed_kind orelse return;
    try w.print("memcheck-fault\t{s}\t", .{@tagName(kind)});
    try writeSite(w, failed_at);
    try w.writeAll("\t");
    try writeSite(w, if (failed) |use| use.made else null);
    try w.writeAll("\t");
    try writeSite(w, if (failed) |use| use.reclaimed else null);
    try w.print("\t{s}\n", .{if (failed) |use| @tagName(use.how) else ""});
}

fn writeSite(w: *std.Io.Writer, maybe: ?*const Site) std.Io.Writer.Error!void {
    if (maybe) |at| try w.print("{s}:{d}:{d}", .{ at.file, at.line, at.column });
}

fn testSite(number: u32) Site {
    return .{ .kind = 0, .line = number, .column = 1, .file = "test.doxa" };
}

fn testPages(count: usize) []u8 {
    return std.heap.page_allocator.alloc(u8, count * std.heap.pageSize()) catch unreachable;
}

test "a buried address is known by who allocated it and what reclaimed it" {
    var q: Quarantine = .{ .gpa = std.testing.allocator };
    defer q.deinit();
    const first = testSite(1);
    const second = testSite(2);
    const end = testSite(3);
    defer doxa_memcheck_site = null;

    const bytes = testPages(2);
    const start = @intFromPtr(bytes.ptr);
    var log: ArenaLog = .{};
    defer log.deinit();
    doxa_memcheck_site = &first;
    log.allocated(start + 16, start, start + bytes.len);
    log.allocated(start + 32, start, start + bytes.len);
    doxa_memcheck_site = &second;
    log.allocated(start + 64, start, start + bytes.len);
    // A run of one site's is one entry.
    try std.testing.expectEqual(2, log.entries.items.len);

    try std.testing.expect(!q.holds(start + 40));
    doxa_memcheck_site = &end;
    try q.open(log.entries.items, .reset);
    try q.bury(bytes);
    try std.testing.expect(q.holds(start + 40));
    try std.testing.expect(q.holds(start + bytes.len - 1));
    try std.testing.expect(!q.holds(start + bytes.len));
    try std.testing.expectEqual(&first, q.find(start + 40).?.made.?);
    try std.testing.expectEqual(&second, q.find(start + bytes.len - 1).?.made.?);
    try std.testing.expectEqual(&end, q.find(start + 40).?.reclaimed.?);
    try std.testing.expectEqual(How.reset, q.find(start + 40).?.how);
}

test "the quarantine stays within its limits, oldest out first" {
    var q: Quarantine = .{ .gpa = std.testing.allocator, .limits = .{ .buffers = 3 } };
    defer q.deinit();
    var starts: [3000]usize = undefined;
    for (&starts) |*start| {
        try q.open(&.{ .{ .address = 0, .made = null }, .{ .address = 0, .made = null } }, .exit);
        // Two buffers in one burial, which leaves with the second.
        for (0..2) |_| {
            const bytes = testPages(1);
            start.* = @intFromPtr(bytes.ptr);
            try q.bury(bytes);
        }
        q.trim();
        try std.testing.expect(q.holds(start.*));
        try std.testing.expect(q.buffers.len() <= 3);
        try std.testing.expect(q.burials.len() <= 2);
        try std.testing.expectEqual(q.burials.len() * 2, q.entries.len());
        try std.testing.expectEqual(q.buffers.len(), q.pages.count());
        try std.testing.expectEqual(q.buffers.len() * std.heap.pageSize(), q.bytes);
    }
    try std.testing.expectEqual(2 * starts.len - 3, q.forgotten);
}

test "a tiny buffer counts as the page it takes" {
    var q: Quarantine = .{ .gpa = std.testing.allocator, .limits = .{ .bytes = 4 * std.heap.pageSize() } };
    defer q.deinit();
    for (0..10) |_| {
        try q.open(&.{}, .exit);
        try q.bury(std.heap.page_allocator.alloc(u8, 40) catch unreachable);
        q.trim();
    }
    try std.testing.expectEqual(4, q.buffers.len());
}
