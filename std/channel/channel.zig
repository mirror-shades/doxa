//! Messages between programs on one computer, over Unix sockets.
//!
//! A message is its length and its code, four bytes each, and then that many
//! bytes, all little-endian. Each connection has a buffer each way, and all of
//! them have one source to wait on (`Watch`).
//!
//! Whoever serves waits for nobody: what a peer does not read piles up to a
//! limit, and then the peer is cut off. Whoever has connected waits for the
//! server instead, so that a burst of messages does not end it.

const std = @import("std");
const builtin = @import("builtin");
const c = std.c;
const posix = std.posix;

/// Where this is false, each function that the block calls returns at once, and
/// so nothing behind it has to compile there.
const supported = switch (builtin.os.tag) {
    .linux, .macos => true,
    else => false,
};

const gpa = std.heap.page_allocator;

const HEADER = 8;
/// The longest message, without its header.
pub const LARGEST = 1024 * 1024;
/// What a peer may leave unread before it is cut off.
const UNREAD = 4 * (HEADER + LARGEST);
/// What a buffer keeps in memory once it is empty.
const KEPT = 64 * 1024;

pub const Kind = enum(i64) { none, opened, message, ended };
pub const Event = struct { kind: Kind, connection: i64 = -1, code: i64 = 0 };

const Conn = struct {
    id: i64,
    fd: c.fd_t,
    /// This program has connected to the other, and waits for it to read.
    patient: bool,
    process: i64 = 0,
    /// Nobody has been told of it yet.
    fresh: bool = false,
    /// Received and not yet taken: in[start..have]. The message being read is
    /// the first `current` bytes of it.
    in: []u8,
    start: usize = 0,
    have: usize = 0,
    current: usize = 0,
    /// Nothing more comes from it.
    over: bool = false,
    /// Nothing more goes to it.
    deaf: bool = false,
    out: []u8,
    waiting: usize = 0,
    /// The source tells when there is room to send.
    sending: bool = false,
    /// How far the buffers have been written since they were last trimmed.
    in_peak: usize = 0,
    out_peak: usize = 0,

    fn hasMessage(conn: *const Conn) bool {
        const rest = conn.left();
        return rest.len >= HEADER and !conn.isSpoiled() and rest.len - HEADER >= word(rest);
    }

    /// What comes next is too long, or of a code no message has, and so nothing
    /// after it makes sense either.
    fn isSpoiled(conn: *const Conn) bool {
        const rest = conn.left();
        return rest.len >= HEADER and (word(rest) > LARGEST or word(rest[4..]) == 0);
    }

    fn left(conn: *const Conn) []const u8 {
        return conn.in[conn.start + conn.current .. conn.have];
    }

    fn isReady(conn: *const Conn) bool {
        return conn.fresh or conn.hasMessage() or conn.over or conn.isSpoiled();
    }
};

const Listener = struct { id: i64, fd: c.fd_t, path: [:0]u8 };

const State = struct {
    var conns: std.ArrayList(*Conn) = .empty;
    var listeners: std.ArrayList(Listener) = .empty;
    /// Never used twice, so what is left of one peer cannot pass to another.
    var next_id: i64 = 1;
    /// Where the next look for a message begins, so that one peer that always
    /// has one does not hide the others.
    var turn: usize = 0;
    var open = false;

    // The message being taken apart.
    var reading: []const u8 = &.{};
    var bad = false;
    // The one being put together, and why it cannot be.
    var writing: ?*Conn = null;
    var write_start: usize = 0;
    var refused: ?WriteError = null;
};

pub const WriteError = error{ Closed, InvalidHandle, Overflow };

fn word(bytes: []const u8) u32 {
    return std.mem.readInt(u32, bytes[0..4], .little);
}

// ---------------------------------------------------------------------------
// One source for all connections
// ---------------------------------------------------------------------------

/// An `epoll` or `kqueue` that holds every socket, and a pipe that is readable
/// while a message has been received and not taken: the sockets know nothing of
/// that, and a program that waits then would wait for good.
const Watch = struct {
    const linux = builtin.os.tag == .linux;
    const Raw = if (linux) std.os.linux.epoll_event else c.Kevent;

    var queue: c.fd_t = -1;
    var ping = [2]c.fd_t{ -1, -1 };
    var pinged = false;

    fn open() !void {
        queue = if (linux) c.epoll_create1(std.os.linux.EPOLL.CLOEXEC) else c.kqueue();
        if (queue < 0) return failure(c.errno(@as(c_int, -1)));
        if (!linux) _ = c.fcntl(queue, c.F.SETFD, @as(c_int, c.FD_CLOEXEC));
        errdefer _ = c.close(queue);
        if (c.pipe(&ping) != 0) return failure(c.errno(@as(c_int, -1)));
        errdefer for (ping) |end| {
            _ = c.close(end);
        };
        for (ping) |end| prepare(end);
        try add(ping[0], 0);
    }

    fn add(fd: c.fd_t, id: i64) !void {
        if (linux) {
            var event: Raw = .{ .events = std.os.linux.EPOLL.IN, .data = .{ .u64 = @bitCast(id) } };
            if (c.epoll_ctl(queue, std.os.linux.EPOLL.CTL_ADD, fd, &event) != 0) return failure(c.errno(@as(c_int, -1)));
        } else try change(fd, id, c.EVFILT.READ, c.EV.ADD);
    }

    /// Whether to be woken when there is room to send, as well.
    fn sending(fd: c.fd_t, id: i64, on: bool) void {
        if (linux) {
            const out: u32 = if (on) std.os.linux.EPOLL.OUT else 0;
            var event: Raw = .{ .events = std.os.linux.EPOLL.IN | out, .data = .{ .u64 = @bitCast(id) } };
            _ = c.epoll_ctl(queue, std.os.linux.EPOLL.CTL_MOD, fd, &event);
        } else change(fd, id, c.EVFILT.WRITE, @as(u16, if (on) c.EV.ADD else c.EV.DELETE)) catch {};
    }

    fn change(fd: c.fd_t, id: i64, filter: anytype, flags: anytype) !void {
        const list = [1]Raw{.{ .ident = @intCast(fd), .filter = filter, .flags = flags, .fflags = 0, .data = 0, .udata = @intCast(id) }};
        if (c.kevent(queue, &list, 1, @constCast(&list), 0, null) != 0) return failure(c.errno(@as(c_int, -1)));
    }

    /// Which sockets have something now. Returns how many there are.
    fn collect(ids: []i64) usize {
        var raw: [64]Raw = undefined;
        const now: c.timespec = .{ .sec = 0, .nsec = 0 };
        const n = if (linux) c.epoll_wait(queue, &raw, raw.len, 0) else c.kevent(queue, &raw, 0, &raw, raw.len, &now);
        if (n <= 0) return 0;
        for (raw[0..@intCast(n)], ids[0..@intCast(n)]) |event, *id| id.* = if (linux) @bitCast(event.data.u64) else @intCast(event.udata);
        return @intCast(n);
    }

    fn setPing(on: bool) void {
        if (on == pinged) return;
        pinged = on;
        var byte: [1]u8 = .{1};
        if (on) _ = c.write(ping[1], &byte, 1) else _ = c.read(ping[0], &byte, 1);
    }
};

/// Not for programs started later, and never waited on by accident.
fn prepare(fd: c.fd_t) void {
    _ = c.fcntl(fd, c.F.SETFD, @as(c_int, c.FD_CLOEXEC));
    _ = c.fcntl(fd, c.F.SETFL, @as(c_int, @bitCast(c.O{ .ACCMODE = .RDWR, .NONBLOCK = true })));
    if (builtin.os.tag == .macos) {
        const on: c_int = 1;
        _ = c.setsockopt(fd, c.SOL.SOCKET, c.SO.NOSIGPIPE, &on, @sizeOf(c_int));
    }
}

fn open() !void {
    if (State.open) return;
    try Watch.open();
    State.open = true;
}

pub fn source() !i64 {
    if (!supported) return error.OperationUnsupported;
    try open();
    return Watch.queue;
}

// ---------------------------------------------------------------------------
// Connecting
// ---------------------------------------------------------------------------

fn addressOf(path: []const u8) !c.sockaddr.un {
    var address: c.sockaddr.un = undefined;
    address.family = c.AF.UNIX;
    if (@hasField(c.sockaddr.un, "len")) address.len = @sizeOf(c.sockaddr.un);
    if (path.len == 0 or std.mem.indexOfScalar(u8, path, 0) != null) return error.BadPathName;
    if (path.len >= address.path.len) return error.NameTooLong;
    @memset(&address.path, 0);
    @memcpy(address.path[0..path.len], path);
    return address;
}

fn makeSocket() !c.fd_t {
    const fd = c.socket(c.AF.UNIX, c.SOCK.STREAM, 0);
    if (fd < 0) return failure(c.errno(@as(c_int, -1)));
    _ = c.fcntl(fd, c.F.SETFD, @as(c_int, c.FD_CLOEXEC));
    return fd;
}

fn reach(address: *const c.sockaddr.un) !c.fd_t {
    const fd = try makeSocket();
    if (c.connect(fd, @ptrCast(address), @sizeOf(c.sockaddr.un)) == 0) return fd;
    const err = c.errno(@as(c_int, -1));
    _ = c.close(fd);
    return failure(err);
}

/// Whether a socket that nobody serves any more is at `path`, as a program that
/// crashed leaves it. Anything else there is somebody's.
fn isLeftOver(path: [*:0]const u8, address: *const c.sockaddr.un) bool {
    const io = std.Io.Threaded.global_single_threaded.io();
    const stat = std.Io.Dir.cwd().statFile(io, std.mem.span(path), .{ .follow_symlinks = false }) catch return false;
    if (stat.kind != .unix_domain_socket) return false;
    const fd = reach(address) catch |err| return err == error.ConnectionRefused;
    _ = c.close(fd);
    return false;
}

pub fn listen(path: []const u8) !i64 {
    if (!supported) return error.OperationUnsupported;
    try open();
    const address = try addressOf(path);
    const fd = try makeSocket();
    errdefer _ = c.close(fd);
    const name = try gpa.dupeZ(u8, path);
    errdefer gpa.free(name);
    if (c.bind(fd, @ptrCast(&address), @sizeOf(c.sockaddr.un)) != 0) {
        const err = c.errno(@as(c_int, -1));
        if (err != .ADDRINUSE or !isLeftOver(name, &address)) return failure(err);
        if (c.unlink(name) != 0 or c.bind(fd, @ptrCast(&address), @sizeOf(c.sockaddr.un)) != 0) return failure(c.errno(@as(c_int, -1)));
    }
    errdefer _ = c.unlink(name);
    _ = c.chmod(name, 0o600);
    if (c.listen(fd, 16) != 0) return failure(c.errno(@as(c_int, -1)));
    prepare(fd);
    try State.listeners.ensureUnusedCapacity(gpa, 1);
    const id = State.next_id;
    try Watch.add(fd, id);
    State.next_id += 1;
    State.listeners.appendAssumeCapacity(.{ .id = id, .fd = fd, .path = name });
    return id;
}

pub fn connect(path: []const u8) !i64 {
    if (!supported) return error.OperationUnsupported;
    try open();
    const address = try addressOf(path);
    const fd = try reach(&address);
    errdefer _ = c.close(fd);
    return (try seat(fd, true)).id;
}

/// A connection that this program was given.
pub fn adopt(handle: i64) !i64 {
    if (!supported) return error.OperationUnsupported;
    try open();
    const fd = std.math.cast(c.fd_t, handle) orelse return error.InvalidHandle;
    var kind: c_int = 0;
    var size: c.socklen_t = @sizeOf(c_int);
    if (fd < 0 or c.getsockopt(fd, c.SOL.SOCKET, c.SO.TYPE, &kind, &size) != 0 or kind != c.SOCK.STREAM) return error.InvalidHandle;
    return (try seat(fd, true)).id;
}

/// The number in the environment variable `name`, which is taken out of it:
/// the connection is for this program, and not for those it starts.
pub fn inherited(name: []const u8) !i64 {
    if (!supported) return error.OperationUnsupported;
    if (name.len == 0 or std.mem.indexOfAny(u8, name, "=\x00") != null) return error.InvalidEnvironment;
    const key = try gpa.dupeZ(u8, name);
    defer gpa.free(key);
    const given = c.getenv(key) orelse return error.FileNotFound;
    const fd = std.fmt.parseInt(c.fd_t, std.mem.span(given), 10) catch return error.InvalidHandle;
    const id = try adopt(fd);
    // From both copies of the environment: the C library's, and the runtime's,
    // which `std.process` starts programs with. Either would name a descriptor
    // that the next program does not have, or that is something else there.
    _ = unsetenv(key);
    if (doxa_environ()) |own| _ = @constCast(own).orderedRemove(name);
    return id;
}

extern fn doxa_environ() callconv(.c) ?*const std.process.Environ.Map;

extern "c" fn unsetenv([*:0]const u8) c_int;

pub const Pair = struct { connection: i64, theirs: i64 };

pub fn pair() !Pair {
    if (!supported) return error.OperationUnsupported;
    try open();
    var ends: [2]c.fd_t = undefined;
    if (c.socketpair(c.AF.UNIX, c.SOCK.STREAM, 0, &ends) != 0) return failure(c.errno(@as(c_int, -1)));
    errdefer for (ends) |end| {
        _ = c.close(end);
    };
    _ = c.fcntl(ends[1], c.F.SETFD, @as(c_int, c.FD_CLOEXEC));
    return .{ .connection = (try seat(ends[0], false)).id, .theirs = ends[1] };
}

/// Gives a connection its place and its buffers, which take memory only as far
/// as they are written.
fn seat(fd: c.fd_t, patient: bool) !*Conn {
    try State.conns.ensureUnusedCapacity(gpa, 1);
    const in = try gpa.alloc(u8, HEADER + LARGEST);
    errdefer gpa.free(in);
    const out = try gpa.alloc(u8, UNREAD);
    errdefer gpa.free(out);
    const conn = try gpa.create(Conn);
    errdefer gpa.destroy(conn);
    conn.* = .{ .id = State.next_id, .fd = fd, .patient = patient, .in = in, .out = out };
    prepare(fd);
    try Watch.add(fd, conn.id);
    State.next_id += 1;
    State.conns.appendAssumeCapacity(conn);
    return conn;
}

/// Takes everyone who has knocked, if they are the same user's.
fn admit(listener: Listener) void {
    while (true) {
        const fd = c.accept(listener.fd, null, null);
        if (fd < 0) return;
        // Gone without a word, as another program's `listen` is that looks
        // whether somebody serves this socket (`isLeftOver`).
        prepare(fd);
        var byte: [1]u8 = undefined;
        if (c.recv(fd, &byte, 1, c.MSG.PEEK) == 0) {
            _ = c.close(fd);
            continue;
        }
        const process = ownProcess(fd) orelse {
            _ = c.close(fd);
            continue;
        };
        const conn = seat(fd, false) catch {
            _ = c.close(fd);
            return;
        };
        conn.process = process;
        conn.fresh = true;
    }
}

/// The process at the other end if it is this user's, or 0 where the system
/// does not say which; null for anybody else's.
fn ownProcess(fd: c.fd_t) ?i64 {
    if (builtin.os.tag == .linux) {
        const Credentials = extern struct { pid: i32, uid: u32, gid: u32 };
        var who: Credentials = undefined;
        var size: c.socklen_t = @sizeOf(Credentials);
        if (c.getsockopt(fd, c.SOL.SOCKET, c.SO.PEERCRED, &who, &size) != 0 or who.uid != c.geteuid()) return null;
        return who.pid;
    }
    var uid: c.uid_t = undefined;
    var gid: c.gid_t = undefined;
    if (getpeereid(fd, &uid, &gid) != 0 or uid != c.geteuid()) return null;
    return 0;
}

extern "c" fn getpeereid(c.fd_t, *c.uid_t, *c.gid_t) c_int;

pub fn processOf(id: i64) i64 {
    return if (find(id)) |conn| conn.process else 0;
}

fn find(id: i64) ?*Conn {
    for (State.conns.items) |conn| if (conn.id == id) return conn;
    return null;
}

/// Ends a connection or a listener. What was still to be sent is sent as far as
/// it goes without waiting.
pub fn close(id: i64) error{InvalidHandle}!void {
    if (!supported) return error.InvalidHandle;
    for (State.listeners.items, 0..) |listener, i| if (listener.id == id) {
        _ = c.close(listener.fd);
        _ = c.unlink(listener.path);
        gpa.free(listener.path);
        _ = State.listeners.orderedRemove(i);
        return;
    };
    const conn = find(id) orelse return error.InvalidHandle;
    abandon();
    flush(conn);
    release(conn);
}

fn release(conn: *Conn) void {
    if (State.writing == conn) State.writing = null;
    State.reading = &.{};
    _ = c.close(conn.fd);
    const index = std.mem.indexOfScalar(*Conn, State.conns.items, conn).?;
    _ = State.conns.orderedRemove(index);
    if (State.turn > index) State.turn -= 1;
    gpa.free(conn.in);
    gpa.free(conn.out);
    gpa.destroy(conn);
}

// ---------------------------------------------------------------------------
// Receiving
// ---------------------------------------------------------------------------

/// The next thing that has happened, or `.none`. The message before it is
/// forgotten.
pub fn next() Event {
    if (!supported or !State.open) return .{ .kind = .none };
    abandon();
    State.reading = &.{};
    State.bad = false;
    for (State.conns.items) |conn| leave(conn);
    const found = ready() orelse blk: {
        gather();
        break :blk ready();
    };
    const conn = found orelse {
        Watch.setPing(false);
        return .{ .kind = .none };
    };
    const event = take(conn);
    Watch.setPing(for (State.conns.items) |other| {
        if (other.isReady()) break true;
    } else false);
    return event;
}

fn ready() ?*Conn {
    const all = State.conns.items;
    for (0..all.len) |i| {
        const at = (State.turn + i) % all.len;
        if (!all[at].isReady()) continue;
        State.turn = at + 1;
        return all[at];
    }
    return null;
}

fn take(conn: *Conn) Event {
    const id = conn.id;
    if (conn.fresh) {
        conn.fresh = false;
        return .{ .kind = .opened, .connection = id };
    }
    if (!conn.hasMessage()) {
        release(conn);
        return .{ .kind = .ended, .connection = id };
    }
    const message = conn.in[conn.start..];
    const size = word(message);
    conn.current = HEADER + @as(usize, size);
    State.reading = message[HEADER..][0..size];
    return .{ .kind = .message, .connection = id, .code = word(message[4..]) };
}

/// Leaves the message that was read.
fn leave(conn: *Conn) void {
    if (conn.current == 0) return;
    conn.start += conn.current;
    conn.current = 0;
    if (conn.start < conn.have) return;
    conn.start = 0;
    conn.have = 0;
    trim(conn.in, &conn.in_peak);
}

/// Gives back what one large message made an empty buffer take.
fn trim(buffer: []u8, peak: *usize) void {
    defer peak.* = 0;
    if (peak.* <= KEPT) return;
    const from = std.mem.alignForward(usize, KEPT, std.heap.pageSize());
    _ = c.madvise(@ptrCast(@alignCast(buffer.ptr + from)), buffer.len - from, c.MADV.DONTNEED);
}

/// Does what the sockets are ready for.
fn gather() void {
    var ids: [64]i64 = undefined;
    for (ids[0..Watch.collect(&ids)]) |id| {
        if (id == 0) continue;
        if (find(id)) |conn| {
            flush(conn);
            fill(conn);
        } else for (State.listeners.items) |listener| if (listener.id == id) {
            admit(listener);
            break;
        };
    }
}

fn fill(conn: *Conn) void {
    if (conn.over) return;
    if (conn.start > 0) {
        std.mem.copyForwards(u8, conn.in, conn.in[conn.start..conn.have]);
        conn.have -= conn.start;
        conn.start = 0;
    }
    if (conn.have == conn.in.len) return;
    const n = c.recv(conn.fd, conn.in.ptr + conn.have, conn.in.len - conn.have, 0);
    if (n > 0) {
        conn.have += @intCast(n);
        conn.in_peak = @max(conn.in_peak, conn.have);
    } else if (n == 0) {
        conn.over = true;
    } else switch (c.errno(n)) {
        .AGAIN, .INTR => {},
        else => conn.over = true,
    }
}

fn taken(n: usize) ?[]const u8 {
    if (State.bad or n > State.reading.len) {
        State.bad = true;
        return null;
    }
    defer State.reading = State.reading[n..];
    return State.reading[0..n];
}

pub fn takeInt() i64 {
    return std.mem.readInt(i64, (taken(8) orelse return 0)[0..8], .little);
}

pub fn takeInt32() i64 {
    return std.mem.readInt(i32, (taken(4) orelse return 0)[0..4], .little);
}

/// A Doxa `float` is always a number.
pub fn takeFloat() f64 {
    const value: f64 = @bitCast(std.mem.readInt(u64, (taken(8) orelse return 0)[0..8], .little));
    if (std.math.isFinite(value)) return value;
    State.bad = true;
    return 0;
}

pub fn takeText() []const u8 {
    return taken(word(taken(4) orelse return "")) orelse "";
}

pub fn takeRest() []const u8 {
    return taken(State.reading.len) orelse "";
}

pub fn isSpoiled() bool {
    return State.bad;
}

pub fn isWhole() bool {
    return !State.bad and State.reading.len == 0;
}

// ---------------------------------------------------------------------------
// Sending
// ---------------------------------------------------------------------------

/// Takes back a message that was begun and not finished.
fn abandon() void {
    if (State.writing) |conn| conn.waiting = State.write_start;
    State.writing = null;
}

pub fn begin(id: i64, code: i64) void {
    if (!supported) return;
    abandon();
    State.refused = null;
    const conn = find(id) orelse return refuse(error.InvalidHandle);
    if (conn.deaf) return refuse(error.Closed);
    if (code < 1 or code > std.math.maxInt(u32)) return refuse(error.Overflow);
    State.writing = conn;
    State.write_start = conn.waiting;
    put(&[_]u8{0} ** 4);
    var bytes: [4]u8 = undefined;
    std.mem.writeInt(u32, &bytes, @intCast(code), .little);
    put(&bytes);
}

/// Gives up on the message that was begun: nothing of it is sent.
fn refuse(why: WriteError) void {
    abandon();
    State.refused = why;
}

fn put(bytes: []const u8) void {
    if (!supported) return;
    const conn = State.writing orelse return;
    const size = conn.waiting - State.write_start;
    if (size + bytes.len > HEADER + LARGEST) return refuse(error.Overflow);
    if (bytes.len > conn.out.len - conn.waiting) {
        // It has left too much unread. A server gives up on it; whoever has
        // connected never has anything waiting here, so never comes this far.
        refuse(error.Closed);
        cutOff(conn);
        return;
    }
    @memcpy(conn.out[conn.waiting..][0..bytes.len], bytes);
    conn.waiting += bytes.len;
    conn.out_peak = @max(conn.out_peak, conn.waiting);
}

fn cutOff(conn: *Conn) void {
    conn.deaf = true;
    conn.over = true;
    conn.waiting = 0;
    conn.start += conn.current;
    conn.current = 0;
    conn.have = conn.start;
    State.reading = &.{};
    Watch.setPing(true);
}

pub fn putInt(value: i64) void {
    var bytes: [8]u8 = undefined;
    std.mem.writeInt(i64, &bytes, value, .little);
    put(&bytes);
}

pub fn putInt32(value: i64) void {
    const small = std.math.cast(i32, value) orelse return refuse(error.Overflow);
    var bytes: [4]u8 = undefined;
    std.mem.writeInt(i32, &bytes, small, .little);
    put(&bytes);
}

pub fn putFloat(value: f64) void {
    var bytes: [8]u8 = undefined;
    std.mem.writeInt(u64, &bytes, @bitCast(value), .little);
    put(&bytes);
}

pub fn putText(text: []const u8) void {
    if (text.len > LARGEST) return refuse(error.Overflow);
    var bytes: [4]u8 = undefined;
    std.mem.writeInt(u32, &bytes, @intCast(text.len), .little);
    put(&bytes);
    put(text);
}

pub fn putRest(text: []const u8) void {
    put(text);
}

pub fn finish() WriteError!void {
    if (!supported) return error.InvalidHandle;
    if (State.refused) |why| {
        State.refused = null;
        return why;
    }
    const conn = State.writing orelse return error.InvalidHandle;
    State.writing = null;
    std.mem.writeInt(u32, conn.out[State.write_start..][0..4], @intCast(conn.waiting - State.write_start - HEADER), .little);
    const sent_before = State.write_start > 0;
    // With something waiting the socket is full: `gather` goes on with it.
    if (!sent_before or conn.patient) flush(conn);
    while (conn.patient and conn.waiting > 0) {
        var room = [1]posix.pollfd{.{ .fd = conn.fd, .events = posix.POLL.OUT, .revents = 0 }};
        _ = c.poll(&room, 1, -1);
        flush(conn);
    }
    if (conn.deaf) return error.Closed;
}

pub fn unread(id: i64) i64 {
    return if (find(id)) |conn| @intCast(conn.waiting) else 0;
}

fn flush(conn: *Conn) void {
    if (conn.waiting == 0) return;
    const flags: u32 = if (builtin.os.tag == .linux) c.MSG.NOSIGNAL else 0;
    var sent: usize = 0;
    while (sent < conn.waiting) {
        const n = c.send(conn.fd, conn.out.ptr + sent, conn.waiting - sent, flags);
        if (n > 0) {
            sent += @intCast(n);
            continue;
        }
        switch (c.errno(n)) {
            .INTR => continue,
            .AGAIN => {},
            // What it sent before it went is still to be read.
            else => {
                conn.deaf = true;
                sent = conn.waiting;
            },
        }
        break;
    }
    if (sent > 0 and sent < conn.waiting) std.mem.copyForwards(u8, conn.out, conn.out[sent..conn.waiting]);
    conn.waiting -= sent;
    if (conn.waiting == 0) trim(conn.out, &conn.out_peak);
    if (conn.patient or conn.sending == (conn.waiting > 0)) return;
    conn.sending = !conn.sending;
    Watch.sending(conn.fd, conn.id, conn.sending);
}

fn failure(err: posix.E) error{ FileNotFound, AccessDenied, NotDir, PathAlreadyExists, ConnectionRefused, ProcessFdQuotaExceeded, SystemFdQuotaExceeded, SystemResources, NameTooLong, Unexpected } {
    return switch (err) {
        .NOENT => error.FileNotFound,
        .ACCES, .PERM => error.AccessDenied,
        .NOTDIR => error.NotDir,
        .ADDRINUSE => error.PathAlreadyExists,
        .CONNREFUSED => error.ConnectionRefused,
        .MFILE => error.ProcessFdQuotaExceeded,
        .NFILE => error.SystemFdQuotaExceeded,
        .NOMEM, .NOBUFS, .NOSPC => error.SystemResources,
        .NAMETOOLONG => error.NameTooLong,
        else => error.Unexpected,
    };
}
