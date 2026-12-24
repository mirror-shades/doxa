//! The messages a client has sent and the server has not handled yet.
//!
//! One task reads the stream into the inbox while the session works through
//! it, so the session can see what is coming: an edit that a later one replaces
//! is not analyzed, and a request the client has cancelled is not computed.
//! Both the number of waiting messages and their size are bounded. A full inbox
//! stops the reading, and the client's writes wait in the pipe.

const std = @import("std");
const model = @import("model.zig");
const transport = @import("transport.zig");

const JsonValue = model.JsonValue;

pub const max_waiting_messages: usize = 256;
/// Two of the largest messages the transport accepts.
pub const max_waiting_bytes: usize = 2 * transport.default_max_message_bytes;

/// The deepest a message's JSON may nest. The protocol's own messages stay
/// under 20 levels, and each level of a parsed value costs far more memory than
/// the bracket that opens it.
const max_json_depth: usize = 128;

pub const Message = struct {
    /// Parsed strings may point into the payload, so they live together.
    payload: []u8 = &.{},
    body: Body,

    pub const Body = union(enum) {
        json: std.json.Parsed(JsonValue),
        /// A frame whose payload is not JSON the server accepts.
        not_json,
        /// A frame over the size limit, which was skipped.
        too_large,
        /// The stream stopped being frames. Nothing after this can be read.
        bad_framing,
    };

    /// Takes ownership of `payload`.
    pub fn parse(allocator: std.mem.Allocator, payload: []u8) Message {
        if (!nestsWithin(payload, max_json_depth)) return .{ .payload = payload, .body = .not_json };
        const parsed = std.json.parseFromSlice(JsonValue, allocator, payload, .{
            .duplicate_field_behavior = .use_last,
        }) catch return .{ .payload = payload, .body = .not_json };
        return .{ .payload = payload, .body = .{ .json = parsed } };
    }

    pub fn deinit(self: *Message, allocator: std.mem.Allocator) void {
        if (self.body == .json) self.body.json.deinit();
        allocator.free(self.payload);
    }

    fn isNotification(self: *const Message, name: []const u8) ?JsonValue {
        if (self.body != .json or self.body.json.value != .object) return null;
        const object = self.body.json.value.object;
        const method = object.get("method") orelse return null;
        if (method != .string or !std.mem.eql(u8, method.string, name)) return null;
        return object.get("params") orelse .null;
    }
};

/// Whether no bracket outside a string in `json` is more than `limit` deep.
fn nestsWithin(json: []const u8, limit: usize) bool {
    var depth: usize = 0;
    var in_string = false;
    var i: usize = 0;
    while (i < json.len) : (i += 1) {
        switch (json[i]) {
            '\\' => if (in_string) {
                i += 1;
            },
            '"' => in_string = !in_string,
            '[', '{' => if (!in_string) {
                depth += 1;
                if (depth > limit) return false;
            },
            ']', '}' => if (!in_string) {
                depth -|= 1;
            },
            else => {},
        }
    }
    return true;
}

pub const Inbox = struct {
    io: std.Io,
    allocator: std.mem.Allocator,
    mutex: std.Io.Mutex = .init,
    changed: std.Io.Condition = .init,
    waiting: std.ArrayList(Message) = .empty,
    waiting_bytes: usize = 0,
    closed: bool = false,

    pub fn init(io: std.Io, allocator: std.mem.Allocator) Inbox {
        return .{ .io = io, .allocator = allocator };
    }

    /// Only once nothing else uses the inbox.
    pub fn deinit(self: *Inbox) void {
        for (self.waiting.items) |*message| message.deinit(self.allocator);
        self.waiting.deinit(self.allocator);
    }

    /// Read frames from `reader` until the stream ends, breaks, or carries the
    /// client's `exit`. The body of the reading task.
    pub fn fill(self: *Inbox, reader: *std.Io.Reader, trace_io: bool) void {
        defer self.close();
        while (true) {
            const payload = transport.readMessage(self.allocator, trace_io, reader) catch |err| switch (err) {
                error.MessageTooLarge => {
                    self.put(.{ .body = .too_large }) catch return;
                    continue;
                },
                error.InvalidMessage, error.HeaderTooLarge => {
                    self.put(.{ .body = .bad_framing }) catch {};
                    return;
                },
                else => return,
            };
            const message: Message = .parse(self.allocator, payload);
            const last = message.isNotification("exit") != null;
            self.put(message) catch return;
            if (last) return;
        }
    }

    /// Takes ownership of `message`, waiting while the inbox is full.
    pub fn put(self: *Inbox, message: Message) (std.mem.Allocator.Error || std.Io.Cancelable)!void {
        var owned = message;
        errdefer owned.deinit(self.allocator);
        try self.mutex.lock(self.io);
        defer self.mutex.unlock(self.io);
        // An empty inbox takes any message, so none waits forever.
        while (self.waiting.items.len > 0 and
            (self.waiting.items.len >= max_waiting_messages or self.waiting_bytes + owned.payload.len > max_waiting_bytes))
        {
            try self.changed.wait(self.io, &self.mutex);
        }
        try self.waiting.append(self.allocator, owned);
        self.waiting_bytes += owned.payload.len;
        self.changed.broadcast(self.io);
    }

    fn close(self: *Inbox) void {
        self.mutex.lockUncancelable(self.io);
        defer self.mutex.unlock(self.io);
        self.closed = true;
        self.changed.broadcast(self.io);
    }

    /// The next message, which the caller frees, or null once the stream has
    /// ended and every message is taken. Waits for one to arrive.
    pub fn take(self: *Inbox) ?Message {
        self.mutex.lockUncancelable(self.io);
        defer self.mutex.unlock(self.io);
        while (self.waiting.items.len == 0) {
            if (self.closed) return null;
            self.changed.waitUncancelable(self.io, &self.mutex);
        }
        const message = self.waiting.orderedRemove(0);
        self.waiting_bytes -= message.payload.len;
        self.changed.broadcast(self.io);
        return message;
    }

    pub fn isEmpty(self: *Inbox) bool {
        self.mutex.lockUncancelable(self.io);
        defer self.mutex.unlock(self.io);
        return self.waiting.items.len == 0;
    }

    /// Whether the client has already sent a `$/cancelRequest` for `id`.
    pub fn cancels(self: *Inbox, id: JsonValue) bool {
        self.mutex.lockUncancelable(self.io);
        defer self.mutex.unlock(self.io);
        for (self.waiting.items) |*message| {
            const params = message.isNotification("$/cancelRequest") orelse continue;
            if (params != .object) continue;
            const cancelled = params.object.get("id") orelse continue;
            switch (id) {
                .integer => |number| if (cancelled == .integer and cancelled.integer == number) return true,
                .string => |text| if (cancelled == .string and std.mem.eql(u8, cancelled.string, text)) return true,
                else => {},
            }
        }
        return false;
    }
};
