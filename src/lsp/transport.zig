//! JSON-RPC message framing over a byte stream, and the response sinks the
//! server writes through.

const std = @import("std");

pub const ResponseSink = struct {
    context: *anyopaque,
    sendFn: *const fn (context: *anyopaque, payload: []const u8) anyerror!void,
};

pub const StdIoSink = struct {
    io: std.Io,
    trace_io: bool,

    pub fn init(io: std.Io, trace_io: bool) StdIoSink {
        return .{
            .io = io,
            .trace_io = trace_io,
        };
    }

    pub fn asResponseSink(self: *StdIoSink) ResponseSink {
        return .{
            .context = @ptrCast(self),
            .sendFn = StdIoSink.send,
        };
    }

    fn send(context: *anyopaque, payload: []const u8) !void {
        const self: *StdIoSink = @ptrCast(@alignCast(context));

        var stdout_buffer: [4096]u8 = undefined;
        var stdout_writer = std.Io.File.stdout().writer(
            self.io,
            &stdout_buffer,
        );
        const writer = &stdout_writer.interface;

        if (self.trace_io) {
            std.debug.print(
                "[lsp-io] writing Content-Length: {d}\n",
                .{payload.len},
            );
            std.debug.print(
                "[lsp-io] >> {s}\n",
                .{payload},
            );
        }

        try writer.print(
            "Content-Length: {d}\r\n\r\n",
            .{payload.len},
        );
        try writer.writeAll(payload);
        try writer.flush();
    }
};

pub const CaptureSink = struct {
    allocator: std.mem.Allocator,
    responses: std.array_list.Managed([]u8),

    pub fn init(allocator: std.mem.Allocator) CaptureSink {
        return .{
            .allocator = allocator,
            .responses = std.array_list.Managed([]u8).init(allocator),
        };
    }

    pub fn deinit(self: *CaptureSink) void {
        for (self.responses.items) |payload| {
            self.allocator.free(payload);
        }
        self.responses.deinit();
    }

    pub fn asResponseSink(self: *CaptureSink) ResponseSink {
        return .{
            .context = @ptrCast(self),
            .sendFn = CaptureSink.send,
        };
    }

    fn send(context: *anyopaque, payload: []const u8) !void {
        const self: *CaptureSink = @ptrCast(@alignCast(context));
        const copy = try self.allocator.dupe(u8, payload);
        try self.responses.append(copy);
    }
};

/// Upper bound on a single JSON-RPC frame: large enough for an escaped
/// `MAX_LSP_FILE_BYTES` document, bounded so a hostile or broken client cannot
/// force an unbounded allocation.
pub const default_max_message_bytes: usize = 32 * 1024 * 1024;
/// Upper bound on the header block of one frame.
pub const default_max_header_bytes: usize = 8 * 1024;
/// Upper bound on the number of header lines in one frame.
pub const default_max_header_count: usize = 64;
/// Upper bound on a single header line (no allocation: read into this stack
/// buffer).
pub const max_header_line_bytes: usize = 1024;

/// The longest payload over the limit that is skipped to reach the frame after
/// it. A length past this is taken as a broken header.
const max_skipped_bytes: usize = 1024 * 1024 * 1024;

pub const ReadLimits = struct {
    max_message_bytes: usize = default_max_message_bytes,
    max_header_bytes: usize = default_max_header_bytes,
    max_header_count: usize = default_max_header_count,
};

/// Read one frame's payload. After `error.MessageTooLarge` the reader is at the
/// next frame; after any other error it can no longer be read as frames.
pub fn readMessage(allocator: std.mem.Allocator, trace_io: bool, reader: anytype) ![]u8 {
    return readMessageWithLimits(allocator, trace_io, reader, .{});
}

pub fn readMessageWithLimits(
    allocator: std.mem.Allocator,
    trace_io: bool,
    reader: anytype,
    limits: ReadLimits,
) ![]u8 {
    var content_length: ?usize = null;
    var header_bytes: usize = 0;
    var header_count: usize = 0;
    var invalid = false;
    var saw_any_header = false;
    var line_buffer: [max_header_line_bytes]u8 = undefined;

    while (true) {
        var len: usize = 0;
        var reached_eof = false;
        while (true) {
            const byte = std.Io.Reader.takeByte(@constCast(reader)) catch |err| switch (err) {
                error.EndOfStream => {
                    reached_eof = true;
                    break;
                },
                error.ReadFailed => return error.ReadFailed,
            };
            header_bytes += 1;
            if (header_bytes > limits.max_header_bytes) return error.HeaderTooLarge;
            if (byte == '\n') break;
            if (len >= line_buffer.len) return error.HeaderTooLarge;
            line_buffer[len] = byte;
            len += 1;
        }
        if (reached_eof) {
            if (!saw_any_header and len == 0) {
                if (trace_io) std.debug.print("[lsp-io] reached EOF while reading headers\n", .{});
            } else if (trace_io) {
                std.debug.print("[lsp-io] reached EOF mid-header\n", .{});
            }
            return error.EndOfStream;
        }

        const trimmed = trimLine(line_buffer[0..len]);
        if (trace_io) {
            if (trimmed.len == 0) {
                std.debug.print("[lsp-io] header terminator detected\n", .{});
            } else {
                std.debug.print("[lsp-io] header line: '{s}'\n", .{trimmed});
            }
        }
        if (trimmed.len == 0) break;

        saw_any_header = true;
        header_count += 1;
        if (header_count > limits.max_header_count) return error.HeaderTooLarge;

        if (std.ascii.startsWithIgnoreCase(trimmed, "content-length:")) {
            const raw = std.mem.trim(u8, trimmed["content-length:".len..], " \t");
            var numeric = raw.len > 0;
            for (raw) |c| {
                if (!std.ascii.isDigit(c)) {
                    numeric = false;
                    break;
                }
            }
            if (!numeric) {
                invalid = true;
                continue;
            }
            const parsed = std.fmt.parseInt(usize, raw, 10) catch {
                invalid = true;
                continue;
            };
            if (content_length != null) {
                invalid = true;
                continue;
            }
            content_length = parsed;
            if (trace_io) {
                std.debug.print("[lsp-io] parsed Content-Length: {d}\n", .{parsed});
            }
        } else if (std.ascii.startsWithIgnoreCase(trimmed, "content-type:")) {
            // Accepted and ignored; LSP defaults to UTF-8 JSON.
        } else if (std.mem.indexOfScalar(u8, trimmed, ':') == null) {
            invalid = true;
        }
    }

    if (invalid) return error.InvalidMessage;
    const length = content_length orelse return error.InvalidMessage;
    if (length > limits.max_message_bytes) {
        if (length > max_skipped_bytes) return error.InvalidMessage;
        std.Io.Reader.discardAll(@constCast(reader), length) catch |err| switch (err) {
            // The next read finds the end.
            error.EndOfStream => {},
            error.ReadFailed => return error.ReadFailed,
        };
        return error.MessageTooLarge;
    }
    if (trace_io) {
        std.debug.print("[lsp-io] reading payload ({d} bytes)\n", .{length});
    }
    const payload = try allocator.alloc(u8, length);
    errdefer allocator.free(payload);
    std.Io.Reader.readSliceAll(@constCast(reader), payload) catch |err| switch (err) {
        error.EndOfStream => return error.EndOfStream,
        error.ReadFailed => return error.ReadFailed,
    };
    if (trace_io) {
        std.debug.print("[lsp-io] << {s}\n", .{payload});
    }
    return payload;
}

fn trimLine(line: []const u8) []const u8 {
    if (line.len > 0 and line[line.len - 1] == '\r') {
        return line[0 .. line.len - 1];
    }
    return line;
}

pub fn writeJsonValue(writer: *std.Io.Writer, value: anytype) !void {
    try writer.print("{f}", .{std.json.fmt(value, .{})});
}

pub fn jsonStringifyAlloc(
    allocator: std.mem.Allocator,
    value: anytype,
    options: std.json.Stringify.Options,
) ![]u8 {
    var aw: std.Io.Writer.Allocating = .init(allocator);
    errdefer aw.deinit();

    try std.json.Stringify.value(
        value,
        options,
        &aw.writer,
    );

    return try aw.toOwnedSlice();
}
