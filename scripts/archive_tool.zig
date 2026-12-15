const std = @import("std");

const usage_text =
    \\Usage:
    \\  archive_tool unpack-zig-dep <archive> <dest-lib-dir>
;

/// Marks a `lib/zig` tree as fully extracted. Written only after the extractor
/// exits successfully, so an extraction interrupted mid-run is detected and
/// redone rather than silently trusted.
const extraction_sentinel = ".doxa-zig-extracted";

fn fatal(comptime fmt: []const u8, args: anytype) noreturn {
    std.debug.print("archive_tool: " ++ fmt ++ "\n", args);
    std.process.exit(1);
}

fn runCommand(
    io: std.Io,
    argv: []const []const u8,
) !void {
    var child = try std.process.spawn(io, .{
        .argv = argv,
        .expand_arg0 = .expand,
        .stdout = .inherit,
        .stderr = .inherit,
    });

    const term = try child.wait(io);

    switch (term) {
        .exited => |code| {
            if (code != 0) return error.CommandFailed;
        },
        else => return error.CommandFailed,
    }
}

fn checkToolchain(io: std.Io, dir: std.Io.Dir, is_zip: bool) !void {
    try dir.access(io, if (is_zip) "zig.exe" else "zig", .{});
    try dir.access(io, "lib/std/std.zig", .{});
    try dir.access(io, "LICENSE", .{});
}

fn alreadyExtracted(io: std.Io, lib: std.Io.Dir, archive_name: []const u8, is_zip: bool) !bool {
    var dir = try lib.openDir(io, "zig", .{});
    defer dir.close(io);
    var buffer: [std.Io.Dir.max_name_bytes]u8 = undefined;
    const name = try dir.readFile(io, extraction_sentinel, &buffer);
    if (!std.mem.eql(u8, name, archive_name)) return false;
    try checkToolchain(io, dir, is_zip);
    return true;
}

fn unpackZigDependency(io: std.Io, allocator: std.mem.Allocator, archive_path: []const u8, destination_lib_dir: []const u8) !void {
    const is_zip = std.mem.endsWith(u8, archive_path, ".zip");
    if (!is_zip and !std.mem.endsWith(u8, archive_path, ".tar.xz")) return error.UnsupportedArchiveFormat;
    const archive_name = std.fs.path.basename(archive_path);
    const cwd = std.Io.Dir.cwd();
    // The whole path: on a fresh output directory nothing above `lib` exists
    // yet, since the target's binary may not have been installed first.
    var destination_dir = try cwd.createDirPathOpen(io, destination_lib_dir, .{});
    defer destination_dir.close(io);

    // Unpack straight into the final `zig` name rather than extracting to the
    // archive's versioned folder and renaming it afterwards. On Windows the
    // rename of a freshly written ~20k-file tree is transiently denied by
    // antivirus/indexers, which made repeated builds fail until the lock
    // cleared. Reuse only a complete tree from the requested archive.
    const ready = alreadyExtracted(io, destination_dir, archive_name, is_zip) catch |err| switch (err) {
        error.FileNotFound => false,
        else => return err,
    };
    if (ready) return;

    try destination_dir.deleteTree(io, "zig");
    destination_dir.createDir(io, "zig", .default_dir) catch |err| switch (err) {
        error.PathAlreadyExists => {},
        else => return err,
    };

    const zig_dir_path = try std.fs.path.join(allocator, &.{ destination_lib_dir, "zig" });
    defer allocator.free(zig_dir_path);

    var zig_dir = try destination_dir.openDir(io, "zig", .{});
    defer zig_dir.close(io);

    if (is_zip) {
        // In-process: GNU tar, the `tar` of most Linux hosts, cannot read a
        // zip, and no other extractor can be counted on.
        try unzipStripped(io, archive_path, zig_dir);
    } else {
        const tar_cmd = [_][]const u8{ "tar", "--strip-components=1", "-xf", archive_path, "-C", zig_dir_path };
        const bsdtar_cmd = [_][]const u8{ "bsdtar", "--strip-components=1", "-xf", archive_path, "-C", zig_dir_path };
        runCommand(io, &tar_cmd) catch |err| switch (err) {
            error.FileNotFound => try runCommand(io, &bsdtar_cmd),
            else => return err,
        };
    }

    // A different target or version must never reuse the previous install.
    try checkToolchain(io, zig_dir, is_zip);
    try zig_dir.writeFile(io, .{ .sub_path = extraction_sentinel, .data = archive_name });
}

/// Extracts the zip at `archive_path` into `dest` without its top-level
/// folder, as `tar --strip-components=1` does. `std.zip.extract` keeps every
/// entry's full name, and extracting it whole then renaming the folder is the
/// rename Windows denies (`unpackZigDependency`), so each entry is written
/// under its name with the first component removed.
fn unzipStripped(io: std.Io, archive_path: []const u8, dest: std.Io.Dir) !void {
    const zip = std.zip;
    const archive = try std.Io.Dir.cwd().openFile(io, archive_path, .{});
    defer archive.close(io);
    var read_buffer: [4096]u8 = undefined;
    var reader = archive.reader(io, &read_buffer);

    var entries = try zip.Iterator.init(&reader);
    var name_buffer: [std.fs.max_path_bytes]u8 = undefined;
    while (try entries.next()) |entry| {
        switch (entry.compression_method) {
            .store, .deflate => {},
            else => return error.UnsupportedCompressionMethod,
        }
        if (entry.filename_len > name_buffer.len) return error.ZipInsufficientBuffer;
        const name = name_buffer[0..entry.filename_len];
        try reader.seekTo(entry.header_zip_offset + @sizeOf(zip.CentralDirectoryFileHeader));
        try reader.interface.readSliceAll(name);
        std.mem.replaceScalar(u8, name, '\\', '/');

        // The top folder itself, or a name that would leave `dest`.
        const slash = std.mem.indexOfScalar(u8, name, '/') orelse return error.ZipEntryOutsideTopFolder;
        const path = name[slash + 1 ..];
        if (path.len == 0) continue;
        if (std.fs.path.isAbsolutePosix(path)) return error.ZipBadFilename;
        var components = std.mem.splitScalar(u8, path, '/');
        while (components.next()) |component| if (std.mem.eql(u8, component, "..")) return error.ZipBadFilename;

        if (path[path.len - 1] == '/') {
            try dest.createDirPath(io, path[0 .. path.len - 1]);
            continue;
        }

        try reader.seekTo(entry.file_offset);
        const local = try reader.interface.takeStruct(zip.LocalFileHeader, .little);
        if (!std.mem.eql(u8, &local.signature, &zip.local_file_header_sig)) return error.ZipBadFileOffset;
        try reader.seekTo(entry.file_offset + @sizeOf(zip.LocalFileHeader) + local.filename_len + local.extra_len);

        var parent = if (std.fs.path.dirnamePosix(path)) |dir| try dest.createDirPathOpen(io, dir, .{}) else dest;
        defer if (parent.handle != dest.handle) parent.close(io);
        const out = try parent.createFile(io, std.fs.path.basenamePosix(path), .{ .exclusive = true });
        defer out.close(io);
        var write_buffer: [64 * 1024]u8 = undefined;
        var writer = out.writer(io, &write_buffer);
        switch (entry.compression_method) {
            .store => reader.interface.streamExact64(&writer.interface, entry.uncompressed_size) catch |err| switch (err) {
                error.ReadFailed => return reader.err.?,
                error.WriteFailed => return writer.err.?,
                error.EndOfStream => return error.ZipDecompressTruncated,
            },
            .deflate => {
                var window: [std.compress.flate.max_window_len]u8 = undefined;
                var inflate: std.compress.flate.Decompress = .init(&reader.interface, .raw, &window);
                inflate.reader.streamExact64(&writer.interface, entry.uncompressed_size) catch |err| switch (err) {
                    error.ReadFailed => return reader.err orelse inflate.err.?,
                    error.WriteFailed => return writer.err.?,
                    error.EndOfStream => return error.ZipDecompressTruncated,
                };
            },
            else => unreachable,
        }
        try writer.end();
    }
}

pub fn main(init: std.process.Init) !void {
    const allocator = std.heap.page_allocator;
    const args = try init.minimal.args.toSlice(init.arena.allocator());

    if (args.len < 2) {
        fatal("{s}", .{usage_text});
    }

    if (std.mem.eql(u8, args[1], "unpack-zig-dep")) {
        if (args.len != 4) fatal("{s}", .{usage_text});
        unpackZigDependency(init.io, allocator, args[2], args[3]) catch |err| {
            fatal("unpack-zig-dep failed: {s}", .{@errorName(err)});
        };
        return;
    }

    fatal("{s}", .{usage_text});
}
