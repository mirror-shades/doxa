//! `doxa init`: scaffold a new project.

const std = @import("std");
const constants = @import("../common/constants.zig");

pub fn run(io: std.Io, project_name: ?[]const u8) !u8 {
    const cwd = std.Io.Dir.cwd();

    var dir = if (project_name) |name| dir: {
        if (!validName(name)) {
            std.debug.print("Error: expected a single, portable project name (letters, digits, '_' or '-', no leading '-')\n", .{});
            return constants.EXIT_CODE_USAGE;
        }
        cwd.createDir(io, name, .default_dir) catch |err| switch (err) {
            error.PathAlreadyExists => {
                std.debug.print("Error: '{s}' already exists\n", .{name});
                return constants.EXIT_CODE_USAGE;
            },
            else => return err,
        };
        break :dir try cwd.openDir(io, name, .{});
    } else dir: {
        var iterable = try cwd.openDir(io, ".", .{ .iterate = true });
        defer iterable.close(io);
        var it = iterable.iterate();
        var empty = true;
        while (try it.next(io)) |entry| {
            empty = false;
            if (std.ascii.eqlIgnoreCase(entry.name, "src") or std.ascii.eqlIgnoreCase(entry.name, "build.doxa")) {
                std.debug.print("Error: '{s}' already exists\n", .{entry.name});
                return constants.EXIT_CODE_USAGE;
            }
        }
        if (!empty and !try promptYesNo(io, "Current directory is not empty. Create project here?")) {
            std.debug.print("Aborted.\n", .{});
            return constants.EXIT_CODE_USAGE;
        }
        break :dir cwd;
    };
    defer if (project_name != null) dir.close(io);

    try dir.createDir(io, "src", .default_dir);
    var src_dir = try dir.openDir(io, "src", .{});
    defer src_dir.close(io);

    try src_dir.writeFile(io, .{ .sub_path = "main.doxa", .data = scaffold_main, .flags = .{ .exclusive = true } });
    try dir.writeFile(io, .{ .sub_path = "build.doxa", .data = scaffold_build, .flags = .{ .exclusive = true } });

    if (project_name) |name| {
        std.debug.print("Initialized Doxa project in {s}/\n", .{name});
    } else {
        std.debug.print("Initialized Doxa project in current directory\n", .{});
    }
    return 0;
}

// Hello-world entry the scaffold compiles with `doxa run build.doxa`.
const scaffold_main =
    \\import io from @std()
    \\
    \\io.println("Hello, World!")
    \\
;

// Canonical build script shape (Context + Builder.executable + execute) with no
// external library dependencies, so the scaffold builds out of the box.
const scaffold_build =
    \\import build from @std()
    \\
    \\var c is build.Context.host()
    \\c.debug is false
    \\c.optimization is build.Optimization.Speed
    \\
    \\var exe is build.Executable.new("app", "src/main.doxa", "bin/app")
    \\
    \\c.addArtifact(exe)
    \\
    \\build.execute(c)
    \\
;

fn validName(name: []const u8) bool {
    if (name.len == 0 or name.len > 255 or name[0] == '-') return false;
    for (name) |c| {
        if (!std.ascii.isAlphanumeric(c) and c != '_' and c != '-') return false;
    }
    // Windows device names are reserved even when the project is created elsewhere.
    for ([_][]const u8{ "CON", "PRN", "AUX", "NUL" }) |device| {
        if (std.ascii.eqlIgnoreCase(name, device)) return false;
    }
    if (name.len == 4 and name[3] >= '1' and name[3] <= '9' and
        (std.ascii.eqlIgnoreCase(name[0..3], "COM") or std.ascii.eqlIgnoreCase(name[0..3], "LPT"))) return false;
    return true;
}

fn promptYesNo(io: std.Io, question: []const u8) !bool {
    std.debug.print("{s} [y/N] ", .{question});

    var stdin_buffer: [256]u8 = undefined;
    var stdin_reader = std.Io.File.stdin().reader(io, &stdin_buffer);
    const reader = &stdin_reader.interface;

    var line: [256]u8 = undefined;
    var len: usize = 0;
    while (true) {
        const byte = std.Io.Reader.takeByte(reader) catch |err| switch (err) {
            error.EndOfStream => break,
            else => return err,
        };
        if (byte == '\n') break;
        if (len == line.len) return false;
        line[len] = byte;
        len += 1;
    }

    const trimmed = std.mem.trim(u8, line[0..len], " \t\r");
    return std.ascii.eqlIgnoreCase(trimmed, "y") or std.ascii.eqlIgnoreCase(trimmed, "yes");
}
