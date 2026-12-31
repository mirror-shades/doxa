//! Compile project Zig units individually. Batch missing standard-library
//! units so one Zig invocation can share its work on Zig's own std.
const std = @import("std");
const Build = @import("context.zig").Build;
const module_graph = @import("../module/graph.zig");
const compiler = @import("../inline_zig/compiler.zig");
const Shim = compiler.Shim;
const ShimStore = compiler.ShimStore;
const object_file = @import("../utils/object_file.zig");
const hashing = @import("../utils/hashing.zig");
const Paths = std.array_list.Managed([]const u8);

/// The returned paths live in the build's path arena, through the final link.
pub fn compile(build: *Build, graph: *const module_graph.ModuleGraph) ![]const []const u8 {
    const arena = build.paths_arena.allocator();
    const units = try compiler.programZigUnits(arena, graph);
    const project = try ShimStore.init(build.io, arena, build.cache_dir, build.include_dirs);
    const shared = try ShimStore.init(build.io, arena, build.shared_dir, &.{});
    var paths = Paths.init(arena);
    var library = try std.array_list.Managed(Shim).initCapacity(arena, units.len);
    defer for (library.items) |*shim| shim.deinit(build.allocator);

    for (units) |record| {
        if (std.mem.startsWith(u8, record.stable_module_key, "std//")) {
            library.appendAssumeCapacity(try Shim.prepare(build, graph, shared, record));
        } else {
            build.has_project_zig = true;
            var shim = try Shim.prepare(build, graph, project, record);
            defer shim.deinit(build.allocator);
            const path = try shim.objectPath(arena, build.obj_ext);
            try compiler.compileObject(build, project, &.{shim}, path);
            try paths.append(path);
        }
    }
    const library_start = paths.items.len;
    std.mem.sort(Shim, library.items, {}, byKey);
    var chunks = std.mem.window(Shim, library.items, max_members, max_members);
    while (chunks.next()) |group| try compileGroup(build, shared, group, &paths);
    // A newly built group becomes a cache hit next time. Keep its position
    // in the link arguments stable even when mixing groups and singletons.
    std.mem.sort([]const u8, paths.items[library_start..], {}, byPath);
    return paths.items;
}

// The name doubles as a list of members, so a later project can reuse
// a batch when it needs those same units plus others. Bump this prefix for
// changes to the batch root or module wiring. Bound the filename including
// the extension and temporary publication suffix to fewer than 255 bytes.
const prefix = "std-v2-";
const key_len = @sizeOf(hashing.ShortHex);
const max_members = 12;

fn byKey(_: void, a: Shim, b: Shim) bool {
    return std.mem.lessThan(u8, &a.key, &b.key);
}

fn byPath(_: void, a: []const u8, b: []const u8) bool {
    return std.mem.lessThan(u8, a, b);
}

fn groupPath(arena: std.mem.Allocator, store: ShimStore, shims: []const Shim, ext: []const u8) ![]const u8 {
    std.debug.assert(shims.len > 0 and shims.len <= max_members);
    if (shims.len == 1) return shims[0].objectPath(arena, ext);
    var keys: [max_members * key_len]u8 = undefined;
    for (shims, 0..) |shim, i| @memcpy(keys[i * key_len ..][0..key_len], &shim.key);
    return std.fmt.allocPrint(arena, "{s}/{s}{s}.{s}", .{ store.wrappers, prefix, keys[0 .. shims.len * key_len], ext });
}

fn bit(i: usize) usize {
    return @as(usize, 1) << @intCast(i);
}

fn compileGroup(build: *Build, store: ShimStore, shims: []const Shim, paths: *Paths) !void {
    const arena = build.paths_arena.allocator();
    const full_path = try groupPath(arena, store, shims, build.obj_ext);
    // Most repeat builds need one lookup and no directory scan.
    if (shims.len == 1) {
        try compiler.compileObject(build, store, shims, full_path);
        return paths.append(full_path);
    }
    if (object_file.isValidFile(build.io, .cwd(), full_path)) return paths.append(full_path);

    // One bit per sorted wrapper, hence at most 4096 possible subsets.
    const groups = try arena.alloc(Group, bit(shims.len));
    @memset(groups, .{});
    if (shims.len > 2) try findBatches(build, store, shims, groups);
    for (shims, 0..) |shim, i| {
        const path = try shim.objectPath(arena, build.obj_ext);
        if (object_file.isValidFile(build.io, .cwd(), path)) groups[bit(i)].path = path;
    }

    const used = try reuse(groups, paths);
    if (used == groups.len - 1) return;
    var missing: [max_members]Shim = undefined;
    var count: usize = 0;
    for (shims, 0..) |shim, i| {
        if (used & bit(i) != 0) continue;
        missing[count] = shim;
        count += 1;
    }
    const path = if (used == 0) full_path else try groupPath(arena, store, missing[0..count], build.obj_ext);
    try compiler.compileObject(build, store, missing[0..count], path);
    try paths.append(path);
}

const Group = struct {
    path: ?[]const u8 = null,
    // Fewest cached objects covering this subset, and the last one added.
    count: u8 = std.math.maxInt(u8),
    last: usize = 0,
};

/// Only accept batches whose members are all requested, current, and in
/// canonical order. The filename supplies the keys without a sidecar.
fn findBatches(build: *Build, store: ShimStore, shims: []const Shim, groups: []Group) !void {
    const arena = build.paths_arena.allocator();
    const io = build.io;
    const dir = try std.Io.Dir.cwd().openDir(io, store.wrappers, .{ .iterate = true });
    defer dir.close(io);
    const suffix = try std.mem.concat(arena, u8, &.{ ".", build.obj_ext });
    var it = dir.iterate();
    next: while (try it.next(io)) |entry| {
        const name = entry.name;
        if (entry.kind != .file or !std.mem.startsWith(u8, name, prefix) or !std.mem.endsWith(u8, name, suffix)) continue;
        const keys = name[prefix.len .. name.len - suffix.len];
        const count = keys.len / key_len;
        if (keys.len % key_len != 0 or count < 2 or count >= shims.len) continue;
        var mask: usize = 0;
        var i: usize = 0;
        for (0..count) |n| {
            const key = keys[n * key_len ..][0..key_len];
            while (i < shims.len and !std.mem.eql(u8, &shims[i].key, key)) : (i += 1) {}
            if (i == shims.len) continue :next;
            mask |= bit(i);
            i += 1;
        }
        if (!object_file.isValidFile(io, dir, name)) continue;
        groups[mask].path = try std.fmt.allocPrint(arena, "{s}/{s}", .{ store.wrappers, name });
    }
}

/// Maximize reuse without linking a wrapper twice. For instance, if AB, AC
/// and BD are cached, taking AB first would force a new CD compilation.
/// Visit masks in numeric order so ties are independent of directory order.
fn reuse(groups: []Group, paths: *Paths) !usize {
    groups[0].count = 0;
    var best: usize = 0;
    for (groups, 0..) |object, mask| {
        if (object.path == null) continue;
        for (groups, 0..) |prior, used| {
            if (used & mask != 0) continue;
            const combined = used | mask;
            const count = prior.count +| 1;
            if (count >= groups[combined].count) continue;
            groups[combined].count = count;
            groups[combined].last = mask;
            if (@popCount(combined) > @popCount(best) or
                (@popCount(combined) == @popCount(best) and count < groups[best].count))
                best = combined;
        }
    }
    var remaining = best;
    while (remaining != 0) {
        const last = groups[remaining].last;
        try paths.append(groups[last].path.?);
        remaining ^= last;
    }
    return best;
}

test "overlapping standard-library batches use a complete disjoint cover" {
    var groups = [_]Group{.{}} ** 16;
    groups[0b0011].path = "AB";
    groups[0b0101].path = "AC";
    groups[0b1010].path = "BD";
    var paths = Paths.init(std.testing.allocator);
    defer paths.deinit();
    try std.testing.expectEqual(0b1111, try reuse(&groups, &paths));
    try std.testing.expectEqual(2, paths.items.len);
    try std.testing.expectEqualStrings("BD", paths.items[0]);
    try std.testing.expectEqualStrings("AC", paths.items[1]);
}
