//! The borrow `each n in ^path` takes (`docs/loops.md`, plan/plain-store-copies.md
//! step 3). The body may change the elements through `n`, so nothing else in
//! it may write or lend the path, a prefix of it, or anything under it. A
//! method that writes its receiver writes the path it is called on.
//!
//! One lexical walk: analysis visits every write and loan in the body while
//! the borrow is live, and each is compared with it by path. Comparing
//! spellings is complete because plain stores copy (two names never share
//! storage) and a visible name is never redeclared (E1035), so within the
//! body a name has one binding.

const std = @import("std");
const ast = @import("../../ast/ast.zig");
const Location = @import("../../utils/reporting.zig").Location;
const SemanticAnalyzer = @import("semantic.zig").SemanticAnalyzer;
const ErrorCode = @import("../../utils/errors.zig").ErrorCode;

/// A live `^` borrow of an `each` loop.
pub const Borrow = struct {
    /// The borrowed path, root first: `game.players` is `{game, players}`.
    path: []const []const u8,
    source: *ast.Expr,
    /// The body's name for the element, which is what it holds under `path`.
    element: []const u8,
};

/// What a write or loan does, for its diagnostic.
pub const Access = enum {
    write,
    resize,
    lend,
    borrow,

    fn verb(self: Access) []const u8 {
        return switch (self) {
            .write => "writes",
            .resize => "resizes",
            .lend => "lends",
            .borrow => "borrows",
        };
    }
};

/// Rule 1: the source of a borrow is a variable, or `this`, followed by
/// struct fields only. Null for any other expression.
pub fn sourcePath(alloc: std.mem.Allocator, e: *ast.Expr) !?[]const []const u8 {
    var segments: std.ArrayListUnmanaged([]const u8) = .empty;
    var at = e;
    while (true) switch (at.data) {
        .FieldAccess => |fa| {
            try segments.append(alloc, fa.field.lexeme);
            at = fa.object;
        },
        .Variable => |name| {
            try segments.append(alloc, name.lexeme);
            break;
        },
        .This => {
            try segments.append(alloc, "this");
            break;
        },
        else => {
            segments.deinit(alloc);
            return null;
        },
    };
    std.mem.reverse([]const u8, segments.items);
    return segments.items;
}

/// The storage a write to `target` reaches, as a path, root first: the
/// fields of `target` up to its first index (a write to an element is a write
/// under the array). Null for a target no binding holds: a call's result is
/// a fresh value.
fn writtenPath(alloc: std.mem.Allocator, target: *ast.Expr) !?[]const []const u8 {
    var segments: std.ArrayListUnmanaged([]const u8) = .empty;
    var at = target;
    while (true) switch (at.data) {
        .FieldAccess => |fa| {
            try segments.append(alloc, fa.field.lexeme);
            at = fa.object;
        },
        .Index => |idx| {
            segments.clearRetainingCapacity();
            at = idx.array;
        },
        .Grouping => |g| at = g orelse break,
        .Cast => at = narrowed(at) orelse break,
        .Variable => |name| {
            try segments.append(alloc, name.lexeme);
            std.mem.reverse([]const u8, segments.items);
            return segments.items;
        },
        .This => {
            try segments.append(alloc, "this");
            std.mem.reverse([]const u8, segments.items);
            return segments.items;
        },
        else => break,
    };
    segments.deinit(alloc);
    return null;
}

/// The storage of the binding an analyzed path is rooted at; null for `this`
/// and for a fresh value.
fn rootStorage(self: *const SemanticAnalyzer, path: *const ast.Expr) ?u32 {
    var at = path;
    while (true) {
        // A name, or a namespace's global, which is itself a root.
        if (self.getStoreTarget(at.base.id)) |target| return target.storage;
        at = switch (at.data) {
            .FieldAccess => |fa| fa.object,
            .Index => |idx| idx.array,
            .Grouping => |g| g orelse return null,
            .Cast => narrowed(at) orelse return null,
            else => return null,
        };
    }
}

/// What `x as T else ...` goes on with when `x` is a `T`: `x` itself, in
/// place. With a `then`, the value is a branch's.
fn narrowed(expr: *const ast.Expr) ?*ast.Expr {
    const cast = expr.data.Cast;
    return if (cast.then_branch == null) cast.value else null;
}

/// Whether one path is a prefix of the other: the same storage, or one
/// holding the other.
fn overlaps(a: []const []const u8, b: []const []const u8) bool {
    for (a[0..@min(a.len, b.len)], b[0..@min(a.len, b.len)]) |x, y| {
        if (!std.mem.eql(u8, x, y)) return false;
    }
    return true;
}

fn render(alloc: std.mem.Allocator, path: []const []const u8) ![]const u8 {
    return std.mem.join(alloc, ".", path);
}

/// Rule 2: `access` to `target` (at `at`) overlaps no live borrow.
pub fn check(self: *SemanticAnalyzer, target: *ast.Expr, at: *ast.Expr, access: Access) !void {
    if (self.borrows.items.len == 0) return;
    const path = try writtenPath(self.allocator, target) orelse return;
    defer self.allocator.free(path);
    try checkPath(self, path, at, access);
}

/// Rule 2 for a path already known: a nested borrow's.
pub fn checkPath(self: *SemanticAnalyzer, path: []const []const u8, at: *ast.Expr, access: Access) !void {
    const borrow = overlapping(self, path) orelse return;
    const written = try render(self.allocator, path);
    defer self.allocator.free(written);
    const borrowed = try render(self.allocator, borrow.path);
    defer self.allocator.free(borrowed);
    self.reporter.reportCompileError(
        at.base.location(),
        ErrorCode.BORROW_CONFLICT,
        "this {s} '{s}', which an enclosing 'each' borrows as '^{s}': change the elements through the loop's binding",
        .{ access.verb(), written, borrowed },
    );
    self.fatal_error = true;
}

/// The outermost live borrow `path` overlaps.
fn overlapping(self: *const SemanticAnalyzer, path: []const []const u8) ?Borrow {
    for (self.borrows.items) |borrow| {
        if (overlaps(path, borrow.path)) return borrow;
    }
    return null;
}

/// The live borrow a method called on `receiver` breaks if it writes its
/// receiver. Which methods do is known once every body is analyzed
/// (`program.settleGuardedReceivers`).
pub fn overReceiver(self: *SemanticAnalyzer, receiver: *ast.Expr) !?Borrow {
    if (self.borrows.items.len == 0) return null;
    const path = try writtenPath(self.allocator, receiver) orelse return null;
    defer self.allocator.free(path);
    return overlapping(self, path);
}

/// Rule 2 for a method that writes the `receiver` it is called on, while an
/// `each` borrows `source`.
pub fn reportReceiver(self: *SemanticAnalyzer, method: []const u8, receiver: *ast.Expr, source: *ast.Expr, at: Location) !void {
    const written = try render(self.allocator, (try writtenPath(self.allocator, receiver)).?);
    const borrowed = try render(self.allocator, (try sourcePath(self.allocator, source)).?);
    self.reporter.reportCompileError(
        at,
        ErrorCode.BORROW_CONFLICT,
        "'{s}' changes its receiver '{s}', which an enclosing 'each' borrows as '^{s}': change the elements through the loop's binding",
        .{ method, written, borrowed },
    );
}

/// The path a method is called on, when lending it the analyzed variable
/// `arg` as `^` too would give it a second way to the same storage: `arg` is
/// the path's root, or an element an `each` borrows from under the path.
pub fn receiverLent(self: *SemanticAnalyzer, receiver: *ast.Expr, arg: *const ast.Expr) !?[]const u8 {
    const held = try writtenPath(self.allocator, receiver) orelse return null;
    defer self.allocator.free(held);
    // A global has two spellings, `g` and `m.g`, and one storage.
    if (rootStorage(self, receiver)) |root| if (rootStorage(self, arg)) |lent| {
        if (root == lent) return try render(self.allocator, held);
    };
    const lent = [_][]const u8{arg.data.Variable.lexeme};
    var path: []const []const u8 = &lent;
    var live = self.borrows.items;
    while (!overlaps(path, held)) {
        // An element is under the path its loop borrows, whose root may be
        // the element of a loop further out.
        path = while (live.len > 0) {
            const borrow = live[live.len - 1];
            live = live[0 .. live.len - 1];
            if (std.mem.eql(u8, borrow.element, path[0])) break borrow.path;
        } else return null;
    }
    return try render(self.allocator, held);
}
