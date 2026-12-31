//! Check that a type and its nested elements have representable storage.

const std = @import("std");
const ast = @import("../../../ast/ast.zig");
const reporting = @import("../../../utils/reporting.zig");
const SemanticAnalyzer = @import("../semantic.zig").SemanticAnalyzer;
const ErrorCode = @import("../../../utils/errors.zig").ErrorCode;
const ErrorList = @import("../../../utils/errors.zig").ErrorList;

/// The most elements a fixed array holds, its rows multiplied out. Codegen
/// multiplies them by an element's size, in bytes and in bits, and never
/// overflows below this; no machine has the memory for as many.
pub const max_fixed_elements = 1 << 40;

pub const too_many_elements = std.fmt.comptimePrint("a fixed array holds at most {d} elements, counting every row's", .{max_fixed_elements});

/// Whether the array `t` is written with more than `max_fixed_elements`. A
/// length of zero counts as one: the others are multiplied out all the same.
pub fn exceedsFixedElements(t: *const ast.TypeInfo) bool {
    var total: u64 = 1;
    var level: ?*const ast.TypeInfo = t;
    while (level) |at| : (level = at.array_type) {
        if (at.base != .Array) break;
        total *|= @max(1, at.array_size orelse at.declared_size orelse break);
    }
    return total > max_fixed_elements;
}

/// What, if anything, keeps `t` from being a type codegen can lower.
pub const Incompleteness = enum {
    complete,
    array_element,
    fixed_row,
    fixed_member,
    fixed_length,
    named,
    union_members,

    pub fn storageError(self: Incompleteness) ?[]const u8 {
        return switch (self) {
            .fixed_row => "a dynamic array cannot store fixed rows; use dynamic rows or a fully fixed array",
            .fixed_member => "a union cannot store a fixed array; use a dynamic array member",
            .fixed_length => too_many_elements,
            else => null,
        };
    }
};

/// A declared destination may never be read. Check it here as well as
/// checking inferred expression types when analysis finishes.
pub fn checkArrayStorage(self: *SemanticAnalyzer, t: *const ast.TypeInfo, location: ?reporting.Location) ErrorList!void {
    const message = incompleteness(t).storageError() orelse return;
    self.reporter.reportCompileError(location, ErrorCode.INVALID_ARRAY_TYPE, "{s}", .{message});
    self.fatal_error = true;
    return error.TypeMismatch;
}

pub fn incompleteness(t: *const ast.TypeInfo) Incompleteness {
    return switch (t.base) {
        .Array => blk: {
            const element = t.array_type orelse return .array_element;
            // Dynamic arrays of arrays store pointers to headers. A fixed
            // row has no header and cannot occupy one of those slots.
            if (t.array_storage != .fixed and element.base == .Array and element.array_storage == .fixed) return .fixed_row;
            if (t.array_storage == .fixed and exceedsFixedElements(t)) return .fixed_length;
            break :blk incompleteness(element);
        },
        .Custom, .Enum => if (t.custom_type == null) .named else .complete,
        .Union => {
            const u = t.union_type orelse return .union_members;
            if (u.types.len == 0) return .union_members;
            for (u.types) |member| {
                // The runtime copies and renders an array payload by header.
                if (member.base == .Array and member.array_storage == .fixed) return .fixed_member;
                const member_state = incompleteness(member);
                if (member_state != .complete) return member_state;
            }
            return .complete;
        },
        else => .complete,
    };
}

/// Whether an array in `t` still lacks the element type an empty literal takes
/// from its context: `[]`, or `[[]]` at any depth.
pub fn hasUninferredElement(t: *const ast.TypeInfo) bool {
    if (t.base != .Array) return false;
    return hasUninferredElement(t.array_type orelse return true);
}
