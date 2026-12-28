//! Reached by two modules, and by two files of one of them.
const left = @import("../left.zig");
const step = @import("../../zig_import/step.zig");

var count: i64 = 0;

pub fn bump(by: i64) i64 {
    count += by * step.one;
    return count;
}

pub fn markLeft() void {
    left.mark += 10;
}
