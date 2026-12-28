const counter = @import("parts/counter.zig");
const left = @import("left.zig");

pub fn bump() i64 {
    return counter.bump(1);
}

pub fn bumpThroughLeft() i64 {
    return left.bump();
}

pub fn leftMarked() i64 {
    return left.marked();
}
