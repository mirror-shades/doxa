const broken = @import("broken.zig");

pub fn twice(x: i64) i64 {
    return broken.twice(x);
}
