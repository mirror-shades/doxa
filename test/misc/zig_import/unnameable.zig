//! Imports a file whose path cannot name a Zig module.
const odds = @import("a=b.zig");

pub fn twice(x: i64) i64 {
    return odds.twice(x);
}
