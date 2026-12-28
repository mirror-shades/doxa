//! Imports a file that is not there, which is reported here.
const gone = @import("missing.zig");

pub fn twice(x: i64) i64 {
    return gone.twice(x);
}
