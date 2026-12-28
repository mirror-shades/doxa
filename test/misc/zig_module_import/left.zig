const counter = @import("./parts/counter.zig");
const step = @import("../zig_import/step.zig");
const config: struct { limit: i64 } = @import("config.zon");

pub var mark: i64 = 1;

pub fn bump() i64 {
    return counter.bump(step.one);
}

pub fn markThroughCounter() i64 {
    counter.markLeft();
    return mark;
}

pub fn marked() i64 {
    return mark;
}

pub fn limit() i64 {
    return config.limit;
}
