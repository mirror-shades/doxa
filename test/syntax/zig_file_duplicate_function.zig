pub fn half(x: i64) i64 {
    return @divTrunc(x, 2);
}

// Zig refuses two functions of one name, and so does the import.
pub fn half(x: f64) f64 {
    return x / 2;
}
