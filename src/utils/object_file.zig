//! Structural validation for cached native object files.
//!
//! A cache entry is named by its input key, not by its bytes, so a non-empty
//! file is not proof that the object is usable: a filesystem that drops
//! delayed allocations after running out of space can leave a full-sized,
//! all-zero file under the published name. Checking the platform object magic
//! lets a stale or corrupt entry be discarded and rebuilt instead of reaching
//! the linker.

const std = @import("std");

pub const HEADER_LEN = 64;

pub fn isValidHeader(bytes: []const u8) bool {
    return isElf(bytes) or isMachO(bytes) or isCoff(bytes) or isWasm(bytes);
}

pub fn isValidFile(io: std.Io, dir: std.Io.Dir, sub_path: []const u8) bool {
    const file = dir.openFile(io, sub_path, .{}) catch return false;
    defer file.close(io);
    var header: [HEADER_LEN]u8 = undefined;
    const n = file.readPositionalAll(io, &header, 0) catch return false;
    return isValidHeader(header[0..n]);
}

fn isElf(bytes: []const u8) bool {
    return bytes.len >= 52 and std.mem.eql(u8, bytes[0..4], "\x7fELF");
}

fn isWasm(bytes: []const u8) bool {
    return bytes.len >= 8 and std.mem.eql(u8, bytes[0..4], "\x00asm");
}

fn isMachO(bytes: []const u8) bool {
    if (bytes.len < 28) return false;
    const magic = std.mem.readInt(u32, bytes[0..4], .little);
    return switch (magic) {
        0xfeedface,
        0xfeedfacf,
        0xcefaedfe,
        0xcffaedfe,
        0xcafebabe,
        0xbebafeca,
        => true,
        else => false,
    };
}

fn isCoff(bytes: []const u8) bool {
    if (bytes.len < 20) return false;
    const machine = std.mem.readInt(u16, bytes[0..2], .little);
    return switch (machine) {
        0x014c,
        0x0162,
        0x0166,
        0x0168,
        0x0169,
        0x0184,
        0x01a2,
        0x01a3,
        0x01a4,
        0x01a6,
        0x01a8,
        0x01c0,
        0x01c2,
        0x01c4,
        0x01d3,
        0x01f0,
        0x01f1,
        0x01f2,
        0x0200,
        0x0266,
        0x0284,
        0x0366,
        0x0466,
        0x0520,
        0x0cef,
        0x0ebc,
        0x5032,
        0x5064,
        0x5128,
        0x6232,
        0x6264,
        0x8664,
        0xa641,
        0xa64e,
        0xaa64,
        => true,
        else => false,
    };
}
