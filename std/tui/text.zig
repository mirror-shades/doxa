//! Text as the terminal draws it: the clusters a string divides into, the
//! columns each takes, and the boundaries between them. Pure: no state, no
//! allocation, the same on every target.
//!
//! A cluster is what one cell holds and what an edit moves by. Its width is
//! what the terminal advances for it, which is not always what Unicode says:
//! a terminal that has not confirmed mode 2027 advances by the sum of a
//! cluster's code points' widths (`plan/terminal.md`, Text), and this file
//! measures the same way.
//!
//! A cluster is a code point and the zero-width code points after it, so an
//! emoji ZWJ family is three clusters of two columns, as such a terminal
//! draws it. A control code is a cluster of its own, with no width, and is
//! never drawn; so is CR LF. Bytes that are not UTF-8 are a cluster of their
//! own, drawn as U+FFFD, one column wide.
//!
//! TODO: Phase 7 replaces the compact tables below with ones generated from
//! the Unicode data, and segments by UAX #29.

const std = @import("std");

/// What a cell holds for bytes that are not UTF-8.
pub const replacement = "\u{FFFD}";

// ---------------------------------------------------------------------------
// Scalars
// ---------------------------------------------------------------------------

/// What the bytes at the start of a string hold.
pub const Scalar = struct {
    /// The code point, or U+FFFD for bytes that are not one.
    value: u21,
    /// The bytes it spans: a whole sequence, or for bytes that are not UTF-8
    /// the longest prefix of a well-formed sequence they start (Unicode's
    /// "maximal subpart"), so one U+FFFD stands for it whatever follows.
    len: u3,
    status: Status,

    pub const Status = enum {
        valid,
        /// A stray byte, or a sequence broken at `len`.
        invalid,
        /// A well-formed start of a sequence that the string ends inside.
        truncated,
    };
};

/// The scalar `s` starts with; `s` is not empty.
pub fn decode(s: []const u8) Scalar {
    const lead = s[0];
    if (lead < 0x80) return .{ .value = lead, .len = 1, .status = .valid };
    // The sequence's length, and the range its second byte falls in, which
    // rules out overlong forms, surrogates and code points past U+10FFFF.
    const len: u3, const low: u8, const high: u8 = switch (lead) {
        0xc2...0xdf => .{ 2, 0x80, 0xbf },
        0xe0 => .{ 3, 0xa0, 0xbf },
        0xe1...0xec, 0xee...0xef => .{ 3, 0x80, 0xbf },
        0xed => .{ 3, 0x80, 0x9f },
        0xf0 => .{ 4, 0x90, 0xbf },
        0xf1...0xf3 => .{ 4, 0x80, 0xbf },
        0xf4 => .{ 4, 0x80, 0x8f },
        else => return .{ .value = 0xfffd, .len = 1, .status = .invalid },
    };
    var value: u21 = lead & (@as(u8, 0x7f) >> len);
    var i: u3 = 1;
    while (i < len) : (i += 1) {
        if (i == s.len) return .{ .value = 0xfffd, .len = i, .status = .truncated };
        const byte = s[i];
        const min: u8 = if (i == 1) low else 0x80;
        const max: u8 = if (i == 1) high else 0xbf;
        if (byte < min or byte > max) return .{ .value = 0xfffd, .len = i, .status = .invalid };
        value = value << 6 | (byte & 0x3f);
    }
    return .{ .value = value, .len = len, .status = .valid };
}

// ---------------------------------------------------------------------------
// Code point widths
// ---------------------------------------------------------------------------

/// How a code point is drawn.
const Class = enum {
    /// A C0 or C1 control code or DEL: never drawn.
    control,
    /// Drawn over the code point before it, taking no column of its own.
    zero,
    narrow,
    wide,

    fn columns(class: Class) u2 {
        return switch (class) {
            .control, .zero => 0,
            .narrow => 1,
            .wide => 2,
        };
    }
};

fn classify(code_point: u21) Class {
    if (code_point < 0x20 or (code_point >= 0x7f and code_point < 0xa0)) return .control;
    // Nothing below the combining marks is zero-width or wide.
    if (code_point < 0x300) return .narrow;
    if (within(&zero_width, code_point)) return .zero;
    if (within(&wide, code_point)) return .wide;
    return .narrow;
}

/// An inclusive range of code points.
const Range = struct { u21, u21 };

fn within(ranges: []const Range, code_point: u21) bool {
    return std.sort.binarySearch(Range, ranges, code_point, struct {
        fn order(point: u21, range: Range) std.math.Order {
            if (point < range[0]) return .lt;
            if (point > range[1]) return .gt;
            return .eq;
        }
    }.order) != null;
}

/// Zero-width code points: the combining marks of Latin, Greek, Cyrillic,
/// Hebrew, Arabic, Devanagari and Thai text and the blocks of combining marks
/// any script uses; the zero-width and directional format characters; the
/// variation selectors and tags emoji sequences use; and the Hangul jamo
/// vowels and final consonants that compose a syllable with the consonant
/// before them. Checked against Unicode 15.0; an unassigned code point
/// between two marks counts as one.
const zero_width = [_]Range{
    .{ 0x0300, 0x036f }, // Combining Diacritical Marks
    .{ 0x0483, 0x0489 }, // Cyrillic
    .{ 0x0591, 0x05bd }, .{ 0x05bf, 0x05bf }, .{ 0x05c1, 0x05c2 }, .{ 0x05c4, 0x05c5 }, .{ 0x05c7, 0x05c7 }, // Hebrew
    .{ 0x0610, 0x061a }, .{ 0x061c, 0x061c }, .{ 0x064b, 0x065f }, .{ 0x0670, 0x0670 }, // Arabic
    .{ 0x06d6, 0x06dc }, .{ 0x06df, 0x06e4 }, .{ 0x06e7, 0x06e8 }, .{ 0x06ea, 0x06ed },
    .{ 0x0900, 0x0902 }, .{ 0x093a, 0x093a }, .{ 0x093c, 0x093c }, .{ 0x0941, 0x0948 }, // Devanagari
    .{ 0x094d, 0x094d }, .{ 0x0951, 0x0957 }, .{ 0x0962, 0x0963 },
    .{ 0x0e31, 0x0e31 }, .{ 0x0e34, 0x0e3a }, .{ 0x0e47, 0x0e4e }, // Thai
    .{ 0x1160, 0x11ff }, // Hangul Jamo vowels and final consonants
    .{ 0x1ab0, 0x1aff }, // Combining Diacritical Marks Extended
    .{ 0x1dc0, 0x1dff }, // Combining Diacritical Marks Supplement
    .{ 0x200b, 0x200f }, // zero-width space, non-joiner and joiner; direction marks
    .{ 0x202a, 0x202e }, // directional embeddings and overrides
    .{ 0x2060, 0x206f }, // word joiner, invisible operators, directional isolates
    .{ 0x20d0, 0x20f0 }, // Combining Diacritical Marks for Symbols, the keycap among them
    .{ 0x302a, 0x302d }, // ideographic tone marks
    .{ 0x3099, 0x309a }, // kana voicing marks
    .{ 0xd7b0, 0xd7ff }, // Hangul Jamo Extended-B
    .{ 0xfe00, 0xfe0f }, // Variation Selectors
    .{ 0xfe20, 0xfe2f }, // Combining Half Marks
    .{ 0xfeff, 0xfeff }, // zero-width no-break space
    .{ 0xfff9, 0xfffb }, // interlinear annotation
    .{ 0xe0001, 0xe01ef }, // tags, Variation Selectors Supplement
};

/// Wide code points: East Asian Width W and F in Unicode 15.0, which the
/// emoji with emoji presentation are among; an unassigned code point between
/// two wide ones counts as one.
const wide = [_]Range{
    .{ 0x1100, 0x115f },   .{ 0x231a, 0x231b },   .{ 0x2329, 0x232a },   .{ 0x23e9, 0x23ec },
    .{ 0x23f0, 0x23f0 },   .{ 0x23f3, 0x23f3 },   .{ 0x25fd, 0x25fe },   .{ 0x2614, 0x2615 },
    .{ 0x2648, 0x2653 },   .{ 0x267f, 0x267f },   .{ 0x2693, 0x2693 },   .{ 0x26a1, 0x26a1 },
    .{ 0x26aa, 0x26ab },   .{ 0x26bd, 0x26be },   .{ 0x26c4, 0x26c5 },   .{ 0x26ce, 0x26ce },
    .{ 0x26d4, 0x26d4 },   .{ 0x26ea, 0x26ea },   .{ 0x26f2, 0x26f3 },   .{ 0x26f5, 0x26f5 },
    .{ 0x26fa, 0x26fa },   .{ 0x26fd, 0x26fd },   .{ 0x2705, 0x2705 },   .{ 0x270a, 0x270b },
    .{ 0x2728, 0x2728 },   .{ 0x274c, 0x274c },   .{ 0x274e, 0x274e },   .{ 0x2753, 0x2755 },
    .{ 0x2757, 0x2757 },   .{ 0x2795, 0x2797 },   .{ 0x27b0, 0x27b0 },   .{ 0x27bf, 0x27bf },
    .{ 0x2b1b, 0x2b1c },   .{ 0x2b50, 0x2b50 },   .{ 0x2b55, 0x2b55 },   .{ 0x2e80, 0x3029 },
    .{ 0x302e, 0x303e },   .{ 0x3041, 0x3096 },   .{ 0x309b, 0x3247 },   .{ 0x3250, 0x4dbf },
    .{ 0x4e00, 0xa4c6 },   .{ 0xa960, 0xa97c },   .{ 0xac00, 0xd7a3 },   .{ 0xf900, 0xfaff },
    .{ 0xfe10, 0xfe19 },   .{ 0xfe30, 0xfe6b },   .{ 0xff01, 0xff60 },   .{ 0xffe0, 0xffe6 },
    .{ 0x16fe0, 0x16fe3 }, .{ 0x16ff0, 0x1b2fb }, .{ 0x1f004, 0x1f004 }, .{ 0x1f0cf, 0x1f0cf },
    .{ 0x1f18e, 0x1f18e }, .{ 0x1f191, 0x1f19a }, .{ 0x1f200, 0x1f320 }, .{ 0x1f32d, 0x1f335 },
    .{ 0x1f337, 0x1f37c }, .{ 0x1f37e, 0x1f393 }, .{ 0x1f3a0, 0x1f3ca }, .{ 0x1f3cf, 0x1f3d3 },
    .{ 0x1f3e0, 0x1f3f0 }, .{ 0x1f3f4, 0x1f3f4 }, .{ 0x1f3f8, 0x1f43e }, .{ 0x1f440, 0x1f440 },
    .{ 0x1f442, 0x1f4fc }, .{ 0x1f4ff, 0x1f53d }, .{ 0x1f54b, 0x1f54e }, .{ 0x1f550, 0x1f567 },
    .{ 0x1f57a, 0x1f57a }, .{ 0x1f595, 0x1f596 }, .{ 0x1f5a4, 0x1f5a4 }, .{ 0x1f5fb, 0x1f64f },
    .{ 0x1f680, 0x1f6c5 }, .{ 0x1f6cc, 0x1f6cc }, .{ 0x1f6d0, 0x1f6d2 }, .{ 0x1f6d5, 0x1f6df },
    .{ 0x1f6eb, 0x1f6ec }, .{ 0x1f6f4, 0x1f6fc }, .{ 0x1f7e0, 0x1f7f0 }, .{ 0x1f90c, 0x1f93a },
    .{ 0x1f93c, 0x1f945 }, .{ 0x1f947, 0x1f9ff }, .{ 0x1fa70, 0x1faf8 }, .{ 0x20000, 0x3fffd },
};

// ---------------------------------------------------------------------------
// Clusters
// ---------------------------------------------------------------------------

pub const Cluster = struct {
    /// Its bytes, a slice of the string.
    bytes: []const u8,
    /// The columns the terminal advances for it.
    width: u2,
    kind: Kind,

    pub const Kind = enum {
        /// Code points drawn as they are.
        text,
        /// A control code, or CR LF: never drawn.
        control,
        /// Bytes that are not UTF-8: drawn as U+FFFD.
        invalid,
    };
};

/// The clusters of a string, in order.
pub const Clusters = struct {
    s: []const u8,
    /// Where the next cluster starts.
    index: usize = 0,

    pub fn next(it: *Clusters) ?Cluster {
        if (it.index == it.s.len) return null;
        const start = it.index;
        const first = decode(it.s[start..]);
        it.index += first.len;
        if (first.status != .valid) return .{ .bytes = it.s[start..it.index], .width = 1, .kind = .invalid };
        const class = classify(first.value);
        if (class == .control) {
            if (first.value == '\r' and it.index < it.s.len and it.s[it.index] == '\n') it.index += 1;
            return .{ .bytes = it.s[start..it.index], .width = 0, .kind = .control };
        }
        while (it.index < it.s.len) {
            const mark = decode(it.s[it.index..]);
            if (mark.status != .valid or classify(mark.value) != .zero) break;
            it.index += mark.len;
        }
        return .{ .bytes = it.s[start..it.index], .width = class.columns(), .kind = .text };
    }
};

pub fn clusters(s: []const u8) Clusters {
    return .{ .s = s };
}

/// The columns `s` takes.
pub fn width(s: []const u8) usize {
    var total: usize = 0;
    var it = clusters(s);
    while (it.next()) |cluster| total += cluster.width;
    return total;
}

/// The byte length of the longest prefix of `s` that fits in `columns`,
/// ending on a cluster boundary.
pub fn fit(s: []const u8, columns: usize) usize {
    var used: usize = 0;
    var it = clusters(s);
    while (it.next()) |cluster| {
        if (used + cluster.width > columns) return it.index - cluster.bytes.len;
        used += cluster.width;
    }
    return s.len;
}

/// The first cluster boundary after byte `offset`; the end of `s` from there
/// on.
pub fn nextBoundary(s: []const u8, offset: usize) usize {
    if (offset >= s.len) return s.len;
    return clusterAt(s, offset).end;
}

/// The last cluster boundary before byte `offset`: 0 from the start, and the
/// end of `s` past it.
pub fn previousBoundary(s: []const u8, offset: usize) usize {
    if (offset == 0) return 0;
    if (offset > s.len) return s.len;
    return clusterAt(s, offset - 1).start;
}

/// Where the cluster holding byte `offset` starts and ends.
fn clusterAt(s: []const u8, offset: usize) struct { start: usize, end: usize } {
    var it: Clusters = .{ .s = s, .index = anchor(s, offset) };
    while (true) {
        const start = it.index;
        _ = it.next();
        if (it.index > offset) return .{ .start = start, .end = it.index };
    }
}

/// A cluster boundary at or before byte `offset`: the start of the nearest
/// scalar there that no cluster before it can take in. A lead byte or an
/// ASCII byte always starts a scalar, and only a valid zero-width one, or LF
/// after CR, joins the cluster before it; so the walk back is a few bytes
/// unless it crosses a run of marks.
fn anchor(s: []const u8, offset: usize) usize {
    var i = offset;
    while (i > 0) : (i -= 1) {
        if (s[i] & 0xc0 == 0x80) continue;
        if (s[i] == '\n' and s[i - 1] == '\r') continue;
        const scalar = decode(s[i..]);
        if (scalar.status == .valid and classify(scalar.value) == .zero) continue;
        return i;
    }
    return 0;
}

// ---------------------------------------------------------------------------
// Tests
// ---------------------------------------------------------------------------

const testing = std.testing;

test "a code point's width is what a terminal that counts code points advances" {
    const cases = [_]struct { u21, u2 }{
        .{ 'a', 1 },
        .{ 0xe9, 1 }, // é, precomposed
        .{ 0xad, 1 }, // soft hyphen
        .{ 0x0301, 0 }, // combining acute
        .{ 0x05b4, 0 }, // Hebrew hiriq
        .{ 0x064e, 0 }, // Arabic fatha
        .{ 0x0941, 0 }, // Devanagari vowel sign u
        .{ 0x093e, 1 }, // Devanagari vowel sign aa, a spacing mark
        .{ 0x0e31, 0 }, // Thai mai han-akat
        .{ 0x200d, 0 }, // zero-width joiner
        .{ 0xfe0f, 0 }, // variation selector 16
        .{ 0x20e3, 0 }, // combining enclosing keycap
        .{ 0xe0067, 0 }, // tag g
        .{ 0x1160, 0 }, // Hangul jungseong filler
        .{ 0x1100, 2 }, // Hangul choseong kiyeok
        .{ 0xac00, 2 }, // 가
        .{ 0x4e2d, 2 }, // 中
        .{ 0x3042, 2 }, // あ
        .{ 0x3099, 0 }, // combining voiced mark, inside a wide block
        .{ 0x3000, 2 }, // ideographic space
        .{ 0xff21, 2 }, // fullwidth A
        .{ 0xff61, 1 }, // halfwidth ideographic full stop
        .{ 0x1f600, 2 }, // 😀
        .{ 0x1f468, 2 }, // 👨
        .{ 0x1f3fd, 2 }, // a skin tone modifier
        .{ 0x1f321, 1 }, // 🌡, text presentation by default
        .{ 0x1f1fa, 1 }, // a regional indicator
        .{ 0x2764, 1 }, // ❤, text presentation by default
        .{ 0x231a, 2 }, // ⌚
        .{ 0x2500, 1 }, // box drawing
        .{ 0x2588, 1 }, // full block
        .{ 0x20000, 2 }, // CJK Extension B
    };
    for (cases) |case| {
        errdefer std.debug.print("U+{X:0>4}\n", .{case[0]});
        try testing.expectEqual(case[1], classify(case[0]).columns());
    }
    try testing.expectEqual(Class.control, classify(0x1b));
    try testing.expectEqual(Class.control, classify(0x7f));
    try testing.expectEqual(Class.control, classify(0x85));
}

test "the tables are sorted and disjoint, so the search finds every range" {
    for ([_][]const Range{ &zero_width, &wide }) |ranges| {
        for (ranges, 0..) |range, i| {
            try testing.expect(range[0] <= range[1]);
            if (i > 0) try testing.expect(ranges[i - 1][1] < range[0]);
            try testing.expect(within(ranges, range[0]) and within(ranges, range[1]));
        }
    }
}

test "decoding takes the maximal subpart of bytes that are not UTF-8" {
    const cases = [_]struct { []const u8, u21, u3, Scalar.Status }{
        .{ "a", 'a', 1, .valid },
        .{ "\xc3\xa9", 0xe9, 2, .valid },
        .{ "\xe6\x97\xa5", 0x65e5, 3, .valid },
        .{ "\xf0\x9f\x98\x80", 0x1f600, 4, .valid },
        .{ "\xe6\x97a", 0xfffd, 2, .invalid }, // a sequence broken by ASCII
        .{ "\xe6\x97", 0xfffd, 2, .truncated }, // cut off by the end
        .{ "\xf0\x9f\x98", 0xfffd, 3, .truncated },
        .{ "\x80", 0xfffd, 1, .invalid }, // a stray continuation byte
        .{ "\xc0\xaf", 0xfffd, 1, .invalid }, // an overlong form
        .{ "\xe0\x80\xaf", 0xfffd, 1, .invalid },
        .{ "\xed\xa0\x80", 0xfffd, 1, .invalid }, // a surrogate
        .{ "\xf4\x90\x80\x80", 0xfffd, 1, .invalid }, // past U+10FFFF
        .{ "\xff", 0xfffd, 1, .invalid },
    };
    for (cases) |case| {
        const scalar = decode(case[0]);
        try testing.expectEqual(case[1], scalar.value);
        try testing.expectEqual(case[2], scalar.len);
        try testing.expectEqual(case[3], scalar.status);
    }
}

/// `s`'s clusters, each as its bytes and width.
fn expectClusters(s: []const u8, expected: []const struct { []const u8, u2, Cluster.Kind }) !void {
    var it = clusters(s);
    for (expected) |want| {
        const cluster = it.next() orelse return error.TestExpectedCluster;
        try testing.expectEqualStrings(want[0], cluster.bytes);
        try testing.expectEqual(want[1], cluster.width);
        try testing.expectEqual(want[2], cluster.kind);
    }
    try testing.expectEqual(@as(?Cluster, null), it.next());
}

test "a cluster is a code point and the zero-width code points after it" {
    try expectClusters("ab", &.{ .{ "a", 1, .text }, .{ "b", 1, .text } });
    try expectClusters("e\u{301}x", &.{ .{ "e\u{301}", 1, .text }, .{ "x", 1, .text } });
    try expectClusters("日本", &.{ .{ "日", 2, .text }, .{ "本", 2, .text } });
    try expectClusters("\u{1100}\u{1161}", &.{.{ "\u{1100}\u{1161}", 2, .text }});
    try expectClusters("1\u{fe0f}\u{20e3}", &.{.{ "1\u{fe0f}\u{20e3}", 1, .text }});
    // A ZWJ family is three clusters, as a terminal that counts code points draws it.
    try expectClusters("👨\u{200d}👩\u{200d}👧", &.{
        .{ "👨\u{200d}", 2, .text },
        .{ "👩\u{200d}", 2, .text },
        .{ "👧", 2, .text },
    });
}

test "control codes and bytes that are not UTF-8 are clusters of their own" {
    try expectClusters("a\nb", &.{ .{ "a", 1, .text }, .{ "\n", 0, .control }, .{ "b", 1, .text } });
    try expectClusters("\r\n\r", &.{ .{ "\r\n", 0, .control }, .{ "\r", 0, .control } });
    try expectClusters("\x1b[0m", &.{ .{ "\x1b", 0, .control }, .{ "[", 1, .text }, .{ "0", 1, .text }, .{ "m", 1, .text } });
    // A mark after a control code or a stray byte has nothing to join.
    try expectClusters("\n\u{301}", &.{ .{ "\n", 0, .control }, .{ "\u{301}", 0, .text } });
    try expectClusters("\xff\u{301}", &.{ .{ "\xff", 1, .invalid }, .{ "\u{301}", 0, .text } });
    try expectClusters("\u{301}\u{302}a", &.{ .{ "\u{301}\u{302}", 0, .text }, .{ "a", 1, .text } });
    try expectClusters("a\xe6\x97", &.{ .{ "a", 1, .text }, .{ "\xe6\x97", 1, .invalid } });
    try expectClusters("\u{85}", &.{.{ "\u{85}", 0, .control }});
}

test "width and fit measure in columns" {
    try testing.expectEqual(@as(usize, 0), width(""));
    try testing.expectEqual(@as(usize, 3), width("abc"));
    try testing.expectEqual(@as(usize, 4), width("日本"));
    try testing.expectEqual(@as(usize, 1), width("e\u{301}"));
    try testing.expectEqual(@as(usize, 6), width("👨\u{200d}👩\u{200d}👧"));
    try testing.expectEqual(@as(usize, 2), width("a\tb"));
    try testing.expectEqual(@as(usize, 2), width("\xff\xfe"));

    try testing.expectEqual(@as(usize, 2), fit("abc", 2));
    try testing.expectEqual(@as(usize, 3), fit("abc", 9));
    try testing.expectEqual(@as(usize, 0), fit("abc", 0));
    try testing.expectEqual(@as(usize, 3), fit("日本", 3)); // half of 本 does not fit
    try testing.expectEqual(@as(usize, 0), fit("日本", 1));
    try testing.expectEqual(@as(usize, 3), fit("e\u{301}x", 1)); // the mark rides with its letter
    try testing.expectEqual(@as(usize, 2), fit("\u{301}abc", 0)); // so does a mark with no width
    try testing.expectEqual(@as(usize, 3), fit("ab\n", 2));
}

test "boundaries fall between clusters, from any byte" {
    // a | é (e + combining acute) | 日 | 👨‍ | 👩‍ | 👧
    const s = "ae\u{301}日👨\u{200d}👩\u{200d}👧";
    const starts = [_]usize{ 0, 1, 4, 7, 14, 21, 25 };
    for (starts[0 .. starts.len - 1], starts[1..]) |start, end| {
        for (start..end) |offset| {
            try testing.expectEqual(end, nextBoundary(s, offset));
            try testing.expectEqual(start, previousBoundary(s, offset + 1));
        }
        try testing.expectEqual(start, previousBoundary(s, end));
    }
    try testing.expectEqual(s.len, nextBoundary(s, s.len));
    try testing.expectEqual(s.len, nextBoundary(s, s.len + 5));
    try testing.expectEqual(s.len, previousBoundary(s, s.len + 5));
    try testing.expectEqual(@as(usize, 0), previousBoundary(s, 0));

    // CR LF is one cluster; a stray byte and a run of marks are one each.
    const t = "a\r\nb\xff\u{301}\u{302}";
    try testing.expectEqual(@as(usize, 3), nextBoundary(t, 1));
    try testing.expectEqual(@as(usize, 3), nextBoundary(t, 2));
    try testing.expectEqual(@as(usize, 1), previousBoundary(t, 3));
    try testing.expectEqual(@as(usize, 5), nextBoundary(t, 4));
    try testing.expectEqual(@as(usize, 9), nextBoundary(t, 5));
    try testing.expectEqual(@as(usize, 5), previousBoundary(t, 9));
    try testing.expectEqual(@as(usize, 5), previousBoundary(t, 7));
}

test "walking boundaries visits every cluster, forward and back" {
    const s = "Zoë\u{308} 中文 ﬁ\xc3 😀\u{fe0f}\u{1f3fd}\r\n\x01👩\u{200d}🔬";
    var starts: [32]usize = undefined;
    var count: usize = 0;
    var it = clusters(s);
    while (true) {
        starts[count] = it.index;
        count += 1;
        if (it.next() == null) break;
    }
    var offset: usize = 0;
    for (starts[1..count]) |start| {
        offset = nextBoundary(s, offset);
        try testing.expectEqual(start, offset);
    }
    var i = count - 1;
    while (i > 0) : (i -= 1) {
        offset = previousBoundary(s, offset);
        try testing.expectEqual(starts[i - 1], offset);
    }
}
