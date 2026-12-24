const std = @import("std");
const answers = @import("answers");

pub const print_result = answers.print_result;
pub const peek_result = answers.peek_result;

/// Which execution pipeline a case is exercised through. Most cases run under
/// both `doxa run` and `doxa compile`; a case opts out of one only when it
/// tests something pipeline-specific, and that opt-out is stated here rather
/// than being an accident of whichever suite happened to be edited.
///
/// `memcheck` is `doxa run --instrument=memcheck`: reclaimed arenas are
/// poisoned and every read is checked against them, so a latent
/// use-after-reclaim fails instead of passing on reused memory. It is opt-in,
/// for the memory suite (`test/misc/memory/`).
///
/// `memtrace` is `doxa run --instrument=memtrace`: the case is judged as on
/// `run`, then the bytes its run asked for must stay under `max_bytes_asked`.
/// Bytes asked for are deterministic, so the limit is a test of how memory
/// grows, not a timing. It is opt-in, for the cases that carry a limit.
pub const Pipeline = enum { run, compile, memcheck, memtrace };

/// How a case's result is judged.
pub const Mode = enum {
    /// The program exits 0 and its stdout is `expected_print`, line for line.
    print,
    /// The program exits 0 and its stderr peek rows are `expected_peek`.
    /// Besides peeks, stderr may carry only compile warnings.
    peek,
    /// The program compiles, runs, and exits with `expect_code`, writing
    /// `expect_stderr` (when given) to stderr. A compile error never satisfies
    /// it, whatever its exit status or text.
    terminate,
    /// The compiler rejects the program with exactly `expect_errors` compile
    /// errors, one of which carries `expect_error` as its code and
    /// `expect_stderr` in its text.
    reject,
};

pub const Warning = struct {
    code: []const u8,
    text: []const u8,
};

pub const Case = struct {
    name: []const u8,
    /// Source file, relative to the repository root.
    path: []const u8,
    mode: Mode = .print,
    input: ?[]const u8 = null,
    expected_print: ?[]const print_result = null,
    expected_peek: ?[]const peek_result = null,
    extra_args: []const []const u8 = &.{},
    /// Compiler flags for both pipelines (e.g. `--opt-mode=fast`). They are
    /// part of the program: cases that share a source share its flags.
    build_args: []const []const u8 = &.{},
    pipelines: []const Pipeline = &.{ .run, .compile },
    /// `.terminate`: the program's exit status.
    expect_code: ?u8 = null,
    /// `.terminate`: text the program writes to stderr. `.reject`: text of the
    /// expected compile error.
    expect_stderr: ?[]const u8 = null,
    /// `.terminate`: text the program wrote to stdout before it stopped, when
    /// what it flushed before the fault is part of the case.
    expect_stdout: ?[]const u8 = null,
    /// `.reject`: the expected compile error's code, e.g. `E1003`.
    expect_error: ?[]const u8 = null,
    /// `.reject`: how many compile errors the program earns. One unless the
    /// case says otherwise, so a cascade from the first error fails the case.
    expect_errors: u8 = 1,
    /// A compile warning the program must earn, judged in every mode that
    /// compiles: its code (`W2012`) and a piece of its text.
    expect_warning: ?Warning = null,
    /// `memtrace`: the most bytes the run may ask for, summed over every
    /// allocating site (`doxa report`'s "Allocations by site"). Set it between
    /// the linear and the quadratic outcome with a wide margin each way, never
    /// at the measured value, so an allocator change does not move it.
    max_bytes_asked: ?u64 = null,
    /// Maximum simultaneously live bytes at any one allocation site.
    max_site_peak: ?u64 = null,

    pub fn runsOn(self: Case, pipeline: Pipeline) bool {
        for (self.pipelines) |candidate| {
            if (candidate == pipeline) return true;
        }
        return false;
    }

    /// Why this case's fields contradict its mode, or null when they agree.
    /// Checked for every case at compile time, so a judge never meets a case it
    /// cannot judge.
    fn contradiction(self: Case) ?[]const u8 {
        const prints = self.expected_print != null;
        const peeks = self.expected_peek != null;
        const runs = self.input != null or self.extra_args.len != 0;
        if ((self.max_bytes_asked != null) != self.runsOn(.memtrace))
            return "a memory limit and the memtrace pipeline go together";
        if (self.max_site_peak != null and !self.runsOn(.memtrace))
            return "a live byte limit requires memtrace";
        if (self.max_bytes_asked != null and self.mode == .reject)
            return "a reject case never runs, so it has no memory limit";
        if (self.expect_stdout != null and self.mode != .terminate)
            return "expected stdout on a stop belongs to a terminate case";
        return switch (self.mode) {
            .print => if (!prints or peeks) "a print case needs expected_print and nothing else" else null,
            .peek => if (!peeks or prints) "a peek case needs expected_peek and nothing else" else null,
            .terminate => if (prints or peeks or self.expect_error != null)
                "a terminate case has no expected output or compile error"
            else if ((self.expect_code orelse 0) == 0)
                "a terminate case needs a non-zero expect_code"
            else
                null,
            .reject => if (prints or peeks or runs or self.expect_code != null or self.expect_warning != null)
                "a reject case never runs, so it has no output, input, exit code, or warning"
            else if (self.expect_error == null or self.expect_stderr == null)
                "a reject case needs expect_error and expect_stderr"
            else
                null,
        };
    }
};

/// Source basename without its extension. A local implementation (rather than
/// `std.fs.path.stem`) because the comptime uniqueness guard below evaluates it
/// at compile time and the std path parser blows the branch quota.
fn sourceStem(path: []const u8) []const u8 {
    var start: usize = path.len;
    while (start > 0 and path[start - 1] != '/' and path[start - 1] != '\\') start -= 1;
    const base = path[start..];
    if (std.mem.lastIndexOfScalar(u8, base, '.')) |dot| return base[0..dot];
    return base;
}

/// A source can be compiled with multiple flag sets in the same suite.
pub fn outputPathFor(allocator: std.mem.Allocator, source_path: []const u8, program: usize) ![]u8 {
    return std.fmt.allocPrint(allocator, "test/out/{s}-{d}", .{ sourceStem(source_path), program });
}

/// The memory suite (`test/misc/memory/`) runs plain and under memcheck.
// TODO: pin the out-of-memory fault. Nothing caps an arena, so a program can
// exhaust memory only by exhausting the machine's, which is not deterministic.
const memory_pipelines: []const Pipeline = &.{ .run, .compile, .memcheck };

const shared_cases = [_]Case{
    .{
        .name = "a block comment runs from ## to ##",
        .path = "./test/misc/block_comments.doxa",
        .expected_print = &.{ .{ .value = "## 3 ##" }, .{ .value = "4" } },
    },
    .{
        .name = "a fixed array of length zero needs no element default",
        .path = "./test/misc/zero_length_no_default.doxa",
        .expected_print = &.{.{ .value = "0 0 0 0 2" }},
    },
    .{
        .name = "a const struct is read and copied, and its copies change",
        .path = "./test/misc/const_struct_copies.doxa",
        .expected_print = &.{ .{ .value = "1 7 41 1" }, .{ .value = "1 7" } },
    },
    .{
        .name = "a parenthesized int literal is a float where one is expected",
        .path = "./test/misc/grouped_float_literal.doxa",
        .expected_print = &.{.{ .value = "1.0 7.0 -3.0 -4.0 [1.0, 2.0]" }},
    },
    .{
        .name = "a union's one array member types an array literal",
        .path = "./test/misc/union_array_literal.doxa",
        .expected_print = &.{
            .{ .value = "[1.0, 2.0] [1.0, 2.0] [1.0, 2.0]" },
            .{ .value = "[] Hi" },
            .{ .value = "[1.0]" },
            .{ .value = "[2.0, 3.0]" },
            .{ .value = "[[1.0], [2.0, 3.0]] [4.0, 5.0] [6.0]" },
            .{ .value = "[1, 2] int[]" },
        },
        .pipelines = memory_pipelines,
    },
    .{
        .name = "arrays grown through pages of their own keep every element",
        .path = "./test/misc/memory/large_array_flag.doxa",
        .build_args = &.{"--large-array-kib=4"},
        .expected_print = &.{.{ .value = "ab ab 20000 42 199990042" }},
        .pipelines = memory_pipelines,
    },
    .{
        .name = "arrays of every storage kind outlive the scope that built them",
        .path = "./test/misc/memory/array_storage_lifetimes.doxa",
        .expected_print = &.{
            .{ .value = "[\"z\", \"a1b\"] [\"a1\", \"a1b\"] [\"z\", \"a1b\", \"q\"]" },
            .{ .value = "[7, 2, 1] [7, 4] [7, 6] [1, 2] [3, 4]" },
            .{ .value = "[[0, 1], [1, 2], [2, 3]] [2, 3]" },
            .{ .value = "[0, 0] [1, 1] [2, 2] [50, 1] [50, 1, 3]" },
            .{ .value = "[[100, 2], [3, 60]] [[1, 2, 9], [50, 4]] [[1, 2], [3, 4]] [[3, 4], [0, 0]]" },
            .{ .value = "[[1, 2], [3, 4]] [[77, 2], [3, 4, 8]]" },
            .{ .value = "[100, 2] [4, 5]" },
        },
        .pipelines = memory_pipelines,
    },
    .{
        .name = "a variable passed by value beside its loan is copied",
        .path = "./test/misc/alias_with_value_copy.doxa",
        .expected_print = &.{
            .{ .value = "[1] [7, 5]" },
            .{ .value = "[7, 5] [7, 5, 6]" },
            .{ .value = "[7, 5, 6]" },
        },
        .pipelines = memory_pipelines,
    },
    .{
        .name = "an arm the subject never holds is skipped with a warning",
        .path = "./test/misc/match_dead_type_arms.doxa",
        .expected_print = &.{
            .{ .value = "int" },
            .{ .value = "color" },
            .{ .value = "red" },
            .{ .value = "one" },
            .{ .value = "string" },
        },
        .expect_warning = .{ .code = "W2010", .text = "this arm is never selected: int | string never holds float" },
    },
    .{
        .name = "a fallible Zig result carries any scalar or another enum",
        .path = "./test/misc/inline_zig_fallible_scalars.doxa",
        .expected_print = &.{
            .{ .value = "half 2.5" },
            .{ .value = "half failed .Second" },
            .{ .value = "low 0xC8" },
            .{ .value = "low failed .First" },
            .{ .value = "even true" },
            .{ .value = "even false" },
            .{ .value = "even failed .Second" },
            .{ .value = "color .Blue" },
            .{ .value = "color .Red" },
            .{ .value = "color failed .Second" },
            .{ .value = "it's a \"multi-line {" },
        },
        .pipelines = &.{ .run, .compile, .memcheck },
    },
    .{
        .name = "array, async, await and pub are ordinary names",
        .path = "./test/misc/former_keywords.doxa",
        .expected_print = &.{
            .{ .value = "2 6 [1, 2, 3] 6 true" },
        },
        .pipelines = &.{ .run, .compile, .memcheck },
    },
    .{
        .name = "an array field written with a length keeps it",
        .path = "./test/misc/fixed_fields.doxa",
        .expected_print = &.{
            .{ .value = "{ ns: [5, 2, 7], pts: [{ x: 1, y: 2 }, { x: 0, y: 0 }], tags: [{ name: \"a\", xs: [1] }, { name: \"\", xs: [3] }], grid: [[0, 0], [9, 0]], open: [1] }" },
            .{ .value = "[0, 2, 7] [5, 2, 7]" },
            .{ .value = "[5, 2, 7, 8] [5, 2, 7]" },
            .{ .value = "[4, 5, 6] [[0, 0], [9, 0]] [{ x: 1, y: 2 }, { x: 0, y: 0 }]" },
            .{ .value = "[[3, 0], [3, 0]]" },
            .{ .value = "{ name: \"b\", xs: [2] } { name: \"\", xs: [] } { name: \"\", xs: [6] }" },
        },
        .pipelines = &.{ .run, .compile, .memcheck },
    },
    .{
        .name = "a dynamic array stored into a field written with a length must have it",
        .path = "./test/misc/field_length_fault.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "expected 3, got 2",
    },
    .{
        .name = "a struct's array field written with a length starts with that many elements (B8)",
        .path = "./test/misc/struct_default_arrays.doxa",
        .expected_print = &.{
            .{ .value = "{ ns: [0, 0, 0], pts: [{ x: 0, y: 0 }, { x: 0, y: 0 }], tags: [{ name: \"\", xs: [0, 0] }, { name: \"\", xs: [0, 0] }], grid: [[0, 0, 0], [0, 0, 0]], cells: [[{ x: 0, y: 0 }, { x: 0, y: 0 }], [{ x: 0, y: 0 }, { x: 0, y: 0 }]], rows: [[], []], open: [], named: [0, 0], sum: [0, 0], none: [] }" },
            .{ .value = "[1, 0, 0] [1, 0, 0]" },
            .{ .value = "[{ name: \"\", xs: [0, 0] }, { name: \"\", xs: [0, 5] }]" },
            .{ .value = "[[\"r\"], []]" },
            .{ .value = "[[{ x: 0, y: 0 }, { x: 0, y: 0 }], [{ x: 0, y: 8 }, { x: 0, y: 0 }]] [[{ x: 0, y: 0 }, { x: 0, y: 0 }], [{ x: 0, y: 0 }, { x: 0, y: 0 }]]" },
            .{ .value = "[[0, 0, 6], [0, 0, 0]] [[0, 0, 0], [0, 0, 0]]" },
        },
        .pipelines = &.{ .run, .compile, .memcheck },
    },
    .{
        .name = "a struct without an initializer holds its fields' defaults (B1, B8)",
        .path = "./test/misc/struct_defaults.doxa",
        .expected_print = &.{
            .{ .value = "{ n: 0, f: 0.0, t: false, s: \"\", inner: { name: \"\", xs: [] }, u: 0, o: nothing }" },
            .{ .value = "{ x: 0, y: 0 }" },
            .{ .value = "1 1 1" },
            .{ .value = "{ n: 0, f: 0.0, t: false, s: \"\", inner: { name: \"ab\", xs: [7] }, u: 5, o: nothing }" },
            .{ .value = "{ n: 0, f: 0.0, t: false, s: \"\", inner: { name: \"\", xs: [] }, u: 0, o: nothing }" },
            .{ .value = "0 1 0" },
            .{ .value = "1 0" },
            .{ .value = "{ v: 0, next: nothing, kids: [{ v: 2, next: nothing, kids: [] }] }" },
            .{ .value = "0 4" },
        },
        .pipelines = &.{ .run, .compile, .memcheck },
    },
    .{
        .name = "big file",
        .path = "./test/misc/bigfile.doxa",
        .mode = .peek,
        .expected_peek = answers.expected_bigfile_results[0..],
    },
    .{
        .name = "brainfuck",
        .path = "./test/examples/brainfuck.doxa",
        .expected_print = answers.expected_brainfuck_results[0..],
    },
    .{
        .name = "complex print",
        .path = "./test/misc/complex_print.doxa",
        .expected_print = answers.expected_complex_print_results[0..],
    },
    .{
        .name = "an index store past the end faults; only @push grows an array",
        .path = "./test/misc/array_storage_migration.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "Index out of bounds at array_storage_migration.doxa:4:1: index 2, length 2",
    },
    .{
        .name = "array conversions between const, fixed and dynamic storage copy",
        .path = "./test/misc/array_storage_conversions.doxa",
        .expected_print = answers.expected_array_storage_conversions_results[0..],
    },
    .{
        .name = "alias arrays",
        .path = "./test/misc/alias_arrays.doxa",
        .expected_print = answers.expected_alias_arrays_results[0..],
    },
    .{
        .name = "a fixed array lent to a dynamic ^ parameter is written back (B082)",
        .path = "./test/misc/alias_fixed_loans.doxa",
        .expected_print = answers.expected_alias_fixed_loans_results[0..],
        .pipelines = memory_pipelines,
    },
    .{
        .name = "a lent fixed array whose length the callee changed faults (B082)",
        .path = "./test/misc/alias_fixed_loan_resized.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "Lent fixed array changed length at alias_fixed_loan_resized.doxa:5:1: expected 3, got 4",
    },
    .{
        .name = "a const bound to a function is another name for it (B081)",
        .path = "./test/misc/function_names.doxa",
        .expected_print = answers.expected_function_names_results[0..],
    },
    .{
        .name = "alias string mutation",
        .path = "./test/misc/alias_string_mutation.doxa",
        .expected_print = answers.expected_alias_string_mutation_results[0..],
    },
    .{
        .name = "string pop takes one byte",
        .path = "./test/misc/string_pop_bytes.doxa",
        .expected_print = answers.expected_string_pop_bytes_results[0..],
    },
    .{
        .name = "alias re-pass to boxed union parameter",
        .path = "./test/misc/alias_repush_union.doxa",
        .expected_print = answers.expected_alias_repush_union_results[0..],
    },
    .{
        .name = "stdlib methods",
        .path = "./test/misc/stdlib_methods.doxa",
        .expected_print = answers.expected_stdlib_methods_results[0..],
    },
    .{
        .name = "nesting at the limit compiles and runs",
        .path = "./test/misc/nesting_at_limit.doxa",
        .expected_print = answers.expected_nesting_at_limit_results[0..],
    },
    .{
        .name = "std.math limits",
        .path = "./test/misc/std_math.doxa",
        .expected_print = answers.expected_std_math_results[0..],
    },
    .{
        .name = "+%, -% and *% wrap int and byte arithmetic",
        .path = "./test/misc/wrap_operators.doxa",
        .expected_print = answers.expected_wrap_operators_results[0..],
    },
    .{
        .name = "a byte power that fits is exact",
        .path = "./test/misc/byte_pow.doxa",
        .expected_print = answers.expected_byte_pow_results[0..],
    },
    .{
        .name = "an int power is exact at run time and as a constant",
        .path = "./test/misc/int_pow.doxa",
        .expected_print = answers.expected_int_pow_results[0..],
    },
    .{
        .name = "slice heap string",
        .path = "./test/misc/slice_heap_string.doxa",
        .expected_print = answers.expected_slice_heap_string_results[0..],
    },
    .{
        .name = "var seeded from a const reference",
        .path = "./test/misc/var_from_const_ref.doxa",
        .expected_print = answers.expected_var_from_const_ref_results[0..],
    },
    .{
        .name = "union narrow",
        .path = "./test/misc/union_narrow.doxa",
        .expected_print = answers.expected_union_narrow_results[0..],
    },
    .{
        .name = "uninitialized union holds its first member's default",
        .path = "./test/misc/union_default.doxa",
        .expected_print = answers.expected_union_default_results[0..],
    },
    .{
        .name = "union stringify before narrowing",
        .path = "./test/misc/union_stringify.doxa",
        .expected_print = answers.expected_union_stringify_results[0..],
    },
    .{
        .name = "groups end to end",
        .path = "./test/misc/group_test.doxa",
        .expected_print = answers.expected_group_test_results[0..],
    },
    .{
        .name = "union narrowing reads as the member",
        .path = "./test/misc/union_narrow_read.doxa",
        .expected_print = answers.expected_union_narrow_read_results[0..],
    },
    .{
        .name = "match on a struct subject",
        .path = "./test/misc/match_struct.doxa",
        .expected_print = answers.expected_match_struct_results[0..],
    },
    .{
        .name = "match on an enum subject of every expression form",
        .path = "./test/misc/match_enum_subject_forms.doxa",
        .expected_print = answers.expected_match_enum_subject_forms_results[0..],
    },
    .{
        .name = "match with a nothing arm over a union",
        .path = "./test/misc/match_union_nothing_arm.doxa",
        .expected_print = answers.expected_match_union_nothing_arm_results[0..],
    },
    .{
        .name = "as fallback block that diverges",
        .path = "./test/misc/as_fallback_diverges.doxa",
        .expected_print = answers.expected_as_fallback_diverges_results[0..],
    },
    .{
        .name = "group value equals a member value",
        .path = "./test/misc/group_equals_member.doxa",
        .expected_print = answers.expected_group_equals_member_results[0..],
    },
    .{
        .name = "a group is the union of its members: shared bare names, subgroup widening",
        .path = "./test/misc/group_shared_member_names.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "file: denied" },
            .{ .value = "true" },
            .{ .value = "narrowed .NotDir" },
            .{ .value = "dir parse" },
            .{ .value = "dir" },
        },
    },
    .{
        .name = "a bare name two group members share names neither through the group",
        .path = "./test/misc/group_shared_name_qualifier_error.doxa",
        .mode = .reject,
        .expect_error = "E1039",
        .expect_stderr = "Group 'ZigErr' has 2 members named 'OpenError'; name the member by its own path",
    },
    .{
        .name = "a non-exhaustive group match names a shared-name member by its module",
        .path = "./test/misc/group_shared_name_not_exhaustive.doxa",
        .mode = .reject,
        .expect_error = "E1033",
        .expect_stderr = "'OpenError' from '",
    },
    .{
        .name = "a group-qualified variant is its member's value (B063)",
        .path = "./test/misc/group_qualified_member_equals.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "true true false" },
            .{ .value = "true true" },
            .{ .value = "true" },
        },
    },
    .{
        .name = "match on a union subject",
        .path = "./test/misc/match_union_struct.doxa",
        .expected_print = answers.expected_match_union_struct_results[0..],
    },
    .{
        .name = "match arm ruled out statically",
        .path = "./test/misc/match_dead_arm.doxa",
        .expected_print = answers.expected_match_dead_arm_results[0..],
    },
    .{
        .name = "match arm narrows a union subject",
        .path = "./test/misc/match_union_narrow.doxa",
        .expected_print = answers.expected_match_union_narrow_results[0..],
    },
    .{
        .name = "group re-assigned inside a narrowed branch",
        .path = "./test/misc/group_narrow_store.doxa",
        .expected_print = answers.expected_group_narrow_store_results[0..],
    },
    .{
        .name = "group copied across return and globals",
        .path = "./test/misc/group_global_copy.doxa",
        .expected_print = answers.expected_group_global_copy_results[0..],
    },
    .{
        .name = "match on a union global subject",
        .path = "./test/misc/match_union_global.doxa",
        .expected_print = answers.expected_match_union_global_results[0..],
    },
    .{
        .name = "multi-pattern arm binds without narrowing",
        .path = "./test/misc/match_union_multi.doxa",
        .expected_print = answers.expected_match_union_multi_results[0..],
    },
    .{
        .name = "loop variable and diverging cast fallback",
        .path = "./test/misc/loop_cast_fallback.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "found" },
            .{ .value = "missing" },
            .{ .value = "hey" },
        },
    },
    .{
        .name = "bare control statement as a branch body",
        .path = "./test/misc/branch_control_body.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "sum       = 10" },
            .{ .value = "first     = 5" },
            .{ .value = "firstMiss = -1" },
            .{ .value = "blanks    = 1" },
            .{ .value = "nonBlank  = 2" },
            .{ .value = "firstStr  = a" },
            .{ .value = "firstNone = none" },
            .{ .value = "tagZ      = 0" },
            .{ .value = "tagA      = 11" },
            .{ .value = "scanA     = 11" },
            .{ .value = "scanZ     = 0" },
        },
    },
    .{
        .name = "diverging branch keeps the opposite branch",
        .path = "./test/misc/loop_branch_jump.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "thenContinue      = 2" },
            .{ .value = "thenContinueBare  = 2" },
            .{ .value = "thenBreak         = 1" },
            .{ .value = "thenContinueWork  = 102" },
            .{ .value = "thenContinueNoElse= 2" },
            .{ .value = "elseContinue      = 2" },
            .{ .value = "thenContElseBreak = 0" },
            .{ .value = "nestedInner       = 24" },
            .{ .value = "asThenContinue    = 1" },
        },
    },
    .{
        .name = "nested struct return",
        .path = "./test/misc/nested_struct_return.doxa",
        .expected_print = answers.expected_nested_struct_return_results[0..],
    },
    .{
        .name = "reordered struct literal layout",
        .path = "./test/misc/struct_literal_reordered.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "hi Alice" },
            .{ .value = "Alice 30" },
            .{ .value = "Alice 30" },
            .{ .value = "Bob 25" },
        },
    },
    .{
        .name = "struct method call receivers",
        .path = "./test/misc/method_call_receiver.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "hi Alice" },
            .{ .value = "hi Alice" },
            .{ .value = "hi Bob!" },
            .{ .value = "hi Eve" },
            .{ .value = "hi Frank!" },
            .{ .value = "hi A" },
            .{ .value = "hi B!" },
        },
    },
    .{
        .name = "method call on a copied struct local",
        .path = "./test/misc/dropped_method_on_copied_struct.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "original 7" },
            .{ .value = "copied 7" },
            .{ .value = "after bump 12" },
            .{ .value = "field 7" },
        },
    },
    .{
        .name = "a struct assigned from another is a copy",
        .path = "./test/misc/same_scope_struct_alias.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "before 1 1" },
            .{ .value = "after 1 42" },
        },
    },
    .{
        .name = "each copies its element where the loop could tell",
        .path = "./test/misc/each_shared_elements.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "element 1 1" },
            .{ .value = "collection 1" },
            .{ .value = "receiver 1" },
            .{ .value = "outer collection 11" },
            .{ .value = "kept 7 44" },
            .{ .value = "callee 1" },
            .{ .value = "global behind a parameter 101" },
            .{ .value = "parameter behind a global 201" },
            .{ .value = "sum 1" },
            .{ .value = "global behind this 1" },
            .{ .value = "through a borrowed element 101" },
            .{ .value = "fixed 1" },
            .{ .value = "fixed 71" },
            .{ .value = "view 1" },
            .{ .value = "view through a call 5" },
        },
    },
    .{
        .name = "printing reaches structs at any depth",
        .path = "./test/misc/print_nested_structs.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "{ row: { cells: [{ v: 1 }, { v: 2 }] } }" },
            .{ .value = "[{ row: { cells: [{ v: 1 }, { v: 2 }] } }]" },
            .{ .value = "{ u: { cells: [{ v: 1 }, { v: 2 }] } }" },
            .{ .value = "{ trees: [{ leaf: { n: 1 }, kids: [{ leaf: { n: 2 }, kids: [] }] }] }" },
        },
    },
    .{
        .name = "tetra parameter from a comparison",
        .path = "./test/misc/tetra_param_comparison.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "int eq true" },
            .{ .value = "int lt false" },
            .{ .value = "mod eq false" },
            .{ .value = "not false" },
            .{ .value = "and true" },
            .{ .value = "byte true" },
            .{ .value = "float true" },
            .{ .value = "string true" },
            .{ .value = "place 14 false" },
            .{ .value = "stored true" },
            .{ .value = "stored not false" },
        },
    },
    .{
        .name = "runtime const if",
        .path = "./test/misc/runtime_const_if.doxa",
        .extra_args = &[_][]const u8{"hello"},
        .expected_print = answers.expected_runtime_const_if_results[0..],
    },
    .{
        .name = "global array push",
        .path = "./test/misc/global_array_push.doxa",
        .expected_print = answers.expected_global_array_push_results[0..],
    },
    .{
        .name = "expression branch merge",
        .path = "./test/misc/expression_branch_merge.doxa",
        .expected_print = answers.expected_expression_branch_merge_results[0..],
    },
    .{
        .name = "copy free return",
        .path = "./test/misc/copy_free_return.doxa",
        .expected_print = answers.expected_copy_free_return_results[0..],
    },
    .{
        .name = "fixed arrays passed to find and pack",
        .path = "./test/misc/fixed_array_intrinsics.doxa",
        .expected_print = answers.expected_fixed_array_intrinsics_results[0..],
        .pipelines = memory_pipelines,
    },
    .{
        .name = "string mutations update the original destination once",
        .path = "./test/misc/string_write_back.doxa",
        .expected_print = answers.expected_string_write_back_results[0..],
        .pipelines = memory_pipelines,
    },
    .{
        .name = "a borrowed string element lent to a string parameter",
        .path = "./test/misc/each_borrow_string.doxa",
        .expected_print = answers.expected_each_borrow_string_results[0..],
        .pipelines = memory_pipelines,
    },
    .{
        .name = "dynamic arrays copied into fixed storage",
        .path = "./test/misc/dynamic_to_fixed.doxa",
        .expected_print = answers.expected_dynamic_to_fixed_results[0..],
        .pipelines = memory_pipelines,
        .build_args = &.{"--emit-memory"},
    },
    .{
        .name = "fixed struct array",
        .path = "./test/misc/fixed_struct_array.doxa",
        .expected_print = answers.expected_fixed_struct_array_results[0..],
    },
    .{
        .name = "fixed struct field array",
        .path = "./test/misc/fixed_struct_field_array.doxa",
        .expected_print = answers.expected_fixed_struct_field_array_results[0..],
    },
    .{
        .name = "a fixed array's heap elements are copied with it and placed where it lives",
        .path = "./test/misc/fixed_array_heap_elements.doxa",
        .expected_print = answers.expected_fixed_array_heap_elements_results[0..],
    },
    .{
        .name = "each over ^path changes the elements; a plain each copies",
        .path = "./test/misc/each_borrow.doxa",
        .expected_print = answers.expected_each_borrow_results[0..],
    },
    .{
        .name = "each over ^path lends its element on; the callee's stores outlive the body (B057)",
        .path = "./test/misc/each_borrow_lend_on.doxa",
        .expected_print = answers.expected_each_borrow_lend_on_results[0..],
    },
    .{
        .name = "a method that only reads, or holds nothing borrowed, is called while an each borrows",
        .path = "./test/misc/each_borrow_method.doxa",
        .expected_print = answers.expected_each_borrow_method_results[0..],
    },
    .{
        .name = "methods and struct functions take ^ parameters",
        .path = "./test/misc/method_alias_params.doxa",
        .expected_print = answers.expected_method_alias_params_results[0..],
        .pipelines = memory_pipelines,
    },
    .{
        .name = "a callee emptying a borrowed global meets a bounds check",
        .path = "./test/misc/each_borrow_resized_global.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "Index out of bounds at each_borrow_resized_global.doxa:13:9: index 0, length 0",
    },
    .{
        .name = "fixed struct array params",
        .path = "./test/misc/fixed_struct_array_params.doxa",
        .expected_print = answers.expected_fixed_struct_array_params_results[0..],
    },
    .{
        .name = "fixed struct array copy",
        .path = "./test/misc/fixed_struct_array_copy.doxa",
        .expected_print = answers.expected_fixed_struct_array_copy_results[0..],
    },
    .{
        .name = "memory: escape then reuse",
        .path = "./test/misc/memory/escape_reuse.doxa",
        .expected_print = answers.expected_memory_escape_reuse_results[0..],
        .pipelines = memory_pipelines,
    },
    .{
        .name = "memory: globals stored from a function",
        .path = "./test/misc/memory/global_from_function.doxa",
        .expected_print = answers.expected_memory_global_from_function_results[0..],
        .pipelines = memory_pipelines,
    },
    .{
        .name = "memory: alias push into a container",
        .path = "./test/misc/memory/alias_push.doxa",
        .expected_print = answers.expected_memory_alias_push_results[0..],
        .pipelines = memory_pipelines,
    },
    .{
        .name = "memory: deep recursion across scope exits",
        .path = "./test/misc/memory/deep_recursion.doxa",
        .expected_print = answers.expected_memory_deep_recursion_results[0..],
        .pipelines = memory_pipelines,
    },
    .{
        .name = "memory: long arena churn",
        .path = "./test/misc/memory/long_churn.doxa",
        .expected_print = answers.expected_memory_long_churn_results[0..],
        .pipelines = memory_pipelines,
    },
    .{
        .name = "memory: a block reclaims its arena",
        .path = "./test/misc/memory/block_scope.doxa",
        .expected_print = answers.expected_memory_block_scope_results[0..],
        .pipelines = memory_pipelines,
    },
    .{
        .name = "memory: a fresh value joins one a binding holds",
        .path = "./test/misc/memory/join_fresh_with_held.doxa",
        .expected_print = answers.expected_memory_join_fresh_with_held_results[0..],
        .pipelines = memory_pipelines,
    },
    .{
        .name = "memory: two caller-owned values join",
        .path = "./test/misc/memory/join_caller_owned.doxa",
        .expected_print = answers.expected_memory_join_caller_owned_results[0..],
        .pipelines = memory_pipelines,
    },
    .{
        // 10,000 lines ask for about 250 KB, one allocation a line; when each
        // piece was its own string they asked for about 1.3 MB.
        .name = "memory: an interpolation per iteration asks for linear bytes",
        .path = "./test/misc/memory/string_interpolation_loop.doxa",
        .expected_print = answers.expected_memory_string_interpolation_loop_results[0..],
        .pipelines = &.{ .run, .compile, .memtrace },
        .max_bytes_asked = 10_000_000,
    },
    .{
        .name = "memory: string variables are buffers",
        .path = "./test/misc/memory/string_buffers.doxa",
        .expected_print = answers.expected_memory_string_buffers_results[0..],
        .pipelines = memory_pipelines,
    },
    .{
        // B034. 10,000 pushes ask for about 33 KB; before strings had buffers
        // they asked for about 100 MB.
        .name = "memory: pushing onto a string in a loop asks for linear bytes",
        .path = "./test/misc/memory/string_push_loop.doxa",
        .expected_print = answers.expected_memory_string_push_loop_results[0..],
        .pipelines = &.{ .run, .compile, .memcheck, .memtrace },
        .max_bytes_asked = 1_000_000,
    },
    .{
        // Each pop is a view: 10,000 pops ask for the text's own bytes. When a
        // pop copied the rest of the string, they asked for about 50 MB.
        .name = "memory: popping a string to empty asks for linear bytes",
        .path = "./test/misc/memory/string_pop_loop.doxa",
        .expected_print = answers.expected_memory_string_pop_loop_results[0..],
        .pipelines = &.{ .run, .compile, .memcheck, .memtrace },
        .max_bytes_asked = 1_000_000,
    },
    .{
        // 10,000 bytes ask for about 43 KB, the text's own; a scan that copied
        // the rest of the string each step would ask for about 50 MB.
        .name = "memory: an each scan of a string asks for linear bytes",
        .path = "./test/misc/memory/string_each_scan.doxa",
        .expected_print = answers.expected_memory_string_each_scan_results[0..],
        .pipelines = &.{ .run, .compile, .memtrace },
        .max_bytes_asked = 1_000_000,
    },
    .{
        // A one-piece `@push` copies in place inline while the buffer holds
        // its bytes and has room; growth and memcheck go through the runtime.
        .name = "memory: pushing in place keeps every older string's bytes",
        .path = "./test/misc/memory/string_append_in_place.doxa",
        .expected_print = answers.expected_memory_string_append_in_place_results[0..],
        .pipelines = &.{ .run, .compile, .memcheck, .memtrace },
        .max_bytes_asked = 1_000_000,
    },
    .{
        .name = "memory: opt=0 short searches and returned string arrays survive arena reuse",
        .path = "./test/misc/memory/string_search_and_return.doxa",
        .expected_print = answers.expected_string_search_and_return_results[0..],
        .build_args = &.{"--opt=0"},
        .pipelines = memory_pipelines,
    },
    .{
        .name = "memory: opt=0 literal searches match runtime and temporary arrays are reclaimed",
        .path = "./test/misc/memory/string_churn.doxa",
        .expected_print = &.{.{ .value = "ab12345,tail 12345,tail 79700" }},
        .build_args = &.{"--opt=0"},
        .pipelines = memory_pipelines,
    },
    .{
        .name = "memory: short searches and returned string arrays survive arena reuse",
        .path = "./test/misc/memory/string_search_and_return.doxa",
        .expected_print = answers.expected_string_search_and_return_results[0..],
        .build_args = &.{"--opt=2"},
        .pipelines = memory_pipelines,
    },
    .{
        .name = "memory: literal searches match runtime and temporary arrays are reclaimed",
        .path = "./test/misc/memory/string_churn.doxa",
        .expected_print = &.{.{ .value = "ab12345,tail 12345,tail 79700" }},
        .build_args = &.{"--opt=2"},
        .pipelines = &.{ .run, .compile, .memcheck, .memtrace },
        .max_bytes_asked = 16_000_000,
        // Retaining even one 16-byte descriptor per iteration takes 64 KiB.
        .max_site_peak = 16_384,
    },
    .{
        .name = "string slices and pops are clamped views",
        .path = "./test/misc/string_slice_views.doxa",
        .expected_print = answers.expected_string_slice_views_results[0..],
        .pipelines = memory_pipelines,
    },
    .{
        .name = "string equality with one byte compares inline",
        .path = "./test/misc/string_byte_equality.doxa",
        .expected_print = answers.expected_string_byte_equality_results[0..],
    },
    .{
        .name = "union struct field",
        .path = "./test/misc/union_struct_field.doxa",
        .expected_print = answers.expected_union_struct_field_results[0..],
    },
    .{
        .name = "union nothing match",
        .path = "./test/misc/union_nothing_match.doxa",
        .expected_print = answers.expected_union_nothing_match_results[0..],
    },
    .{
        .name = "floored arithmetic",
        .path = "./test/misc/floored_arith.doxa",
        .expected_print = answers.expected_floored_arith_results[0..],
    },
    .{
        .name = "a group member keeps its identity through a union",
        .path = "./test/misc/group_through_union.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "str io parse file " },
            .{ .value = "str io parse file " },
            .{ .value = "true true true false false false" },
            .{ .value = "true true" },
            .{ .value = "true false" },
            .{ .value = "false true true" },
            .{ .value = "io parse io parse" },
        },
    },
    .{
        .name = "a group array keeps each element's member",
        .path = "./test/misc/group_arrays.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "built:   parse file:tmp/x io " },
            .{ .value = "set:     io file:tmp/x io " },
            .{ .value = "insert:  io parse file:tmp/x io " },
            .{ .value = "remove:  file:tmp/x | io parse io " },
            .{ .value = "pop:     io | io parse " },
            .{ .value = "concat:  io parse parse file:tmp/x io " },
            .{ .value = "slice:   parse parse file:tmp/x " },
            .{ .value = "index:   io len 5" },
            .{ .value = "nested:  parse file:tmp/x io " },
            .{ .value = "local:   parse io  true false" },
            .{ .value = "field:   parse io" },
            .{ .value = "fixed:   parse io" },
        },
    },
    .{
        .name = "every field and element store receives its slot's type",
        .path = "./test/misc/store_conversions.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "3.0 3.0 3.0" },
            .{ .value = "0.0 3.0" },
            .{ .value = "true false" },
            .{ .value = "1.5 3" },
            .{ .value = "end" },
            .{ .value = "sound sound light" },
        },
    },
    .{
        .name = "a boxed enum is named through the box registry",
        .path = "./test/misc/box_enum_names.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "ParseError.Eof" },
            .{ .value = "IOError.Denied" },
            .{ .value = "[IOError.Denied, ParseError.BadToken]" },
            .{ .value = "IOError.NotFound" },
            .{ .value = "[[ParseError.Eof], [IOError.Denied]]" },
            .{ .value = "ParseError.Eof" },
        },
    },
    .{
        .name = "a union peek names the group it was written with",
        .path = "./test/misc/group_union_peek.doxa",
        .mode = .peek,
        .expected_peek = &[_]peek_result{
            .{ .type = ">string | Error", .value = "\"fine\"" },
            .{ .type = "string | >Error", .value = "{ path: \"/\", code: 13 }" },
            .{ .type = "IOError | >FileError", .value = "{ path: \"/tmp\", code: 2 }" },
        },
    },
    .{
        .name = "a name is reused only where the earlier binding is not visible",
        .path = "./test/misc/name_reuse.doxa",
        .mode = .peek,
        .expected_peek = &[_]peek_result{
            .{ .type = "int | >string", .value = "\"b\"" },
            .{ .type = "float", .value = "2.5" },
            .{ .type = "string", .value = "\"s\"" },
            .{ .type = "int", .value = "-4" },
            .{ .type = "int", .value = "1" },
            .{ .type = "string", .value = "\"two\"" },
            .{ .type = "int", .value = "-9" },
            .{ .type = "string", .value = "\"fallback\"" },
        },
    },
    .{
        .name = "strings order byte-wise lexicographically",
        .path = "./test/misc/string_order.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "true false true false" },
            .{ .value = "true false true true false" },
            .{ .value = "true false true true" },
        },
    },
    .{
        .name = "a union is one type however it is spelled or widened",
        .path = "./test/misc/union_identity.doxa",
        .mode = .peek,
        .expected_peek = &[_]peek_result{
            .{ .type = "int", .value = "7" },
            .{ .type = ">int | string", .value = "3" },
            .{ .type = "int | float | >string", .value = "\"hi\"" },
            .{ .type = "int | float | >string", .value = "\"local\"" },
            .{ .type = "int | float | >string", .value = "\"local\"" },
            .{ .type = "string", .value = "\"string\"" },
        },
    },
    .{
        .name = "a store converts its value to the type of the storage it writes",
        .path = "./test/misc/store_shapes.doxa",
        .mode = .peek,
        .expected_peek = &[_]peek_result{
            .{ .type = "int | >string", .value = "\"s\"" },
            .{ .type = "Piece | >nothing", .value = "nothing" },
            .{ .type = "int | >string", .value = "\"s\"" },
            .{ .type = "Piece | >nothing", .value = "nothing" },
            .{ .type = "int | >string", .value = "\"p\"" },
            .{ .type = ">int | string", .value = "3" },
            .{ .type = "string | >int[]", .value = "[5, 6]" },
            .{ .type = "int | >string", .value = "\"f\"" },
            .{ .type = "Piece | >nothing", .value = "nothing" },
            .{ .type = ">int | string", .value = "1" },
            .{ .type = ">int | string", .value = "2" },
            .{ .type = ">int | float", .value = "1" },
            .{ .type = ">int | string", .value = "7" },
            .{ .type = "int | >string", .value = "\"values\"" },
            .{ .type = ">int | string", .value = "7" },
            .{ .type = "byte", .value = "0xC8" },
            .{ .type = "nothing", .value = "nothing" },
        },
    },
    .{
        .name = "a read takes the analyzer's type whatever the operand's form",
        .path = "./test/misc/read_shapes.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "3 5 5 h" },
            .{ .value = "2 3 box! box 2" },
            .{ .value = "cde 3 e ab?" },
            .{ .value = "5" },
            .{ .value = "8 values! 14 6" },
            .{ .value = "then 2 9" },
            .{ .value = "else 6 narrow?" },
            .{ .value = "array 2 15 string 3 abc!" },
            .{ .value = "3 2" },
        },
    },
    .{
        .name = "a compound assignment is the operation it spells",
        .path = "./test/misc/compound_sugar.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "0x14 9 1.25 ab [11, 2, 3] 5 c! 5" },
        },
    },
    .{
        .name = "an expression statement with no effect is a warning",
        .path = "./test/misc/no_effect_statement.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "1" },
        },
        .expect_warning = .{ .code = "W2012", .text = "this expression has no effect" },
    },
    .{
        .name = "a byte order mark at the start of a source is skipped",
        .path = "./test/misc/source_bom.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "hello" },
        },
    },
    .{
        .name = "a desugared form runs each subexpression once",
        .path = "./test/misc/desugar_once.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "2 4 6 calls: 1" },
            .{ .value = "6 calls: 1" },
            .{ .value = "[11, 20, 30] calls: 1" },
            .{ .value = "6 2 calls: 1" },
        },
    },
    .{
        .name = "a string literal's escapes and placeholders are decided once",
        .path = "./test/misc/string_escapes.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "[a{b]" },
            .{ .value = "{\"n\":1}" },
            .{ .value = "{x}" },
            .{ .value = "6" },
            .{ .value = "a q\"} b" },
            .{ .value = "c x2y d" },
            .{ .value = "e \"2\" f" },
            .{ .value = "g 2 h" },
            .{ .value = "i 1 jk" },
        },
    },
    .{
        .name = "a raw line break in a string literal is one byte",
        .path = "./test/misc/string_line_break.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "3" },
        },
    },
    .{
        .name = "a raw line break in a CRLF file is still one byte",
        .path = "./test/misc/string_line_break_crlf.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "3" },
            .{ .value = "true" },
        },
    },
    .{
        .name = "an array literal is typed by the array its context expects",
        .path = "./test/misc/array_literal_context.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "[\"a\"] [1.0, 2.0, -3.0] [7, 8, 9] Hi [0.5] [4, 5] [[1.0], [2.0, 3.0], [4.0]] 3.0" },
            .{ .value = "ABC ABC" },
        },
    },
    .{
        .name = "a peeked initializer keeps its operand's type",
        .path = "./test/misc/peek_initializer.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "0.75 true spire" },
            .{ .value = "8" },
            .{ .value = "5.0 float" },
        },
    },
    .{
        .name = "float comparisons follow IEEE 754",
        .path = "./test/misc/float_compare.doxa",
        .expected_print = answers.expected_float_compare_results[0..],
    },
    .{
        .name = "float promotion in operators, value positions, and array literals",
        .path = "./test/misc/float_promotion.doxa",
        .expected_print = answers.expected_float_promotion_results[0..],
    },
    .{
        .name = "float extremes, infinities, and negative zero",
        .path = "./test/misc/float_edge.doxa",
        .expected_print = answers.expected_float_edge_results[0..],
    },
    .{
        .name = "float conversions",
        .path = "./test/misc/float_convert.doxa",
        .expected_print = answers.expected_float_convert_results[0..],
    },
    .{
        .name = "descriptor skip",
        .path = "./test/misc/descriptor_skip.doxa",
        .expected_print = answers.expected_descriptor_skip_results[0..],
    },
    .{
        .name = "module string interp",
        .path = "./test/misc/module_string_interp.doxa",
        .expected_print = answers.expected_module_string_interp_results[0..],
    },
    .{
        .name = "module method calls",
        .path = "./test/misc/module_method_calls.doxa",
        .expected_print = answers.expected_module_method_calls_results[0..],
    },
    .{
        .name = "module alias owner scope",
        .path = "./test/misc/module_alias_owner.doxa",
        .expected_print = answers.expected_module_alias_owner_results[0..],
    },
    .{
        .name = "module qualified collision",
        .path = "./test/misc/module_qualified_collision.doxa",
        .expected_print = answers.expected_module_qualified_collision_results[0..],
    },
    .{
        .name = "enum variant shorthand takes its enum from context",
        .path = "./test/misc/enum_variant_context.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "status result true true true true true true broken" },
        },
    },
    .{
        .name = "std specifier imports like any root-qualified path",
        .path = "./test/misc/std_specifier.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "std//std.doxa" },
            .{ .value = "rooted" },
        },
    },
    .{
        .name = "the generated ZigError enum is an ordinary std enum",
        .path = "./test/misc/zerr_enum.doxa",
        .expected_print = &[_]print_result{
            .{ .value = ".AccessDenied" },
        },
    },
    .{
        .name = "a fallible Zig block returns the generated ZigError enum",
        .path = "./test/misc/zerr_bridge.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "ok 7" },
            .{ .value = "denied" },
        },
    },
    .{
        .name = "std.process returns the exit status and the captured output",
        .path = "./test/misc/process_results.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "to stdout" },
            .{ .value = "exec: .Exited 3" },
            .{ .value = "capture: .Exited 3, stdout 10 bytes, stderr 0 bytes" },
            .{ .value = "missing program: error .FileNotFound" },
            .{ .value = "ok: true false" },
            .{ .value = "argv(99): Method.OutOfBounds" },
            .{ .value = "unset: nothing" },
        },
    },
    .{
        .name = "io reads lines and bytes through one reader; the end of input is nothing",
        .path = "./test/misc/io_input.doxa",
        .input = "first\r\nsecond\nxy",
        .expected_print = &[_]print_result{
            .{ .value = "line: first" },
            .{ .value = "> prompted: second" },
            .{ .value = "byte: 0x78" },
            .{ .value = "last line: y" },
            .{ .value = "after the end: nothing nothing" },
        },
    },
    .{
        .name = "std.file reports a failure by Zig's own name",
        .path = "./test/misc/std_file_errors.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "missing: ZigError.FileNotFound" },
            .{ .value = "empty path: ZigError.BadPathName" },
            .{ .value = "exists: ZigError.PathAlreadyExists" },
            .{ .value = "not a directory: ZigError.NotDir" },
        },
    },
    .{
        .name = "one @print writes all of its text, however long (B013)",
        .path = "./test/misc/print_long.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "x" ** 4095 ++ "|a" },
            .{ .value = "x" ** 4096 ++ "|b" },
            .{ .value = "x" ** 4097 ++ "|c" },
            .{ .value = "x" ** 70000 ++ "|d" },
        },
    },
    .{
        .name = "an as fallback is typed by the as: else [] is an empty array of the target",
        .path = "./test/misc/as_else_context.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "0 3 0 7 0x09" },
            .{ .value = "4" },
        },
    },
    .{
        .name = "StdError groups ZigError and Method",
        .path = "./test/misc/zerr_std_error.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "ok 3" },
            .{ .value = "zig .AccessDenied" },
            .{ .value = "method .Overflow" },
        },
    },
    .{
        .name = "intrinsics called postfix",
        .path = "./test/misc/intrinsic_postfix.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "3 2 2" },
            .{ .value = "3 ab" },
        },
    },
    .{
        .name = "module type identity",
        .path = "./test/misc/module_type_identity.doxa",
        .expected_print = answers.expected_module_type_identity_results[0..],
    },
    .{
        .name = "module qualified group",
        .path = "./test/misc/module_qualified_group.doxa",
        .expected_print = answers.expected_module_qualified_group_results[0..],
    },
    .{
        .name = "a group member is matched by its module-qualified name",
        .path = "./test/misc/group_module_member_pattern.doxa",
        .expected_print = answers.expected_group_module_member_pattern_results[0..],
    },
    .{
        .name = "a group member's variant is a value written through the group",
        .path = "./test/syntax/group_qualified_access.doxa",
        .expected_print = answers.expected_group_qualified_access_results[0..],
    },
    .{
        .name = "module imported struct members",
        .path = "./test/misc/module_imported_struct_members.doxa",
        .expected_print = answers.expected_module_imported_struct_members_results[0..],
    },
    .{
        .name = "inline zig same block name in two files",
        .path = "./test/misc/inline_zig_same_name.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "1 2" },
        },
    },
    .{
        .name = "inline zig string",
        .path = "./test/misc/inline_zig_string.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "abc" },
            .{ .value = "hi" },
        },
    },
    .{
        .name = "inline zig test",
        .path = "./test/misc/inline_zig_test.doxa",
        .expected_print = answers.expected_inline_zig_test_results[0..],
    },
    .{
        .name = "inline zig arrays",
        .path = "./test/misc/inline_zig_arrays.doxa",
        .expected_print = answers.expected_inline_zig_arrays_results[0..],
    },
    .{
        .name = "inline zig nested arrays",
        .path = "./test/misc/inline_zig_nested_arrays.doxa",
        .expected_print = answers.expected_inline_zig_nested_arrays_results[0..],
    },
    .{
        .name = "inline zig tetra arrays convert each element as a lone tetra crosses",
        .path = "./test/misc/inline_zig_tetra_arrays.doxa",
        .expected_print = answers.expected_inline_zig_tetra_arrays_results[0..],
    },
    .{
        .name = "inline zig enums",
        .path = "./test/misc/inline_zig_enums.doxa",
        .expected_print = answers.expected_inline_zig_enums_results[0..],
    },
    .{
        .name = "inline zig qualified enum",
        .path = "./test/misc/inline_zig_qualified_enum.doxa",
        .expected_print = answers.expected_inline_zig_qualified_enum_results[0..],
    },
    .{
        .name = "inline zig error union",
        .path = "./test/misc/inline_zig_errors.doxa",
        .expected_print = answers.expected_inline_zig_errors_results[0..],
    },
    .{
        .name = "a struct prints its fields in declaration order, strings quoted (B061, B062)",
        .path = "./test/misc/struct_print_order.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "{ a: 1, b: \"x\", c: 2.5, d: .Cool, e: \"u\", f: { first: 7, second: \"y\" } }" },
        },
    },
    .{
        .name = "inline zig: a Zig function returns a Doxa struct",
        .path = "./test/misc/inline_zig_structs.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "3 hello [\"a\", \"b\"] true 0x07 .High 2.5" },
            .{ .value = "10 20 30" },
            .{ .value = "1 2 3" },
            .{ .value = "ran" },
            .{ .value = "broken" },
            .{ .value = "hello [\"a\", \"b\"]" },
        },
        // The struct and what it holds are built in the caller's arena and
        // outlive the call: memcheck poisons every arena reclaimed under it.
        .pipelines = memory_pipelines,
    },
    .{
        .name = "inline zig: a Doxa struct crosses into Zig as a parameter",
        .path = "./test/misc/inline_zig_struct_params.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "1121309" },
            .{ .value = "123 789" },
            .{ .value = "2128" },
            .{ .value = "3 2 1" },
            .{ .value = "build" },
            .{ .value = "23" },
            .{ .value = "1 [\"ab\", \"c\"]" },
        },
        // Every leaf is borrowed for the call: memcheck poisons every arena
        // reclaimed under it.
        .pipelines = memory_pipelines,
    },
    .{
        .name = "inline zig: DoxaStruct_ must name a struct",
        .path = "./test/syntax/inline_zig_struct_names_enum_error.doxa",
        .mode = .reject,
        .expect_error = "E8002",
        .expect_stderr = "`DoxaStruct_Color` names an enum, not a struct",
    },
    .{
        .name = "inline zig: a crossing struct holds only plain data",
        .path = "./test/syntax/inline_zig_struct_union_field_error.doxa",
        .mode = .reject,
        .expect_error = "E8002",
        .expect_stderr = "field 'value' of struct 'Reply' has a type that cannot cross the boundary",
    },
    .{
        .name = "inline zig: a struct from another file crosses only with public fields",
        .path = "./test/misc/inline_zig_struct_private_error.doxa",
        .mode = .reject,
        .expect_error = "E8002",
        .expect_stderr = "field 'hidden' of struct 'Sealed' is private to another file, so it cannot cross the boundary",
    },
    .{
        .name = "inline zig: a struct parameter from another file crosses only with public fields",
        .path = "./test/misc/inline_zig_struct_param_private_error.doxa",
        .mode = .reject,
        .expect_error = "E8002",
        .expect_stderr = "inline zig 'Z.peek': field 'hidden' of struct 'Sealed' is private to another file, so it cannot cross the boundary",
    },
    .{
        .name = "inline zig: a block imports a .zig file beside it, which imports another",
        .path = "./test/misc/inline_zig_import.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "42 Fail.Negative" },
        },
    },
    .{
        .name = "inline zig: an error in an imported .zig file is reported in that file",
        .path = "./test/misc/inline_zig_import_error.doxa",
        .mode = .reject,
        .expect_error = "E7015",
        .expect_stderr = "broken.zig:3:16: use of undeclared identifier 'nope'",
    },
    .{
        .name = "inline zig: importing a .zig file that is not there is reported at the block",
        .path = "./test/misc/inline_zig_import_missing.doxa",
        .mode = .reject,
        .expect_error = "E7001",
        .expect_stderr = "inline_zig_import_missing.doxa:3:1: Inline zig block imports 'zig_import/missing.zig', which is not a file beside 'inline_zig_import_missing.doxa'",
    },
    .{
        .name = "inline zig: a misspelled error name is reported at its .doxa line",
        .path = "./test/misc/inline_zig_error_name.doxa",
        .mode = .reject,
        .expect_error = "E7015",
        .expect_stderr = "inline_zig_error_name.doxa:7:34: expected type",
    },
    .{
        .name = "inline zig: a Zig syntax error is reported at its .doxa line",
        .path = "./test/misc/inline_zig_error_syntax.doxa",
        .mode = .reject,
        .expect_error = "E7015",
        .expect_stderr = "inline_zig_error_syntax.doxa:4:21: expected ';' after statement",
    },
    .{
        .name = "inline zig: an error raised in Zig's std is reported at the block's call",
        .path = "./test/misc/inline_zig_error_in_std.doxa",
        .mode = .reject,
        .expect_error = "E7015",
        .expect_stderr = "inline_zig_error_in_std.doxa:7:35: access of union field 'int' while field 'float' is active",
    },
    .{
        .name = "union nothing narrow",
        .path = "./test/misc/union_nothing_narrow.doxa",
        .expected_print = answers.expected_union_nothing_narrow_results[0..],
    },
    .{
        .name = "std file list",
        .path = "./test/misc/std_file_list.doxa",
        .expected_print = answers.expected_std_file_list_results[0..],
    },
    .{
        .name = "host path join",
        .path = "./test/misc/host_path.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "a/b" },
            .{ .value = "a\\b" },
            .{ .value = "/b/c" },
            .{ .value = "/etc/hosts" },
            .{ .value = "C:\\Users\\x" },
            .{ .value = "a/b/c" },
            .{ .value = "a/b" },
            .{ .value = "host ok" },
        },
    },
    .{
        .name = "host cpu",
        .path = "./test/misc/host_cpu.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "true" },
        },
    },
    .{
        .name = "inline zig string escape",
        .path = "./test/misc/inline_zig_string_escape.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "root" },
            .{ .value = "block" },
            .{ .value = "returned" },
            .{ .value = "zzz" },
            .{ .value = "[]" },
        },
    },
    .{
        .name = "zig import test",
        .path = "./test/misc/zig_import_test.doxa",
        .expected_print = answers.expected_zig_import_test_results[0..],
    },
    .{
        .name = "zig specific import",
        .path = "./test/misc/zig_specific_import.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "42" },
        },
    },
    .{
        .name = "nested import",
        .path = "./test/misc/nested_import.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "clock=true" },
        },
    },
    .{
        .name = "struct method std import",
        .path = "./test/misc/struct_method_std.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "dump={\"k\":\"hi\"}" },
        },
    },
    .{
        .name = "json module import",
        .path = "./test/misc/json_module_import.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "plan=hello" },
        },
    },
    .{
        .name = "match expression value",
        .path = "./test/misc/match_expression_value.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "coord" },
            .{ .value = "plan" },
            .{ .value = "many" },
        },
    },
    .{
        .name = "method call concat",
        .path = "./test/misc/method_call_concat.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "greet=hi world" },
            .{ .value = "hi world suffix" },
            .{ .value = "hi worldhi world" },
        },
    },
    .{
        .name = "inline heap return",
        .path = "./test/misc/inline_heap_return.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "free world" },
            .{ .value = "x=free world" },
        },
    },
    .{
        .name = "peek escapes",
        .path = "./test/misc/peek_escapes.doxa",
        .mode = .peek,
        .expected_peek = answers.expected_peek_escapes_results[0..],
    },
    .{
        .name = "expressions",
        .path = "./test/misc/expressions.doxa",
        .mode = .peek,
        .expected_peek = answers.expected_expressions_results[0..],
    },
    .{
        .name = "methods",
        .path = "./test/misc/methods.doxa",
        .mode = .peek,
        .input = "f\n",
        .expected_peek = answers.expected_methods_results[0..],
    },
    .{
        .name = "union enum return",
        .path = "./test/misc/union_enum_return.doxa",
        .mode = .peek,
        .expected_peek = answers.expected_union_enum_return_results[0..],
    },
    .{
        .name = "module private call",
        .path = "./test/misc/module_private_call.doxa",
        .mode = .peek,
        .expected_peek = answers.expected_module_private_call_results[0..],
    },
    .{
        .name = "import submodule",
        .path = "./test/misc/import_submodule.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "submodule import works" },
            .{ .value = "true" },
        },
    },
    .{
        .name = "json",
        .path = "./test/misc/json.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "scalars ok" },
            .{ .value = "object read ok" },
            .{ .value = "array iterate ok" },
            .{ .value = "misses ok" },
            .{ .value = "parse error ok" },
            .{ .value = "stale nodes ok" },
            .{ .value = "writer exact ok" },
            .{ .value = "writer escapes ok" },
            .{ .value = "writer misuse ok" },
            .{ .value = "tetra reject ok" },
            .{ .value = "inf reject ok" },
            .{ .value = "round trip ok" },
            .{ .value = "bulk array ok" },
        },
    },
    .{
        .name = "json writer recovery",
        .path = "./test/misc/json_writer_recovery.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "refused inside an array: refused" },
            .{ .value = "next document: [\"after\"]" },
            .{ .value = "refused inside an object, left open: refused" },
            .{ .value = "next document: 1" },
            .{ .value = "refused at the top, then a write: refused" },
            .{ .value = "next document: \"clean\"" },
            .{ .value = "finish with nothing written: refused" },
        },
    },
    .{
        .name = "http router",
        .path = "./test/misc/http_router.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "root 1" },
            .{ .value = "user 2 42" },
            .{ .value = "post 3 7 99" },
            .{ .value = "absent miss" },
            .{ .value = "verb miss" },
            .{ .value = "extra miss" },
        },
    },
    // Compile-only: a link smoke test that pulls in the HTTP runtime. It emits
    // no output; the assertion is that the artifact links and starts.
    .{
        .name = "http link test",
        .path = "./test/misc/http_link_test.doxa",
        .expected_print = &[_]print_result{},
        .pipelines = &.{.compile},
    },
    .{
        .name = "http loopback",
        .path = "./test/misc/http_loopback.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "primitives ok" },
            .{ .value = "not a 2xx status" },
            .{ .value = "404 not found 2 a=1 b=2 text/plain true" },
            .{ .value = "getText not found" },
            .{ .value = "timeout ok" },
            .{ .value = "verbs ok" },
            .{ .value = "redirect credentials ok" },
            .{ .value = "redirect limit ok" },
            .{ .value = "download streaming ok" },
            .{ .value = "download filename ok" },
            .{ .value = "download status ok" },
        },
    },
    .{
        .name = "http: a client giving up mid-answer leaves stderr quiet (B058)",
        .path = "./test/misc/http_cancel_quiet.doxa",
        .mode = .peek,
        .expected_peek = &[_]peek_result{
            .{ .type = "tetra", .value = "true" },
            .{ .type = "int", .value = "1" },
            .{ .type = "int", .value = "1" },
        },
    },
    .{
        .name = "http server",
        .path = "./test/misc/http_server.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "accepts 1" },
            .{ .value = "keep-alive requests ok" },
            .{ .value = "accepts 3" },
            .{ .value = "multiplex ok" },
            .{ .value = "expect continue ok" },
            .{ .value = "accepts 70" },
            .{ .value = "many connections ok" },
        },
    },
    .{
        .name = "http websocket",
        .path = "./test/misc/http_websocket.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "echo 1" },
            .{ .value = "fragmented 1" },
            .{ .value = "ping 1" },
            .{ .value = "close 1" },
            .{ .value = "served 4" },
            .{ .value = "oversize 1" },
            .{ .value = "oversize served 0" },
            .{ .value = "large frame 1" },
            .{ .value = "large served 2" },
            .{ .value = "large fragment 1" },
            .{ .value = "fragseq served 2" },
            .{ .value = "overflow 1 0" },
            .{ .value = "bad utf8 1 0" },
            .{ .value = "close len1 1 0" },
            .{ .value = "close code 1 0" },
            .{ .value = "close reason 1 0" },
            .{ .value = "partial stalled 1" },
            .{ .value = "partial fast 1" },
            .{ .value = "partial served 4" },
            .{ .value = "sugar echo 1" },
            .{ .value = "sugar fragmented 1" },
            .{ .value = "sugar ping 1" },
            .{ .value = "sugar close 1" },
            .{ .value = "sugar served 4" },
            .{ .value = "plain 426 1 true" },
            .{ .value = "idle closed 1 true" },
            .{ .value = "burst 1 most 1" },
        },
    },
    .{
        .name = "logic",
        .path = "./test/misc/logic.doxa",
        .mode = .peek,
        .expected_peek = answers.expected_logic_results[0..],
    },
    .{
        .name = "standard logic",
        .path = "./test/misc/standard_logic.doxa",
        .mode = .peek,
        .expected_peek = answers.expected_standard_logic_results[0..],
    },
    .{
        .name = "angel",
        .path = "./test/misc/angel.doxa",
        .expected_print = answers.expected_angel_results[0..],
    },
    .{
        .name = "import test",
        .path = "./test/misc/import_test.doxa",
        .mode = .peek,
        .expected_peek = answers.expected_import_test_results[0..],
    },
    .{
        .name = "basic test",
        .path = "./test/misc/basic_test.doxa",
        .expected_print = answers.expected_basic_test_results[0..],
    },
    .{
        .name = "alias test",
        .path = "./test/misc/alias_test.doxa",
        .expected_print = answers.expected_alias_test_results[0..],
    },
    .{
        .name = "fixed array struct field",
        .path = "./test/misc/fixed_field_array.doxa",
        .expected_print = answers.expected_fixed_field_array_results[0..],
    },
    .{
        .name = "list",
        .path = "./test/misc/list.doxa",
        .mode = .peek,
        .expected_peek = answers.expected_list_results[0..],
    },
    .{
        .name = "panic",
        .path = "./test/misc/panic.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "Panic at panic.doxa:1:1: panic test message",
    },
    .{
        .name = "exit",
        .path = "./test/misc/exit.doxa",
        .mode = .terminate,
        .expect_code = 7,
    },
    .{
        .name = "@assert runs after then, else, defer and in a match arm",
        .path = "./test/misc/assert_positions.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "Assertion failed at assert_positions.doxa:21:27: after then",
    },
    .{
        .name = "assert fail",
        .path = "./test/misc/assert_fail.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "Assertion failed at assert_fail.doxa:1:1: assert test message",
    },
    .{
        .name = "unreachable keyword",
        .path = "./test/misc/unreachable.doxa",
        .mode = .terminate,
        .expect_code = 2,
        .expect_stderr = "Reached unreachable code at unreachable.doxa:7:9",
    },
    .{
        .name = "an integer division by zero faults with its location",
        .path = "./test/misc/division_by_zero.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "Division by zero at division_by_zero.doxa:2:12",
    },
    .{
        .name = "a checked integer overflow faults with its location",
        .path = "./test/misc/overflow_fault.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "Integer overflow at overflow_fault.doxa:2:12",
    },
    .{
        .name = "an index its loop compares with <= still overflows at the top",
        .path = "./test/misc/overflow_loop_inclusive.doxa",
        .mode = .terminate,
        .build_args = &.{"--opt-mode=fast"},
        .expect_code = 1,
        .expect_stderr = "Integer overflow at overflow_loop_inclusive.doxa:4:",
    },
    .{
        .name = "an index moved past its loop's comparison still overflows",
        .path = "./test/misc/overflow_loop_stepped.doxa",
        .mode = .terminate,
        .build_args = &.{"--opt-mode=fast"},
        .expect_code = 1,
        .expect_stderr = "Integer overflow at overflow_loop_stepped.doxa:3:",
    },
    .{
        .name = "string countdowns preserve both counters and the final string on either path",
        .path = "./test/misc/string_loop_versions.doxa",
        .expected_print = answers.expected_string_loop_versions_results[0..],
        .build_args = &.{"--opt=2"},
    },
    .{
        .name = "a pop count that overflows faults at the checked increment",
        .path = "./test/misc/overflow_pop_high_fault.doxa",
        .mode = .terminate,
        .build_args = &.{"--opt=2"},
        .expect_code = 1,
        .expect_stdout = "before\n",
        .expect_stderr = "Integer overflow at overflow_pop_high_fault.doxa:6:26",
    },
    .{
        .name = "a pop count that underflows faults at the checked decrement",
        .path = "./test/misc/overflow_pop_low_fault.doxa",
        .mode = .terminate,
        .build_args = &.{"--opt=2"},
        .expect_code = 1,
        .expect_stdout = "before\n",
        .expect_stderr = "Integer overflow at overflow_pop_low_fault.doxa:6:26",
    },
    .{
        .name = "a loop counter reaching the limit exactly does not overflow",
        .path = "./test/misc/overflow_loop_counter_limits.doxa",
        .expected_print = answers.expected_overflow_loop_counter_limits_results[0..],
        .build_args = &.{"--opt-mode=fast"},
    },
    .{
        .name = "a loop counter one past the limit faults at the increment",
        .path = "./test/misc/overflow_loop_counter_high_fault.doxa",
        .mode = .terminate,
        .build_args = &.{"--opt-mode=fast"},
        .expect_code = 1,
        .expect_stderr = "Integer overflow at overflow_loop_counter_high_fault.doxa:3:",
    },
    .{
        .name = "a loop counter one below the minimum faults at the decrement",
        .path = "./test/misc/overflow_loop_counter_low_fault.doxa",
        .mode = .terminate,
        .build_args = &.{"--opt-mode=fast"},
        .expect_code = 1,
        .expect_stderr = "Integer overflow at overflow_loop_counter_low_fault.doxa:3:",
    },
    .{
        .name = "subtracting one after a counter wraps to the minimum faults",
        .path = "./test/misc/overflow_wrapped_counter_fault.doxa",
        .mode = .terminate,
        .build_args = &.{"--opt-mode=fast"},
        .expect_code = 1,
        .expect_stderr = "Integer overflow at overflow_wrapped_counter_fault.doxa:4:",
    },
    .{
        .name = "a wrapping index allows a second iteration that overflows the counter",
        .path = "./test/misc/overflow_wrapped_index_fault.doxa",
        .mode = .terminate,
        .build_args = &.{"--opt-mode=fast"},
        .expect_code = 1,
        .expect_stderr = "Integer overflow at overflow_wrapped_index_fault.doxa:5:",
    },
    .{
        .name = "nested constant loops that overflow keep their check, after earlier output",
        .path = "./test/misc/overflow_nested_counter_fault.doxa",
        .mode = .terminate,
        .build_args = &.{"--opt-mode=fast"},
        .expect_code = 1,
        .expect_stdout = "before\n",
        .expect_stderr = "Integer overflow at overflow_nested_counter_fault.doxa:4:",
    },
    .{
        .name = "an int overflow faults in a fast build",
        .path = "./test/misc/int_overflow_fast.doxa",
        .mode = .terminate,
        .build_args = &.{"--opt-mode=fast"},
        .expect_code = 1,
        .expect_stderr = "Integer overflow at int_overflow_fast.doxa:3:12",
    },
    .{
        .name = "an int underflow faults in a small build",
        .path = "./test/misc/int_underflow_small.doxa",
        .mode = .terminate,
        .build_args = &.{"--opt-mode=small"},
        .expect_code = 1,
        .expect_stderr = "Integer overflow at int_underflow_small.doxa:3:12",
    },
    .{
        .name = "a byte overflow (0xFF + 0x01) faults in a fast build",
        .path = "./test/misc/byte_overflow_fast.doxa",
        .mode = .terminate,
        .build_args = &.{"--opt-mode=fast"},
        .expect_code = 1,
        .expect_stderr = "Integer overflow at byte_overflow_fast.doxa:3:12",
    },
    .{
        .name = "a byte underflow (0x00 - 0x01) faults in a small build",
        .path = "./test/misc/byte_underflow_small.doxa",
        .mode = .terminate,
        .build_args = &.{"--opt-mode=small"},
        .expect_code = 1,
        .expect_stderr = "Integer overflow at byte_underflow_small.doxa:3:12",
    },
    .{
        .name = "a byte power past 0xFF faults in a fast build",
        .path = "./test/misc/byte_pow_overflow_fast.doxa",
        .mode = .terminate,
        .build_args = &.{"--opt-mode=fast"},
        .expect_code = 1,
        .expect_stderr = "Integer overflow at byte_pow_overflow_fast.doxa:2:12",
    },
    .{
        .name = "an int power past maxInt faults in a fast build",
        .path = "./test/misc/int_pow_overflow_fast.doxa",
        .mode = .terminate,
        .build_args = &.{"--opt-mode=fast"},
        .expect_code = 1,
        .expect_stderr = "Integer overflow at int_pow_overflow_fast.doxa:2:12",
    },
    .{
        .name = "a ragged row cannot fill a fixed matrix",
        .path = "./test/misc/fixed_length_fault.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "Array length mismatch at fixed_length_fault.doxa:2:1: expected 2, got 1",
    },
    .{
        .name = "a returned dynamic array must have the declared fixed length",
        .path = "./test/misc/fixed_return_length_fault.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "Array length mismatch at fixed_return_length_fault.doxa:3:5: expected 2, got 3",
    },
    .{
        .name = "a @pop of an empty array faults",
        .path = "./test/misc/pop_empty_fault.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "Pop from an empty array at pop_empty_fault.doxa:3:14",
    },
    .{
        .name = "a string index compared with one byte still faults past the end",
        .path = "./test/misc/string_eq_index_fault.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "Index out of bounds at string_eq_index_fault.doxa:4:14: index 3, length 3",
    },
    .{
        .name = "a string index past the end faults",
        .path = "./test/misc/string_index_fault.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "Index out of bounds at string_index_fault.doxa:4:12: index 5, length 3",
    },
    .{
        .name = "a negative index store faults",
        .path = "./test/misc/negative_index_store_fault.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "Index out of bounds at negative_index_store_fault.doxa:4:5: index -1, length 3",
    },
    .{
        .name = "an array with no element storage still checks the index after removal",
        .path = "./test/misc/nothing_array_index_fault.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "Index out of bounds at nothing_array_index_fault.doxa:4:12: index 1, length 1",
    },
    .{
        .name = "a compound assign whose right operand shrinks the array faults",
        .path = "./test/misc/compound_index_shrunk.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "Index out of bounds at compound_index_shrunk.doxa:12:5: index 2, length 0",
    },
    .{
        .name = "clearing a string element past the end faults",
        .path = "./test/misc/clear_element_fault.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "Index out of bounds at clear_element_fault.doxa:5:5: index 2, length 2",
    },
    .{
        .name = "opt=2: an array changed between stores is read afresh",
        .path = "./test/misc/alias_metadata.doxa",
        .build_args = &.{"--opt=2"},
        .expected_print = &.{
            .{ .value = "[3, 2, 1] 40 2 40 [1, 2, 30]" },
            .{ .value = "[[4, 5, 7], [2, 3, 9]]" },
            .{ .value = "[101, 102, 103] [4, 2, 3, 6] [\"c\", \"cd\"] cd" },
        },
    },
    .{
        .name = "opt=2: a store after the array is emptied faults",
        .path = "./test/misc/alias_metadata_fault.doxa",
        .mode = .terminate,
        .build_args = &.{"--opt=2"},
        .expect_code = 1,
        .expect_stderr = "Index out of bounds at alias_metadata_fault.doxa:5:5: index 1, length 0",
    },
    .{
        .name = "small structs in the frame, and the ones something keeps",
        .path = "./test/misc/frame_structs.doxa",
        .pipelines = &.{ .run, .compile, .memcheck },
        .expected_print = &.{
            .{ .value = "1510 50" },
            .{ .value = "7,4 3,2" },
            .{ .value = "9,7" },
            .{ .value = "5 50 5 50 6" },
            .{ .value = "10 11 12 20 21 22 30 31 32 40 41 42 " },
            .{ .value = "7 9" },
            .{ .value = "{ x: 11, y: 12 } nothing { x: 12, y: 13 }" },
            .{ .value = "13 15" },
            .{ .value = "301" },
            .{ .value = "1 2 3" },
            .{ .value = "5050 101" },
            .{ .value = "3 0x41 1.5 both .High" },
            .{ .value = "18" },
            .{ .value = "{ x: 1, y: 2 } { x: 4, y: 5 }" },
        },
    },
    .{
        .name = "opt=2: small structs in the frame, and the ones something keeps",
        .path = "./test/misc/frame_structs.doxa",
        .build_args = &.{"--opt=2"},
        .expected_print = &.{
            .{ .value = "1510 50" },
            .{ .value = "7,4 3,2" },
            .{ .value = "9,7" },
            .{ .value = "5 50 5 50 6" },
            .{ .value = "10 11 12 20 21 22 30 31 32 40 41 42 " },
            .{ .value = "7 9" },
            .{ .value = "{ x: 11, y: 12 } nothing { x: 12, y: 13 }" },
            .{ .value = "13 15" },
            .{ .value = "301" },
            .{ .value = "1 2 3" },
            .{ .value = "5050 101" },
            .{ .value = "3 0x41 1.5 both .High" },
            .{ .value = "18" },
            .{ .value = "{ x: 1, y: 2 } { x: 4, y: 5 }" },
        },
    },
    .{
        .name = "a push stores in place while there is room and grows when there is none",
        .path = "./test/misc/push_inline.doxa",
        .pipelines = &.{ .run, .compile, .memcheck },
        .expected_print = &.{
            .{ .value = "8 9 20 0x41 1.5 s9 s20" },
            .{ .value = "both .Green 18 40 n9 20" },
            .{ .value = "[20, 21] Color.Red 20" },
            .{ .value = "nothing" },
            .{ .value = "[1, 12, 23, 34, 45, 56, 67, 78, 89, 90, 91, 92] 33" },
            .{ .value = "92 [5, 5] 2" },
        },
    },
    .{
        .name = "opt=2: a push stores in place while there is room and grows when there is none",
        .path = "./test/misc/push_inline.doxa",
        .build_args = &.{"--opt=2"},
        .expected_print = &.{
            .{ .value = "8 9 20 0x41 1.5 s9 s20" },
            .{ .value = "both .Green 18 40 n9 20" },
            .{ .value = "[20, 21] Color.Red 20" },
            .{ .value = "nothing" },
            .{ .value = "[1, 12, 23, 34, 45, 56, 67, 78, 89, 90, 91, 92] 33" },
            .{ .value = "92 [5, 5] 2" },
        },
    },
    // Exit hooks (`docs/zig.md`, "Runtime services"). The fault cases expect
    // the marker right before the line: a hook run twice would write another
    // line between. A crash, a Zig panic and a signal end with the platform's
    // status, so they are in `test_exit_hooks.zig`.
    .{
        .name = "the entry's return runs every exit hook once, newest first",
        .path = "./test/misc/exit_hooks/exit_hooks_return.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "main returns" },
            .{ .value = "hook B" },
            .{ .value = "hook A" },
        },
    },
    .{
        .name = "@exit runs the exit hooks and keeps its status",
        .path = "./test/misc/exit_hooks/exit_hooks_exit.doxa",
        .mode = .terminate,
        .expect_code = 3,
        .expect_stderr = "exit hook\n",
    },
    .{
        .name = "a panic runs the exit hooks before its line",
        .path = "./test/misc/exit_hooks/exit_hooks_panic.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "exit hook\nPanic at exit_hooks_panic.doxa:12:5: boom",
    },
    .{
        .name = "an index out of bounds runs the exit hooks before its line",
        .path = "./test/misc/exit_hooks/exit_hooks_index.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "exit hook\nIndex out of bounds at exit_hooks_index.doxa:14:14: index 5, length 3",
    },
    .{
        .name = "a stack overflow runs the exit hooks before its line",
        .path = "./test/misc/exit_hooks/exit_hooks_overflow.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "exit hook\nStack overflow\n",
    },
    .{
        .name = "doxa_out_of_memory is the out-of-memory fault, after the exit hooks",
        .path = "./test/misc/exit_hooks/out_of_memory.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "exit hook\nOut of memory\n",
    },
    // `std.tui` sessions under a pipe (`plan/terminal.md`, Phase 3): headless,
    // a session reads a case's input as typed keys and writes its stream to
    // stdout, which the first line pins, up to `leave`.
    .{
        .name = "a headless tui session decodes crafted input into events",
        .path = "./test/misc/tui/tui_events.doxa",
        .input = "hi\x01\x1b[1;5A\x1bx\x1b[97;6u\x1b[97:65;4u\x1bOP\x1b[15~\x1b[Z\r\x7f日本" ++
            "\x1b[200~one\r\ntwo\x1b[201~\x1b[<0;5;3M\x1b[<0;5;3m\x1b[<35;10;6M\x1b[<65;1;1M\x1b[?62;22c\x1b",
        .expected_print = answers.expected_tui_events_results[0..],
    },
    .{
        .name = "a headless tui session writes what each present changed, in synchronized output",
        .path = "./test/misc/tui/tui_frames.doxa",
        .expected_print = answers.expected_tui_frames_results[0..],
    },
    .{
        .name = "the tui calls that do nothing, and the ones that need a session",
        .path = "./test/misc/tui/tui_quiet.doxa",
        .expected_print = answers.expected_tui_quiet_results[0..],
    },
    .{
        .name = "a tui Rect lays out by cuts, insets, centering and near-equal shares",
        .path = "./test/misc/tui/tui_layout.doxa",
        .expected_print = answers.expected_tui_layout_results[0..],
    },
    .{
        .name = "a headless tui session writes every attribute, form of color and border",
        .path = "./test/misc/tui/tui_styles.doxa",
        .expected_print = answers.expected_tui_styles_results[0..],
    },
    .{
        .name = "a fault inside a tui session ends with status 1 and its line",
        .path = "./test/misc/tui/tui_fault.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "Index out of bounds at tui_fault.doxa:9:14: index 5, length 3",
    },
    .{
        .name = "an if without else is a statement",
        .path = "./test/misc/if_statement_no_else.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "then" },
            .{ .value = "nested" },
            .{ .value = "1" },
        },
    },
    .{
        .name = "prefix ! is not",
        .path = "./test/misc/bang_is_not.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "false true true" },
        },
    },
    .{
        .name = "comparisons codegen implements",
        .path = "./test/misc/comparison_table.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "true true true true true true" },
        },
    },
    .{
        .name = "an empty concatenation takes its context's element type",
        .path = "./test/misc/empty_concat_context.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "[3] [3, 4]" },
        },
    },
    .{
        .name = "an imported entry function does not run in place of the entry file's",
        .path = "./test/misc/entry_import/zz_importer.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "main" },
        },
    },
    .{
        .name = "the entry file's entry function runs whatever the files are called",
        .path = "./test/misc/entry_import/aa_importer.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "main" },
        },
    },
    .{
        .name = "an imported entry function does not run for a file without one",
        .path = "./test/misc/entry_import/zz_no_entry.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "top" },
        },
    },
    .{
        .name = "an array of an enum shows its variants' names",
        .path = "./test/misc/enum_array_text.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "[.A, .B] [[.A], [.B]] [.B, .A]" },
            .{ .value = "{ one: .B, deep: [[.A], [.B]], pair: [.B, .A] }" },
            .{ .value = "[.A, .B]" },
            .{ .value = "[.A, .B]" },
        },
    },
    .{
        .name = "a concatenated literal may mix a group's members",
        .path = "./test/misc/concat_group_literal.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "[E.B, X.C, E.A]" },
            .{ .value = "[E.A, E.B, X.C, X.C]" },
            .{ .value = "[E.A, E.B, X.C]" },
        },
    },
    .{
        .name = "a concatenated literal takes its element type from the array beside it",
        .path = "./test/misc/concat_literal_context.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "[3, 1, 2] [1, 2, 3] [7, 8, 9]" },
            .{ .value = "[1.5, 1.0, 2.0] [1.0, 2.0, 1.5] [1.5, 1.0, 2.0]" },
            .{ .value = "[[1], []] 2" },
            .{ .value = "[1.5, 1.0, 2.0]" },
        },
    },
    .{
        .name = "a group reached by two paths is not a cycle",
        .path = "./test/misc/group_diamond.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "leaf other" },
        },
    },
    .{
        .name = "a group may include one declared after it",
        .path = "./test/misc/group_forward_include.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "leaf" },
        },
    },
    .{
        .name = "a constant and/or never folds the side it skips",
        .path = "./test/misc/fold_short_circuit.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "false true true" },
        },
    },
    .{
        .name = "constant array literals concatenate",
        .path = "./test/misc/fold_array_concat.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "[1, 2, 3, 4, 5, 6] [\"a\", \"b\", \"c\"]" },
        },
    },
    .{
        .name = "an unused variable in a block warns",
        .path = "./test/misc/unused_in_block.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "done" },
        },
        .expect_warning = .{ .code = "W2006", .text = "unused variable 'a'" },
    },
    .{
        .name = "an unused variable in a match arm warns",
        .path = "./test/misc/unused_in_match_arm.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "done" },
        },
        .expect_warning = .{ .code = "W2006", .text = "unused variable 'b'" },
    },
    .{
        .name = "an unused variable in an as branch warns",
        .path = "./test/misc/unused_in_as_branch.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "done" },
        },
        .expect_warning = .{ .code = "W2006", .text = "unused variable 'c'" },
    },
    .{
        .name = "an unused variable in a loop body warns",
        .path = "./test/misc/unused_in_loop_body.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "done" },
        },
        .expect_warning = .{ .code = "W2006", .text = "unused variable 'd'" },
    },
};

/// Programs the compiler must reject, each pinned to the code and text of the
/// error it reports.
const rejected_cases = [_]Case{
    .{
        .name = "a /* comment names the syntax to use",
        .path = "./test/syntax/slash_star_comment_error.doxa",
        .mode = .reject,
        .expect_error = "E2001",
        .expect_errors = 1,
        .expect_stderr = "slash_star_comment_error.doxa:1:1: a block comment is written '## ... ##'",
    },
    .{
        .name = "an unclosed block comment is reported where it opens",
        .path = "./test/syntax/unterminated_comment_error.doxa",
        .mode = .reject,
        .expect_error = "E2001",
        .expect_errors = 1,
        .expect_stderr = "unterminated_comment_error.doxa:3:5: unterminated block comment; missing '##'",
    },
    .{
        .name = "a const struct's fields are not assigned",
        .path = "./test/syntax/const_struct_write_error.doxa",
        .mode = .reject,
        .expect_error = "E1015",
        .expect_errors = 4,
        .expect_stderr = "const_struct_write_error.doxa:16:5: Cannot assign to field 'z' of immutable 'local'",
    },
    .{
        .name = "a method that changes its receiver is not called on a const",
        .path = "./test/syntax/const_struct_method_error.doxa",
        .mode = .reject,
        .expect_error = "E1015",
        .expect_errors = 4,
        .expect_stderr = "const_struct_method_error.doxa:21:5: Cannot call 'relay' on immutable 'c': the method changes its receiver",
    },
    .{
        .name = "only nothing fits a nothing annotation",
        .path = "./test/syntax/nothing_annotation_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_errors = 3,
        .expect_stderr = "nothing_annotation_error.doxa:10:5: string is not assignable to type nothing",
    },
    .{
        .name = "a group does not hold nothing",
        .path = "./test/syntax/nothing_in_group_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_errors = 2,
        .expect_stderr = "nothing_in_group_error.doxa:8:5: Type mismatch: expected union (string | Error), got nothing",
    },
    .{
        .name = "a Zig struct spelling cannot name a group",
        .path = "./test/syntax/zig_struct_names_group_error.doxa",
        .mode = .reject,
        .expect_error = "E8002",
        .expect_stderr = "`DoxaStruct_Either` names a group, not a struct",
    },
    .{
        .name = "a Zig enum spelling cannot name a group",
        .path = "./test/syntax/zig_enum_names_group_error.doxa",
        .mode = .reject,
        .expect_error = "E8002",
        .expect_stderr = "`DoxaEnum_Either` names a group, not an enum",
    },
    .{
        .name = "a Zig error spelling cannot name a group",
        .path = "./test/syntax/zig_error_names_group_error.doxa",
        .mode = .reject,
        .expect_error = "E8002",
        .expect_stderr = "`DoxaError_Either` names a group, not an enum",
    },
    .{
        .name = "a struct holding an array of structs cannot cross",
        .path = "./test/syntax/zig_struct_array_field_error.doxa",
        .mode = .reject,
        .expect_error = "E8002",
        .expect_stderr = "field 'points' of struct 'Path' has a type that cannot cross the boundary",
    },
    .{
        .name = "a Zig struct spelling names a declared type",
        .path = "./test/syntax/zig_unknown_struct_error.doxa",
        .mode = .reject,
        .expect_error = "E2025",
        .expect_stderr = "Unknown type 'Missing'",
    },
    .{
        .name = "a Zig enum spelling names a declared type",
        .path = "./test/syntax/zig_unknown_enum_error.doxa",
        .mode = .reject,
        .expect_error = "E2025",
        .expect_stderr = "Unknown type 'Missing'",
    },
    .{
        .name = "a Zig error spelling names a declared type",
        .path = "./test/syntax/zig_unknown_error_error.doxa",
        .mode = .reject,
        .expect_error = "E2025",
        .expect_stderr = "Unknown type 'Missing'",
    },
    .{
        .name = "each unknown name is one located error",
        .path = "./test/syntax/unknown_names_error.doxa",
        .mode = .reject,
        .expect_error = "E1012",
        .expect_errors = 10,
        .expect_stderr = "unknown_names_error.doxa:18:5: Unknown method 'missing' on struct 'Point'",
    },
    .{
        .name = "a private type of another module names no type",
        .path = "./test/misc/import_private_as_type_error.doxa",
        .mode = .reject,
        .expect_error = "E2025",
        .expect_stderr = "import_private_as_type_error.doxa:2:14: Unknown type 't.Hidden'",
    },
    .{
        .name = "a constant names no type",
        .path = "./test/misc/import_constant_as_type_error.doxa",
        .mode = .reject,
        .expect_error = "E2025",
        .expect_stderr = "import_constant_as_type_error.doxa:2:14: Unknown type 't.LIMIT'",
    },
    .{
        .name = "an imported function names no type",
        .path = "./test/misc/import_function_as_type_error.doxa",
        .mode = .reject,
        .expect_error = "E2025",
        .expect_stderr = "import_function_as_type_error.doxa:2:14: Unknown type 'make'",
    },
    .{
        .name = "a module names no type",
        .path = "./test/misc/import_namespace_as_type_error.doxa",
        .mode = .reject,
        .expect_error = "E2025",
        .expect_stderr = "import_namespace_as_type_error.doxa:2:14: Unknown type 't'",
    },
    .{
        .name = "a returned enum or struct is a member the union names",
        .path = "./test/syntax/return_union_member_error.doxa",
        .mode = .reject,
        .expect_error = "E6015",
        .expect_errors = 4,
        .expect_stderr = "return_union_member_error.doxa:9:5: Return type Theirs is not compatible with function's union return type (int | Ours)",
    },
    .{
        .name = "a return at file scope gives no value",
        .path = "./test/syntax/return_value_at_file_scope_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "return_value_at_file_scope_error.doxa:2:1: a `return` at file scope ends the program",
    },
    .{
        .name = "a type's name is not a value",
        .path = "./test/syntax/type_as_value_error.doxa",
        .mode = .reject,
        .expect_error = "E1040",
        .expect_errors = 6,
        .expect_stderr = "type_as_value_error.doxa:15:19: Type 'Point' is not a value",
    },
    .{
        .name = "an imported type's name is not a value",
        .path = "./test/syntax/imported_type_as_value_error.doxa",
        .mode = .reject,
        .expect_error = "E1040",
        .expect_errors = 2,
        .expect_stderr = "Type 'EventKind' is not a value",
    },
    .{
        .name = "an enum names each variant once",
        .path = "./test/syntax/enum_duplicate_variant_error.doxa",
        .mode = .reject,
        .expect_error = "E1002",
        .expect_stderr = "enum_duplicate_variant_error.doxa:1:26: enum 'Color' already has a variant named 'Red'",
    },
    .{
        .name = "a literal arm must fit a member of the union",
        .path = "./test/syntax/match_union_literal_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "match_union_literal_error.doxa:2:26: A tetra pattern cannot match a value of type int | string",
    },
    .{
        .name = "a match arm names a type that exists",
        .path = "./test/syntax/match_unknown_type_error.doxa",
        .mode = .reject,
        .expect_error = "E2025",
        .expect_stderr = "match_unknown_type_error.doxa:2:34: Unknown type 'Missing'",
    },
    .{
        .name = "a const is not lent",
        .path = "./test/syntax/const_lend_error.doxa",
        .mode = .reject,
        .expect_error = "E1015",
        .expect_errors = 4,
        .expect_stderr = "const_lend_error.doxa:15:11: Cannot lend immutable variable 'n' to a ^ parameter",
    },
    .{
        .name = "what a const array or struct holds is part of it",
        .path = "./test/syntax/const_element_field_error.doxa",
        .mode = .reject,
        .expect_error = "E1015",
        .expect_errors = 4,
        .expect_stderr = "const_element_field_error.doxa:6:5: Cannot assign to field 'n' of immutable 'bags'",
    },
    .{
        .name = "a store into a namespace is one error",
        .path = "./test/syntax/namespace_field_assign_error.doxa",
        .mode = .reject,
        .expect_error = "E7011",
        .expect_stderr = "Module namespace 'std' is not a value",
    },
    .{
        .name = "a Zig function takes no alias argument",
        .path = "./test/syntax/zig_alias_argument_error.doxa",
        .mode = .reject,
        .expect_error = "E1028",
        .expect_stderr = "does not require an alias argument",
    },
    .{
        .name = "a Zig file's unsupported function is not declared",
        .path = "./test/syntax/zig_file_skipped_function_error.doxa",
        .mode = .reject,
        .expect_error = "E6009",
        .expect_stderr = "has no public declaration 'pointer'",
    },
    .{
        .name = "an imported Zig file cannot name a Doxa error set",
        .path = "./test/syntax/zig_file_error_set_error.doxa",
        .mode = .reject,
        .expect_error = "E2025",
        .expect_stderr = "zig_file_error_set.zig:1:1: Zig module 'pkg//zig_file_error_set.zig' names a Doxa type; a `.zig` file has no Doxa bindings",
    },
    .{
        .name = "inline zig is refused: default param",
        .path = "./test/syntax/zig_default_param_error.doxa",
        .mode = .reject,
        .expect_error = "E7016",
        .expect_stderr = "zig_default_param_error.doxa:2:21: a Zig parameter cannot have a default value",
    },
    .{
        .name = "inline zig is refused: comptime param",
        .path = "./test/syntax/zig_comptime_param_error.doxa",
        .mode = .reject,
        .expect_error = "E7016",
        .expect_stderr = "zig_comptime_param_error.doxa:2:14: an exported function cannot have a `comptime` parameter",
    },
    .{
        .name = "inline zig is refused: noalias param",
        .path = "./test/syntax/zig_noalias_param_error.doxa",
        .mode = .reject,
        .expect_error = "E7016",
        .expect_stderr = "zig_noalias_param_error.doxa:2:14: an exported function cannot have a `noalias` parameter",
    },
    .{
        .name = "inline zig is refused: fixed array param",
        .path = "./test/syntax/zig_fixed_array_param_error.doxa",
        .mode = .reject,
        .expect_error = "E7016",
        .expect_stderr = "zig_fixed_array_param_error.doxa:2:17: parameter type `[2]i64` cannot cross between Doxa and Zig: an array is `[]const T`",
    },
    .{
        .name = "inline zig is refused: mutable slice param",
        .path = "./test/syntax/zig_mutable_slice_param_error.doxa",
        .mode = .reject,
        .expect_error = "E7016",
        .expect_stderr = "zig_mutable_slice_param_error.doxa:2:17: parameter type `[]u8` cannot cross between Doxa and Zig: an array is `[]const T`",
    },
    .{
        .name = "inline zig is refused: struct array param",
        .path = "./test/syntax/zig_struct_array_param_error.doxa",
        .mode = .reject,
        .expect_error = "E7016",
        .expect_stderr = "zig_struct_array_param_error.doxa:4:17: parameter type `[]const DoxaStruct_S` cannot cross between Doxa and Zig",
    },
    .{
        .name = "inline zig is refused: pointer param",
        .path = "./test/syntax/zig_pointer_param_error.doxa",
        .mode = .reject,
        .expect_error = "E7016",
        .expect_stderr = "zig_pointer_param_error.doxa:2:17: parameter type `*i64` cannot cross between Doxa and Zig",
    },
    .{
        .name = "inline zig is refused: anytype param",
        .path = "./test/syntax/zig_anytype_param_error.doxa",
        .mode = .reject,
        .expect_error = "E7016",
        .expect_stderr = "zig_anytype_param_error.doxa:2:17: parameter type `anytype` cannot cross between Doxa and Zig",
    },
    .{
        .name = "inline zig is refused: void param",
        .path = "./test/syntax/zig_void_param_error.doxa",
        .mode = .reject,
        .expect_error = "E7016",
        .expect_stderr = "zig_void_param_error.doxa:2:17: parameter type `void` cannot cross between Doxa and Zig",
    },
    .{
        .name = "inline zig is refused: fallible param",
        .path = "./test/syntax/zig_fallible_param_error.doxa",
        .mode = .reject,
        .expect_error = "E7016",
        .expect_stderr = "zig_fallible_param_error.doxa:4:17: parameter type `DoxaError_X!i64` cannot cross between Doxa and Zig: only a result can fail",
    },
    .{
        .name = "inline zig is refused: small int return",
        .path = "./test/syntax/zig_small_int_return_error.doxa",
        .mode = .reject,
        .expect_error = "E7016",
        .expect_stderr = "zig_small_int_return_error.doxa:2:16: return type `i32` cannot cross between Doxa and Zig: use `i64`",
    },
    .{
        .name = "inline zig is refused: small float return",
        .path = "./test/syntax/zig_small_float_return_error.doxa",
        .mode = .reject,
        .expect_error = "E7016",
        .expect_stderr = "zig_small_float_return_error.doxa:2:16: return type `f32` cannot cross between Doxa and Zig: use `f64`",
    },
    .{
        .name = "inline zig is refused: optional return",
        .path = "./test/syntax/zig_optional_return_error.doxa",
        .mode = .reject,
        .expect_error = "E7016",
        .expect_stderr = "zig_optional_return_error.doxa:2:16: return type `?i64` cannot cross between Doxa and Zig",
    },
    .{
        .name = "inline zig is refused: inferred error return",
        .path = "./test/syntax/zig_inferred_error_return_error.doxa",
        .mode = .reject,
        .expect_error = "E7016",
        .expect_stderr = "zig_inferred_error_return_error.doxa:2:16: return type `!i64` cannot cross between Doxa and Zig: name its errors with a Doxa enum",
    },
    .{
        .name = "inline zig is refused: error set return",
        .path = "./test/syntax/zig_error_set_return_error.doxa",
        .mode = .reject,
        .expect_error = "E7016",
        .expect_stderr = "zig_error_set_return_error.doxa:2:16: return type `error{A}!i64` cannot cross between Doxa and Zig: name its errors with a Doxa enum",
    },
    .{
        .name = "inline zig is refused: nested error return",
        .path = "./test/syntax/zig_nested_error_return_error.doxa",
        .mode = .reject,
        .expect_error = "E7016",
        .expect_stderr = "zig_nested_error_return_error.doxa:5:16: return type `DoxaError_X!DoxaError_Y!i64` cannot cross between Doxa and Zig",
    },
    .{
        .name = "inline zig is refused: callconv",
        .path = "./test/syntax/zig_callconv_error.doxa",
        .mode = .reject,
        .expect_error = "E7016",
        .expect_stderr = "zig_callconv_error.doxa:2:16: an exported function cannot have `callconv`",
    },
    .{
        .name = "inline zig is refused: no body",
        .path = "./test/syntax/zig_no_body_error.doxa",
        .mode = .reject,
        .expect_error = "E7016",
        .expect_stderr = "zig_no_body_error.doxa:2:20: only an `extern fn` can have no body",
    },
    .{
        .name = "inline zig is refused: top level const",
        .path = "./test/syntax/zig_top_level_const_error.doxa",
        .mode = .reject,
        .expect_error = "E7016",
        .expect_stderr = "zig_top_level_const_error.doxa:2:11: a `zig` block's top level holds only functions",
    },
    .{
        .name = "inline zig is refused: top level struct",
        .path = "./test/syntax/zig_top_level_struct_error.doxa",
        .mode = .reject,
        .expect_error = "E7016",
        .expect_stderr = "zig_top_level_struct_error.doxa:2:9: a `zig` block's top level holds only functions",
    },
    .{
        .name = "inline zig is refused: empty",
        .path = "./test/syntax/zig_empty_error.doxa",
        .mode = .reject,
        .expect_error = "E7016",
        .expect_stderr = "zig_empty_error.doxa:1:8: a `zig` block cannot be empty",
    },
    .{
        .name = "inline zig is refused: enum names struct",
        .path = "./test/syntax/zig_enum_names_struct_error.doxa",
        .mode = .reject,
        .expect_error = "E8002",
        .expect_stderr = "zig_enum_names_struct_error.doxa:3:1: inline zig 'Z.f': `DoxaEnum_S` names a struct, not an enum",
    },
    .{
        .name = "inline zig is refused: error names struct",
        .path = "./test/syntax/zig_error_names_struct_error.doxa",
        .mode = .reject,
        .expect_error = "E8002",
        .expect_stderr = "zig_error_names_struct_error.doxa:3:1: inline zig 'Z.f': `DoxaError_S` names a struct, not an enum",
    },
    .{
        .name = "inline zig is refused: error is payload",
        .path = "./test/syntax/zig_error_is_payload_error.doxa",
        .mode = .reject,
        .expect_error = "E8002",
        .expect_stderr = "zig_error_is_payload_error.doxa:3:1: inline zig 'Z.f': its result and its error are both enum 'X'",
    },
    .{
        .name = "an unknown builtin is refused",
        .path = "./test/syntax/unknown_builtin_error.doxa",
        .mode = .reject,
        .expect_error = "E2001",
        .expect_stderr = "unknown_builtin_error.doxa:1:1: unknown internal method",
    },
    .{
        .name = "'in' outside each, exists and forall is refused",
        .path = "./test/syntax/in_operator_error.doxa",
        .mode = .reject,
        .expect_error = "E2001",
        .expect_stderr = "in_operator_error.doxa:4:18: 'in' is only used by 'each', 'exists' and 'forall'",
    },
    .{
        .name = "a lexing error in a placeholder is located in the file",
        .path = "./test/syntax/placeholder_lex_error_location.doxa",
        .mode = .reject,
        .expect_error = "E2001",
        .expect_stderr = "placeholder_lex_error_location.doxa:4:22: unexpected character",
    },
    .{
        .name = "a loop condition must be a tetra",
        .path = "./test/syntax/loop_condition_not_tetra_error.doxa",
        .mode = .reject,
        .expect_error = "E1017",
        .expect_stderr = "loop_condition_not_tetra_error.doxa:3:11: Condition must be tetra, got int",
    },
    .{
        .name = "an enum value has no fields",
        .path = "./test/syntax/enum_value_field_error.doxa",
        .mode = .reject,
        .expect_error = "E6011",
        .expect_stderr = "enum_value_field_error.doxa:5:14: A value of enum 'Num' has no field 'Underflow'",
    },
    .{
        .name = "@find in a string looks for a string",
        .path = "./test/syntax/find_string_needle_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "find_string_needle_error.doxa:2:27: @find in a string looks for a string, got int",
    },
    .{
        .name = "@find in an int[] does not truncate a float",
        .path = "./test/syntax/find_element_type_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "find_element_type_error.doxa:3:28: float is not assignable to type int",
    },
    .{
        .name = "arrays of two element types do not concatenate",
        .path = "./test/syntax/concat_element_type_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_errors = 8,
        .expect_stderr = "concat_element_type_error.doxa:13:6: Cannot use + operator between int[] and byte[]; an array's elements are not converted",
    },
    .{
        .name = "a concatenated literal's elements are checked against the array beside it",
        .path = "./test/syntax/concat_literal_element_error.doxa",
        .mode = .reject,
        .expect_error = "E1031",
        .expect_errors = 2,
        .expect_stderr = "concat_literal_element_error.doxa:6:18: byte value out of range (must be 0-255)",
    },
    .{
        .name = "an int[] value is not a float[]",
        .path = "./test/syntax/array_element_conversion_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "array_element_conversion_error.doxa:4:5: int[] is not assignable to type float[]; an array's elements are not converted",
    },
    .{
        .name = "an array of a group's member is not an array of the group",
        .path = "./test/syntax/array_group_element_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_errors = 6,
        .expect_stderr = "array_group_element_error.doxa:14:5: E[] is not assignable to type G[]; an array's elements are not converted",
    },
    .{
        .name = "an @assert after `then` checks its arguments",
        .path = "./test/syntax/assert_after_then_error.doxa",
        .mode = .reject,
        .expect_error = "E1017",
        .expect_errors = 3,
        .expect_stderr = "assert_after_then_error.doxa:2:27: @assert condition must be tetra, got int",
    },
    .{
        .name = "an @assert statement checks its condition and message",
        .path = "./test/syntax/assert_argument_types_error.doxa",
        .mode = .reject,
        .expect_error = "E1017",
        .expect_errors = 2,
        .expect_stderr = "assert_argument_types_error.doxa:1:9: @assert condition must be tetra, got string",
    },
    .{
        .name = "an array return must be the union's array member",
        .path = "./test/syntax/union_array_return_member_error.doxa",
        .mode = .reject,
        .expect_error = "E6015",
        .expect_errors = 3,
        .expect_stderr = "union_array_return_member_error.doxa:9:5: Return type int[] is not compatible with function's union return type (tetra[] | string)",
    },
    .{
        .name = "a variable initialized by a negative literal is not a literal",
        .path = "./test/syntax/negative_literal_variable_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "negative_literal_variable_error.doxa:4:5: int is not implicitly assignable to float; use @float() to widen",
    },
    .{
        .name = "a number pattern cannot match a tetra",
        .path = "./test/syntax/match_literal_pattern_type_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "match_literal_pattern_type_error.doxa:4:5: A number pattern cannot match a value of type tetra",
    },
    .{
        .name = "a string pattern cannot match an enum",
        .path = "./test/syntax/match_enum_literal_pattern_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "match_enum_literal_pattern_error.doxa:4:5: A string pattern cannot match a value of type Color",
    },
    .{
        .name = "@int of a tetra is refused before code generation",
        .path = "./test/syntax/conversion_of_tetra_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "conversion_of_tetra_error.doxa:3:19: @int converts an int, float, byte or string, got tetra",
    },
    .{
        .name = "@int of a union must narrow it first",
        .path = "./test/syntax/conversion_of_union_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "conversion_of_union_error.doxa:4:19: @int converts an int, float, byte or string, got int | string; narrow it with 'match' or 'as' first",
    },
    .{
        .name = "@int of a narrowed union reads the member",
        .path = "./test/syntax/conversion_of_narrowed_union.doxa",
        .mode = .peek,
        .expected_peek = &[_]peek_result{
            .{ .type = "int", .value = "12" },
        },
    },
    .{
        .name = "a quantifier condition must be tetra, named by its keyword",
        .path = "./test/syntax/quantifier_condition_not_tetra_error.doxa",
        .mode = .reject,
        .expect_error = "E1017",
        .expect_stderr = "quantifier_condition_not_tetra_error.doxa:2:10: 'forall' condition must be tetra, got int",
    },
    .{
        .name = "an undefined name in a quantifier condition is its only error",
        .path = "./test/syntax/quantifier_undefined_condition_error.doxa",
        .mode = .reject,
        .expect_error = "E1001",
        .expect_stderr = "quantifier_undefined_condition_error.doxa:2:36: Undefined variable 'missing'",
    },
    .{
        .name = "an empty group is refused at its name",
        .path = "./test/syntax/group_empty_error.doxa",
        .mode = .reject,
        .expect_error = "E2006",
        .expect_stderr = "group_empty_error.doxa:1:14: Group 'Palette' must have at least one member",
    },
    .{
        .name = "a group cycle is refused at the member that closes it",
        .path = "./test/syntax/group_cycle_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_errors = 2,
        .expect_stderr = "group_cycle_error.doxa:6:5: Cycle detected in group: 'A' includes itself transitively",
    },
    .{
        .name = "an empty group used as a member is refused once, at its name",
        .path = "./test/syntax/group_empty_member_error.doxa",
        .mode = .reject,
        .expect_error = "E2006",
        .expect_stderr = "group_empty_member_error.doxa:1:7: Group 'E' must have at least one member",
    },
    .{
        .name = "an unknown variant under a comparison is refused",
        .path = "./test/syntax/enum_unknown_variant_nested_error.doxa",
        .mode = .reject,
        .expect_error = "E1001",
        .expect_stderr = "enum_unknown_variant_nested_error.doxa:5:19: Unknown enum variant 'um' for enum 'Num'",
    },
    .{
        .name = "a parse error is described in words",
        .path = "./test/syntax/parse_error_wording.doxa",
        .mode = .reject,
        .expect_error = "E2001",
        .expect_stderr = "parse_error_wording.doxa:4:1: expected right operand; found the end of the line",
    },
    .{
        .name = "@push on an array field with a length",
        .path = "./test/syntax/field_push_error.doxa",
        .mode = .reject,
        .expect_error = "E6018",
        .expect_stderr = "fixed-size arrays cannot be used with @push",
    },
    .{
        .name = "@pop on an array field with a length",
        .path = "./test/syntax/field_pop_error.doxa",
        .mode = .reject,
        .expect_error = "E6018",
        .expect_stderr = "fixed-size arrays cannot be used with @pop",
    },
    .{
        .name = "@push on a copy of an array field with a length",
        .path = "./test/syntax/field_copy_push_error.doxa",
        .mode = .reject,
        .expect_error = "E6018",
        .expect_stderr = "fixed-size arrays cannot be used with @push",
    },
    .{
        .name = "@push on a row of an array field with a length",
        .path = "./test/syntax/field_row_push_error.doxa",
        .mode = .reject,
        .expect_error = "E6018",
        .expect_stderr = "fixed-size arrays cannot be used with @push",
    },
    .{
        .name = "an array field takes no more elements than its length",
        .path = "./test/syntax/field_literal_too_long_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "Array length mismatch: expected 3, got 4",
    },
    .{
        .name = "a short literal needs a default for the rest",
        .path = "./test/syntax/literal_no_default_error.doxa",
        .mode = .reject,
        .expect_error = "E1030",
        .expect_stderr = "array literal gives 1 of 3 elements, and enum E has no default value for the rest",
    },
    .{
        .name = "a struct cannot hold an array of itself with a length",
        .path = "./test/syntax/self_fixed_array_struct.doxa",
        .mode = .reject,
        .expect_error = "E2034",
        .expect_stderr = "struct 'N' holds itself through 'kids', an array with a length",
    },
    .{
        .name = "a struct holding an enum array with a length needs an initializer (B8)",
        .path = "./test/syntax/uninitialized_enum_array_field_error.doxa",
        .mode = .reject,
        .expect_error = "E1030",
        .expect_stderr = "'p' must be initialized: enum E has no default value",
    },
    .{
        .name = "a field's array length must be a constant",
        .path = "./test/syntax/field_length_not_constant_error.doxa",
        .mode = .reject,
        .expect_error = "E6001",
        .expect_stderr = "array size must be a compile-time constant integer",
    },
    .{
        .name = "a struct holding an enum needs an initializer (B1)",
        .path = "./test/syntax/uninitialized_struct_field_error.doxa",
        .mode = .reject,
        .expect_error = "E1030",
        .expect_stderr = "uninitialized_struct_field_error.doxa:7:5: 'p' must be initialized: enum Color has no default value",
    },
    .{
        .name = "a fixed array of an enum needs an initializer (B8)",
        .path = "./test/syntax/uninitialized_fixed_enum_error.doxa",
        .mode = .reject,
        .expect_error = "E1030",
        .expect_stderr = "'a' must be initialized: enum E has no default value",
    },
    .{
        .name = "a fixed array of a group is not filled by [] (B8)",
        .path = "./test/syntax/uninitialized_fixed_group_error.doxa",
        .mode = .reject,
        .expect_error = "E1030",
        .expect_stderr = "array literal gives 0 of 3 elements, and group G has no default value for the rest",
    },
    .{
        .name = "a union whose first type has no default needs an initializer",
        .path = "./test/syntax/uninitialized_union_error.doxa",
        .mode = .reject,
        .expect_error = "E1030",
        .expect_stderr = "'u' must be initialized: enum E has no default value",
    },
    .{
        .name = "a struct cannot be the first type of its own union field",
        .path = "./test/syntax/self_first_union_struct.doxa",
        .mode = .reject,
        .expect_error = "E2034",
        .expect_stderr = "struct 'N' holds itself through 'next', whose first type is 'N'",
    },
    .{
        .name = "two structs cannot each be first in the other's union field",
        .path = "./test/syntax/self_first_union_mutual.doxa",
        .mode = .reject,
        .expect_error = "E2034",
        .expect_stderr = "struct 'B' holds itself through 'a', whose first type is 'A'",
    },
    .{
        .name = "a group declaration needs an initializer (B2)",
        .path = "./test/syntax/uninitialized_group_error.doxa",
        .mode = .reject,
        .expect_error = "E1030",
        .expect_stderr = "'g' must be initialized: group G has no default value",
    },
    .{
        .name = "an enum declaration needs an initializer",
        .path = "./test/syntax/uninitialized_enum_error.doxa",
        .mode = .reject,
        .expect_error = "E1030",
        .expect_stderr = "'c' must be initialized: enum Color has no default value",
    },
    .{
        .name = "a function is not a value: var (B3)",
        .path = "./test/syntax/function_value_var_error.doxa",
        .mode = .reject,
        .expect_error = "E5017",
        .expect_stderr = "function_value_var_error.doxa:3:10: Function 'f' is not a value",
    },
    .{
        .name = "a function is not a value: interpolation (B3)",
        .path = "./test/syntax/function_value_print_error.doxa",
        .mode = .reject,
        .expect_error = "E5017",
        .expect_stderr = "Function 'f' is not a value",
    },
    .{
        .name = "a function is not a value: argument (B3)",
        .path = "./test/syntax/function_value_argument_error.doxa",
        .mode = .reject,
        .expect_error = "E5017",
        .expect_stderr = "function_value_argument_error.doxa:3:16: Function 'f' is not a value",
    },
    .{
        .name = "a function is not a value: array element (B3)",
        .path = "./test/syntax/function_value_element_error.doxa",
        .mode = .reject,
        .expect_error = "E5017",
        .expect_stderr = "function_value_element_error.doxa:2:14: Function 'f' is not a value",
    },
    .{
        .name = "a function is not a value: condition (B3)",
        .path = "./test/syntax/function_value_condition_error.doxa",
        .mode = .reject,
        .expect_error = "E5017",
        .expect_stderr = "function_value_condition_error.doxa:3:4: Function 'ready' is not a value",
    },
    .{
        .name = "syntax error",
        .path = "./test/syntax/equals_for_assign.doxa",
        .mode = .reject,
        .expect_error = "E2004",
        .expect_stderr = "equals sign '=' is not used for variable declarations",
    },
    .{
        .name = "a declaration ends at its expression",
        .path = "./test/syntax/declaration_trailing_token.doxa",
        .mode = .reject,
        .expect_error = "E2023",
        .expect_stderr = "Expected the end of the declaration, found '6'",
    },
    .{
        .name = "a statement ends at its expression",
        .path = "./test/syntax/statement_trailing_token.doxa",
        .mode = .reject,
        .expect_error = "E2023",
        .expect_stderr = "Expected the end of the statement, found '3'",
    },
    .{
        .name = "a placeholder ends at its expression: 7F",
        .path = "./test/syntax/placeholder_trailing_1.doxa",
        .mode = .reject,
        .expect_error = "E2023",
        .expect_stderr = "Expected the end of the interpolated expression, found 'F'",
    },
    .{
        .name = "a placeholder ends at its expression: x y",
        .path = "./test/syntax/placeholder_trailing_2.doxa",
        .mode = .reject,
        .expect_error = "E2023",
        .expect_stderr = "Expected the end of the interpolated expression, found 'y'",
    },
    .{
        .name = "a placeholder ends at its expression: x 99",
        .path = "./test/syntax/placeholder_trailing_3.doxa",
        .mode = .reject,
        .expect_error = "E2023",
        .expect_stderr = "Expected the end of the interpolated expression, found '99'",
    },
    .{
        .name = "a placeholder ends at its expression: 1 + 1 2",
        .path = "./test/syntax/placeholder_trailing_4.doxa",
        .mode = .reject,
        .expect_error = "E2023",
        .expect_stderr = "Expected the end of the interpolated expression, found '2'",
    },
    .{
        .name = "'pub' before a declaration says to write 'public'",
        .path = "./test/syntax/pub_function_error.doxa",
        .mode = .reject,
        .expect_error = "E2001",
        .expect_stderr = "'pub' is not a modifier; write 'public'",
    },
    .{
        .name = "'pub' before a field says to write 'public'",
        .path = "./test/syntax/pub_field_error.doxa",
        .mode = .reject,
        .expect_error = "E2001",
        .expect_stderr = "'pub' is not a modifier; write 'public'",
    },
    .{
        .name = "a keyword cannot name a parameter",
        .path = "./test/syntax/keyword_parameter_name.doxa",
        .mode = .reject,
        .expect_error = "E2032",
        .expect_stderr = "'at' is a keyword, so it cannot name a parameter",
    },
    .{
        .name = "a keyword cannot name a function",
        .path = "./test/syntax/keyword_function_name.doxa",
        .mode = .reject,
        .expect_error = "E2032",
        .expect_stderr = "'to' is a keyword, so it cannot name a function",
    },
    .{
        .name = "'zig' cannot name a function",
        .path = "./test/syntax/keyword_zig_function_name.doxa",
        .mode = .reject,
        .expect_error = "E2032",
        .expect_stderr = "'zig' is a keyword, so it cannot name a function",
    },
    .{
        .name = "'zig' cannot name a parameter",
        .path = "./test/syntax/keyword_zig_parameter_name.doxa",
        .mode = .reject,
        .expect_error = "E2032",
        .expect_stderr = "'zig' is a keyword, so it cannot name a parameter",
    },
    .{
        .name = "'zig' cannot name a variable",
        .path = "./test/syntax/keyword_zig_variable_name.doxa",
        .mode = .reject,
        .expect_error = "E2032",
        .expect_stderr = "'zig' is a keyword, so it cannot name a variable",
    },
    .{
        .name = "'zig' cannot name a field",
        .path = "./test/syntax/keyword_zig_field_name.doxa",
        .mode = .reject,
        .expect_error = "E2032",
        .expect_stderr = "'zig' is a keyword, so it cannot name a field",
    },
    .{
        .name = "a newline ends a match expression arm",
        .path = "./test/syntax/match_newline_arms.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "five" },
            .{ .value = "3" },
            .{ .value = "else" },
        },
    },
    .{
        .name = "a stray token in a function body is an error, not a hang",
        .path = "./test/syntax/stray_token_function_body.doxa",
        .mode = .reject,
        .expect_error = "E2006",
        .expect_stderr = "Expected a statement, found 'entry'",
    },
    .{
        .name = "a stray token in a block body is an error, not a hang",
        .path = "./test/syntax/stray_token_block_body.doxa",
        .mode = .reject,
        .expect_error = "E2006",
        .expect_stderr = "Expected a statement, found 'entry'",
    },
    .{
        .name = "a stray token in a loop body is an error, not a hang",
        .path = "./test/syntax/stray_token_loop_body.doxa",
        .mode = .reject,
        .expect_error = "E2006",
        .expect_stderr = "Expected a statement, found 'entry'",
    },
    .{
        .name = "a stray token in a method body is an error, not a hang",
        .path = "./test/syntax/stray_token_method_body.doxa",
        .mode = .reject,
        .expect_error = "E2006",
        .expect_stderr = "Expected a statement, found 'entry'",
    },
    .{
        .name = "a local const array cannot be pushed to",
        .path = "./test/syntax/const_local_array_push_error.doxa",
        .mode = .reject,
        .expect_error = "E1015",
        .expect_stderr = "Cannot change immutable variable 'a' with @push",
    },
    .{
        .name = "a const string cannot be pushed to",
        .path = "./test/syntax/const_string_push_error.doxa",
        .mode = .reject,
        .expect_error = "E1015",
        .expect_stderr = "Cannot change immutable variable 's' with @push",
    },
    .{
        .name = "parentheses preserve string immutability",
        .path = "./test/syntax/const_grouped_string_push_error.doxa",
        .mode = .reject,
        .expect_error = "E1015",
        .expect_stderr = "Cannot change immutable variable 's' with @push",
    },
    .{
        .name = "every path of a returning function returns",
        .path = "./test/syntax/missing_return_path.doxa",
        .mode = .reject,
        .expect_error = "E5011",
        .expect_stderr = "a path reaches the end of its body",
    },
    .{
        .name = "an enum match is exhaustive",
        .path = "./test/syntax/non_exhaustive_enum_match.doxa",
        .mode = .reject,
        .expect_error = "E1033",
        .expect_stderr = "Match on enum 'C' is not exhaustive: 'D' not covered",
    },
    .{
        .name = "a union match whose value is used is exhaustive",
        .path = "./test/syntax/non_exhaustive_union_match_value.doxa",
        .mode = .reject,
        .expect_error = "E1033",
        .expect_stderr = "float is not covered, and the match's value is used",
    },
    .{
        .name = "a program has one entry function",
        .path = "./test/syntax/two_entry_functions.doxa",
        .mode = .reject,
        .expect_error = "E2033",
        .expect_stderr = "a program has one entry function, and line 2 already marks one",
    },
    .{
        .name = "an entry function takes no parameters",
        .path = "./test/syntax/entry_params_error.doxa",
        .mode = .reject,
        .expect_error = "E5010",
        .expect_errors = 1,
        .expect_stderr = "entry_params_error.doxa:2:22: entry function 'first' cannot take parameters",
    },
    .{
        .name = "a public entry function takes no ^ parameter",
        .path = "./test/syntax/entry_alias_param_error.doxa",
        .mode = .reject,
        .expect_error = "E5010",
        .expect_errors = 1,
        .expect_stderr = "entry_alias_param_error.doxa:2:30: entry function 'first' cannot take parameters",
    },
    .{
        .name = "an entry function takes no parameter with a default",
        .path = "./test/syntax/entry_default_param_error.doxa",
        .mode = .reject,
        .expect_error = "E5010",
        .expect_errors = 1,
        .expect_stderr = "entry_default_param_error.doxa:3:22: entry function 'first' cannot take parameters",
    },
    .{
        .name = "an imported file's entry function takes no parameters",
        .path = "./test/syntax/entry_params_import_error.doxa",
        .mode = .reject,
        .expect_error = "E5010",
        .expect_errors = 1,
        .expect_stderr = "entry_params_module.doxa:3:22: entry function 'start' cannot take parameters",
    },
    .{
        .name = "one value is lent to one ^ parameter at a time",
        .path = "./test/syntax/alias_lent_twice.doxa",
        .mode = .reject,
        .expect_error = "E3006",
        .expect_stderr = "this call already lends 'z' to a ^ parameter",
    },
    .{
        .name = "a method's receiver, or an element of it, is not lent to its ^ parameter",
        .path = "./test/syntax/method_alias_receiver_error.doxa",
        .mode = .reject,
        .expect_error = "E3006",
        .expect_errors = 5,
        .expect_stderr = "this lends 'h' to a method called on 'h.peer'",
    },
    .{
        .name = "a method's ^ parameter names its type",
        .path = "./test/syntax/method_alias_param_type_error.doxa",
        .mode = .reject,
        .expect_error = "E1027",
        .expect_errors = 1,
        .expect_stderr = "method_alias_param_type_error.doxa:4:24: Alias parameter 'x' requires an explicit type annotation",
    },
    .{
        .name = "a struct cannot hold itself by value",
        .path = "./test/syntax/self_containing_struct.doxa",
        .mode = .reject,
        .expect_error = "E2034",
        .expect_stderr = "struct 'N' holds itself through 'next'",
    },
    .{
        .name = "returning paths, covering matches and reachable structs compile",
        .path = "./test/syntax/control_paths_compile.doxa",
        .expected_print = answers.expected_control_paths_compile_results[0..],
    },
    .{
        .name = "a struct field narrows in place through as and match",
        .path = "./test/syntax/field_narrowing.doxa",
        .expected_print = answers.expected_field_narrowing_results[0..],
    },
    .{
        .name = "a method body may hold blank lines",
        .path = "./test/syntax/method_body_blank_lines.doxa",
        .expected_print = answers.expected_method_body_blank_lines_results[0..],
    },
    .{
        .name = "a failed @pack is one error, not also a nothing return",
        .path = "./test/syntax/pack_error_return.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "int[] is not assignable to type byte[]; an array's elements are not converted",
    },
    .{
        .name = "a failed comparison is one error, not also a nothing argument",
        .path = "./test/syntax/nothing_compare_argument.doxa",
        .mode = .reject,
        .expect_error = "E1016",
        .expect_stderr = "Cannot compare int | nothing with nothing using ==; narrow it with 'as' or match first",
    },
    .{
        .name = "a group without nothing is never narrowed to nothing",
        .path = "./test/syntax/group_as_nothing.doxa",
        .mode = .reject,
        .expect_error = "E1014",
        .expect_stderr = "'nothing' is not a member of group 'Err', so a value of the group never holds one",
    },
    .{
        .name = "an unclosed placeholder says how to write a brace",
        .path = "./test/syntax/unclosed_placeholder.doxa",
        .mode = .reject,
        .expect_error = "E2001",
        .expect_stderr = "a placeholder's '{' is never closed on its line; write",
    },
    .{
        .name = "syntax error in imported module",
        .path = "./test/misc/module_syntax_error.doxa",
        .mode = .reject,
        .expect_error = "E2001",
        .expect_stderr = "expected an expression",
    },
    .{
        .name = "by-value: a method on a struct parameter leaves the caller (B008)",
        .path = "./test/misc/by_value/b008_method.doxa",
        .expected_print = answers.expected_by_value_b008_method_results[0..],
    },
    .{
        .name = "by-value: a method on an element or nested field leaves the caller (B008)",
        .path = "./test/misc/by_value/b008_nested.doxa",
        .expected_print = answers.expected_by_value_b008_nested_results[0..],
    },
    .{
        .name = "by-value: a parameter the call changes another way is still its own (B080)",
        .path = "./test/misc/by_value/b080_shared_writes.doxa",
        .expected_print = answers.expected_by_value_b080_results[0..],
        .pipelines = memory_pipelines,
    },
    .{
        .name = "by-value: each in ^ of a parameter leaves the caller (B039)",
        .path = "./test/misc/by_value/b039_each_borrow.doxa",
        .expected_print = answers.expected_by_value_b039_results[0..],
    },
    .{
        .name = "by-value: no write route through a parameter reaches the caller",
        .path = "./test/misc/by_value/write_routes.doxa",
        .expected_print = answers.expected_by_value_write_routes_results[0..],
    },
    .{
        .name = "by-value: lending a parameter to another file's ^ parameter",
        .path = "./test/misc/by_value/cross_module.doxa",
        .expected_print = answers.expected_by_value_cross_module_results[0..],
    },
    .{
        .name = "by-value: read-only parameters bind the caller's value",
        .path = "./test/misc/by_value/read_only.doxa",
        .expected_print = answers.expected_by_value_read_only_results[0..],
    },
    .{
        .name = "alias argument on by-value parameter",
        .path = "./test/misc/alias_argument_not_needed.doxa",
        .mode = .reject,
        .expect_error = "E1028",
        .expect_stderr = "does not require an alias argument",
    },
    .{
        .name = "alias argument on specifically imported by-value parameter",
        .path = "./test/misc/alias_specific_import.doxa",
        .mode = .reject,
        .expect_error = "E1028",
        .expect_stderr = "does not require an alias argument",
    },
    .{
        .name = "undefined variable",
        .path = "./test/misc/error_test.doxa",
        .mode = .reject,
        .expect_error = "E1001",
        .expect_stderr = "Undefined variable",
    },
    .{
        .name = "const seeded from a const reference stays immutable",
        .path = "./test/syntax/const_reassign_error.doxa",
        .mode = .reject,
        .expect_error = "E1015",
        .expect_stderr = "Cannot assign to immutable variable",
        // Two stores, each to an immutable binding.
        .expect_errors = 2,
    },
    .{
        .name = "method call with too few arguments",
        .path = "./test/misc/method_too_few_args.doxa",
        .mode = .reject,
        .expect_error = "E5006",
        .expect_stderr = "Too few arguments: expected 2, got 1",
    },
    .{
        .name = "method call argument type mismatch",
        .path = "./test/misc/method_argument_type_mismatch.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "string is not assignable to type Coord",
    },
    .{
        .name = "unknown method on a struct-initialised local",
        .path = "./test/misc/unknown_method_on_copied_struct.doxa",
        .mode = .reject,
        .expect_error = "E1012",
        .expect_stderr = "Unknown method 'nope' on struct 'Counter'",
    },
    .{
        .name = "undefined variable suggestion",
        .path = "./test/misc/undefined_variable_suggestion.doxa",
        .mode = .reject,
        .expect_error = "E1020",
        .expect_stderr = "Did you mean 'total'?",
    },
    .{
        .name = "private field read outside this",
        .path = "./test/syntax/private_field_access_error.doxa",
        .mode = .reject,
        .expect_error = "E6016",
        .expect_stderr = "Cannot access private field 'balance' of struct 'Account'",
    },
    .{
        .name = "private method call outside the struct",
        .path = "./test/syntax/private_method_call_error.doxa",
        .mode = .reject,
        .expect_error = "E6016",
        .expect_stderr = "Cannot call private method 'reset' of struct 'Counter' outside the struct",
    },
    .{
        .name = "private field set by a literal outside the struct",
        .path = "./test/syntax/private_literal_field_error.doxa",
        .mode = .reject,
        .expect_error = "E6016",
        .expect_stderr = "Cannot set private field 'secret' of struct 'Token' outside the struct",
    },
    .{
        .name = "this in a struct function",
        .path = "./test/syntax/this_in_function_error.doxa",
        .mode = .reject,
        .expect_error = "E2030",
        .expect_stderr = "`this` is only available inside a method",
    },
    .{
        .name = "return value without returns",
        .path = "./test/syntax/return_without_returns_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "'half' declares no `returns`, so it cannot return a value",
    },
    .{
        .name = "nested return value of the wrong type",
        .path = "./test/syntax/nested_return_type_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "nested_return_type_error.doxa:5:9: string is not assignable to type int",
    },
    .{
        .name = "an inner block may not reuse an enclosing local's name",
        .path = "./test/syntax/shadow_local_error.doxa",
        .mode = .reject,
        .expect_error = "E1035",
        .expect_stderr = "shadow_local_error.doxa:5:13: 'x' is already declared where this declaration is visible",
    },
    .{
        .name = "a local may not reuse a parameter's name",
        .path = "./test/syntax/shadow_parameter_error.doxa",
        .mode = .reject,
        .expect_error = "E1035",
        .expect_stderr = "shadow_parameter_error.doxa:4:13: 'n' is already declared where this declaration is visible",
    },
    .{
        .name = "a loop variable may not reuse a global's name",
        .path = "./test/syntax/shadow_loop_variable_error.doxa",
        .mode = .reject,
        .expect_error = "E1035",
        .expect_stderr = "shadow_loop_variable_error.doxa:5:10: 'c' is already declared where this declaration is visible",
    },
    .{
        .name = "a parameter may not reuse a top-level name declared later",
        .path = "./test/syntax/shadow_later_global_error.doxa",
        .mode = .reject,
        .expect_error = "E1035",
        .expect_stderr = "shadow_later_global_error.doxa:3:16: 'b' is already declared where this declaration is visible",
    },
    .{
        .name = "a destructured field may not reuse a visible name",
        .path = "./test/syntax/shadow_destructure_error.doxa",
        .mode = .reject,
        .expect_error = "E1035",
        .expect_stderr = "shadow_destructure_error.doxa:11:17: 'x' is already declared where this declaration is visible",
    },
    .{
        .name = "a repeated parameter is reported at the repeat",
        .path = "./test/syntax/duplicate_parameter_error.doxa",
        .mode = .reject,
        .expect_error = "E1002",
        .expect_errors = 1,
        .expect_stderr = "duplicate_parameter_error.doxa:2:22: Duplicate parameter name 'a' in function 'g'",
    },
    .{
        .name = "a scope may not declare a local twice",
        .path = "./test/syntax/redeclare_local_error.doxa",
        .mode = .reject,
        .expect_error = "E1002",
        .expect_stderr = "redeclare_local_error.doxa:4:9: Duplicate variable name 'n' in current scope",
    },
    .{
        .name = "a loop body may not declare a local twice with one type",
        .path = "./test/syntax/redeclare_local_same_type_error.doxa",
        .mode = .reject,
        .expect_error = "E1002",
        .expect_stderr = "redeclare_local_same_type_error.doxa:5:15: Duplicate variable name 'y' in current scope",
    },
    .{
        .name = "a function body may not redeclare its parameter",
        .path = "./test/syntax/redeclare_parameter_error.doxa",
        .mode = .reject,
        .expect_error = "E1002",
        .expect_stderr = "redeclare_parameter_error.doxa:5:9: Duplicate variable name 'n' in current scope",
    },
    .{
        .name = "a pattern may not bind a field twice",
        .path = "./test/syntax/redeclare_destructure_error.doxa",
        .mode = .reject,
        .expect_error = "E1002",
        .expect_stderr = "redeclare_destructure_error.doxa:11:20: Duplicate variable name 'x' in current scope",
    },
    .{
        .name = "a struct method may not share a field's name",
        .path = "./test/syntax/struct_method_field_clash_error.doxa",
        .mode = .reject,
        .expect_error = "E1002",
        .expect_stderr = "struct_method_field_clash_error.doxa:5:19: struct 'Counter' already has a member named 'count'",
    },
    .{
        .name = "struct methods are not overloaded",
        .path = "./test/syntax/struct_duplicate_method_error.doxa",
        .mode = .reject,
        .expect_error = "E1002",
        .expect_stderr = "struct_duplicate_method_error.doxa:10:19: struct 'Pair' already has a member named 'sum'",
        // TODO(declaration poison): a call through the duplicate member is
        // also checked against it (plan/front-end-invariants.md Step 4).
        .expect_errors = 2,
    },
    .{
        .name = "two struct fields may not share a name",
        .path = "./test/syntax/struct_duplicate_field_error.doxa",
        .mode = .reject,
        .expect_error = "E1002",
        .expect_stderr = "struct_duplicate_field_error.doxa:4:12: struct 'Point' already has a member named 'x'",
        // TODO(declaration poison): a literal of the struct is also checked
        // against the duplicate (plan/front-end-invariants.md Step 4).
        .expect_errors = 2,
    },
    .{
        .name = "a member-preserving union alias parameter accepts one member's storage",
        .path = "./test/misc/alias_member_loan.doxa",
        .mode = .peek,
        .expected_peek = &[_]peek_result{
            .{ .type = "string", .value = "\"hi!\"" },
            .{ .type = "int", .value = "42" },
            .{ .type = ">int | string", .value = "0" },
        },
    },
    .{
        .name = "a union alias parameter that changes member rejects one member's storage",
        .path = "./test/syntax/alias_member_change_error.doxa",
        .mode = .reject,
        .expect_error = "E1025",
        .expect_stderr = "alias_member_change_error.doxa:8:8: An alias argument lends its storage",
    },
    .{
        .name = "lending a union alias parameter on to one that changes member changes it",
        .path = "./test/syntax/alias_member_change_relay_error.doxa",
        .mode = .reject,
        .expect_error = "E1025",
        .expect_stderr = "alias_member_change_relay_error.doxa:12:8: An alias argument lends its storage",
    },
    .{
        .name = "narrowing a union alias parameter to a smaller union does not pin its member",
        .path = "./test/syntax/alias_member_subunion_error.doxa",
        .mode = .reject,
        .expect_error = "E1025",
        .expect_stderr = "alias_member_subunion_error.doxa:12:9: An alias argument lends its storage",
    },
    .{
        .name = "a var cannot hold a function to call through (B081)",
        .path = "./test/syntax/alias_member_function_value_error.doxa",
        .mode = .reject,
        .expect_error = "E5017",
        .expect_stderr = "alias_member_function_value_error.doxa:10:10: Function 'exclaim' is not a value",
    },
    .{
        .name = "two fixed lengths that differ cannot be lent (B082)",
        .path = "./test/syntax/alias_fixed_length_error.doxa",
        .mode = .reject,
        .expect_error = "E1025",
        .expect_stderr = "alias_fixed_length_error.doxa:6:7: An alias argument lends its storage, so its type must be exactly the parameter's: int[2][2] is not int[3][2]",
    },
    .{
        .name = "a diagnostic spells an array type as the program does (B083)",
        .path = "./test/syntax/array_type_spelling_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "array_type_spelling_error.doxa:3:1: int[3][2] is not assignable to type string",
    },
    .{
        .name = "a builtin cannot reach an un-narrowed union alias parameter",
        .path = "./test/syntax/alias_union_builtin_error.doxa",
        .mode = .reject,
        .expect_error = "E6001",
        .expect_stderr = "alias_union_builtin_error.doxa:3:11: @push requires array or string, got string | int[]",
    },
    .{
        .name = "an empty array literal takes its element type from its context",
        .path = "./test/misc/empty_literal_context.doxa",
        .mode = .peek,
        .expected_peek = &[_]peek_result{
            .{ .type = "int[][]", .value = "[[], [1]]" },
            .{ .type = "int[][][]", .value = "[[[]], [[2]]]" },
            .{ .type = "int", .value = "0" },
            .{ .type = "string", .value = "\"\"" },
        },
    },
    .{
        .name = "a nested empty array literal with no context is rejected",
        .path = "./test/syntax/nested_empty_array_error.doxa",
        .mode = .reject,
        .expect_error = "E6019",
        .expect_stderr = "nested_empty_array_error.doxa:2:1: cannot infer element type of empty array literal",
    },
    .{
        .name = "an array literal of a group's members is typed by its context",
        .path = "./test/misc/group_array_literal.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "io parse" },
            .{ .value = "parse io 2" },
            .{ .value = "parse 2 parse parse" },
        },
    },
    .{
        .name = "an initializer the compiler cannot know is not a constant",
        .path = "./test/syntax/constant_unknown_operands.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "7 233 100" },
        },
    },
    .{
        .name = "constant expressions fold with the program's arithmetic",
        .path = "./test/syntax/constant_expressions.doxa",
        .expected_print = &[_]print_result{
            .{ .value = "-4 -1 1024 6" },
            .{ .value = "0x2C" },
            .{ .value = "true true both" },
        },
    },
    .{
        .name = "an int overflow in a constant expression is rejected",
        .path = "./test/syntax/constant_overflow_error.doxa",
        .mode = .reject,
        .expect_error = "E1024",
        .expect_stderr = "constant_overflow_error.doxa:2:14: integer overflow in a constant expression",
    },
    .{
        .name = "a byte overflow in a constant expression is rejected",
        .path = "./test/syntax/byte_constant_overflow_error.doxa",
        .mode = .reject,
        .expect_error = "E1024",
        .expect_stderr = "byte_constant_overflow_error.doxa:2:14: integer overflow in a constant expression",
    },
    .{
        .name = "a wrapping operator on floats is rejected",
        .path = "./test/syntax/wrap_float_error.doxa",
        .mode = .reject,
        .expect_error = "E1006",
        .expect_stderr = "Wrapping +% requires integer or byte operands",
    },
    .{
        .name = "a division by a constant zero is rejected",
        .path = "./test/syntax/constant_division_by_zero_error.doxa",
        .mode = .reject,
        .expect_error = "E1036",
        .expect_stderr = "constant_division_by_zero_error.doxa:4:14: division by zero in a constant expression",
    },
    .{
        .name = "a constant @int of a float with no int value is rejected",
        .path = "./test/syntax/constant_int_conversion_error.doxa",
        .mode = .reject,
        .expect_error = "E1032",
        .expect_stderr = "@int of a float with no int value",
    },
    .{
        .name = "a constant conversion of text that names no number is rejected",
        .path = "./test/syntax/constant_unparsable_error.doxa",
        .mode = .reject,
        .expect_error = "E1037",
        .expect_stderr = "constant_unparsable_error.doxa:2:14: the text names no number",
    },
    .{
        .name = "a conversion of text that names no number traps",
        .path = "./test/syntax/unparsable_conversion_trap.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "Not a valid int at unparsable_conversion_trap.doxa:6:14: \"abc1\"",
    },
    .{
        .name = "an array inferred from int literals is an int[], which @pack rejects",
        .path = "./test/syntax/pack_inferred_int_array_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "pack_inferred_int_array_error.doxa:2:18: int[] is not assignable to type byte[]",
    },
    .{
        .name = "a byte literal must fit a byte",
        .path = "./test/syntax/byte_literal_range_error.doxa",
        .mode = .reject,
        .expect_error = "E1031",
        .expect_stderr = "byte value out of range (must be 0-255)",
    },
    .{
        .name = "nesting one level past the limit is rejected",
        .path = "./test/syntax/nesting_too_deep_error.doxa",
        .mode = .reject,
        .expect_error = "E2031",
        .expect_stderr = "nesting_too_deep_error.doxa:3:268: Nesting depth exceeds 256",
    },
    .{
        .name = "a function declared inside a body is rejected",
        .path = "./test/syntax/nested_function_error.doxa",
        .mode = .reject,
        .expect_error = "E2029",
        .expect_stderr = "nested_function_error.doxa:7:14: Function 'helper' must be declared at file scope",
    },
    .{
        .name = "two imports of one symbol name bind it twice",
        .path = "./test/syntax/duplicate_import_error.doxa",
        .mode = .reject,
        .expect_error = "E1002",
        .expect_stderr = "duplicate_import_error.doxa:4:8: Duplicate binding name 'collide'",
    },
    .{
        .name = "a top-level declaration may not reuse an imported name",
        .path = "./test/syntax/import_declaration_clash_error.doxa",
        .mode = .reject,
        .expect_error = "E1002",
        .expect_stderr = "import_declaration_clash_error.doxa:4:10: Duplicate binding name 'collide'",
    },
    .{
        .name = "two module aliases may not share a name",
        .path = "./test/syntax/duplicate_module_alias_error.doxa",
        .mode = .reject,
        .expect_error = "E1002",
        .expect_stderr = "duplicate_module_alias_error.doxa:3:8: Duplicate binding name 'm'",
    },
    .{
        .name = "imported function returns the wrong type",
        .path = "./test/syntax/imported_return_type_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "bad_return_mod.doxa:2:5: string is not assignable to type int",
    },
    .{
        .name = "enum variant shorthand without a context",
        .path = "./test/syntax/enum_variant_without_context_error.doxa",
        .mode = .reject,
        .expect_error = "E2025",
        .expect_stderr = "enum_variant_without_context_error.doxa:6:13: '.Fail' needs its enum from context",
    },
    .{
        .name = "enum variant shorthand its enum does not declare",
        .path = "./test/syntax/enum_variant_undeclared_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "'Status' has no variant 'Nope'",
    },
    .{
        .name = "a missing namespace member names the module by its stable key",
        .path = "./test/syntax/namespace_member_missing_error.doxa",
        .mode = .reject,
        .expect_error = "E6009",
        .expect_stderr = "'std//std.doxa' has no public declaration 'nope'",
    },
    .{
        .name = "a built-in type has no un-prefixed methods",
        .path = "./test/syntax/builtin_method_without_at_error.doxa",
        .mode = .reject,
        .expect_error = "E1012",
        .expect_stderr = "An array has no method 'push'; compiler methods are `@`-prefixed",
    },
    .{
        .name = "a lazy module's syntax error is reported after an unrelated error",
        .path = "./test/syntax/lazy_module_parse_error_after_error.doxa",
        .mode = .reject,
        .expect_error = "E2001",
        .expect_stderr = "broken_syntax.doxa:2:1: expected an expression",
        // The unrelated type error, then the module's syntax error.
        .expect_errors = 2,
    },
    .{
        .name = "an import cycle is reported at the import that closes it",
        .path = "./test/misc/lazy/icycle_a.doxa",
        .mode = .reject,
        .expect_error = "E7002",
        .expect_stderr = "icycle_b.doxa:1:8: Circular import detected",
    },
    .{
        .name = "same-named types from two modules are distinct",
        .path = "./test/syntax/module_type_identity_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "Node (from inc0//test/misc/moddata/node_mod_a.doxa) is not assignable to type Node (from inc0//test/misc/moddata/node_mod_b.doxa)",
    },
    .{
        .name = "integer division rejects a float operand",
        .path = "./test/syntax/float_integer_division_error.doxa",
        .mode = .reject,
        .expect_error = "E1006",
        .expect_stderr = "Integer division requires integer or byte operands",
    },
    .{
        .name = "modulo rejects a float operand",
        .path = "./test/syntax/float_modulo_error.doxa",
        .mode = .reject,
        .expect_error = "E1006",
        .expect_stderr = "Modulo requires integer or byte operands",
    },
    .{
        .name = "integer division assignment rejects a float",
        .path = "./test/syntax/float_floor_assign_error.doxa",
        .mode = .reject,
        .expect_error = "E1006",
        .expect_stderr = "Integer division requires integer or byte operands",
    },
    .{
        .name = "float division assignment into an int",
        .path = "./test/syntax/float_divide_assign_int_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "float is not assignable to type int",
    },
    .{
        .name = "a runtime int does not widen to float",
        .path = "./test/syntax/float_runtime_widen_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "int is not implicitly assignable to float; use @float() to widen",
    },
    .{
        .name = "a named int const does not widen to a float argument",
        .path = "./test/syntax/float_named_const_arg_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "int is not implicitly assignable to float; use @float() to widen",
    },
    .{
        .name = "a bare return needs nothing in the declared return type",
        .path = "./test/syntax/bare_return_without_nothing_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "'fallible' returns Err, so a bare `return` has no value to give; declare `returns nothing | Err` to return nothing",
    },
    .{
        .name = "a value that can be nothing is not returned through a type that cannot",
        .path = "./test/syntax/forwarded_nothing_return_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "this return can be `nothing`, which Err does not admit; declare `returns nothing | Err`",
    },
    .{
        .name = "+ between a number and a string is rejected",
        .path = "./test/syntax/plus_mixed_operands_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "Cannot use + operator between int and string",
    },
    .{
        .name = "a compound assignment on an un-narrowed union is rejected",
        .path = "./test/syntax/compound_union_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "Cannot use + operator on union type",
    },
    .{
        .name = "a byte[] literal element must fit a byte",
        .path = "./test/syntax/byte_array_element_range_error.doxa",
        .mode = .reject,
        .expect_error = "E1031",
        .expect_stderr = "byte value out of range (must be 0-255)",
    },
    .{
        .name = "a parameter default is typed against its parameter",
        .path = "./test/syntax/default_argument_type_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "string is not assignable to type int",
    },
    .{
        .name = "a float does not narrow to int",
        .path = "./test/syntax/float_narrow_decl_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "float is not assignable to type int",
    },
    .{
        .name = "an int literal without an exact float value does not widen",
        .path = "./test/syntax/float_inexact_literal_error.doxa",
        .mode = .reject,
        .expect_error = "E1034",
        .expect_stderr = "int literal 9007199254740993 has no exact float value (the nearest float is 9007199254740992.0)",
    },
    .{
        .name = "as fallback type mismatch",
        .path = "./test/syntax/as_fallback_type_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "Fallback for 'as' must produce type float, got int",
    },
    .{
        .name = "different fixed lengths are rejected before lowering",
        .path = "./test/syntax/fixed_length_mismatch.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "Array length mismatch: expected 3, got 2",
    },
    .{
        .name = "a dynamic array cannot point to headerless fixed rows",
        .path = "./test/syntax/dynamic_fixed_rows.doxa",
        .mode = .reject,
        .expect_error = "E6001",
        .expect_stderr = "a dynamic array cannot store fixed rows",
    },
    .{
        .name = "a fixed matrix cannot be stored into a dynamic array of fixed rows",
        .path = "./test/syntax/fixed_to_dynamic_rows.doxa",
        .mode = .reject,
        .expect_error = "E6001",
        .expect_stderr = "a dynamic array cannot store fixed rows",
    },
    .{
        .name = "an array member of a union requires dynamic storage",
        .path = "./test/syntax/fixed_array_union_member.doxa",
        .mode = .reject,
        .expect_error = "E6001",
        .expect_stderr = "a union cannot store a fixed array",
    },
    .{
        .name = "fixed array push requires dynamic storage",
        .path = "./test/syntax/fixed_array_push_error.doxa",
        .mode = .reject,
        .expect_error = "E6018",
        .expect_stderr = "cannot be used with @push",
    },
    .{
        .name = "an element of a const array cannot be assigned",
        .path = "./test/syntax/const_array_element_assign_flat_error.doxa",
        .mode = .reject,
        .expect_error = "E1015",
        .expect_stderr = "Cannot assign to an element of immutable array 'primes'",
    },
    .{
        .name = "an element of a nested const array cannot be assigned",
        .path = "./test/syntax/const_array_element_assign_error.doxa",
        .mode = .reject,
        .expect_error = "E1015",
        .expect_stderr = "Cannot assign to an element of immutable array 'grid'",
    },
    .{
        .name = "an element of a const array cannot be compound-assigned",
        .path = "./test/syntax/const_array_element_compound_assign_error.doxa",
        .mode = .reject,
        .expect_error = "E1015",
        .expect_stderr = "Cannot assign to an element of immutable array 'counts'",
    },
    .{
        .name = "const literal array push requires dynamic storage",
        .path = "./test/syntax/const_literal_push_error.doxa",
        .mode = .reject,
        .expect_error = "E6018",
        .expect_stderr = "cannot be used with @push",
    },
    .{
        .name = "nested const literal array push requires dynamic storage",
        .path = "./test/syntax/nested_const_literal_push_error.doxa",
        .mode = .reject,
        .expect_error = "E6018",
        .expect_stderr = "cannot be used with @push",
    },
    .{
        .name = "const alias array push requires dynamic storage",
        .path = "./test/syntax/const_alias_push_error.doxa",
        .mode = .reject,
        .expect_error = "E6018",
        .expect_stderr = "cannot be used with @push",
    },
    .{
        .name = "struct literal undeclared field",
        .path = "./test/misc/struct_literal_bad_field.doxa",
        .mode = .reject,
        .expect_error = "E1011",
        .expect_stderr = "struct 'Person' has no field 'kind'; declared fields: name, age",
    },
    .{
        .name = "struct literal undeclared field in imported module",
        .path = "./test/misc/module_bad_struct_import.doxa",
        .mode = .reject,
        .expect_error = "E1011",
        .expect_stderr = "struct 'Item' has no field 'kind'; declared fields: name, count, tags",
    },
    .{
        .name = "group match not exhaustive",
        .path = "./test/syntax/group_non_exhaustive.doxa",
        .mode = .reject,
        .expect_error = "E1033",
        .expect_stderr = "Match on group 'Palette' is not exhaustive: 'FileError' not covered",
    },
    .{
        .name = "a variant two group members declare must be named through its member",
        .path = "./test/syntax/group_ambiguous_variant_error.doxa",
        .mode = .reject,
        .expect_error = "E1039",
        .expect_stderr = "'Error.Eof' is ambiguous: members 'IOError', 'ParseError' all declare the variant 'Eof'",
    },
    .{
        .name = "group cycle",
        .path = "./test/syntax/group_cycle.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "Cycle detected in group: 'A' includes itself transitively",
    },
    .{
        .name = "union arithmetic must be narrowed first",
        .path = "./test/misc/union_arith_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "Cannot use + operator on union type; narrow it with 'as' or match first",
    },
    .{
        .name = "@pack requires byte[]",
        .path = "./test/syntax/pack_requires_byte_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "pack_requires_byte_error.doxa:2:7: int[] is not assignable to type byte[]",
    },
    .{
        .name = "@push on string requires string value",
        .path = "./test/syntax/push_string_value_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "@push on string requires string value",
    },
    .{
        .name = "@insert on string requires string value",
        .path = "./test/syntax/insert_string_value_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "@insert on string requires string value",
    },
    .{
        .name = "a write to the path an each borrows",
        .path = "./test/misc/each_borrow_write.doxa",
        .mode = .reject,
        .expect_error = "E3006",
        .expect_stderr = "this writes 'xs', which an enclosing 'each' borrows as '^xs'",
    },
    .{
        .name = "an element store into the path an each borrows",
        .path = "./test/misc/each_borrow_element_write.doxa",
        .mode = .reject,
        .expect_error = "E3006",
        .expect_stderr = "this writes 'xs', which an enclosing 'each' borrows as '^xs'",
    },
    .{
        .name = "resizing the path an each borrows",
        .path = "./test/misc/each_borrow_resize.doxa",
        .mode = .reject,
        .expect_error = "E3006",
        .expect_stderr = "this resizes 'xs', which an enclosing 'each' borrows as '^xs'",
    },
    .{
        .name = "lending the path an each borrows",
        .path = "./test/misc/each_borrow_lend.doxa",
        .mode = .reject,
        .expect_error = "E3006",
        .expect_stderr = "this lends 'xs', which an enclosing 'each' borrows as '^xs'",
    },
    .{
        .name = "a method that changes what holds the path an each borrows",
        .path = "./test/syntax/each_borrow_method_error.doxa",
        .mode = .reject,
        .expect_error = "E3006",
        .expect_errors = 4,
        .expect_stderr = "'relay' changes its receiver 'this', which an enclosing 'each' borrows as '^this.players'",
    },
    .{
        .name = "a write to a prefix of the path an each borrows",
        .path = "./test/misc/each_borrow_prefix_write.doxa",
        .mode = .reject,
        .expect_error = "E3006",
        .expect_stderr = "this writes 'g', which an enclosing 'each' borrows as '^g.items'",
    },
    .{
        .name = "a nested each borrowing an overlapping path",
        .path = "./test/misc/each_borrow_nested.doxa",
        .mode = .reject,
        .expect_error = "E3006",
        .expect_stderr = "this borrows 'xs', which an enclosing 'each' borrows as '^xs'",
    },
    .{
        .name = "an each borrowing a call",
        .path = "./test/misc/each_borrow_call_source.doxa",
        .mode = .reject,
        .expect_error = "E3005",
        .expect_stderr = "'each ... in ^' borrows a variable or a field of one",
    },
    .{
        .name = "an each borrowing an indexed element",
        .path = "./test/misc/each_borrow_index_source.doxa",
        .mode = .reject,
        .expect_error = "E3005",
        .expect_stderr = "'each ... in ^' borrows a variable or a field of one",
    },
    .{
        .name = "a value if without else is an error",
        .path = "./test/syntax/if_value_no_else.doxa",
        .mode = .reject,
        .expect_error = "E1038",
        .expect_stderr = "an `if` used as a value requires an `else` branch",
    },
    .{
        .name = "a constant value if without else is an error",
        .path = "./test/syntax/if_value_no_else_constant.doxa",
        .mode = .reject,
        .expect_error = "E1038",
        .expect_stderr = "an `if` used as a value requires an `else` branch",
    },
    .{
        .name = "negating a string is an error",
        .path = "./test/syntax/negate_string.doxa",
        .mode = .reject,
        .expect_error = "E1007",
        .expect_stderr = "Negation requires a numeric operand, got string",
    },
    .{
        .name = "not of an int is an error",
        .path = "./test/syntax/not_int.doxa",
        .mode = .reject,
        .expect_error = "E1014",
        .expect_stderr = "`not` requires a tetra operand, got int",
    },
    .{
        .name = "structs do not compare",
        .path = "./test/syntax/compare_struct.doxa",
        .mode = .reject,
        .expect_error = "E1016",
        .expect_stderr = "Cannot compare Point with Point using ==",
    },
    .{
        .name = "arrays do not compare",
        .path = "./test/syntax/compare_array.doxa",
        .mode = .reject,
        .expect_error = "E1016",
        .expect_stderr = "Cannot compare int[] with int[] using ==",
    },
    .{
        .name = "enums do not order",
        .path = "./test/syntax/compare_enum_order.doxa",
        .mode = .reject,
        .expect_error = "E1016",
        .expect_stderr = "Cannot compare Color with Color using <",
    },
    .{
        .name = "tetras do not order",
        .path = "./test/syntax/compare_tetra_order.doxa",
        .mode = .reject,
        .expect_error = "E1016",
        .expect_stderr = "Cannot compare tetra with tetra using <",
    },
    .{
        .name = "two enums do not compare",
        .path = "./test/syntax/compare_two_enums.doxa",
        .mode = .reject,
        .expect_error = "E1016",
        .expect_stderr = "Cannot compare Color with Other using ==",
    },
    .{
        .name = "a union is narrowed before it is compared",
        .path = "./test/syntax/compare_union_member.doxa",
        .mode = .reject,
        .expect_error = "E1016",
        .expect_stderr = "compare_union_member.doxa:9:14: Cannot compare int | string with int using ==; narrow it with 'as' or match first",
    },
    .{
        .name = "@byte of an int outside 0-255 faults",
        .path = "./test/syntax/byte_of_int_out_of_range.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "Integer overflow at byte_of_int_out_of_range.doxa:4:14",
    },
    .{
        .name = "@byte of a float with no byte faults",
        .path = "./test/syntax/byte_of_float_out_of_range.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "Integer overflow at byte_of_float_out_of_range.doxa:4:14",
    },
    .{
        .name = "@byte of a constant outside 0-255 is a constant-expression error",
        .path = "./test/syntax/byte_of_constant_out_of_range.doxa",
        .mode = .reject,
        .expect_error = "E1031",
        .expect_stderr = "byte value out of range (must be 0-255) in a constant expression",
    },
    .{
        .name = "@int of a float with no int faults",
        .path = "./test/syntax/int_of_float_out_of_range.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "Integer overflow at int_of_float_out_of_range.doxa:4:14",
    },
    .{
        .name = "minInt // -1 faults as an overflow",
        .path = "./test/misc/min_div_minus_one_fault.doxa",
        .mode = .terminate,
        .expect_code = 1,
        .expect_stderr = "Integer overflow at min_div_minus_one_fault.doxa:12:12",
    },
    .{
        .name = "minInt % -1 is 0, at run time as in a constant",
        .path = "./test/misc/min_mod_minus_one.doxa",
        .expected_print = answers.expected_min_mod_minus_one_results[0..],
    },
    .{
        .name = "a match block arm ending in an if or a match keeps its value",
        .path = "./test/syntax/match_arm_block_value_tails.doxa",
        .expected_print = answers.expected_match_arm_block_value_tails_results[0..],
    },
    .{
        .name = "an as with an inline then is that expression's value",
        .path = "./test/syntax/as_then_inline_value.doxa",
        .expected_print = answers.expected_as_then_inline_value_results[0..],
    },
    .{
        .name = "a global whose constant overflows is still declared",
        .path = "./test/syntax/constant_fault_global_overflow.doxa",
        .mode = .reject,
        .expect_error = "E1024",
        .expect_stderr = "constant_fault_global_overflow.doxa:3:12: integer overflow in a constant expression",
    },
    .{
        .name = "a global whose constant divides by zero is still declared",
        .path = "./test/syntax/constant_fault_global_division.doxa",
        .mode = .reject,
        .expect_error = "E1036",
        .expect_stderr = "constant_fault_global_division.doxa:3:12: division by zero in a constant expression",
    },
    .{
        .name = "a local whose constant overflows is still declared",
        .path = "./test/syntax/constant_fault_local_overflow.doxa",
        .mode = .reject,
        .expect_error = "E1024",
        .expect_stderr = "constant_fault_local_overflow.doxa:4:16: integer overflow in a constant expression",
    },
    .{
        .name = "a local whose constant divides by zero is still declared",
        .path = "./test/syntax/constant_fault_local_division.doxa",
        .mode = .reject,
        .expect_error = "E1036",
        .expect_stderr = "constant_fault_local_division.doxa:4:16: division by zero in a constant expression",
    },
    .{
        .name = "an operation on a failed operand is poison",
        .path = "./test/syntax/poison_operand_in_return.doxa",
        .mode = .reject,
        .expect_error = "E1007",
        .expect_stderr = "poison_operand_in_return.doxa:4:16: Arithmetic requires numeric operands",
    },
    .{
        .name = "every tetra operator agrees folded and at run time",
        .path = "./test/misc/tetra_operator_tables.doxa",
        .expected_print = answers.expected_tetra_operator_tables_results[0..],
    },
    .{
        .name = "an as fallback must produce the inline then's type",
        .path = "./test/syntax/as_then_fallback_type_error.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "as_then_fallback_type_error.doxa:8:16: Fallback for 'as' must produce type string, got int",
    },
    .{
        .name = "an unannotated empty concatenation has no element type",
        .path = "./test/syntax/empty_concat_print.doxa",
        .mode = .reject,
        .expect_error = "E6019",
        .expect_stderr = "cannot infer element type of empty array literal",
    },
    .{
        .name = "indexing an empty concatenation has no element type",
        .path = "./test/syntax/empty_concat_index.doxa",
        .mode = .reject,
        .expect_error = "E6019",
        .expect_stderr = "cannot infer element type of empty array literal",
    },
    .{
        .name = "removing from an empty concatenation has no element type",
        .path = "./test/syntax/empty_concat_remove.doxa",
        .mode = .reject,
        .expect_error = "E6019",
        .expect_stderr = "cannot infer element type of empty array literal",
    },
    .{
        .name = "a group including itself transitively is a cycle",
        .path = "./test/syntax/group_cycle_transitive.doxa",
        .mode = .reject,
        .expect_error = "E1003",
        .expect_stderr = "Cycle detected in group",
        // `A` and `B` each include themselves.
        .expect_errors = 2,
    },
    .{
        .name = "byte constants add as bytes when folded",
        .path = "./test/syntax/byte_const_binding_overflow.doxa",
        .mode = .reject,
        .expect_error = "E1024",
        .expect_stderr = "byte_const_binding_overflow.doxa:5:18: integer overflow in a constant expression",
    },
    .{
        .name = "a struct literal sets each field once",
        .path = "./test/syntax/struct_literal_duplicate_field.doxa",
        .mode = .reject,
        .expect_error = "E1011",
        .expect_stderr = "struct 'Point' literal sets field 'x' twice",
    },
    .{
        .name = "an as target the union never holds",
        .path = "./test/syntax/as_impossible_target.doxa",
        .mode = .reject,
        .expect_error = "E1014",
        .expect_stderr = "is not a member of",
    },
};

/// Each calculator interaction is an independent stdin/stdout case against the
/// same program, so it folds into the table rather than needing a bespoke
/// batch runner in both suites.
const calculator_cases = blk: {
    var built: [answers.calculator_io_tests.len]Case = undefined;
    for (answers.calculator_io_tests, 0..) |io, index| {
        built[index] = .{
            .name = std.fmt.comptimePrint("calculator {d}", .{index + 1}),
            .path = "./test/examples/calculator.doxa",
            .input = io.input,
            .expected_print = &.{.{ .value = io.expected_output }},
        };
    }
    break :blk built;
};

pub const cases = shared_cases ++ calculator_cases ++ rejected_cases;

/// For each case, the position of its program among the table's distinct
/// programs, in table order. The suites schedule by it, so a program reaches
/// the same worker, and that worker's warm cache, on every run.
fn sameArgs(a: []const []const u8, b: []const []const u8) bool {
    if (a.len != b.len) return false;
    for (a, b) |x, y| {
        if (!std.mem.eql(u8, x, y)) return false;
    }
    return true;
}

pub const program_of = blk: {
    @setEvalBranchQuota(cases.len * cases.len * 16);
    var ordinals: [cases.len]usize = undefined;
    var distinct: usize = 0;
    for (cases, 0..) |case, index| {
        ordinals[index] = for (cases[0..index], 0..) |earlier, earlier_index| {
            if (std.mem.eql(u8, earlier.path, case.path)) {
                if (!sameArgs(earlier.build_args, case.build_args)) continue;
                break ordinals[earlier_index];
            }
        } else fresh: {
            distinct += 1;
            break :fresh distinct - 1;
        };
    }
    break :blk ordinals;
};

comptime {
    // The pairwise scan is quadratic in the case count; size the quota from it
    // so adding a case never trips a fixed limit.
    @setEvalBranchQuota(cases.len * cases.len * 16);
    for (cases) |case| {
        if (case.contradiction()) |why| @compileError(std.fmt.comptimePrint("case '{s}': {s}", .{ case.name, why }));
    }
    // Instrumentation reports are looked up by source stem.
    var stems: [cases.len][]const u8 = undefined;
    for (cases, 0..) |case, index| stems[index] = sourceStem(case.path);
    for (stems, 0..) |stem, index| {
        for (stems[index + 1 ..], index + 1..) |other, other_index| {
            if (std.mem.eql(u8, stem, other) and
                !std.mem.eql(u8, cases[index].path, cases[other_index].path))
            {
                @compileError(std.fmt.comptimePrint(
                    "duplicate source stem: {s} and {s}",
                    .{ cases[index].path, cases[other_index].path },
                ));
            }
        }
    }
}
