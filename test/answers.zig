pub const IOTest = struct {
    input: []const u8,
    expected_output: []const u8,
};

pub const peek_result = struct {
    type: []const u8,
    value: []const u8,
};

pub const print_result = struct {
    value: []const u8,
};

pub const expected_brainfuck_results = [_]print_result{
    .{ .value = "Output: 0x02" },
    .{ .value = "Output: 0x04" },
    .{ .value = "Output: 0x02" },
    .{ .value = "Output: 0x03" },
    .{ .value = "Output: 0x09" },
};

pub const expected_control_paths_compile_results = [_]print_result{
    .{ .value = "str" },
    .{ .value = "only str arm" },
    .{ .value = "1 b 3 3 4 21 1 2" },
};

pub const expected_field_narrowing_results = [_]print_result{
    .{ .value = "5" },
    .{ .value = "40" },
    .{ .value = "3" },
    .{ .value = "boom!" },
    .{ .value = "14 abc" },
    .{ .value = "42" },
};

pub const expected_method_body_blank_lines_results = [_]print_result{
    .{ .value = "42" },
};

pub const expected_fixed_field_array_results = [_]print_result{
    .{ .value = "8 8 false both" },
    .{ .value = "3 0 9 0" },
};

pub const expected_array_storage_conversions_results = [_]print_result{
    .{ .value = "1 3 99 4" },
    .{ .value = "1 42" },
    .{ .value = "2 77" },
    .{ .value = "0 4 8" },
    .{ .value = "1 3 4 9 1 4 8" },
    .{ .value = "[1, 1, 1] [1, 1, 1, 9]" },
    .{ .value = "[5, 0] [4, 0]" },
};

pub const expected_alias_arrays_results = [_]print_result{
    .{ .value = "1 3 5 7" },
    .{ .value = "20.0" },
    .{ .value = "alpha beta" },
    .{ .value = "k0k1k2" },
};

pub const expected_by_value_b008_method_results = [_]print_result{
    .{ .value = "2 1" },
    .{ .value = "50 1" },
};

pub const expected_by_value_b008_nested_results = [_]print_result{
    .{ .value = "1 1" },
};

pub const expected_function_names_results = [_]print_result{
    .{ .value = "3 7 10" },
    .{ .value = "hi!" },
    .{ .value = "[1, 2]" },
    .{ .value = "8 10 12" },
    .{ .value = "2" },
};

pub const expected_alias_fixed_loans_results = [_]print_result{
    .{ .value = "[2, 4, 6] [10, 4, 6, 8, 2]" },
    .{ .value = "[[7, 2], [3, 9]]" },
    .{ .value = "[[0, 2], [3, 9]]" },
};

pub const expected_by_value_b080_results = [_]print_result{
    .{ .value = "direct [1, 2, 3, 4]" },
    .{ .value = "nested [1, 2, 3, 4]" },
    .{ .value = "row [1, 2]" },
    .{ .value = "struct 1 [1]" },
    .{ .value = "lent global [1, 2, 3, 4]" },
    .{ .value = "global receiver 1 [1]" },
    .{ .value = "loan and row [1, 2]" },
    .{ .value = "loan and whole [5, 6]" },
    .{ .value = "receiver [1, 2]" },
    .{ .value = "after [0, 2, 3, 4] [50, 2] [99, 6] [50, 2]" },
};

pub const expected_by_value_b039_results = [_]print_result{
    .{ .value = "0 1" },
};

pub const expected_by_value_write_routes_results = [_]print_result{
    .{ .value = "field 7 1" },
    .{ .value = "element 7 1" },
    .{ .value = "method 2 1" },
    .{ .value = "nested method 2 1" },
    .{ .value = "helper method 3 1" },
    .{ .value = "recursive method 2 1" },
    .{ .value = "alias re-pass 100 1" },
    .{ .value = "alias chain 100 1" },
    .{ .value = "alias rebind 9 1" },
    .{ .value = "alias loop 0 1" },
    .{ .value = "intrinsic 4 3" },
    .{ .value = "intrinsic method 2 3" },
    .{ .value = "rebind 5 1" },
    .{ .value = "as name 7 { n: 1 }" },
    .{ .value = "as name lent 2 { n: 1 }" },
    .{ .value = "as path 2 { n: 1 }" },
    .{ .value = "match field 3 { c: { n: 1 }, xs: [1, 2] }" },
    .{ .value = "chosen 2 1" },
};

pub const expected_by_value_cross_module_results = [_]print_result{
    .{ .value = "1 0 1" },
    .{ .value = "[1, 2] [9, 2]" },
};

pub const expected_by_value_overlapping_loans_results = [_]print_result{
    .{ .value = "whole [1, 2]" },
    .{ .value = "grown [99, 2]" },
    .{ .value = "fixed [1, 2] [99, 2]" },
    .{ .value = "struct [1]" },
    .{ .value = "chained [101]" },
    .{ .value = "recursive [201][301][401]" },
    .{ .value = "union { n: 1, xs: [1] }" },
    .{ .value = "view { n: 1, xs: [1] }" },
    .{ .value = "destructured 1 [1]" },
    .{ .value = "element [1]" },
    .{ .value = "chosen [101]" },
    .{ .value = "kept [201] [301] [201]" },
    .{ .value = "borrowed [301] [401]" },
    .{ .value = "borrowed [201] [501]" },
    .{ .value = "borrowed [201] [501]" },
    .{ .value = "quantifier false" },
    .{ .value = "receiver [1] [101] [5]" },
    .{ .value = "global [1] [101]" },
    .{ .value = "global parameter [1, 2]" },
};

pub const expected_by_value_read_only_results = [_]print_result{
    .{ .value = "sum 6" },
    .{ .value = "method 8 4" },
    .{ .value = "lend reader 4 1" },
    .{ .value = "lend rebinder 7 1" },
    .{ .value = "copy 51 1" },
};

pub const expected_alias_string_mutation_results = [_]print_result{
    .{ .value = "push hello world" },
    .{ .value = "insert >>hello world" },
    .{ .value = "remove > >hello world" },
    .{ .value = "pop d >hello worl" },
    .{ .value = "pop2 l >hello wor" },
    .{ .value = "clear []" },
    .{ .value = "union int 42" },
    .{ .value = "union str again" },
};

pub const expected_string_pop_bytes_results = [_]print_result{
    .{ .value = "4" },
    .{ .value = "[165] 3" },
    .{ .value = "[151] 2" },
    .{ .value = "[230] 1" },
    .{ .value = "[97] 0" },
};

pub const expected_alias_repush_union_results = [_]print_result{
    .{ .value = "3 123" },
    .{ .value = "hello world" },
};

pub const expected_stdlib_methods_results = [_]print_result{
    .{ .value = "push hello! [1, 2, 3, 4] [\"a\", \"b\", \"c\"]" },
    .{ .value = "insert >hello! [0, 1, 2, 3, 4]" },
    .{ .value = "find 6 4 1" },
    .{ .value = "clear [] [] []" },
};

pub const expected_std_conversions_results = [_]print_result{
    .{ .value = "int from float: 2 9223372036854774784 -9223372036854775808" },
    .{ .value = "int out of range: Method.Overflow Method.Overflow" },
    .{ .value = "int from text: 0 -42 16" },
    .{ .value = "int from other text: Method.InvalidNumber Method.InvalidNumber Method.InvalidNumber Method.InvalidNumber" },
    .{ .value = "float from text: 1.5 inf" },
    .{ .value = "float from other text: Method.InvalidNumber Method.InvalidNumber Method.InvalidNumber" },
    .{ .value = "byte: 0xFF Method.InvalidNumber Method.Overflow" },
};

pub const expected_int_pow_results = [_]print_result{
    .{ .value = "50031545098999707 -9223372036854775808 4611686018427387904 -27 0 1 -1 1 1 1 9223372030926249001 281474976710656" },
    .{ .value = "50031545098999707 -9223372036854775808 4611686018427387904 -27 0 1 -1 1 1 1 9223372030926249001 281474976710656" },
};

pub const expected_byte_pow_results = [_]print_result{
    .{ .value = "0x80 0x10 0xE1 0x01 0x01 0x00 0xF3" },
};

pub const expected_wrap_operators_results = [_]print_result{
    .{ .value = "int +% -9223372036854775808 5" },
    .{ .value = "int -% 9223372036854775807 -1" },
    .{ .value = "int *% -2 -20" },
    .{ .value = "int -%x -9223372036854775808 -7" },
    .{ .value = "byte +% 0x00 0x30" },
    .{ .value = "byte -% 0xFF 0x10" },
    .{ .value = "byte *% 0x00 0x0F" },
    .{ .value = "byte -%x 0xFF 0x00" },
    .{ .value = "compound -9223372036854775808 0xFF 0x00" },
    .{ .value = "constant 0x00 -3 -2" },
};

pub const expected_nesting_at_limit_results = [_]print_result{
    .{ .value = "1" },
};

pub const expected_tree_height_at_limit_results = [_]print_result{
    .{ .value = "766" },
};

pub const expected_std_math_results = [_]print_result{
    .{ .value = "int -9223372036854775808 9223372036854775807" },
    .{ .value = "byte 0x00 0xFF" },
    .{ .value = "float max true true" },
    .{ .value = "float min true" },
    .{ .value = "float normal true true" },
};

pub const expected_std_math_min_max_floor_results = [_]print_result{
    .{ .value = "min -4 -4 5 -9223372036854775808" },
    .{ .value = "max 3 3 5 9223372036854775807" },
    .{ .value = "byte 15 240" },
    .{ .value = "fmin -2.5 -inf 1.0" },
    .{ .value = "fmax 1.5 inf 2.0" },
    .{ .value = "nan nan nan nan nan" },
    .{ .value = "zeros 0.0 -0.0 0.0 -0.0" },
    .{ .value = "floor 1.0 -2.0 2.0 -2.0" },
    .{ .value = "floor small 0.0 -1.0 0.0 -0.0" },
    .{ .value = "floor large 4503599627370495.0 -4503599627370496.0 9223372036854776000.0 -9223372036854776000.0 -10000000000000000000.0" },
    .{ .value = "floor special inf -inf nan" },
    .{ .value = "floor to int -8" },
};

pub const expected_slice_heap_string_results = [_]print_result{
    .{ .value = "asd" },
    .{ .value = "asdf" },
    .{ .value = "asdfgsdf" },
};

pub const expected_union_narrow_results = [_]print_result{
    .{ .value = "single" },
    .{ .value = "a" },
    .{ .value = "b" },
    .{ .value = "c" },
    .{ .value = "strings ints" },
};

pub const expected_union_default_results = [_]print_result{
    .{ .value = "0" },
    .{ .value = "[]" },
    .{ .value = "0.0" },
};

pub const expected_union_stringify_results = [_]print_result{
    .{ .value = "string arm: hello world" },
    .{ .value = "int arm: 42" },
    .{ .value = "enum arm: Error.BAD_ARG" },
    .{ .value = "enum var: .BAD_ARG" },
    .{ .value = "enum lit: .BAD_ARG" },
    .{ .value = "narrowed: 7" },
    .{ .value = "other string tag: still a string" },
    .{ .value = "other int tag: 99" },
    .{ .value = "two enum arms: Error.BAD_ARG" },
    .{ .value = "at string: hello world" },
    .{ .value = "at string enum: Error.BAD_ARG" },
    .{ .value = "loop 0: Error.BAD_ARG" },
    .{ .value = "loop 1: Error.BAD_ARG" },
};

pub const expected_group_test_results = [_]print_result{
    .{ .value = "green" },
    .{ .value = "io" },
    .{ .value = "file:x.txt" },
    .{ .value = "outer-color" },
    .{ .value = "path=x.txt" },
    .{ .value = "color" },
};

pub const expected_union_narrow_read_results = [_]print_result{
    .{ .value = "int=not-fourteen" },
    .{ .value = "str=hi" },
    .{ .value = "else=not-fourteen" },
};

pub const expected_match_struct_results = [_]print_result{
    .{ .value = "type-test=a.txt" },
    .{ .value = "bind=a.txt" },
    .{ .value = "other=second" },
};

pub const expected_match_enum_subject_forms_results = [_]print_result{
    .{ .value = "local=100 param=100" },
    .{ .value = "field=100 index=100 call=10" },
    .{ .value = "field C" },
    .{ .value = "index A" },
    .{ .value = "each A" },
    .{ .value = "each C" },
};

pub const expected_match_union_nothing_arm_results = [_]print_result{
    .{ .value = "int nothing" },
    .{ .value = "user 42" },
    .{ .value = "no user" },
};

pub const expected_as_fallback_diverges_results = [_]print_result{
    .{ .value = "42 kept 7" },
};

pub const expected_as_then_inline_value_results = [_]print_result{
    .{ .value = "an int: 3 / nothing / 9 -1" },
};

pub const expected_match_arm_block_value_tails_results = [_]print_result{
    .{ .value = "5 -2 -5 9 1101" },
};

/// `a b: and or xor iff nand nor implies == !=` for every operand pair, then
/// `not`; printed once folded and once at run time.
const tetra_operator_rows = [_]print_result{
    .{ .value = "T T: T T F T F F T T F" },
    .{ .value = "T F: F T T F T F F F T" },
    .{ .value = "T B: T T F T F F T F T" },
    .{ .value = "T N: F T T F T F F F T" },
    .{ .value = "F T: F T T F T F T F T" },
    .{ .value = "F F: F F F T T T T T F" },
    .{ .value = "F B: F T T F T F T F T" },
    .{ .value = "F N: F F F T T T T F T" },
    .{ .value = "B T: T T F T F F T F T" },
    .{ .value = "B F: F T T F T F F F T" },
    .{ .value = "B B: T T F T F F T T F" },
    .{ .value = "B N: F T T F T F F F T" },
    .{ .value = "N T: F T T F T F T F T" },
    .{ .value = "N F: F F F T T T T F T" },
    .{ .value = "N B: F T T F T F T F T" },
    .{ .value = "N N: F F F T T T T T F" },
    .{ .value = "not: F T B N" },
};

pub const expected_tetra_operator_tables_results = tetra_operator_rows ++ tetra_operator_rows ++ [_]print_result{
    .{ .value = "branch: else" },
};

pub const expected_min_mod_minus_one_results = [_]print_result{
    .{ .value = "0 0 0 9223372036854775807 -9223372036854775808 1" },
};

pub const expected_group_equals_member_results = [_]print_result{
    .{ .value = "true false false true" },
    .{ .value = "true false true" },
    .{ .value = "branch taken" },
};

pub const expected_match_union_struct_results = [_]print_result{
    .{ .value = "a.txt" },
    .{ .value = "type-test" },
    .{ .value = "int-member" },
    .{ .value = "int" },
    .{ .value = "enum-arm" },
};

pub const expected_match_dead_arm_results = [_]print_result{
    .{ .value = "else" },
    .{ .value = "else-value" },
};

pub const expected_match_union_narrow_results = [_]print_result{
    .{ .value = "path=x.txt" },
    .{ .value = "recolored" },
    .{ .value = "int=not-fourteen" },
    .{ .value = "string=hi" },
};

pub const expected_group_narrow_store_results = [_]print_result{
    .{ .value = "in=y.txt" },
    .{ .value = "after=y.txt" },
    .{ .value = "else-branch" },
};

pub const expected_group_global_copy_results = [_]print_result{
    .{ .value = "assigned=a.txt" },
    .{ .value = "global-store=h.txt" },
    .{ .value = "returned=in.txt" },
};

pub const expected_match_union_global_results = [_]print_result{
    .{ .value = "bare=g.txt" },
    .{ .value = "bound=g.txt" },
    .{ .value = "restored=h.txt" },
};

pub const expected_match_union_multi_results = [_]print_result{
    .{ .value = "number" },
    .{ .value = "bound=g.txt" },
};

pub const expected_nested_struct_return_results = [_]print_result{
    .{ .value = "win" },
    .{ .value = "b1" },
};

pub const expected_runtime_const_if_results = [_]print_result{
    .{ .value = "yes" },
    .{ .value = "checking for args" },
};

pub const expected_global_array_push_results = [_]print_result{
    .{ .value = "4 1 4" },
    .{ .value = "2 7 8" },
    .{ .value = "9 10" },
    .{ .value = "9" },
    .{ .value = "102.0 102.0 102.0" },
    .{ .value = "ok" },
    .{ .value = "2 10 20" },
};

pub const expected_expression_branch_merge_results = [_]print_result{
    .{ .value = "111 222" },
    .{ .value = "10 20 30" },
    .{ .value = "4 4" },
    .{ .value = "3 1 2 3" },
    .{ .value = "[7, 7, 5]" },
    .{ .value = "3" },
};

pub const expected_copy_free_return_results = [_]print_result{
    .{ .value = "1 x" },
    .{ .value = "5 6 7 8" },
    .{ .value = "3 4 9" },
    .{ .value = "4 5" },
    .{ .value = "2 y" },
};

pub const expected_fixed_array_intrinsics_results = [_]print_result{
    .{ .value = "1 -1 1" },
    .{ .value = "ABC ZBC" },
};

pub const expected_string_write_back_results = [_]print_result{
    .{ .value = "ac [\"ac\", \"\"] d b 1" },
    .{ .value = "left! right 1" },
    .{ .value = "[\"yes\", \"no?\"]" },
};

pub const expected_each_borrow_string_results = [_]print_result{
    .{ .value = "first+! first+!+!" },
    .{ .value = "second+! second+!+!" },
    .{ .value = "[\"first+!+!\", \"second+!+!\"]" },
};

pub const expected_dynamic_to_fixed_results = [_]print_result{
    .{ .value = "[7, 2, 3] [1, 8, 3] [1, 2, 3]" },
    .{ .value = "[\"a\", \"bc\"] 4" },
    .{ .value = "5 2" },
    .{ .value = "2 2 42" },
    .{ .value = "[1, 8, 3]" },
};

pub const expected_fixed_struct_array_results = [_]print_result{
    .{ .value = "1 2 30 4 5 6" },
    .{ .value = "2 31 6" },
    .{ .value = "7.25 1.5 2.5" },
};

pub const expected_fixed_array_heap_elements_results = [_]print_result{
    .{ .value = "[1] [1, 99]" },
    .{ .value = "n-1 [7, 8] [5] via-dyn 231" },
    .{ .value = "r changed" },
};

pub const expected_each_borrow_results = [_]print_result{
    .{ .value = "[2, 3, 4]" },
    .{ .value = "[2, 3, 4]" },
    .{ .value = "10 21" },
    .{ .value = "110 121" },
    .{ .value = "7 7" },
    .{ .value = "[20, 30, 40]" },
    .{ .value = "[[2, 3, 1], [4, 1]]" },
    .{ .value = "40 [1, 1, 1]" },
};

pub const expected_each_borrow_method_results = [_]print_result{
    .{ .value = "4 5 9" },
    .{ .value = "5 5 21" },
};

pub const expected_store_after_replace_results = [_]print_result{
    .{ .value = "field 5" },
    .{ .value = "element [50, 5]" },
    .{ .value = "compound 55" },
    .{ .value = "compound element [55, 51]" },
    .{ .value = "push [50, 51, 5]" },
    .{ .value = "insert [5, 50]" },
    .{ .value = "method 55" },
    .{ .value = "whole 5 [7]" },
    .{ .value = "string [\"t\"]" },
    .{ .value = "append [\"tt\"]" },
    .{ .value = "lent 6" },
    .{ .value = "lent array [6]" },
    .{ .value = "index [9, 2] 1" },
};

pub const expected_narrow_kept_results = [_]print_result{
    .{ .value = "kept 7" },
    .{ .value = "stored 7" },
    .{ .value = "before 7" },
    .{ .value = "again flipped" },
    .{ .value = "global 11" },
    .{ .value = "field 9" },
    .{ .value = "named 5" },
    .{ .value = "after 5" },
};

pub const expected_method_alias_params_results = [_]print_result{
    .{ .value = "true 10 1" },
    .{ .value = "true 30 3" },
    .{ .value = "[40] 1 4" },
    .{ .value = "false 30" },
    .{ .value = "hi! 34" },
    .{ .value = "0 [7]" },
    .{ .value = "105 1" },
    .{ .value = "4 5" },
};

pub const expected_each_borrow_lend_on_results = [_]print_result{
    .{ .value = "2 [\"fresh 2\", \"pushed 2\"]" },
    .{ .value = "3 [\"fresh 3\", \"pushed 3\"]" },
    .{ .value = "4 [\"fresh 4\", \"pushed 4\"]" },
};

pub const expected_fixed_struct_field_array_results = [_]print_result{
    .{ .value = "1 2 3 6" },
    .{ .value = "30" },
    .{ .value = "102 104 106" },
    .{ .value = "[{ x: 1, y: 102 }, { x: 30, y: 104 }, { x: 5, y: 106 }]" },
    .{ .value = "0 0" },
};

pub const expected_union_nothing_match_results = [_]print_result{
    .{ .value = "empty" },
    .{ .value = "piece 7" },
    .{ .value = "direct empty" },
    .{ .value = "direct piece" },
};

pub const expected_union_struct_field_results = [_]print_result{
    .{ .value = "1 1" },
    .{ .value = "7 7" },
    .{ .value = "5 7" },
    .{ .value = "[{ x: 1, y: 2 }, { x: 0, y: 0 }]" },
};

pub const expected_fixed_struct_array_params_results = [_]print_result{
    .{ .value = "5" },
    .{ .value = "1 4" },
    .{ .value = "222 333 111" },
};

pub const expected_fixed_struct_array_copy_results = [_]print_result{
    .{ .value = "1 4" },
    .{ .value = "1 5" },
};

pub const expected_memory_escape_reuse_results = [_]print_result{
    .{ .value = "s7-14" },
    .{ .value = "[0, 1, 4, 9, 16]" },
    .{ .value = "named-3 [3, 4, 5]" },
    .{ .value = "even-4 [5, 5]" },
};

pub const expected_memory_global_from_function_results = [_]print_result{
    .{ .value = "[\"first\", \"name-1\", \"name-2\", \"late\"]" },
    .{ .value = "moved 103" },
    .{ .value = "[3, 30]" },
};

pub const expected_memory_alias_push_results = [_]print_result{
    .{ .value = "[\"item-0\", \"item-1\", \"item-2\", \"item-0\"]" },
    .{ .value = "[[0, 1], [1, 2], [2, 3]]" },
    .{ .value = "tag-0 tag-1" },
};

pub const expected_memory_deep_recursion_results = [_]print_result{
    .{ .value = "300 1 300" },
    .{ .value = ".1234567890123456789012345678901234567890" },
};

pub const expected_memory_long_churn_results = [_]print_result{
    .{ .value = "4999 12516390 [0, 1000, 2000, 3000, 4000]" },
};

pub const expected_memory_block_scope_results = [_]print_result{
    .{ .value = "[21, 24]" },
    .{ .value = "id-3!" },
    .{ .value = "early-5 small" },
    .{ .value = "[\"n0\", \"n1\", \"n2\", \"n3\"]" },
};

pub const expected_memory_join_fresh_with_held_results = [_]print_result{
    .{ .value = "array ^ if: [5] [1, 2]" },
    .{ .value = "array value if: [9] [6] [1, 2]" },
    .{ .value = "array local if: [5] [1, 2]" },
    .{ .value = "array global if: [9] [7] [1, 2]" },
    .{ .value = "array ^ match: [5] [1, 2]" },
    .{ .value = "array value match: [9] [6] [1, 2]" },
    .{ .value = "array local match: [5] [1, 2]" },
    .{ .value = "array global match: [9] [7] [1, 2]" },
    .{ .value = "struct ^ if: [5] [1, 2]" },
    .{ .value = "struct value if: [9] [6] [1, 2]" },
    .{ .value = "struct local if: [5] [1, 2]" },
    .{ .value = "struct global if: [9] [7] [1, 2]" },
    .{ .value = "struct ^ match: [5] [1, 2]" },
    .{ .value = "struct value match: [9] [6] [1, 2]" },
    .{ .value = "struct local match: [5] [1, 2]" },
    .{ .value = "struct global match: [9] [7] [1, 2]" },
    .{ .value = "group ^ if: dot 5 line [1, 2]" },
    .{ .value = "group value if: dot 6 dot 6 line [1, 2]" },
    .{ .value = "group local if: dot 5 line [1, 2]" },
    .{ .value = "group global if: dot 7 dot 7 line [1, 2]" },
    .{ .value = "group ^ match: dot 5 line [1, 2]" },
    .{ .value = "group value match: dot 6 dot 6 line [1, 2]" },
    .{ .value = "group local match: dot 5 line [1, 2]" },
    .{ .value = "group global match: dot 7 dot 7 line [1, 2]" },
};

pub const expected_memory_string_interpolation_loop_results = [_]print_result{
    .{ .value = "247780" },
};

pub const expected_memory_empty_arguments_results = [_]print_result{
    .{ .value = "0 0 100 0 0 0 3" },
    .{ .value = "215 1 1 [9]" },
    .{ .value = "0 0 [] [] -1 [] 0" },
    .{ .value = "0 0 100 0 0 0 3" },
    .{ .value = "215 1 1 [9]" },
    .{ .value = "0 0 [] [] -1 [] 0" },
    .{ .value = "0 0 100 0 0 0 3" },
    .{ .value = "215 1 1 [9]" },
    .{ .value = "0 0 [] [] -1 [] 0" },
    .{ .value = "[1] [2] [3, 4] 0" },
    .{ .value = "[] [[4]] [\"j!\"]" },
    .{ .value = "p? [\"t\"] 0" },
    .{ .value = "[{ x: 1, y: 2 }] [Shade.Dark, Kind.High]" },
    .{ .value = "[\"a\", \"b\", \"s2\", \"s3\", \"s4\", \"s5\", \"s6\", \"s7\", \"s8\", \"s9\", \"s10\"]" },
    .{ .value = "0 [] []" },
    .{ .value = "[3, 3]" },
};

pub const expected_memory_late_arenas_results = [_]print_result{
    .{ .value = "[] [bad: -1] [m] [nm: -2] [nm large 200]" },
    .{ .value = "[] [bad: -1] [large 200]" },
    .{ .value = "[g] [g01234567891011]" },
    .{ .value = "[] [empty row 1] [bad 9 at 1,1] [negative at 1,2]" },
    .{ .value = "[<1><3>] [] [<7>]" },
    .{ .value = "[.1357] nothing { text: \"bad: -15\", place: 0 } { text: \"found 25\", place: 25 }" },
    .{ .value = "[one] [two2] [bad: -3] [ls] [else large 400]" },
    .{ .value = "[] [bad: -1] [m] [nm: -2] [nm large 200]" },
    .{ .value = "[] [bad: -1] [large 200]" },
    .{ .value = "[g] [g01234567891011]" },
    .{ .value = "[] [empty row 1] [bad 9 at 1,1] [negative at 1,2]" },
    .{ .value = "[<1><3>] [] [<7>]" },
    .{ .value = "[.1357] nothing { text: \"bad: -15\", place: 0 } { text: \"found 25\", place: 25 }" },
    .{ .value = "[one] [two2] [bad: -3] [ls] [else large 400]" },
    .{ .value = "4 [\"bad: -3\", \"77\", \"88\"]" },
    .{ .value = "2" },
};

pub const expected_memory_string_buffers_results = [_]print_result{
    .{ .value = "abcdef2" },
    .{ .value = "<abcdef2" },
    .{ .value = "xyxyxyx" },
    .{ .value = "base base-more base-more-most" },
    .{ .value = "mine+lent mine+callee" },
    .{ .value = "012x" },
    .{ .value = "12 !" },
    .{ .value = "c abZ" },
    .{ .value = "abc e" },
    .{ .value = "0123!" },
    .{ .value = "w w2" },
};

pub const expected_memory_string_push_loop_results = [_]print_result{
    .{ .value = "10000" },
};

pub const expected_memory_string_pop_loop_results = [_]print_result{
    .{ .value = "3334" },
};

pub const expected_memory_string_each_scan_results = [_]print_result{
    .{ .value = "10000 3334" },
};

pub const expected_memory_join_caller_owned_results = [_]print_result{
    .{ .value = "array mix if: [9] [9] [6]" },
    .{ .value = "array two if: [5, 9] [6, 9] [6]" },
    .{ .value = "array mix match: [9] [9] [6]" },
    .{ .value = "array two match: [5, 9] [6, 9] [6]" },
    .{ .value = "array return: [9] [8] [5] [6]" },
    .{ .value = "struct: [9] [6] [7]" },
    .{ .value = "group: line [6] line [6] line [6]" },
};

pub const expected_float_compare_results = [_]print_result{
    .{ .value = "int_eq_float=true" },
    .{ .value = "float_eq_int=true" },
    .{ .value = "int_lt_float=true" },
    .{ .value = "float_gt_int=true" },
    .{ .value = "int_ne_float=false" },
    .{ .value = "byte_lt_float=true" },
    .{ .value = "byte_eq_float=true" },
    .{ .value = "le_equal=true" },
    .{ .value = "ge_equal=true" },
    .{ .value = "lt_one_ulp=true" },
    .{ .value = "rounding_eq=false" },
    .{ .value = "rounding_ne=true" },
    .{ .value = "zeros_eq=true" },
    .{ .value = "zeros_ne=false" },
    .{ .value = "zeros_lt=false" },
    .{ .value = "inf_gt_max=true" },
    .{ .value = "ninf_lt_min=true" },
    .{ .value = "inf_eq_inf=true" },
    .{ .value = "inf_ne_ninf=true" },
    .{ .value = "inf_ge_inf=true" },
    .{ .value = "nan_eq_nan=false" },
    .{ .value = "nan_ne_nan=true" },
    .{ .value = "nan_ne_num=true" },
    .{ .value = "num_ne_nan=true" },
    .{ .value = "nan_ne_inf=true" },
    .{ .value = "nan_lt=false" },
    .{ .value = "nan_gt=false" },
    .{ .value = "nan_le=false" },
    .{ .value = "nan_ge=false" },
    .{ .value = "nan_self_unequal=true" },
    .{ .value = "num_self_unequal=false" },
    .{ .value = "nan_branch_ne=true" },
    .{ .value = "nan_branch_eq=false" },
    .{ .value = "folded_eq=false" },
    .{ .value = "folded_ne=true" },
};

pub const expected_float_promotion_results = [_]print_result{
    .{ .value = "int_plus_float=5.5 float" },
    .{ .value = "float_times_int=7.5 float" },
    .{ .value = "byte_plus_float=18.5 float" },
    .{ .value = "float_minus_byte=-13.5" },
    .{ .value = "int_pow_float=9.0 float" },
    .{ .value = "float_pow_neg_int=0.5" },
    .{ .value = "int_pow_half=2.0" },
    .{ .value = "int_div_int=1.5 float" },
    .{ .value = "exact_int_div=2.0 float" },
    .{ .value = "byte_div_byte=4.0 float" },
    .{ .value = "neg_int_div=-3.5" },
    .{ .value = "int_div_float=0.25" },
    .{ .value = "big_plus_zero=9007199254740992.0" },
    .{ .value = "compound=42.25" },
    .{ .value = "literal_decl=60.0 float" },
    .{ .value = "literal_arg=7.0" },
    .{ .value = "literal_return=3.0" },
    .{ .value = "literal_field=1.0 2.5" },
    .{ .value = "explicit_widen=3.0" },
    .{ .value = "exact_large=9007199254740992.0 -9007199254740992.0 true" },
    .{ .value = "all_int=[1.0, 2.0, 3.0]" },
    .{ .value = "float_first=[1.5, 2.0, 3.0]" },
    .{ .value = "float_middle=[1.0, 2.5, 3.0]" },
    .{ .value = "float_last=[1.0, 2.0, 3.5]" },
    .{ .value = "inferred_first=[2.5, 1.0] float" },
    .{ .value = "inferred_last=[1.0, 2.5] float" },
    .{ .value = "element_compound=[1.75, 1.875, 9.0]" },
    .{ .value = "sum=6.5" },
};

/// The largest finite f64 and the smallest normal and subnormal ones, in the
/// positional notation every float renders in.
const f64_max_text = "17976931348623157" ++ "0" ** 292 ++ ".0";
const f64_min_normal_text = "0." ++ "0" ** 307 ++ "22250738585072014";
const f64_min_subnormal_text = "0." ++ "0" ** 323 ++ "5";

pub const expected_float_edge_results = [_]print_result{
    .{ .value = "plain=1.0 0.5 -2.25 123456789.125" },
    .{ .value = "exponents=10000000000.0 0.00000015" },
    .{ .value = "rounding=0.30000000000000004" },
    .{ .value = "max=" ++ f64_max_text },
    .{ .value = "max_string=" ++ f64_max_text },
    .{ .value = "max_array=[" ++ f64_max_text ++ "]" },
    .{ .value = "neg_max=-" ++ f64_max_text },
    .{ .value = "min_normal=" ++ f64_min_normal_text },
    .{ .value = "min_subnormal=" ++ f64_min_subnormal_text },
    .{ .value = "min_subnormal_string=" ++ f64_min_subnormal_text },
    .{ .value = "runtime_overflow=inf" },
    .{ .value = "runtime_neg_overflow=-inf" },
    .{ .value = "folded_overflow=inf" },
    .{ .value = "folded_neg_overflow=-inf" },
    .{ .value = "runtime_inf=inf -inf" },
    .{ .value = "folded_inf=inf -inf" },
    .{ .value = "inf_string=inf" },
    .{ .value = "inf_array=[inf, -inf]" },
    .{ .value = "inf_arith=inf -inf" },
    .{ .value = "runtime_underflow=0.0" },
    .{ .value = "folded_underflow=0.0" },
    .{ .value = "neg_zero_literal=-0.0" },
    .{ .value = "neg_zero_runtime=-0.0" },
    .{ .value = "neg_zero_call=-0.0" },
    .{ .value = "neg_zero_product=-0.0" },
    .{ .value = "neg_zero_string=-0.0" },
    .{ .value = "neg_zero_array=[-0.0, 0.0]" },
    .{ .value = "pos_zero_again=0.0" },
    .{ .value = "neg_zero_sign=-inf -inf -inf" },
};

pub const expected_float_convert_results = [_]print_result{
    .{ .value = "int_trunc=2 -2 0 0" },
    .{ .value = "int_exact=1000 9000000000000000 int" },
    .{ .value = "byte_trunc=0x02 0xFF" },
    .{ .value = "float_widen=7.0 16.0 -3.0 float" },
    .{ .value = "float_rounds=9007199254740992.0" },
    .{ .value = "float_parse=3.25 -0.5 1000.0 42.0" },
    .{ .value = "float_parse_inf=inf -inf" },
    .{ .value = "float_parse_nan_unequal=true" },
    .{ .value = "string=0.5 2.0 -1.25 10000000000.0" },
    .{ .value = "round_trip=true true" },
};

pub const expected_floored_arith_results = [_]print_result{
    .{ .value = "c_pow2_mod=1" },
    .{ .value = "c_pow2_idiv=1543" },
    .{ .value = "c_pow2_neg=7" },
    .{ .value = "c_pow2_nidiv=-1544" },
    .{ .value = "c_mod=381" },
    .{ .value = "c_idiv=12" },
    .{ .value = "c_neg=616" },
    .{ .value = "c_nidiv=-13" },
    .{ .value = "exact=0" },
    .{ .value = "exact_idiv=10" },
    .{ .value = "neg_c=0" },
    .{ .value = "neg_c2=-3" },
    .{ .value = "neg_c_idiv=-10" },
    .{ .value = "neg_c2_idiv=10" },
    .{ .value = "minus_one=0" },
    .{ .value = "minus_one_zero=0" },
    .{ .value = "v_mod=5" },
    .{ .value = "v_idiv=-15" },
    .{ .value = "v_mod_neg=-5" },
    .{ .value = "v_idiv_neg=-15" },
    .{ .value = "trunc_idiv=-15" },
    .{ .value = "trunc_imod=5" },
    .{ .value = "cell_idiv=-15" },
    .{ .value = "cell_idiv_neg=-15" },
    .{ .value = "cell_mod=5" },
    .{ .value = "cell_mod_neg=-5" },
};

pub const expected_descriptor_skip_results = [_]print_result{
    .{ .value = "2 3" },
    .{ .value = "{ x: 7, y: 8 }" },
    .{ .value = "1 4" },
};

pub const expected_module_string_interp_results = [_]print_result{
    .{ .value = "frames=1" },
    .{ .value = "frames=2" },
    .{ .value = "frames=3" },
    .{ .value = "limit fps: true" },
    .{ .value = "x=42 sum=43 greet=hello world" },
};

pub const expected_module_method_calls_results = [_]print_result{
    .{ .value = "42 42 7" },
};

pub const expected_module_qualified_collision_results = [_]print_result{
    .{ .value = "105 211" },
};

pub const expected_module_type_identity_results = [_]print_result{
    .{ .value = "a:1 b:two a:1 a:3" },
};

pub const expected_module_alias_owner_results = [_]print_result{
    .{ .value = "1 2" },
};

pub const expected_module_qualified_group_results = [_]print_result{
    .{ .value = "group ok" },
};

pub const expected_group_module_member_pattern_results = [_]print_result{
    .{ .value = "io fail denied fail missing" },
};

pub const expected_group_qualified_access_results = [_]print_result{
    .{ .value = "denied eof not found bad" },
    .{ .value = "true true false" },
};

pub const expected_module_imported_struct_members_results = [_]print_result{
    .{ .value = "GET GET GET" },
};

pub const expected_inline_zig_test_results = [_]print_result{
    .{ .value = "42" },
    .{ .value = "49" },
    .{ .value = "-42" },
    .{ .value = "5.0" },
    .{ .value = "4.0" },
    .{ .value = "42" },
    .{ .value = "7.5" },
    .{ .value = "4" },
    .{ .value = "hello" },
    .{ .value = "4" },
    .{ .value = "100" },
    .{ .value = "0" },
    .{ .value = "10" },
};

pub const expected_inline_zig_arrays_results = [_]print_result{
    .{ .value = "10" },
    .{ .value = "10" },
    .{ .value = "7.0" },
    .{ .value = "alpha,beta,gamma," },
    .{ .value = "14" },
    .{ .value = "42" },
};

pub const expected_inline_zig_nested_arrays_results = [_]print_result{
    .{ .value = "10" },
    .{ .value = "2 5" },
    .{ .value = "15" },
    .{ .value = "bb ccc" },
    .{ .value = "6" },
    .{ .value = "42" },
};

pub const expected_inline_zig_tetra_arrays_results = [_]print_result{
    .{ .value = "mask 5" },
    .{ .value = "mask of empty 0" },
    .{ .value = "mask of fixed 2" },
    .{ .value = "alternate true false true" },
    .{ .value = "alternate(0) has 0" },
    .{ .value = "diagonal true false false true" },
    .{ .value = "held 2" },
    .{ .value = "flags false true of 2" },
    .{ .value = "nonEmpty true false true false" },
    .{ .value = "nonEmpty of empty .Empty" },
};

pub const expected_inline_zig_enums_results = [_]print_result{
    .{ .value = "1 0" },
    .{ .value = ".CAT" },
    .{ .value = "3" },
};

pub const expected_inline_zig_qualified_enum_results = [_]print_result{
    .{ .value = "1" },
    .{ .value = ".OutOfBounds" },
    .{ .value = ".EmptyCollection" },
};

pub const expected_inline_zig_errors_results = [_]print_result{
    .{ .value = "a: ok" },
    .{ .value = "b: .NotFound" },
    .{ .value = "c: .IsDirectory" },
    .{ .value = "d: .NotFound" },
    .{ .value = "e: [payload]" },
    .{ .value = "f: .IsDirectory" },
    .{ .value = "g: 7" },
};

pub const expected_union_nothing_narrow_results = [_]print_result{
    .{ .value = "a: nothing" },
    .{ .value = "b: error" },
    .{ .value = "c: payload" },
    .{ .value = "d: error" },
};

pub const expected_std_file_list_results = [_]print_result{
    .{ .value = "123" },
};

pub const expected_zig_import_test_results = [_]print_result{
    .{ .value = "42" },
    .{ .value = "42" },
    .{ .value = "5.0" },
    .{ .value = "hi from zig" },
};

pub const expected_complex_print_results = [_]print_result{
    .{ .value = "The variable \"number\" is equal to 10" },
    .{ .value = "The variable name \"number\" has 6 letters" },
    .{ .value = "The variable \"number\" is equal to 10 and the name has 6 letters" },
    .{ .value = "[\"1\", \" \", \"+\", \" \", \"2\"]" },
    .{ .value = "end" },
};

pub const calculator_io_tests = [_]IOTest{
    .{ .input = "5 + -2\n", .expected_output = "Output: 3" },
    .{ .input = "5 + -2 * 3\n", .expected_output = "Output: -1" },
    .{ .input = "1000 / 5 + 6 * 2\n", .expected_output = "Output: 212" },
    .{ .input = "2 * (3 + 2) - 6 / 2\n", .expected_output = "Output: 7" },
    .{ .input = "10 / 2 / 5\n", .expected_output = "Output: 1" },
    .{ .input = "20-16\n", .expected_output = "Output: 4" },
};

pub const expected_list_results = [_]peek_result{
    .{ .type = "int | >nothing", .value = "nothing" },
    .{ .type = "int | >nothing", .value = "nothing" },
    .{ .type = "int | >nothing", .value = "nothing" },
    .{ .type = "int | >nothing", .value = "nothing" },
    .{ .type = ">int | nothing", .value = "42" },
    .{ .type = ">int | nothing", .value = "42" },
    .{ .type = "int | >nothing", .value = "nothing" },
    .{ .type = ">int | nothing", .value = "42" },
    .{ .type = "int | >nothing", .value = "nothing" },
    .{ .type = ">int | nothing", .value = "1" },
    .{ .type = ">int | nothing", .value = "1000000000" },
    .{ .type = ">int | nothing", .value = "1000000000" },
    .{ .type = ">int | nothing", .value = "-100" },
    .{ .type = ">int | nothing", .value = "42" },
    .{ .type = ">int | nothing", .value = "42" },
    .{ .type = ">int | nothing", .value = "1" },
    .{ .type = "int | >nothing", .value = "nothing" },
    .{ .type = ">int | nothing", .value = "1000000000" },
    .{ .type = ">int | nothing", .value = "-100" },
};

pub const expected_peek_escapes_results = [_]peek_result{
    .{ .type = "string", .value = "\"Hello, World!\\n\"" },
    .{ .type = "string", .value = "\"a\\tb\"" },
    .{ .type = "string", .value = "\"quote \\\" and slash \\\\\"" },
};

pub const expected_expressions_results = [_]peek_result{
    .{ .type = "int", .value = "25" },
    .{ .type = "int", .value = "30" },
    .{ .type = "float", .value = "11.0" },
    .{ .type = "float", .value = "16.0" },
    .{ .type = "int", .value = "16" },
    .{ .type = "int", .value = "64" },
    .{ .type = "float", .value = "50.5" },
    .{ .type = "int", .value = "-75" },
    .{ .type = "float", .value = "50.5" },
    .{ .type = "int", .value = "-75" },
    .{ .type = "float", .value = "50.5" },
    .{ .type = "int", .value = "-75" },
    .{ .type = "float", .value = "3.3333333333333335" },
    .{ .type = "float", .value = "2.0" },
    .{ .type = "int", .value = "1" },
    .{ .type = "int", .value = "3" },
    .{ .type = "float", .value = "10.0" },
    .{ .type = "int", .value = "50" },
    .{ .type = "int", .value = "80" },
    .{ .type = "int", .value = "146" },
    .{ .type = "int", .value = "26" },
    .{ .type = "int", .value = "10" },
    .{ .type = "int", .value = "24" },
    .{ .type = "int", .value = "5" },
    .{ .type = "int", .value = "512" },
    .{ .type = "float", .value = "7.5" },
    .{ .type = "float", .value = "2.5" },
    .{ .type = "float", .value = "5.0" },
    .{ .type = "int", .value = "16" },
    .{ .type = "float", .value = "4.0" },
    .{ .type = "int", .value = "1026" },
    .{ .type = "int", .value = "1" },
    .{ .type = "float", .value = "1000000.000001" },
    .{ .type = "int", .value = "1073741824" },
    .{ .type = "int", .value = "5" },
    .{ .type = "int", .value = "5" },
    .{ .type = "int", .value = "5" },
    .{ .type = "float", .value = "0.30000000000000004" },
    .{ .type = "float", .value = "0.3333333333333333" },
    .{ .type = "float", .value = "6.0" },
    .{ .type = "float", .value = "1.0" },
    .{ .type = "int", .value = "3" },
    .{ .type = "int", .value = "25" },
    .{ .type = "int", .value = "30" },
    .{ .type = "float", .value = "11.0" },
    .{ .type = "float", .value = "16.0" },
    .{ .type = "int", .value = "16" },
    .{ .type = "int", .value = "64" },
    .{ .type = "float", .value = "50.5" },
    .{ .type = "int", .value = "-75" },
    .{ .type = "float", .value = "50.5" },
    .{ .type = "int", .value = "-75" },
    .{ .type = "float", .value = "50.5" },
    .{ .type = "int", .value = "-75" },
    .{ .type = "float", .value = "3.3333333333333335" },
    .{ .type = "float", .value = "2.0" },
    .{ .type = "int", .value = "1" },
    .{ .type = "int", .value = "3" },
    .{ .type = "float", .value = "10.0" },
    .{ .type = "int", .value = "50" },
    .{ .type = "int", .value = "80" },
    .{ .type = "int", .value = "146" },
    .{ .type = "int", .value = "26" },
    .{ .type = "int", .value = "10" },
    .{ .type = "int", .value = "24" },
    .{ .type = "int", .value = "5" },
    .{ .type = "int", .value = "512" },
    .{ .type = "float", .value = "7.5" },
    .{ .type = "float", .value = "2.5" },
    .{ .type = "float", .value = "5.0" },
    .{ .type = "int", .value = "16" },
    .{ .type = "float", .value = "4.0" },
    .{ .type = "int", .value = "1026" },
    .{ .type = "int", .value = "1" },
    .{ .type = "float", .value = "1000000.000001" },
    .{ .type = "int", .value = "1073741824" },
    .{ .type = "int", .value = "5" },
    .{ .type = "int", .value = "5" },
    .{ .type = "int", .value = "5" },
    .{ .type = "float", .value = "0.30000000000000004" },
    .{ .type = "float", .value = "0.3333333333333333" },
    .{ .type = "float", .value = "6.0" },
    .{ .type = "float", .value = "1.0" },
    .{ .type = "int", .value = "3" },
    .{ .type = "int", .value = "25" },
    .{ .type = "int", .value = "30" },
    .{ .type = "float", .value = "11.0" },
    .{ .type = "float", .value = "16.0" },
    .{ .type = "int", .value = "16" },
    .{ .type = "int", .value = "64" },
    .{ .type = "float", .value = "50.5" },
    .{ .type = "int", .value = "-75" },
    .{ .type = "float", .value = "50.5" },
    .{ .type = "int", .value = "-75" },
    .{ .type = "float", .value = "50.5" },
    .{ .type = "int", .value = "-75" },
    .{ .type = "float", .value = "3.3333333333333335" },
    .{ .type = "float", .value = "2.0" },
    .{ .type = "int", .value = "1" },
    .{ .type = "int", .value = "3" },
    .{ .type = "float", .value = "10.0" },
    .{ .type = "int", .value = "50" },
    .{ .type = "int", .value = "80" },
    .{ .type = "int", .value = "146" },
    .{ .type = "int", .value = "26" },
    .{ .type = "int", .value = "10" },
    .{ .type = "int", .value = "24" },
    .{ .type = "int", .value = "5" },
    .{ .type = "int", .value = "512" },
    .{ .type = "float", .value = "7.5" },
    .{ .type = "float", .value = "2.5" },
    .{ .type = "float", .value = "5.0" },
    .{ .type = "int", .value = "16" },
    .{ .type = "float", .value = "4.0" },
    .{ .type = "int", .value = "1026" },
    .{ .type = "int", .value = "1" },
    .{ .type = "float", .value = "1000000.000001" },
    .{ .type = "int", .value = "1073741824" },
    .{ .type = "int", .value = "5" },
    .{ .type = "int", .value = "5" },
    .{ .type = "int", .value = "5" },
    .{ .type = "float", .value = "0.30000000000000004" },
    .{ .type = "float", .value = "0.3333333333333333" },
    .{ .type = "float", .value = "6.0" },
    .{ .type = "float", .value = "1.0" },
    .{ .type = "int", .value = "3" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "string", .value = "\"end\"" },
};

pub const expected_union_enum_return_results = [_]peek_result{
    .{ .type = ">int[] | Error", .value = "[1, 2, 3]" },
    .{ .type = "int[] | >Error", .value = "Error.FailedToShunt" },
};

pub const expected_methods_results = [_]peek_result{
    .{ .type = "int", .value = "5" },
    .{ .type = "int", .value = "5" },
    .{ .type = "int", .value = "5" },
    .{ .type = "int", .value = "5" },
    .{ .type = "int", .value = "0" },
    .{ .type = "int", .value = "0" },
    .{ .type = "int", .value = "1" },
    .{ .type = "nothing", .value = "nothing" },
    .{ .type = "nothing", .value = "nothing" },
    .{ .type = "nothing", .value = "nothing" },
    .{ .type = "nothing", .value = "nothing" },
    .{ .type = "string", .value = "\"hello!\"" },
    .{ .type = "int[]", .value = "[1, 2, 3, 4, 5, 6]" },
    .{ .type = "nothing", .value = "nothing" },
    .{ .type = "nothing", .value = "nothing" },
    .{ .type = "nothing", .value = "nothing" },
    .{ .type = "string", .value = "\"hello!\"" },
    .{ .type = "int[]", .value = "[1]" },
    .{ .type = "string", .value = "\"!\"" },
    .{ .type = "int", .value = "6" },
    .{ .type = "string", .value = "\"!\"" },
    .{ .type = "int[]", .value = "[1, 2, 3, 4, 5]" },
    .{ .type = "string", .value = "\"hello\"" },
    .{ .type = "int", .value = "1" },
    .{ .type = "string", .value = "\"!\"" },
    .{ .type = "int[]", .value = "[]" },
    .{ .type = "string", .value = "\"\"" },
    .{ .type = "byte[]", .value = "[169]" },
    .{ .type = "byte[]", .value = "[99, 97, 102, 195]" },
    .{ .type = "int[]", .value = "[5, 6]" },
    .{ .type = "int[][]", .value = "[[1, 2], [3, 4]]" },
    .{ .type = "int", .value = "123" },
    .{ .type = "int", .value = "123" },
    .{ .type = "int", .value = "10" },
    .{ .type = "int", .value = "123" },
    .{ .type = "int", .value = "10" },
    .{ .type = "int", .value = "0" },
    .{ .type = "float", .value = "123.0" },
    .{ .type = "float", .value = "123.4" },
    .{ .type = "float", .value = "10.0" },
    .{ .type = "float", .value = "123.0" },
    .{ .type = "float", .value = "10.0" },
    .{ .type = "float", .value = "0.0" },
    .{ .type = "byte", .value = "0x7B" },
    .{ .type = "byte", .value = "0x7B" },
    .{ .type = "byte", .value = "0x0A" },
    .{ .type = "byte", .value = "0x61" },
    .{ .type = "byte", .value = "0x7B" },
    .{ .type = "byte", .value = "0x0A" },
    .{ .type = "byte", .value = "0x00" },
    .{ .type = "string", .value = "\"123\"" },
    .{ .type = "string", .value = "\"123.4\"" },
    .{ .type = "string", .value = "\"0\"" },
    .{ .type = "string", .value = "\"0x0A\"" },
    .{ .type = "string", .value = "\"hello\"" },
    .{ .type = "string", .value = "\"\"" },
    .{ .type = "string", .value = "\"true\"" },
    .{ .type = "string", .value = "\"both\"" },
    .{ .type = "string", .value = "\"nothing\"" },
    .{ .type = "string", .value = "\"{ name: \\\"Spot\\\", species: .DOG }\"" },
    .{ .type = "string", .value = "\"Spot\"" },
    .{ .type = "string", .value = "\".DOG\"" },
    .{ .type = "string", .value = "\"int\"" },
    .{ .type = "string", .value = "\"byte\"" },
    .{ .type = "string", .value = "\"float\"" },
    .{ .type = "string", .value = "\"string\"" },
    .{ .type = "string", .value = "\"tetra\"" },
    .{ .type = "string", .value = "\"array\"" },
    .{ .type = "string", .value = "\"array\"" },
    .{ .type = "string", .value = "\"Animal\"" },
    .{ .type = "string", .value = "\"string\"" },
    .{ .type = "string", .value = "\"Species\"" },
    .{ .type = "string", .value = "\"Species\"" },
    .{ .type = "nothing", .value = "nothing" },
    .{ .type = "int[]", .value = "[1, 2, 3, 99, 4, 5]" },
    .{ .type = "nothing", .value = "nothing" },
    .{ .type = "int[]", .value = "[1]" },
    .{ .type = "nothing", .value = "nothing" },
    .{ .type = "string", .value = "\"!\"" },
    .{ .type = "nothing", .value = "nothing" },
    .{ .type = "string", .value = "\"hel!lo\"" },
    .{ .type = "int", .value = "3" },
    .{ .type = "int[]", .value = "[1, 2, 99, 4, 5]" },
    .{ .type = "int", .value = "1" },
    .{ .type = "int[]", .value = "[]" },
    .{ .type = "string", .value = "\"!\"" },
    .{ .type = "string", .value = "\"\"" },
    .{ .type = "string", .value = "\"!\"" },
    .{ .type = "string", .value = "\"hello\"" },
    .{ .type = "nothing", .value = "nothing" },
    .{ .type = "int[]", .value = "[]" },
    .{ .type = "nothing", .value = "nothing" },
    .{ .type = "string", .value = "\"\"" },
    .{ .type = "nothing", .value = "nothing" },
    .{ .type = "string[]", .value = "[]" },
    .{ .type = "int", .value = "1" },
    .{ .type = "int", .value = "-1" },
    .{ .type = "int", .value = "4" },
    .{ .type = "int", .value = "-1" },
    .{ .type = "int", .value = "-1" },
    .{ .type = "int", .value = "-1" },
    .{ .type = "int", .value = "1" },
    .{ .type = "int", .value = "-1" },

    .{ .type = "int[]", .value = "[2, 99, 4]" },
    .{ .type = "int[]", .value = "[1, 2, 99, 4, 5]" },
    .{ .type = "int[]", .value = "[]" },
    .{ .type = "int[]", .value = "[]" },
    .{ .type = "string", .value = "\"ll\"" },
    .{ .type = "string", .value = "\"hello\"" },
    .{ .type = "string", .value = "\"\"" },
    .{ .type = "string", .value = "\"\"" },
    .{ .type = "int[]", .value = "[1, 2, 99, 4, 5]" },
    .{ .type = "int[]", .value = "[1, 2, 99, 4, 5]" },
    .{ .type = "string", .value = "\"hello\"" },
    .{ .type = "string", .value = "\"hello\"" },

    .{ .type = "string", .value = "\"hello\"" },
    .{ .type = "string", .value = "\"\"" },
    .{ .type = "string", .value = "\"hi\"" },
    .{ .type = "byte[]", .value = "[104, 101, 108, 108, 111]" },
    .{ .type = "byte[]", .value = "[]" },
    .{ .type = "tetra", .value = "true" },

    .{ .type = "string", .value = "\"h\"" },
    .{ .type = "byte", .value = "0x68" },
    .{ .type = "byte", .value = "0x68" },
    .{ .type = "byte", .value = "0x01" },

    .{ .type = "int", .value = "5" },
    .{ .type = "string", .value = "\"c\"" },
    .{ .type = "int", .value = "3" },
    .{ .type = "byte[]", .value = "[99, 97, 102, 195, 169]" },
    .{ .type = "int", .value = "5" },

    .{ .type = "string", .value = "\"end\"" },
};

pub const expected_module_private_call_results = [_]peek_result{
    .{ .type = "int", .value = "42" },
};

pub const expected_logic_results = [_]peek_result{
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
};

pub const expected_standard_logic_results = [_]peek_result{
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
};

pub const expected_angel_results = [_]print_result{
    .{ .value = "Bob is alive" },
    .{ .value = "Shakespere is dead" },
    .{ .value = "zombie is alive and dead" },
    .{ .value = "angel neither alive or dead" },
};

pub const expected_import_test_results = [_]peek_result{
    .{ .type = "int", .value = "81" },
    .{ .type = "string", .value = "\"Overflow\"" },
    .{ .type = "int", .value = "-1" },
    .{ .type = "string", .value = "\"imported function\"" },
    .{ .type = "int", .value = "60" },
    .{ .type = "int", .value = "100" },
};

pub const expected_basic_test_results = [_]print_result{
    .{ .value = "x: 42" },
};

pub const expected_alias_test_results = [_]print_result{
    .{ .value = "circle: 20" },
    .{ .value = "shift: 30" },
    .{ .value = "result: nothing" },
};

pub const expected_var_from_const_ref_results = [_]print_result{
    .{ .value = "5 world 9" },
    .{ .value = "10 7 goodbye 3" },
    .{ .value = "42" },
};

pub const expected_bigfile_results = [_]peek_result{
    .{ .type = "int", .value = "81" },
    .{ .type = "string", .value = "\"Overflow\"" },
    .{ .type = "int", .value = "-1" },
    .{ .type = "string", .value = "\"imported function\"" },
    .{ .type = "int", .value = "60" },
    .{ .type = "int", .value = "100" },
    .{ .type = "string", .value = "\"It's blue\"" },
    .{ .type = "string", .value = "\"It's something else\"" },

    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "false" },

    .{ .type = "int", .value = "0" },
    .{ .type = "int", .value = "1" },
    .{ .type = "int", .value = "3" },
    .{ .type = "int", .value = "4" },
    .{ .type = "int", .value = "4" },
    .{ .type = "int", .value = "3" },
    .{ .type = "int", .value = "1" },
    .{ .type = "int", .value = "0" },
    .{ .type = "int", .value = "0" },
    .{ .type = "int", .value = "1" },
    .{ .type = "int", .value = "3" },
    .{ .type = "int", .value = "4" },
    .{ .type = "int", .value = "0" },
    .{ .type = "int", .value = "1" },
    .{ .type = "int", .value = "3" },
    .{ .type = "int", .value = "4" },
    .{ .type = "int", .value = "0" },
    .{ .type = "int", .value = "1" },
    .{ .type = "int", .value = "3" },
    .{ .type = "int", .value = "4" },
    .{ .type = "int", .value = "0" },
    .{ .type = "int", .value = "1" },
    .{ .type = "int", .value = "3" },
    .{ .type = "int", .value = "4" },
    .{ .type = "int", .value = "0" },
    .{ .type = "int", .value = "1" },
    .{ .type = "int", .value = "3" },
    .{ .type = "int", .value = "4" },
    .{ .type = "int", .value = "0" },
    .{ .type = "int", .value = "1" },
    .{ .type = "int", .value = "3" },
    .{ .type = "int", .value = "4" },
    .{ .type = "int", .value = "10" },
    .{ .type = "int", .value = "8" },
    .{ .type = "int", .value = "6" },
    .{ .type = "int", .value = "4" },
    .{ .type = "int", .value = "2" },
    .{ .type = "int", .value = "0" },
    .{ .type = "int", .value = "1" },
    .{ .type = "int", .value = "3" },
    .{ .type = "int", .value = "4" },
    .{ .type = "int", .value = "0" },
    .{ .type = "int", .value = "0" },
    .{ .type = "int", .value = "1" },
    .{ .type = "int", .value = "1" },
    .{ .type = "int", .value = "3" },
    .{ .type = "int", .value = "3" },
    .{ .type = "int", .value = "4" },
    .{ .type = "int", .value = "4" },

    .{ .type = "int", .value = "10" },
    .{ .type = "int", .value = "11" },
    .{ .type = "int", .value = "11" },
    .{ .type = "int", .value = "21" },
    .{ .type = "int", .value = "12" },
    .{ .type = "int", .value = "11" },

    .{ .type = "string", .value = "\"buzz\"" },
    .{ .type = "int", .value = "101" },
    .{ .type = "string", .value = "\"fizz\"" },
    .{ .type = "int", .value = "103" },
    .{ .type = "int", .value = "104" },
    .{ .type = "string", .value = "\"fizzbuzz\"" },
    .{ .type = "int", .value = "106" },
    .{ .type = "int", .value = "107" },
    .{ .type = "string", .value = "\"fizz\"" },
    .{ .type = "int", .value = "109" },
    .{ .type = "string", .value = "\"buzz\"" },
    .{ .type = "string", .value = "\"fizz\"" },
    .{ .type = "int", .value = "112" },
    .{ .type = "int", .value = "113" },
    .{ .type = "string", .value = "\"fizz\"" },
    .{ .type = "string", .value = "\"buzz\"" },
    .{ .type = "string", .value = "\"buzzer\"" },
    .{ .type = "int", .value = "1001" },
    .{ .type = "string", .value = "\"fizzer\"" },
    .{ .type = "int", .value = "1003" },
    .{ .type = "int", .value = "1004" },
    .{ .type = "string", .value = "\"fizzbuzzer\"" },
    .{ .type = "int", .value = "1006" },
    .{ .type = "int", .value = "1007" },
    .{ .type = "string", .value = "\"fizzer\"" },
    .{ .type = "int", .value = "1009" },
    .{ .type = "string", .value = "\"buzzer\"" },
    .{ .type = "string", .value = "\"fizzer\"" },
    .{ .type = "int", .value = "1012" },
    .{ .type = "int", .value = "1013" },
    .{ .type = "string", .value = "\"fizzer\"" },
    .{ .type = "string", .value = "\"buzzer\"" },
    .{ .type = "int", .value = "660" },
    .{ .type = "int", .value = "726" },
    .{ .type = "int", .value = "792" },
    .{ .type = "int", .value = "858" },
    .{ .type = "int", .value = "924" },
    .{ .type = "int", .value = "2" },
    .{ .type = "string", .value = "\"/\"" },
    .{ .type = "int", .value = "-1" },
    .{ .type = "string", .value = "\"=\"" },
    .{ .type = "int", .value = "1" },
    .{ .type = "string", .value = "\"-\"" },
    .{ .type = "int", .value = "1" },
    .{ .type = "string", .value = "\"+\"" },
    .{ .type = "int", .value = "2" },
    .{ .type = "string", .value = "\"*\"" },
    .{ .type = "string", .value = "\"true\"" },
    .{ .type = "string", .value = "\"false\"" },
    .{ .type = "int", .value = "0" },
    .{ .type = "string", .value = "\"hello\"" },
    .{ .type = "int", .value = "1" },
    .{ .type = "string", .value = "\"world\"" },
    .{ .type = "int", .value = "2" },
    .{ .type = "string", .value = "\"foo\"" },
    .{ .type = "int", .value = "3" },
    .{ .type = "string", .value = "\"bar\"" },
    .{ .type = "string", .value = "\"true\"" },
    .{ .type = "int", .value = "10" },
    .{ .type = "int", .value = "20" },
    .{ .type = "int", .value = "10" },
    .{ .type = "float", .value = "0.0" },
    .{ .type = "int", .value = "50" },
    .{ .type = ">int | byte | float", .value = "10" },
    .{ .type = "int | byte | >float", .value = "12.345" },
    .{ .type = "int | >byte | float", .value = "0x0A" },
    .{ .type = "int", .value = "17" },
    .{ .type = ">int | MyErrorSet", .value = "10" },
    .{ .type = "int | >MyErrorSet", .value = "MyErrorSet.Failed" },
    .{ .type = "int", .value = "10" },
    .{ .type = "MyErrorSet", .value = ".Failed" },

    .{ .type = "string", .value = "\"return\"" },
    .{ .type = "int", .value = "0" },
    .{ .type = "int", .value = "50" },
    .{ .type = "int", .value = "100" },
    .{ .type = "string", .value = "\"neg\"" },
    .{ .type = "string", .value = "\"zero\"" },
    .{ .type = "string", .value = "\"pos\"" },
    .{ .type = "string", .value = "\"R\"" },
    .{ .type = "string", .value = "\"G\"" },
    .{ .type = "string", .value = "\"B\"" },
    .{ .type = ">int | nothing", .value = "42" },
    .{ .type = "int | >nothing", .value = "nothing" },
    .{ .type = ">int | string", .value = "30" },
    .{ .type = "int | >string", .value = "\"non_negative_only\"" },
    .{ .type = "string", .value = "\"int_arm\"" },
    .{ .type = "string", .value = "\"float_arm\"" },
    .{ .type = "float", .value = "1.0" },
    .{ .type = "byte", .value = "0xAB" },
    .{ .type = "byte", .value = "0x00" },
    .{ .type = "byte", .value = "0x01" },
    .{ .type = ">int | nothing", .value = "3" },
    .{ .type = "int | >nothing", .value = "nothing" },
    .{ .type = "int", .value = "26" },
    .{ .type = "int", .value = "4" },
    .{ .type = "string", .value = "\"M\"" },
    .{ .type = "byte", .value = "0x4D" },
    .{ .type = "int", .value = "1000" },
    .{ .type = "Point", .value = "{ x: 5, y: 2 }" },
    .{ .type = "int", .value = "5" },
    .{ .type = "int", .value = "2" },
    .{ .type = "int", .value = "8" },
    .{ .type = "int", .value = "-1" },
    .{ .type = "int", .value = "3" },
    .{ .type = "int", .value = "15" },
    .{ .type = "int", .value = "27" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "both" },
    .{ .type = "tetra", .value = "neither" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "string", .value = "\"I am alive\"" },
    .{ .type = "string", .value = "\"I am dead\"" },
    .{ .type = "string", .value = "\"I am alive\"" },
    .{ .type = "string", .value = "\"I am dead\"" },
    .{ .type = "int[]", .value = "[111111, 222222, 333333, 444444, 555555]" },
    .{ .type = "int", .value = "444444" },
    .{ .type = "int", .value = "666666" },
    .{ .type = "int", .value = "420000" },
    .{ .type = "int", .value = "420000" },
    .{ .type = "int[]", .value = "[111111, 222222, 333333, 666666, 555555]" },
    .{ .type = "int[]", .value = "[1, 2, 3, 4, 5, 6]" },
    .{ .type = "int[]", .value = "[1, 2, 3, 4, 5, 6]" },
    .{ .type = "int", .value = "0" },
    .{ .type = "int", .value = "0" },
    .{ .type = "float", .value = "0.0" },
    .{ .type = "float", .value = "0.0" },
    .{ .type = "byte", .value = "0x00" },
    .{ .type = "byte", .value = "0x00" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "string", .value = "\"\"" },
    .{ .type = "string", .value = "\"\"" },
    .{ .type = "int", .value = "4" },
    .{ .type = "int", .value = "0" },
    .{ .type = "int", .value = "0" },
    .{ .type = "int", .value = "5" },
    .{ .type = "int", .value = "0" },
    .{ .type = "int", .value = "0" },
    .{ .type = "int", .value = "4" },
    .{ .type = "int", .value = "0" },
    .{ .type = "int", .value = "0" },
    .{ .type = "int", .value = "5" },
    .{ .type = "int", .value = "0" },
    .{ .type = "int", .value = "0" },
    .{ .type = "int", .value = "5" },
    .{ .type = "int[][]", .value = "[[0, 0], [0, 0], [0, 0], [0, 0], [0, 0]]" },
    .{ .type = "int", .value = "5" },
    .{ .type = "int", .value = "2" },
    .{ .type = "int[][]", .value = "[[0, 0], [0, 0], [0, 0], [0, 0], [0, 0]]" },
    .{ .type = "int", .value = "5" },
    .{ .type = "int[]", .value = "[0, 0, 0, 0, 0]" },

    .{ .type = "string[]", .value = "[]" },
    .{ .type = "string[][]", .value = "[]" },
    .{ .type = "string[]", .value = "[\"hello\"]" },
    .{ .type = "string[]", .value = "[\"hello\"]" },
    .{ .type = "string[][]", .value = "[[\"hello\"]]" },
    .{ .type = "string[][]", .value = "[[\"hello\"], [\"world\"]]" },
    .{ .type = "string[]", .value = "[\"hello\"]" },
    .{ .type = "string[]", .value = "[\"world\"]" },
    .{ .type = "string[]", .value = "[\"hello\"]" },
    .{ .type = "string[]", .value = "[\"world\"]" },
    .{ .type = "string", .value = "\"hello\"" },
    .{ .type = "string[][]", .value = "[[]]" },
    .{ .type = "string[][]", .value = "[[\"hello\", \"world\"], [\"goodbye\", \"sun\"]]" },
    .{ .type = "string[][]", .value = "[]" },
    .{ .type = "string[][]", .value = "[[]]" },
    .{ .type = "string", .value = "\"Fluffy\"" },
    .{ .type = "Species", .value = ".LION" },
    .{ .type = "string", .value = "\"Sam\"" },
    .{ .type = "Species", .value = ".PENGUIN" },
    .{ .type = "string", .value = "\"Nemo\"" },
    .{ .type = "Species", .value = ".WHALE" },
    .{ .type = "Animal", .value = "{ animal_type: .FROG, name: \"Larry\" }" },
    .{ .type = "string", .value = "\"Larry\"" },
    .{ .type = "int", .value = "3" },
    .{ .type = "int", .value = "779" },
    .{ .type = "int", .value = "782" },
    .{ .type = "string", .value = "\"integer\"" },
    .{ .type = "string", .value = "\"float\"" },
    .{ .type = "int", .value = "3" },
    .{ .type = "int", .value = "0" },
    .{ .type = "int", .value = "3" },
    .{ .type = "int", .value = "0" },
    .{ .type = "int", .value = "3" },
    .{ .type = "float", .value = "0.0" },
    .{ .type = "int[]", .value = "[1, 2, 3, 4, 5, 6]" },
    .{ .type = "int[]", .value = "[0, 1, 2, 3]" },
    .{ .type = "int[]", .value = "[]" },
    .{ .type = "int[]", .value = "[10]" },
    .{ .type = "int", .value = "5" },
    .{ .type = "int", .value = "6" },
    .{ .type = "int", .value = "7" },
    .{ .type = "int", .value = "8" },
    .{ .type = "int", .value = "9" },
    .{ .type = "int", .value = "10" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "tetra", .value = "true" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "int", .value = "-58" },
    .{ .type = "string", .value = "\"I am alive\"" },
    .{ .type = "string", .value = "\"I am dead\"" },
    .{ .type = "string", .value = "\"I am alive\"" },
    .{ .type = "string", .value = "\"I am dead\"" },
    .{ .type = "int", .value = "0" },
    .{ .type = "float", .value = "0.0" },
    .{ .type = "byte", .value = "0x00" },
    .{ .type = "tetra", .value = "false" },
    .{ .type = "string", .value = "\"\"" },

    .{ .type = "int", .value = "1111" },
    .{ .type = "int", .value = "0" },
    .{ .type = "int", .value = "1110" },
    .{ .type = "int", .value = "33" },
    .{ .type = "int", .value = "113" },
    .{ .type = "int", .value = "13" },
    .{ .type = "string", .value = "\"hello\"" },
    .{ .type = "string", .value = "\"hello\"" },

    .{ .type = "string", .value = "\"end\"" },
};

// `std.tui`'s headless stream (`std/tui/tui.zig`): what `enter` writes, and
// what `leave` and the exit hook write.
const tui_enter = "\x1b[?1049h\x1b[?25l\x1b[?2004h";
const tui_restore = "\x18\x1b[?2026l\x1b[0m\x1b[?1006l\x1b[?1002l\x1b[?2004l\x1b[?25h\x1b[?1049l";

pub const expected_tui_events_results = [_]print_result{
    .{ .value = tui_enter ++ "\x1b[?1002h\x1b[?1006h" ++ tui_restore },
    .{ .value = "key .Char 'h'" },
    .{ .value = "key .Char 'i'" },
    .{ .value = "key .Char 'a' ctrl" },
    .{ .value = "key .Up '' ctrl" },
    .{ .value = "key .Char 'x' alt" },
    .{ .value = "key .Char 'a' shift ctrl" },
    .{ .value = "key .Char 'A' shift alt" },
    .{ .value = "key .F1 ''" },
    .{ .value = "key .F5 ''" },
    .{ .value = "key .Tab '' shift" },
    .{ .value = "key .Enter ''" },
    .{ .value = "key .Backspace ''" },
    .{ .value = "key .Char '日'" },
    .{ .value = "key .Char '本'" },
    .{ .value = "paste 'one" },
    .{ .value = "two'" },
    .{ .value = "mouse .Left .Press 4,2" },
    .{ .value = "mouse .Left .Release 4,2" },
    .{ .value = "mouse .None .Move 9,5" },
    .{ .value = "mouse .WheelDown .Press 0,0" },
    .{ .value = "key .Escape ''" },
    .{ .value = "the end of input, again" },
};

/// The whole screen of `tui_frames.doxa`, from an erase: the first present's
/// frame, and the one after `repaint`.
fn tuiWholeFrame(comptime title: []const u8) []const u8 {
    return "\x1b[?2026h\x1b[?25l\x1b[0m\x1b[2J" ++
        "\x1b[1;1H\x1b[1m" ++ title ++ "\x1b[1C\x1b[0;31m日本" ++
        "\x1b[2;1H\x1b[39m┌──┐\x1b[3;1H│\x1b[2C│\x1b[4;1H└──┘" ++
        "\x1b[24;79H\x1b[48;2;1;2;3m##" ++
        "\x1b[3;2H\x1b[?25h\x1b[0m\x1b[?2026l";
}

pub const expected_tui_frames_results = [_]print_result{
    .{
        .value = tui_enter ++
            tuiWholeFrame("Doxa") ++
            // One cell changes; the cursor hides while it does.
            "\x1b[?2026h\x1b[?25l\x1b[1;2H\x1b[1mO\x1b[3;2H\x1b[?25h\x1b[0m\x1b[?2026l" ++
            // A present that changes nothing writes nothing; then `repaint`.
            tuiWholeFrame("DOxa") ++
            // `hideCursor`.
            "\x1b[?2026h\x1b[?25l\x1b[?2026l" ++
            tui_restore,
    },
    .{ .value = "text returned 4, the rest is 23 rows from row 1" },
};

pub const expected_tui_quiet_results = [_]print_result{
    .{ .value = "screen 0x0" },
    .{ .value = "text 3" },
    .{ .value = "leave nothing" },
    .{ .value = "present { kind: .Other, res: \"NotOpenForWriting\" }" },
    .{ .value = "mouse { kind: .Other, res: \"NotOpenForWriting\" }" },
    .{ .value = "poll { kind: .Other, res: \"NotOpenForReading\" }" },
    .{ .value = "width 3 fit 6 0" },
    .{ .value = "next 3 0 4" },
    .{ .value = "previous 0 3 4" },
    .{ .value = tui_enter ++ "\x1b[?2026h\x1b[?25l\x1b[0m\x1b[2J\x1b[?2026l" ++ tui_restore },
    .{ .value = "screen 80x24" },
    .{ .value = "poll nothing" },
    .{ .value = "poll nothing" },
    .{ .value = "mouse nothing" },
};

pub const expected_tui_layout_results = [_]print_result{
    .{ .value = "cutTop(2) 0,0 10x2, rest 0,2 10x4" },
    .{ .value = "cutBottom(1) 0,5 10x1, rest 0,2 10x3" },
    .{ .value = "cutLeft(3) 0,2 3x3, rest 3,2 7x3" },
    .{ .value = "cutRight(9) 3,2 7x3, rest 3,2 0x3" },
    .{ .value = "cutTop(-1) 3,2 0x0, rest 3,2 0x3" },
    .{ .value = "inset(1) 1,1 8x4" },
    .{ .value = "inset(4) 4,3 2x0" },
    .{ .value = "inset(-2) -2,-2 14x10" },
    .{ .value = "center(4, 2) 3,2 4x2" },
    .{ .value = "center(40, 9) 0,0 10x6" },
    .{ .value = "rows(3) [0,0 4x3, 0,3 4x3, 0,6 4x4]" },
    .{ .value = "columns(3) [0,0 26x1, 26,0 27x1, 53,0 27x1]" },
    .{ .value = "columns(4) [0,0 0x1, 0,0 1x1, 1,0 1x1, 2,0 1x1]" },
    .{ .value = "columns(4) [0,0 1x1, 1,0 2x1, 3,0 1x1, 4,0 2x1]" },
    .{ .value = "rows(0) [], columns(-1) []" },
    .{ .value = "contains true true false false false" },
    .{ .value = "hollow inset(0) 5,5 0x0" },
    .{ .value = "hollow inset(-1) 4,4 2x2" },
    .{ .value = "hollow center(2, 2) 5,5 0x0" },
    .{ .value = "hollow contains false false" },
    .{ .value = "hollow cutBottom(3) 5,5 -4x0, rest 5,5 -4x0" },
};

pub const expected_tui_styles_results = [_]print_result{
    .{
        .value = tui_enter ++
            "\x1b[?2026h\x1b[?25l\x1b[0m\x1b[2J" ++
            // Each attribute alone, all six, then none: an attribute that
            // turns off resets first.
            "\x1b[1;1H\x1b[1mB\x1b[0;2mD\x1b[0;3mI\x1b[0;4mU\x1b[0;7mR\x1b[0;9mS\x1b[1;2;3;4;7ma\x1b[0mp" ++
            // A named color, a bright one, palette entries (one clamped),
            // 24-bit color (one clamped), gray, and the default.
            "\x1b[2;1H\x1b[31mr\x1b[39;104mb\x1b[38;5;200;49mi\x1b[39;40mk" ++
            "\x1b[38;2;255;0;128;49mc\x1b[39;48;2;1;2;3mg\x1b[90;49my\x1b[39md" ++
            // The five borders.
            "\x1b[3;1H┌─┐╔═╗╭─╮┏━┓+-+\x1b[4;1H└─┘╚═╝╰─╯┗━┛+-+" ++
            "\x1b[?2026l" ++
            tui_restore,
    },
};

pub const expected_string_byte_equality_results = [_]print_result{
    .{ .value = "true false true true false" },
    .{ .value = "true false true false true" },
    .{ .value = "false true false true false" },
    .{ .value = "false true false false true" },
    .{ .value = "true false true false false" },
    .{ .value = "false true false false true" },
    .{ .value = "false true false true true" },
    .{ .value = "false true false true false" },
    .{ .value = "false true false true false" },
    .{ .value = "false true false true false" },
    .{ .value = "false true false true false" },
    .{ .value = "true false false true" },
    .{ .value = "2" },
};

pub const expected_min_max_floor_results = [_]print_result{
    .{ .value = "int -4 3 5 9" },
    .{ .value = "byte 0x0F 0xF0 byte 240" },
    .{ .value = "float -2.5 1.5 1.5 3.0 float" },
    .{ .value = "nan 1.0 1.0 false" },
    .{ .value = "floor 1.0 -2.0 -0.0 10000000000000000000.0 -inf 2.0" },
    .{ .value = "constant 8 2 0x05 1.0 -1.0 14" },
    .{ .value = "clamped 10 20 30" },
};

pub const expected_string_slice_views_results = [_]print_result{
    .{ .value = "[hello] 5" },
    .{ .value = "[ell] 3" },
    .{ .value = "[lo] 2" },
    .{ .value = "[] 0" },
    .{ .value = "[] 0" },
    .{ .value = "[] 0" },
    .{ .value = "[o!] 2" },
    .{ .value = "c Y X [ab]" },
    .{ .value = "[b] [a] [Q] 1" },
    .{ .value = "z [] 0" },
    .{ .value = "Q []" },
    .{ .value = "h [g]" },
    .{ .value = "p mn o" },
    .{ .value = "w uv!" },
};

pub const expected_memory_string_append_in_place_results = [_]print_result{
    .{ .value = "[] 0" },
    .{ .value = "80" },
    .{ .value = "ab abX abY" },
    .{ .value = "162 abXa" },
    .{ .value = "babXaba" },
    .{ .value = "165" },
    .{ .value = "ggggg!" },
    .{ .value = "p qrs" },
    .{ .value = "fghijklmnopqrstuvwxyz0123456789" },
    .{ .value = "252 <><0><01><01 ><0123456789abcdefghij>" },
};

pub const expected_returned_calls_results = [_]print_result{
    .{ .value = "text 1, text 2, text 3" },
    .{ .value = "name 4, [\"x 5\", \"y\"], [\"shared 1\", \"global\"], [\"item 7\"], label 6" },
    .{ .value = "[6] <text 13> made 8, text 9, two 11, [\"one 10\"], last 12, text 14" },
    .{ .value = "{ kind: .Other, res: \"who 15\" }" },
    .{ .value = "{ kind: .Empty, res: \"no name\" }" },
    .{ .value = "{ kind: .Other, res: \"who 15\" }" },
    .{ .value = "[\"who 15\", \"who 15\", \"who 15!\"]" },
    .{ .value = "<who 15>" },
    .{ .value = "{ held: \"who 15\", box: { label: \"who 15\", items: [\"changed\", \"y\"] } }" },
    .{ .value = "{ label: \"who 15\", items: [\"who 15\"] }" },
    .{ .value = "{ kind: .Empty, res: \"none\" }" },
    .{ .value = "[{ kind: .Other, res: \"negative -2\" }, { kind: .Empty, res: \"no name\" }, \"text 3\", \"text 16\"]" },
    .{ .value = "[\"zzzzz\", { kind: .Empty, res: \"Empty\" }, \"text 4\", { kind: .Empty, res: \"no name\" }]" },
    .{ .value = "200020" },
};

pub const expected_string_search_and_return_results = [_]print_result{
    .{ .value = "-1 -1 -1 0 0" },
    .{ .value = "0 -1 -1 -1 0" },
    .{ .value = "0 1 3 4 0" },
    .{ .value = "7 7 -1 6 0" },
    .{ .value = "8 8 -1 8 0" },
    .{ .value = "-1 -1 -1 8 0" },
    .{ .value = "2 1 2" },
    .{ .value = "[ab][][cd] ab,,cdX" },
    .{ .value = "ab,,cd [] b,,cd" },
    .{ .value = "ab,,cd!Y [] b,,cd! ab,,cd!" },
};

pub const expected_string_loop_versions_results = [_]print_result{
    .{ .value = "9223372036854775807 -9223372036854775808 []" },
    .{ .value = "9223372036854775806 -9223372036854775805 []" },
    .{ .value = "9223372036854775807 -9223372036854775808 []" },
    .{ .value = "9223372036854775807 -9223372036854775808 []" },
    .{ .value = "9223372036854775807 -9223372036854775805 []" },
    .{ .value = "9223372036854775804 -9223372036854775808 []" },
    .{ .value = "9223372036854775807" },
};

pub const expected_overflow_loop_counter_limits_results = [_]print_result{
    .{ .value = "9223372036854775807 -9223372036854775808" },
};
