// The unit root: in-process tests only. Its result is cached on this
// executable, so nothing here may drive the installed `doxa` binary; those
// suites live under `test/suites.zig`. `build.zig`'s wiring check fails the
// build for any test file, or `src` file declaring a test, that no root
// reaches through a `test` block like this one.
test {
    _ = @import("test/test_inline_zig.zig");
    _ = @import("test/test_lazy_modules.zig");
    _ = @import("test/test_hashing.zig");
    _ = @import("test/test_lexer.zig");
    _ = @import("test/test_parser.zig");
    _ = @import("test/test_profiler.zig");
    _ = @import("test/test_artifact_cache.zig");
    _ = @import("test/test_native_cpu_cache.zig");
    _ = @import("test/test_floored_arith.zig");
    _ = @import("test/test_overflow.zig");
    _ = @import("test/test_counters.zig");
    _ = @import("test/test_register_hir.zig");
    _ = @import("test/test_stdlib_catalog.zig");
    _ = @import("test/test_std_error.zig");
    _ = @import("test/test_module_graph.zig");
    _ = @import("src/lsp/internal_methods.zig");
    _ = @import("test/test_lsp_server.zig");
    _ = @import("src/analysis/consteval.zig");
    _ = @import("src/analysis/constant_folder.zig");
    _ = @import("src/analysis/semantic/types/unions.zig");
    _ = @import("src/cli/docs.zig");
    _ = @import("src/cli/guides.zig");
    _ = @import("src/cli/markdown.zig");
    _ = @import("src/common/type_spelling.zig");
    _ = @import("src/runtime/arrays.zig");
    _ = @import("src/runtime/numbers.zig");
    _ = @import("src/runtime/scope_arena.zig");
    _ = @import("src/runtime/clone.zig");
    _ = @import("src/runtime/fault.zig");
    _ = @import("src/runtime/memcheck.zig");
    _ = @import("src/build/inline_zig.zig");
    _ = @import("src/build/paths.zig");
    _ = @import("src/build/project_cache.zig");
    _ = @import("src/build/shared_cache.zig");
    _ = @import("src/instrument/report.zig");
    _ = @import("std/tui/input.zig");
    _ = @import("std/tui/screen.zig");
    _ = @import("std/tui/text.zig");
    _ = @import("std/tui/tui.zig");
}
