const std = @import("std");
const testing = std.testing;

const programs = @import("programs.zig");

// Everything that drives the installed `doxa` binary. `build.zig` runs this
// executable as a plain process, after the unit and LSP roots, rather than
// through the test runner's `--listen` protocol: its suites spawn children for
// most of their runtime, and a protocol root's result is cached on its own
// executable, which knows nothing of the binary under test. `process.zig` is
// the only spawner, and the wiring check keeps it out of the protocol roots.

test "run pipeline" {
    try programs.check(testing.allocator, .run);
}

test "compile pipeline" {
    try programs.check(testing.allocator, .compile);
}

test "memcheck pipeline" {
    try programs.check(testing.allocator, .memcheck);
}

test "memtrace pipeline" {
    try programs.check(testing.allocator, .memtrace);
}

test {
    _ = @import("test_build_script.zig");
    _ = @import("test_cli.zig");
    _ = @import("test_docs.zig");
    _ = @import("test_docs_command.zig");
    _ = @import("test_emit.zig");
    _ = @import("test_exit_hooks.zig");
    _ = @import("test_lsp_session.zig");
    _ = @import("negative.zig");
    _ = @import("test_profile_report.zig");
    _ = @import("test_redirect.zig");
    _ = @import("test_shared_cache.zig");
    _ = @import("test_shim_cache.zig");
    _ = @import("test_tui_terminal.zig");
}
