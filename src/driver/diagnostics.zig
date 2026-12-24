//! Compilation-phase failure policy: turn a phase error into a located
//! diagnostic and exit with the usage status.

const std = @import("std");
const reporting = @import("../utils/reporting.zig");
const Reporter = reporting.Reporter;
const errors = @import("../utils/errors.zig");
const ErrorCode = errors.ErrorCode;
const constants = @import("../common/constants.zig");

pub fn exitIfCompileErrors(reporter: *Reporter) void {
    if (reporter.hasCompileErrors()) {
        std.process.exit(constants.EXIT_CODE_USAGE);
    }
}

/// Fallback for a compilation phase that returned an error without emitting a
/// diagnostic of its own. A failure of the machine (memory, disk, permissions)
/// is said in words; anything else is a compiler bug, and its error name is
/// kept, quoted, for the bug report.
pub fn reportPhaseFailure(reporter: *Reporter, phase: []const u8, err: anyerror) void {
    if (errors.describeSystemError(err)) |words| {
        reporter.reportCompileError(null, ErrorCode.SYSTEM_ERROR, "the {s} phase failed: {s}", .{ phase, words });
        return;
    }
    reporter.reportCompileError(
        null,
        ErrorCode.INTERNAL_ERROR,
        "internal compiler error in the {s} phase (`{s}`). This is a compiler bug, not an error in the program",
        .{ phase, @errorName(err) },
    );
}
