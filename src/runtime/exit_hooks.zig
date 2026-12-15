//! Exit hooks: what a module needs done however the program ends, before the
//! ending writes anything. A module that changes something outside the
//! process puts it back this way: a terminal left in raw mode on the
//! alternate screen is restored before a fault's line prints, so the line
//! lands on the main screen of a terminal that echoes (`plan/terminal.md`).
//!
//! Any Zig in the program registers a hook with `doxa_on_exit`, and every
//! ending runs the table, newest first, at most once per process (`run`): the
//! entry's return (the generated root), `@exit` (`doxa_exit`), a fault
//! (`fault.report`), a crash (`fault.reportCrash`), a Zig panic (the `panic`
//! of every object's root), and the termination signals or console events
//! the first registration takes (`installTerminationHandlers`).
//! `instrument.flush` stays last.
//!
//! A hook may run in a signal handler, an exception filter or a console
//! control thread, so it must be async-signal-safe: no allocation, no lock,
//! nothing that waits. The table keeps the same rule where it is walked: it
//! is fixed, and `run` takes no lock.

const std = @import("std");
const builtin = @import("builtin");
const win32 = @import("win32.zig");

/// What a module registers: a function, never a closure.
pub const Hook = *const fn () callconv(.c) void;

/// The most hooks a process holds. A hook is a function, so a program holds
/// about one per module that restores something, and a table that fills is
/// a program bug: the registration that finds it full panics.
const capacity = 32;

var table: [capacity]Hook = undefined;
/// How many of `table`'s entries are written: stored after the entry, so a
/// walk that loads it reads only whole entries.
var published = std.atomic.Value(usize).init(0);
/// Held while a hook registers. It orders registrations against each other,
/// never against `run`, which a signal can start at any point.
var registering: std.atomic.Mutex = .unlocked;
/// Set by the first ending to run the hooks.
var ran = std.atomic.Value(bool).init(false);

/// Register `hook` to run on every ending. A hook already registered keeps
/// its place. The first registration installs the termination handlers, so
/// a program that registers none keeps the system's.
pub export fn doxa_on_exit(hook: Hook) callconv(.c) void {
    while (!registering.tryLock()) std.atomic.spinLoopHint();
    defer registering.unlock();
    const held = published.load(.monotonic);
    for (table[0..held]) |entry| if (entry == hook) return;
    if (held == capacity) std.debug.panic("doxa_on_exit: more than {d} exit hooks", .{capacity});
    table[held] = hook;
    published.store(held + 1, .release);
    if (held == 0) installTerminationHandlers();
}

/// Run every hook, newest first, unless an ending already has. Returns
/// whether this call ran them: a second ending, or a hook's own fault or
/// panic, finds them run and goes on with its report.
pub fn run() bool {
    if (ran.swap(true, .acq_rel)) return false;
    var index = published.load(.acquire);
    while (index > 0) {
        index -= 1;
        table[index]();
    }
    return true;
}

/// `run`, for the `panic` of each inline-Zig wrapper's root, which links
/// against the runtime rather than importing it.
pub export fn doxa_run_exit_hooks() callconv(.c) void {
    _ = run();
}

/// The runtime root's `panic`: the hooks, then Zig's own report.
pub fn panic(message: []const u8, first_trace_address: ?usize) noreturn {
    _ = run();
    std.debug.defaultPanic(message, first_trace_address);
}

// ── Termination ──
//
// A signal or console event that ends the process by default ends it with
// none of the endings above, so once a hook exists the runtime takes those
// too. It runs the hooks, then lets the process end as it would have: the
// signal raised again with its default action, the event passed on.

/// What a user or a terminal sends to end a process.
const termination_signals = [_]std.posix.SIG{ .INT, .TERM, .HUP, .QUIT };

fn installTerminationHandlers() void {
    switch (builtin.os.tag) {
        .linux, .macos => {
            var mask = std.posix.sigemptyset();
            for (termination_signals) |sig| std.posix.sigaddset(&mask, sig);
            const action: std.posix.Sigaction = .{
                .handler = .{ .handler = handleTermination },
                // Each blocks the others until the handler returns.
                .mask = mask,
                // Reset to the default action, so the signal raised again
                // ends the process the system's way.
                .flags = std.posix.SA.ONSTACK | std.posix.SA.RESETHAND,
            };
            for (termination_signals) |sig| {
                var current: std.posix.Sigaction = undefined;
                std.posix.sigaction(sig, null, &current);
                // An ignored signal stays ignored (`nohup`, a background
                // job), and one with a handler stays that handler's.
                if (current.handler.handler != std.posix.SIG.DFL) continue;
                std.posix.sigaction(sig, &action, null);
            }
        },
        .windows => _ = win32.SetConsoleCtrlHandler(handleConsoleControl, .TRUE),
        else => {},
    }
}

fn handleTermination(sig: std.posix.SIG) callconv(.c) void {
    // Another ending is running the hooks, or ran them: it ends the process.
    if (!run()) return;
    // The handler is reset, and the signal is blocked until it returns:
    // raised now, it then ends the process as it would have with no hook.
    std.posix.raise(sig) catch {};
}

fn handleConsoleControl(event: win32.DWORD) callconv(.winapi) win32.BOOL {
    _ = event;
    // FALSE passes the event on to the next handler, the system's unless the
    // program added one, which ends the process. TRUE: an ending is under
    // way, and it ends the process.
    return if (run()) .FALSE else .TRUE;
}
