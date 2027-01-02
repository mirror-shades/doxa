//! The `doxa --help` text. docs/cli.md carries the same usage block, which
//! `test/test_cli.zig` checks.

const std = @import("std");

const text =
    \\Doxa Programming Language
    \\
    \\Usage:
    \\  doxa --version                  # Print the compiler version
    \\  doxa init [project-name]        # Scaffold a new Doxa project
    \\  doxa run [build options] <file.doxa> [-- <program arguments>]
    \\                                  # build.doxa is also looked for in the directories above
    \\  doxa compile [build options] [compile options] <file.doxa> -o <output>
    \\  doxa report <binary | file.doxa> [--json] [--cache-dir=<dir>]
    \\                                  # Show what --instrument / --emit-* found
    \\  doxa docs [name]                # Show the docs for a module, function, @intrinsic or guide
    \\  doxa docs --search <words>      # List everything in the docs that mentions them
    \\  doxa --lsp [--lsp-debug-io]     # Start the language server; optionally trace raw I/O
    \\  doxa --lsp-debug <file.doxa>    # Run the in-process LSP debug harness
    \\  doxa --help, -h                 # Show this help message
    \\
    \\Build options (run and compile):
    \\  --cache-dir=<dir>                 # Build cache directory (default: the project's, in the user's cache)
    \\  --opt-mode=<debug|safe|fast|small># Zig release mode for the runtime and link step
    \\  -O0..-O3 | --opt=0..3             # clang -O level for the program (-O2 == zig cc -O2)
    \\  --strip                           # Omit debug info (on by default: debugger, profiler, backtraces)
    \\  --include=<dir>                   # Module and header search path (-I<dir>); repeatable
    \\  --link=<name>                     # Link a native library (-l<name>); repeatable
    \\  --libdir=<dir>                    # Library search path (-L<dir>); repeatable
    \\  --framework=<name>                # Link a macOS framework; repeatable
    \\  --instrument=calls,lines,memtrace # Count calls / statements / memory by site; read with doxa report
    \\  --instrument=memcheck             # Fault on a use of reclaimed memory, or Zig writing its arguments
    \\  --large-array-kib=<n>             # Size in KiB at which an array gets its own pages (default: 1024)
    \\  --emit-complexity                 # Write static loop findings; read with doxa report
    \\  --emit-memory                     # Write where allocations live and every copy; read with doxa report
    \\  --emit-hir                        # Also write the register HIR (<stem>.hir) to cache
    \\  --emit-opt-ir                     # Also write optimized LLVM IR (<stem>.opt.ll) to cache
    \\  --emit-asm                        # Also write target assembly (<stem>.s) to cache
    \\  --profile                         # Print a per-phase compilation profile
    \\  --profile-out=<path>              # Also write the profile as JSON to <path>
    \\  --debug-<stage>                   # Print debug output for lexer, parser or memory
    \\  --debug-verbose                   # Print debug output for all three stages
    \\
    \\Compile options:
    \\  -o, --output <path>               # Output executable path (required)
    \\  --arch=<arch>                     # Target CPU architecture (default: host)
    \\  --os=<os>                         # Target operating system (default: host)
    \\  --abi=<abi>                       # Target ABI (optional)
    \\
    \\Examples:
    \\  doxa run file.doxa
    \\  doxa compile file.doxa -o bin/myapp
    \\  doxa compile file.doxa -o bin/myapp --arch=x86_64 --os=linux -O2
    \\
;

pub fn print() void {
    std.debug.print("{s}", .{text});
}
