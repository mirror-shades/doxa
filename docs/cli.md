# Installing and using Doxa

## Install a release

On Linux x64 and arm64 with glibc, this installs the latest release for the
current user:

```sh
curl -fsSL https://raw.githubusercontent.com/mirror-shades/doxa/master/scripts/install.sh | sh
```

It checks the archive's SHA-256 digest, extracts it to
`~/.local/share/doxa/<version>` and links `~/.local/bin/doxa` to it. Put
`DOXA_VERSION=0.5.0` before `sh` to choose the version, and `DOXA_INSTALL_DIR` or
`DOXA_BIN_DIR` to choose the directories. Older versions stay until you delete
them. To uninstall, delete the link and the directory.

### From an archive

Download the archive for your OS and CPU from [GitHub Releases](https://github.com/mirror-shades/doxa/releases).
Windows x64 uses `.zip`. Linux and macOS each have `.tar.gz` builds for
`x64` and `arm64`. Compare the archive's SHA-256 digest with its entry in
`SHA256SUMS` using `Get-FileHash` on Windows, `sha256sum` on Linux, or
`shasum -a 256` on macOS.

Extract the whole archive and add the extracted directory's `bin` to
`PATH`. Keep `bin` and `lib` together when moving Doxa, and extract an upgrade
into a new directory: files an older version left behind could still be imported.
The compiler finds its standard library, runtime sources, and bundled Zig
relative to its own executable. No separate Zig installation is needed.

### First project

```sh
doxa --version
doxa init example
cd example
doxa run src/main.doxa
```

## Read the docs offline

`doxa docs` shows the documentation in the terminal. It comes with the install,
so it needs no network and always describes the version you have.

```sh
doxa docs                    # what there is: modules, intrinsics and guides
doxa docs http               # everything in `std.http`, one line each
doxa docs http.readRequest   # one function, method or type
doxa docs @slice             # an intrinsic
doxa docs arrays             # a guide
doxa docs match              # what the guides say about a keyword
doxa docs control#defer      # one section of a guide
doxa docs --search timeout   # everything that mentions a word
```

`math` and `methods` are both a module and a guide. The plain name is the
module, and `math.md` is the guide.

On Linux and macOS, text longer than the screen opens in `$PAGER`, or in `less`
without one. Set `PAGER` to an empty string to print it instead, and `NO_COLOR`
to turn styles off. Output to a pipe or a file is plain text.

## Usage

```bash
Usage:
  doxa --version                  # Print the compiler version
  doxa init [project-name]        # Scaffold a new Doxa project
  doxa run [build options] <file.doxa> [-- <program arguments>]
                                  # build.doxa is also looked for in the directories above
  doxa compile [build options] [compile options] <file.doxa> -o <output>
  doxa report <binary | file.doxa> [--json] [--cache-dir=<dir>]
                                  # Show what --instrument / --emit-* found
  doxa docs [name]                # Show the docs for a module, function, @intrinsic or guide
  doxa docs --search <words>      # List everything in the docs that mentions them
  doxa --lsp [--lsp-debug-io]     # Start the language server; optionally trace raw I/O
  doxa --lsp-debug <file.doxa>    # Run the in-process LSP debug harness
  doxa --help, -h                 # Show this help message

Build options (run and compile):
  --cache-dir=<dir>                 # Build cache directory (default: the project's, in the user's cache)
  --opt-mode=<debug|safe|fast|small># Zig release mode for the runtime and link step
  -O0..-O3 | --opt=0..3             # clang -O level for the program (-O2 == zig cc -O2)
  --strip                           # Omit debug info (on by default: debugger, profiler, backtraces)
  --include=<dir>                   # Module and header search path (-I<dir>); repeatable
  --link=<name>                     # Link a native library (-l<name>); repeatable
  --libdir=<dir>                    # Library search path (-L<dir>); repeatable
  --framework=<name>                # Link a macOS framework; repeatable
  --instrument=calls,lines,memtrace # Count calls / statements / memory by site; read with doxa report
  --instrument=memcheck             # Fault on a use of reclaimed memory, or Zig writing its arguments
  --large-array-kib=<n>             # Size in KiB at which an array gets its own pages (default: 1024)
  --emit-complexity                 # Write static loop findings; read with doxa report
  --emit-memory                     # Write where allocations live and every copy; read with doxa report
  --emit-hir                        # Also write the register HIR (<stem>.hir) to cache
  --emit-opt-ir                     # Also write optimized LLVM IR (<stem>.opt.ll) to cache
  --emit-asm                        # Also write target assembly (<stem>.s) to cache
  --profile                         # Print a per-phase compilation profile
  --profile-out=<path>              # Also write the profile as JSON to <path>
  --debug-<stage>                   # Print debug output for lexer, parser or memory
  --debug-verbose                   # Print debug output for all three stages

Compile options:
  -o, --output <path>               # Output executable path (required)
  --arch=<arch>                     # Target CPU architecture (default: host)
  --os=<os>                         # Target operating system (default: host)
  --abi=<abi>                       # Target ABI (optional)

Examples:
  doxa run file.doxa
  doxa compile file.doxa -o bin/myapp
  doxa compile file.doxa -o bin/myapp --arch=x86_64 --os=linux -O2
```

## Building projects

Builds are ordinary Doxa programs driven by the standard-library build module.
`doxa init <name>` creates a new directory with `build.doxa` and `src/main.doxa`.
Use a single name of up to 255 ASCII letters, digits, underscores or hyphens.
Leading hyphens and Windows device names are reserved.

The first build compiles the runtime and the standard library's Zig code, which
takes a while. Those objects are kept in a cache shared by all your projects:
`~/.cache/doxa` on Linux (or under `$XDG_CACHE_HOME`), `~/Library/Caches/doxa`
on macOS and `%LOCALAPPDATA%\doxa\cache` on Windows. Set
`DOXA_SHARED_CACHE_DIR` to put it elsewhere. The bundled Zig keeps its own cache in
`~/.cache/zig` (`%LOCALAPPDATA%\zig` on Windows, or `ZIG_GLOBAL_CACHE_DIR`), which
moves beside Doxa's when it cannot be written, so a build needs no home
directory. The shared cache is safe to delete, though on
macOS the debug information of binaries already built is read from it.

Doxa compiles missing standard-library Zig wrappers together. Projects importing
the same modules in any order can reuse the resulting object. A project that
adds modules can reuse the whole batch and compile just the additions. A project
that needs only part of a batch may have to compile that part once.

Run `doxa init` without a name to use the current directory. If it contains
other files, confirm with `y` or `yes`. An existing `src` or `build.doxa`
always stops initialization. From anywhere in the project, build with

```bash
doxa run build.doxa
```

When the working directory has no `build.doxa`, this runs the nearest one in a
directory above. From outside the project, name it:
`doxa run path/to/build.doxa`.

The script declares artifacts against a `build.Context`, then calls
`build.execute(c)`, which invokes the compiler for each artifact. If one fails,
the script ends with the compiler's exit code. Paths in the script are relative
to the script's own directory, so it builds the same from anywhere. The compiler checks the program and
its imports on every build. Concurrent builds that need the
same missing object wait for one compilation on filesystems with locking.

For ordinary builds, the compiler also reuses an existing executable when the
link inputs and output files still match. Deleting the binary or its separate
debug file causes a fresh link. Builds with `--link`, `--libdir` or `--framework`
always relink so changes to external libraries take effect. See
[build profiling](performance.md#build-profiling) to check what ran.

### The project's cache

A project's own objects, and the binaries `doxa run` starts, go in
`projects/<name>-<hash>` in the shared cache's directory, so nothing is left in
the project. The project is the nearest directory at or above the source file
with a `build.doxa`, or the file's own directory if there is none; where `doxa`
is called from makes no difference. `--cache-dir` uses another directory. Caches
whose project was deleted, or not built for 30 days, are deleted when a new
project is first built, and any of them is safe to delete by hand.

If the shared cache cannot be written, both go in a `.doxa-cache` in the project.

Cross-compiling names the output for the target OS, not the host: `--os=windows`
appends `.exe`, `--os=linux` does not. A cross target must name both its
architecture and OS (`--arch=`/`--os=`); missing components are a compile error
rather than a silent host default.
