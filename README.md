# Doxa Programming Language  
[Documentation](https://mirror-shades.github.io/doxa/)  
[![Ask DeepWiki](https://deepwiki.com/badge.svg)](https://deepwiki.com/mirror-shades/doxa)

Doxa is high level, statically typed, memory managed language. It has a highly readable and consistant syntax aimed at reducing cognative load, and producing code which is simple and aesthetic. It features a novel memory management system based on arena allocation. It eschews privleged error and optional channels in favor of robust type union and narrowing system. It interfaces with Zig, which brings along all of Zig's C interoperability.

Doxa is inspired by Nagarjuna's four cornered logic, known as Catuṣkoṭi. Doxa does not use bools but instead a novel logical type called a tetra. A tetra (short for tetralemma) has four possible states or corners:

```
P (true)
-¬ P (false)
-P ∧ ¬ P (both)
-¬ ( P ∨ ¬ P ) (neither)
```

## Install a release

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

```sh
doxa --version
doxa init example
cd example
doxa run src/main.doxa
```

## Usage

```bash
Usage:
  doxa --version                  # Print the compiler version
  doxa init [project-name]        # Scaffold a new Doxa project
  doxa run [build options] <file.doxa> [-- <program arguments>]
  doxa compile [build options] [compile options] <file.doxa> -o <output>
  doxa report <binary> [--json] [--cache-dir=<dir>]
                                  # Show what --instrument / --emit-* found
  doxa --lsp [--lsp-debug-io]     # Start the language server; optionally trace raw I/O
  doxa --lsp-debug <file.doxa>    # Run the in-process LSP debug harness
  doxa --help, -h                 # Show this help message

Build options (run and compile):
  --cache-dir=<dir>                 # Build cache directory (default: .doxa-cache)
  --opt-mode=<debug|safe|fast|small># Zig release mode for the runtime and link step
  -O0..-O3 | --opt=0..3             # clang -O level for the program (-O2 == zig cc -O2)
  --strip                           # Omit debug info (on by default: debugger, profiler, backtraces)
  --include=<dir>                   # Module and header search path (-I<dir>); repeatable
  --link=<name>                     # Link a native library (-l<name>); repeatable
  --libdir=<dir>                    # Library search path (-L<dir>); repeatable
  --framework=<name>                # Link a macOS framework; repeatable
  --instrument=calls,lines,memtrace # Count calls / statements / memory by site; read with doxa report
  --instrument=memcheck             # Fault on a read of memory an arena reclaimed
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

### Building projects

Builds are ordinary Doxa programs driven by the standard-library build module.
`doxa init <name>` creates a new directory with `build.doxa` and `src/main.doxa`.
Use a single name of up to 255 ASCII letters, digits, underscores or hyphens.
Leading hyphens and Windows device names are reserved.

The first build compiles the runtime and the standard library's Zig code, which
takes a while. Those objects are kept in a cache shared by all your projects:
`~/.cache/doxa` on Linux (or under `$XDG_CACHE_HOME`), `~/Library/Caches/doxa`
on macOS and `%LOCALAPPDATA%\doxa\cache` on Windows. Set
`DOXA_SHARED_CACHE_DIR` to put it elsewhere. If it cannot be written, they go in
the project's own `.doxa-cache`. The bundled Zig keeps its own cache in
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
always stops initialization. From the project directory, build with

```bash
doxa run build.doxa
```

The script declares artifacts against a `build.Context`, then terminates with
`build.execute(c)`, which invokes the compiler for each artifact and propagates
the result through the process exit code. The compiler checks the program and
its imports on every build. It keeps the program's object and its own inline
Zig objects in `.doxa-cache` (or `--cache-dir`). Concurrent builds that need the
same missing object wait for one compilation on filesystems with locking.

For ordinary builds, the compiler also reuses an existing executable when the
link inputs and output files still match. Deleting the binary or its separate
debug file causes a fresh link. Builds with `--link`, `--libdir` or `--framework`
always relink so changes to external libraries take effect. See
[build profiling](docs/performance.md#build-profiling) to check what ran.

Cross-compiling names the output for the target OS, not the host: `--os=windows`
appends `.exe`, `--os=linux` does not. A cross target must name both its
architecture and OS (`--arch=`/`--os=`); missing components are a compile error
rather than a silent host default.

### Building from source

Use Zig 0.16.0 to build from source. The build takes the matching distribution
from `external/` and strips its versioned top directory directly into
`lib/zig/`. Unix distributions require `tar` or `bsdtar` with xz support.

compile from source and run a file

```bash
zig build run -- run ./path/to/file.doxa
```

for consistent results be sure to build before running compiler tests

```bash
zig build
zig build test
```

The Zig fuzzer targets the lexer, parser and inline-Zig sanitizer. Its host
support is Linux only:

```bash
zig build test --fuzz       # run the tests, then fuzz indefinitely
zig build fuzz --fuzz=1000  # bounded run of 1000 iterations per target
```

`zig build fuzz` without `--fuzz` runs the seed corpus as ordinary tests.

[Compiler architecture](docs/architecture.md) describes the stages and which file
owns each decision.

### Releasing Doxa

Use **Actions → Release → Run workflow** to rehearse a version on a branch.
The rehearsal runs CI and tests the archives on all five platforms. It leaves
the packages and checksums in the `doxa-release` Actions artifact for seven days.

To publish, push a new version tag on the intended commit, for example

```sh
git tag -a v0.5.0-alpha.1 -m "Doxa 0.5.0-alpha.1"
git push origin v0.5.0-alpha.1
```

Use `vMAJOR.MINOR.PATCH` with an optional SemVer prerelease suffix and no
build metadata. The tag supplies the version printed by `doxa --version`.
Leave `build.zig.zon` at `0.0.0-dev` for unversioned builds. Once CI and all
five archive tests pass, the workflow publishes the tested files and
`SHA256SUMS` with generated notes. Tags with a suffix such as `-alpha.1`
create GitHub prereleases.

To build the same packages locally, use an empty output directory and
Python 3.11 or newer for compression. This command writes archives under
`release-out/dist/` and makes no changes to GitHub.

```sh
zig build compress "-Dversion=0.5.0-alpha.1" "-Doutput-dir=release-out"
```

## Native Types

Doxa is based upon a very small number of types with enums, structs, and type unions providing a huge degree of flexibility to how these core types can be used. Exhaustive match statements and union type narrowing allow for extremly simple yet powerful error handling patterns that takes the idea of errors as values very literally.

### Scalar

- int (64-bit integer)
- float (64-bit float)
- byte (8-bit uint hex literal)
- string
- enum
- tetra (four-value logic unit)
- nothing (void type)

### Composite

- array (homogeneous)
- struct
- group
- union

## Known limitations

See [Beta support](docs/supported-surface.md) for the platform, language,
standard library and editor support matrix.

- `std.tui` is **experimental** in beta. Only headless sessions under pipes
  are supported; when stdin or stdout is a real terminal, `tui.enter()` fails with
  `Kind.Unsupported` because the POSIX and Windows terminal backends are
  deferred. See [Standard Library](docs/stdlib.md#tui).
- The LSP server is a **beta preview** supporting full-document sync, completion,
  hover, signature help, inlay hints, and document symbols. Definition,
  references, rename, code actions, and semantic tokens are not implemented.
- On macOS, fault backtraces read the cache's object files rather than the
  `.dSYM`, so a binary moved to another machine or run after its cache is
  cleared prints its fault line without a backtrace. See
  [Debugging](docs/debugging.md).
- Inline `zig` blocks are compiled into the program as native code and are not
  sandboxed. The supported signature matrix is documented in
  [Zig blocks](docs/zig.md); unsupported composite and fallible edge cases are
  outside the beta surface.
- Client WebSockets (`ws://` / `wss://`) are not available yet; server-side
  WebSockets are supported (see [Standard Library](docs/stdlib.md#http)).
- WASI-only standard-library gaps and debug-info formats beyond the documented
  ones are deferred.

## Roadmap

Deferred to post-beta:

- Structural performance work: contiguous array-of-struct storage, typed struct
  layouts, static escape/rehome analysis, copy-free returns, and further LLVM
  visibility work. See [Performance](docs/performance.md).
- Advanced LSP features: go-to-definition, references, rename, code actions,
  and semantic tokens.
- Full terminal backends for `std.tui` (POSIX termios/size/SIGWINCH and
  Windows console/code page/input).
- Remaining inline-Zig composite and fallible edge cases beyond the documented
  matrix.
- WASI-only standard-library gaps and additional debug-info formats, including
  reading `.dSYM` in fault backtraces.
- Broader standard-library failure-path tests and documentation coverage.


## Example

```solidity
module std from @std()

# a brainfuck interpreter implemented in doxa
# mirror-shades

function getInput() returns byte {
    const value is std.io.inputByte() as byte else {
        # end of input: report NUL so `,` can terminate a read loop
        return 0x00
    }
    return value
}

function findClosingBracket(scan :: string, open :: int) returns int {
    var depth :: int
    var cursor :: int is open
    while cursor < @length(scan) do cursor += 1 {
        if scan[cursor] == "[" then depth += 1
        if scan[cursor] == "]" then {
            depth -= 1
            if depth == 0 then return cursor
        }
    }
    return open
}

function startLoop(scan :: string, tape :: byte[], tp :: int, ^loopSpot :: int[], ^loops :: int, ^ip :: int) {
    if tape[tp] == 0 then {
        ip is findClosingBracket(scan, ip)
        return
    }
    if loops > 0 then {
        if loopSpot[loops - 1] == ip then return
    }
    if @length(loopSpot) == loops then {
        @push(loopSpot, ip)
    } else {
        loopSpot[loops] is ip
    }
    loops += 1
}

function endLoop(loopSpot :: int[], ^loops :: int, ^ip :: int, tape :: byte[], tp :: int) {
    if loops >= 0 then {
        if tape[tp] == 0 then {
            loops -= 1
        } else {
            const loopPointer is loops - 1
            ip is loopSpot[loopPointer]
            # cancels the ip += 1 from the main loop
            ip -= 1
        }
    }
}

function checkClosingBracket(scan :: string) returns tetra {
    var pointer :: int
    var openBrackets :: int
    while pointer < @length(scan) do pointer += 1 {
        if scan[pointer] == "[" then openBrackets += 1
        if scan[pointer] == "]" then openBrackets -= 1
        if openBrackets < 0 then return false
    }
    return(openBrackets == 0)
}

function interpret(scan :: string) returns byte[] {
    const tapeSize is 30000
    var tape :: byte[tapeSize]
    var loops :: int
    var loopSpot :: int[]
    var tp :: int
    var ip :: int
    var output :: byte[]

    const scanLength is @length(scan)

    var closedBrackets :: tetra is checkClosingBracket(scan)
    @assert(closedBrackets, "Unmatched brackets")

    while(ip < scanLength) do ip += 1 {
        match scan[ip] {
            ">" then tp += 1,
            "<" then tp -= 1,
            "+" then tape[tp] += 0x01,
            "-" then tape[tp] -= 0x01,
            "." then @push(output, tape[tp]),
            "," then tape[tp] is getInput(),
            "[" then startLoop(scan, tape, tp, ^loopSpot, ^loops, ^ip),
            "]" then endLoop(loopSpot, ^loops, ^ip, tape, tp),
            else @print("Unrecognized Token: {scan[ip]}\n"),
        }
    }

    return output
}

public entry function main() {
    const argc is std.process.argc()
    if argc < 2 then @panic("usage: bf <source>")

    const source is std.process.argv(1) as string else {
        @panic("bad argv")
        return
    }

    const output is interpret(source)
    @print(@pack(output))
}
```
