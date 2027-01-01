# Doxa Programming Language  
[Documentation](https://mirror-shades.github.io/doxa/)  
[![Ask DeepWiki](https://deepwiki.com/badge.svg)](https://deepwiki.com/mirror-shades/doxa)

### NOTE: DOXA IS IN BETA
### PLEASE EXPECT BUGS
### NOT RECOMMENDED FOR PRODUCTION CODE

## Download the latest release
[Download page](https://github.com/mirror-shades/doxa/releases/latest)

Install for Linux:
```sh
curl -fsSL https://raw.githubusercontent.com/mirror-shades/doxa/master/scripts/install.sh | sh
```
[Installing and using Doxa](docs/cli.md) covers Windows and macOS, the `doxa`
commands and building projects.

The documentation comes with the install: `doxa docs` shows it in the terminal,
offline.

Doxa is a high level, statically typed language with automated region-based memory management. It features a highly readable and consistent syntax aimed at reducing cognitive load and producing compact and readable code. It features a lexical memory management system based on arena allocation, allowing for users to retain a high level of memory management without the use of allocators or garbage collection. There are no error or optional channels; both are handled with type unions and narrowing. It interfaces directly with Zig, and through it with C.

Doxa is inspired by Nagarjuna's four cornered logic, known as Catuṣkoṭi. Doxa does not use bools but instead a novel logical type called a tetra. A tetra (short for tetralemma) has four possible states or corners:

```text
P (true)
-¬ P (false)
-P ∧ ¬ P (both)
-¬ ( P ∨ ¬ P ) (neither)
```

## Native Types

Doxa is based upon a very small number of types with enums, structs, and type unions providing a huge degree of flexibility to how these core types can be used. Exhaustive match statements and union type narrowing allow for extremely simple yet powerful error handling patterns that take the idea of errors as values very literally.

### Scalar

- int (64-bit integer)
- float (64-bit float)
- byte (8-bit unsigned integer)
- string
- enum
- tetra (four-value logic unit)
- nothing (void type)

### Composite

- array (homogeneous)
- struct
- group
- union

### Building from source

Use Zig 0.16.0 to build from source. The build takes the matching distribution
from `external/` and strips its versioned top directory directly into
`lib/zig/`. Unix distributions require `tar` or `bsdtar` with xz support.

Compile from source and run a file:

```bash
zig build run -- run ./path/to/file.doxa
```

Run the compiler's tests, which also check the code in this README and the docs:

```bash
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
owns each decision. [Releasing Doxa](docs/releasing.md) covers publishing a version.

## Known limitations

See [Beta support](docs/supported-surface.md) for the platform, language,
standard library and editor support matrix.

- `std.tui` is **experimental** in beta. Only headless sessions under pipes
  are supported; when stdin or stdout is a real terminal, `tui.enter()` fails with
  `Kind.Unsupported` because the POSIX and Windows terminal backends are
  deferred. See [Standard Library](docs/stdlib.md#tui).
- The LSP server is a **beta preview** supporting full-document sync, completion,
  hover, signature help, inlay hints, and document symbols. Go-to-definition,
  references, rename, code actions, and semantic tokens are planned for after
  the beta; see the [Roadmap](#roadmap).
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
- `std.json` works on one document at a time. Parsing another makes the nodes
  of the earlier one read as `Kind.Invalid`, and only one can be written at
  once. See [Standard Library](docs/stdlib.md#json).
- On Linux, an output or `--cache-dir` path under a directory that does not
  exist in `/proc` (`-o /proc/x/y`) makes `doxa` hang instead of reporting an
  error.
- WASI is not supported: the runtime does not compile for it. Debug-info
  formats beyond the documented ones are deferred.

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
- WASI, and additional debug-info formats, including reading `.dSYM` in fault
  backtraces.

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

# Forward scan from an opening `[` to its matching `]`. Bracket balance is
# validated up front, so a match always exists.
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

# `loops` is the current nesting depth and `loopSpot` holds the opening `[`
# position for each depth. A jump-back lands on the `[` again, so a repeat visit
# at the current depth's own slot is a no-op; every other `[` records its slot
# (growing the stack only when a deeper level is opened for the first time).
# A loop whose cell is zero is skipped by jumping straight to its closing `]`.
function startLoop(scan :: string, cell :: byte, ^loopSpot :: int[], ^loops :: int, ^ip :: int) {
    if cell == 0 then {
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

function endLoop(loopSpot :: int[], ^loops :: int, ^ip :: int, cell :: byte) {
    if loops >= 0 then {
        if cell == 0 then {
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
        # a cell wraps around, so `+%` and `-%`: 255 + 1 is 0, and 0 - 1 is 255
        match scan[ip] {
            ">" then tp += 1,
            "<" then tp -= 1,
            "+" then tape[tp] +%= 0x01,
            "-" then tape[tp] -%= 0x01,
            "." then @push(output, tape[tp]),
            "," then tape[tp] is getInput(),
            "[" then startLoop(scan, tape[tp], ^loopSpot, ^loops, ^ip),
            "]" then endLoop(loopSpot, ^loops, ^ip, tape[tp]),
            # any other character is a comment
            else {},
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
