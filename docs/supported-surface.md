# Doxa beta support

The beta freezes the language and tools described here. During the freeze,
changes focus on correctness, diagnostics, tests, documentation and packaging.
The language server is a preview. Terminal UI support is experimental.

## Platforms

| Platform | Architectures |
| --- | --- |
| Linux (GNU) | x64, arm64 |
| macOS | x64, arm64 |
| Windows | x64 |

Build from source with Zig **0.16.0**. Release trees include their own Zig,
runtime and standard library. Keep `bin/` and `lib/` together when moving them.
WASI and big-endian targets are outside the beta. On macOS, [fault
backtraces](debugging.md) need the cached object files. The runtime cannot
read a `.dSYM` bundle.

## Language

| Area | Supported behavior |
| --- | --- |
| [Types](getstarted/3-types.md) | `int`, `float`, `byte`, UTF-8 `string`, `nothing`, enums and four-valued [`tetra`](tetras.md) (`true`, `false`, `both`, `neither`). |
| [Arrays](arrays.md) | Dynamic `T[]` can grow. Fixed `T[N]` keeps its length, including in struct fields. Const literals are read-only, including nested elements. Conversions copy. Dynamic-to-fixed lengths must match at runtime. |
| [Structs](struct.md) | Construct with `$Type { ... }`. Fields, static functions and methods are private unless marked `public`. Methods have a `this` receiver. |
| [Unions](unions.md) and [groups](groups.md) | A union holds one member at a time. Groups name a set of enum, struct or group alternatives. Narrow a variable or a direct field such as `x.value` with `as` or `match`. |
| [Functions](getstarted/4-functions.md) and [aliases](alias.md) | Call functions directly. Using a function as a value gives `E5017`, and a type `E1040`. Use `^` at both the parameter and call site for exclusive, call-scoped mutation of a variable. |
| [Control flow](control.md) and [loops](loops.md) | `if`, `match`, `as`, composable `for` / `while` / `do`, `each`, `break`, `continue` and `return`. Use `each item in ^items` to update elements in place. |
| [Modules](modules.md) | Each file has a namespace. Use `module` for a namespace, `import` for selected names and `public` for exports and re-exports. |

### When an initializer is required

A struct starts with each field's default. Dynamic arrays start empty.
Fixed arrays default each element independently, including any elements
omitted from a short literal. A union starts with its first member's default.

Enums and groups require an explicit value (`E1030`). The same rule applies
whenever constructing a default would require one. For example, with
`enum Color { Red, Blue }`, `nothing | Color` can start as `nothing`, while
`Color | nothing` needs an initializer. A recursive default that would build
itself indefinitely is rejected with `E2034`.

Narrowing through `a.b.c` or `this.field` is deferred. Bind the value to a
local variable before narrowing it.

The compiler warns about unused variables, types, functions and
parameters (`W2006` to `W2008`). It does not warn about a value discarded in an `if` or
`as` block, or about an `as` binding unused because both branches return.

## Zig interoperability

See [Zig blocks](zig.md) for the supported signatures for inline blocks and
direct `.zig` imports. Zig runs as native code with the program's privileges.

- Scalars, strings, supported slices, enums and plain-data structs can cross
  the boundary. A Zig `bool` loses the extra states of a `tetra`.
  Use `[]const u8` for text and `[]const DoxaByte` for byte arrays.
- `void` and `DoxaError_Name!T` are result forms. A fallible result becomes
  a union of its payload and the named error: an enum, which is a closed set
  of errors, or a struct of an enum and a `string`, which takes any Zig error
  and keeps its name. The payload's type must differ from the error's.
- Pointers, mutable slices, arrays of structs and nested error unions are
  outside the signature matrix. Unsupported inline signatures produce a
  located diagnostic (`E7016`). Invalid Doxa type bindings use `E8002`.

## Standard library

Use `module std from @std()` or import individual modules. See the
[library guide](stdlib.md) for examples and the [generated API](stdlib-api.md)
for declarations.

| Status | Modules |
| --- | --- |
| Supported | `std.io`, `std.process`, `std.file`, `std.host`, `std.time`, `std.random`, `std.build`, `std.error`, `std.methods`, `std.json`, `std.math` |
| Supported with a limitation | [`std.http`](stdlib.md#http) supports server-side WebSockets. WebSocket clients are deferred. |
| Experimental | [`std.tui`](stdlib.md#tui) provides headless sessions under pipes. If either stdin or stdout is a terminal, `tui.enter()` fails with `Kind.Unsupported`. |

The public declarations of every supported module are frozen as of 2026-12-28:
names, parameters, result types, public struct fields and enum variants, as the
[generated API](stdlib-api.md) lists them. That includes `error.Kind` and the
client half of `std.http`. `std.tui` is not frozen. During the beta a frozen
declaration changes only to fix a defect that cannot be fixed behind it, and the
release notes say so.

## Language server preview

Start `doxa --lsp` over standard input and output. The server
requests full-document synchronization (`textDocumentSync.change = 1`).
Send the entire document on every change. All methods below use the
`textDocument/` prefix.

| Capability | Protocol methods |
| --- | --- |
| Document updates and diagnostics | `didOpen`, `didChange`, `didClose` and server-published `publishDiagnostics` |
| Editing | `completion`, `hover`, `signatureHelp`, `inlayHint` |
| Outline | `documentSymbol` |

Documents over 4 MiB receive a size diagnostic and skip analysis. A message
over 32 MiB is skipped and answered with an error. Edits that arrive faster
than they can be analyzed share one analysis of the latest text, and
`$/cancelRequest` drops a request that is still waiting.

Imports are read from disk, so save an imported file to see its changes. An
error in one is shown at the import. An unsaved `untitled:` document is not
analyzed.

### Planned after the beta

Go-to-definition, references, rename, code actions and semantic tokens are
coming, but not in the beta. Until then the server does not advertise them, and
requests for those methods return `Method not found` (`-32601`).
