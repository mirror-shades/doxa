# Zig blocks

`zig` blocks are embedded Zig modules.

Zig can be brought into a Doxa program two ways, both subject to the same rules below:

- **Inline block** — `zig <Name> { ... }` defines module `<Name>` directly in the `.doxa` source.
- **File import** — `module <Alias> from "<path>.zig"` imports an external `.zig` file as module `<Alias>`.

Both forms are validated by the same extractor and lower to the same code generation and ABI path, so `<Name>.func(...)` calls behave identically regardless of form.

## File imports

<!-- given mathutil.zig
pub fn double(x: i64) i64 {
    return x * 2;
}
-->
```doxa
module Math from "mathutil.zig"

const n is Math.double(21)
```

- The import alias (`Math`) names the module; calls use `Alias.func(...)`.
- The path resolves relative to the importing `.doxa` file, like any other `module ... from` import.
- The file may hold any top-level Zig, and may import other files (see
  [Importing Zig files](#importing-zig-files)). Its exported functions whose
  signatures follow rule 2 below become the module's functions. Every other
  declaration stays private to the file, so calling one reports that the module
  does not declare it (`E6009`). Zig checks the rest of the file, and its errors
  are `E7015`.
- Edits to the imported `.zig`, and to any file it imports in turn, are picked up automatically on the next build — the generated module is content-hashed (together with the toolchain, target, and optimization level) and rebuilt whenever any of those changes, so no manual cache clearing is needed.

## Importing Zig files

Both forms may `@import` other `.zig` files and call into them. An inline block
imports a file beside the `.doxa` file that declares it:

<!-- given calc/engine.zig
pub fn twice(x: i64) error{Negative}!i64 {
    if (x < 0) return error.Negative;
    return x * 2;
}
-->
```doxa
enum Fail { Negative }

zig Calc {
    const engine = @import("calc/engine.zig");

    pub fn twice(x: i64) DoxaError_Fail!i64 {
        return engine.twice(x);
    }
}
```

A `.zig` file loaded with `module ... from` imports a file beside itself, so
several such files can share one:

```zig
// host.zig, loaded with `module host from "./host.zig"`
const wire = @import("wire.zig");

pub fn header(size: i64) i64 {
    return wire.header(size);
}
```

- The path resolves relative to the importing file: the `.doxa` file that
  declares the block, or the `.zig` file that spells it, wherever the `.doxa`
  file is. It may lead into a folder or out of one (`../wire.zig`), and may name
  a `.zon` file. It cannot hold `=` or `\`.
- A file that is not there is reported (`E7001`) at the block, or where a `.zig`
  file spells it.
- The imported file is plain Zig: any top-level declarations, its own state,
  and imports of further files, which may import each other or a `.zig` module
  back. It names no Doxa type, not even `DoxaByte`; the block or the `.zig`
  module is its Doxa surface. So an engine can keep its own Zig
  error sets. When the block's `DoxaError_<path>` names an enum, Zig checks, by
  name, that every error passed on is one of its variants; when it names a
  struct, any error passes (see [Error model](#error-model)).
- **State is not shared between Doxa modules.** Each block and each `.zig`
  module is an object of its own, with its own copy of every file it reaches.
  Two that import the same `wire.zig` each have their own of its top-level
  `var`s, while the files one of them reaches all see the same one. The same
  goes for a `.zig` module that another imports: the importer has a copy, apart
  from the module Doxa calls. Keep state that must be shared in one module, and
  reach it through Doxa.
- An `export` in a file that two of them import is defined twice, which the
  linker refuses. `pub` is enough for an importer.
- Each imported file is compiled as a Zig module of its own, read in place. Its
  content, and that of every file it imports in turn, keys the object, so an
  edit to any of them rebuilds it. A file read with `@embedFile` does not key
  it.
- A Zig compile error in an imported file is reported at that file's line
  (`E7015`).

A block that imports a file is the form to use when Zig that deserves a file of
its own must name a Doxa type (`std.http` is one): a `.zig` file has no Doxa
bindings, so only a block can name a `DoxaEnum_`, `DoxaStruct_` or
`DoxaError_`.

## Current source-level rules

1. The top level of an inline block is restricted to:
- `const X = @import("...");`
- `const X = @cImport({ ... });`
- `fn ... { ... }`
- `extern fn ...;`, not exported, for the block's own functions to call

2. Function signatures are restricted to Doxa-compatible types:
- Doxa `int` <-> Zig `i64`
- Doxa `float` <-> Zig `f64`
- Doxa `byte` <-> Zig `u8`
- Doxa `tetra` <-> Zig `bool` (lossy at boundary)
- Doxa `nothing` <- Zig `void`, as a result only
- Doxa `string` <-> Zig `[]const u8`
- Doxa `int[]` <-> Zig `[]const i64`
- Doxa `float[]` <-> Zig `[]const f64`
- Doxa `tetra[]` <-> Zig `[]const bool` (each element converted as a lone `tetra` is)
- Doxa `byte[]` <-> Zig `[]const DoxaByte` (`DoxaByte` is an injected alias for `u8`)
- Doxa `string[]` <-> Zig `[]const []const u8`
- Doxa `T[][]` <-> additional `[]const` levels (nesting is unlimited)
- Doxa `enum` <-> Zig `DoxaEnum_<name>` (an injected alias for `i64`; the value is the variant's discriminant)
- Doxa `enum[]` <-> Zig `[]const DoxaEnum_<name>`
- Doxa `struct` <-> Zig `DoxaStruct_<name>` (see [Structs](#structs))
- Doxa `T | <enum>` or `T | <struct>` <- Zig `DoxaError_<name>!T`, as a result only (see [Error model](#error-model))

Arrays of scalars, strings, and enums cross in both directions at any depth; the
`[]const` element slices a Zig function receives are borrowed for the call. A
bare `[]const u8` is always a `string`, so byte arrays use the `DoxaByte`
marker. A Doxa enum crosses as its `i64` variant discriminant, spelled
`DoxaEnum_<path>` where `<path>` names the enum through the bindings of the file
declaring the `zig` block — `DoxaEnum_Color` for its own `enum Color`. A
qualified path is spelled as a Zig quoted identifier: after `import error from
@std()`, `std`'s `Method` enum is `@"DoxaEnum_error.Method"`. The wrapper
declares every spelling it finds as `i64`, so the Zig author compares against
integers. A `.zig` file has no Doxa bindings, so naming a `DoxaEnum_` there is a
located error. See
[Array parameters and returns](#array-parameters-and-returns) for the ownership
rules.

3. An exported function's parameters take no default, `comptime` or `noalias`,
and it takes no `callconv`, `align`, `linksection` or `addrspace`. Its name uses
only letters, digits and `_`. A Zig program reserves `main`, `panic` and
`std_options`, so naming a function one of these is a Zig error (`E7015`). It
has no `^` parameters: a Doxa call passes every argument by value (`E1028`).

4. The compiler validates these rules before invoking Zig, and reports a block
that breaks one where it does (`E7016`). Everything else is refused, including pointers,
optionals, mutable or sentinel-terminated slices, Zig's fixed arrays, other
integer and float widths, arrays of structs, and inferred or anonymous error
sets and structs. A `DoxaEnum_`, `DoxaStruct_` or `DoxaError_` spelling is
checked against the program's types: an unknown name is `E2025`, and a name of
the wrong kind is `E8002`.

## Inline Zig ABI

Each module compiles to an object file exporting one symbol per signature, named
by the function's mangled link name, and the LLVM backend declares and calls
those symbols directly. A `zig` block is a module of its own, owned by the file
that declares it, so two files may each declare `zig Math { pub fn double … }`:
their functions are distinct symbols. The wrapper
object is linked into the program next to the runtime — nothing is loaded or
looked up at run time (no `dlopen`, no `GetProcAddress`), and `doxa run` and
`doxa compile` build the same objects and issue the same calls.

### Generated wrapper

For a Doxa-visible `fn f`, the generator emits:

```zig
pub fn __doxa_native__f(a0: T0, …) callconv(.c) R { … }
// or, when f returns a string, an array or a struct (see "The caller's arena"):
pub fn __doxa_native__f(__doxa_scope: *Scope, a0: T0, …) callconv(.c) R { … }
comptime { @export(&__doxa_native__f, .{ .name = "<link name of f>" }); }
```

A link name has the form `__doxa_m1_<tag>__f<len>$<name>`: `<tag>` is a hash of
the declaring module's stable key, and every component is length-prefixed, so
no two declarations in a program share one. Diagnostics, `peek`, and
reflection show the declared name, never the link name.

The wrapper is the root of its object, and it declares `std_options` and
`panic`, so a `zig` block may declare neither. It sets
`unexpected_error_tracing = false`: an OS status Zig's standard library does
not recognise is still returned as `error.Unexpected`, but no Zig stack trace
is printed to the program's stderr. Its `panic` runs the program's exit hooks
(see [Runtime services](#runtime-services)) before Zig's own report. The
runtime's root does the same.

The body is a thin adapter from the ABI types below to the user's Zig
signature: it re-slices string parameters and, for string returns, performs the
arena clone described under ownership. There is no argument vector, no tag
decoding, and no status code.

### The caller's arena

A function whose result is a heap value — a `string`, an array or a struct,
including the payload or the error of a fallible return — builds it in the
caller's arena, which the caller passes as a hidden first argument,
`__doxa_scope: *Scope`, before the declared parameters. Every other function
takes no hidden argument. The rule is one predicate (`takesArena` in
`src/inline_zig/compiler.zig`) that the wrapper generator and the LLVM backend
both read. The arena is the call site's innermost open scope, the same arena a
Doxa function's result would live in; the wrapper never names a scope the
caller did not hand it.

### Passing rules (fixed 64-bit lengths)

- Scalars pass as their Zig types: `int` → `i64`, `float` → `f64`,
  `byte` → `u8`, `tetra` → `bool`, `nothing` → `void`.
- A `string` parameter passes as `(ptr, u64 len)` — a pointer followed by a
  **fixed 64-bit** byte length — and the wrapper re-slices it to `[]const u8`.
- A `string` return writes through `out_ptr: *?[*]u8, out_len: *u64` — two
  out-params, not a `(ptr, len)` return pair. The empty string crosses as
  `(null, 0)` and allocates nothing.
- The runtime's exported string helpers (`doxa_str_*`, `doxa_*_to_string`, …)
  use the same fixed 64-bit `len: u64` / `*u64` for lengths and byte counts.

Lengths are 64-bit on every target so the emitted LLVM IR — which declares
`%DoxaString = { ptr, i64 }` and `i64` length parameters — needs no
target-specific rewriting. Pointers keep the target's pointer width; a pointer
that meets a 64-bit length slot is widened or narrowed with `@intCast` /
`@intFromPtr`.

### String rule

- Strings cross as pointer + byte length, never as C-strings.
- Embedded `\0` is valid and must be preserved.

### Trust

Zig code is trusted, as C is through a C FFI: the compiler checks a function's
signature, not what its body does. A string or an array is lent to it for the
call and must come back unchanged, whether or not a `const` holds it. Zig's own
types hold a function to that, since a parameter cannot be assigned and an array
is a `[]const T`. A cast can get around them (`@constCast`), which wrapping a C
library whose header leaves out a `const` often needs; writing through one is a
bug that Doxa does not catch in an ordinary build.

A `float` is always finite ([floating point](math.md#floating-point)), so a
float a Zig function returns is checked, alone or in a struct or an array: an
infinity or NaN faults at the call.

`--instrument=memcheck` looks for it: it hashes every string and array passed to
a Zig function, those inside a struct or another array included, before the call
and after, and faults at the call that changed one. It does not see a write
after the call returns, or one to memory the call was not given.

### Ownership and lifetime

- String parameters are borrowed for the duration of the call.
- A returned string lands in the caller's arena: the wrapper clones the bytes
  into `__doxa_scope` with `doxa_str_clone`, so the value follows the ordinary
  arena rules in [memory.md](memory.md) — bulk-freed with its scope, and no
  free hook.
- Non-string returns cross by value.
- A module may keep **process-lifetime Zig-owned state** (the `std.json` node
  table, the `std.http` client and connection tables) provided it never retains
  a Doxa arena pointer across calls: values crossing in are borrowed for the
  call, copied with an owned allocation if they must outlive it, and every owned
  buffer is released explicitly, since arena scopes do not cover Zig-owned
  memory. `--instrument=memcheck` finds a module that breaks this
  ([Checking memory](memory.md#checking-memory)).
- Doxa's arenas belong to the thread that runs the program, and their
  allocations take no lock. A thread a module starts may use Zig's own
  allocators, but must not call the runtime's exported functions that allocate
  (`doxa_str_clone`, `doxa_array_new`, …).

### Array parameters and returns

- An array crosses as an opaque `*ArrayHeader` pointer. The compile-time
  element type in the signature fixes the runtime `elem_size` / `elem_tag`; the
  two must agree.
- An array parameter is borrowed for the call. The wrapper presents it to Zig as
  a `[]const T` — scalar and `byte[]` arrays alias the array's backing buffer,
  `string[]` is copied into a temporary per-call arena, and nested arrays recurse
  through that arena. The callee must not retain or store it.
- A `tetra[]` holds four values and a `bool` two, so its elements cross as a
  lone `tetra` does: as a parameter it is copied into the per-call arena,
  `true` and `both` becoming `true` and `false` and `neither` `false`, and a
  returned `bool` comes back as `true` or `false`.
- A returned `[]const T` is copied into a fresh `ArrayHeader` in the caller's
  arena (`doxa_array_new(__doxa_scope, …)`), so it follows the same arena rules
  as a returned string. Nested levels are deep-cloned as they are
  stored.

### Structs

A Zig function may take or return a Doxa struct, spelled `DoxaStruct_<path>`, where
`<path>` names the struct through the bindings of the file declaring the `zig`
block, as for `DoxaEnum_` (`@"DoxaStruct_ns.Run"` for a qualified path). The
Zig code declares nothing: the wrapper generates the mirror from the Doxa
declaration, with the same field names and the types of the table above, so
the body reads and builds it like any Zig struct and the two cannot drift.

```doxa
struct Run {
    public status :: int,
    output :: string,
}

zig Proc {
    pub fn run() DoxaStruct_Run {
        return .{ .status = 0, .output = "done" };
    }

    pub fn succeeded(r: DoxaStruct_Run) bool {
        return r.status == 0;
    }
}
```

- **Plain data only.** Every field is a scalar, `string`, enum, an array of
  those, or another struct that follows these rules. A union, group, function
  value, or array of structs is refused (`E8002`), naming the field.
- **Private fields.** The wrapper reads or sets a private field only in a
  struct the file declaring the block declares, as that file's own code
  could. A struct from another file must have only public fields.
- **A parameter is borrowed for the call.** Its strings and arrays are seen
  in place, as a lone `string` or array parameter is, and the callee must not
  retain them. The caller's struct is unchanged by the call.
- **A result is fresh.** The struct, and every string and array it holds, is
  built in the caller's arena, and follows the ordinary arena rules
  (`docs/memory.md`).
- **Layout stays with Doxa.** The bridge never reads or writes a Doxa struct.
  A parameter arrives as its leaf fields (a nested struct's fields in turn,
  depth-first in declaration order), one bridge argument each, read by the
  caller as a field read is, and the wrapper reassembles the mirror. A result
  goes back the same way, one out-parameter per leaf, and the caller builds
  the struct the way a struct literal is built. A struct with no fields
  crosses as no argument at all.
- A `.zig` file has no Doxa bindings, so it cannot name a `DoxaStruct_`.

### Error model

A Zig function can fail into Doxa by returning `DoxaError_<path>!T`, where
`<path>` names a Doxa enum or struct as for `DoxaEnum_`. Doxa sees `T | <enum>`
or `T | <struct>`, and narrows it with `as` or `match` like any union. `T` may
be `void` (`nothing`), any scalar, `string`, an array, a `DoxaStruct_`, or a
`DoxaEnum_`, but not the error's own type. On failure nothing of `T` is built.

**An enum** is a closed set. The wrapper declares a Zig error set of that name
holding the enum's variants, so the body returns `error.<Variant>`, Zig refuses
any other error, and Doxa sees the variant of the same name.

**A struct** takes any error. Its fields must be an enum and then a `string`,
whatever their names, and all public unless the file declaring the block
declares the struct. The string is the Zig error's name, and the block's
`kindOf` picks the enum's variant by returning an error of that name:

```doxa
enum Kind { Other, NotFound, Denied }

struct Failure {
    public kind :: Kind,
    public name :: string,
}

zig Files {
    const std = @import("std");

    fn kindOf(err: anyerror) error{ Other, NotFound, Denied } {
        return switch (err) {
            error.FileNotFound => error.NotFound,
            error.AccessDenied, error.PermissionDenied => error.Denied,
            else => error.Other,
        };
    }

    pub fn remove(path: []const u8) DoxaError_Failure!void {
        const io = std.Io.Threaded.global_single_threaded.io();
        try std.Io.Dir.cwd().deleteFile(io, path);
    }
}

const removed is Files.remove("old.txt")
removed as Failure then {
    @print("not removed: {removed.kind} {removed.name}\n")
} else {
    @print("removed\n")
}
```

- `kindOf` is a private function of the block, taking an `anyerror`. Zig checks
  that every error it can return names a variant, so a misspelled one is an
  error at `kindOf` (`E7015`). Neither the order nor the number of the variants
  is repeated in Zig.
- Without a `kindOf`, the variant is the one of the error's own name, or the
  enum's first when it has none of that name.
- A block has one `kindOf`, so the error structs its functions name share it.
- The body may return any error, so Zig cannot refuse a misspelled
  `error.<Name>` there: it crosses under the name as written.
- The struct is built in the caller's arena, on failure only.

No other error crosses: a Zig function that cannot fail returns its value, and
one that panics ends the program. Unions, groups, and functions do not cross
the boundary (`E8002`). A Zig function is not a value Doxa can hold or pass;
Doxa only *calls* the exported functions.

## Runtime services

The runtime exports functions that any Zig in the program may declare and
call: a block, a file it imports, or a `module ... from` file.

### Exit hooks

```zig
extern fn doxa_on_exit(hook: *const fn () callconv(.c) void) callconv(.c) void;
```

`doxa_on_exit` registers `hook` to run however the program ends, before the
ending writes anything. A module that changes something outside the process
puts it back this way: one that puts a terminal in raw mode restores it, so a
fault's line prints on a terminal that echoes.

- **Every ending runs the hooks**, newest first, at most once per process: the
  entry's return, `@exit`, a fault (before its line), a crash (before its
  line), a Zig panic in the runtime or a block (each object's root declares a
  `panic` that runs them), and, once a hook is registered, SIGINT, SIGTERM,
  SIGHUP and SIGQUIT on Linux and macOS, or a console control event on
  Windows.
- **The process still ends the system's way.** After the hooks, a signal is
  raised again with its default action, and a control event goes on to the
  next handler. A signal the process ignores, or one that already has a
  handler, is left as it is, and a program that registers no hook changes
  nothing.
- **A hook registers once.** Registering it again keeps its place. The table
  holds 32 hooks; registering a 33rd is a panic.
- **A hook is async-signal-safe.** It may run in a signal handler, an
  exception filter or a console control thread, with little stack to spare:
  no allocation, no lock, nothing that waits. Calls such as `write`,
  `tcsetattr`, `SetConsoleMode` and `WriteFile` are safe. The hooks run once,
  so a fault inside one ends the program without running the rest.

### Out of memory

```zig
extern fn doxa_out_of_memory() callconv(.c) noreturn;
```

`doxa_out_of_memory` ends the program with the out-of-memory fault, as a Doxa
allocation that fails does: the exit hooks run, `Out of memory` prints, and
the program exits with status 1. It is for Zig whose allocation failed where
it has no error result to return the failure through, such as `std.tui`'s
drawing calls. A function that has an error result returns
`error.OutOfMemory`, which reaches Doxa as any other error does.
