# Retire `std.zerr` and handle failures at the Zig boundary

**Draft for review.** This replaces the earlier [domain enum proposal](README.md).
`std.zerr` is gone from the [beta surface](../../supported-surface.md), which
still rejects inferred Zig error unions. Land the bridge change, the library
migration and the registry removal (steps 1 and 2) before the beta, so the beta
does not freeze signatures that are about to break. Repeat the cutoff checks on
the resulting revision. The fatal `!T` boundary (step 3) is post-beta.

Revised 2026-12-23. The public types are the same apart from three more kinds.
In this version the bridge itself carries `error.Err`, so the library is renamed
instead of rewritten. [Other ways considered](#other-ways-considered) covers the
previous version.

## Contract

The Zig author decides whether the caller can recover. Keep ordinary stdlib
failures recoverable, including missing files, malformed input and network
failures. An escaping native error ends the program only when an exported
function explicitly exposes the proposed `!T` form.

| Zig boundary | Doxa sees | On failure |
| --- | --- | --- |
| Plain `T` | Existing Doxa type for `T` | The author handles errors inside Zig. A documented sentinel is fine if it cannot be a valid result. |
| Plain result struct | Struct, unpacked by a Doxa wrapper | The author catches the error and returns its name alongside an explicit success flag. |
| `DoxaError_MyError!T` | Payload or the declared Doxa enum | Keep the existing typed bridge for callers who deliberately define a closed set. |
| `DoxaError_error.Err!T` **(new)** | Payload or `error.Err` | The body may return any Zig error. Its name becomes `res`, and the block's `kindOf` picks `kind`. The library uses this form. |
| Inferred `!T` **(new)** | Just the payload, including `nothing` for `!void` | The generated shim reports the escaping Zig error at the Doxa call site and terminates with status 1. |

No special treatment of a plain `-1`, empty string or `false` by the compiler.
A Doxa fallback can handle an explicitly returned value. It cannot intercept
a fault. Private Zig helpers stay free to use `try`, `catch` and Zig error sets.

## Returning `error.Err` from Zig

Today `DoxaError_<path>!T` must name an enum. Let it also name a struct whose
fields are an enum and then a `string`, such as `error.Err`.

```doxa
zig File {
    const std = @import("std");
    const errors = @import("../error.zig");

    fn kindOf(err: anyerror) errors.Kind {
        return errors.kindOf(err);
    }

    pub fn read(path: []const u8) @"DoxaError_error.Err"![]const u8 {
        // The body `std.file` has now.
    }
}
```

Doxa sees `string | error.Err`, so the public function stays
`return File.read(path)`.

- **Any error crosses.** The wrapper declares the set as `anyerror`. On failure
  it copies the error's name into the `string` and builds the struct in the
  caller's arena. On success it builds nothing.
- **`kindOf` picks the variant** by returning a Zig error with the variant's
  name. A name the enum lacks does not compile, so Zig never repeats the order
  or the numbers of `Kind`.
- **Without a `kindOf`**, an error gets the variant with its own name, or the
  first variant if there is none. Keep `Other` first.
- **Refuse** any other struct, and a payload of the same struct, with a located
  diagnostic.

A prototype changed about 100 lines in four compiler files: `zig_interop.zig`,
`inline_zig/compiler.zig`, `calls.zig` and `graph.zig`. All eight modules then
moved over by renaming the error type and adding the import and `kindOf` to each
block. Only nine other lines changed. Of 19 existing library fixtures, with
their type names updated, 15 printed exactly what they do today and 4 differed
only in how a failure prints.
The bridge compiled for all five beta targets and ran on Linux x64. The full
test suite has not run on the prototype.

| One `json.writeInt` call | Time |
| --- | --- |
| Today | 66 ns |
| This bridge | 103 ns |
| Result structs, the previous plan | 209 ns |

The remaining cost is the scope a wrapper opens when its result may live in an
arena. Functions returning a string or an array already pay it.

## Public library convention

Add the following to `std/error.doxa` alongside the existing `Method` enum.

```doxa
public enum Kind {
    Other,
    NotFound,
    AccessDenied,
    InvalidInput,
    Timeout,
    Unsupported,
    AlreadyExists,
    Closed,
    Unreachable,
}

public struct Err {
    public kind :: Kind,
    public res :: string,

    public function new(kind :: Kind, res :: string) returns Err {
        return $Err { kind is kind, res is res }
    }
}

public group StdError {
    Method,
    Err,
}
```

For each recoverable API, replace the `zerr.ZigError` arm with `error.Err`.
Use `error.StdError` where callers previously propagated `zerr.StdError`.

- **`kind`** gives callers a stable reason to choose a recovery action.
  For example, a missing configuration file can use defaults. An unreadable
  one may require the user to fix permissions.
- **`res`** preserves the exact `@errorName(err)` or Doxa validation label for
  diagnostics. Native spellings can change between Zig releases.

Use `error.Err.new(kind, res)` in examples and library code. Doxa requires
every field in a struct literal (E1010), so a new field breaks every literal.
Calls to `new` survive only if its parameters stay the same and it supplies
a default for the new field. This is a convention. `$error.Err { ... }` still
compiles in other modules.

Add a `Kind` only when callers would recover differently. Append it, and treat
it as an API change, since a `match` that lists every kind without an `else`
stops compiling. Settle the list before the signature freeze. Callers should
always keep an `else`.

```doxa
import file, error from @std()

const result is file.read("config.json")
result as error.Err then {
    if result.kind == error.Kind.NotFound then {
        @print("Using default configuration\n")
    } else {
        @print("Cannot read configuration: {result.res}\n")
    }
} else {
    @print("{result}\n")
}
```

The tag distinguishes an empty file, a file containing `FileNotFound` and a
missing file. Never decide that a string is an error from its contents.

**Inside a module**, keep the Zig bodies. Both `try` and `return error.X`
cross. Construct unions, groups and arrays of structs on the Doxa side.
No hidden last-error variable, second call to retrieve a failure, or native
error number crosses the ABI. Use the existing caller-arena copies for
strings and arrays. Never return a view into an expired stack buffer.

### One table of kinds

`std/error.zig` holds the only mapping from native errors to kinds. Publish it
in the stdlib guide as the contract.

| Kind | Native errors |
| --- | --- |
| `NotFound` | `FileNotFound`, `CurrentDirUnlinked` |
| `AccessDenied` | `AccessDenied`, `PermissionDenied` |
| `InvalidInput` | Paths: `BadPathName`, `NameTooLong`, `NotDir`, `IsDir`, `InvalidExe`. Text: `InvalidUtf8`, `InvalidWtf8`, `SyntaxError`, `UnexpectedEndOfInput`, `DuplicateField`. Arguments: `InvalidHandle`, `InvalidPort`, `Overflow`, `UnknownHttpMethod`, `HttpHeadersInvalid`. |
| `Timeout` | `Timeout` |
| `Unsupported` | `Unsupported`, `OperationUnsupported`, `OpcodeNotSupported`, `UnsupportedUriScheme` |
| `AlreadyExists` | `PathAlreadyExists` |
| `Closed` | `Closed`, `HttpConnectionClosing`, `ConnectionResetByPeer`, `BrokenPipe` |
| `Unreachable` | `ConnectionRefused`, `UnknownHostName`, `NetworkUnreachable`, `HostUnreachable`, `NetworkDown` |
| `Other` | Everything else, including `DirNotEmpty`, `NotOpenForReading`, `NotOpenForWriting`, `ProtocolError`, `StreamTooLong`, `TooManyHttpRedirects`, `OutOfMemory` and `Canceled`. |

One table gives an error the same kind in every module and can be tested in one
place. An operation that needs a different kind returns a different error, as
`std.file` returns `BadPathName` for an empty path. Never compare `res` strings
in Doxa.

The table switches on `anyerror`, so Zig accepts a misspelled or removed name.
Add a test that every name in it still occurs in the bundled Zig or in `std`,
and test every kind that each module returns.

## Module migration

In this section `Err` means `error.Err`. Preserve each existing success type.
The checks in the last column are required before switching each module.

| Module | Handling | Acceptance checks |
| --- | --- | --- |
| `std.error` | Add `Kind`, `Err` and `StdError`, and the table in `std/error.zig`. Leave `Method` and intrinsic behaviour intact. | Widen both members to the group and narrow them again. Preserve the name across another call. Every name in the table exists. |
| `std.file` | Reads and lists return their payload or `Err`. Mutations, copies and extraction return `nothing` or `Err`. Keep the three boolean probes and empty-path validation. | Empty file, empty directory, missing file, empty path, non-directory, a directory read as a file, duplicate directory and corrupt ZIP. |
| `std.io` | Commands return `nothing` or `Err`. Keep EOF as `nothing` and blank input as a string. Propagate prompt write failure before reading. | Blank line, NUL byte, mixed line/byte reads, EOF, line too long, failed write with its real cause. |
| `std.process` | Return `Term` or `Run` for a completed child. Spawn, wait, capture and working-directory errors return `Err`. Keep `argv` bounds on `Method`, missing environment values as `nothing` and `execOk` as a boolean. | Missing executable versus exit 3, stderr capture, empty output, unset variable, bad index and, on Linux, a deleted working directory. |
| `std.build` | `run`, `compile` and `compileHost` return `process.Term` or `Err`. Return `InvalidInput` with `MissingOperatingSystem` for an empty cross OS. Propagate compiler lookup and launch failures. `execute` prints `res` and exits 1 for a failed launch or abnormal termination, otherwise forwards the compiler exit code. | Empty context, invalid target, unavailable compiler, failed first artifact stops the next, successful scaffold and rebuild after an imported edit. |
| `std.host` | Only `cpu()` can fail. Preserve probe failure instead of returning an empty model name. Path helpers and target queries keep their existing results. | Successful CPU query. No test can make the probe fail, so the bridge's own tests cover that path. |
| `std.json` | Parse returns `Node` or `Err`. Writers and `finish` return their current payload or `Err`. The writer's stored failure only changes type. Keep the first failure through `finish`, then reset. | Syntax error, duplicate key, truncated input, invalid writer sequence, clean next document, stale node and missing field. |
| `std.http` | Return `Err` for client, download, socket, framing and WebSocket failures. Keep non-2xx responses and status codes as results. Preserve the polling states below. | Loopback 404, refused connection, deadline, redirects, failed destination write, invalid handle, closed peer, malformed frame, oversized control frame and each ordinary WebSocket close. |
| `std.tui` | Session operations return `nothing` or `Err`. `poll` distinguishes events, timeout, EOF and failure. Keep the existing runtime fault for allocation failure in infallible drawing calls. | Pipe session, terminal `Unsupported`, no-session reads/writes, empty events on timeout, `nothing` on EOF and restoration on fault. |
| `std.methods` | Keep `error.Method` for conversion, bounds and collection errors. | Empty pop, bad index, invalid number and overflow. |
| `std.math` | Keep numeric limits and existing arithmetic fault rules. | Limits and checked versus wrapping arithmetic. |
| `std.random` | Keep `random()` as a float. No new sentinel. | Existing range checks. |
| `std.time` | Preserve the clocks, nonpositive sleep no-op and existing best-effort sleep behaviour. | Clock smoke test and zero-duration sleep. |
| `std.zerr` | Remove the module and its export from `std/std.doxa` after migrating consumers. | A fresh install contains no generated registry. Importing a removed module gives a normal source diagnostic. |

### Cases that need more than a rename

- **Real causes.** Zig's readers and writers return only `ReadFailed` or
  `WriteFailed` and keep the error itself in `err`. Return that one, as in
  `catch |err| return reader.err orelse err`, so `res` says `IsDir` or
  `NoSpaceLeft`. In a download, take a failed destination write from the
  file's writer, since a failed send is `WriteFailed` too.
- **Build scripts.** Migrate `std.io`, `std.process` and `std.build` together
  or keep explicit temporary adapters until all three agree. Update
  `compileArtifact`, `compilerPath`, `inputPrompt` and `execute`. Test the
  installed compiler via `DOXA_BIN`. Preserve compiler stderr and avoid
  printing a second diagnostic for a normal nonzero compiler exit.
- **HTTP.** Keep `readRequest` values 1/0/−1 and `wsNext` values 1/0/2. (The
  signature review of 2026-12-26 folded `wsNext` into `wsRead`. Before the
  freeze, `readRequest` came to return the request, `nothing` or an `Err`, in
  place of its codes and `ServerRequest.take`, and `wsAccept` to return
  `tetra | error.Err`: its `false` hid a bad handle.)
  None can double as a failure. Keep `wsRead`'s `nothing` and `closeReason`.
  Build events in Doxa from the existing parallel arrays only on success.
  Preserve `wsAccept`'s boolean convenience and 426 response for a non-upgrade
  request. For `wsClose`, always attempt cleanup and report the first failure,
  except `Closed` from the send: the peer has then already ended the
  connection. Without that exception three of four ordinary closes fail. Test
  a peer that waits, hangs up, sends Close and hangs up, or breaks the protocol.
- **State and cleanup.** Keep typed Zig engine errors in private helpers
  where useful. The public shim converts them. Release files, sockets and
  temporary allocations on every failed path. Never retry the operation
  just to recover the name. A recoverable failure may follow a partial write.

## Work sequence

### 1. Extend the bridge and migrate the library (before beta)

- [x] Let `DoxaError_<path>!T` name a struct of an enum and a `string`, as above.
      Cover every payload type, a listed and an unlisted error, a block without
      `kindOf`, a misspelled kind, each refused struct and a result kept after
      a second call, in both `run` and `compile` and under memory
      instrumentation. Update the `zig_error_names_struct_error` fixture, the
      Zig guide and the supported surface.
- [x] Add `Kind`, `Err.new`, the group and the table with its test. Port
      `file.read` as the first real operation. Check its failure paths in both
      `run` and `compile`.
- [x] Migrate the remaining modules in the table, their consumers and tests.
      Keep `std.zerr` available to the unmigrated modules during the work.
      Regenerate the API reference for each change to public declarations.
      The acceptance checks in the table were confirmed on 2026-12-26. Phase 3
      of `BETA_PLAN.md` lists what they found.
- [x] Add a JSON writer case to `test/benchmark`.

### 2. Remove the registry and verify the release (before beta)

- [x] Delete `std/zerr/zerr.doxa`, its export, `scripts/gen_zerr.zig`, the
      `.gitattributes` rule, `zig build zerr`, `check zerr` and the test
      dependency in `build.zig`. Keep host installation, Zig extraction
      and the generated stdlib docs check. Update the CI workflow comment.
      Clear the installed `std` before copying it. Zig's install step keeps
      deleted files, and a leftover `zerr.doxa` still compiles when imported by
      its path.
- [x] Replace the three registry tests with struct, group and user-defined
      enum coverage. Update `test/cases.zig`, `test/answers.zig`, stdlib
      catalog tests, the `ZigError` text in `test/negative.zig` and the JSON,
      process, file, TUI and HTTP fixtures. Keep
      `test/misc/moddata/zerr/` and its group tests. They use a local module
      to exercise name collisions. Keep the compiler's `ZigErrorSet` support.
- [x] Audit examples, demos, templates, LSP examples and comments. Update
      README, the beta plan and supported surface, the stdlib, Zig, group
      and function guides, `getstarted/1-hello.md` and the release notes, which
      should say to extract an upgrade into a new directory. Show how to narrow an
      `Err`, branch on `.kind` and log `.res` even for an unfamiliar name.
      Replace `zerr.StdError` with `error.StdError`. List any spelling-dependent
      matches as a source compatibility risk.
- [ ] With the pinned Zig, run `zig build docs`, review the public signature
      diff, then run
      `zig fmt --check src test scripts std build.zig test.zig fuzz.zig`,
      `zig build` and `zig build test`. Verify a clean release and an upgrade
      over an existing install, including removal of stale installed files.
      Run the installed scaffold and recoverable failure cases across all five
      beta targets.

### 3. Add the fatal `!T` boundary (post-beta)

The registry can be removed without this compiler change. Ship this part
only when both the signature rules and the runtime diagnostic are ready.

- [ ] In `src/parser/inline_zig.zig` and `src/ast/ast.zig`, mark inferred
      fallibility separately from the payload on `ZigFnSig`. Accept one
      leading `!` only on supported results, including `!void`. Apply the
      same rules to direct Zig file imports. Keep named Doxa error unions
      distinct. Reject nested unions, fallible parameters, unsupported
      widths and arbitrary explicit native error sets with located diagnostics.
- [ ] Carry the marker through semantic analysis, HIR, LLVM declarations,
      calls and the LSP. Doxa sees only the payload. Avoid generating a
      synthetic error enum. Preserve arena arguments and payload lowering.
- [ ] In `src/inline_zig/compiler.zig`, catch an escaping error exactly once
      in the generated wrapper. Pass a hidden Doxa fault site from the
      caller for this form. Forward the name bytes and length to the
      existing `doxa_fault` path with a new program fault kind. Update
      `src/codegen/llvm/function/calls.zig` and matching declarations together.
      Invalidate incompatible cached objects. Never pass Zig error numbers.
- [ ] Report the native name and Doxa call site on stderr, run registered
      exit hooks once and exit 1. Preserve the normal fault formatting and
      stripped-build policy. Test two call sites, no continuation, no double
      diagnostic and successful return of each supported payload family.
      Keep compiler errors and native crashes separate from returned errors.
- [ ] Replace the `zig_inferred_error_return_error` rejection fixture with
      positive and fatal cases. Keep the explicit-error-set and nested
      rejection tests and all existing user-defined `DoxaError_*` tests.

- [ ] Update the Zig signature matrix and runtime fault guide. Run the
      fault cases through both `run` and installed binaries on all five
      targets, with and without debug information.

**Done when** no shipped module, generator or build step depends on the
native error catalogue, callers can recover without knowing Zig's names, and
every documented failure and returned `Kind` has a test. Track the fatal
signature separately as post-beta work.

## Other ways considered

- **Result structs**, the previous version of this plan. Zig returns a private
  `{ ok, value, kind, cause }` and a Doxa wrapper builds `Err`. It needs no
  compiler change, so it is the fallback if the bridge has to wait. It rewrites
  all 56 functions that can fail, needs a struct per payload type and took twice
  as long in the table above. [handled.doxa](handled.doxa) is a runnable
  example. Run it from the repository root.

  ```sh
  doxa/bin/doxa run docs/drafts/stdlib-errors/handled.doxa
  ```

- **`error.Kind` alone**, through today's bridge. This needs no compiler change
  and is as fast as today, but an unlisted error becomes a bare `Other` and its
  name is lost.
- **Keeping `std.zerr`.** No work now, but the beta would freeze signatures on
  671 names taken from one Zig release.
