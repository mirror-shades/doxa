# Retire `std.zerr` and handle failures at the Zig boundary

**Draft for review.** This replaces the earlier [domain enum proposal](README.md).
The current [beta surface](../../supported-surface.md) still includes `std.zerr`
and rejects inferred Zig error unions. Land the library migration and registry
removal (steps 1 and 2) before the beta, so the beta does not freeze signatures
that are about to break. Repeat the cutoff checks on the resulting revision.
The fatal `!T` boundary (step 3) is post-beta.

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
| Inferred `!T` **(new)** | Just the payload, including `nothing` for `!void` | The generated shim reports the escaping Zig error at the Doxa call site and terminates with status 1. |

No special treatment of a plain `-1`, empty string or `false` by the compiler.
A Doxa fallback can handle an explicitly returned value. It cannot intercept
a fault. Private Zig helpers stay free to use `try`, `catch` and Zig error sets.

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

Classify only cases the operation can identify reliably. For example,
`file.read` can classify `FileNotFound` as `NotFound`, an empty path as
`InvalidInput`, and `AccessDenied` as `AccessDenied`. A request deadline is
`Timeout` and an unavailable terminal backend is `Unsupported`. Everything
else gets `Other` with its original name intact. No global mapping table or
compiler lookup is needed. Document promised categories per operation.

Use `error.Err.new(kind, res)` in examples and library code. Doxa requires
every field in a struct literal (E1010), so a new field breaks every literal.
Calls to `new` survive only if its parameters stay the same and it supplies
a default for the new field. This is a convention. `$error.Err { ... }` still
compiles in other modules.

Add a `Kind` only when callers would recover differently and at least two
modules can report it reliably. Append it, and treat it as an API change,
since it can break exhaustive matches. Callers should always keep an `else`.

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

**Inside a module**, use a private plain struct per payload shape, such as
`{ ok, value, kind, cause }` or `{ ok, kind, cause }` for commands. Catch before leaving
Zig, initialize every field on both paths and return the original name on
failure. For large structures use empty slices and valid neutral scalar
fields on failure. The Doxa wrapper checks `ok` first, constructs
`error.Err.new(result.kind, result.cause)` on failure and otherwise returns the
payload. Construct unions, groups and arrays of structs on the Doxa side.
No hidden last-error variable, second call to retrieve a failure, or native
error number crosses the ABI. Use the existing caller-arena copies for
strings and arrays. Never return a view into an expired stack buffer.

**Choose `kind` in Zig**, with a `switch` on the caught error. Never compare
`cause` strings in Doxa, where a typo or a Zig rename silently becomes
`Other`. Zig rejects a misspelled or removed name only while the error set is
specific, so classify before widening to `anyerror`. Enums cross the bridge
as integers. A local `enum(i64)` in the Zig function must therefore repeat
the order of `error.Kind`. Never reorder `Kind`, and test every kind that
each module returns.

[handled.doxa](handled.doxa) is a runnable example of both a sentinel and a
string result with the existing bridge. Run it from the repository root.

```sh
doxa/bin/doxa run docs/drafts/stdlib-errors/handled.doxa
```

## Module migration

In this section `Err` means `error.Err`. Preserve each existing success type.
The checks in the last column are required before switching each module.

| Module | Handling | Acceptance checks |
| --- | --- | --- |
| `std.error` | Add `Kind`, `Err` and `StdError`. Leave `Method` and intrinsic behaviour intact. | Widen both members to the group and narrow them again. Preserve the name across another call. |
| `std.file` | Reads and lists return their payload or `Err`. Mutations, copies and extraction return `nothing` or `Err`. Keep the three boolean probes and empty-path validation. | Empty file, empty directory, missing file, empty path, non-directory, duplicate directory and corrupt ZIP. |
| `std.io` | Commands return `nothing` or `Err`. Keep EOF as `nothing` and blank input as a string. Propagate prompt write failure before reading. | Blank line, NUL byte, mixed line/byte reads, EOF, line too long, failed write. |
| `std.process` | Return `Term` or `Run` for a completed child. Spawn, wait, capture and working-directory errors return `Err`. Keep `argv` bounds on `Method`, missing environment values as `nothing` and `execOk` as a boolean. | Missing executable versus exit 3, stderr capture, empty output, unset variable, bad index and an unfamiliar cwd error such as `PathExceedsLimit`. |
| `std.build` | `run`, `compile` and `compileHost` return `process.Term` or `Err`. Return `MissingOperatingSystem` for an empty cross OS. Propagate compiler lookup and launch failures. `execute` prints the cause and exits 1 for a failed launch or abnormal termination, otherwise forwards the compiler exit code. | Empty context, invalid target, unavailable compiler, failed first artifact stops the next, successful scaffold and rebuild after an imported edit. |
| `std.host` | Only `cpu()` needs a result struct. Preserve probe failure instead of returning an empty model name. Path helpers and target queries keep their existing results. | Successful CPU query and injected failure. |
| `std.json` | Parse returns `Node` or `Err`. Writers and `finish` return their current payload or `Err`. Replace the writer's stored generated enum with a private Zig error value scoped to the document. Keep the first failure through `finish`, then reset. | Syntax error, duplicate key, truncated input, invalid writer sequence, clean next document, stale node and missing field. |
| `std.http` | Return `Err` for client, download, socket, framing and WebSocket failures. Keep non-2xx responses and status codes as results. Preserve the polling states below. | Loopback 404, refused connection, deadline, redirects, failed destination write, invalid handle, closed peer, malformed frame and oversized control frame. |
| `std.tui` | Catch the backend's existing errors in the Zig block. Session operations return `nothing` or `Err`. `poll` distinguishes events, timeout, EOF and failure. Keep the existing runtime fault for allocation failure in infallible drawing calls. | Pipe session, terminal `Unsupported`, no-session reads/writes, empty events on timeout, `nothing` on EOF and restoration on fault. |
| `std.methods` | Keep `error.Method` for conversion, bounds and collection errors. | Empty pop, bad index, invalid number and overflow. |
| `std.math` | Keep numeric limits and existing arithmetic fault rules. | Limits and checked versus wrapping arithmetic. |
| `std.random` | Keep `random()` as a float. No new sentinel. | Existing range checks. |
| `std.time` | Preserve the clocks, nonpositive sleep no-op and existing best-effort sleep behaviour. | Clock smoke test and zero-duration sleep. |
| `std.zerr` | Remove the module and its export from `std/std.doxa` after migrating consumers. | A fresh install contains no generated registry. Importing a removed module gives a normal source diagnostic. |

### Cases that need more than a signature edit

- **Build scripts.** Migrate `std.io`, `std.process` and `std.build` together
  or keep explicit temporary adapters until all three agree. Update
  `compileArtifact`, `compilerPath`, `inputPrompt` and `execute`. Test the
  installed compiler via `DOXA_BIN`. Preserve compiler stderr and avoid
  printing a second diagnostic for a normal nonzero compiler exit.
- **HTTP.** Keep `readRequest` values 1/0/−1 and `wsNext` values 1/0/2.
  None can double as a failure. Keep `wsRead`'s `nothing` and `closeReason`.
  Build events in Doxa from the existing parallel arrays only on success.
  Preserve `wsAccept`'s boolean convenience and 426 response for a non-upgrade
  request. For `wsClose`, always attempt cleanup and report the first failure.
  This last rule changes today's discarded send error and needs a regression test.
- **State and cleanup.** Keep typed Zig engine errors in private helpers
  where useful. Convert at the public shim. Release files, sockets and
  temporary allocations on every failed path. Never retry the operation
  just to recover the name. A recoverable failure may follow a partial write.

## Work sequence

### 1. Migrate the library with current Doxa (before beta)

- [ ] Add `Kind`, `Err.new` and the group. Port `file.read` as the first real operation.
      Check the example and failure paths in both `run` and `compile`.
- [ ] Port `process.cwd` using the same pattern. Inject an error absent from
      the bundled standard library and verify `Kind.Other` and exact name round-trip without
      changing a declaration or generating a file. Test a retained result
      after a second call and under memory instrumentation.
- [ ] Migrate the remaining modules in the table, their consumers and tests.
      Keep `std.zerr` available to the unmigrated modules during the work.
      Regenerate the API reference for each change to public declarations.

### 2. Remove the registry and verify the release (before beta)

- [ ] Delete `std/zerr/zerr.doxa`, its export, `scripts/gen_zerr.zig`, the
      `.gitattributes` rule, `zig build zerr`, `check zerr` and the test
      dependency in `build.zig`. Keep host installation, Zig extraction
      and the generated stdlib docs check. Update the CI workflow comment.
- [ ] Replace the three registry tests with struct, group and user-defined
      enum coverage. Update `test/cases.zig`, `test/answers.zig`, stdlib
      catalog tests and JSON, process, file, TUI and HTTP fixtures. Keep
      `test/misc/moddata/zerr/` and its group tests. They use a local module
      to exercise name collisions. Keep the compiler's `ZigErrorSet` support.
- [ ] Audit examples, demos, templates, LSP examples and comments. Update
      README, the beta plan and supported surface, the stdlib, Zig, group
      and function guides and the release notes. Show how to narrow an
      `Err`, branch on `.kind` and log `.res` even for an unfamiliar name.
      Replace `zerr.StdError` with `error.StdError`. List any spelling-dependent
      matches as a source compatibility risk.
- [ ] With the pinned Zig, run `zig build docs`, review the public signature
      diff, then run `zig fmt --check src test scripts std build.zig`,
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
native error catalogue, callers can recover without a global mapping, and
every documented failure and returned `Kind` has a test. Track the fatal
signature separately as post-beta work.
