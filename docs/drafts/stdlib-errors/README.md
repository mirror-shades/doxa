# Earlier draft · Doxa standard library error enums

The [current migration plan](migration.md) removes the generated registry
and leaves recovery to the Zig author. The enums below are an earlier
alternative, kept here for comparison.

[errors.doxa](errors.doxa) proposes eight enums for the eight modules that
exposed `zerr.ZigError` when this was written. The proposed `error.StdError`
group also accepts the existing `error.Method` intrinsic failures. The [current
standard library](../../stdlib.md) returns `error.Err` instead.

A caller should be able to decide what to do from the Doxa error alone.
For example, a missing configuration file might justify creating defaults.
A missing executable needs a different response. Both can arrive from Zig
as `FileNotFound`.

## Proposed public signatures

| Operation | Result |
| --- | --- |
| `file.read(path)` | `string \| error.FileError` |
| `io.input()` | `string \| nothing \| error.IoError` |
| `process.cwd()` | `string \| error.ProcessError` |
| `process.execArgs(program, args)` | `process.Term \| error.ProcessError` |
| `build.run(context)` | `process.Term \| error.BuildError \| error.ProcessError` |
| `host.cpu()` | `string \| error.HostError` |
| `json.Node.parse(text)` | `json.Node \| error.JsonError` |
| `http.get(url)` | `http.Response \| error.HttpError` |
| `tui.enter()` | `nothing \| error.TuiError` |

Use the domain enum on each function. Callers can widen to `error.StdError`
when propagating multiple domains. Match the member type before inspecting a
shared name such as `AccessDenied`. A Zig bridge can return one error enum
with `DoxaError_<path>!T`. For the proposed `build.run`, combine the two
domains in Doxa. Validate the target first, then propagate any launch error
from `process.execArgs`.

Keep ordinary outcomes intact. EOF and an absent environment variable yield
`nothing`. A child exit status, an HTTP 404, a pending read and a WebSocket
close event remain data. Missing JSON fields yield `nothing` and stale nodes
keep `Kind.Invalid`. Keep `process.argv` on `error.Method.OutOfBounds`.

## Translation rules

Translate where the operation is known, before a native error must fit the
generated Zig error set. These rules cover the proposed categories. Native
names are examples, and a rule applies only when the operation exposes that
cause. Leave errors with the same meaning and spelling unchanged.

| Domain | Native failure or condition | Doxa variant |
| --- | --- | --- |
| File | `FileNotFound`, `PathNotFound` | `NotFound` |
| File | `PathAlreadyExists` | `AlreadyExists` |
| File | Empty path, `BadPathName`, invalid path encoding | `InvalidPath` |
| File | `NotDir`, `IsDir`, `DirNotEmpty` | `NotDirectory`, `IsDirectory`, `DirectoryNotEmpty` respectively |
| File | `SymLinkLoop` | `LinkLoop` |
| File | `DeviceBusy`, `FileBusy` | `Busy` |
| File | `ReadOnlyFileSystem` | `ReadOnly` |
| File | `DiskQuota`, `NoSpaceLeft` | `OutOfSpace` |
| File | `FileTooBig`, read size limit | `TooLarge` |
| File | Invalid ZIP entry, CRC mismatch, truncation | `InvalidArchive` |
| File | Unsupported ZIP version, compression, encryption or multiple disks | `UnsupportedArchive` |
| File, Process | `NameTooLong`, `PathTooLong`, `PathExceedsLimit` on a path | `PathTooLong` in the corresponding domain |
| IO | `StreamTooLong` while reading a line | `LineTooLong` |
| IO | Broken output pipe, when distinguishable from `WriteFailed` | `BrokenPipe` |
| Process | `FileNotFound` while starting an executable | `ProgramNotFound` |
| Process | `InvalidExe`, executable is a directory | `InvalidExecutable` |
| Process | Invalid argument encoding, `InvalidBatchScriptArg` | `InvalidArgument` |
| Process | `CurrentDirUnlinked` | `WorkingDirectoryGone` |
| Process | `StreamTooLong` during capture | `OutputTooLarge` |
| Build | Cross target without an OS | `MissingOperatingSystem` |
| Build | Cannot determine the compiler path | `CompilerPathUnavailable` |
| Host | OS version or target probe failure during `cpu()` | `CpuDetectionFailed` |
| JSON | `SyntaxError`, illegal writer sequence or unrepresentable value | `InvalidSyntax` |
| JSON | `UnexpectedEndOfInput`, unfinished writer document | `UnexpectedEnd` |
| JSON | `DuplicateField` | `DuplicateKey` |
| JSON | Node index overflow or value size limit | `TooLarge` |
| HTTP | URI parse failure, invalid redirect URL | `InvalidUrl` |
| HTTP | `UnknownHttpMethod` | `InvalidMethod` |
| HTTP | `HttpHeadersInvalid` from header validation | `InvalidHeaders` |
| HTTP | Port outside the listener's range | `InvalidPort` |
| HTTP | Overflow validating timeout, redirect count or `setLimit` | `InvalidLimit` |
| HTTP | `NotOpenForReading`, `NotOpenForWriting` | `InvalidState` |
| HTTP | `UnknownHostName` | `HostNotFound` |
| HTTP | `NetworkDown`, `NetworkUnreachable` | `NetworkUnreachable` |
| HTTP | `ConnectionResetByPeer`, `ConnectionReset` | `ConnectionReset` |
| HTTP | `HttpConnectionClosing` before a response, send on closed socket | `Closed` |
| HTTP | TLS setup, certificate verification or handshake failure | `TlsFailed` |
| HTTP | `TooManyHttpRedirects` | `TooManyRedirects` |
| HTTP | Oversized headers, redirect location or outgoing control frame | `TooLarge` |
| HTTP | Received WebSocket `ProtocolError`, malformed HTTP framing | `ProtocolError` |
| HTTP | Creating or writing the download file fails | `DestinationFailed` |
| TUI | Read or write requires an active session | `NoSession` |
| TUI | Terminal backend unavailable | `Unsupported` |

- Map permission failures to `AccessDenied` and handle or system quotas to
  `ResourceLimit` in domains that expose them. Preserve `OutOfMemory` for a
  reported allocation failure. An unrecoverable runtime fault stays a fault.
- Use `Unsupported` for unavailable operations such as an unsupported URI
  scheme or WebSocket opcode. Distinguish caller cancellation from a deadline
  expiring (`HttpError.Timeout`).
- Keep the first JSON writer failure until `finish()`. For downloads, classify
  destination errors inside the file operation. A generic `WriteFailed` after
  the network and file errors have merged loses that distinction.
- Use `Unknown` for an unrecognized cause in an open native error set.
  Build validation and the current TUI backend have closed sets. Review any
  additions to those sets explicitly.

## Two ways to wire an operation

[check.doxa](check.doxa) exercises both paths with the current compiler.

1. **Small enum result.** `checkDirectory` catches the native error, widens
   it to Zig's `anyerror` in a private helper and returns a member of the
   generated `DoxaError_errors.FileError` set. This lets the helper recognize
   an alias that only one Zig release can produce. The caller gets
   `nothing | FileError`. This path discards the native name.
2. **Diagnostic detail.** `cwdRaw` returns a plain struct containing the path
   or the original `@errorName`. Doxa constructs a `ProcessFailure` with the
   stable code and the native name. `cwdDetailed()` keeps both, while `cwd()`
   projects just the code. A caller needing diagnostics uses the detailed
   form from the start. No last-error slot or retry is required.

Run the read-only example from the repository root.

```sh
doxa/bin/doxa run docs/drafts/stdlib-errors/check.doxa
```

It opens the working directory, rejects an empty path, checks domain identity
and simulates `NameTooLong`, `PathExceedsLimit` and an unknown future name. Expected
output is `stdlib error draft passed`.

## Adoption

1. Move the declarations into `std/error.doxa`, removing the draft's import
   and referring to the local `Method` in the group. Keep `zerr.ZigError`
   and `zerr.StdError` available for explicit Zig interop.
2. Migrate `process.cwd` and file operations first. Verify new and old Zig
   spellings, unknown causes and the same name in different domains. Then
   migrate the remaining modules with their callers, fixtures and generated
   reference. Changing a public return type breaks existing matches.
3. Freeze names and declaration order independently of Zig. The bridge uses
   enum positions. Never sort or recycle them. Even appending a variant can
   break exhaustive matches, so treat additions as API changes. Rebuild
   wrappers and callers together when the error contract changes.
