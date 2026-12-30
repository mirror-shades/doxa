# Standard Library

## How to use
The standard library is imported like any other module. `@std()` is its specifier, the string `"std//std.doxa"` (the file `std.doxa` under the `std` root; see [Modules](modules.md#specifiers)).
```doxa
module std from @std()
```

## Errors

A std function that can fail returns `T | error.Err`:

```doxa
import file, error from @std()

const result is file.read("config.json")
result as error.Err then {
    if result.kind == error.Kind.NotFound then {
        @print("Using the default configuration\n")
    } else {
        @print("Cannot read the configuration: {result.res}\n")
    }
} else {
    @print("{result}\n")
}
```

- **`kind`** is what to act on, and has the same meaning whichever function
  returned it. A later version may add kinds, so a `match` on it keeps an
  `else`.
- **`res`** is the failure's own name, as Zig names it, for a message or a log.
  Names can change with the bundled Zig: act on the kind instead.

| Kind | Names |
| --- | --- |
| `NotFound` | `FileNotFound`, `CurrentDirUnlinked` |
| `AccessDenied` | `AccessDenied`, `PermissionDenied` |
| `InvalidInput` | Paths: `BadPathName`, `NameTooLong`, `NotDir`, `IsDir`, `InvalidExe`. Text: `InvalidUtf8`, `InvalidWtf8`, `SyntaxError`, `UnexpectedEndOfInput`, `DuplicateField`. URLs and hosts: `UnexpectedCharacter`, `InvalidFormat`, `InvalidHostName`, `InvalidPort`, `UriMissingHost`. Other arguments: `InvalidHandle`, `Overflow`, `UnknownHttpMethod`, `HttpHeadersInvalid`, `InvalidArgument`, `InvalidEnvironment`, `MissingOperatingSystem`. |
| `Timeout` | `Timeout` |
| `Unsupported` | `Unsupported`, `OperationUnsupported`, `OpcodeNotSupported`, `UnsupportedUriScheme` |
| `AlreadyExists` | `PathAlreadyExists` |
| `Closed` | `Closed`, `HttpConnectionClosing`, `ConnectionResetByPeer`, `BrokenPipe` |
| `Unreachable` | `ConnectionRefused`, `UnknownHostName`, `NameServerFailure`, `NoAddressReturned`, `NetworkUnreachable`, `HostUnreachable`, `NetworkDown` |
| `Other` | Every other name, such as `NoSpaceLeft`, `DirNotEmpty` or `OutOfMemory`. |

`error.StdError` is an ordinary group of `Err` and `error.Method`, the errors of
Doxa's own intrinsics, for code that handles both. `error.Err.new(kind, res)`
makes an `Err` of your own:

```doxa
import file, error from @std()

function load(path :: string) returns string | error.StdError {
    if path == "" then return error.Err.new(error.Kind.InvalidInput, "no path")
    return file.read(path)
}

function describe(e :: error.StdError) {
    match e {
        error.Err then @print("Library: {e.res}\n"),
        error.Method then @print("Intrinsic: {e}\n"),
    }
}
```

No std function reports a result through state a later call reads: a second
result is a struct field, and an error is the returned union.

## Build

`std.build` drives the compiler from a build script. `execute(c)` compiles
every artifact in a `Context` and returns when all compile. Otherwise it ends
the script: with the compiler's status when one fails, and with 1 (after
printing why) when the compiler could not run or ended by a signal. `run(c)` does the same
work and returns the result instead, as `process.Term | error.Err`: how the
first failing compile ended, or the last one. A cross target with no OS is
`InvalidInput`, `MissingOperatingSystem`.

An artifact's paths (its source, its output, and its include and library
directories) are relative to the build script's directory, not to where
`doxa run` was called. `root()` returns that directory, for a script that does
more than compile:

<!-- given
import process, build from @std()
-->
```doxa
const tested is process.execArgsIn(build.root(), "bin/tests", [])
```

A build script compiled to a program and started by itself uses the working
directory instead.

An `Executable` tunes when its arrays get memory pages of their own with
`large_array_kib`, the compiler's `--large-array-kib` flag
([memory](memory.md#tuning-large-arrays)). Left unset, the compiler's default
applies:

<!-- given
import build from @std()
-->
```doxa
var exe is build.Executable.new("app", "src/app.doxa", "bin/app")
exe.large_array_kib is 128
```

## File

`std.file` reads, writes and lists files and directories relative to the
working directory. A failing call returns an [`error.Err`](#errors): a missing
file is `NotFound`, making a directory that is there `AlreadyExists`, and
deleting a non-empty one without `recursive` is `Other`, `DirNotEmpty`. A path
that cannot be right is `InvalidInput`: an empty one, a directory read as a file
or copied as one, a file listed as a directory, or a directory copied into
itself. `isDir`, `isFile` and `isPresent` answer a
question and never fail.

## Host

`std.host` reports the target and host platform and joins paths with the
platform's separator.

- `os()`, `arch()`, and `abi()` return the compiler target's names, such as
  `"linux"`, `"x86_64"`, and `"gnu"`. `isWindows()`, `isLinux()`, and `isMac()`
  test the target OS and return a `tetra`.
- `cpu()` returns the model of the CPU running the program (`"znver4"`, for
  example), detected when called rather than fixed at compile time. It returns
  `string | error.Err`; the error is what Zig's target detection ran into when
  the host cannot be probed.
- `path(parts)` joins `parts` with the host OS's separator. `pathFor(platform,
  parts)` does the same for a platform name returned by `os()` (for example
  `"windows"`). Empty segments are skipped, an absolute segment resets the
  result, and a separator already at the join point is not doubled. Neither
  function fails.

## HTTP

`std.http` provides a buffered client plus the loopback socket primitives that
the sequential server layer builds on.

```doxa
module std from @std()

function printResponse(reply :: std.http.Response) {
    @print("status {reply.statusCode()}\n")
    @print("{reply.body()}\n")
    const content_types is reply.header("content-type")
    if @length(content_types) > 0 then {
        @print("content type {content_types[0]}\n")
    }
}

const response is std.http.get("https://example.com/")
response as std.http.Response then {
    printResponse(response)
} else {
    @print("request failed\n")
}
```

- `get(url)` returns `Response | error.Err`. HTTP status is data; a `404`
  still returns a response, and `getText(url)` returns the body regardless of
  status. A request that gets no response is an error: `Unreachable` when no
  connection could be made (on Windows, where the bundled Zig does not say why
  connecting failed, `Other`, `Unexpected`), `Timeout` when the deadline passes, `Closed` when
  the server closes without answering, `InvalidInput` for a malformed URL or a
  header line that could break framing, and `Unsupported` for a scheme other
  than `http` and `https`. A reply that is not HTTP is `Other`,
  `ProtocolError`.
- `Request.new()` creates request settings with an empty `headers` array and
  defaults of a 30-second limit on the whole exchange and three followed
  redirects.
  Each header entry is a `"Name: value"` string. Set `body`, `timeout_ms`, or
  `max_redirects` on the request before calling
  `Response.send(method, url, req)`. `post(url, req)`, `put(url, req)`,
  `delete(url, req)`, and `head(url, req)` are thin method-specific wrappers
  over it.

    <!-- given
    module std from @std()
    -->
    ```doxa
    var req is std.http.Request.new()
    req.body is "hello"
    @push(req.headers, "Content-Type: text/plain")
    @push(req.headers, "X-Trace: demo")
    const response is std.http.post("https://example.com/submit", req)
    ```
- `Response.statusCode()`, `body()`, `header(name)`, and `hasHeader(name)` are
  accessors. `header` returns every matching value in order and compares names
  case-insensitively.
- `timeout_ms` and `getWithTimeout(url, timeout_ms)` bound the whole exchange:
  name resolution, connecting, the TLS handshake, sending, and receiving. A
  value of `0` disables the deadline.
- Redirects are followed up to `max_redirects` times (three by default); an
  exhausted limit is `Other`, `TooManyHttpRedirects`. `Authorization`,
  `Proxy-Authorization`, `Cookie`, and `Cookie2` are stripped when the redirect changes the strict
  origin (scheme, host, or effective port). Other custom headers continue to
  the destination.
- The server primitives bind only to loopback: `listen(port)` (use `0` for an
  ephemeral port), `localPort(listener)`, `accept(listener)`, `close(handle)`,
  and the request/response pair `readRequest(connection)` /
  `ServerRequest.take(connection)` and
  `respond(connection, status, headers, body)`. `readRequest` is
  **non-blocking**: it returns `1` when a request is ready (read it with
  `ServerRequest.take`, a `ServerRequest` whose `.verb`, `.target`, and
  `.body_text` hold the parsed fields, `path()` the target without its query
  string, and `header(name)` / `hasHeader(name)`
  reading repeated request headers case-insensitively), `0` when none has
  arrived yet (retry on the next `Readable` event), and `-1` once the
  connection has ended; it returns `int | error.Err`, the error being
  `InvalidInput`, `InvalidHandle` for a handle the library does not know. A
  malformed or oversized request never reaches the program: the library answers
  it (400, 413, 417, or 431) and reports the connection `Closed`. `respond` must
  follow a successfully parsed request (otherwise it is `Other`,
  `NotOpenForWriting`); its
  `headers` argument is an array of `"Name: value"` strings, as in `Request`,
  and the library supplies `Content-Length` and connection framing. A header
  with a line ending in it is `InvalidInput`, `HttpHeadersInvalid`. A client that asks for
  `Connection: close` gets it back, and `keepAlive(connection)` reports whether
  the request may reuse the connection. `accept(listener)` is the low-level
  primitive; a poll loop reads requests from `poll` events instead.

- `poll(listener, timeout_ms)` waits across the listener and every live
  connection at once and returns `Event[] | error.Err` (`InvalidInput`,
  `InvalidHandle` for a listener that is not open). Each `Event` carries a connection
  `handle` and a `kind :: EventKind`: `Accepted` for a freshly accepted
  connection, `Readable` for a complete request or message waiting, and
  `Closed` once a connection has ended (`closeReason(connection)` says why).
  One `poll` reports a connection at most once, and keeps reporting it while
  messages remain unread. `timeout_ms == 0` polls immediately and a negative
  value blocks until an event; closing the listener closes its connections and
  is the way to stop a loop. Connections are served by background tasks, so a
  slow peer never holds up another; `setLimit(limit, value)` adjusts the caps
  and deadlines (open connections, header/body/message sizes, idle and read
  deadlines) for connections opened afterwards. A server serves many
  keep-alive clients without
  blocking on any one connection by polling instead of calling `accept`
  directly:

    <!-- given
    module std from @std()
    -->
    ```doxa
    const listener is std.http.listen(0) as int else 0
    while true {
        const events is std.http.poll(listener, 1000) as std.http.Event[] else @panic("the listener closed")
        for i while i < @length(events) do i += 1 {
            const event is events[i]
            if event.kind == std.http.EventKind.Closed then {
                std.http.close(event.handle)
            } else {
                # 1 = request ready, 0 = wait for more bytes, -1 = ended.
                const status is std.http.readRequest(event.handle) as int else -1
                if status == 1 then {
                    const value is std.http.ServerRequest.take(event.handle)
                    std.http.respond(event.handle, 200, ["Content-Type: text/plain"], "hello {value.target}")
                } else if status < 0 then {
                    std.http.close(event.handle)
                }
            }
        }
    }
    ```

- `Router` matches request paths to integer route ids as data:
  `Router.new()`, `add(verb, pattern, id)`, and
  `router.find(verb, path) → Route | nothing`, where `path` is what
  `ServerRequest.path()` returns. A pattern segment written
  `:name` captures the matching path segment, and `Route.param(name)` reads the
  capture. Matching is exact per segment and verb, so `/users/:id` matches
  `/users/42` with `param("id") == "42"`, but not `/users/42/posts` or a
  different verb. (`{}` placeholders are not usable: Doxa string literals
  interpolate on `{`.)

    <!-- given
    module std from @std()
    -->
    ```doxa
    var router is std.http.Router.new()
    router.add("GET", "/users/:id", 1)

    const matched is router.find("GET", "/users/42")
    matched as std.http.Route then {
        const id is matched.param("id") as string else ""
        @print("user {id}\n")
    } else {
        @print("no such page\n")
    }
    ```

- `download(url, req)` / `downloadUrl(url, destination, req)` use the same
  redirect, timeout, and status handling as requests, but stream response bytes directly
  to the destination file, and return the response status as `int | error.Err`.
  A non-2xx status is the server's answer, not a failure: its body is written
  like any other. A file that cannot be written fails with its own error, such
  as `Other`, `NoSpaceLeft`. `req.timeout_ms` covers the whole download: raise it
  for a large file, or set 0 for no limit.
- WebSockets upgrade a connection after its handshake request has been read.
  `wsAccept` does both steps; `isWebSocket(connection)` reports whether the
  handshake has completed, and `upgradeWebSocket(connection)` completes the RFC
  6455 handshake on a request `readRequest` reported. `wsSend(connection, op,
  data)` sends one frame, and `wsRead(connection)` takes the next `Message`,
  whose `op` is `WsOp.Text`, `Binary`, `Ping`, `Pong` or `Close` and whose
  `data` is the payload. A frame sent to a connection that has ended is
  `Closed`; `wsClose` on one is no failure. Fragmented messages are reassembled
  before they are surfaced, and control frames are surfaced rather than handled
  silently, so the caller owns ping/pong/close policy. Frames are read in the
  background, so a partial frame from one peer cannot stall other connections. A
  WebSocket with no incoming frame for `Limit.IdleMs` (120 s by default) is
  closed as `CloseReason.IdleTimeout`; until heartbeats land, a peer stays open
  by sending something, a ping included, within it. A text message that is not
  valid UTF-8, a malformed close frame, or a frame larger than 16 MiB fails the
  connection with the corresponding Close code (`1007` / `1002` / `1009`).

    - `wsAccept(connection)` completes the handshake once the request is buffered
      and returns `true` once the connection is a WebSocket (it is a no-op after).
      It returns `false` while no request has arrived. A request that is not an
      upgrade is answered `426 Upgrade Required`.
    - `wsRead(connection)` returns the next `Message`, or `nothing` when none is
      waiting. It fails as `Closed` once the peer has closed and every message is
      read, and as `Other`, `ProtocolError` on a protocol or size violation.
    - `wsText`, `wsBinary`, `wsPing`, `wsPong` name the common kinds, and
      `wsClose(connection)` sends a Close frame and drops the connection.

    <!-- given
    module std from @std()
    -->
    ```doxa
    const listener is std.http.listen(0) as int else 0
    while true {
        const events is std.http.poll(listener, 1000) as std.http.Event[] else @panic("the listener closed")
        for i while i < @length(events) do i += 1 {
            const event is events[i]
            if event.kind == std.http.EventKind.Closed then {
                std.http.close(event.handle)
            } else if std.http.wsAccept(event.handle) then {
                var reading is true
                while reading {
                    const m is std.http.wsRead(event.handle)
                    m as std.http.Message then {
                        const message is m
                        if message.op == std.http.WsOp.Text then {
                            std.http.wsText(event.handle, "echo: {message.data}")
                        } else if message.op == std.http.WsOp.Close then {
                            std.http.wsClose(event.handle)
                            reading is false
                        }
                    } else {
                        reading is false
                    }
                }
            }
        }
    }
    ```

- Client WebSockets (dialing out to `ws://` / `wss://`) are not available yet.
  The WebSocket surface described above is server-side only.


## IO

`std.io` writes to standard output and standard error and reads standard
input.

- `print(text)` and `println(text)` write to standard output, `eprint` and
  `eprintln` to standard error; the `ln` forms add the platform's line ending
  (`\r\n` on Windows). Each returns `nothing | error.Err`, the error being what
  the write ran into, such as `Closed`, `BrokenPipe`.
- `input()` returns the next line without its `\n` or `\r\n`,
  `inputByte()` the next byte, and `inputPrompt(prompt)` prints `prompt` and
  then reads a line. At the end of input each returns `nothing`: running out of
  input is an outcome, not an error. A failed read is an `error.Err`; a line
  longer than the 4 KiB input buffer is `Other`, `StreamTooLong`.
- Every read goes through one buffered reader, so a byte read after a line
  sees what the line read buffered past it.

## JSON

`std.json` parses a document into a handle-based tree and writes one back out.
A `Node` is a small generation-checked handle into a single document slot, so
retaining one past the next `parse` is safe: it reads as `Kind.Invalid` rather
than a dangling value.

```doxa
module std from @std()

const result is std.json.Node.parse("\{\"name\":\"doxa\",\"stars\":5\}")
match result {
    std.json.Node then {
        const name is result.field("name")
        match name {
            std.json.Node then @print("{name.text()}\n")
            else @print("no name\n")
        }
    }
    else {
        @print("malformed\n")
    }
}
```

- `parse(text)` returns `Node | error.Err`. Text that is not JSON is
  `InvalidInput`, named as Zig's parser names it: `SyntaxError` for a malformed
  document, `UnexpectedEndOfInput` for one that stops early, `DuplicateField`
  for a repeated key. Objects keep their key order.
- The writer refuses what that parser would reject, by the same names: a write
  the grammar does not allow (a value where a key was expected, an unbalanced
  `end()`, a second root value, NaN or infinity, a tetra's `both` or
  `neither`) is `SyntaxError`, and `finish()` with a container still open or
  nothing written is `UnexpectedEndOfInput`. Text that is not UTF-8 is
  `InvalidUtf8`.
- `kind()` never fails and returns a `Kind`: `Invalid`, `Null`, `Boolean`,
  `Integer`, `Number`, `Text`, `Array`, or `Object`. An integer that the runtime
  could not fit in `i64` or an exponent beyond the float range arrives as
  `Number` (`1e400` reads as infinity from `floatValue()`). JSON does not tell
  `5.0` from `5`, so either may arrive as `Integer`; `floatValue()` reads both
  kinds.
- `count()`, `element(index)`, `field(name)`, `key()`, `text()`, `intValue()`,
  `floatValue()`, and `booleanValue()` are strict: a wrong kind, a missing
  field, or an out-of-range index yields `nothing`. `count` works on arrays and
  objects; `field` only on objects; the value accessors only on the matching
  scalar kind, but for `floatValue()` on an `Integer`.
- Writing mirrors the document shape: `beginObject()` / `beginArray()` open a
  container, `writeKey(name)` precedes a member value, and `end()` closes it.
  `finish()` returns the escaped text as `string | error.Err` and releases
  the writer; the next writer call starts a fresh document. A refused write
  refuses the rest of its document, and `finish()` reports it; the document
  after it starts clean.
- The writer emits `\b`, `\f`, `\n`, `\r`, `\t` as their two-character escapes
  and any other control byte below `0x20` as a lowercase `\u00xx` sequence. It
  validates UTF-8 before quoting and refuses NaN or infinity.

## Math

`std.math` holds the numeric limits, and `min`, `max` and `floor`. Each limit is
a constant expression, so a call folds to its value. Wrapping arithmetic is the `+%`, `-%` and `*%` operators,
not a library call ([Overflow and wrapping](math.md#overflow-and-wrapping)).

```doxa
module std from @std()

function inRange(x :: int, delta :: int) returns tetra {
    return delta <= 0 or x <= std.math.maxInt() - delta
}
```

- Limits: `maxInt()` and `minInt()` (`i64`), `maxByte()` and `minByte()`
  (`0xFF`, `0x00`), `maxFloat()` (the largest finite `float`), `minFloat()`
  (`-maxFloat()`, the lowest finite `float`), and `minNormalFloat()` (the
  smallest positive normal `float`).
- The functions wrap the intrinsics [`@min`, `@max` and `@floor`](methods.md#numbers),
  which take any numeric type but leave NaN to the caller.
- `min(a, b)` and `max(a, b)` are the lesser and the greater of two `int`s. A
  `byte` widens to an `int`, and the result is an `int`.
- `fmin(a, b)` and `fmax(a, b)` are the same for two `float`s. If either is NaN
  the result is NaN. Of two equal values they return the first, so
  `fmin(0.0, -0.0)` is `0.0` and `fmin(-0.0, 0.0)` is `-0.0`.
- `floor(x)` is the greatest whole number not above `x`, as a `float`, so it
  never fails: NaN, an infinity and `-0.0` are their own floor. `@int(floor(x))`
  is the `int`, and faults where no `int` holds it; `@int(x)` alone truncates
  toward zero. For two `int`s, `//` already floors.

## Methods

`std.methods` wraps the collection intrinsics with bounds and empty-collection
checks, and parses or validates numeric conversions. Failures use
`error.Method`. See
[Standard-library wrappers](methods.md#standard-library-wrappers) for the
wrapper overview.

- `push(^collection, value)` appends to a `string` or scalar/string array and
  returns `nothing | error.Method`: `Unexpected`, with nothing added, when the
  value's type does not match the collection.
- `insert(^collection, index, value)` returns `nothing | error.Method`:
  `OutOfBounds` outside `0..length`, and `Unexpected` when the value's type
  does not match the collection.
- `clear(^collection)` empties a string or array. `find(collection, value)`
  returns the first matching index or `-1`.
- `popString`, `popInt`, `popFloat`, `popByte`, `popTetra`, and
  `popStringArray` return the popped element or `error.Method.EmptyCollection`.
- `removeString`, `removeInt`, `removeFloat`, `removeByte`, `removeTetra`, and
  `removeStringArray` return the removed element or `error.Method.OutOfBounds`.
- `sliceString`, `sliceInt`, `sliceFloat`, `sliceByte`, `sliceTetra`, and
  `sliceStringArray` return the requested range or `error.Method.OutOfBounds`.
- `toInt(value)`, `toFloat(value)`, and `toByte(value)` accept
  `int | float | byte | string`. `toInt` returns `error.Method.InvalidNumber`
  for a NaN float or for text that is not an integer in range, and
  `error.Method.Overflow` for an out-of-range float. `toFloat` returns `error.Method.InvalidNumber` for
  invalid text or NaN. `toByte` returns `error.Method.InvalidNumber` for invalid
  text or NaN and `error.Method.Overflow` for a numeric value outside `0..255`.

## Process

`std.process` runs other programs and reads the program's own arguments and
environment. Running a program comes in two forms: one passes a command line
to the platform shell, the other starts a program directly with its arguments.

```doxa
import process from @std()

# Portable: no shell, so the path and arguments arrive as written.
const run is process.execCaptureArgs("bin/tool", ["--version"]) as process.Run else {
    return
}
if run.term.succeeded() then @print(run.stdout)

# Shell: the command line is cmd.exe's on Windows, `sh`'s elsewhere.
const built is process.execOk("make all")
```

- **Shell commands.** `exec(command)` runs `command` and waits for it;
  `execCapture(command)` also captures what it writes; `execOk(command)` says
  whether it ran and exited 0. The text is handed to the platform shell
  unchanged: `cmd.exe` on Windows, `sh -c` elsewhere. Its grammar is that
  shell's: quoting, pipes, `%VAR%` or `$VAR`. On Windows `/` begins a switch,
  so an unquoted relative program path must use `\` (`bin\tool`) or be quoted
  (`"bin/tool"`); `bin/tool` runs `bin` with the switch `/tool`.
- **Programs.** `execArgs(program, arguments)` runs `program` and waits for
  it; `execCaptureArgs(program, arguments)` also captures what it writes. No
  shell is involved: `program` is a path (`/` or `\` on Windows) or a name
  looked up on `PATH`, and each argument arrives as one argument. These are
  the form to use for a path a program computed, such as a build script
  running what it just compiled. `execArgsEnv` and `execCaptureEnv` take two
  more arrays, `env_keys` and `env_values`, set in the child's environment on
  top of the parent's. `execArgsIn(dir, program, arguments)` runs the program
  with `dir` as its working directory, from where a relative `program` is also
  looked for.
- **Results.** The `exec` forms return a `Term`, how the child ended: `kind`
  (`TermKind.Exited`, `Signal`, `Stopped` or `Unknown`, as Zig reports it) and
  `code`, the exit status or signal number. `term.succeeded()` is "exited with
  0". The capture forms return a `Run`: its `term`, and the child's `stdout`
  and `stderr`. A non-zero exit is part of the result, not an error.
- **Failures** are `error.Err` values: a program that does not exist is
  `NotFound`, one that cannot run `AccessDenied` or `InvalidInput`,
  `InvalidExe`. Text holding a NUL byte is `InvalidInput`, `InvalidArgument`.
  `env_keys` and `env_values` of different lengths, or a name that is empty or
  holds `=`, are `InvalidInput`, `InvalidEnvironment`. A failure means the
  program never ran (or could not be waited for); nothing of the result is
  built.
- **The program itself.** `args()` returns every argument, the program's own
  path first; `argc()` is how many, and `argv(index)` one of them, or
  `error.Method.OutOfBounds`. `cwd()` is the working directory, or an
  `error.Err`, `NotFound` when it has been deleted. `getenv(name)` is an environment variable as the program
  started with it, or `nothing` when it is not set. `exit(code)` ends the
  program with `code`; a POSIX parent sees its low byte.

## Random

`std.random.random()` returns a random `float` in `[0, 1)`. It has no error
result and exposes no seed or mutable state handle.

## Time

`std.time` reads the clocks and sleeps. Its functions return `int` or
`nothing` and have no error result.

- `unix()` is the number of seconds since the Unix epoch and `unixMs()` the
  number of milliseconds; both use the wall clock.
- `unixNs()` is the wall clock in nanoseconds. `monotonic()` is a monotonic clock
  in nanoseconds for measuring elapsed time and is not tied to the date.
- `sleep(ms)` and `sleepSeconds(s)` pause the program for that many
  milliseconds or seconds. A non-positive duration returns immediately.

## TUI

> **Experimental in beta.** Only headless sessions under pipes are supported;
> real-terminal backends (POSIX termios/size/SIGWINCH and Windows console) are
> deferred. Do not rely on terminal UI as a stable beta surface.

`std.tui` draws a terminal UI: a session on the alternate screen, a screen
of styled cells written by difference, and key, paste and mouse events. A
process has one terminal, so the API is module functions with no handle to
pass around.

```doxa
import tui from @std()
import error from @std()

entry function main() {
    const opened is tui.enter()
    opened as error.Err then {
        @print("no terminal UI here: {opened.res}\n")
        @exit(1)
    } else {}
    var running is true
    while running {
        tui.clear()
        var area is tui.screen().inset(1)
        tui.box(area, tui.Border.Rounded, tui.Style.plain())
        var inside is area.inset(1)
        const line is inside.cutTop(1)
        tui.text(line.x, line.y, "Press q to quit", tui.Style.plain().bold())
        tui.present()
        const events is tui.poll(-1) as tui.Event[] else {
            break
        }
        each event in events {
            event as tui.Key then {
                if event.text == "q" then running is false
            } else {}
        }
    }
    tui.leave()
}
```

- **A session.** `enter()` opens it and `leave()` restores everything it
  changed. While it is open the program owns stdin and stdout. However the
  program ends — a return, `@exit`, a fault, a crash — the session is
  restored before anything else is written, so a fault's line lands on the
  main screen. When neither stdin nor stdout is a terminal, the session is
  headless: it changes no terminal mode, sizes the screen 80×24, reads
  stdin's bytes as typed input, and writes the screen's stream to stdout, so
  a TUI program can run under pipes. With a terminal on either stream,
  `enter` fails with `Kind.Unsupported`, because the terminal backends are
  deferred in beta, as it does on a target with no terminal backend.
- **Drawing.** `clear()`, `text(x, y, s, style)`, `fill(area, s, style)` and
  `box(area, border, style)` draw into the screen, clipped to it, and
  `showCursor(x, y)` or `hideCursor()` set where the terminal's cursor shows.
  `present()` writes the cells that changed, in one write and inside
  synchronized output; a present that changes nothing writes nothing, and
  `repaint()` makes the next one redraw every cell. `text` returns the
  column after the last cluster it drew. A draw has no error result: one
  that runs out of memory ends the program with the out-of-memory fault.
- **Styles.** A `Style` is built from `Style.plain()` by methods that return a
  changed copy: `fg(color)`, `bg(color)`, `bold()`, `dim()`, `italic()`,
  `underline()`, `reverse()` and `strike()`. A `Color` is `Color.default()`,
  one of the sixteen named colors (`Color.red()`, `Color.brightBlue()`, …),
  `Color.index(n)` from the 256-color palette, or `Color.rgb(r, g, b)`.
- **Layout.** A `Rect` is `x`, `y`, `width` and `height` in cells, and may
  reach past the screen's edges; a negative width or height is an empty
  rect. `cutTop(n)`, `cutBottom(n)`, `cutLeft(n)` and `cutRight(n)` return a
  strip and shrink the rect to the rest, so a `var` rect is laid out a strip
  at a time. `inset(n)` and `center(w, h)` return a new rect, and
  `rows(count)` and `columns(count)` a `Rect[]` whose sizes differ by at
  most one. `contains(x, y)` says whether a cell is inside, such as where a
  mouse report landed.
- **Text.** Byte offsets do not count columns, so `width(s)` measures `s` on
  the screen, `fit(s, columns)` is the byte length of the longest prefix
  that fits, and `nextBoundary(s, offset)` and `previousBoundary(s, offset)`
  step a cursor between clusters. A cluster is a character and the
  combining marks on it, and its width is what a terminal that counts code
  points draws: two columns for a wide character, none for a mark.
- **Input.** `poll(timeout_ms)` returns every event that is ready, waiting up
  to `timeout_ms` for the first (0 does not wait, negative waits
  indefinitely), and an empty array when the time passes with none.
  `nothing` is the end of input. An `Event` is a `Key`, a `Paste`, a `Mouse`
  report (after `mouse(true)`) or a `Resize`. A key's `code` is a `KeyCode`,
  `Char` with `text` the character typed, and its modifiers are `shift`,
  `ctrl` and `alt`. In a session Ctrl-C is a key, not a signal. A lone ESC is
  the Escape key once 25 ms pass with nothing after it, and Alt-[ and
  Alt-Shift-O, which begin as longer sequences do, wait the same 25 ms.
  Outside a session, `poll` is `Other`, `NotOpenForReading`, and `present` and
  `mouse` are `Other`, `NotOpenForWriting`.
- **Sharing the terminal.** While a session is open, `@print`, `std.io` and
  `peek` still write straight to the stream, so their output lands among the
  frames; `repaint()` recovers the screen after it. And bytes `std.io` has
  read from stdin before `enter`, but not yet handed back, are never seen by
  `poll`.
