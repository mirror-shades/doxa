# Standard Library

## How to use
The standard library is imported like any other module. `@std()` is its specifier, the string `"std//std.doxa"` (the file `std.doxa` under the `std` root; see [Modules](modules.md#specifiers)).
```doxa
module std from @std()
```

`std.channel`, `std.sort`, `std.text`, `std.wait`, and `start` and `launch` of
`std.process` are [experimental](supported-surface.md#standard-library): they can
change in any version.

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
| `Unsupported` | `OperationUnsupported`, `OpcodeNotSupported`, `UnsupportedUriScheme` |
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

## Channel

`std.channel` sends messages between programs on one computer, of one user. It
is experimental, and returns `Unsupported` on Windows.

One program listens at a path and others connect to it, or a program makes both
ends with `pair` and [lends](#process) one to a program that it starts. Every
connection is a number. What happens on any of them comes from `next`, as an
event: `Opened`, `Message` or `Ended`.

```doxa
import channel, wait from @std()

const HELLO is 1

function serve(path :: string) {
    const listener is channel.listen(path) as int else { return }
    const source is channel.source() as int else { return }
    do {
        const event is channel.next()
        event as channel.Event then {
            if event.kind == channel.Kind.Message and event.code == HELLO then {
                const name is channel.takeText()
                const age is channel.takeInt()
                if channel.isWhole() then {
                    @print("{name} is {age}\n")
                } else {
                    channel.close(event.connection)
                }
            }
        } else {
            wait.any([source], -1)
        }
    }
}

function greet(path :: string) {
    const server is channel.connect(path) as int else { return }
    channel.begin(server, HELLO)
    channel.putText("Ada")
    channel.putInt(36)
    channel.finish()
}
```

- **A message** is a code that the two programs have agreed on, and values. They
  are put and taken one at a time and in the same order. Taking what is not there
  gives 0 or `""`, and `isWhole()` is then false: take everything, check once,
  and only then act on it. In a loop over a count that the peer sent, also end on
  `isSpoiled()`.
- **Nobody is waited for** by a program that listens, or that holds `pair`'s
  `connection`. What a peer has not read is kept and goes out with later calls of
  `next`. A peer that leaves 4 MiB is cut off. A program that has connected, or
  was given its connection, waits in `finish` until the peer has room.
- **Limits.** A message holds at most 1 MiB. `finish` refuses a longer one, one
  with a value that does not fit, and one to a peer that has ended; nothing of it
  is sent then.
- **Who is there.** `listen` admits programs of the same user only, and its
  socket can be opened by nobody else. Apart from that a peer is not to be
  trusted: check what it sends.
- **Other languages** can take part: a message is the number of bytes of its
  values and its code, four bytes each, and then the values, all little-endian.
  `putInt` and `putFloat` take eight bytes, `putInt32` four, and `putText` the
  number of bytes in four and then those.

## File

`std.file` reads, writes and lists files and directories relative to the
working directory. A failing call returns an [`error.Err`](#errors): a missing
file is `NotFound`, making a directory that is there `AlreadyExists`, and
deleting a non-empty one without `recursive` is `Other`, `DirNotEmpty`. A path
that cannot be right is `InvalidInput`: an empty one, a directory read as a file
or copied as one, a file listed as a directory, or a directory copied into
itself. `isDir`, `isFile` and `isPresent` answer a
question and never fail.

`read` returns a whole file, also one whose size the system does not tell, such
as those in `/proc`. `readUpTo(path, most)` stops after `most` bytes, for a file
that somebody else wrote and that could be of any length.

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
  and the request/response pair `readRequest(connection)` and
  `respond(connection, status, headers, body)`. `readRequest` is
  **non-blocking** and returns `ServerRequest | nothing | error.Err`: the
  request when one is ready, `nothing` when none has arrived yet (retry on the
  next `Readable` event), and an error that is `Closed` once the connection has
  ended, or `InvalidInput`, `InvalidHandle` for a handle the library does not
  know. A `ServerRequest`'s `.verb`, `.target`, and `.body_text` hold the parsed
  fields, `path()` is the target without its query string, and `header(name)` /
  `hasHeader(name)` read repeated request headers case-insensitively. A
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
                # A request, nothing until more bytes come, or an error.
                const request is std.http.readRequest(event.handle)
                request as std.http.ServerRequest then {
                    std.http.respond(event.handle, 200, ["Content-Type: text/plain"], "hello {request.target}")
                } else {
                    request as std.error.Err then std.http.close(event.handle) else {}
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
      upgrade is answered `426 Upgrade Required`. It fails as `Closed` when the
      connection ended before its handshake.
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
            } else if std.http.wsAccept(event.handle) as tetra else false then {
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
than a dangling value. Its other methods then give `nothing`, as for a field that
is not there, so take what you need from a document before parsing another, or
calling a function that does. There is one document being written, too: a
function called between `beginObject()` and `finish()` must not write its own.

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
  `end()`, a second root value, a tetra's `both` or
  `neither`) is `SyntaxError`, and `finish()` with a container still open or
  nothing written is `UnexpectedEndOfInput`. Text that is not UTF-8 is
  `InvalidUtf8`.
- `kind()` never fails and returns a `Kind`: `Invalid`, `Null`, `Boolean`,
  `Integer`, `Number`, `Text`, `Array`, or `Object`. An integer that the runtime
  could not fit in `i64` arrives as `Number`. A number too large for a `float`
  (`1e400`) makes `parse` fail with `Overflow`. JSON does not tell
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
  validates UTF-8 before quoting.

## Math

`std.math` holds the numeric limits. Each limit is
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
- `@min`, `@max` and `@floor` are [intrinsics](methods.md#numbers).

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
- `popString`, `popInt`, `popFloat`, `popByte`, `popTetra`, and
  `popStringArray` return the popped element or `error.Method.EmptyCollection`.
- `removeString`, `removeInt`, `removeFloat`, `removeByte`, `removeTetra`, and
  `removeStringArray` return the removed element or `error.Method.OutOfBounds`.
- `sliceString`, `sliceInt`, `sliceFloat`, `sliceByte`, `sliceTetra`, and
  `sliceStringArray` return the requested range or `error.Method.OutOfBounds`.
- `toInt(value)`, `toFloat(value)`, and `toByte(value)` accept
  `int | float | byte | string`. `toInt` returns `error.Method.InvalidNumber`
  for text that is not an integer in range, and
  `error.Method.Overflow` for an out-of-range float. `toFloat` returns `error.Method.InvalidNumber` for
  invalid text, `inf`, `nan` and a number too large for a `float` included.
  `toByte` returns `error.Method.InvalidNumber` for invalid text and `error.Method.Overflow` for a numeric value outside `0..255`.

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
- **Programs beside this one** (experimental, `Unsupported` on Windows).
  `start(program, arguments, options)` does not wait for the program's end but
  returns a `Child`. Its `source` is ready for [`wait.any`](#wait) once it has
  ended, `ended()` then tells how, and `wait()` waits for that; one of the two has
  to be called for every child. `stop()` asks it to end and `kill()` ends it.
  `launch` starts a program that is on its own from the beginning, as a launcher
  would. `Options.new()` is nothing special; its fields set the working directory,
  add and leave out environment variables, and lend the program one end of a
  [channel](#channel). Of this program's open files it gets standard input,
  output and error, and what it is lent.

  ```doxa
  import channel, process from @std()

  function startHelper() returns process.Child | nothing {
      const pair is channel.pair() as channel.Pair else { return nothing }
      var options is process.Options.new()
      options.lend is pair.theirs
      options.lend_as is "HELPER_LINK"
      const helper is process.start("helper", [], options) as process.Child else { return nothing }
      return helper
  }
  ```

  The helper finds its end with `channel.inherited("HELPER_LINK")`.
- **The program itself.** `args()` returns every argument, the program's own
  path first; `argc()` is how many, and `argv(index)` one of them, or
  `error.Method.OutOfBounds`. `cwd()` is the working directory, or an
  `error.Err`, `NotFound` when it has been deleted. `getenv(name)` is an environment variable as the program
  started with it, or `nothing` when it is not set. `exit(code)` ends the
  program with `code`; a POSIX parent sees its low byte.

## Random

`std.random.random()` returns a random `float` in `[0, 1)`. It has no error
result and exposes no seed or mutable state handle.

## Sort

`std.sort` is experimental. `ascending(^list)` sorts an `int[]`, `float[]` or
`string[]` in place, strings byte by byte. `order(keys)` returns the indices of
the keys in ascending order, and equal keys in the order they were in. It sorts
anything that has a key:

```doxa
import sort from @std()

struct File {
    public name :: string,
    public size :: int,
}

function bySize(files :: File[]) returns File[] {
    var sizes :: int[] is []
    each file in files { @push(sizes, file.size) }
    var sorted :: File[] is []
    each index in sort.order(sizes) { @push(sorted, files[index]) }
    return sorted
}
```

Strings that are sorted in place are written again, so sorting one array of them
over and over for as long as the program runs takes more memory each time
([what a field held is not reused](memory.md)). Keep such an array as it is, and
use `order`.

## Text

`std.text` is experimental. `words(text)`, `lines(text)` and
`split(text, separator)` take a text apart; `startsWith` and `endsWith` compare
one end of it. `cut(text, most)` keeps at most so many bytes and divides no
UTF-8 character. `printable(text)` leaves out what could harm where a text from
elsewhere is shown: control characters, characters that turn the direction of
the text around them, and bytes that are not UTF-8.

`text.Store` holds texts that change for as long as the program runs. A
variable that outlives the work on it keeps every string it ever held until the
program ends; a store writes each over the old ones.

```doxa
import text from @std()

var titles is text.Store.new()
const title is titles.add("untitled")

function rename(name :: string) {
    if not titles.equals(title, name) then titles.set(title, name)
}
```

## Time

`std.time` reads the clocks and sleeps. Its functions return `int` or
`nothing` and have no error result.

- `unix()` is the number of seconds since the Unix epoch and `unixMs()` the
  number of milliseconds; both use the wall clock.
- `unixNs()` is the wall clock in nanoseconds. `monotonic()` is a monotonic clock
  in nanoseconds for measuring elapsed time and is not tied to the date.
- `sleep(ms)` and `sleepSeconds(s)` pause the program for that many
  milliseconds or seconds, and `sleepUs(us)` for microseconds. A non-positive
  duration returns immediately.

## Wait

`std.wait` is experimental. `any(sources, timeout_ms)` waits for several things
at once and returns, for each, whether it is ready. A source is a number from
the module that does the work: `channel.source()`, a `process.Child`'s `source`,
or `wait.stops()`. On Windows it is `Unsupported`.

```doxa
import process, wait from @std()

function runUntilStopped(program :: string) {
    const stops is wait.stops() as int else { return }
    const child is process.start(program, [], process.Options.new()) as process.Child else { return }
    wait.any([stops, child.source], -1)
    if wait.isStopping() then child.stop()
    child.wait()
}
```

`stops()` changes what Ctrl+C and the system's request to stop do: the program
is told and goes on, so it has to end by itself when `isStopping()` is true.
Nothing is lost that happens between looking at a source and waiting for it: it
is ready until it has been dealt with.
