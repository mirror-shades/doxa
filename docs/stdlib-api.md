# Standard Library API

> **Generated file.** Built from the Doxa standard library sources by
> `scripts/gen_stdlib_docs.zig`. Do not edit by hand; run `zig build docs`
> to regenerate it after changing anything under `std/`.

Each section is one standard-library module. Every entry shows its declared
signature, the description comment that precedes it in the source, and a
collapsible copy of the full source declaration.

## `std.io`

### `print`

```doxa
public function print(text :: string) returns nothing | error.Err
```

Write `text` to standard output, with nothing added.

<details>
<summary>Source</summary>

```doxa
public function print(text :: string) returns nothing | error.Err {
    return IO.print(text)
}
```

</details>

### `println`

```doxa
public function println(text :: string) returns nothing | error.Err
```

Write `text` and a line ending (`\r\n` on Windows, `\n` elsewhere) to
standard output.

<details>
<summary>Source</summary>

```doxa
public function println(text :: string) returns nothing | error.Err {
    return IO.println(text)
}
```

</details>

### `eprint`

```doxa
public function eprint(text :: string) returns nothing | error.Err
```

`print`, to standard error.

<details>
<summary>Source</summary>

```doxa
public function eprint(text :: string) returns nothing | error.Err {
    return IO.eprint(text)
}
```

</details>

### `eprintln`

```doxa
public function eprintln(text :: string) returns nothing | error.Err
```

`println`, to standard error.

<details>
<summary>Source</summary>

```doxa
public function eprintln(text :: string) returns nothing | error.Err {
    return IO.eprintln(text)
}
```

</details>

### `input`

```doxa
public function input() returns string | nothing | error.Err
```

The next line of standard input, without its line ending, or `nothing` at
the end of input.

<details>
<summary>Source</summary>

```doxa
public function input() returns string | nothing | error.Err {
    const line is IO.input() as Line else {
        return line
    }
    if line.ended then return nothing
    return line.text
}
```

</details>

### `inputByte`

```doxa
public function inputByte() returns byte | nothing | error.Err
```

The next byte of standard input, or `nothing` at the end of input.

<details>
<summary>Source</summary>

```doxa
public function inputByte() returns byte | nothing | error.Err {
    const value is IO.inputByte() as int else {
        return value
    }
    if value < 0 then return nothing
    return @byte(value)
}
```

</details>

### `inputPrompt`

```doxa
public function inputPrompt(prompt :: string) returns string | nothing | error.Err
```

`print(prompt)`, then `input()`.

<details>
<summary>Source</summary>

```doxa
public function inputPrompt(prompt :: string) returns string | nothing | error.Err {
    const printed is print(prompt)
    printed as error.Err then return printed else {}
    return input()
}
```

</details>

## `std.process`

### `TermKind`

```doxa
public enum TermKind
```

How a child process ended, as Zig's `std.process.Child.Term` reports it.

<details>
<summary>Source</summary>

```doxa
public enum TermKind {
    Exited,
    Signal,
    Stopped,
    Unknown,
}
```

</details>

### `Term`

```doxa
public struct Term
```

How a child process ended. `code` is the exit status for `Exited`, the signal
number for `Signal` and `Stopped`, and the raw status for `Unknown`.

<details>
<summary>Source</summary>

```doxa
public struct Term {
    public kind :: TermKind,
    public code :: int,

    # Whether the child exited with status 0.
    public method succeeded() returns tetra {
        return this.kind == TermKind.Exited and this.code == 0
    }
}
```

</details>

#### `Term.succeeded`

```doxa
public method succeeded() returns tetra
```

Whether the child exited with status 0.

<details>
<summary>Source</summary>

```doxa
public method succeeded() returns tetra {
        return this.kind == TermKind.Exited and this.code == 0
    }
```

</details>

### `Run`

```doxa
public struct Run
```

A captured run: how the child ended and everything it wrote. A non-zero exit
is part of the result, not an error.

<details>
<summary>Source</summary>

```doxa
public struct Run {
    public term :: Term,
    public stdout :: string,
    public stderr :: string,
}
```

</details>

### `exec`

```doxa
public function exec(command :: string) returns Term | error.Err
```

Run `command` through the system shell (`sh -c`, or `cmd /c` on Windows).
The child shares this process's stdout and stderr.

<details>
<summary>Source</summary>

```doxa
public function exec(command :: string) returns Term | error.Err {
    return Process.exec(command)
}
```

</details>

### `execArgs`

```doxa
public function execArgs(program :: string, arguments :: string[]) returns Term | error.Err
```

Run `program` with `arguments`, no shell. The child shares this process's
stdout and stderr. Text holding a NUL byte, which no child can receive, is
`InvalidInput`, `InvalidArgument`.

<details>
<summary>Source</summary>

```doxa
public function execArgs(program :: string, arguments :: string[]) returns Term | error.Err {
    return Process.execArgs(program, arguments, [], [])
}
```

</details>

### `execArgsEnv`

```doxa
public function execArgsEnv(program :: string, arguments :: string[], env_keys :: string[], env_values :: string[]) returns Term | error.Err
```

`execArgs` with `env_keys[i]` set to `env_values[i]` in the child's
environment, over this process's own. Arrays of different lengths, an empty
name or one with `=` in it are `InvalidInput`, `InvalidEnvironment`.

<details>
<summary>Source</summary>

```doxa
public function execArgsEnv(program :: string, arguments :: string[], env_keys :: string[], env_values :: string[]) returns Term | error.Err {
    return Process.execArgs(program, arguments, env_keys, env_values)
}
```

</details>

### `execArgsIn`

```doxa
public function execArgsIn(dir :: string, program :: string, arguments :: string[]) returns Term | error.Err
```

`execArgs` with `dir` as the child's working directory. A relative `program`
with a separator in it is looked for from `dir` too.

<details>
<summary>Source</summary>

```doxa
public function execArgsIn(dir :: string, program :: string, arguments :: string[]) returns Term | error.Err {
    return Process.execArgsIn(dir, program, arguments)
}
```

</details>

### `execOk`

```doxa
public function execOk(command :: string) returns tetra
```

Whether `command` ran and exited with status 0.

<details>
<summary>Source</summary>

```doxa
public function execOk(command :: string) returns tetra {
    const term is exec(command) as Term else {
        return false
    }
    return term.succeeded()
}
```

</details>

### `execCapture`

```doxa
public function execCapture(command :: string) returns Run | error.Err
```

Run `command` through the system shell and capture what it writes.

<details>
<summary>Source</summary>

```doxa
public function execCapture(command :: string) returns Run | error.Err {
    return Process.capture(command)
}
```

</details>

### `execCaptureArgs`

```doxa
public function execCaptureArgs(program :: string, arguments :: string[]) returns Run | error.Err
```

Run `program` with `arguments`, no shell, and capture what it writes.

<details>
<summary>Source</summary>

```doxa
public function execCaptureArgs(program :: string, arguments :: string[]) returns Run | error.Err {
    return Process.captureArgs(program, arguments, [], [])
}
```

</details>

### `execCaptureEnv`

```doxa
public function execCaptureEnv(program :: string, arguments :: string[], env_keys :: string[], env_values :: string[]) returns Run | error.Err
```

`execCaptureArgs` with `env_keys[i]` set to `env_values[i]` in the child's
environment, over this process's own.

<details>
<summary>Source</summary>

```doxa
public function execCaptureEnv(program :: string, arguments :: string[], env_keys :: string[], env_values :: string[]) returns Run | error.Err {
    return Process.captureArgs(program, arguments, env_keys, env_values)
}
```

</details>

### `args`

```doxa
public function args() returns string[]
```

The program's command-line arguments, the program's own path first.

<details>
<summary>Source</summary>

```doxa
public function args() returns string[] {
    var result :: string[]
    const count is argc()
    for i while i < count do i += 1 {
        @push(result, Process.argAt(i))
    }
    return result
}
```

</details>

### `argc`

```doxa
public function argc() returns int
```

How many command-line arguments there are, the program's own path included.

<details>
<summary>Source</summary>

```doxa
public function argc() returns int {
    return Process.argCount()
}
```

</details>

### `argv`

```doxa
public function argv(index :: int) returns string | error.Method
```

Argument `index`, where 0 is the program's own path. An index outside
`0..argc() - 1` is `OutOfBounds`.

<details>
<summary>Source</summary>

```doxa
public function argv(index :: int) returns string | error.Method {
    if index < 0 or index >= argc() then return error.Method.OutOfBounds
    return Process.argAt(index)
}
```

</details>

### `exit`

```doxa
public function exit(code :: int)
```

End the program with `code`; a POSIX parent sees its low byte.

<details>
<summary>Source</summary>

```doxa
public function exit(code :: int) {
    Process.exit(code)
}
```

</details>

### `cwd`

```doxa
public function cwd() returns string | error.Err
```

The absolute path of the working directory. One that has been deleted is
`NotFound` on Linux.

<details>
<summary>Source</summary>

```doxa
public function cwd() returns string | error.Err {
    return Process.cwd()
}
```

</details>

### `getenv`

```doxa
public function getenv(name :: string) returns string | nothing
```

The variable `name` in the environment the program started with, or
`nothing` when it is not set.

<details>
<summary>Source</summary>

```doxa
public function getenv(name :: string) returns string | nothing {
    const env is Process.getEnv(name)
    if env.found then return env.value
    return nothing
}
```

</details>

## `std.file`

### `makeDir`

```doxa
public function makeDir(path :: string) returns nothing | error.Err
```

Make the directory `path`. Its parent must exist; a `path` that is already
there is `AlreadyExists`.

<details>
<summary>Source</summary>

```doxa
public function makeDir(path :: string) returns nothing | error.Err {
    return File.makeDir(path)
}
```

</details>

### `makePath`

```doxa
public function makePath(path :: string) returns nothing | error.Err
```

Make the directory `path` and every missing parent. One that is already there
is no failure.

<details>
<summary>Source</summary>

```doxa
public function makePath(path :: string) returns nothing | error.Err {
    return File.makePath(path)
}
```

</details>

### `copyFile`

```doxa
public function copyFile(source :: string, destination :: string) returns nothing | error.Err
```

Copy the file `source` to `destination`, replacing a file already there.

<details>
<summary>Source</summary>

```doxa
public function copyFile(source :: string, destination :: string) returns nothing | error.Err {
    return File.copyFile(source, destination)
}
```

</details>

### `delete`

```doxa
public function delete(path :: string, recursive :: tetra) returns nothing | error.Err
```

Delete the file or directory `path`. A directory that is not empty is `Other`,
`DirNotEmpty`, unless `recursive`, which deletes everything in it.

<details>
<summary>Source</summary>

```doxa
public function delete(path :: string, recursive :: tetra) returns nothing | error.Err {
    return File.delete(path, recursive)
}
```

</details>

### `copyDir`

```doxa
public function copyDir(source :: string, destination :: string) returns nothing | error.Err
```

Copy the directory `source` and everything under it into `destination`, made if
missing. Files already there are replaced or kept, never removed. Only files
and directories are copied: a symbolic link is skipped. A `destination` inside
`source` is `InvalidInput`, `BadPathName`. A failure can leave part of the copy
behind.

<details>
<summary>Source</summary>

```doxa
public function copyDir(source :: string, destination :: string) returns nothing | error.Err {
    return File.copyDir(source, destination)
}
```

</details>

### `unzipFile`

```doxa
public function unzipFile(zip_path :: string, unzip_path :: string) returns nothing | error.Err
```

Extract the ZIP archive `zip_path` into the directory `unzip_path`, made if
missing. A failure can leave part of the archive extracted.

<details>
<summary>Source</summary>

```doxa
public function unzipFile(zip_path :: string, unzip_path :: string) returns nothing | error.Err {
    return File.unzipFile(zip_path, unzip_path)
}
```

</details>

### `isDir`

```doxa
public function isDir(path :: string) returns tetra
```

Whether `path` is a directory that can be opened.

<details>
<summary>Source</summary>

```doxa
public function isDir(path :: string) returns tetra {
    return File.isDir(path)
}
```

</details>

### `rename`

```doxa
public function rename(old_path :: string, new_path :: string) returns nothing | error.Err
```

Move the file or directory `old_path` to `new_path`. A file already at
`new_path` is replaced.

<details>
<summary>Source</summary>

```doxa
public function rename(old_path :: string, new_path :: string) returns nothing | error.Err {
    return File.rename(old_path, new_path)
}
```

</details>

### `read`

```doxa
public function read(path :: string) returns string | error.Err
```

The whole content of the file `path`.

<details>
<summary>Source</summary>

```doxa
public function read(path :: string) returns string | error.Err {
    return File.read(path)
}
```

</details>

### `write`

```doxa
public function write(path :: string, content :: string) returns nothing | error.Err
```

Make `content` the whole content of the file `path`, created if missing.

<details>
<summary>Source</summary>

```doxa
public function write(path :: string, content :: string) returns nothing | error.Err {
    return File.write(path, content)
}
```

</details>

### `append`

```doxa
public function append(path :: string, content :: string) returns nothing | error.Err
```

Add `content` to the end of the file `path`, created if missing.

<details>
<summary>Source</summary>

```doxa
public function append(path :: string, content :: string) returns nothing | error.Err {
    return File.append(path, content)
}
```

</details>

### `isPresent`

```doxa
public function isPresent(path :: string) returns tetra
```

Whether anything the program can reach is at `path`.

<details>
<summary>Source</summary>

```doxa
public function isPresent(path :: string) returns tetra {
    return File.isPresent(path)
}
```

</details>

### `isFile`

```doxa
public function isFile(path :: string) returns tetra
```

Whether `path` is a file, not a directory, that can be opened for reading.

<details>
<summary>Source</summary>

```doxa
public function isFile(path :: string) returns tetra {
    return File.isFile(path)
}
```

</details>

### `list`

```doxa
public function list(path :: string) returns string[] | error.Err
```

The names of the entries in the directory `path`, without `.` and `..`, in no
particular order. Each is a name, not a path.

<details>
<summary>Source</summary>

```doxa
public function list(path :: string) returns string[] | error.Err {
    return File.list(path)
}
```

</details>

### `touch`

```doxa
public function touch(path :: string) returns nothing | error.Err
```

Create an empty file at `path`. A file already there keeps its content.

<details>
<summary>Source</summary>

```doxa
public function touch(path :: string) returns nothing | error.Err {
    return File.touch(path)
}
```

</details>

## `std.http`

### `downloadUrl`

```doxa
public function downloadUrl(url :: string, destination :: string, req :: Request) returns int | error.Err
```

Stream `url`'s body into the file `destination` and return the response
status. A non-2xx status is the server's answer, not a failure: its body is
written like any other. `req.timeout_ms` bounds the whole download, so a large
file needs more than `Request.new`'s 30 seconds, or 0 for no limit.

<details>
<summary>Source</summary>

```doxa
public function downloadUrl(url :: string, destination :: string, req :: Request) returns int | error.Err {
    const lines is headerLines(req.headers) as string else {
        return lines
    }
    return HTTP.downloadUrl(url, destination, lines, req.body, req.timeout_ms, req.max_redirects)
}
```

</details>

### `download`

```doxa
public function download(url :: string, req :: Request) returns int | error.Err
```

`downloadUrl` into the file `url` names, in the working directory.

<details>
<summary>Source</summary>

```doxa
public function download(url :: string, req :: Request) returns int | error.Err {
    return downloadUrl(url, HTTP.filenameFromUrl(url), req)
}
```

</details>

### `Response`

```doxa
public struct Response
```

A server's answer to a request.

<details>
<summary>Source</summary>

```doxa
public struct Response {
    status_code :: int,
    raw_headers :: string,
    body_text :: string,

    ## Perform one request. The error arm means no response arrived; a non-2xx
       status is still a `Response`. ##
    public function send(verb :: string, url :: string, req :: Request) returns Response | error.Err {
        const lines is headerLines(req.headers) as string else {
            return lines
        }
        return HTTP.performRequest(verb, url, lines, req.body, req.timeout_ms, req.max_redirects)
    }

    ## The status, such as 200 or 404. ##
    public method statusCode() returns int {
        return this.status_code
    }

    ## The whole body. ##
    public method body() returns string {
        return this.body_text
    }

    ## Every value of the header `name`, in the order received; empty when there is
       none. A name matches whatever its case. ##
    public method header(name :: string) returns string[] {
        var values :: string[]
        const count is HTTP.headerCount(this.raw_headers)
        for i while i < count do i += 1 {
            if HTTP.headerNameMatches(this.raw_headers, i, name) then {
                @push(values, HTTP.headerValueAt(this.raw_headers, i))
            }
        }
        return values
    }

    ## Whether there is a header `name`. A name matches whatever its case. ##
    public method hasHeader(name :: string) returns tetra {
        const count is HTTP.headerCount(this.raw_headers)
        for i while i < count do i += 1 {
            if HTTP.headerNameMatches(this.raw_headers, i, name) then return true
        }
        return false
    }
}
```

</details>

#### `Response.send`

```doxa
public function send(verb :: string, url :: string, req :: Request) returns Response | error.Err
```

Perform one request. The error arm means no response arrived; a non-2xx
status is still a `Response`.

<details>
<summary>Source</summary>

```doxa
public function send(verb :: string, url :: string, req :: Request) returns Response | error.Err {
        const lines is headerLines(req.headers) as string else {
            return lines
        }
        return HTTP.performRequest(verb, url, lines, req.body, req.timeout_ms, req.max_redirects)
    }
```

</details>

#### `Response.statusCode`

```doxa
public method statusCode() returns int
```

The status, such as 200 or 404.

<details>
<summary>Source</summary>

```doxa
public method statusCode() returns int {
        return this.status_code
    }
```

</details>

#### `Response.body`

```doxa
public method body() returns string
```

The whole body.

<details>
<summary>Source</summary>

```doxa
public method body() returns string {
        return this.body_text
    }
```

</details>

#### `Response.header`

```doxa
public method header(name :: string) returns string[]
```

Every value of the header `name`, in the order received; empty when there is
none. A name matches whatever its case.

<details>
<summary>Source</summary>

```doxa
public method header(name :: string) returns string[] {
        var values :: string[]
        const count is HTTP.headerCount(this.raw_headers)
        for i while i < count do i += 1 {
            if HTTP.headerNameMatches(this.raw_headers, i, name) then {
                @push(values, HTTP.headerValueAt(this.raw_headers, i))
            }
        }
        return values
    }
```

</details>

#### `Response.hasHeader`

```doxa
public method hasHeader(name :: string) returns tetra
```

Whether there is a header `name`. A name matches whatever its case.

<details>
<summary>Source</summary>

```doxa
public method hasHeader(name :: string) returns tetra {
        const count is HTTP.headerCount(this.raw_headers)
        for i while i < count do i += 1 {
            if HTTP.headerNameMatches(this.raw_headers, i, name) then return true
        }
        return false
    }
```

</details>

### `listen`

```doxa
public function listen(port :: int) returns int | error.Err
```

Start a server on `port` of this machine's loopback address and return the
listener's handle. Port 0 takes a free one, which `localPort` returns. A port
outside 0 to 65535 is `InvalidInput`, `InvalidPort`.

<details>
<summary>Source</summary>

```doxa
public function listen(port :: int) returns int | error.Err {
    return HTTP.listen(port)
}
```

</details>

### `localPort`

```doxa
public function localPort(handle :: int) returns int | error.Err
```

The port a listener is on. A handle that is not an open listener is
`InvalidInput`, `InvalidHandle`.

<details>
<summary>Source</summary>

```doxa
public function localPort(handle :: int) returns int | error.Err {
    return HTTP.localPort(handle)
}
```

</details>

### `accept`

```doxa
public function accept(handle :: int) returns int | error.Err
```

Wait, with no time limit, for the listener's next connection and return its
handle. A server that has more than one connection uses `poll` instead. An
unknown listener is `InvalidInput`, `InvalidHandle`.

<details>
<summary>Source</summary>

```doxa
public function accept(handle :: int) returns int | error.Err {
    return HTTP.accept(handle)
}
```

</details>

### `ServerRequest`

```doxa
public struct ServerRequest
```

A request a client sent to this server, from `readRequest`.

<details>
<summary>Source</summary>

```doxa
public struct ServerRequest {
    public verb :: string,
    public target :: string,
    public body_text :: string,
    raw_headers :: string,

    ## The path the request is for, without any query string: what a `Router`
       matches. `target` is the whole text as sent. ##
    public method path() returns string {
        const query is @find(this.target, "?")
        if query < 0 then return this.target
        return @slice(this.target, 0, query)
    }

    ## The whole body. ##
    public method body() returns string {
        return this.body_text
    }

    ## Every value of the header `name`, in the order received; empty when there is
       none. A name matches whatever its case. ##
    public method header(name :: string) returns string[] {
        var values :: string[]
        const count is HTTP.headerCount(this.raw_headers)
        for i while i < count do i += 1 {
            if HTTP.headerNameMatches(this.raw_headers, i, name) then {
                @push(values, HTTP.headerValueAt(this.raw_headers, i))
            }
        }
        return values
    }

    ## Whether there is a header `name`. A name matches whatever its case. ##
    public method hasHeader(name :: string) returns tetra {
        const count is HTTP.headerCount(this.raw_headers)
        for i while i < count do i += 1 {
            if HTTP.headerNameMatches(this.raw_headers, i, name) then return true
        }
        return false
    }
}
```

</details>

#### `ServerRequest.path`

```doxa
public method path() returns string
```

The path the request is for, without any query string: what a `Router`
matches. `target` is the whole text as sent.

<details>
<summary>Source</summary>

```doxa
public method path() returns string {
        const query is @find(this.target, "?")
        if query < 0 then return this.target
        return @slice(this.target, 0, query)
    }
```

</details>

#### `ServerRequest.body`

```doxa
public method body() returns string
```

The whole body.

<details>
<summary>Source</summary>

```doxa
public method body() returns string {
        return this.body_text
    }
```

</details>

#### `ServerRequest.header`

```doxa
public method header(name :: string) returns string[]
```

Every value of the header `name`, in the order received; empty when there is
none. A name matches whatever its case.

<details>
<summary>Source</summary>

```doxa
public method header(name :: string) returns string[] {
        var values :: string[]
        const count is HTTP.headerCount(this.raw_headers)
        for i while i < count do i += 1 {
            if HTTP.headerNameMatches(this.raw_headers, i, name) then {
                @push(values, HTTP.headerValueAt(this.raw_headers, i))
            }
        }
        return values
    }
```

</details>

#### `ServerRequest.hasHeader`

```doxa
public method hasHeader(name :: string) returns tetra
```

Whether there is a header `name`. A name matches whatever its case.

<details>
<summary>Source</summary>

```doxa
public method hasHeader(name :: string) returns tetra {
        const count is HTTP.headerCount(this.raw_headers)
        for i while i < count do i += 1 {
            if HTTP.headerNameMatches(this.raw_headers, i, name) then return true
        }
        return false
    }
```

</details>

### `readRequest`

```doxa
public function readRequest(connection :: int) returns ServerRequest | nothing | error.Err
```

The request waiting on the connection, or `nothing` when none has arrived yet:
try again after the next `Readable` event. It is the same request until
`respond` answers it. A connection that has ended with none waiting is
`Closed`. A request only appears here complete and valid: a malformed or
oversized one is answered by the library, which ends the connection. An
unknown handle is `InvalidInput`, `InvalidHandle`.

<details>
<summary>Source</summary>

```doxa
public function readRequest(connection :: int) returns ServerRequest | nothing | error.Err {
    const arrived is HTTP.readRequest(connection) as Arrived else {
        return arrived
    }
    if not arrived.waiting then return nothing
    return arrived.request
}
```

</details>

### `isWebSocket`

```doxa
public function isWebSocket(connection :: int) returns tetra
```

Whether the connection has completed the WebSocket handshake.

<details>
<summary>Source</summary>

```doxa
public function isWebSocket(connection :: int) returns tetra {
    return HTTP.isWebSocket(connection)
}
```

</details>

### `keepAlive`

```doxa
public function keepAlive(connection :: int) returns tetra
```

Whether the connection can carry another request after the waiting one. `false`
when no request is waiting.

<details>
<summary>Source</summary>

```doxa
public function keepAlive(connection :: int) returns tetra {
    return HTTP.keepAlive(connection)
}
```

</details>

### `WsOp`

```doxa
public enum WsOp
```

WebSocket frame kinds. The inline-Zig boundary only carries scalars, so the
codes crossing it are the RFC 6455 opcodes and `wsOpFromCode`/`wsOpCode`
translate to and from this enum.

<details>
<summary>Source</summary>

```doxa
public enum WsOp {
    Text,
    Binary,
    Ping,
    Pong,
    Close,
}
```

</details>

### `Message`

```doxa
public struct Message
```

One decoded WebSocket message. Data frames carry their payload; control
frames (ping/pong/close) are surfaced so the caller owns the policy.

<details>
<summary>Source</summary>

```doxa
public struct Message {
    public op :: WsOp,
    public data :: string,
}
```

</details>

### `upgradeWebSocket`

```doxa
public function upgradeWebSocket(connection :: int) returns nothing | error.Err
```

Accept the pending request's upgrade to a WebSocket (RFC 6455). Call after
`readRequest`. The handshake is written in the background; `wsSend` may be
called at once and its frames follow the handshake.

<details>
<summary>Source</summary>

```doxa
public function upgradeWebSocket(connection :: int) returns nothing | error.Err {
    return HTTP.upgradeWebSocket(connection)
}
```

</details>

### `wsSend`

```doxa
public function wsSend(connection :: int, op :: WsOp, data :: string) returns nothing | error.Err
```

Queue one WebSocket frame with `data` as its payload. Returns at once: a
peer that is slow to read never blocks the caller. A peer that falls further
behind than `Limit.OutboundBytes` is closed with `CloseReason.SlowConsumer`
and the call is `Other`, `WriteFailed`. A connection that has ended is
`Closed`.

<details>
<summary>Source</summary>

```doxa
public function wsSend(connection :: int, op :: WsOp, data :: string) returns nothing | error.Err {
    return HTTP.wsSend(connection, wsOpCode(op), data)
}
```

</details>

### `wsPending`

```doxa
public function wsPending(connection :: int) returns int
```

How many messages are waiting for `wsRead`. The library stops reading from
a connection once `Limit.InboxMessages` are waiting, so this never grows
past it.

<details>
<summary>Source</summary>

```doxa
public function wsPending(connection :: int) returns int {
    return HTTP.wsPending(connection)
}
```

</details>

### `EventKind`

```doxa
public enum EventKind
```

Why a `poll` event fired. `Accepted` is a fresh connection. `Readable` is a
connection with a complete request or message waiting. `Closed` is a
connection that has ended: it is reported once, after everything else from
that connection, and `closeReason` says why. The library has already cleaned
up; calling `close` afterwards is allowed and does nothing.

<details>
<summary>Source</summary>

```doxa
public enum EventKind {
    Accepted,
    Readable,
    Closed,
}
```

</details>

### `Event`

```doxa
public struct Event
```

One readiness event from `poll`. `handle` is the connection (or listener)
handle.

<details>
<summary>Source</summary>

```doxa
public struct Event {
    public handle :: int,
    public kind :: EventKind,
}
```

</details>

### `poll`

```doxa
public function poll(listener :: int, timeout_ms :: int) returns Event[] | error.Err
```

Wait for events on the listener's connections. Blocks up to `timeout_ms`
(0 does not wait, negative waits indefinitely) and returns every event that
is ready. Connections are read in the background whether or not the program
is polling; `poll` only collects what is finished. An unknown listener is
`InvalidInput`, `InvalidHandle`.

<details>
<summary>Source</summary>

```doxa
public function poll(listener :: int, timeout_ms :: int) returns Event[] | error.Err {
    const polled is HTTP.poll(listener, timeout_ms) as Polled else {
        return polled
    }
    var events :: Event[]
    each handle at i in polled.handles {
        @push(events, $Event {
            handle is handle,
            kind is eventKindFromCode(polled.kinds[i]),
        })
    }
    return events
}
```

</details>

### `CloseReason`

```doxa
public enum CloseReason
```

Why a connection ended.

<details>
<summary>Source</summary>

```doxa
public enum CloseReason {
    Open,
    PeerClosed,
    Reset,
    LocalClose,
    IdleTimeout,
    ReadTimeout,
    WriteTimeout,
    HandlerTimeout,
    SlowConsumer,
    TooLarge,
    ProtocolError,
}
```

</details>

### `closeReason`

```doxa
public function closeReason(connection :: int) returns CloseReason
```

Why `connection` ended; `CloseReason.Open` while it has not. Valid from the
`Closed` event until the next `poll`. A connection the program closed itself
reads as `LocalClose`.

<details>
<summary>Source</summary>

```doxa
public function closeReason(connection :: int) returns CloseReason {
    return closeReasonFromCode(HTTP.closeReason(connection))
}
```

</details>

### `Limit`

```doxa
public enum Limit
```

The caps and deadlines every connection runs under. Sizes are in bytes and
deadlines in milliseconds; a deadline of 0 is disabled.

- `HeadBytes`: a request's headers. Over it: `431`, then `TooLarge`.
- `BodyBytes`: a request's body. Over it: `413`, then `TooLarge`.
- `MessageBytes`: one reassembled WebSocket message. Over it: `TooLarge`.
- `OutboundBytes`: frames queued for one peer. Over it: `SlowConsumer`.
- `InboxMessages`: messages one connection may have waiting for the program
before the library stops reading from it.
- `PendingBytes`: bytes waiting for the program across all connections
before the library stops reading.
- `Connections`: open connections; further ones wait to be accepted.
- `HeadMs`: the rest of a request's headers once they have started.
- `ReadMs`: a body or message making no progress.
- `WriteMs`: a send making no progress.
- `IdleMs`: a kept-alive connection with no request, or a WebSocket with
no incoming frame. Until heartbeats land, a WebSocket peer stays open by
sending something, a ping included, within it.
- `HandlerMs`: the program answering a request it was given.
- `LingerMs`: the peer acknowledging a close the library started.

<details>
<summary>Source</summary>

```doxa
public enum Limit {
    HeadBytes,
    BodyBytes,
    MessageBytes,
    OutboundBytes,
    InboxMessages,
    PendingBytes,
    Connections,
    HeadMs,
    ReadMs,
    WriteMs,
    IdleMs,
    HandlerMs,
    LingerMs,
}
```

</details>

### `setLimit`

```doxa
public function setLimit(which :: Limit, value :: int) returns nothing | error.Err
```

Set one limit for connections opened from now on. A negative value is
`InvalidInput`, `Overflow`: no size or deadline is below zero. `Limit`'s
order is the engine's `LimitKey`.

<details>
<summary>Source</summary>

```doxa
public function setLimit(which :: Limit, value :: int) returns nothing | error.Err {
    return HTTP.setLimit(which, value)
}
```

</details>

### `Route`

```doxa
public struct Route
```

A pattern that matched a path, with what its `:name` segments captured.

<details>
<summary>Source</summary>

```doxa
public struct Route {
    public id :: int,
    public pattern :: string,
    param_names :: string[],
    param_values :: string[],

    ## `pattern` matched against `path`, segment by segment: a `:name` segment
       captures the path's segment as `name`, any other must be equal, and the
       two must have as many segments. `nothing` when they do not match. ##
    public function matching(id :: int, pattern :: string, path :: string) returns Route | nothing {
        const wanted is segments(pattern)
        const given is segments(path)
        if @length(wanted) != @length(given) then return nothing
        var names :: string[]
        var values :: string[]
        each part at i in wanted {
            if @length(part) >= 2 and @slice(part, 0, 1) == ":" then {
                @push(names, @slice(part, 1, @length(part) - 1))
                @push(values, given[i])
            } else if part != given[i] then {
                return nothing
            }
        }
        return $Route {
            id is id,
            pattern is pattern,
            param_names is names,
            param_values is values,
        }
    }

    ## What the segment `:name` captured, or `nothing` when the pattern has none by
       that name. ##
    public method param(name :: string) returns string | nothing {
        for i while i < @length(this.param_names) do i += 1 {
            if this.param_names[i] == name then {
                const found is this.param_values[i]
                return found
            }
        }
        return nothing
    }
}
```

</details>

#### `Route.matching`

```doxa
public function matching(id :: int, pattern :: string, path :: string) returns Route | nothing
```

`pattern` matched against `path`, segment by segment: a `:name` segment
captures the path's segment as `name`, any other must be equal, and the
two must have as many segments. `nothing` when they do not match.

<details>
<summary>Source</summary>

```doxa
public function matching(id :: int, pattern :: string, path :: string) returns Route | nothing {
        const wanted is segments(pattern)
        const given is segments(path)
        if @length(wanted) != @length(given) then return nothing
        var names :: string[]
        var values :: string[]
        each part at i in wanted {
            if @length(part) >= 2 and @slice(part, 0, 1) == ":" then {
                @push(names, @slice(part, 1, @length(part) - 1))
                @push(values, given[i])
            } else if part != given[i] then {
                return nothing
            }
        }
        return $Route {
            id is id,
            pattern is pattern,
            param_names is names,
            param_values is values,
        }
    }
```

</details>

#### `Route.param`

```doxa
public method param(name :: string) returns string | nothing
```

What the segment `:name` captured, or `nothing` when the pattern has none by
that name.

<details>
<summary>Source</summary>

```doxa
public method param(name :: string) returns string | nothing {
        for i while i < @length(this.param_names) do i += 1 {
            if this.param_names[i] == name then {
                const found is this.param_values[i]
                return found
            }
        }
        return nothing
    }
```

</details>

### `Router`

```doxa
public struct Router
```

Routes to choose from by verb and path. `find` returns the one that matches.

<details>
<summary>Source</summary>

```doxa
public struct Router {
    verbs :: string[],
    patterns :: string[],
    ids :: int[],

    ## A router with no routes. ##
    public function new() returns Router {
        return $Router {
            verbs is [],
            patterns is [],
            ids is [],
        }
    }

    ## Add a route. `find` returns `id` with the route, to tell which one matched.
       Routes are tried in the order they were added. ##
    public method add(verb :: string, pattern :: string, id :: int) {
        @push(this.verbs, verb)
        @push(this.patterns, pattern)
        @push(this.ids, id)
    }

    ## The first route added for `verb` whose pattern matches `path`, or
       `nothing`. A `:name` pattern segment captures that path segment. ##
    public method find(verb :: string, path :: string) returns Route | nothing {
        for i while i < @length(this.patterns) do i += 1 {
            if this.verbs[i] == verb then {
                const route is Route.matching(this.ids[i], this.patterns[i], path)
                route as Route then return route else {}
            }
        }
        return nothing
    }
}
```

</details>

#### `Router.new`

```doxa
public function new() returns Router
```

A router with no routes.

<details>
<summary>Source</summary>

```doxa
public function new() returns Router {
        return $Router {
            verbs is [],
            patterns is [],
            ids is [],
        }
    }
```

</details>

#### `Router.add`

```doxa
public method add(verb :: string, pattern :: string, id :: int)
```

Add a route. `find` returns `id` with the route, to tell which one matched.
Routes are tried in the order they were added.

<details>
<summary>Source</summary>

```doxa
public method add(verb :: string, pattern :: string, id :: int) {
        @push(this.verbs, verb)
        @push(this.patterns, pattern)
        @push(this.ids, id)
    }
```

</details>

#### `Router.find`

```doxa
public method find(verb :: string, path :: string) returns Route | nothing
```

The first route added for `verb` whose pattern matches `path`, or
`nothing`. A `:name` pattern segment captures that path segment.

<details>
<summary>Source</summary>

```doxa
public method find(verb :: string, path :: string) returns Route | nothing {
        for i while i < @length(this.patterns) do i += 1 {
            if this.verbs[i] == verb then {
                const route is Route.matching(this.ids[i], this.patterns[i], path)
                route as Route then return route else {}
            }
        }
        return nothing
    }
```

</details>

### `respond`

```doxa
public function respond(connection :: int, status :: int, headers :: string[], body :: string) returns nothing | error.Err
```

Answer the pending request. With no request waiting, or one already
answered, the call is `Other`, `NotOpenForWriting`; a status that is not
three digits, or a header that could break framing, is `InvalidInput`,
`HttpHeadersInvalid`. Each header is a `"Name: value"` string, as in
`Request`; `Content-Length` and `Connection` are the library's to send.

<details>
<summary>Source</summary>

```doxa
public function respond(connection :: int, status :: int, headers :: string[], body :: string) returns nothing | error.Err {
    const lines is headerLines(headers) as string else {
        return lines
    }
    return HTTP.respond(connection, status, lines, body)
}
```

</details>

### `close`

```doxa
public function close(handle :: int) returns nothing | error.Err
```

Close a connection, or a listener and every connection it accepted. An unknown
handle is `InvalidInput`, `InvalidHandle`.

<details>
<summary>Source</summary>

```doxa
public function close(handle :: int) returns nothing | error.Err {
    return HTTP.close(handle)
}
```

</details>

### `Request`

```doxa
public struct Request
```

What to send with a client request. Each header is a `"Name: value"` string.
`timeout_ms` bounds the whole exchange, and 0 means no limit.

<details>
<summary>Source</summary>

```doxa
public struct Request {
    public headers :: string[],
    public body :: string,
    public timeout_ms :: int,
    public max_redirects :: int,

    ## No headers, an empty body, a 30 second limit and up to three redirects. ##
    public function new() returns Request {
        return $Request {
            headers is [],
            body is "",
            timeout_ms is 30000,
            max_redirects is 3,
        }
    }
}
```

</details>

#### `Request.new`

```doxa
public function new() returns Request
```

No headers, an empty body, a 30 second limit and up to three redirects.

<details>
<summary>Source</summary>

```doxa
public function new() returns Request {
        return $Request {
            headers is [],
            body is "",
            timeout_ms is 30000,
            max_redirects is 3,
        }
    }
```

</details>

### `get`

```doxa
public function get(url :: string) returns Response | error.Err
```

GET `url` with the settings of `Request.new`. A non-2xx status is still a
`Response`.

<details>
<summary>Source</summary>

```doxa
public function get(url :: string) returns Response | error.Err {
    var req is Request.new()
    return Response.send("GET", url, req)
}
```

</details>

### `getWithTimeout`

```doxa
public function getWithTimeout(url :: string, timeout_ms :: int) returns Response | error.Err
```

`get`, with `timeout_ms` as the limit on the whole exchange.

<details>
<summary>Source</summary>

```doxa
public function getWithTimeout(url :: string, timeout_ms :: int) returns Response | error.Err {
    var req is Request.new()
    req.timeout_ms is timeout_ms
    return Response.send("GET", url, req)
}
```

</details>

### `post`

```doxa
public function post(url :: string, req :: Request) returns Response | error.Err
```

POST `req` to `url`.

<details>
<summary>Source</summary>

```doxa
public function post(url :: string, req :: Request) returns Response | error.Err {
    return Response.send("POST", url, req)
}
```

</details>

### `put`

```doxa
public function put(url :: string, req :: Request) returns Response | error.Err
```

PUT `req` to `url`.

<details>
<summary>Source</summary>

```doxa
public function put(url :: string, req :: Request) returns Response | error.Err {
    return Response.send("PUT", url, req)
}
```

</details>

### `delete`

```doxa
public function delete(url :: string, req :: Request) returns Response | error.Err
```

Send `req` to `url` as a DELETE.

<details>
<summary>Source</summary>

```doxa
public function delete(url :: string, req :: Request) returns Response | error.Err {
    return Response.send("DELETE", url, req)
}
```

</details>

### `head`

```doxa
public function head(url :: string, req :: Request) returns Response | error.Err
```

Send `req` to `url` as a HEAD, whose response has headers and no body.

<details>
<summary>Source</summary>

```doxa
public function head(url :: string, req :: Request) returns Response | error.Err {
    return Response.send("HEAD", url, req)
}
```

</details>

### `getText`

```doxa
public function getText(url :: string) returns string | error.Err
```

The body of a GET, whatever its status.

<details>
<summary>Source</summary>

```doxa
public function getText(url :: string) returns string | error.Err {
    const response is get(url)
    response as Response then return response.body()
    else return response
}
```

</details>

### `wsAccept`

```doxa
public function wsAccept(connection :: int) returns tetra | error.Err
```

Complete the handshake if `connection`'s buffered request is a WebSocket
upgrade. Returns `true` once it is a WebSocket; while it is still `false`,
call again after the next readable event. A request that is not an upgrade
is answered `426 Upgrade Required`, so its client is never left waiting. A
connection that ended before its handshake is `Closed`, and an unknown handle
`InvalidInput`, `InvalidHandle`.

<details>
<summary>Source</summary>

```doxa
public function wsAccept(connection :: int) returns tetra | error.Err {
    if isWebSocket(connection) then return true
    const request is readRequest(connection)
    request as error.Err then return request else {}
    request as ServerRequest then {} else return false
    const upgraded is upgradeWebSocket(connection)
    upgraded as error.Err then {} else return true
    const refused is respond(connection, 426, ["Upgrade: websocket", "Sec-WebSocket-Version: 13"], "")
    refused as error.Err then return refused else return false
}
```

</details>

### `wsRead`

```doxa
public function wsRead(connection :: int) returns Message | nothing | error.Err
```

The next complete message, or `nothing` when none is waiting: try again after
the next `Readable` event. Once the peer has closed and every message is read,
or after a `Close` message, it is `Closed`. A message the peer broke (the
protocol or a size limit) is `Other`, `ProtocolError`. Messages arrive whole:
fragments are reassembled and text is validated first.

<details>
<summary>Source</summary>

```doxa
public function wsRead(connection :: int) returns Message | nothing | error.Err {
    # 0 is none waiting, 1 a message, 2 the end of the connection.
    const status is HTTP.wsNext(connection) as int else {
        return status
    }
    if status == 0 then return nothing
    if status == 2 then return error.Err.new(error.Kind.Closed, "Closed")
    return $Message {
        op is wsOpFromCode(HTTP.wsMessageOp(connection)),
        data is HTTP.wsMessageData(connection),
    }
}
```

</details>

### `wsText`

```doxa
public function wsText(connection :: int, data :: string) returns nothing | error.Err
```

Send a text message. `wsSend` says how it can fail.

<details>
<summary>Source</summary>

```doxa
public function wsText(connection :: int, data :: string) returns nothing | error.Err {
    return wsSend(connection, WsOp.Text, data)
}
```

</details>

### `wsBinary`

```doxa
public function wsBinary(connection :: int, data :: string) returns nothing | error.Err
```

Send a binary message. `wsSend` says how it can fail.

<details>
<summary>Source</summary>

```doxa
public function wsBinary(connection :: int, data :: string) returns nothing | error.Err {
    return wsSend(connection, WsOp.Binary, data)
}
```

</details>

### `wsPing`

```doxa
public function wsPing(connection :: int, data :: string) returns nothing | error.Err
```

Send a ping carrying `data`. `wsSend` says how it can fail.

<details>
<summary>Source</summary>

```doxa
public function wsPing(connection :: int, data :: string) returns nothing | error.Err {
    return wsSend(connection, WsOp.Ping, data)
}
```

</details>

### `wsPong`

```doxa
public function wsPong(connection :: int, data :: string) returns nothing | error.Err
```

Send a pong carrying `data`. `wsSend` says how it can fail.

<details>
<summary>Source</summary>

```doxa
public function wsPong(connection :: int, data :: string) returns nothing | error.Err {
    return wsSend(connection, WsOp.Pong, data)
}
```

</details>

### `wsClose`

```doxa
public function wsClose(connection :: int) returns nothing | error.Err
```

Send a Close frame (empty payload) and drop the connection. That the peer
has already ended it is no failure.

<details>
<summary>Source</summary>

```doxa
public function wsClose(connection :: int) returns nothing | error.Err {
    const sent is wsSend(connection, WsOp.Close, "")
    const closed is close(connection)
    sent as error.Err then {
        if sent.kind != error.Kind.Closed then return sent
    } else {}
    return closed
}
```

</details>

## `std.host`

### `os`

```doxa
public function os() returns string
```

The operating system the program was compiled for, such as `"linux"`,
`"macos"` or `"windows"`.

<details>
<summary>Source</summary>

```doxa
public function os() returns string {
    return Host.osName();
}
```

</details>

### `arch`

```doxa
public function arch() returns string
```

The CPU architecture the program was compiled for, such as `"x86_64"` or
`"aarch64"`.

<details>
<summary>Source</summary>

```doxa
public function arch() returns string {
    return Host.archName();
}
```

</details>

### `abi`

```doxa
public function abi() returns string
```

The ABI the program was compiled for, such as `"gnu"` or `"musl"`.

<details>
<summary>Source</summary>

```doxa
public function abi() returns string {
    return Host.abiName();
}
```

</details>

### `cpu`

```doxa
public function cpu() returns string | error.Err
```

The model of the CPU running the program (e.g. `"znver4"`), detected when
called rather than fixed when compiled; an `error.Err` with what Zig's target
detection ran into when the host cannot be probed.

<details>
<summary>Source</summary>

```doxa
public function cpu() returns string | error.Err {
    return Host.cpuName()
}
```

</details>

### `isWindows`

```doxa
public function isWindows() returns tetra
```

Whether the program was compiled for Windows.

<details>
<summary>Source</summary>

```doxa
public function isWindows() returns tetra {
    return Host.isWindows();
}
```

</details>

### `isLinux`

```doxa
public function isLinux() returns tetra
```

Whether the program was compiled for Linux.

<details>
<summary>Source</summary>

```doxa
public function isLinux() returns tetra {
    return Host.isLinux();
}
```

</details>

### `isMac`

```doxa
public function isMac() returns tetra
```

Whether the program was compiled for macOS.

<details>
<summary>Source</summary>

```doxa
public function isMac() returns tetra {
    return Host.isMac();
}
```

</details>

### `pathFor`

```doxa
public function pathFor(platform :: string, parts :: string[]) returns string
```

Joins `parts` with the separator for `platform` (one of the names returned by
`os()`, e.g. `"windows"`, `"linux"`, `"macos"`). Empty segments are skipped,
an absolute segment resets the result, and a separator already at the join
point is not doubled.

<details>
<summary>Source</summary>

```doxa
public function pathFor(platform :: string, parts :: string[]) returns string {
    const sep is sepFor(platform)
    var result is ""
    var i is 0
    while i < @length(parts) {
        const part is parts[i]
        if @length(part) == 0 then {
            i is i + 1
            continue
        }

        if isAbsolute(part, platform) then {
            result is part
        } else if @length(result) == 0 then {
            result is part
        } else if isSep(result[@length(result) - 1], platform) then {
            result is result + part
        } else {
            result is result + sep + part
        }
        i is i + 1
    }
    return result
}
```

</details>

### `path`

```doxa
public function path(parts :: string[]) returns string
```

Joins `parts` with the host OS's separator. See `pathFor`.

<details>
<summary>Source</summary>

```doxa
public function path(parts :: string[]) returns string {
    return pathFor(os(), parts)
}
```

</details>

## `std.time`

### `unix`

```doxa
public function unix() returns int
```

Seconds since the Unix epoch, by the wall clock.

<details>
<summary>Source</summary>

```doxa
public function unix() returns int {
    return Time.unixSeconds();
}
```

</details>

### `unixNs`

```doxa
public function unixNs() returns int
```

Nanoseconds since the Unix epoch, by the wall clock. The clock can be set back:
measure elapsed time with `monotonic`.

<details>
<summary>Source</summary>

```doxa
public function unixNs() returns int {
    return Time.unixNanos();
}
```

</details>

### `monotonic`

```doxa
public function monotonic() returns int
```

Nanoseconds on a clock that never goes back, for measuring elapsed time. Only
the difference between two readings means anything.

<details>
<summary>Source</summary>

```doxa
public function monotonic() returns int {
    return Time.monotonicNs();
}
```

</details>

### `unixMs`

```doxa
public function unixMs() returns int
```

Milliseconds since the Unix epoch, by the wall clock.

<details>
<summary>Source</summary>

```doxa
public function unixMs() returns int {
    return Time.unixMillis();
}
```

</details>

### `sleep`

```doxa
public function sleep(ms :: int)
```

Pause the program for `ms` milliseconds. Zero or less returns at once.

<details>
<summary>Source</summary>

```doxa
public function sleep(ms :: int) {
    Time.sleepMs(@string(ms));
}
```

</details>

### `sleepSeconds`

```doxa
public function sleepSeconds(s :: int)
```

Pause the program for `s` seconds. Zero or less returns at once.

<details>
<summary>Source</summary>

```doxa
public function sleepSeconds(s :: int) {
    Time.sleepSeconds(@string(s));
}
```

</details>

## `std.random`

### `random`

```doxa
public function random() returns float
```

A random number from 0 up to, but not including, 1.

<details>
<summary>Source</summary>

```doxa
public function random() returns float {
    return Random.floatUnit();
}
```

</details>

## `std.build`

### `root`

```doxa
public function root() returns string
```

The directory a build's relative paths start from: the build script's own,
wherever `doxa run` was called. A script compiled to a program and started by
itself has none, and gets ".", the working directory.

<details>
<summary>Source</summary>

```doxa
public function root() returns string {
    return Build.scriptDir()
}
```

</details>

### `Optimization`

```doxa
public enum Optimization
```

How to optimize an artifact, from `None` (a debug build) to `Speed`, or for
`Size`. `optModeName` gives the compiler's name for each.

<details>
<summary>Source</summary>

```doxa
public enum Optimization {
    None,
    Some,
    Speed,
    Size,
}
```

</details>

### `optModeName`

```doxa
public function optModeName(o :: Optimization) returns string
```

Maps the four-cornered Optimization to the backend's release modes, mirrored by
the compiler's `--opt-mode` flag (debug | safe | fast | small). Written with
enum equality rather than `match`: a `match` expression on an enum currently
does not produce its arm value (a compiler bug; `==` is correct).

<details>
<summary>Source</summary>

```doxa
public function optModeName(o :: Optimization) returns string {
    if o == Optimization.None then return "debug"
    if o == Optimization.Some then return "safe"
    if o == Optimization.Speed then return "fast"
    return "small"
}
```

</details>

### `Target`

```doxa
public struct Target
```

The platform to compile for, by the compiler's names for it.

<details>
<summary>Source</summary>

```doxa
public struct Target {
    public arch :: string,
    public os :: string,
    public abi :: string,
    # The machine running the build, compiled for its own CPU. A cross target
    # naming the host's triple is still a cross target: it compiles for the
    # triple's baseline CPU, so its binary runs on any machine of that triple.
    public native :: tetra,

    # The machine running the build.
    public function host() returns Target {
        return $Target {
            arch is Build.hostArch(),
            os is Build.hostOs(),
            abi is Build.hostAbi(),
            native is true,
        }
    }

    # Cross-compilation target. `os` is the raw OS name passed to `--os=`; an
    # empty OS is rejected at build time (`run`), never silently collapsed to the
    # host.
    public function cross(arch :: string, os :: string, abi :: string) returns Target {
        return $Target {
            arch is arch,
            os is os,
            abi is abi,
            native is false,
        }
    }

    # Whether the target is Windows.
    public method isWindows() returns tetra {
        return this.os == "windows"
    }

    # Whether the target is Linux.
    public method isLinux() returns tetra {
        return this.os == "linux"
    }

    # Whether the target is macOS.
    public method isMac() returns tetra {
        return this.os == "macos"
    }
}
```

</details>

#### `Target.host`

```doxa
public function host() returns Target
```

The machine running the build.

<details>
<summary>Source</summary>

```doxa
public function host() returns Target {
        return $Target {
            arch is Build.hostArch(),
            os is Build.hostOs(),
            abi is Build.hostAbi(),
            native is true,
        }
    }
```

</details>

#### `Target.cross`

```doxa
public function cross(arch :: string, os :: string, abi :: string) returns Target
```

Cross-compilation target. `os` is the raw OS name passed to `--os=`; an
empty OS is rejected at build time (`run`), never silently collapsed to the
host.

<details>
<summary>Source</summary>

```doxa
public function cross(arch :: string, os :: string, abi :: string) returns Target {
        return $Target {
            arch is arch,
            os is os,
            abi is abi,
            native is false,
        }
    }
```

</details>

#### `Target.isWindows`

```doxa
public method isWindows() returns tetra
```

Whether the target is Windows.

<details>
<summary>Source</summary>

```doxa
public method isWindows() returns tetra {
        return this.os == "windows"
    }
```

</details>

#### `Target.isLinux`

```doxa
public method isLinux() returns tetra
```

Whether the target is Linux.

<details>
<summary>Source</summary>

```doxa
public method isLinux() returns tetra {
        return this.os == "linux"
    }
```

</details>

#### `Target.isMac`

```doxa
public method isMac() returns tetra
```

Whether the target is macOS.

<details>
<summary>Source</summary>

```doxa
public method isMac() returns tetra {
        return this.os == "macos"
    }
```

</details>

### `Executable`

```doxa
public struct Executable
```

One program to compile: `entry_point` is its main source file and `output` the
path of the binary. These paths and the include and library directories are
relative to `root()`.

<details>
<summary>Source</summary>

```doxa
public struct Executable {
    public name :: string,
    public entry_point :: string,
    public output :: string,
    public includes :: string[],
    public libdirs :: string[],
    public links :: string[],
    public frameworks :: string[],
    # The size in KiB at which an array gets pages of its own, the compiler's
    # `--large-array-kib` flag; `nothing` keeps the compiler's default.
    public large_array_kib :: int | nothing,

    # An executable with no include or library directories, libraries or
    # frameworks yet.
    public function new(name :: string, entry_point :: string, output :: string) returns Executable {
        return $Executable {
            name is name,
            entry_point is entry_point,
            output is output,
            includes is [],
            libdirs is [],
            links is [],
            frameworks is [],
            large_array_kib is nothing,
        }
    }

    # Add one include directory or several, the compiler's `--include` flag.
    public method include(x :: string | string[]) {
        x as string then @push(this.includes, x) else {
            var i is 0
            while i < @length(x) {
                @push(this.includes, x[i])
                i is i + 1
            }
        }
    }

    # Add one library search directory or several, the compiler's `--libdir`
    # flag.
    public method libdir(x :: string | string[]) {
        x as string then @push(this.libdirs, x) else {
            var i is 0
            while i < @length(x) {
                @push(this.libdirs, x[i])
                i is i + 1
            }
        }
    }

    # Link one library or several, the compiler's `--link` flag.
    public method link(x :: string | string[]) {
        x as string then @push(this.links, x) else {
            var i is 0
            while i < @length(x) {
                @push(this.links, x[i])
                i is i + 1
            }
        }
    }

    # Link one macOS framework or several, the compiler's `--framework` flag.
    public method framework(x :: string | string[]) {
        x as string then @push(this.frameworks, x) else {
            var i is 0
            while i < @length(x) {
                @push(this.frameworks, x[i])
                i is i + 1
            }
        }
    }
}
```

</details>

#### `Executable.new`

```doxa
public function new(name :: string, entry_point :: string, output :: string) returns Executable
```

An executable with no include or library directories, libraries or
frameworks yet.

<details>
<summary>Source</summary>

```doxa
public function new(name :: string, entry_point :: string, output :: string) returns Executable {
        return $Executable {
            name is name,
            entry_point is entry_point,
            output is output,
            includes is [],
            libdirs is [],
            links is [],
            frameworks is [],
            large_array_kib is nothing,
        }
    }
```

</details>

#### `Executable.include`

```doxa
public method include(x :: string | string[])
```

Add one include directory or several, the compiler's `--include` flag.

<details>
<summary>Source</summary>

```doxa
public method include(x :: string | string[]) {
        x as string then @push(this.includes, x) else {
            var i is 0
            while i < @length(x) {
                @push(this.includes, x[i])
                i is i + 1
            }
        }
    }
```

</details>

#### `Executable.libdir`

```doxa
public method libdir(x :: string | string[])
```

Add one library search directory or several, the compiler's `--libdir`
flag.

<details>
<summary>Source</summary>

```doxa
public method libdir(x :: string | string[]) {
        x as string then @push(this.libdirs, x) else {
            var i is 0
            while i < @length(x) {
                @push(this.libdirs, x[i])
                i is i + 1
            }
        }
    }
```

</details>

#### `Executable.link`

```doxa
public method link(x :: string | string[])
```

Link one library or several, the compiler's `--link` flag.

<details>
<summary>Source</summary>

```doxa
public method link(x :: string | string[]) {
        x as string then @push(this.links, x) else {
            var i is 0
            while i < @length(x) {
                @push(this.links, x[i])
                i is i + 1
            }
        }
    }
```

</details>

#### `Executable.framework`

```doxa
public method framework(x :: string | string[])
```

Link one macOS framework or several, the compiler's `--framework` flag.

<details>
<summary>Source</summary>

```doxa
public method framework(x :: string | string[]) {
        x as string then @push(this.frameworks, x) else {
            var i is 0
            while i < @length(x) {
                @push(this.frameworks, x[i])
                i is i + 1
            }
        }
    }
```

</details>

### `Context`

```doxa
public struct Context
```

What `run` and `execute` build: the artifacts, the target they share and how to
optimize them. `debug` overrides `optimization` with the debug mode.

<details>
<summary>Source</summary>

```doxa
public struct Context {
    public target :: Target,
    public debug :: tetra,
    public optimization :: Optimization,
    public artifacts :: Executable[],

    # A context for `target` with no artifacts and no optimization.
    public function new(target :: Target) returns Context {
        return $Context {
            target is target,
            debug is false,
            optimization is Optimization.None,
            artifacts is [],
        }
    }

    # `Context.new` for the machine running the build.
    public function host() returns Context {
        return Context.new(Target.host())
    }

    # Add an executable to build. Artifacts compile in the order they were
    # added.
    public method addArtifact(b :: Executable) {
        @push(this.artifacts, b)
    }
}
```

</details>

#### `Context.new`

```doxa
public function new(target :: Target) returns Context
```

A context for `target` with no artifacts and no optimization.

<details>
<summary>Source</summary>

```doxa
public function new(target :: Target) returns Context {
        return $Context {
            target is target,
            debug is false,
            optimization is Optimization.None,
            artifacts is [],
        }
    }
```

</details>

#### `Context.host`

```doxa
public function host() returns Context
```

`Context.new` for the machine running the build.

<details>
<summary>Source</summary>

```doxa
public function host() returns Context {
        return Context.new(Target.host())
    }
```

</details>

#### `Context.addArtifact`

```doxa
public method addArtifact(b :: Executable)
```

Add an executable to build. Artifacts compile in the order they were
added.

<details>
<summary>Source</summary>

```doxa
public method addArtifact(b :: Executable) {
        @push(this.artifacts, b)
    }
```

</details>

### `run`

```doxa
public function run(c :: Context) returns process.Term | error.Err
```

Drive the compiler over every artifact in the context, stopping at the first
compile that does not succeed. Returns how that compile ended, or how the
last one did; with no artifacts, an exit of 0.

There is deliberately no up-to-date skip here. An earlier version compared the
output's mtime against the entry source alone and skipped the compile when the
output looked newer, which silently ignored every change in an imported module
and reported success while leaving a stale binary in place — including when the
program no longer compiled at all. Re-deriving the module closure in this layer
would mean duplicating the compiler's import resolution, so the check is the
driver's alone. The driver compares the content of what it was given, so an
unchanged program is quick to build again.

<details>
<summary>Source</summary>

```doxa
public function run(c :: Context) returns process.Term | error.Err {
    # A cross target must name its OS; an empty OS is never silently resolved to
    # the host.
    if not c.target.native and @length(c.target.os) == 0 then return error.Err.new(error.Kind.InvalidInput, "MissingOperatingSystem")
    const compiler is Build.compilerPath() as string else {
        return compiler
    }
    var last is $process.Term { kind is process.TermKind.Exited, code is 0 }
    each art in c.artifacts {
        const term is compileArtifact(compiler, c, art) as process.Term else {
            return term
        }
        if not term.succeeded() then return term
        last is term
    }
    return last
}
```

</details>

### `execute`

```doxa
public function execute(c :: Context)
```

Drive the compiler over every artifact and end the script when that fails: a
failed compile exits with the compiler's status, and a compiler that could not
run, or ended by a signal, prints why to stderr and exits 1. After a
successful build it returns, so a script can go on to use what it built.

<details>
<summary>Source</summary>

```doxa
public function execute(c :: Context) {
    const outcome is run(c) as process.Term else {
        io.eprintln("Build failed: {outcome.res}")
        @exit(1)
    }
    if outcome.kind != process.TermKind.Exited then {
        io.eprintln("Build failed: the compiler ended by {outcome.kind} {outcome.code}")
        @exit(1)
    }
    # The compiler's own diagnostics already describe a failing artifact.
    @print("build exit code: {outcome.code}\n")
    if outcome.code != 0 then @exit(outcome.code)
}
```

</details>

## `std.error`

### `Method`

```doxa
public enum Method
```

Doxa's own runtime errors, raised by the intrinsics.

<details>
<summary>Source</summary>

```doxa
public enum Method {
    OutOfBounds,
    EmptyCollection,
    InvalidNumber,
    Overflow,
    Unexpected,
}
```

</details>

### `Kind`

```doxa
public enum Kind
```

Why a library call failed, for choosing what to do about it.

<details>
<summary>Source</summary>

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
```

</details>

### `Err`

```doxa
public struct Err
```

A failed library call: a stable `kind`, and in `res` the native name, for
diagnostics.

<details>
<summary>Source</summary>

```doxa
public struct Err {
    public kind :: Kind,
    public res :: string,

    ## An `Err` of your own. ##
    public function new(kind :: Kind, res :: string) returns Err {
        return $Err { kind is kind, res is res }
    }
}
```

</details>

#### `Err.new`

```doxa
public function new(kind :: Kind, res :: string) returns Err
```

An `Err` of your own.

<details>
<summary>Source</summary>

```doxa
public function new(kind :: Kind, res :: string) returns Err {
        return $Err { kind is kind, res is res }
    }
```

</details>

### `StdError`

```doxa
public group StdError
```

Either error a library call can return, for code that handles both.

<details>
<summary>Source</summary>

```doxa
public group StdError {
    Method,
    Err,
}
```

</details>

## `std.methods`

### `push`

```doxa
public function push(^collection :: string | int[] | float[] | byte[] | tetra[] | string[], value :: string | int | float | byte | tetra) returns nothing | error.Method
```

Add `value` to the end. A value that is not the collection's element type is
`Unexpected`, and changes nothing.

<details>
<summary>Source</summary>

```doxa
public function push(^collection :: string | int[] | float[] | byte[] | tetra[] | string[], value :: string | int | float | byte | tetra) returns nothing | error.Method {
    match collection {
        string then {
            const element is value as string else { return error.Method.Unexpected }
            @push(collection, element)
        }
        int[] then {
            const element is value as int else { return error.Method.Unexpected }
            @push(collection, element)
        }
        float[] then {
            const element is value as float else { return error.Method.Unexpected }
            @push(collection, element)
        }
        byte[] then {
            const element is value as byte else { return error.Method.Unexpected }
            @push(collection, element)
        }
        tetra[] then {
            const element is value as tetra else { return error.Method.Unexpected }
            @push(collection, element)
        }
        string[] then {
            const element is value as string else { return error.Method.Unexpected }
            @push(collection, element)
        }
    }
}
```

</details>

### `popString`

```doxa
public function popString(^collection :: string) returns string | error.Method
```

Remove and return the last character. An empty collection is `EmptyCollection`.

<details>
<summary>Source</summary>

```doxa
public function popString(^collection :: string) returns string | error.Method {
    if @length(collection) == 0 then return error.Method.EmptyCollection
    return @pop(collection)
}
```

</details>

### `popInt`

```doxa
public function popInt(^collection :: int[]) returns int | error.Method
```

Remove and return the last element. An empty collection is `EmptyCollection`.

<details>
<summary>Source</summary>

```doxa
public function popInt(^collection :: int[]) returns int | error.Method {
    if @length(collection) == 0 then return error.Method.EmptyCollection
    return @pop(collection)
}
```

</details>

### `popFloat`

```doxa
public function popFloat(^collection :: float[]) returns float | error.Method
```

Remove and return the last element. An empty collection is `EmptyCollection`.

<details>
<summary>Source</summary>

```doxa
public function popFloat(^collection :: float[]) returns float | error.Method {
    if @length(collection) == 0 then return error.Method.EmptyCollection
    return @pop(collection)
}
```

</details>

### `popByte`

```doxa
public function popByte(^collection :: byte[]) returns byte | error.Method
```

Remove and return the last element. An empty collection is `EmptyCollection`.

<details>
<summary>Source</summary>

```doxa
public function popByte(^collection :: byte[]) returns byte | error.Method {
    if @length(collection) == 0 then return error.Method.EmptyCollection
    return @pop(collection)
}
```

</details>

### `popTetra`

```doxa
public function popTetra(^collection :: tetra[]) returns tetra | error.Method
```

Remove and return the last element. An empty collection is `EmptyCollection`.

<details>
<summary>Source</summary>

```doxa
public function popTetra(^collection :: tetra[]) returns tetra | error.Method {
    if @length(collection) == 0 then return error.Method.EmptyCollection
    return @pop(collection)
}
```

</details>

### `popStringArray`

```doxa
public function popStringArray(^collection :: string[]) returns string | error.Method
```

Remove and return the last element. An empty collection is `EmptyCollection`.

<details>
<summary>Source</summary>

```doxa
public function popStringArray(^collection :: string[]) returns string | error.Method {
    if @length(collection) == 0 then return error.Method.EmptyCollection
    return @pop(collection)
}
```

</details>

### `insert`

```doxa
public function insert(^collection :: string | int[] | float[] | byte[] | tetra[] | string[], index :: int, value :: string | int | float | byte | tetra) returns nothing | error.Method
```

Insert `value` before position `index`; the collection's length is the end. An
index outside that is `OutOfBounds`, and a value that is not the collection's
element type `Unexpected`.

<details>
<summary>Source</summary>

```doxa
public function insert(^collection :: string | int[] | float[] | byte[] | tetra[] | string[], index :: int, value :: string | int | float | byte | tetra) returns nothing | error.Method {
    match collection {
        string then {
            if index < 0 then return error.Method.OutOfBounds
            if index > @length(collection) then return error.Method.OutOfBounds
            const element is value as string else { return error.Method.Unexpected }
            @insert(collection, index, element)
        }
        int[] then {
            if index < 0 then return error.Method.OutOfBounds
            if index > @length(collection) then return error.Method.OutOfBounds
            const element is value as int else { return error.Method.Unexpected }
            @insert(collection, index, element)
        }
        float[] then {
            if index < 0 then return error.Method.OutOfBounds
            if index > @length(collection) then return error.Method.OutOfBounds
            const element is value as float else { return error.Method.Unexpected }
            @insert(collection, index, element)
        }
        byte[] then {
            if index < 0 then return error.Method.OutOfBounds
            if index > @length(collection) then return error.Method.OutOfBounds
            const element is value as byte else { return error.Method.Unexpected }
            @insert(collection, index, element)
        }
        tetra[] then {
            if index < 0 then return error.Method.OutOfBounds
            if index > @length(collection) then return error.Method.OutOfBounds
            const element is value as tetra else { return error.Method.Unexpected }
            @insert(collection, index, element)
        }
        string[] then {
            if index < 0 then return error.Method.OutOfBounds
            if index > @length(collection) then return error.Method.OutOfBounds
            const element is value as string else { return error.Method.Unexpected }
            @insert(collection, index, element)
        }
    }
}
```

</details>

### `removeString`

```doxa
public function removeString(^collection :: string, index :: int) returns string | error.Method
```

Remove and return the character at `index`. An index outside the collection is
`OutOfBounds`.

<details>
<summary>Source</summary>

```doxa
public function removeString(^collection :: string, index :: int) returns string | error.Method {
    const len is @length(collection)
    if outOfBounds(index, len) then return error.Method.OutOfBounds
    return @remove(collection, index)
}
```

</details>

### `removeInt`

```doxa
public function removeInt(^collection :: int[], index :: int) returns int | error.Method
```

Remove and return the element at `index`. An index outside the collection is
`OutOfBounds`.

<details>
<summary>Source</summary>

```doxa
public function removeInt(^collection :: int[], index :: int) returns int | error.Method {
    const len is @length(collection)
    if outOfBounds(index, len) then return error.Method.OutOfBounds
    return @remove(collection, index)
}
```

</details>

### `removeFloat`

```doxa
public function removeFloat(^collection :: float[], index :: int) returns float | error.Method
```

Remove and return the element at `index`. An index outside the collection is
`OutOfBounds`.

<details>
<summary>Source</summary>

```doxa
public function removeFloat(^collection :: float[], index :: int) returns float | error.Method {
    const len is @length(collection)
    if outOfBounds(index, len) then return error.Method.OutOfBounds
    return @remove(collection, index)
}
```

</details>

### `removeByte`

```doxa
public function removeByte(^collection :: byte[], index :: int) returns byte | error.Method
```

Remove and return the element at `index`. An index outside the collection is
`OutOfBounds`.

<details>
<summary>Source</summary>

```doxa
public function removeByte(^collection :: byte[], index :: int) returns byte | error.Method {
    const len is @length(collection)
    if outOfBounds(index, len) then return error.Method.OutOfBounds
    return @remove(collection, index)
}
```

</details>

### `removeTetra`

```doxa
public function removeTetra(^collection :: tetra[], index :: int) returns tetra | error.Method
```

Remove and return the element at `index`. An index outside the collection is
`OutOfBounds`.

<details>
<summary>Source</summary>

```doxa
public function removeTetra(^collection :: tetra[], index :: int) returns tetra | error.Method {
    const len is @length(collection)
    if outOfBounds(index, len) then return error.Method.OutOfBounds
    return @remove(collection, index)
}
```

</details>

### `removeStringArray`

```doxa
public function removeStringArray(^collection :: string[], index :: int) returns string | error.Method
```

Remove and return the element at `index`. An index outside the collection is
`OutOfBounds`.

<details>
<summary>Source</summary>

```doxa
public function removeStringArray(^collection :: string[], index :: int) returns string | error.Method {
    const len is @length(collection)
    if outOfBounds(index, len) then return error.Method.OutOfBounds
    return @remove(collection, index)
}
```

</details>

### `sliceString`

```doxa
public function sliceString(collection :: string, start :: int, length :: int) returns string | error.Method
```

A copy of the `length` characters from `start` on. A range that does not fit the
collection is `OutOfBounds`.

<details>
<summary>Source</summary>

```doxa
public function sliceString(collection :: string, start :: int, length :: int) returns string | error.Method {
    if sliceOutOfBounds(start, length, @length(collection)) then return error.Method.OutOfBounds
    return @slice(collection, start, length)
}
```

</details>

### `sliceInt`

```doxa
public function sliceInt(collection :: int[], start :: int, length :: int) returns int[] | error.Method
```

A copy of the `length` elements from `start` on. A range that does not fit the
collection is `OutOfBounds`.

<details>
<summary>Source</summary>

```doxa
public function sliceInt(collection :: int[], start :: int, length :: int) returns int[] | error.Method {
    if sliceOutOfBounds(start, length, @length(collection)) then return error.Method.OutOfBounds
    return @slice(collection, start, length)
}
```

</details>

### `sliceFloat`

```doxa
public function sliceFloat(collection :: float[], start :: int, length :: int) returns float[] | error.Method
```

A copy of the `length` elements from `start` on. A range that does not fit the
collection is `OutOfBounds`.

<details>
<summary>Source</summary>

```doxa
public function sliceFloat(collection :: float[], start :: int, length :: int) returns float[] | error.Method {
    if sliceOutOfBounds(start, length, @length(collection)) then return error.Method.OutOfBounds
    return @slice(collection, start, length)
}
```

</details>

### `sliceByte`

```doxa
public function sliceByte(collection :: byte[], start :: int, length :: int) returns byte[] | error.Method
```

A copy of the `length` elements from `start` on. A range that does not fit the
collection is `OutOfBounds`.

<details>
<summary>Source</summary>

```doxa
public function sliceByte(collection :: byte[], start :: int, length :: int) returns byte[] | error.Method {
    if sliceOutOfBounds(start, length, @length(collection)) then return error.Method.OutOfBounds
    return @slice(collection, start, length)
}
```

</details>

### `sliceTetra`

```doxa
public function sliceTetra(collection :: tetra[], start :: int, length :: int) returns tetra[] | error.Method
```

A copy of the `length` elements from `start` on. A range that does not fit the
collection is `OutOfBounds`.

<details>
<summary>Source</summary>

```doxa
public function sliceTetra(collection :: tetra[], start :: int, length :: int) returns tetra[] | error.Method {
    if sliceOutOfBounds(start, length, @length(collection)) then return error.Method.OutOfBounds
    return @slice(collection, start, length)
}
```

</details>

### `sliceStringArray`

```doxa
public function sliceStringArray(collection :: string[], start :: int, length :: int) returns string[] | error.Method
```

A copy of the `length` elements from `start` on. A range that does not fit the
collection is `OutOfBounds`.

<details>
<summary>Source</summary>

```doxa
public function sliceStringArray(collection :: string[], start :: int, length :: int) returns string[] | error.Method {
    if sliceOutOfBounds(start, length, @length(collection)) then return error.Method.OutOfBounds
    return @slice(collection, start, length)
}
```

</details>

### `toInt`

```doxa
public function toInt(value :: int | float | byte | string) returns int | error.Method
```

`value` as an `int`. A float loses its fraction, and one outside the range of
`int` is `Overflow`. Text is read as a whole number,
in decimal or with a `0x`, `0o` or `0b` prefix; any other text, or a number
that does not fit, is `InvalidNumber`.

<details>
<summary>Source</summary>

```doxa
public function toInt(value :: int | float | byte | string) returns int | error.Method {
    match value {
        int then {
            return value
        } 
        float then {
        # 2^63, one past the largest int: no float lies between the two.
        if value >= 9223372036854775808.0 then return error.Method.Overflow
        if value < -9223372036854775808.0 then return error.Method.Overflow
        return @int(value)
        }
        byte then {
            if value < 0 or value > 255 then return error.Method.Overflow
            return @int(value)
        }
        string then {
            if Parse.isInt(value) then return Parse.parseIntSafe(value)
            return error.Method.InvalidNumber
        }
    }
}
```

</details>

### `toFloat`

```doxa
public function toFloat(value :: int | float | byte | string) returns float | error.Method
```

`value` as a `float`. Text that is not a number, or is one too large for a
`float`, is `InvalidNumber`.

<details>
<summary>Source</summary>

```doxa
public function toFloat(value :: int | float | byte | string) returns float | error.Method {
    match value {
        float then {
            return value
        }
        int then {
            return @float(value)
        }
        byte then {
            return @float(value)
        }
        string then {
            if not Parse.isFloat(value) then return error.Method.InvalidNumber
            return Parse.parseFloatSafe(value)
        }
    }
}
```

</details>

### `toByte`

```doxa
public function toByte(value :: int | float | byte | string) returns byte | error.Method
```

`value` as a `byte`. A float loses its fraction. A number outside 0 to 255 is
`Overflow`; text that is not a whole number in that range is `InvalidNumber`.

<details>
<summary>Source</summary>

```doxa
public function toByte(value :: int | float | byte | string) returns byte | error.Method {
    match value {
        byte then {
            return value
        }
        int then {
            if value < 0 or value > 255 then return error.Method.Overflow
            return @byte(value)
        }
        float then {
            if value < 0.0 or value > 255.0 then return error.Method.Overflow
            return @byte(value)
        }
        string then {
            if Parse.isByte(value) then return Parse.parseByteSafe(value)
            return error.Method.InvalidNumber
        }
    }
}
```

</details>

## `std.json`

### `Kind`

```doxa
public enum Kind
```

What a node holds. `Integer` is a number that fits an `int` and `Number` any
other. `Invalid` is a node of a document that is gone.

<details>
<summary>Source</summary>

```doxa
public enum Kind {
    Invalid,
    Null,
    Boolean,
    Integer,
    Number,
    Text,
    Array,
    Object,
}
```

</details>

### `Node`

```doxa
public struct Node
```

One value in a parsed document. Its methods read `nothing` when the node is not
the kind they ask for.

<details>
<summary>Source</summary>

```doxa
public struct Node {
    handle :: int,

    function new(h :: int) returns Node {
        return $Node {
            handle is h
        }
    }

    # Parse `text` as one JSON document. A node of an earlier document reads
    # as `Kind.Invalid` once another is parsed.
    public function parse(text :: string) returns Node | error.Err {
        const root is JSON.parseDocument(text) as int else {
            return root
        }
        return Node.new(root)
    }

    # What this node holds. It never fails.
    public method kind() returns Kind {
        const code is JSON.nodeKind(this.handle)
        return match code {
            1 then Kind.Null,
            2 then Kind.Boolean,
            3 then Kind.Integer,
            4 then Kind.Number,
            5 then Kind.Text,
            6 then Kind.Array,
            7 then Kind.Object,
            else Kind.Invalid,
        }
    }

    method holds(kind :: Kind) returns tetra {
        return this.kind() == kind
    }

    # How many elements or fields, or `nothing` for a node that is neither an
    # array nor an object.
    public method count() returns int | nothing {
        if not this.holds(Kind.Array) and not this.holds(Kind.Object) then return nothing
        return JSON.nodeCount(this.handle)
    }

    # Element `index` of an array, or the field at that position in an object.
    # `nothing` for any other node or an index out of range.
    public method element(index :: int) returns Node | nothing {
        const child is JSON.nodeChild(this.handle, index)
        if child == 0 then return nothing
        return Node.new(child)
    }

    # The value of the field `name`, or `nothing` when there is none or the node
    # is not an object.
    public method field(name :: string) returns Node | nothing {
        const child is JSON.nodeField(this.handle, name)
        if child == 0 then return nothing
        return Node.new(child)
    }

    # The field name this node is stored under, or `nothing` for a node that
    # is not an object's field.
    public method key() returns string | nothing {
        if not JSON.nodeHasKey(this.handle) then return nothing
        return JSON.nodeKey(this.handle)
    }

    # The string this node holds, or `nothing` unless its kind is `Text`.
    public method text() returns string | nothing {
        if not this.holds(Kind.Text) then return nothing
        return JSON.nodeText(this.handle)
    }

    # The number this node holds, or `nothing` unless its kind is `Integer`.
    public method intValue() returns int | nothing {
        if not this.holds(Kind.Integer) then return nothing
        return JSON.nodeIntValue(this.handle)
    }

    # The number this node holds, or `nothing` unless its kind is `Number` or
    # `Integer`: JSON does not tell 5.0 from 5. An integer past 2^53 is the
    # nearest `float`.
    public method floatValue() returns float | nothing {
        if this.holds(Kind.Integer) then return @float(JSON.nodeIntValue(this.handle))
        if not this.holds(Kind.Number) then return nothing
        return JSON.nodeFloatValue(this.handle)
    }

    # The boolean this node holds, or `nothing` unless its kind is `Boolean`.
    public method booleanValue() returns tetra | nothing {
        if not this.holds(Kind.Boolean) then return nothing
        return JSON.nodeBooleanValue(this.handle)
    }
}
```

</details>

#### `Node.parse`

```doxa
public function parse(text :: string) returns Node | error.Err
```

Parse `text` as one JSON document. A node of an earlier document reads
as `Kind.Invalid` once another is parsed.

<details>
<summary>Source</summary>

```doxa
public function parse(text :: string) returns Node | error.Err {
        const root is JSON.parseDocument(text) as int else {
            return root
        }
        return Node.new(root)
    }
```

</details>

#### `Node.kind`

```doxa
public method kind() returns Kind
```

What this node holds. It never fails.

<details>
<summary>Source</summary>

```doxa
public method kind() returns Kind {
        const code is JSON.nodeKind(this.handle)
        return match code {
            1 then Kind.Null,
            2 then Kind.Boolean,
            3 then Kind.Integer,
            4 then Kind.Number,
            5 then Kind.Text,
            6 then Kind.Array,
            7 then Kind.Object,
            else Kind.Invalid,
        }
    }
```

</details>

#### `Node.count`

```doxa
public method count() returns int | nothing
```

How many elements or fields, or `nothing` for a node that is neither an
array nor an object.

<details>
<summary>Source</summary>

```doxa
public method count() returns int | nothing {
        if not this.holds(Kind.Array) and not this.holds(Kind.Object) then return nothing
        return JSON.nodeCount(this.handle)
    }
```

</details>

#### `Node.element`

```doxa
public method element(index :: int) returns Node | nothing
```

Element `index` of an array, or the field at that position in an object.
`nothing` for any other node or an index out of range.

<details>
<summary>Source</summary>

```doxa
public method element(index :: int) returns Node | nothing {
        const child is JSON.nodeChild(this.handle, index)
        if child == 0 then return nothing
        return Node.new(child)
    }
```

</details>

#### `Node.field`

```doxa
public method field(name :: string) returns Node | nothing
```

The value of the field `name`, or `nothing` when there is none or the node
is not an object.

<details>
<summary>Source</summary>

```doxa
public method field(name :: string) returns Node | nothing {
        const child is JSON.nodeField(this.handle, name)
        if child == 0 then return nothing
        return Node.new(child)
    }
```

</details>

#### `Node.key`

```doxa
public method key() returns string | nothing
```

The field name this node is stored under, or `nothing` for a node that
is not an object's field.

<details>
<summary>Source</summary>

```doxa
public method key() returns string | nothing {
        if not JSON.nodeHasKey(this.handle) then return nothing
        return JSON.nodeKey(this.handle)
    }
```

</details>

#### `Node.text`

```doxa
public method text() returns string | nothing
```

The string this node holds, or `nothing` unless its kind is `Text`.

<details>
<summary>Source</summary>

```doxa
public method text() returns string | nothing {
        if not this.holds(Kind.Text) then return nothing
        return JSON.nodeText(this.handle)
    }
```

</details>

#### `Node.intValue`

```doxa
public method intValue() returns int | nothing
```

The number this node holds, or `nothing` unless its kind is `Integer`.

<details>
<summary>Source</summary>

```doxa
public method intValue() returns int | nothing {
        if not this.holds(Kind.Integer) then return nothing
        return JSON.nodeIntValue(this.handle)
    }
```

</details>

#### `Node.floatValue`

```doxa
public method floatValue() returns float | nothing
```

The number this node holds, or `nothing` unless its kind is `Number` or
`Integer`: JSON does not tell 5.0 from 5. An integer past 2^53 is the
nearest `float`.

<details>
<summary>Source</summary>

```doxa
public method floatValue() returns float | nothing {
        if this.holds(Kind.Integer) then return @float(JSON.nodeIntValue(this.handle))
        if not this.holds(Kind.Number) then return nothing
        return JSON.nodeFloatValue(this.handle)
    }
```

</details>

#### `Node.booleanValue`

```doxa
public method booleanValue() returns tetra | nothing
```

The boolean this node holds, or `nothing` unless its kind is `Boolean`.

<details>
<summary>Source</summary>

```doxa
public method booleanValue() returns tetra | nothing {
        if not this.holds(Kind.Boolean) then return nothing
        return JSON.nodeBooleanValue(this.handle)
    }
```

</details>

### `beginObject`

```doxa
public function beginObject() returns nothing | error.Err
```

Open an object. Each field is a `writeKey` and then its value; `end` closes it.

Every write goes to one document, which `finish` returns. A write that JSON's
grammar does not allow is `InvalidInput`, `SyntaxError`, and every later write
to the document returns that same failure.

<details>
<summary>Source</summary>

```doxa
public function beginObject() returns nothing | error.Err {
    return JSON.writerBeginObject()
}
```

</details>

### `beginArray`

```doxa
public function beginArray() returns nothing | error.Err
```

Open an array. Each value written is an element, until `end` closes it.

<details>
<summary>Source</summary>

```doxa
public function beginArray() returns nothing | error.Err {
    return JSON.writerBeginArray()
}
```

</details>

### `end`

```doxa
public function end() returns nothing | error.Err
```

Close the innermost open object or array.

<details>
<summary>Source</summary>

```doxa
public function end() returns nothing | error.Err {
    return JSON.writerEnd()
}
```

</details>

### `writeKey`

```doxa
public function writeKey(name :: string) returns nothing | error.Err
```

Write a field's name. Its value is the next write.

<details>
<summary>Source</summary>

```doxa
public function writeKey(name :: string) returns nothing | error.Err {
    return JSON.writerKey(name)
}
```

</details>

### `writeText`

```doxa
public function writeText(text :: string) returns nothing | error.Err
```

Write a string, escaped as JSON requires. Text that is not UTF-8 is
`InvalidInput`, `InvalidUtf8`.

<details>
<summary>Source</summary>

```doxa
public function writeText(text :: string) returns nothing | error.Err {
    return JSON.writerText(text)
}
```

</details>

### `writeInt`

```doxa
public function writeInt(value :: int) returns nothing | error.Err
```

Write a whole number.

<details>
<summary>Source</summary>

```doxa
public function writeInt(value :: int) returns nothing | error.Err {
    return JSON.writerInt(value)
}
```

</details>

### `writeFloat`

```doxa
public function writeFloat(value :: float) returns nothing | error.Err
```

Write a number.

<details>
<summary>Source</summary>

```doxa
public function writeFloat(value :: float) returns nothing | error.Err {
    return JSON.writerFloat(value)
}
```

</details>

### `writeBoolean`

```doxa
public function writeBoolean(value :: tetra) returns nothing | error.Err
```

Write `true` or `false`. JSON has no `both` or `neither`: either is
`InvalidInput`, `SyntaxError`.

<details>
<summary>Source</summary>

```doxa
public function writeBoolean(value :: tetra) returns nothing | error.Err {
    if value == both or value == neither then return JSON.writerRefuse()
    return JSON.writerBoolean(value == true)
}
```

</details>

### `writeNull`

```doxa
public function writeNull() returns nothing | error.Err
```

Write `null`.

<details>
<summary>Source</summary>

```doxa
public function writeNull() returns nothing | error.Err {
    return JSON.writerNull()
}
```

</details>

### `finish`

```doxa
public function finish() returns string | error.Err
```

End the document: its text, or the first refusal it met. The next write
starts a new document either way.

<details>
<summary>Source</summary>

```doxa
public function finish() returns string | error.Err {
    return JSON.writerFinish()
}
```

</details>

## `std.math`

### `maxInt`

```doxa
public function maxInt() returns int
```

The largest `int`, 9223372036854775807.

<details>
<summary>Source</summary>

```doxa
public function maxInt() returns int {
    return 9223372036854775807
}
```

</details>

### `minInt`

```doxa
public function minInt() returns int
```

The smallest `int`, -9223372036854775808.

<details>
<summary>Source</summary>

```doxa
public function minInt() returns int {
    return -9223372036854775807 - 1
}
```

</details>

### `maxFloat`

```doxa
public function maxFloat() returns float
```

The largest finite `float`, about 1.7976931348623157e308.

<details>
<summary>Source</summary>

```doxa
public function maxFloat() returns float {
    return 1.7976931348623157e308
}
```

</details>

### `minFloat`

```doxa
public function minFloat() returns float
```

The smallest finite `float`: the negation of `maxFloat()`.

<details>
<summary>Source</summary>

```doxa
public function minFloat() returns float {
    return -1.7976931348623157e308
}
```

</details>

### `minNormalFloat`

```doxa
public function minNormalFloat() returns float
```

The smallest positive normal `float`, about 2.2250738585072014e-308.

<details>
<summary>Source</summary>

```doxa
public function minNormalFloat() returns float {
    return 2.2250738585072014e-308
}
```

</details>

### `maxByte`

```doxa
public function maxByte() returns byte
```

The largest `byte`, 0xFF.

<details>
<summary>Source</summary>

```doxa
public function maxByte() returns byte {
    return 0xFF
}
```

</details>

### `minByte`

```doxa
public function minByte() returns byte
```

The smallest `byte`, 0x00.

<details>
<summary>Source</summary>

```doxa
public function minByte() returns byte {
    return 0x00
}
```

</details>

