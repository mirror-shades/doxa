# Brainfuck interpreter

`bf.doxa` runs the Brainfuck program given as its argument, and is the example in
the main README. From the repository root, with the compiler built (`zig build`):

```sh
doxa run demo/bf.doxa -- "$(cat demo/tests/hello.bf)"
```

This prints `Hello World!`.

# WebSocket echo server

`ws/echo.doxa` serves WebSockets on a port it prints; open `ws/index.html` to try
it.

# On WebAssembly (WASI)

WASI is not part of the beta, and the runtime does not currently compile for
`wasm32`, so the build below fails. `demo/dist/bf.wasm` was built by an earlier
version and still runs.

## Build

From the repository root, with the compiler built (`zig build`):

```sh
doxa compile demo/bf.doxa -o ./demo/dist/bf.wasm --arch=wasm32 --os=wasi --opt-mode=small
```

This wrote `demo/dist/bf.wasm` — **81,980 bytes**.

`--os=wasi` suppresses the host `.exe` suffix, so the output lands exactly where named.

## Run

`demo/run_wasm.mjs` compiles the module under Node's WASI (preview1) and passes the
Brainfuck source text as `argv[1]`:

```sh
node demo/run_wasm.mjs demo/tests/hello.bf
```

Expected stdout (exactly 13 bytes, `Hello World!` + newline):

```text
Hello World!
```

On older Node releases the harness may need `--experimental-wasi-unstable-preview1`;
Node 24 accepts `version: 'preview1'` without a flag.
