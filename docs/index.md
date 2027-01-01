# Doxa

```text
Everything is real and is not real,
Both real and not real,
Neither real nor not real.
This is Lord Buddha’s teaching.

- Nāgārjuna
    Verses on the Middle Way (2nd–3rd century CE)
```

Doxa is a simple to write, highly readable language with four-cornered logical values, inspired by the logic of Nagarjuna. In Doxa there are no booleans. Doxa instead uses a four-cornered logical unit called a tetra. Tetras can represent true and false, which act as you would expect them to in a traditional programming language.

## Documentation

- [Beta support](supported-surface.md) — platforms, language features, library and editor support
- [Installing and using Doxa](cli.md) — releases, the `doxa` commands, and building projects
- [Hello world](getstarted/1-hello.md) — a first program, and where one starts
- [Variables](getstarted/2-variables.md) — `const`, `var`, and declaring a type
- [Types](getstarted/3-types.md) — the primitive types, and how values convert
- [Functions](getstarted/4-functions.md) — declaring and calling them, with default parameters
- [Language syntax](syntax.md) — primitives, operators, and core language rules
- [Arithmetic](math.md) — operators, type promotion, division semantics
- [Alias parameters](alias.md) — `^` parameters for explicit, stack-bound caller mutation
- [Arrays](arrays.md) — dynamic, fixed, and const array storage
- [Control flow](control.md) — `if`, `match`, `as`, `defer`, and related branching
- [Loops](loops.md) — composable `for` / `while` / `do` loop forms
- [Memory management](memory.md) — arena scopes and how allocation is tied to blocks
- [Methods and intrinsics](methods.md) — `@` intrinsics
- [Groups](groups.md) — named tagged unions of enums, structs, and other groups
- [Standard Library](stdlib.md) — standard library functions
- [Standard Library API](stdlib-api.md) — generated reference for every public `std` declaration
- [Modules](modules.md) — files, `module` / `import`, re-exports, and resolution
- [Strings](strings.md) — UTF-8 strings, interpolation, escapes, and byte arrays
- [Structs](struct.md) — composition-based records, visibility, and `$` construction
- [Tetras](tetras.md) — four-valued logic in place of booleans
- [Typed unions](unions.md) — `A | B` unions and narrowing
- [Zig blocks](zig.md) — embedded Zig modules and the inline Zig ABI
- [Performance](performance.md) — the arena and type model, its structural advantages, and the measured state of the lowering
- [Debugging](debugging.md) — debug info, backtraces, and what an external debugger or sampling profiler sees

## For contributors

- [Compiler architecture](architecture.md) — what each compiler stage does and which file owns it
- [Releasing Doxa](releasing.md) — rehearsing and publishing a version
