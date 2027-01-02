# Intrinsic Methods

Doxa clearly distinguishes between compiler level "builtin" methods, and user space methods. All methods and functions provided by the compiler are prefixed with the @ symbol. A couple advantages, take this line for example, imagine you are reading some code in a programming language you have never read before: 

`pet_snake.length()`

Is this a user level method defining the length of the snake, or a compiler level method on a particular type like a string or array? We cannot know without more context about the language syntax. The same ambiguity goes for built in functions as well, consider:

`length(pet_snake)`

Mixing compiler level syntax and user level syntax is too ambiguous. Doxa solves this by prefixing all compiler level methods with `@`

`@length(pet_snake)`

Wherever you see an `@` you know this is not a user space function. This also allows for a second advantage, that of method collision. If you want to define a length method for your pet snake struct, you can do so without risk of collision with the builtin length method.

All methods are function level, including ones you may not be used to seeing at the function level:

```doxa
var my_array is [1, 2]
@push(my_array, 42)
const my_value is @pop(my_array)
```

If you would prefer using an intrinsic method post fix, you can do so using `.` and the value will be passed as the first argument:

```doxa
var my_array is [1, 2]
my_array.@push(42)
const my_value is my_array.@pop()
```

Intrinsic methods are the fast, unforgiving half of a pair. One does its work in the fewest instructions it can, and takes its arguments to be right: an index out of bounds, a range that leaves the collection, a `@pop` of an empty one, or text that names no number stops the program with a runtime fault (see [Runtime faults](#runtime-faults)). That one check is all there is — nothing is clamped, no error is returned — and the compiler drops it where it proves the argument good. Nothing an intrinsic does is undefined, in any `--opt-mode`.

The standard library is the safe half. [`std.methods`](#standard-library-wrappers) checks first and returns a union with `error.Method`. Use an intrinsic where the program knows its arguments are good, and the wrapper where a failure must not stop it.

## List of Methods

Here is a list of our intrinsic methods and an explaination of what they do. 

### Collection

A `string` and a `byte[]` do not share elements: the operations below return `string`s
when the collection is a `string` and `byte`s when it is a `byte[]`. `@pack` / `@unpack`
are the only bridge between the two. String positions (an index, `@slice`, `@find`,
`@remove`) are byte offsets — see [strings.md](strings.md).

- `@length(value :: string | array)` -> `int` (the byte length for a `string`)
- `@push(collection :: string | array, value :: any)` -> `nothing` — appends; a `string` takes a `string`, an array takes its element type. Onto a string variable or an array it is amortized O(1): the storage doubles when full ([strings.md](strings.md#values-and-variables))
- `@pop(collection :: string | array)` -> `string` for a `string`, the element type for an array
- `@insert(collection :: string | array, index :: int, value :: any)` -> `nothing`
- `@remove(collection :: string | array, index :: int)` -> `string` for a `string`, the element type for an array
- `@clear(collection :: string | array)` -> `nothing`
- `@find(collection :: string | array, value :: string | element)` -> `int` — the first index, or -1. Array elements are compared by their bits, so `-0.0` does not find `0.0`, and an array, struct or function finds only itself
- `@slice(collection :: string | array, start :: int, length :: int)` -> the same collection type
- `@pack(bytes :: byte[])` -> `string` — makes a string of these bytes
- `@unpack(word :: string)` -> `byte[]` — decomposes a string into its byte values

### Type / Conversion

- `@string(value :: any)` -> `string`
- `@int(value :: float | byte | string)` -> `int`
- `@float(value :: int | byte | string)` -> `float`
- `@byte(value :: int | float | string)` -> `byte`
- `@type(value :: any)` -> `string`

These are required in value positions (assignment, function arguments, return values) whenever a runtime or named-const value needs to cross type boundaries that aren't lossless. Literals written directly in source widen implicitly (for example `var x :: float is 60`), but `const LIT is 60; takesFloat(LIT)` is an error — write `takesFloat(@float(LIT))` instead. The rule mirrors how `int` → `byte` already works. Operators and array literals promote automatically and don't need explicit casts.

### Numbers

- `@min(a, b)` and `@max(a, b)` -> the type of `a + b` — the lesser and the greater of two `int | float | byte`, one compare and one select.
- `@floor(value :: float)` -> `float` — the greatest whole number not above `value`, so it never fails; `-0.0` is its own floor. `@int(@floor(value))` is the `int`, and faults where no `int` holds it; `@int(value)` alone truncates toward zero. For two `int`s, `//` already floors. One instruction where the processor has one, as the machine a native build runs on usually does

All three fold in a [constant expression](math.md), so `@max(4, 8)` can size an array.

### Diagnostics / Output

- `@print(format :: string)` -> `nothing`
- `@assert(condition :: tetra, message :: string?)` -> `nothing`
- `@panic(message :: string)` -> `nothing`
- `@exit(code :: int | byte)` -> `nothing`


## Failure Behavior

### Runtime faults

Every way a program fails at run time is a *fault*: it writes one line to stderr — what happened, where, then any details — and exits. Faults are checked in every `--opt-mode`; the compiler drops a check only where it proves the fault cannot happen, or, for an element or range read, where nothing uses the value read. Arithmetic is always checked. The program then prints the Doxa frames that led to the fault, unless built with `--strip` ([Debugging](debugging.md#backtraces-on-fault)).

| Fault | Line | Exit |
| --- | --- | --- |
| `@panic(message)` | `Panic at main.doxa:3:5: message` | 1 |
| `@assert` with a false condition | `Assertion failed at main.doxa:4:5: message` (no `: message` without one) | 1 |
| `/`, `//` or `%` by zero | `Division by zero at main.doxa:2:12` | 1 |
| `int` or `byte` `+`, `-`, `*` or `**`, or unary `-`, whose result leaves the type: `int` overflow, `255 + 1`, `0 - 1` on a `byte`; `minInt // -1`; `@byte` of a number with no byte; `@int` of a float with no int | `Integer overflow at main.doxa:2:12` | 1 |
| `float` arithmetic whose result is too large for a `float` ([floating point](math.md#floating-point)) | `Float overflow at main.doxa:2:12` | 1 |
| `**` of `float`s with no real value, `(-8.0) ** 0.5` | `Power has no real value at main.doxa:2:12` | 1 |
| A Zig function that returned an infinity or NaN ([Zig blocks](zig.md#trust)) | `Zig function returned a float that is not finite at main.doxa:7:9` | 1 |
| An array or string index out of bounds, read or written; an `@insert` or `@remove` index out of bounds; a `@slice` range that does not lie in the array or string | `Index out of bounds at main.doxa:5:9: index 7, length 3` | 1 |
| `@pop` of an empty array, or of an empty string | `Pop from an empty array at main.doxa:6:5`, `Pop from an empty string at …` | 1 |
| A dynamic array converted to a fixed array of a different length | `Array length mismatch at main.doxa:5:9: expected 3, got 2` | 1 |
| A fixed array lent to a dynamic `^` parameter whose callee changed its length ([alias](alias.md)) | `Lent fixed array changed length at main.doxa:9:5: expected 3, got 4` | 1 |
| A narrowed variable or field read after something gave it another member ([control flow](control.md#when-a-narrowed-value-changes)) | `Narrowed value changed at main.doxa:7:9: it no longer holds int` | 1 |
| `@int`, `@float` or `@byte` of text that names no such number | `Not a valid int at main.doxa:2:14: "abc"` | 1 |
| The system has no memory left for an allocation | `Out of memory` (no location: see below) | 1 |
| The program's stack runs out (recursion too deep) | `Stack overflow` (no location: see below) | 1 |
| Reaching `unreachable` | `Reached unreachable code at main.doxa:7:9` | 2 |
| A use of reclaimed memory by the program, under `--instrument=memcheck` only: a compiler or runtime bug ([memory](memory.md#checking-memory)) | `Use of memory its arena reclaimed at main.doxa:7:9` | 2 |
| A use of reclaimed memory by a Zig function, under `--instrument=memcheck` only: the function kept what it was lent ([memory](memory.md#checking-memory)) | `Zig code used memory its arena reclaimed at main.doxa:7:9` | 1 |
| A Zig function that wrote a string or array it was passed, under `--instrument=memcheck` only ([Zig blocks](zig.md#trust)) | `Zig function changed an argument it borrows at main.doxa:7:9` | 1 |
| A string append about to write bytes already written, under `--instrument=memcheck` only: a compiler bug ([strings](strings.md#values-and-variables)) | `String bytes written twice at main.doxa:7:9` | 2 |

Wrapping arithmetic is never implicit: the operators `+%`, `-%` and `*%` are how a program asks for it ([Overflow and wrapping](math.md#overflow-and-wrapping)). Exit status 2 is reserved for `unreachable`, which marks code the program's author claims can never run, and for the memcheck faults that only a compiler or runtime bug can raise. The location is the start of the expression that faulted. Out of memory and stack overflow are the faults without a location: out of memory is raised inside the runtime's allocator, which does not know which expression asked, and a stack overflow is the processor's trap on the stack's end, which can strike in any call. Their backtraces show the frames that led to them (not under `--strip`), the innermost first. A file under the entry file's directory is named relative to it (`main.doxa`, `lib/util.doxa`); a file under another root keeps the root's tag (`std//io/io.doxa`). A `@slice` fault gives the first index outside: `start`, or where the range ends.

### Collection

A collection that is neither an `array` nor a `string`, and a value that is not one of its elements, are compile errors.

- `@length`, `@push`, `@clear`, `@find`, `@pack` and `@unpack` cannot fail.
- `@pop(collection)` faults when it is empty.
- `@insert(collection, index, value)` faults unless `0 <= index <= length`.
- `@remove(collection, index)` faults unless `0 <= index < length`.
- `@slice(collection, start, length)` faults unless `0 <= start`, `0 <= length` and `start + length <= @length(collection)`. An empty range at the end is good. For "at most `n`", ask for `@min(n, @length(s) - start)`.

When nothing uses the value that a read gives, the read and its check may go: `const x is xs[9]` need not fault if `x` is never used.

### Type / Conversion

- `@string(value)`
  - Does not currently fail for supported runtime values.
- `@int(value)`
  - Fails at runtime for invalid parse, overflow, or unsupported source type.
  - Text may be decimal, `0x` hex, or a decimal float (truncated toward zero), with surrounding whitespace. Text that names no int faults: `Not a valid int at main.doxa:2:14: "abc"`.
  - Numeric conversion path faults for a float with no int (truncated toward zero, it leaves the int range): `Integer overflow at main.doxa:3:14`, exit 1. A constant operand is folded, so `@int(1e300)` is the compile error `E1032` instead ([constant folding](math.md)).
- `@float(value)`
  - Fails at runtime for invalid parse or unsupported source type.
  - Text may be a decimal float or `0x` hex. Text that names no float faults, which includes `inf`, `nan` and a number too large for a `float` (`1e400`).
  - Required for any non-literal `int` or `byte` value used where a `float` is expected; literals widen implicitly.
- `@byte(value)`
  - String conversion path fails at runtime for invalid parse or out-of-range values: a one-character string is that character's code, otherwise decimal, `0x` hex, or a decimal float in 0–255.
  - Numeric conversion path faults for an int outside 0–255 or a float with no byte (truncated toward zero, it leaves 0–255): `Integer overflow at main.doxa:3:14`, exit 1. A constant operand is folded, so `@byte(999)` is the compile error `E1031` instead ([constant folding](math.md)).
- `@type(value)`
  - Does not currently fail for supported runtime values.

A conversion of text that must not stop the program belongs to the standard library: `std.methods` has `toInt`, `toFloat` and `toByte`, which return an `error.Method` instead.

In a constant expression (`docs/math.md`) a conversion of text the program could not convert is a compile error (`E1037`) instead.

### Diagnostics / Output

- `@print(format :: string)`
  - Argument must be a `string`. `@print` writes that string as-is; it does not interpolate or interpret `{...}`. Interpolation happens when a string value is produced (for example, in a double-quoted literal), so `@print("value is {value}")` still prints the current value because the literal is evaluated to a `string` before `@print` runs.
- `@assert(condition :: tetra, message :: string?)`
  - A false condition faults: `Assertion failed at <file>:<line>:<column>`, then `: <message>` when one is given; exit code 1.
- `@panic(message)`
  - Always faults: `Panic at <file>:<line>:<column>: <message>`; exit code 1.
- `@exit(code)`
  - Terminates the process with the provided status code (`int | byte`).

## Standard-library wrappers

`std.methods` (from `std/methods/methods.doxa`) wraps the collection intrinsics
with bounds and empty-collection checks. Families whose return type does not
depend on the collection's own type collapse to a single union-typed entry
point:

- `methods.push(^collection :: string | int[] | float[] | byte[] | tetra[] | string[], value)` -> `nothing | error.Method`
- `methods.insert(^collection :: …, index, value)` -> `nothing | error.Method`

The element type is checked at run time: a `methods.push` or `methods.insert`
value that does not match the collection's element type returns
`error.Method.Unexpected` and changes nothing. `methods.pop`,
`methods.remove`, and `methods.slice` stay split per element type because their
return type *is* the element type (or the collection's own type). `@clear` and
`@find` cannot fail, so they have no wrapper. See
[stdlib-api.md](stdlib-api.md) for the generated signatures.
