# Doxa Language Reference

## Core Language Features

A source file is UTF-8. A byte order mark at its very start is ignored; one
anywhere else is an error.

### Comments

`#` starts a comment that runs to the end of its line. `##` starts a block
comment that runs to the next `##`, on the same line or a later one:

```doxa
# A line comment.
var x is 1 # ## opens no block inside a line comment

## A block comment
   over two lines. ##
var y is 2 ## or inside one ## + 3
```

Both ends of a block are the same, so blocks do not nest, and the first `##`
inside one ends it. Write a line comment with a single `#`: a line such as
`## Heading` opens a block, and everything up to the next `##` is part of it. A
block that is never closed is an error. Inside a string, `#` is ordinary text.

### Primitive Types

Doxa has two general categories of types, scalar and composite:

### Scalar

Scalar types are the most basic units of data:

- `int`: a signed 64-bit integer
- `float`: a 64-bit floating-point number
- `byte`: an unsigned 8-bit integer
- `string`: UTF-8 text
- `tetra`: one of four truth values ([Tetras](tetras.md))
- `enum`: one of a declared set of names
- `nothing`: no value

`int` and `byte` arithmetic never wraps silently. A `byte` is unsigned, so
`0xFF + 0x01` and `0x00 - 0x01` fault, like `int` overflow, in every build mode;
`+%`, `-%` and `*%` wrap modulo 256 on request ([Overflow and wrapping](math.md#overflow-and-wrapping)).


### Composite

Composite types are built from other types:

- **array**: elements of one type ([Arrays](arrays.md))
- **struct**: named fields and methods, with composition instead of inheritance ([Structs](struct.md))
- **group**: one name for a set of enums and structs ([Groups](groups.md))
- **union**: a value of one of several types, used by narrowing it with `as` or `match` ([Unions](unions.md))

### Names

A name has one meaning wherever it can be seen. Doxa has no shadowing and no
overloading:

- A declaration inside a function, a block, a loop or a pattern may not reuse a
  name already visible where it appears: an enclosing local or parameter, or any
  top-level name of the file. A file's top-level names are visible throughout
  it, so a parameter may not share a name with a global declared further down
  (E1035). Declaring a name twice in one scope is a duplicate (E1002); a
  function's parameters and the top level of its body are one scope.
- A file binds each top-level name once, whether by a declaration, a `module`
  alias, an `import`, or a `zig` block (E1002). Two imports of symbols that share
  a name conflict; import one through a `module` alias instead
  ([Modules](modules.md)).
- A struct names each member once: no two fields, no two methods or functions,
  and no method or function sharing a field's name (E1002).
- Functions and types are declared at file scope only (E2029), so a function
  never hides another inside a body.
- Expressions, blocks, type expressions and string placeholders nest at most
  256 deep, and a chain such as `a + b + c`, `x.f().g()`, `m[0][1]` or
  `else if` is at most 768 operations long (E2031).
- Only an identifier names a declaration: a function, parameter, method,
  variable, field, type, enum variant or loop variable. A keyword (`to`, `at`,
  `exists`, …) is refused where it is declared (E2032), since no expression
  could refer to it. `async`, `await` and `abandon` are keywords with no meaning
  yet, reserved for a later version.

A binding that is not visible does not conflict, so sibling blocks may each
declare the same name:

```doxa
{
    var t :: int is 1
}
{
    var t :: string is "two"   # fine: the first `t` is out of scope
}
```

Narrowing does not declare anything: inside `x as int then { … }` or a match
arm, `x` is the same variable seen at a narrower type. Likewise, inside the
branches of `const v is expr as T else { … }`, `v` is the declaration itself,
holding the subject narrowed to that branch's type.

### Line Continuation

A newline ends a statement. A statement, a declaration or a `return` holds one
expression, and must end where that expression does: `const y is 5 6` is an
error at the `6` (E2023). A statement that computes a value and drops it, such
as a bare `x + 1`, does nothing and is a warning (W2012). To continue one expression across lines, begin the
next line with `...`, which joins it to the line above:

```doxa
function inRange(v :: int) returns tetra {
    return v >= 0
        ...and v <= 7
}
```

`...` must be the first thing on its line. Placed anywhere else it is an error:

```doxa
const bad is @length("ab") == 2 ...and true   # ✗ E2001: `...` follows no completed line
```

### Arithmetic Operators

Arithmetic follows Python-like semantics. See the [Arithmetic](math.md) page for full details on type promotion, division, and modulo.

| Operator | Name | Example |
|----------|------|---------|
| `+` | Addition | `1 + 2` → `3` |
| `-` | Subtraction | `3 - 1` → `2` |
| `*` | Multiplication | `2 * 3` → `6` |
| `**` | Exponentiation | `2 ** 3` → `8` |
| `/` | Float division | `10 / 4` → `2.5` |
| `//` | Integer division (floored) | `-7 // 2` → `-4` |
| `%` | Modulo (floored) | `-7 % 2` → `1` |

Compound assignment is supported for all arithmetic operators: `+=`, `-=`, `*=`, `/=`, `//=`, `%=`, `**=`.

`target op= value` computes its target's place once: in `a[k()] += 1`, `k()` runs once, and the element it reads is the one it writes.

`//=` and `%=` are integer-only, matching their binary forms: both operands must be `int` or `byte`.

`/=` is the exception that looks like the others but is not. Doxa's `/` is *float* division, so `/=` computes a `float` whatever the operands are — assigning that back into an `int` is a narrowing, which Doxa rejects everywhere else. Use `//=` for integer division:

```doxa
var n is 10
n /= 3      # ✗ E1003: float is not assignable to type int
n //= 3     # n is now 3

var f is 10.0
f /= 4      # f is now 2.5
```

Dividing or taking a remainder by zero is a runtime fault (`Division by zero at <file>:<line>:<column>`, exit 1; see [Runtime faults](methods.md#runtime-faults)) rather than undefined behaviour. Float division is unaffected and follows IEEE 754, so `5 / 0` is `inf`.

### Comparison Operators

`==`, `!=`, `<`, `<=`, `>` and `>=` compare two numbers or two strings.
Two tetras, two values of the same enum, or two `nothing`s compare with `==`
and `!=` only. A group value compares through the member it holds, so
`err == IOError.Denied` tests an error set against one of its members.
Anything else — structs, arrays, functions, values of two different enums, an
ordering of tetras or enums, or a union value — is a compile error (`E1016`).
A union must be narrowed first:

```doxa
var u :: int | string is 3
const three is u as int then u == 3 else false
```

### Strings

Double-quoted strings interpolate expressions in `{...}` anywhere a string expression is accepted:

```doxa
var name is "Doxa"
var greeting is "Hello {name}"
@print("{greeting}\n")
```

A literal brace is written `\{` or `\}`. The escapes are `\"`, `\\`, `\n`, `\r`, `\t`,
`\{`, `\}` and `\u{...}`; see [strings.md](strings.md#escapes).

### Arrays

Arrays are homogeneous collections with type inference:

```doxa
var nums :: int[] is [1, 2, 3]    # Explicit typing
var strs is ["a", "b"]            # Inferred as string[]

# Invalid operations
var mixed is [1, "two", true]     # ✗ E1003: mixed types
@push(nums, "four")               # ✗ E1003: a string in an int[]
```

#### Array Storage Kinds

Doxa tracks how every array is stored, and that storage kind determines which builtins can mutate it.

- `dynamic` — default for `var` arrays and anything returned from runtime helpers. These can grow and shrink freely.
- `fixed` — any type annotation that names a literal size (for example, `int[4]`) produces a fixed array, whose length cannot change.
- `const literal` — a `const` binding that receives a compile-time literal (including nested literals) is tagged immutable. Any other `const` that aliases that value inherits the same storage kind.

Mutating methods like `@push`, `@insert`, `@remove`, or `@clear` require dynamic storage. Coerce a fixed/const literal array into dynamic form by copying it into a mutable declaration:

```doxa
const literal is [1, 2]
var copy :: int[] is literal  # a dynamic copy
@push(copy, 3)
```

## Control Flow

### Pattern Matching

```doxa
enum Status { Success, Error, Pending }

const status is Status.Pending
var result is match status {
    .Success then "all good",
    .Error then "failed",
    else "waiting",
}
```

Match expressions must be exhaustive or include an `else` clause.

### Enum variant shorthand

`.Variant` names a variant of the enum its position expects, and nothing else
gives it a type. The context must be explicit: a parameter, an annotated or
already-declared variable, a struct field, an annotated array, a return, or
the other side of a comparison.

<!-- given
enum Status { Success, Error, Pending }
function report(s :: Status) { s? }
-->
```doxa
var status :: Status is .Pending              # annotation
status is .Success                            # declared variable
if status == .Error then @print("failed\n")   # comparison
report(.Error)                                # parameter

const bad is .Success                         # ✗ E2025: no context; write `Status.Success`
```

A shorthand the expected enum does not declare is an error naming the enum.

### Error Handling

An error is an ordinary value, usually an enum, returned in a union with the
result. The caller narrows the union:

```doxa
enum SizeError { TooBig, TooSmall }

function checked(n :: int) returns int | SizeError {
    if n > 100 then return SizeError.TooBig
    if n < 0 then return SizeError.TooSmall
    return n
}

const res is checked(150)
res as int then {
    @print("{res + 1}\n")       # res is an int here
} else {
    match res {                # and a SizeError here
        .TooBig then @print("too big\n"),
        .TooSmall then @print("too small\n"),
    }
}
```

<!-- prints -->
```text
too big
```

See [Unions](unions.md#error-handling).

### `unreachable`

Use the `unreachable` keyword when a control-flow path should be impossible. It behaves like Zig's `unreachable`: the compiler treats it as a no-return expression for type checking and reaching it at runtime is a fault: `Reached unreachable code at <file>:<line>:<column>`, exit 2 (see [Runtime faults](methods.md#runtime-faults)).

## Special Operators

### Peek operator (`?`)

Evaluates the operand for its side effect only: it prints a debug line (file/line/column when available, variable name, static type, and runtime value) and leaves the value on the stack unchanged. Output goes through Zig’s `std.debug.print` (typically **stderr**), so it stays separate from normal **stdout** (`@print`, `std.io.print`, and so on) and does not use the same fallible stdout path.

```doxa
var x is 60 + 2
x?   # the location, name, type and value
```

<!-- prints -->
```text
[main.doxa:2:2] x :: int is 62
```

### Range (`to`)

A range is an array of every number from one `int` or `byte` to another, both
included:

```doxa
const range is 10 to 15
@print("{range}\n")
```

<!-- prints -->
```text
[10, 11, 12, 13, 14, 15]
```

### Collection Quantifiers

As with all formal logic operations, both symbolic notation and keyword notations are supported.

<!-- given
const numbers is [5, 12]
-->
```doxa
const some is ∃x ∈ numbers : x > 10               # logical notation
const same is exists x in numbers where x > 10    # English prose
const every is ∀x ∈ numbers : x > 0
const still is forall x in numbers where x > 0
```

## Conditional Expressions

All conditionals can be used as expressions to assign values:

```doxa
const n is 7
const size is if n > 5 then "large" else "small"
const label is if n > 5 then {
    @print("large\n")
    lift "L"               # a block gives its value with `lift`
} else {
    lift "S"
}
```

An `if` used as a value needs an `else`:

```doxa
const x is if @length("ab") == 2 then 1   # ✗ E1038
```

See [Control flow](control.md#block-values-and-lift).

### Function Return Types

Functions can specify return types using the `returns` syntax. Any type can be returned, including composite types, but only one type at a time. This is one of the places where type unions can come in handy.

```doxa
function add(a :: int, b :: int) returns int {
    return a + b
}
```

A function that declares `returns` returns on every path: no path may reach the end of its body (E5011). Reaching the end is a bare `return`, so a function whose return type includes `nothing` may let a path reach it, and returns `nothing` there. A path ends at a `return`, `unreachable`, `@panic` or `@exit`, at an `if` or `as` whose branches all end, at a `match` that covers its subject and whose arms all end, or at a loop that nothing but a `break` could stop and that holds none.

A function or method without `returns` returns `nothing`. It may `return` early,
but returning a value from it is an error:

```doxa
function log(message :: string) {
    if message == "" then return  # fine: returns nothing
    @print(message)
}

function add(a :: int, b :: int) {
    return a + b   # ✗ E1003: 'add' declares no `returns`
}
```

The converse holds too: a bare `return` returns `nothing`, so a function that
declares `returns` may use one only when its return type includes `nothing`. A
function returns exactly what it declares; nothing widens the type for it.

```doxa
enum IOError { Denied, NotFound }

function check(n :: int) returns nothing | IOError {
    if n > 0 then return   # fine: the declared type includes nothing
    return IOError.Denied
}

function strict(n :: int) returns IOError {
    if n > 0 then return   # ✗ E1003: a bare `return` has no value to give
    return IOError.Denied
}
```

### The entry function

A program may mark one function with `entry`. It runs after the file's
top-level code, called with no arguments, so it declares no parameters, not
even ones with defaults (E5010). It may declare a return type; the value it
returns is discarded.

Only the entry file's `entry` function runs: the file the compiler is given. An
imported file may have one, for when it is itself the entry file, but importing
it never runs it, even if the importer has none.

```doxa
entry function main() {
    @print("hello\n")
}
```

```doxa
entry function main(count :: int) { }   # ✗ E5010: nothing passes `count`
```

The command line's arguments come from `args()` in the
[`process` module](stdlib.md).

### Top-level code

A file's globals are set, and the entry file's other top-level statements run,
from top to bottom before the entry function. A global whose value is constant
is set before any of that: a literal, an operator or conversion over constants,
an enum value, a function's name, an array or a struct of these, or a type's
default (no `is`).

A function may use a global declared further down the file, since it usually runs
once all of them are set. Calling it from top-level code before then is an error
(E3007), whether the function reads the global, stores to it or lends it, itself
or through another call, and whether or not that path would be taken:

```doxa
const limit is 10            # constant: set before any code runs
var first is start()         # ✗ E3007: leads to a use of `rows`
var rows is load()

function start() returns int { return @length(rows) + limit }
function load() returns int[] { return [1, 2, 3] }
```

Declaring `rows` above `first` fixes it.

### Another name for a function

A `const` bound to a function is another name for it. A call through it is a
call of that function, checked against its declaration as a call by its own
name is. This holds for a local or module-level `const`, for one bound to an
imported or a Zig function, and for one bound to another such name.

```doxa
function add(a :: int, b :: int) returns int {
    return a + b
}

const plus is add
const sum is plus
@print("{sum(2, 3)}\n")   # 5: a call of add
```

A function is not a value. Apart from calling it or naming it with `const`,
using one (in a `var`, an array, an argument, a condition or a string) is
rejected with E5017.

<!-- given
function add(a :: int, b :: int) returns int { return a + b }
-->
```doxa
var op is add          # ✗ E5017: bind it with `const`, or call add itself
```

A type is not a value either. Its name qualifies a variant or a function
(`Color.Red`, `Point.new()`) and appears in annotations, literals and
patterns. Anywhere else it is rejected with E1040.

A `return` at file scope ends the program. It has no caller, so giving it a
value is an error; `@exit` sets the exit status.

## Logic

### First order logic

Every logical operator can be written as a keyword or as its symbol, and the two
mean the same. With `true` and `false` they work as in first-order logic:

| Keyword | Symbol | Example | Result |
| --- | --- | --- | --- |
| `not` | `¬` or `!` | `¬false` | `true` |
| `and` | `∧` | `true ∧ false` | `false` |
| `or` | `∨` | `true ∨ false` | `true` |
| `xor` | `⊕` | `true ⊕ true` | `false` |
| `iff` | `↔` | `false ↔ false` | `true` |
| `nand` | `↑` | `true ↑ false` | `true` |
| `nor` | `↓` | `true ↓ false` | `false` |
| `implies` | `→` | `true → false` | `false` |
| `exists` … `in` … `where` | `∃` … `∈` … `:` | `∃x ∈ [1, 5] : x > 3` | `true` |
| `forall` … `in` … `where` | `∀` … `∈` … `:` | `∀x ∈ [1, 5] : x > 3` | `false` |

```doxa
const arr is [1, 2, 3, 4, 5]

const symbols is ¬(∀x ∈ arr : x > 3)
const words is not (forall x in arr where x > 3)
@print("{symbols} {words}\n")
```

<!-- prints -->
```text
true true
```

### Paradoxical logic

Every binary tetra operator reads whether each operand holds (`true` and `both` hold, `false` and `neither` do not) and answers `true` or `false`; `not` is the one operator that keeps a contradiction. The rule is in [Tetras](tetras.md), "Intentionality". For `and` (rows are the left operand) and `not`:

| and   | T   | F   | B   | N   |
| ----- | --- | --- | --- | --- |
| **T** | T   | F   | T   | F   |
| **F** | F   | F   | F   | F   |
| **B** | T   | F   | T   | F   |
| **N** | F   | F   | F   | F   |

| not   |     |
| ----- | --- |
| **T** | F   |
| **F** | T   |
| **B** | B   |
| **N** | N   |
