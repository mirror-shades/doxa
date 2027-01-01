# Functions

Declare a function with `function`, parameters as `name :: Type`, and an
optional `returns Type` clause. Without `returns`, a function returns
`nothing`.

```doxa
function add(a :: int, b :: int) returns int {
    return a + b
}

function greet(name :: string) {
    @print("Hello, {name}!\n")
}

const sum is add(2, 3)
@print("{sum}\n")
greet("Doxa")
```

A function that declares `returns` must return on every path. A bare `return`
is valid only when the return type includes `nothing`; a function without
`returns` may return early but cannot return a value. See
[Function return types](../syntax.md#function-return-types) and
[Control flow](../control.md).

## Default values

A parameter may have a default, written with `is`. Every argument still has its
place in the call: `~` stands for the default.

```doxa
function repeat(text :: string, times :: int is 2) {
    for i while i < times do i += 1 { @print(text) }
    @print("\n")
}

repeat("ab", 3)
repeat("ab", ~)
repeat("ab")      # ✗ E5006: too few arguments
```

Methods and a struct's functions take defaults too. The caller evaluates a
default, so it cannot use `this` or another parameter. `~` cannot stand for a
`^` argument, which must lend a variable.

## Parameters and mutation

Parameters are passed by value unless marked with `^` (alias). An alias
parameter mutates the caller's variable directly, and the call site must also
write `^`:

```doxa
function increment(^value :: int) {
    value += 1
}

var n is 1
increment(^n)
```

Only full variables can be lent, and only one alias may borrow a variable at a
time. See [Alias parameters](../alias.md).

## Errors and unions

A function that can fail returns a union, commonly `T | error.Err` from the
standard library. Narrow it with `as` or `match` instead of throwing:

```doxa
import io, error from @std()

function report(name :: string) {
    const result is io.println("Hello, {name}!")
    result as error.Err then {
        @print("write failed: {result.res}\n")
    } else {}
}
```

An `error.Err` has a `kind` to act on and, in `res`, a name to log. See
[Errors](../stdlib.md#errors), [Typed unions](../unions.md) and
[Intrinsic methods](../methods.md).
