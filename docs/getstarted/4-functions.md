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

A function that can fail returns a union, commonly `T | zerr.ZigError` from the
standard library. Narrow it with `as` or `match` instead of throwing:

```doxa
import io, zerr from @std()

function report(name :: string) {
    const result is io.println("Hello, {name}!")
    result as zerr.ZigError then {
        @print("write failed: {result}\n")
    } else {}
}
```

See [Typed unions](../unions.md) and [Intrinsic methods](../methods.md).
