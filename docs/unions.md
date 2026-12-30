# Typed Unions

## What are unions

Unions are a special type which can represent one type or another. For instance, you can make a value that either returns a number, or a string. A union can only hold a single value, and therefore represent a single type when used.

## Syntax

Unions are declared using pipes:

```doxa
var x :: int | float
var y :: string | int | float
```

The pipe's only usage in Doxa is to specify a typed union.

## Examples

```doxa
# A union that can be either an integer or a float
var number :: int | float
number is 42     # Valid - integer
number is 3.14   # Valid - float

# A union that can be a string, integer, or float
var value :: string | int | float
value is "hello" # Valid - string
value is 100     # Valid - integer
value is 2.718   # Valid - float

# Unions default to the first type when not initialized
var defaulted :: int | float
defaulted?       # 0, the default int

var float_first :: float | int
float_first?     # 0.0, the default float
```

## Default Behavior

When a union is declared without initialization, it defaults to the **first type** in the union with its default value:

- `int` defaults to `0`
- `float` defaults to `0.0`
- `byte` defaults to `0x00`
- `string` defaults to `""`
- `tetra` defaults to `false`
- `nothing` defaults to `nothing`
- a struct defaults to its fields' defaults ([structs](struct.md#default-values))
- an enum or group has no default, so a union whose first type is one must be initialized

This ensures that unions always have a well-defined state and the compiler knows which type is currently active.

## Optional Values

A common use case for unions is representing optional values using `nothing`:

```doxa
# Optional string
var maybe_name :: string | nothing
maybe_name is "Alice"   # Has a value
maybe_name is nothing   # No value

# Function that might not return a value
struct User { public name :: string, }

function findUser(users :: User[], name :: string) returns User | nothing {
    each user in users {
        if user.name == name then return user
    }
    return nothing   # Not found
}
```

## Why unions are useful

Unions are particularly useful when:

- A function can return different types depending on the input
- A variable needs to hold different types at different times
- You want to represent optional values (like `T | nothing`)
- You're working with data that can have multiple valid representations

## Using a union value

A union value is usable only as the member it is holding: reading its fields, doing
arithmetic on it, or passing it where a member type is expected all require it to be
narrowed first — with `as`, or by matching it ([control.md](control.md)). Narrowing
holds for the branch that selected the member and no further; which branches narrow
is described under [match](control.md#match-values-and-union-types).

Narrowing applies to a variable or a direct field such as `x.value`.
For a deeper path such as `a.b.c` or a field read through `this`, bind the
value to a local variable and narrow that variable.

Printing or peeking a union (or group) value shows the member it holds. An enum
member is written with its type, since a union may hold variants of several enums;
once narrowed, it is a plain enum again:

```doxa
enum IOError { Denied, NotFound }

var u :: int | IOError is IOError.Denied
@print("{u}\n")
@print("{u as IOError else IOError.NotFound}\n")
```

<!-- prints -->
```text
IOError.Denied
.Denied
```

## Error Handling

An error is a value like any other: a function that can fail returns a union of
its result and an error type, and the caller narrows it.

```doxa
enum LimitError { Overflow, Underflow }

# The caller cannot use the result as an int until it has checked for an error
function addLimit(a :: int, b :: int) returns int | LimitError {
    const result is a + b
    if result > 255 then return LimitError.Overflow
    if result < 0 then return LimitError.Underflow
    return result
}

function describe(err :: LimitError) returns string {
    return match err {
        .Overflow then "too big",
        .Underflow then "too small",
    }
}

# Handle both outcomes with `match`, which narrows the subject in each arm
const big is addLimit(1000, 1000)
match big {
    int then @print("{big + 1}\n"),
    LimitError then @print("{describe(big)}\n"),
}

# Or with `as`, which narrows it in both branches
const small is addLimit(100, -1000)
small as int then {
    @print("{small + 1}\n")
} else {
    @print("{describe(small)}\n")
}

# Or give up on an error
const sum is addLimit(100, -10) as int else {
    @panic("this should never happen")
}
@print("{sum}\n")
```

<!-- prints -->
```text
too big
too small
90
```

## Narrowing with `as`

`value as T else …` is the value as a `T`, or what the `else` gives when it holds
another member. The `else` gives a value inline, gives one from a block with
`lift`, or leaves with `return`, `break` or `continue`:

```doxa
enum InputError { NotANumber }

function twice(value :: int | string) returns int | InputError {
    const number is value as int else {
        return InputError.NotANumber
    }
    return number * 2
}

function lengthOr(value :: int | string, fallback :: int) returns int {
    const text is value as string else {
        lift ""
    }
    return if text == "" then fallback else @length(text)
}
```

With a `then` block it is a conditional, and the variable itself is narrowed in
both branches:

```doxa
var u :: int | string is "hi"
u as int then {
    @print("{u * 2}\n")
} else {
    @print("{u + "!"}\n")
}
```

<!-- prints -->
```text
hi!
```

An `if` narrows nothing. [Control flow](control.md#as-then-else-type-narrowing)
has the rules for `then` and `else` bodies, and
[match](control.md#match-values-and-union-types) those for its arms.
