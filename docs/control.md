# Control flow

Doxa unifies conditional branching with a consistent then / else pattern across if, as, and match.

### Branch bodies

Every `then` and `else` branch, and every `match` arm, takes a body in one of three forms:

- **An expression.**
- **A block**, `{ ... }`.
- **A bare `return`, `break`, or `continue`.**

The third form is shorthand for the block that contains only that statement, so it
diverges exactly as `else { continue }` does:

<!-- given
function maybeInt(s :: string) returns int | nothing {
    if s == "" then return nothing
    return @length(s)
}
const list is ["a", ""]
-->
```doxa
var total is 0
each s in list {
    const v is maybeInt(s) as int else continue   # same as: else { continue }
    if v > 10 then break
    match s {
        "a" then total += v,
        else continue
    }
}
```

A bare control statement is newline-terminated, except that `else` and `,` may
follow it — `else` belongs to the enclosing branch and `,` to the next `match`
arm.

### if / then / else

- **then required**, **else optional** for a statement `if`.
- An `if` whose value is used (a declaration's initializer, an argument, an
  operand) needs an `else`: without one the false path has no value, and the
  compiler rejects it (`E1038`).

Examples:

<!-- given
const x is 12
-->
```doxa
if x > 10 then {
    @print("x is greater than 10\n")
} else {
    @print("x is 10 or less\n")
}

var condition is if true then "true" else "false"
```

Chaining and statement-style:

<!-- given
const current is 15
-->
```doxa
if current % 3 == 0 and current % 5 == 0 then @print("fizzbuzz\n")
else if current % 3 == 0 then @print("fizz\n")
else if current % 5 == 0 then @print("buzz\n")
else @print("{current}\n")
```

### as / then / else (type narrowing)

- **else required**, **then optional**.
- The tested variable is narrowed in both branches: the **then** branch narrows to the target type, the **else** branch narrows to the remainder (union minus target).
- A struct field narrows the same way, in place: inside `h.val as int then { … }`, reads of `h.val` are `int`. The struct itself keeps its type, so `h` is still a `Holder` there, and a copy of it (`var k is h`) is an ordinary `Holder`.

Examples:

<!-- given
function maybeNames() returns string[] | nothing { return nothing }
-->
```doxa
function halve(value :: int | float | string) returns int {
    # Inline fallback value
    const orZero is value as int else 0

    # The fallback is typed by the `as`: `[]` is an empty `string[]`
    const names is maybeNames() as string[] else []

    # Block with lift: gives the fallback value and continues
    const orDefault is value as int else {
        @print("not an int, using the default\n")
        lift @length(names)
    }

    # Type narrowing in both branches
    value as int then {
        @print("{value + 1}\n")   # value :: int here
    } else {
        value?                    # value :: float | string here
    }

    # Block with a return: a guard
    const n is value as int else {
        return orZero + orDefault
    }
    return n // 2
}
```

**Then block behavior**: when the then branch is a block, it runs for side effects only. The `as` expression's value on the success path is the original narrowed value. When the then branch is an inline expression, its value is used as the result.

```doxa
var val :: int | string is 7
const inline is val as int then 20 else 0                  # 20: the `then` expression
const kept is val as int then { @print("int\n") } else 0   # 7: the narrowed value
@print("{inline} {kept}\n")
```

<!-- prints -->
```text
int
20 7
```

### Block values and `lift`

In `if` and `as` branches, blocks do **not** implicitly return their last expression. The last expression in a block is discarded (side-effect only). To provide a value from a block, use `lift`:

<!-- given
const cond is @length("a") == 1
function compute() returns int { return 1 }
-->
```doxa
# lift provides a value from a block
var lifted is if cond then { lift compute() } else { lift 0 }

# Without lift, blocks produce nothing — use inline for simple values
var inline is if cond then compute() else 0
```

A branch whose value is `nothing` makes the `if` a union with `nothing`:

```doxa
function size(text :: string) returns int | nothing {
    return if text == "" then nothing else @length(text)
}
```

A block without a `lift` has no value at all, so an `if` used as a value refuses it (`E1003`).

`lift` terminates the block (code after `lift` is unreachable). It scopes to the immediately enclosing block `{ }`.

`return` always exits the enclosing function. `lift` always provides a value to the enclosing expression. `break` and `continue` always target the innermost enclosing loop.

<!-- given
function foo() returns int | nothing { return nothing }
-->
```doxa
function example() returns int {
    var x is foo() as int else {
        @print("error\n")
        lift 0               # x gets 0, execution continues after the as expression
    }

    var y is foo() as int else {
        @print("fatal\n")
        return -1            # function exits, y is never assigned
    }
    return x + y
}
```

When `as` or `if` is used in assignment, block branches must either `lift` a value or diverge via `return`/`break`/`continue`. A block that falls through without `lift` produces `nothing`, which is a compile error when a value is expected. A branch that is a bare control statement counts as diverging here too, since it is the same block written without braces.

`match` arms are not affected — implicit last-expression returns are preserved in match blocks.

### if vs as

In Doxa, if and as both use the then / else pattern, but they invert the emphasis:

| Keyword | Requires | Optional | Implied meaning                                 |
| ------- | -------- | -------- | ----------------------------------------------- |
| if      | then     | else     | If success then do x, failure branch optional   |
| as      | else     | then     | As a type or else do x, success branch optional |

`if` is a keyword which implicitly requires a success condition, `as` implicity requires a fail condition, but both use then/else blocks in the same way.

Examples

```doxa
function show(x :: int, value :: int | string) {
    # if: driven by a condition
    if x > 10 then @print("big\n") else @print("small\n")

    # as: driven by a type
    const n is value as int else 0              # if not an int, 0
    const flag is value as int then 20 else 0   # if an int, 20, else 0
    @print("{n} {flag}\n")
}
```

### match (values and union types)

Use match to branch on:

- **Concrete values**: numbers, strings, enum variants (`.Red`, `.Green`, ...)
- **Union type arms**: `int`, `float`, `string`, `byte`, `tetra`, `nothing`, or custom types
- **Struct subjects**: the struct's name as a type test, optionally with a `{ field }` pattern to bind its fields

Arm syntax and delimiters:

- **Pattern arms**: `pattern then BODY`
- **Else arm**: `else BODY` (no then)
- **Body**: an expression or a block `{ ... }`
- Arms are separated by a comma or a line break

Match on union types:

```doxa
function kind(value :: int | float) returns string {
    return match value {
        int then "integer",
        float then "float",
    }
}
```

Match on enums and values:

```doxa
enum Color { Red, Green, Blue }

const color is Color.Red
var msg1 is match color {
    .Red then "It's red",
    .Blue then "It's blue",
    else "It's something else"
}

const x is 5
var msg2 is match x {
    0 then "It's zero",
    5 then "It's five",
    else "It's something else"
}

const s is "big"
var msg3 is match s {
    "big" then "It's big",
    "small" then "It's small",
    else "It's something else"
}
```

Match on structs:

```doxa
struct FileError { public path :: string }

var e :: FileError is $FileError { path is "a.txt" }

match e {
    FileError then @print("it failed\n"),          # type test: the subject is that struct
}

match e {
    FileError { path } then @print(path + "\n"),   # binds a copy of each named field for the body
    else @print("unreachable\n"),
}
```

The test is decided at compile time: a pattern naming a *different* struct never
matches, so that arm is skipped and control falls to the next arm (or `else`).
A subject that is not a struct cannot be tested this way — narrow it with `as`
first.

Any arm the subject can never select is skipped the same way, with a warning
(`W2010`): a type its union has no member for, or another enum's variant. A
name that is no type is an error (`E2025`), and so is a literal of a kind the
subject never holds (`E1003`).

Block arms in match:

<!-- given
enum Color { Red, Green, Blue }
const color is Color.Red
-->
```doxa
var msg is match color {
    # a semicolon stands for a line break
    .Red then { @print("stop\n"); "red" },
    .Green then { @print("go\n"); "green" },
    else { @print("caution\n"); "yellowish" }
}
```

Notes:

- **Narrowing**: a single-pattern arm narrows the subject to the member that arm selected, so its fields, arithmetic and later casts read as that member — the same contract `as` gives its branches. The subject may be a variable or a struct field (`match h.val { int then h.val + 1, … }`). An `else` arm narrows nothing (any member may have arrived) and an arm listing several patterns is not narrowed (any of them could have selected it).
- **Exhaustiveness**: A match on an enum or a group covers every variant or member, or ends in `else` (E1033). A match on a union whose value is used covers every member or ends in `else`, since an uncovered member would leave it without a value; as a statement, it may cover only the members it needs.
- **Result type**: All arms must produce a compatible result type. For block arms, the last expression is the arm's value. An arm that leaves (`return`, `break`, `continue`, `@panic`) has no value and adds nothing to the match's type.

### When a narrowed value changes

An `as` branch or a `match` arm narrows the variable or field itself, not a copy
of it, so a call or a store in the branch may still change it. A change that
keeps the member is read as usual. After one that puts another member there, the
next read of the narrowed name stops the program with a
[fault](methods.md#runtime-faults); it never reads the new value as the old type.

```doxa
function rename(^x :: int | string) {
    x is "none"
}

entry function main() {
    var id :: int | string is 5
    match id {
        int then {
            const before is id
            rename(^id)
            @print("{before}\n")   # 5: a copy, taken before the change
            @print("{id}\n")       # ✗ faults: Narrowed value changed: it no longer holds int
        },
        string then @print("{id}\n"),
    }
}
```

To go on using the value, copy it before the change, as `before` does, or narrow
the variable again after it.

### defer

`defer` runs a statement, or a block, when the block it is written in ends:
at its `}`, or at a `return`, `break` or `continue` that leaves it. Several run
last first.

```doxa
function work(n :: int) returns int {
    defer @print("closed\n")
    defer { @print("flushed\n") }
    if n > 1 then {
        defer @print("checked\n")
        @print("big\n")
    }
    return n * 2
}

@print("{work(2)}\n")
```

<!-- prints -->
```text
big
checked
flushed
closed
4
```

In a loop's body it runs at the end of every iteration. At the top level of the
entry file it runs after the `entry` function returns.

### Quick reference

- **if**: then required else optional. Inline expressions, blocks with `lift`, or a bare `return`/`break`/`continue`.
- **as**: else required then optional. Type narrowing in both branches. Blocks use `lift` or diverge; a bare control statement is shorthand for a diverging block.
- **match**: pattern then BODY else BODY. Block arms use implicit last expression.
- **lift**: provides a value from a block, terminates the block. Scopes to the immediately enclosing `{ }`.
