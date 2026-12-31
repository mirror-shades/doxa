# Alias parameters

An alias parameter lets a function change its caller's variable, without
pointers or references. It is written with `^` twice, in the parameter and at
the call, so a call shows what it may change:

```doxa
function modify(^param :: int) {
    param += 1   # changes the caller's variable
}

var x is 0
modify(^x)       # x is now 1
```

## Rules

- **Only a parameter can be an alias.** `^` appears before a parameter of a
  function or method, and before the argument passed to it. The one other place
  it is written is the collection of an `each` loop ([below](#loops-each-n-in-path)).
  An alias cannot be stored or returned as one: storing or returning the
  parameter copies its value.
- **Only a whole variable can be lent.** An expression, a struct field or an
  array element cannot (E1025), nor can a `const` (E1015). Copy it into a `var`
  first.
- **A variable is lent once per call.** Passing it to two alias parameters of
  one call is an error (E3006), and so is passing what holds a method's receiver
  to the method: `game.absorb(^game)`.
- **A loan is the only way to change what it lends.** While a call holds `^g`, a
  global, the callee may read `g` by its own name but not change it or lend it
  again, itself or through a function it calls (E3006).
- **A by-value argument never shows the callee's changes.** A variable passed
  both ways in one call is copied for the by-value parameter first, if the callee
  changes it. An argument that is another variable needs no copy:
  `fill(^scene, batch)` passes `batch` as it is, so nothing is gained by lending
  a value the callee only reads.
- **Arguments are evaluated left to right.**

```doxa
function swap(^a :: int, ^b :: int) {
    const old is a
    a is b
    b is old
}

var x is 1
var y is 2
const fixed is 5
swap(^x, ^y)       # x is 2, y is 1
swap(^x, ^x)       # ✗ E3006: one variable, lent twice
swap(^x, ^fixed)   # ✗ E1015: a const
```

<!-- given
function modify(^param :: int) {
    param += 1
}
-->
```doxa
struct Counter { public n :: int, }

var counter is $Counter { n is 1 }
modify(^counter.n)   # ✗ E1025: a field, not a variable
```

## Types

An alias argument lends its storage, so the callee may both read it and store
into it. Its type must therefore be exactly the parameter's (E1025): a narrower
variable could be handed a value it cannot hold, and a wider one could be read
as something it is not.

```doxa
function reset(^x :: int | string) {
    x is 0
}

var s :: string is "hi"
reset(^s)   # ✗ E1025: reset may store an int into a string
```

### Fixed arrays

A fixed array may be lent to a dynamic array parameter of the same element
type, so one function can work in place on fixed arrays of any length. The
callee works on a dynamic copy, and its elements are written back when the
call returns. The fixed array's length cannot change, so a callee that changes
it — `@push`, `@pop`, `@insert`, `@remove`, `@clear`, or storing an array of
another length, at any depth — faults when the call returns, and nothing is
written back. Two fixed lengths that differ are rejected at compile time.

```doxa
function double(^xs :: int[]) {
    for i while i < @length(xs) do i += 1 {
        xs[i] is xs[i] * 2
    }
}

function grow(^xs :: int[]) {
    @push(xs, 4)
}

function zero(^m :: int[3][2]) {
    m[0][0] is 0
}

var f :: int[3] is [1, 2, 3]
double(^f)   # f is [2, 4, 6]
grow(^f)     # ✗ faults: Lent fixed array changed length: expected 3, got 4

var g :: int[2][2] is [[1, 2], [3, 4]]
zero(^g)     # ✗ E1025: int[2][2] is not int[3][2]
```

### Unions that keep their member

The one exception is a union parameter that preserves its member: every store
into it goes through a narrowing of it to a single member (`as`, or a `match`
arm), so it only ever stores back the member it was found to hold. A narrowing
to a smaller union, such as the `else` of `x as int` on an `int | string |
float`, does not count. Such a parameter may be lent a variable of any one member
type, and the variable keeps its type.

```doxa
function exclaim(^x :: int | string) {
    match x {
        string then x is x + "!",
        int then x is x + 1,
    }
}

var s :: string is "hi"
exclaim(^s)   # s is "hi!"
```

This is what lets `std.methods.push`, `insert` and `clear` take any
collection.

Lending a union parameter on to another counts as storing through it: it
preserves its member only if the parameter it is lent to does. A call through
a `const` bound to a function is a call of that function, checked against its
body the same way ([syntax](syntax.md#another-name-for-a-function)).

## Loops: `each n in ^path`

A plain `each n in items` binds a copy of each element, as every plain store
does. Written on the collection, `^` lends it to the loop body, which then
changes the elements through `n`:

<!-- given
struct Player { public score :: int, }
struct Game { public players :: Player[], }
var game is $Game { players is [] }
-->
```doxa
each p in ^game.players {
    p.score is p.score + 1   # writes game.players[i]
}
```

- The collection is a path: a variable, or `this`, followed by struct fields
  (`^items`, `^game.players`, `^this.items`), and not rooted at a `const`
  (E1015). A call, an index, or a view is
  not one (E3005); bind it to a variable first.
- While the loop runs, the body may not write, resize, lend, or borrow again
  the path, anything that holds it, or anything under it (E3006). Calling a
  method that changes its receiver, directly or through another method, counts
  as writing all of what it is called on; one that only reads is fine. Changes go
  through `n`, which may itself be written, lent (`f(^n)`), or borrowed by an
  inner loop (`each c in ^n.cells`).
- A function the body calls may not change the path either, when it is a
  global's (E3006). It may read it, and change the global's other fields.
- `n` is the element, read afresh on every use, never a stale one.
- Storing or returning `n` copies it.

## Why

An alias lasts for one call and cannot escape it, so changing something in place
never leaves a reference to freed memory behind, and a reader sees every
possible change at the call that makes it.
