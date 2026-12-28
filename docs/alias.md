Alias Parameters (^)

Overview
Alias parameters allow a function to modify a caller’s variable directly, without general-purpose pointers or references. They are opt-in at both the function signature and call site, making mutations explicit and safe. Aliases are stack-bound, cannot escape their defining function, and cannot be taken from partial subfields or array elements.

Syntax
```
fn modify(^param :: int) {
param += 1 # Directly mutates caller's variable
}

var x = 0
modify(^x) # Caller opts-in to mutation
# x == 1
```
Core Rules

    Parameter-only — ^T may only appear in the parameters of a function or method, never in locals, returns, or stored types. The one other place `^` is written is the collection of an `each` loop (below).

    Lvalue-only — Only full `var` variables can be aliased: no temporaries, expressions, struct fields, or array elements. A `const` cannot be lent (E1015); copy it into a `var` first.

    Explicit call-site — Caller must pass ^var to grant mutation rights.

    No alias duplication — The same variable cannot be passed to more than one alias parameter in the same call.

    No lending the receiver — A method reaches its receiver in place, so what holds the receiver, or an element an `each` borrows from it, cannot also be passed to the method's alias parameters: `game.absorb(^game)` is an error (E3006).

    Alias + by-value mix — A variable passed aliased and by-value in the same call is copied for the by-value parameter first if the callee changes it, so the callee's changes never show through it. A by-value argument that is another variable needs no copy: `fill(^scene, batch)` passes `batch` as it is, so nothing is gained by lending a value the callee only reads.

    No escaping — Aliases cannot be returned, stored, or captured by closures.

    No async/threads — Aliases are banned in async functions and cannot be passed to concurrent tasks.

    Exclusive borrow — Aliases grant exclusive mutable access for the duration of the call no overlapping borrows allowed.

    Evaluation order — Arguments evaluate left-to-right, but banned alias patterns remain errors.

Example: Safe Swap

fn swap(^a :: int, ^b :: int) {
let tmp is a
a is b
b is tmp
}

var x is 1, y is 2
swap(^x, ^y)
# x == 2, y == 1

Example: Compile-time Error Cases

swap(^x, ^x) # ❌ same variable passed twice
modify(^(x + 1)) # ❌ temporaries not allowed
f(^obj.field) # ❌ partial object aliasing not allowed
g(^const_value) # ❌ a const cannot be changed (E1015)

Types
An alias argument lends its storage, so the callee may both read it and store
into it. Its type must therefore be exactly the parameter's (E1025): a narrower
variable could be handed a value it cannot hold, and a wider one could be read
as something it is not.

```
function reset(^x :: int | string) {
    x is 0
}

var s :: string is "hi"
reset(^s) # ❌ reset may store an int into a string
```

A fixed array may be lent to a dynamic array parameter of the same element
type, so one function can work in place on fixed arrays of any length. The
callee works on a dynamic copy, and its elements are written back when the
call returns. The fixed array's length cannot change, so a callee that changes
it — `@push`, `@pop`, `@insert`, `@remove`, `@clear`, or storing an array of
another length, at any depth — faults when the call returns, and nothing is
written back. Two fixed lengths that differ are rejected at compile time.

```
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
double(^f) # ✓ f is [2, 4, 6]
grow(^f) # ❌ Lent fixed array changed length at main.doxa:17:1: expected 3, got 4

var g :: int[2][2] is [[1, 2], [3, 4]]
zero(^g) # ❌ int[2][2] is not int[3][2] (E1025)
```

The one exception is a union parameter that preserves its member: every store
into it goes through a narrowing of it to a single member (`as`, or a `match`
arm), so it only ever stores back the member it was found to hold. A narrowing
to a smaller union, such as the `else` of `x as int` on an `int | string |
float`, does not count. Such a parameter may be lent a variable of any one member
type, and the variable keeps its type.

```
function exclaim(^x :: int | string) {
    match x {
        string then x is x + "!",
        int then x is x + 1,
    }
}

var s :: string is "hi"
exclaim(^s) # ✓ s is "hi!"
```

This is what lets `std.methods.push`, `insert` and `clear` take any
collection.

Lending a union parameter on to another counts as storing through it: it
preserves its member only if the parameter it is lent to does. A call through
a `const` bound to a function is a call of that function, checked against its
body the same way ([syntax](syntax.md#another-name-for-a-function)).

Loops: `each n in ^path`
A plain `each n in items` binds a copy of each element, as every plain store
does. Written on the collection, `^` lends it to the loop body, which then
changes the elements through `n`:

```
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
- `n` is the element, read afresh on every use: a change to the collection
  the check cannot see, such as a callee that empties a borrowed global,
  meets a bounds check, never a stale element.
- Storing or returning `n` copies it.

Design Intent
This model offers mutation semantics without full pointers, preserving deterministic lifetime and memory safety under stack-based allocation. By forcing explicit syntax and disallowing escaping or partial aliasing, it avoids common pitfalls of traditional references while retaining enough flexibility for in-place updates.
