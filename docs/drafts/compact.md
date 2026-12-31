# Giving memory back with `@compact`

**Draft for review.** Nothing here is implemented. Written 2026-12-31.

`@compact(x)` copies the value a long-lived variable holds into fresh memory
and frees everything the variable held before:

```doxa
var state is State.new()

while running() {
    step(^state)
    if idle() then @compact(state)   # frees what state no longer holds
}
```

## The problem

Replacing a string, an array or a struct inside a union leaves the old one in
its arena until the arena is reclaimed
([memory.md](../memory.md#native-runtime-model)). For a global, that is when
the program ends. For a variable outside a loop, it is when the block around
the loop ends. The program is safe, but it grows.

A global holding 1,000 items was changed for 2,000 rounds. Each round replaced
a title, one item's name and its tags, and every hundredth round an array of
1,000 numbers. The value stayed about the same size. What the global retained
went from 426 KB to 1,073 KB, and would keep rising.

A program can avoid this by hand today. Swen, a desktop written in Doxa, does:

- **It keeps no strings or structs in long-lived storage.** Its scene is
  parallel arrays of numbers and one pool of bytes, written in place.
- **It moves the scene to shrink it.** The live nodes are copied to a second
  scene, the function that owns the first returns, and the next call copies them
  back. The second scene outlives them all, so it stays as large as the most it
  ever held.

That is a copying collector written by hand. In Doxa the language can do the
copying part simply: plain stores copy, so a value is a tree with one owner.
Collecting it is one deep copy, with no marking, no forwarding pointers and no
other references to update.

## The rule

> Deleting every `@compact` from a program does not change the values it
> computes.

Only its memory use and its timing change. Everything below follows from this:

- What the language calls a **copy** must keep its value after a `@compact`. If
  the compiler had shared the memory to save work, it has to copy instead.
- What the language calls **the variable itself** (a `^` loan, `this`) cannot be
  kept valid, so a `@compact` while one is in use is an error.

So a program is never rejected because of a copy the compiler chose to skip.

## Using it

- `@compact(name)` is a statement. It takes the bare name, like `@clear`, and
  returns `nothing`.
- `name` is a `var`: a global, or a local of the function that contains the
  `@compact`. Any function may compact a global that it can name.
- Its type holds something in an arena: a string, an array without a length, a
  union with such a member, or a struct or fixed array that holds one of these.
- It frees what the value no longer reaches. An array comes out at its exact
  length, with no spare room.
- It does not find entries that the program no longer wants but still holds, such
  as unused slots in a table. The program removes those first.

## What is rejected

| Case | Why | Error |
| --- | --- | --- |
| `@compact(LIMIT)`, a `const` | It never changes, so it leaves nothing behind | `E6018`, as for `@clear` |
| `@compact(state.items)`, or any other expression | Memory belongs to a variable, not to its parts | new, `E3008` |
| A `^` parameter, a by-value parameter, `this`, or a name an `each`, an `as` or a `match` gives | The function does not own the variable, or the name is not one | `E3008` |
| A type with nothing in an arena, such as `int` | There is nothing to free | `E3008` |
| Inside `each n in ^state.items`, directly or through a call | `n` is the element itself | `E3006`, as for any change |
| `f(^state)`, where `f` or a function it calls compacts the global `state` | The loan is the variable | `E3006`, as for any change |
| While a method runs on the variable, or on anything inside it | `this` is its receiver in place | `E3008` |
| Inside `const leaf is state.u as Leaf then { … }` | In the branch, `leaf` is the subject itself | `E3008` |
| In the condition of an `exists` or `forall` over part of it, through a call | The bound name is the element itself | `E3008` |

```doxa
var state is $State { title is "", items is [] }

function tidy() { @compact(state) }

struct State {
    public title :: string,
    public items :: Item[],

    public method refresh() {
        tidy()               # ✗ E3008: `this` may be `state`
    }
}

function rename(^s :: State) {
    tidy()                   # ✗ E3006 where a caller passes ^state
    s.title is "renamed"
}

entry function main() {
    each item in ^state.items {
        tidy()               # ✗ E3006: the loop borrows state.items
        item.count += 1
    }
    state.refresh()
    rename(^state)
}
```

The method rule applies only where a call can really reach it. `refresh` is an
error because `state.refresh()` is called somewhere. A program that only calls it
on other variables compiles.

**This decides how a program is laid out.** If the whole program runs inside
`app.run()`, with `app` a global, nothing below `run` can compact `app`. Keep the
state that grows in a variable of its own, or start from a function.

**A local is simpler.** Only its own function can compact it, and a function
that is running its own `@compact` has no call in progress that was lent the
local. Only the loop, branch and condition cases above can apply.

## What is copied

These compile. The compiler makes a copy that it would otherwise skip, and
`--emit-memory` lists it under "Copies kept".

| Case | Today | With `@compact(state)` in the program |
| --- | --- | --- |
| `const t is state.title`, or storing it in another variable, field or array, or returning it | Shares the bytes | Copies the string |
| `log(state.title)` | Never copied | Copied if `log` may compact `state` |
| `total(state.items)` | Copied if `total` may change `state` | The same: a compaction counts as a change |
| `each item in state.items { … }` | Reads the array in place | The array is copied first if the body may compact `state` |
| `match state { State { items } then … }` | Bound uncopied if nothing can tell | Copied if the arm may compact `state` |
| `"{state.title} {next()}"` | Holds the string while `next` runs | Copied if `next` may compact `state` |

Strings are the costly part of this design. Today their bytes are written once
and a global's are never freed, so every reader can share them. For a
variable that is compacted, that ends.

The first row copies whether or not a `@compact` can happen while `t` is in
use. That is deliberate: it gives one rule that is easy to check (next section).
Skipping the copy where no `@compact` can be reached is a later improvement.

A program with no `@compact` compiles exactly as it does now. Variables that are
never compacted also keep today's rules.

## How it works

### An arena per compacted variable

A variable that some `@compact` names gets an arena of its own, opened where the
variable is declared. For a global it is a child of the root arena, and for a
local a child of its block's. Every store into the variable goes there, as
stores into a global go to the root arena today.

### The operation

1. Set the arena's buffers aside, large arrays included.
2. Deep-copy the value into the same arena, now empty.
3. Point the variable at the copy, and free the old buffers.

The arena keeps its identity, so handles to it stay valid, including the one each
array and struct records. `scope_arena.zig` already does the first step for
memcheck (`bury`). Because the arena is not closed and reopened, a `@compact`
may run while scopes opened later are still open.

### The invariant

> Nothing outside a compacted variable's arena points into it, except a value
> that lowering is holding.

The arena passes already copy a value stored somewhere that outlives its arena.
For this arena, they treat every destination but the arena itself that way. A
plain binding must copy too: `const t is state.title` stores nothing today, and
`t` is the same pointer. What remains is values in use, checked in two places:

- **Within a function,** `verify.zig` rejects any use of a value read from the
  arena before the `@compact`, as it does for values from before a
  `scope.reset`. The new part is that the arena need not be the innermost one
  open. A mistake in lowering then stops the compiler and never reaches a
  program.
- **Across calls,** `changes.zig` records a `@compact` as a change of the whole
  variable and settles which functions may make one. The `E3006` cases follow
  with no new analysis. The `this` cases extend the walk `settleTaken` does to
  find which receivers may be running, which today follows only those inside an
  array.

The compiler sees every call that matters. A function cannot be used as a value
(`E5017`), and Zig code cannot call back into Doxa.

### Zig

An array or string passed to Zig is lent for that call only
([Trust](../zig.md#trust)). Zig code that keeps the pointer is already wrong.
A `@compact` makes that more likely to show.

## Cost

A `@compact` pauses the program to copy everything the variable still holds,
however little there is to free. While it runs, both copies exist.

One deep copy, in an optimised build on one x86-64 Linux machine (best of 7
runs):

| Value | Time |
| --- | --- |
| A struct of 16 arrays of 100,000 numbers (12.8 MB) | 6.2 ms |
| 100,000 structs, each with a string and an array of two strings | 21 ms |

These time a function that copies its argument with `var c is s`, which does the
same copying. They include getting fresh pages from the system and giving them
back, which is more than half of the time: a copy into memory already in hand
takes 2.5 ms and 9.7 ms.

- **Not in every iteration.** Compacting once the variable has doubled since the
  last time keeps the total cost in proportion to what the program allocates.
- **Arrays grow again.** Each comes out full, so the next `@push` onto each one
  moves it to a bigger buffer.

## What it would change in Swen

- **A move would no longer go through `kept`.** The live nodes would go to a new
  scene, that scene would be stored over the old one, and `@compact(scene)` would
  free the rest. The function would not have to return. This takes an extra copy
  of the live nodes, at the time per copy above.
- **`kept` would stay,** since it carries app windows across a reload.
  `@compact(kept)` after `runDocument` returns would let it shrink.
- **The scene could hold strings and structs.** Whether it should is a separate
  question, since the parallel arrays are also fast.
- **Dropping dead slots stays Swen's job.** Only Swen knows which are dead.

## Tests

- **The rule itself.** A flag that ignores every `@compact`. Each test runs both
  ways and must print the same.
- **Memcheck.** A `@compact` poisons the old buffers instead of freeing them, so
  any read of the old value faults.
- **Stress.** A test-only flag that compacts a chosen variable after every
  statement where it is allowed, run over the existing programs.
- **Each row of both tables,** directly and through two calls, for a global and,
  where it applies, for a local.
- **Memory.** The program in "The problem" with a `@compact` every hundred
  rounds must stop growing.

## Stages

1. **Locals.** The arena per variable, the runtime operation and the verifier's
   rule. Calls matter only for values held inside one expression.
2. **Globals.** The checks across calls, and copying strings passed to a function
   that may compact.
3. **Fewer copies.** Share a string again where no `@compact` can be reached
   while it is in use.
4. **Automatic compaction,** if wanted: the same checks, run at a store once the
   arena has doubled.

**Exit test for stage 2:** the test suite passes under the stress flag with
memcheck, and the generated code of every program without a `@compact` is
unchanged.

## Alternatives considered

- **Automatic from the start.** A pause could then come at any store, and every
  store would have to pass the checks above. The explicit form needs the same
  analysis and shows whether it holds up.
- **Freeing each value when it is replaced,** as Rust does. There would be no
  pause, but every value would need an allocation of its own that can be freed,
  which gives up the arena's cheap allocation. Every store would also become a
  point where nothing may still be reading the old value.
- **Tracing garbage collection.** It handles shared references, which Doxa does
  not have.
- **Accepting a `^` parameter.** The caller may have lent a field, or a variable
  without an arena of its own. It could be allowed where every caller lends a
  whole variable, but then a function's validity depends on its callers.
- **Rejecting a live string instead of copying it.** The error would be about
  sharing that the language says does not exist.

## Open questions

1. **How does a program know when to compact?** Suggested: a second builtin,
   `@held(x)`, for the bytes the variable's arena holds from the system. The
   runtime can already count this. Without it, a program that stores strings
   cannot tell how much it has left behind.
2. **Should arrays keep some spare room?** Swen's notes ask for an eighth, to
   avoid every array growing at once. Suggested: exact sizes first, then measure.
3. **Is a copy before a loop too quiet?** `each item in state.items` with a
   `@compact` in its body copies the whole array. A warning may be better than a
   line in a report.
4. **What of `async`?** Under the draft for `async`, a `@compact`
   would count as a change of the variable, so it would wait for the tasks that
   were lent it.
