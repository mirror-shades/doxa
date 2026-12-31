# Loops

A Doxa loop is built from up to three parts, each with its own keyword. A loop
with all three reads like C's `for (int x = 0; x < 10; x++)`:

```doxa
for x while x < 10 do x += 1 {
    @print("{x}\n")
}
```

Each part is optional, so any combination is a loop. They always come in C's
order: `for`, then `while`, then `do`.

## Loop Lifetimes

The loop state and body are separate logical scopes. Loop state persists for the
whole loop, while iteration-local bindings are recreated on each iteration.
When the body needs managed storage, its physical arena is entered once and
reset between iterations; it is not created and destroyed on every pass.

`continue` resets the body before continuing, `break` unwinds the body and loop
scopes, and `return` unwinds every active scope. A loop containing only
primitive values or borrows does not emit runtime arena operations at all.

## Core Loop Constructs

### For Loops

**Purpose**: A loop with an `int` of its own, which lasts from one iteration to
the next. It starts at 0 unless given a value (`for x is 5`).

<!-- given
function drawCard() returns int { return 6 }
-->
```doxa
for hand {
    hand += drawCard()
    if hand > 21 then {
        @print("bust\n")
        break
    }
    if hand > 17 then {
        @print("hold at {hand}\n")
        break
    }
}
```

### While Loops

**Purpose**: Condition-based loop that executes while a condition is true.

```text
while <condition> { ... }
```

<!-- given
var left is [3, 0, 5]
function hasNext() returns tetra { return @length(left) > 0 }
function next() returns int { return @remove(left, 0) }
-->
```doxa
# With early exit
while hasNext() {
    const item is next()
    if item == 0 then break
}
```

### Do Loops

**Purpose**: Step-focused loop that executes a step following each iteration. Following C traditions, steps always execute after each iteration of the loop body, before the next condition check.

```text
do <step> { ... }
```

<!-- given
import time from @std()
const deadline is time.unix()
-->
```doxa
var now is time.unix()
do now is time.unix() {
    if now > deadline then break
}
```

The step may be a block of its own, followed by the body on the same line:

```doxa
var n is 0
do { n += 1 } {
    if n > 3 then break
    @print("{n}\n")
}
```

With one block, `do { ... }` has no step: the block is the body.

## Infinite Loops

You can use `while true` or just `do` for infinite loops:

```text
while true { ... }
do { ... }
```

## Loop Combinations

### While Do Loop

```doxa
# Countdown from 10 to 1, then liftoff
var countdown is 10
while countdown > 0 do {
    countdown -= 1
} {
    @print("T-minus {countdown} seconds\n")
}
@print("Liftoff!\n")
```

### For Do Loop

<!-- given
function getReading() returns int { return 9 }
-->
```doxa
for reading do reading is getReading() {
    if reading > 7 then {
        @print("Warning: reading is too high!\n")
        break
    }
}
```

### For While Do Loop

```doxa
# Default initialization: process tasks until done
var tasks is ["Write report", "Submit assignment", "Attend meeting"]
for index while index < @length(tasks) do index += 1 {   # index starts at 0
    @print("Task: {tasks[index]}\n")
}

# Explicit initialization with complex do block
for i is 0 while i < @length(tasks) do {
    # Update: move to next task and log progress
    i += 1
    @print("Progress: {i} / {@length(tasks)}\n")
} {
    @print("Now doing: {tasks[i]}\n")
}
```

## Loop Table

| Loop | What it adds |
| --- | --- |
| `for x` | An `int` |
| `while y` | A condition |
| `do z` | A step |
| `for x while y` | An `int` and a condition |
| `for x do z` | An `int` and a step |
| `while y do z` | A condition and a step |
| `for x while y do z` | All three |

## Collection Iteration

### Each Loops

`each` provides syntactic sugar for iterating over collections:

<!-- given
var numbers is [10, 20]
-->
```doxa
each item in numbers { @print("{item}\n") }
each item at index in numbers { @print("{index}: {item}\n") }
each item in ^numbers { item += 1 }   # the body changes the elements
each n in 1 to 3 { @print("{n}\n") }   # a range, which builds no array
```

The second is this loop, except that the collection (or a range's end) is
evaluated once, before the first iteration:

<!-- given
var numbers is [10, 20]
-->
```doxa
for i while i < @length(numbers) do i += 1 {
    const item is numbers[i]
    const index is i
    @print("{index}: {item}\n")
}
```

**Each Loop Notes**:

- The `at` variable provides an immutable copy of the current index, which counts from 0 over a range too
- Nested loops create independent index copies
- Over a `string`, iteration is byte-by-byte — `@length` and indexing are byte-based (see [strings.md](strings.md)) — so each item is a one-byte `string`
- `item` is a copy of the element, as every plain store is: changing it leaves the collection alone, and over a range does not change which numbers follow.
- The copy costs nothing when nothing could tell it from the element: a loop that writes neither `item` nor the collection reads each element in place, whatever its size. The compiler decides this per loop, and copies where a write, a `^` loan or a call in the body may reach either. Writing another field of the same struct (`this.total += item.score` over `this.items`) does not count.
- `each n in ^neutrons { n.x_pos += 1 }` lends the collection to the body, so `n` is the element itself and writing it changes `neutrons`. The collection must be a variable or a field path, and the body may not otherwise write, resize or lend it; see [alias.md](alias.md).
- Without `^`, a body that resizes the collection changes how many iterations run: the length is read before each one.

## Control Flow

All loops support:

- **`break`**: Exit the loop immediately
- **`continue`**: Skip to next iteration

Continues will run any given `do` step before skipping to the next iteration of the loop.
