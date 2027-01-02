# Concurrency with `async`

**Draft for review.** Nothing here is implemented. `async`, `await` and
`abandon` are reserved words with no meaning yet. Written 2026-12-30. It is post-beta work: the
[beta plan](../../BETA_PLAN.md) treats Doxa as a language without threads.

`async` before a call starts the call as a task and carries on. The block it is
written in does not end until the task has, and using the task's result waits
for it:

```doxa
function summarize(text :: string) returns Summary {
    const words is async countWords(text)
    const links is async countLinks(text)              # both run at once
    return $Summary { words is words, links is links } # waits for each
}
```

Functions are not marked, and there is no future type and no callback. A
second keyword, `abandon`, stops tasks whose results are no longer wanted.

## The erasure rule

> Deleting every `async` and `abandon` from a program does not change the
> values it computes.

Every decision below follows from this rule. A programmer can read a concurrent
program as the serial one, the runtime may run any task on the spot when no
thread is free, and the test suite can compare the two versions.

The rule covers what the compiler can see. It does not cover:

- **The outside world.** I/O in different tasks happens in any order. If one
  task writes a file and another reads it, the reader needs a value from the
  writer or has to start after the writer's block. The compiler cannot see that
  two calls name one file.
- **Skipped work.** I/O in an abandoned task may happen, not happen, or stop
  partway.
- **Programs that fail to finish.** When two tasks would fault, either may be
  reported. A program that abandons a task that would fault or never return can
  finish where the serial one does not.

## Goals and non-goals

| In scope | Out of scope |
| --- | --- |
| Overlapping I/O calls | Tasks that outlive the block that started them |
| Parallel CPU work, including recursive splitting | Two tasks that answer each other |
| Tasks that feed later tasks | "Whichever finishes first" |
| Stopping work early | Shared mutable state, locks, atomics |
| | Tens of thousands of blocking calls at once |

Event loops keep working as they do now: `http.poll` returns events as input
from outside, handled in order.

## `async`

### What may be called with it

A call of a named function or method whose body the compiler has analyzed:

- as the whole initializer of a `const`: `const page is async fetch(url)`
- as an argument: `join(async left(), async right())`
- as a statement: `async saveLog(text)`

In argument position, all the arguments start, left to right, before the call
waits for any. `async` before a call through an unknown function value is an error:
nothing is known of what it changes.

### What waits

A `const` bound to an `async` call is **pending** until it is first used. Any use of
it waits: reading it, a field of it, passing, storing or returning it. The one
exception is an argument to another `async` call, which hands the wait to that
task:

```doxa
const page is async fetch(url)
const doc is async parse(page)   # starts now, and waits for page itself
```

Pending is a fact about a name, known at compile time. It is not part of the
type: `page` has the type `fetch` returns, and nothing pending can be put in an
array, a field or a global. The compiler places the join before the first use
on each path, so later uses cost nothing.

A task only ever waits for tasks started before it, or for its own. So waits
form no cycle, and tasks cannot deadlock on each other.

### Where a block ends

At its `}`, and at a `return`, `break`, `continue` or `lift` that leaves it, a
block:

1. computes the value it leaves with, which waits for what that value uses
2. waits for its remaining tasks
3. runs its `defer`s, last first
4. reclaims its arena

Tasks come before `defer`s because a `defer` may close something a task still
uses.

### Arguments

| Argument | Rule |
| --- | --- |
| By value | Lent to the task without a copy if the caller cannot change it before the task ends. Otherwise copied when the task starts. This is today's rule for a call, stretched over the task's life. |
| `string` | Never copied. Its bytes are written once. |
| `^x` | `x` is pending too: any use of it waits for the task. A second task lent `^x` starts after the first ends. |

`^` works on local variables only. Lending a global, or a `^` parameter that may
be one, is an error: another function could read it by its own name without
knowing to wait.

### Globals

- An `async` call may not write a global, itself or through what it calls.
- It may read one. Until the task ends, the caller may not write that global,
  itself or through what it calls.

Both are compile errors that name the global and the call path to it.

### Errors and faults

A failure is a value, so a failed task resolves to its `error.Err` like any
call. A fault or `@exit` in a task ends the program, as it does now.

## Loops: `each async`

A loop's body is a block, so tasks started in it are waited for on every
iteration. This loads one file at a time:

```doxa
each path in paths { async load(path) }
```

`each async` overlaps the iterations and waits at the end of the loop:

```doxa
function loadAll(paths :: string[]) returns string[] {
    var pages :: string[] is []
    each async path in paths {
        const page is load(path)
        page as string then @push(pages, page) else {}
    }
    return pages   # in the order of paths
}
```

- **Collecting.** The body may `@push` onto an array outside the loop. Each
  iteration pushes into a buffer of its own, and the buffers are joined in
  iteration order, so the result is the serial one.
- **Other outer variables** can be read but not written. The body may not read
  the array it pushes onto.
- **`continue`** is allowed. **`break`** and **`return`** are errors at first;
  see [open questions](#open-questions).
- The runtime decides how many iterations overlap.

## Streams

A task can hand over results before it ends, with no channel type. `each` over
a pending array takes elements as they arrive, instead of waiting for them all:

```doxa
var lines :: string[] is []
async readLines(path, ^lines)
each line in lines { handle(line) }
```

Without `async` the array fills first and the loop then runs, with the same
values in the same order.

This applies only when the callee does nothing to the parameter but `@push`
onto it, which the compiler checks. For any other callee, `each` waits for the
task first. The producer never waits for the consumer, and the whole array
stays in memory, so a stream must be finite and fit in memory.

Messages that flow backwards have no place in this model. Run serially, the
first of two tasks that answer each other would wait forever, so request and
reply between tasks breaks the erasure rule.

## `abandon`

`abandon` says that the results of named tasks will not be used:

```doxa
const user is async fetchUser(id)
const feed is async fetchFeed(id)
if not isAllowed(id) then {
    abandon user, feed
    return "denied"
}
```

- It asks each task to stop and does not wait. The block still waits for them
  where it ends, because they may be using its memory.
- Using an abandoned name afterwards is an error. So is abandoning a task that
  a later task depends on, unless that one is abandoned too.
- A task that was lent a `^` argument cannot be abandoned at first: the variable
  would be left half written.
- Abandoning a finished task does nothing.

### How a task stops

A stopping task behaves as if it returned at once from every function it is in.
It runs their `defer`s, which are not themselves interrupted, stops and waits
for its own tasks, and closes its arenas. It notices a request:

- **in I/O**, through Zig's `Future.cancel`, which interrupts blocking system
  calls. The Zig call then fails with `error.Canceled`. Doxa checks for a stop
  as soon as the call returns, so the program never sees the cancellation as an
  `error.Err` it might handle by retrying.
- **in computation**, at a check on each loop iteration.
- **after each call** that may itself have stopped.

These checks go only into functions reachable from a task the program abandons
somewhere. A program without `abandon` has none.

### Without the keyword

A task that does no I/O and changes nothing can be stopped unseen, so at an
early `return` the compiler may abandon it on its own. The keyword is for tasks
with effects, where stopping partway should be the author's decision.

### Timeouts

`abandon` does not decide when to give up. A timeout stays an argument of the
I/O call, as in `http.getWithTimeout`, where the result depends on the outside
world already.

## Implementation

### Analysis

| Need | Today |
| --- | --- |
| Globals a body changes, through its calls | Known. `effects.zig` leaves out string globals, but `changes.zig` counts every store |
| `^` parameters a body writes | Known, `effects.zig` |
| `^` parameters that may be a global | Known, `effects.zig` (`lent_globals`) |
| Globals a body **reads** | New |
| Whether a body only pushes onto a parameter | New |
| Whether a body reaches a `zig` block, and an unmarked one | New |
| By-value copies decided over a task's life | Extends the per-call decision in `effects.zig` |
| Pending names, and where each join goes | New |

### HIR and arenas

A function already receives the arena its heap result is made in (`@caller`).
Each task gets an arena of its own, opened under the block's, and passes that
one. The result is then made in place and stays valid until the block ends. A
value that leaves the block is copied out by the existing rules.

New operations start, join and stop a task. They cannot be written with
`scope.enter`: the verifier requires that scopes close innermost first and that
`@caller` is the innermost open arena, and task arenas satisfy neither. The
verifier would check instead that every path joins a block's tasks before the
block's arena is reset or closed, and that no value of a task is used before
its join.

Small structs are returned in registers and passed by frame address
(`frame.zig`). A task stores such a result in a slot in the caller's frame.
Lending a frame address is safe, since the frame outlives the block.

`each async` needs its body compiled as a function that takes the outer
variables it reads, because Doxa has no closures.

### `^` arguments that allocate

A task arena is not enough here. An array grows in the arena recorded in its
header, and a string in its variable's. Both belong to the caller, and arena
allocation takes no lock (`bump` in `scope_arena.zig` is deliberately not
atomic). So a task works on a private copy in its own arena, and the join moves
the result into the caller's. Scalars and small scalar structs need none of
this and can come first.

A stream also needs storage that can be read while it grows. An ordinary array
moves its buffer, so streamed arrays need chunks that stay put.

### Runtime

Zig's `io.async` fits the erasure rule: it may run the function immediately.
`Io.Threaded` does so once its limit of busy threads is reached. A target
without threads runs every task on the spot.

| Place | Problem | Change |
| --- | --- | --- |
| `scope_arena.zig` | The spare node list is an unlocked global | One list per thread |
| `scope_arena.zig`, `instrument.zig` | `memcheck` and `memtrace` lists and counters are global | Lock them, or keep them per thread and merge |
| `emit.zig` | Counters for `--instrument` assume one thread | Per thread, merged at the flush |
| `fault.zig` | Only the main thread reports a stack overflow as a fault | Record each thread's stack and set its guarantee as it starts |
| `io.zig` | `peek_output_active` is global, and output over 4 KiB takes several writes | Lock each print |

### How many tasks run at once

`Io.Threaded` allows one task fewer than the CPU count unless told otherwise.
The right number for computation, it is far too low for I/O, and worst on the
smallest machines: with one CPU nothing overlaps at all. Measured with Zig
alone on 4 cores, best of 5 for the computation:

| Limit | 64 waits of 50 ms | Recursive Fibonacci, coarse tasks | The same, fine tasks |
| --- | --- | --- | --- |
| 3 (the default) | 904 ms | 107 ms | 106 ms |
| 16 | 255 ms | 105 ms | 119 ms |
| 64 | 64 ms | 107 ms | 129 ms |
| 256 | 65 ms | 107 ms | 175 ms |
| No tasks | | 206 ms | |

So the runtime passes a fixed limit of 64, whatever the machine. It costs
computation little unless its tasks are tiny. If that matters in practice, the
compiler knows which tasks reach a `zig` block, and the others can have the CPU
count as their limit. Past the limit a task runs on the spot, so the number
changes only speed, never results.

### Inline Zig

The compiler cannot see what a `zig` block's own state does, and I/O is where
`async` matters most. So a block says whether tasks may call it:

```doxa
async zig File { ... }
async module Codec from "codec.zig"
```

**Unmarked, a block is never called from a task.** An `async` call that reaches
one is an error naming the block and the call path. The main flow of the program
may still call it, also while tasks run. Every block written before `async`
existed therefore keeps the guarantee it was written under: one thread, one
call at a time.

**Marked, its author promises three things:**

1. **Overlap.** Any of its functions may run at the same time as any other, or
   as itself.
2. **Independence.** What a call returns does not depend on calls other tasks
   make. Thread safety alone is not enough: `std.json`'s writer behind a lock
   would be thread-safe, and two tasks would still write into one document.
3. **No home thread.** Two calls may come from different threads, so nothing is
   kept in thread-local state from one call to the next. Scratch memory within
   a call may be `threadlocal`, since the wrapper copies the result before it
   returns.

It is a promise and not a check, as the rest of the
[Zig boundary](../zig.md#trust) is.

**Why the block and not the function.** The promise is about state, and a
block's functions share it. "`f` is safe" says nothing about `f` running beside
`g`. A module with both kinds splits into two blocks. That does separate them:
each block compiles to its own object, so even a `.zig` file both import has its
own variables in each. What blocks still share is the process: the
working directory, the environment, standard streams, and any C library.

**Why an unmarked block is not locked instead.** One lock around all unmarked
blocks would let any program compile. But a blocking read in one block would
stall the others, libraries that need the main thread would still break, and
state spread over several calls would mix without an error. An author whose
block only needs a lock can take one inside it and mark the block.

**Why it is not inferred.** A block with no variables can still reach some: Zig's
own `std` has global state, and C is opaque. The compiler could warn when a
marked block, or a file it imports, declares a `var` outside a function's
locals. That catches the likely mistake without claiming a proof.

A block that does I/O should use the runtime's `Io`, which the runtime can
export by pointer as `doxa_environ` exports the environment. A block that uses
another still works, but `abandon` cannot interrupt it and waits for the call
to end.

### `std`

| Module | Work before it can be marked |
| --- | --- |
| `time`, `random`, `host` | They use `Io.Threaded.global_single_threaded`, which supports neither concurrency nor cancellation. Use the runtime's `Io`. `time.sleep` also swallows cancellation (`catch return`). |
| `file` | The same, and its scratch arena is one static, reset by every call: a second task would free the first one's memory. Make it `threadlocal`. |
| `io` | The same `Io`, and one static reader for standard input. Split output, which can be marked, from input. |
| `methods` | None: its Zig only parses its argument. |
| `process` | Its private `Io` is single-threaded and set up on first use without a lock. It also has a static scratch arena. |
| `http` | It has an engine and a mutex, but assumes that one thread calls it ("Main-thread confinement"). Audit every `pub fn`. |
| `json` | The writer and the node table are static. Leave it unmarked until each document has state of its own. |
| `channel`, `wait`, `process.start` | What is connected, waited for and running is static, and so are the messages being read and written. Leave them unmarked. |
| `text`, `sort` | Nothing but scratch memory, which has to become `threadlocal`. Markable then. |

### Tools

- **LSP:** show where each join falls, since the source does not.
- **Reports:** list each task, its joins, the arguments copied for it, and any
  task joined immediately after it starts, which gains nothing.
- **Tests:** a flag that compiles `async` and `abandon` away. Running each
  concurrent test both ways and comparing the output tests the erasure rule.

## Stages

Each stage is useful by itself.

1. **Basic tasks.** `const x is async f()`, `async` arguments and statements,
   handing pending values to tasks. By-value arguments only. Doxa code, plus
   `file` and `http.get`. The runtime table above, and the serial flag.
2. **`each async`**, with ordered collection.
3. **`^` arguments**: scalars first, then values that allocate.
4. **`abandon`**: I/O first, then loops.
5. **Streams.**

Stage 1 must settle how a stopping task returns through its callers, even
though stage 4 builds it, because that affects how task functions are compiled.

**Exit test for stage 1:** a program that fetches several pages takes about as
long as the slowest, a recursive CPU benchmark speeds up with more cores, every
test prints the same with the serial flag, and programs without `async` run no
slower.

## Alternatives considered

- **Marked async functions and a future type.** This splits functions into two
  kinds and makes every caller choose. Waiting on use avoids both, at the price
  of hiding where a program waits. The LSP hint is there to repay that.
- **Channels.** They allow pipelines in both directions and long-lived tasks,
  but end the erasure rule and make deadlock possible. Streams cover the
  one-way case.
- **`await` as the keyword.** In most languages it means "stop here until this
  is done", the opposite of what this does.
- **Detached tasks.** They could use memory after its block ends, or would need
  everything copied.
- **Stopping without waiting.** An abandoned task could run on with copies of
  its arguments, which would make `abandon` instant. It would also leave work
  running that nothing owns.

Similar ideas elsewhere: Cilk (a parallel program whose serial version means
the same, and ordered reducers), Swift's `async let` (tasks bound to a scope,
though each use is marked), and Eiffel's SCOOP (waiting on use).

## Open questions

1. **Task stack size.** Doxa code can recurse deeply on the main thread. What
   does each task get?
2. **`break` and `return` in `each async`.** They could finish the earlier
   iterations and abandon the later ones, giving a parallel "find first" with
   the serial answer. But a later iteration may already have done I/O the serial
   loop never would. Allow them only in bodies without I/O?
3. **Discarded failures.** `async save(x)` drops an `error.Err` silently. Should
   that warn?
4. **`abandon` with no names**, meaning every task of the block, including those
   started as statements.
5. **Marking an imported file.** `async module` puts the promise with the
   importer, who may not have written the file. Should the file state it too?
