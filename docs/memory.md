# Memory Management

Doxa's memory system uses arena-based scoping to provide automatic management that is consistent, predictable, and fast. Doxa does not use garbage collection. It relies on arena allocations tied to block scopes.

## Core Principles

### Every Block is a Lifetime Boundary

The fundamental rule is that **every `{` creates a lexical lifetime boundary and every `}` ends it.** The compiler may represent that boundary without creating a physical arena when the block contains only primitives, borrows, or other trivially managed values. When managed storage is required, the arena is entered and all memory allocated within that scope is freed in O(1) time.

<!-- given
struct Employee { public name :: string, public age :: int, }
-->
```doxa
function registerEmployee(name :: string, age :: int) returns Employee { # arena scope created for this function body
    return $Employee {name is name, age is age}
} # arena scope bulk-freed — returned value is copied (or constructed) into the caller's arena
```

Nothing can outlive its allocating scope. This means:

- Any value returned from a scope must be deep-copied into the parent scope's arena.
  The compiler satisfies this either by cloning after the fact or, for a value
  built directly in the `return`, by constructing it in the parent arena.
- There are no dangling pointers and no use-after-free.
- Memory is freed when its scope ends, not when its value is replaced. A scope
  that ends leaks nothing; storage that lives as long as the program, such as a
  global, keeps what it held before
  ([Retention](#seeing-where-memory-goes)).
- Deep copies are the cost of this guarantee; aliases are the escape hatch.

### Plain Stores Copy; Only `^` Shares

Two names never share an array or a struct unless the source says so. A
plain store of a value another binding holds (a variable, a field, an
element) copies it: `var b is a`, `x is a`, `return a`, `arr[i] is a`,
`o.f is a`, `@push(arr, a)`. A fresh value (a literal, a call's result) is
moved, with no copy. Sharing is written with `^`: a `^` parameter
(`f(^x)`) and an `each n in ^items` loop, whose body changes the elements
through `n`. A string's bytes are written once, so whether two names share
them is never observable: a string store shares, and a string variable still
grows in place ([strings.md](strings.md#values-and-variables)).

### Anonymous Block Cleanup

The easiest mental model: curly braces are where memory arenas are created and destroyed. Anonymous blocks are a tool for controlling memory lifetime within a function.

<!-- given
struct Employee { public name :: string, public id :: int, }
function loadEmployees() returns Employee[] { return [] }
-->
```doxa
function findEmployee(id :: int) returns Employee | nothing {
    var result :: Employee | nothing is nothing
    { # anonymous arena created
        const list is loadEmployees()              # large allocation
        each employee in list {
            if employee.id == id then result is employee   # copied out to the parent arena
        }
    } # arena bulk-freed — list is gone
    return result
}
```

Because the anonymous block is its own managed lifetime, the large list is freed immediately after `result` is extracted, rather than living until the function returns. Whatever leaves a block (a value stored to an outer variable, the block's own value, a `return`) is copied out before its arena is reclaimed, as it is out of a function. A block that allocates nothing opens no arena. `if`, `match` and `while` bodies written with braces are blocks too; a loop's body reuses its loop's arena, reset every iteration.

### Parameter Aliasing

Pointers don't play well with arena scoping — a pointer into a freed arena is a dangling pointer. Instead, Doxa uses **parameter aliasing** (`^`). When you declare a parameter with `^`, the function accesses the *caller's* variable directly. This is the mechanism for mutation without pointers.

```doxa
function incByReturn(value :: int) returns int {
    return value + 1   # caller gets a copy in its arena
}

function incByAlias(^value :: int) {
    value += 1          # caller's variable mutated in place, no allocation
}
```

Aliases can be chained — `levelOne(^x)` calls `levelTwo(^x)` — passing the alias reference through the call stack.

**Safety rules:**

- Only full variables can be aliased (no temporaries, fields, or array elements)
- Explicit opt-in at call site with `^`
- No variable is lent to two parameters of one call. One passed both by value and as `^` is copied for the by-value parameter first, if the callee changes it
- Exclusive during the call: nothing else may write the aliased variable, by a second loan or, for a global, by its own name (E3006). Reading it is allowed

## Native Runtime Model

The compiled backend implements the arena model directly. Each scope is an arena the program holds as a value (`src/runtime/scope_arena.zig`, a tree of `std.heap.ArenaAllocator` nodes), and every allocation names the arena it is made in — there is no implicit current scope. The compiler opens one arena per function body, per loop body and per block (`doxa_scope_enter(parent)`, reset each iteration with `doxa_scope_reset`, closed with `doxa_scope_exit`), and drops every arena nothing allocates in. One that only some paths allocate in is opened on those paths, just before it is first needed (`src/codegen/hir/register/sink.zig`), so the others do not pay for it. The program root scope (`doxa_scope_root`) is created once at the start of `doxa_program_main` and is never freed — the OS reclaims it at process exit. Exited scope nodes are not returned to the OS: they are rewound and kept on a bounded spare list (at most 64 nodes, each keeping at most 64 KiB of its buffers), so entering a scope does not cost a page allocation and the memory held for reuse stays bounded. An array buffer of 1 MiB or more (`--large-array-kib=`) is the exception to arena allocation: it gets pages of its own, still owned by its scope, which go back to the OS when the array outgrows them or the scope is reset or exits.

Loop bodies have two logical lifetimes: a loop scope for state that persists between iterations and a body scope for iteration-local values. The body arena is entered once, reset at each iteration boundary, and exited once when the loop ends. `continue` resets the body before continuing; `break` exits both scopes; `return` unwinds all active scopes after preparing any escaping result.

All heap values are allocated from the **current** scope arena:

| Value kind | Allocation path |
| --- | --- |
| Arrays | `doxa_array_new` → `doxa_scope_alloc` (header + data); an empty one has no data until its first element |
| Strings | `doxa_str_clone`, `doxa_str_concat`, `doxa_str_insert`, … |
| Structs | `doxa_scope_alloc` (contiguous `i64` field array); a small one nothing keeps is not allocated |

Because a value can only be reached while its allocating scope is on the stack, values that escape a scope are **rehomed into the destination scope**:

- **Copy or rehome on store.** A store of a value a binding already holds is a copy (a `clone` into the destination's arena), as the language requires. A fresh value is re-homed instead: kept where it is when its arena outlives the destination, copied when it could be destroyed first. The arena pass settles every re-home whose arenas are static; the rest check at runtime (`scope_arena.isEqualOrDescendant`).
    - **Globals** live in the program-root arena. Storing a new value into a global places it there. In-place mutations (`@push`, `arr[i] is x`, `n.field is …`) write through the existing root-owned object — they do not snapshot it.
    - **By-value parameters** a callee changes are copied on entry, so the caller's value is untouched. A change is any write through the parameter: a field or element store, an in-place intrinsic, `each … in ^p`, a method that writes its receiver, or lending it to a `^` parameter the callee writes through. A write through the name an `as` or a `match` arm gives the parameter is a write through the parameter. Rebinding the parameter (`p is other`) is not a change. A parameter the body only reads is not copied.
    - **Arguments a call changes another way** are copied by the call, so a parameter never shows a change made during the call. That takes two things: the callee, or a function it calls, writes a `^` argument, its receiver or a global array, struct or union, and the argument may be, hold or lie in what is written:

        <!-- given
        struct Scene { public items :: int[], }
        function fill(^s :: Scene, items :: int[]) { s.items is items }
        function record(items :: int[]) { @push(events, @length(items)) }
        var events is [1]
        var batch is [2]
        var scene is $Scene { items is [3] }
        -->
        ```doxa
        fill(^scene, batch)        # two variables: no copy
        fill(^scene, scene.items)  # copied, if fill changes scene
        record(events)             # copied, if record changes the global events
        ```

        Two names are one value only if both are under the same variable (paths that part at a field, as `s.a` and `s.b`, are not), or if one of them is a `^` parameter or `this` and some call in the program lends it the other: a global, or a value it lends twice. Where the compiler cannot follow a path, such as one an `if` chooses, it takes it to be what is written. The copy lives in the block the call is in. A by-value parameter passed on is a value of its own: a function that hands `batch` to another beside `^scene` copies nothing.
    - **Strings** have bytes that are written once, so a copy is observationally identical to keeping the original: the compiler decides every string store statically, with no runtime check. A string variable is a buffer, `(ptr, len, cap)`: an append writes only into its own spare room and moves to a bigger buffer in the variable's arena when full, leaving the old bytes for every value that still shows them. A by-value string parameter needs no copy on entry: its buffer starts with no spare room, so the callee's first append moves it into the callee's arena.

- **Small structs live in the frame.** A struct of up to eight scalar fields
  (`int`, `byte`, `float`, `tetra`, an enum) needs no arena when nothing keeps
  it: it lives in the function's stack frame, where its fields can be registers.
  A function that returns one returns the fields themselves, so the call
  allocates nothing, and passing one passes its address. A struct goes to an
  arena when an array, another struct, a union, a global or a variable lent as
  `^` holds it (`src/codegen/hir/register/frame.zig`).
- **Empty arrays nothing changes are constants.** `[]` allocates nothing when
  every function it is passed to only reads it: those of one element type share
  a header in the program's read-only data. An empty array that anything pushes
  onto, stores, returns or lends as `^` has a header of its own
  (`src/codegen/hir/register/empty.zig`).
- **Clone on return.** A function frees its body scope on `return`; a heap
  return value is placed in the caller's arena first. A struct or array
  literal written in the `return` is built there directly, with the literals
  nested in it, so the deep copy is folded into construction. That holds for a
  member of a union too, as in `return $Err { … }` from a function returning
  `int | Err`. The result of a call written in the `return` is also made there
  when the function allocates nothing else: a function that only passes a
  result on opens no scope and copies nothing. The compiler
  can also build a fresh `string[]` in the caller's arena when the function
  fills it locally and returns it on its only normal exit. It follows the
  inputs to string views through slices and local assignments. The HIR
  verifier checks that every store keeps the bytes alive for the caller.
  A split into views of an input string qualifies. A part backed by a
  local concatenation still requires a copy.
- **Placed on element and field store.** A heap value stored into an array or a struct is placed in the arena that container lives in (the `ArrayHeader.scope` field, or a struct's header), copied there or re-homed, which is what makes `^`-aliased containers safe — a value built in a callee is copied into the caller's container before the callee tears down. The store itself then keeps it as given. A literal stored this way is built in the container's arena to begin with. A fixed array has no header: where it lives is known at compile time (its owner's storage, or what holds it), and that arena is used. An unsized `const` array literal uses an arena-allocated array header, including for scalar elements. Converting a fixed array to `T[]` creates a fresh array header and copies the elements. Whole-array assignment copies into the target's own storage.
- **Structs are written over.** Storing a struct into an element, a field or a variable (`arr[i] is v`, `o.f is v`, `x is v`, also through a `^` parameter) writes its fields into the struct already there, and into the structs nested in it, so the store allocates no struct however long that storage lives. A union field keeps its cell the same way. No copy shows the write: a by-value argument is copied first when a later argument could write what it was read from, and a returned or block value is copied before a `defer` runs. `this` does show it: a method reaches its receiver in place.
- **`@pop` and `@remove` move.** The element taken out is handed over with no copy, since the array no longer holds it. The one exception is where a method may be running on that element, or on something inside it: `this` still reaches it, so the value taken out is a copy. That is decided at compile time, through any number of calls.
- **What a field held is not reused.** Storing a newly built string, an array, or a struct inside a union leaves the old one's memory in the arena until the arena is reclaimed. In storage that lives as long as the program, such as a global, each such store adds to it.

Structs and arrays are cloned recursively: string fields and array fields are re-cloned into the destination arena, so a deep copy is genuinely independent of the source.
On 64-bit targets a deep clone of a string array allocates the combined
payload once. Even overlapping source slices get separate byte ranges in
the copy. Empty strings have a null pointer and a length of zero.

### Tuning large arrays

`--large-array-kib=<n>` sets the size, in KiB, at which an array's buffer gets
pages of its own (default 1024, from 1 to 1048576). A build script sets it with
`Executable.large_array_kib` ([std.build](stdlib.md)):

- **Lower** suits a program that grows many mid-sized arrays that live
  together: each old buffer is freed at once instead of staying in the arena.
- **Higher** suits a loop that builds a big array every iteration: under the
  size, each iteration reuses the arena's memory instead of taking fresh pages.

## Seeing where memory goes

`--emit-memory` writes the compiler's own account of a program's memory beside
the binary, and `doxa report` prints it:

```sh
doxa run app.doxa --emit-memory
doxa report app
```

- **Allocations:** every allocation site, its type, the arena it lands in (a
  function's, a loop's, a block's, the caller's, a `^` argument's, the root),
  and when that arena is reclaimed, with the line of each explicit `return`
  that closes it.
- **Structs in frames:** each small struct made or copied in a function's stack
  frame, which allocates nothing.
- **Copies kept:** each copy the compiler placed, a `clone` it decided
  statically or a `rehome` it left to a runtime check, with what the copy is
  for (returned, stored to a longer-lived variable, carried out of a loop, …).
- **Copies removed:** copies the compiler proved unnecessary, because the
  value already lives where it is going or nothing used it.
- **Arenas dropped:** arenas nothing allocates in, and `@caller` parameters a
  function never needs, which the compiler removed.
- **Retention:** what a loop makes every iteration that no iteration
  reclaims: a value kept by a global (the root arena grows by it every
  iteration, until the program ends), one carried across iterations in a
  variable outside the loop (it stays until the function returns; a block
  around the loop and that variable reclaims it at the block's `}`), or one
  that lands in an enclosing loop's arena. Built and run with
  `--instrument=memtrace` too, each row also says what it allocated in that
  run.

The rows come from the decisions the compiler made, so they always match the
program it built. The flag changes nothing in the program itself.

`--instrument=memtrace` measures the same sites while the program runs, and
`doxa report` adds four tables:

- **Allocations by site:** the bytes each site asked for, how many
  allocations that took (a deep copy counts its nested ones to the copy's
  site), and the most the site held at once.
- **Arenas:** for each place that opens an arena, how many it opened and reset,
  the most one of them took from the system, and the bytes released when they
  were reclaimed, plus what the root arena holds at exit (what globals retain).
- **Root growth by site:** the bytes each site put into the root arena,
  which is never reclaimed: which code grew what globals retain.
- **Runtime-checked copies:** for each `rehome` of an array or struct, how
  often it copied and how often the value already lived where it was going.

A traced binary runs slower and is a diagnostic build: never time it. Without
the flag nothing is counted and the program is unchanged.

### Checking memory

`--instrument=memcheck` finds a use of memory after its arena reclaimed it.
The compiler proves that no Doxa value is used that late, but it cannot see
into a [Zig function](zig.md#ownership-and-lifetime): one that keeps a slice
it was only lent reads whatever is there next.

```bash
doxa run app.doxa --instrument=memcheck
```

The program ends at the first such use, and says where the memory was used,
where it was allocated, and what reclaimed it:

```text
Zig code used memory its arena reclaimed at app.doxa:8:19
  allocated at app.doxa:3:19
  reclaimed at app.doxa:2:10, when the function or block it belonged to ended
  A Zig function may use what it is given only until it returns. Copy what it keeps.
```

The first line gives the Doxa call that the Zig code was running in. That fault
exits with status 1. When the use is in the program itself or in the standard
library, the fault is `Use of memory its arena reclaimed`: a bug in Doxa, which
exits with status 2.

`doxa report app.doxa` shows the result afterwards, with how much was checked,
and `doxa report app.doxa --json` gives it to a script or an AI agent under
`profile.memcheck`. `passed` is the answer. When it is false, `fault` has
`used_at`, `allocated_at` and `reclaimed_at` as `file:line:column`, and
`advice`, which says what to do.

A run checks only what it executes, and it can miss a use in these ways:

- Reclaimed memory is set aside, not reused, up to 1 GiB of addresses (they
  hold no memory) or 30,000 buffers. Past that the oldest are let go, and a use
  of one is not caught. The report says how many were (`forgotten`).
- Zig code that hands reclaimed memory straight to the system, in a file write
  for example, gets the system's bad-address error in place of the fault.
- Memory from Zig's own allocators is not checked.

Combine it with the other members (`--instrument=memcheck,memtrace`). It is a
diagnostic build too: never time it.

It also checks that Zig functions leave the strings and arrays they are passed
as they were ([Trust](zig.md#trust)). One that changed them is reported the same
way, with status 1.

## Performance Characteristics

### Advantages
- **Fast allocation:** Arena allocation is bump-pointer, extremely efficient
- **Bulk deallocation:** Scopes clean up in O(1) by rewinding their arena; the node and up to 64 KiB of its buffers are kept for the next scope
- **Cache-friendly:** Related data allocated contiguously within the arena
- **No GC pauses:** Deterministic cleanup timing, scope-exit bounded
- **Memory safe:** No dangling pointers, no use-after-free

### Trade-offs
- **Memory usage:** Arenas hold all memory until scope exit (no incremental free, except the old buffer of a large array that grows)
- **No heap compaction:** Memory fragmentation within arenas
- **Scope lifetime:** Objects can't outlive their allocating scope
- **Deep copy cost:** Return values are copied between scopes

### Known Trade-offs

| Issue | Rationale |
|-------|-----------|
| **Arena buffer accumulation on resize** — When an array grows, a buffer under 1 MiB is abandoned in the arena, so repeated resizes accumulate dead buffers. A larger one goes back to the OS at once. | The abandoned buffers of an array total less than 1 MiB, bulk-freed on scope exit. |
| **A described struct carries a two-word header** — its descriptor and its owning arena, just before its fields, as an array header carries its arena. A scalar-only struct that is never reflected and never crosses a container/union/signature boundary has no descriptor and no header, and is cloned with a typed word copy. | Needed for `@string(struct)`, descriptor-backed recursive cloning, and placing a field's string or box in the struct's own arena. 16 bytes per described struct, reclaimed with its arena; there is no global registry. |
| **Empty array literals require an element type** — `var x is []` is a compile error (E6019); the element type must come from an annotation (`var x :: int[] is []`) or surrounding context (`x is []`, `foo([])`, `return []`). | An unannotated empty literal has no element type to infer, so it would otherwise carry tag 255 and be treated as struct pointers by the runtime. |

## Edge Cases

### Cyclic References
Scope cleanup prevents cycles by design. A value's arena outlives all references to it.

### Dangling Pointers
Objects can't outlive their scope. There are no pointers in user code; aliases are scoped to the call.

### Memory Leaks
Scopes guarantee cleanup. A function's arena is freed when it returns, and a loop's at the end of every iteration. What grows is storage that outlives them: each array, built string or union's struct stored into a global leaves the one it replaced in memory until the program ends. `--emit-memory` and `--instrument=memtrace` show where.

### Large Allocations
Controlled through scope-based cleanup timing: a loop body's allocations are reclaimed every iteration, a block's at its `}`, and a helper function's when it returns.

### Analysis-Phase Scopes

During semantic analysis, a parallel scope tree is maintained by `MemoryManager` / `ScopeManager` (see `src/utils/memory.zig`). These analysis scopes track variable declarations, types, and aliasing for type-checking and name resolution. They are independent of the runtime arenas and are cleaned up after IR generation.

### Lexer-Lifetime Borrowing

The AST borrows lexer-owned buffers: string literal contents and the lexemes of tokens inside format-string placeholders (`{@string(x)}`) are slices into a `LexicalAnalyzer`'s buffers. A lexer must not be freed while the AST it produced is still alive. The main-file lexer is deliberately leaked into the analysis arena for this reason; module and placeholder lexers transfer ownership of their string buffers (`takeOwnershipOfStrings`) before deinit. The analysis arena reclaims everything at program end.
