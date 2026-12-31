# Performance

What Doxa's execution model gives the compiler, what the compiler does with it
today, what is measured, and what is left to do.

## What the model gives the compiler

In C, allocation, aliasing and representation are visible to the program, so a
compiler can change little about them. In Doxa the compiler owns all three.

- **Allocation.** There is no `malloc` or `free`. A value belongs to the block
  that makes it and dies at that block's `}`.
- **Bulk reclamation.** Leaving a scope frees everything in it at once. Scopes
  nest, so there is no order of frees to respect.
- **No pointers.** A value is reached only through its name, an index or a
  field. A `^` parameter is an exclusive borrow, checked at compile time, so the
  compiler never has to guess whether two accesses overlap.
- **Static types everywhere**, including elements and fields. How a value is laid
  out is the compiler's choice, type by type.
- **Explicit copies.** A value that leaves its scope is copied to its destination,
  by a rule of the language ([memory](memory.md)). The compiler may skip a copy
  whenever it can prove no one would notice.
- **One compilation.** Every import, signature and type is known before any code
  is generated.
- **Safety is defined.** An index out of bounds is a fault in every mode
  ([runtime faults](methods.md#runtime-faults)), and so is overflow in `+`, `-`
  or `*` on an `int` or `byte`. No flag turns these checks off; `+%`, `-%` and
  `*%` wrap instead. A check is dropped only where the compiler proves it cannot
  fail.

## What the compiler does today

**Values**

- `int`, `float`, `byte`, `tetra` and enums travel in registers. A string is two
  words, a pointer and a length. Only union values carry a tag at run time.
- A fixed array of scalars is one flat buffer, on the stack when it is small. So
  is a fixed array of structs whose fields are all scalar.
- A struct of up to eight scalar fields that nothing keeps lives in its
  function's frame, with no arena (`src/codegen/hir/register/frame.zig`).
- Array elements are read and written inline, behind one bounds check. `@push`
  is inline too while the array has room. Alias metadata
  (`src/codegen/llvm/alias.zig`) lets LLVM keep an array's length and data
  pointer across a store.

**Arenas**

- A function that makes nothing in a scope of its own opens none.
- Otherwise an arena opens just before the first thing that needs it, on the
  paths that need it (`src/codegen/hir/register/sink.zig`). A check that builds a
  message only when it fails costs no scope when it passes. A path that allocates
  and then meets one that does not, before the scope closes, keeps the scope open
  for both; return from the path that allocates to avoid that.
- A literal that is returned or stored into a container is built in its
  destination's arena, not copied there. So is the result of a call that a
  function only passes on.
- `[]` passed to a function that only reads it is a constant
  (`src/codegen/hir/register/empty.zig`).

**Strings**

- A string's bytes are written once, so slices are views and appending is linear.
- A search for a two-byte literal, or for a one-byte one near the start, is
  inline; the one-byte search tests eight bytes at once. Other searches call the
  runtime's vector search.
- Appending one string is inline while the buffer has room, and its length can
  stay in a register: only a copy of the buffer is handed to the runtime.

**Arithmetic**

- Value ranges (`src/codegen/llvm/int_range.zig`, `ranges.zig`) follow loops and
  calls to simple functions. They remove overflow checks, bounds checks on fixed
  arrays, and the sign correction that floored `//` and `%` need over C's.
- A counter in a loop needs no overflow check when the loop's own limit bounds it
  (`counters.zig`). A loop that shortens a string each time round is bounded by
  the string's length.
- Where a counter's start is unknown, a small loop may be compiled twice, with one
  test before it to choose the copy without checks (`versioning.zig`).

## What is left

None of this needs a change to the language.

1. **Decide lifetimes at compile time.** Whether a value already outlives its
   destination is still partly a question the runtime answers, by comparing
   scopes. Strings, returned literals and passed-on results no longer ask it;
   other values are still copied on return. Two rules have to survive the change:
   a store to a global writes through the global's own object, and an element
   stored in an array moves to that array's arena, which keeps `^` safe.
2. **Store structs by value.** A struct that is kept, or that has a string, array,
   struct or union field, is a block of 8-byte words, usually behind a two-word
   header. A dynamic array of structs holds pointers to such blocks, so a field
   read is two loads and LLVM cannot vectorize over it.
3. **Show LLVM allocation and copying.** Growing an array, `@insert`, `@remove`,
   `@pop` and copying a value are calls into the runtime that LLVM cannot see
   into, and the array calls choose by a type tag the compiler already knows.
4. **Prove more indexes in bounds.** An index has usually been stored and loaded
   again, which the value ranges do not follow yet.
5. **Tail calls, and more inlining** of helpers specialized for a type.

## Measurements

> **There is no current table against C.** The last one, from September 2026,
> predates checked overflow, so it was removed; it is in this file's history. A
> new snapshot, taken on the beta's cutoff commit, will go here.

What the measurements since then show:

- **Checked overflow** cost most in tight integer loops when it came in, on
  2026-10-13: `arr` took 137% longer, `struct` 98%, `fib` 69%, `sieve` 24% and
  `call` 18%. `matrix`, `mb` and `vec` moved by about as much as they do between
  runs. Each figure compares the means of two ten-run suites. Work since then
  removes some of the checks, and its effect on those five is not measured yet.
- **String searches** on Linux x64 (Skylake), as medians of 71 interleaved
  samples: `strscan` took 0.897 ms to C's 0.949 ms, and `strsplit` 3.633 ms. (C's
  `strsplit` did more work then, so its time is not given.)
- **Counting over a shrinking string**, `strpop`, on the same machine: a median
  of 72.26 µs over 41 samples, to C's 72.00 µs. It took 1,797.96 µs before its
  loop was compiled twice.
- **Appending is linear.** `strbuildx10` does ten times `strbuild`'s appends in
  ten times its time. Tests cap the bytes a string loop may ask for
  (`max_bytes_asked` in `test/cases.zig`).

## Reproducing the measurements

```sh
doxa run test/benchmark/suite.doxa -- --runs 10 --write
```

Each workload has a C twin, and both print the same output. Doxa's side is
compiled with `--opt=2` and C's with `zig cc -O2 -mcpu=native
-ffp-contract=off -fomit-frame-pointer`, using the Zig bundled with Doxa. Both
target the host CPU, and both use LLVM's generic tuning; a difference in either
once skewed every ratio here.

The C twins of `strsplit` and `strfmt` changed on 2026-12-31, so their earlier
rows in `stats.csv` do not compare with later ones. `strsplit` in C used to
allocate and copy every part, where Doxa keeps views of the text. `strfmt` in C
used to format each line twice, and the float as an integer.

`--write` appends the run to `test/benchmark/stats.csv`; without it the suite only
prints. Each row names its commit (`-dirty` when tracked files differ), host and
optimization level, and whether every output matched C's. Older rows say
`unknown`. A failed compile or run stops the suite before anything is written.

Size the noise before trusting a difference. Timings of one unchanged build have
moved by 13 points against C between runs, so compare sets of runs, not single
ones:

```sh
doxa run scripts/noise.doxa -- --since <epoch>
```

It prints each workload's mean, range and largest step since a Unix time, skips
rows that did not match C, and warns when the rows come from more than one build. A
difference smaller than a workload's range is noise. Some string twins finish in
under a millisecond, so judge those by Doxa's own time, not the percentage.

To see what LLVM made of a program, `doxa compile … --emit-opt-ir` writes the
optimized IR to the cache directory.

## Build profiling

Run `doxa compile … --profile` or `doxa run … --profile` twice with the same options.
The report shows time, allocated bytes and peak memory for each phase, including one span per
module under each analysis stage. Bytes measure arena growth. Use `--profile-out=<path>` for JSON.

| Profile span | When it runs |
| --- | --- |
| `cc-compile` | Zig compiles the emitted LLVM IR into a project object. |
| `build-obj` | One Zig invocation to compile a project wrapper, a single standard-library wrapper or a batch of standard-library wrappers. |
| `runtime-build` | Zig compiles a missing shared runtime variant. Instrumentation and `--large-array-kib` can each select a new variant. |
| `link-cache` | Doxa checks whether it can reuse the previous link for this output path. |
| `link` and `split-debug` | Zig links the binary. On ELF targets Doxa then separates the debug information unless given `--strip`. |

Object keys include the toolchain, target, CPU, optimization settings and relevant source content.
For instance, the default project builds its build script in debug mode and its application in
speed mode, so their first builds need different runtime objects. A second project using the same
modes can reuse both. Zig also keeps its own global cache for libc and compiler support libraries.
Record which caches were warm when comparing build times.

### Standard-library batches

Doxa looks for an object covering the requested standard-library wrappers in any import order.
It can also reuse smaller batches whose members are all needed, and individual objects from
earlier builds. It compiles the remaining wrappers together, up to 12 per invocation. Each
wrapper is a separate Zig module, so its names, imports and source locations stay independent.
The runtime and each project's own Zig blocks compile separately.

For example, a first build using `io` and `process` creates one shared object. A second project
adding `time` can reuse that object and compile only `time`. A project using just `io` needs
a separate object to avoid linking unrelated exports. Once built, that object is shared too.

To measure a cold Doxa build, give it a fresh `DOXA_SHARED_CACHE_DIR` and a fresh
`--cache-dir`. For the next project, keep the shared directory and use a new project cache.
Keep the Zig global cache and optimization mode the same across trials. Compare the
`build-obj` count and total time in the JSON profile alongside elapsed wall time.

### Link reuse

The project cache holds one small link record per output path. Doxa checks the ordered link
command, object identities and checksums of the existing executable and any required `.debug` or
`.pdb` file. It relinks when given native library or framework options, a custom `ZIG_LIBC`,
`ZIG_LIB_DIR` or `SDKROOT`, or when compiling an Apple binary that may need a `.dSYM`.
Requested inspection outputs such as `--emit-asm` still run their own Zig commands.
