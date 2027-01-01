# Doxa Beta Plan

**Goal:** ship a beta compiler and toolchain that is reproducible, well-diagnosed,
documented, and honest about its supported surface.

**Feature-lock rule:** during beta preparation accept only correctness fixes,
diagnostics/UX, docs, tests, packaging, and release-blocking stdlib/LSP work.
New language features go to the post-beta list. Anything unfinished must be
finished or explicitly marked experimental/deferred and removed from beta
promises.

**Phases 0, 2 and 4 complete, Phases 1, 3 and 5 in progress** · Last updated 2026-12-30

- Verified cutoff: [`d67ef634a4de7e76d6e58553ab14f2dadd98f5bb`](https://github.com/mirror-shades/doxa/commit/d67ef634a4de7e76d6e58553ab14f2dadd98f5bb) (master, Zig 0.16.0).
- History after `39a577b0` was rewritten by 2026-12-24 to change commit emails.
  The contents did not change. Hashes here are the new ones. CI runs from before
  the rewrite show the old ones: the cutoff was `73956cf7`.
- [Beta support](docs/supported-surface.md) records the frozen scope. One change
  is approved and under way: `error.Err` replaces `std.zerr` before the stdlib
  freeze (Phase 3), which will need a new cutoff. PR #37 merged the replacement
  on 2026-12-24, and `std.zerr` was removed the same day.
- PR #31 covered defaults, function values, shared-cache races and inline
  Zig diagnostics. PR #32 added string search and returned-array lifetime
  regressions in `test/misc/memory/`.
- PRs #33 to #35 added `--large-array-kib` and made array and struct storage
  faster. PR #36, merged on 2026-12-24, batches stdlib Zig builds and reuses
  links.
- PR #38 hardened the language server and bounded the compiler's stack use
  (Phase 4). PR #39 made analysis decide each constant once and split the
  largest compiler files. It rejects some programs that compiled before: an
  overflow in an imported constant, or in one built from a fixed array's
  `@length`, is now `E1024`. Both merged on 2026-12-24.
- PR #54 writes a stored struct over the one it replaces, and makes a field a
  `match` arm destructures a copy. PR #55 made the last known signature changes
  before the stdlib freeze. Both merged on 2026-12-30.
- PRs #33 to #55 are all after the cutoff, so the next cutoff has to cover them.
- The release rehearsal, archive checksums and installed-project smoke
  tests remain Phase 1 work.

---

## Beta surface decisions

| Surface | Beta decision |
| --- | --- |
| Language | Freeze current scalar/composite types, arrays/storage kinds, structs/methods, unions, groups, alias parameters, loops/control flow, modules, inline Zig, stdlib (after the error migration below), LSP subset. No new features. |
| `std.tui` | **Experimental/deferred**: headless sessions under pipes only. A real terminal returns `error.Err` with `Kind.Unsupported`; POSIX/Windows terminal backends are post-beta. Do not advertise terminal UI as supported. |
| Uninitialized struct/group declarations | A struct defaults to its fields' defaults; a fixed array, or an array field written with a length, to that many defaulted elements; a union to its first type. Enums and groups, and anything whose default would hold one, are **rejected** with `E1030`. A struct whose default would hold itself is rejected with `E2034`. An array field written with a length is a fixed array, as a variable is: its elements may change, its length may not (`E6018`). (Changed 2026-12-18; was: reject every uninitialized struct.) |
| Discarded-value / unused-variable warnings | Unused variables, functions and parameters warn (`W2006`–`W2008`). Warnings for a value discarded in an `if`/`as` block, and for an `as` binding unused because both branches return, are **deferred** to post-beta. (Corrected 2026-12-21; the general unused warnings already existed.) |
| Inline Zig | Freeze the matrix documented in `docs/zig.md`; unsupported signatures/forms must produce located compile errors, never `NotImplemented`. |
| Stdlib errors | Replace `zerr.ZigError` with `error.Err` and remove `std.zerr` **before** freezing stdlib signatures. The fatal inline-Zig `!T` form is post-beta. (Changed 2026-12-20; was: freeze `std.zerr`.) |
| LSP | **Beta preview** with the documented capability subset; definition/references/rename/code actions/semantic tokens are post-beta. |
| Targets | Beta targets: Linux x64/arm64, macOS arm64/x64, Windows x64. WASI, big-endian, and `.dSYM` fault backtraces are deferred. |
| Performance | Correctness and usability only; performance work beyond preventing regressions is post-beta. |

---

## Phase 0 — Reconciliation baseline and freeze

- [x] Land the baseline compiler, LSP, array-storage, build, docs and test changes.
- [x] Record the verified cutoff and confirm regression coverage for B1–B9.
- [x] Publish the [supported beta matrix](docs/supported-surface.md) in the
      docs navigation, including language, inline Zig, library, LSP and targets.
- [x] Run clean-checkout verification on the cutoff commit:
  - [x] `zig fmt --check src test scripts std build.zig`
  - [x] `zig build`
  - [x] `zig build test`
  - [x] `zig build release -Doutput-dir=release-out` with vendored `external/` archives
- [x] Triage every remaining `TODO` / `FIXME` / `error.NotImplemented` / docs
      stub into **Beta blocker**, **Deferred**, or **Delete**; record the list
      in this file with file:line references. No unclassified entries remain.
      See [Phase 0 triage](#phase-0-triage).
- [x] Verify all five build and test jobs in
      [CI run 50428059800](https://github.com/mirror-shades/doxa/actions/runs/50428059800)
      at the cutoff. Linux x64 also passed the release build.

### Verification evidence

Each job checked out the cutoff and ran `zig build` and `zig build test`
with Zig 0.16.0. Each passed 474 run, 475 compile, 29 memcheck and 6
memtrace cases, plus the shared-cache regression. The Linux x64 job also
ran the formatting and release commands above. The release step builds all
five trees. Archive installation and smoke tests remain in Phase 1.

| Job | Unit passed | LSP passed | Suite tests passed |
| --- | ---: | ---: | ---: |
| [Linux x64](https://github.com/mirror-shades/doxa/actions/runs/50428059800/job/155594408607) | 246 | 4 | 76 |
| [Linux arm64](https://github.com/mirror-shades/doxa/actions/runs/50428059800/job/155594408579) | 246 | 4 | 76 |
| [macOS x64](https://github.com/mirror-shades/doxa/actions/runs/50428059800/job/155594408496) | 245 | 4 | 76 |
| [macOS arm64](https://github.com/mirror-shades/doxa/actions/runs/50428059800/job/155594408589) | 245 | 4 | 76 |
| [Windows x64](https://github.com/mirror-shades/doxa/actions/runs/50428059800/job/155594408318) | 245 | 6 | 74 |

All jobs reported zero failures. Platform skips cover the Linux overflow
walk, OS-specific URI conversions and POSIX signals. Every skipped case
ran on another target.

Local checks used a clean Linux x64 clone, isolated caches and Zig from
`external/`. Formatting, build, unit tests, Linux LSP tests and generated
reference checks passed. The duplicate local program suite and release
build were stopped after verifying the completed CI jobs. The support
page and guide corrections were checked separately with
`mkdocs build --strict` and a link check on the rendered support page.

### Phase 0 triage

Rechecked the 2026-12-16 inventory at the cutoff. In `src/` and `std/`,
17 TODOs remain (16 deferred and one stale), with no FIXMEs. All seven
`error.NotImplemented` returns are internal guards in
`src/inline_zig/compiler.zig` (lines 669, 718, 745, 781, 819, 839 and 858).
Each reports an internal error first. Phase 2A checks reachability on
malformed input beyond the known B6 cases.

**Beta blockers** (original locations, repros and current resolutions). B1–B8 cover
compiler behavior. B9 covers build reproducibility in Phase 1.

| # | Location | Problem | Repro / observed | Resolution |
| --- | --- | --- | --- | --- |
| B1 (fixed) | `src/codegen/hir/lower_control.zig:137` (struct default) | `var p :: P` for a struct type reaches HIR lowering | `[Internal] ... a Struct declaration without an initializer has no default value` then `E8001 internal compiler error` | Default fields recursively. Reject unavailable defaults with `E1030` and recursive defaults with `E2034` |
| B2 (fixed) | `src/codegen/hir/lower_control.zig:155` (group default) | `var g :: G` for a group boxes `nothing` into the group | `the register HIR failed verification ... boxes a Nothing as a type that has no such member` | Reject group defaults with `E1030`; delete the TODO |
| B3 (fixed) | semantic (no TODO marker) | A function used as a value is accepted | `var x is f` then `@print("{x}\n")` compiles and prints `<function>` | Reject with a located diagnostic. See `test/syntax/function_value_*_error.doxa` |
| B4 (fixed) | `src/inline_zig/compiler.zig`, `src/codegen/llvm/function/calls.zig` | Fallible float, byte, tetra and enum payloads failed in the emitter | Before: `[Internal] ... unsupported Float payload ... EmitFault`; a `DoxaEnum_` naming a struct panicked the compiler | Fixed 2026-12-18: all four cross. An enum that is also the error, and a `DoxaEnum_`/`DoxaError_` that names no enum, are refused (`E8002`) |
| B5 (fixed) | `src/parser/inline_zig.zig` | Refused signatures reported only `InlineZigNotValid` at the block | Before: no reason, and not where the problem was | Fixed 2026-12-18: each refusal is reported where it is, with its reason (`E7016`). Tests: `test/syntax/zig_*_error.doxa` |
| B6 (fixed) | `src/inline_zig/compiler.zig` | Native-bridge `NotImplemented` returns | Two forms did get past the parser: a `void` parameter and a nested `DoxaError_` | Fixed 2026-12-18: both are refused by the parser, and the bridge's fallbacks are `reportInternal` |
| B7 (fixed) | `src/codegen/hir/lower_expr.zig` | Unknown `@intrinsic` reaches lowering | Never did: the lexer rejects it (`E2001`, `unknown internal method`) | Fixed 2026-12-18: the fallback is `reportInternal`, with a test for the lexer's error |
| B8 (fixed) | `src/codegen/llvm/function/structs.zig` (fixed array elements) | Uninitialized fixed arrays zero-filled their elements | `var a :: P[2]` crashed on a dynamic-array or nested-struct field, and gave enums and groups invalid members | One default rule, built in HIR lowering (`defaultValue`) and copied into each element |
| B9 (fixed) | shared cache directory | Builds that share a cache race | Before: simultaneous builds failed with `E8001`, and `doxa run` of two programs with one file name (`a/main.doxa`, `b/main.doxa`) could run the other's code and exit 0 | Fixed 2026-12-18: artifacts are staged in a directory private to the build, shared sources are written whole, and a lock covers the files named after the program. Covered by `test/test_shared_cache.zig` |

**Regression coverage.** The run and compile pipelines exercise the fixtures
registered in `test/cases.zig`. B9 runs separately in `test/suites.zig`.

| Blockers | Representative checks |
| --- | --- |
| B1, B2, B8 | `struct_defaults.doxa`, `fixed_fields.doxa`, `uninitialized_group_error.doxa`, `uninitialized_fixed_enum_error.doxa`, `uninitialized_fixed_group_error.doxa`, `self_fixed_array_struct.doxa` |
| B3 | `function_value_*_error.doxa` expects `E5017` in declarations, calls, collections, conditions and printing |
| B4 | `inline_zig_fallible_scalars.doxa` checks success and failure for float, byte, tetra and enum. Invalid bindings and identical payload/error enums expect `E8002` |
| B5, B6 | 21 located `E7016` cases, including `zig_void_param_error.doxa` and `zig_nested_error_return_error.doxa` |
| B7 | `unknown_builtin_error.doxa` expects `E2001` at the unknown intrinsic |
| B9 | `test/test_shared_cache.zig` runs four different `main.doxa` programs concurrently against one empty cache and checks each output |

**Deferred**

| Location | Item | Why deferred |
| --- | --- | --- |
| `src/analysis/semantic/infer/cast.zig:78-79` | Discarded values in `if`/`as` blocks, and `as` bindings unused because both branches return | Beta decision table: these two warnings are post-beta |
| `src/analysis/semantic/infer/cast.zig:226` | Narrowing through `a.b.c` and `this.field` | The compiler rejects these reads. See [Unions](docs/unions.md) |
| `src/codegen/hir/lower/arrays.zig:64` | Flat struct literal built in the arena and then copied instead of written in place | Performance only. Done 2026-12-30 in PR #54 |
| `src/codegen/hir/lower/loops.zig:83`, `src/codegen/hir/lower/patterns.zig:98`, `src/analysis/semantic/type_ops.zig:180` | `exists x in <const array> where x == arg` lowers to a runtime loop and string `match` lowers to a sequential `doxa_str_eq` chain; `const_literal` arrays are still heap-allocated in `__doxa_init` instead of becoming a static table | Correct today; performance only. Post-beta: keep constant elements visible to lowering and emit a length-dispatched compare chain (or perfect-hash lookup) shared by `exists`, `match` and `if` chains |
| `std/tui/tui.zig:17, 66`, `std/tui/posix.zig:5`, `std/tui/windows.zig:6` | Terminal backends and kitty-keyboard cleanup | `std.tui` is experimental/headless in beta |
| `std/tui/text.zig:17` | Unicode-generated width tables and UAX #29 segmentation | Experimental module; rename "Phase 7" to a post-beta label so it is not read as a phase of this plan |
| `src/build/debug_info.zig:79`, `src/debug_split.zig:19` | Big-endian debug info | Big-endian is not a beta target |
| `std/io/io.doxa:82` | WASI stdin read | WASI is not a beta target |
| `src/inline_zig/compiler.zig:564` | Zig 0.16 `netReadWindows` lacks `STATUS_LOCAL_DISCONNECT` (B058) | Upstream Zig; revisit on the next Zig bump |
| `src/codegen/llvm/emit.zig:222`, `src/runtime/instrument.zig:75` | Per-thread instrumentation counters | The language has no threads; reword as a design note |
| `src/instrument/complexity.zig:161` | Allocation summary for inline-Zig calls | Instrumentation accuracy only; document in `docs/debugging.md` |
| `test/cases.zig:140` | Out-of-memory fault fixture | Needs deterministic allocation failure injection |
| `test/cases.zig:2794, 2804` | Secondary errors after duplicate methods or fields | Both invalid programs are rejected with `E1002`. Defer suppressing the extra diagnostic |
| `demo/compiler/lexer/source_manager.doxa:7` | Source hashing for the demo | Optional cache optimization outside the compiler |

**Delete** (stale markers or references; do with the Phase 5 hygiene pass):

| Location | Item | Action |
| --- | --- | --- |
| `src/runtime/print.zig:291` | "render Nothing with proper textual payload" | `nothing` is the documented rendering. Removed 2026-12-30 |
| References to `plan/*.md` in `src/`, `std/`, `test/`, `build.zig` and `docs/` | The `plan/` directory is not in the repo, and its files are outdated | Each comment now stands on its own or points at `docs/`. Done 2026-12-30 |
| `test/misc/group_equals_member.doxa:7` | Stale B015 comment about equal indexes | `test/misc/group_through_union.doxa` already checks distinct members with the same index. Removed 2026-12-30 |
| `plan.md` (repo root, ignored by `.gitignore`) | Historical array-storage notes that describe a superseded lowering | Keep the supported behavior in the array guide. The local file is outside the cutoff |

**Docs stubs:** none. Every section in `docs/` and `docs/getstarted/` has
content or subsections, and the `std.host` section that earlier drafts called
empty is filled in.

---

## Phase 1 — Build, CLI, and release reproducibility

Mostly verification of existing code; close gaps found in Phase 0.

- [x] Fresh clone builds and tests from `external/` archives with no hidden
      local `doxa/lib/zig` state. Passed on Linux x64, 2026-12-21, with empty
      Doxa, Zig and home caches. CI repeats it on every target.
- [x] Installed layout (`bin/`, `lib/std`, `lib/runtime`, `lib/zig`) works when
      moved outside the checkout. The archive smoke test in `release.yml` moves
      the install into a path with a space and rebuilds with the same project
      cache. Passed on all five targets, 2026-12-25
      ([run 51719348302](https://github.com/mirror-shades/doxa/actions/runs/51719348302)).
- [x] Isolate concurrent builds sharing a cache (B9, `test/test_shared_cache.zig`).
- [x] Verify module graph and artifact cache behavior outside the fresh-checkout
      path: cold and warm cache runs, moved stdlib, and the existing
      `test_module_graph.zig`, `test_artifact_cache.zig`, `test_shim_cache.zig`,
      and `test_native_cpu_cache.zig` suites pass with no hidden local state. Passed in the clean clone.
      A moved install and an edited stdlib were also checked by hand.
- [x] CLI contract matches [docs/cli.md](docs/cli.md):
  - [x] `doxa --version` prints the build version and exits 0.
  - [x] top-level `doxa --help` and `-h` exit 0 and match it
        (`test/test_cli.zig` checks the exit and that no error precedes the usage).
  - [x] `doxa init` validates arguments, handles existing/non-empty directories,
        rejects unsafe paths, and produces a buildable project. All four tests in
        `test/test_cli.zig` passed on Linux x86_64 with Zig 0.16.0 and
        `DOXA_TEST_TIMEOUT=900` after the cold build exceeded 120 seconds.
        The generated `bin/app` printed `Hello, World!`.
  - [x] `run`, `compile`, `report`, `init`, `--lsp`, and debug/profile/instrument
        flags match docs. `test/test_cli.zig` checks that the usage block in
        docs/cli.md is the help text, that invalid command lines exit 1 with a
        reason, and that each `--debug-` flag prints its stage. Removed
        `--debug-hir` (documented, never accepted) and `--debug-semantic`
        (accepted, did nothing). `run` now refuses `-o` and the cross-target
        flags. Unknown targets, empty values, a second source file and
        optimization levels outside 0–3 are refused before compiling.
  - [x] A missing `lib/` or `--include` directory, and a cache or output
        directory that cannot be created, are named without `E8001`.
- [x] Builds need no home directory. When Zig's global cache cannot be written
      (`HOME` unset, missing or read-only), it moves beside Doxa's own
      (`zigEnvironment` in `src/build/shared_cache.zig`). Every such build
      failed before.
- [x] End-to-end scaffold gate on every CI platform:
      `doxa init example && cd example && doxa run build.doxa`, then execute
      the produced binary (and keep the release-smoke `doxa run src/main.doxa`
      path covered). `test/test_cli.zig` now does all of this in `zig build test`,
      which CI runs on every target. Passed on all five
      in [run 50969407567](https://github.com/mirror-shades/doxa/actions/runs/50969407567).
- [x] CI green on all five targets at `db81fa6b`
      ([run 50969407567](https://github.com/mirror-shades/doxa/actions/runs/50969407567)).
      Green again with the Phase 2 changes at `d63cd21f`
      ([run 51252568068](https://github.com/mirror-shades/doxa/actions/runs/51252568068)).
      The red `master` run on 2026-12-23 was a macOS arm64 job that never got a
      runner; every job that started passed.
- [x] Get `master` green again. Two runs on 2026-12-24, the later at `7a1cb606`
      ([run 51521930034](https://github.com/mirror-shades/doxa/actions/runs/51521930034)),
      failed on the four targets that got a runner; macOS arm64 never did. The one
      failing case is `nothing_array_index_fault.doxa`, which did not compile
      because it passed `nothing` to `@print`. PR #37 merged the fix
      (`fe90f9b1`), and `master` passed on all five targets at `7908a351`
      ([run 51529948595](https://github.com/mirror-shades/doxa/actions/runs/51529948595)).
- [x] Explain the `http_server` hang. It timed out on Linux arm64 in
      [run 50894789475](https://github.com/mirror-shades/doxa/actions/runs/50894789475)
      and [run 51718237685](https://github.com/mirror-shades/doxa/actions/runs/51718237685).
      `std.http.close` gave a connection to the supervisor before it had finished
      with it. A connection whose task had returned could be freed in between, and
      the program then locked a mutex in freed memory. It could wait forever, or
      close another client's connection. `close` now stops a connection before
      giving it up. The unfixed test hung in 1 of 301 runs on Linux x64 and the
      fixed one in 0 of 1,020. A failure on Linux x64 on 2026-12-17 was not
      traced, and may have been the same.
- [ ] Release rehearsal. Passed in full for the first time as `v0.5.0-beta.1` at
      `7e7d5ee4`, 2026-12-25
      ([run 51719348302](https://github.com/mirror-shades/doxa/actions/runs/51719348302)).
      Rerun the workflow on the new cutoff:
  - [x] all five archives produced with deterministic names, each holding
        binaries for its own target
  - [x] `SHA256SUMS` verified
  - [x] archive smoke test from outside the checkout passes on all five targets
  - [x] prerelease tag rules work: the workflow's scripts, run with `zig` and `gh`
        stubbed, publish `v0.5.0-beta.1` as a prerelease and `v0.5.0` as a
        normal release, and refuse `v0.5.0+x`, `0.5.0` and `vx`
  - [x] `doxa --version` matches the release tag on all five targets
- [ ] Repo hygiene:
  - [x] Remove tracked cruft: three unreferenced fixtures (`long_test_atomic.doxa`
        and `long_test_molecular.doxa`, which no longer compiled, and
        `lazy/bind_a.doxa`) and the unread `test/benchmark/stats_legacy.csv`.
        No tracked file matches an ignore rule.
  - [x] CI fails on `zig fmt --check`, which now also covers `test.zig`.
  - [x] Make the CI jobs required on `master`. The "Require CI" ruleset has
        required all five since 2026-12-25. "basic", which would block
        force-pushes and deleting the branch, is still disabled.

**Exit:** a clean clone builds, tests, packages, installs, and runs a scaffolded
project on every supported target without hidden state.

---

## Phase 2 — Compiler correctness, diagnostics, and frozen surface

Split into three independently verifiable tracks.

### 2A — Diagnostics and semantic correctness (beta blockers)

- [x] User errors never leak Zig error names, backtraces, or debug prints.
      Unsupported features produce a located diagnostic and clean non-zero exit;
      add negative tests for each case.
  - [x] Parser and lexer errors are written in words: no error names
        (`ExpectedRightOperand`) or token kinds (`NEWLINE`, `IDENTIFIER`). The
        fuzzer found these in about 45% of mutants before the change.
        `test/syntax/parse_error_wording.doxa`.
  - [x] A lexing error inside a `{...}` placeholder is located where it is,
        not at `1:1` (`placeholder_lex_error_location.doxa`).
  - [x] A phase, build step, or module stage that fails without a diagnostic
        no longer prints a bare Zig error name (`driver.zig`, `diagnostics.zig`,
        `module/graph.zig`, plus `doxa init` and script reads). Machine failures
        (memory, disk, permissions, files) are said in words under the new
        `E9001`. Anything else is reported as a compiler bug, with the name
        quoted for the bug report. `errors.describeSystemError`; covered in
        `test_module_graph.zig`.
  - [x] A missing bundled Zig and an unreadable profile say so in words
        (`test/test_cli.zig`).
- [x] Close or explicitly reject remaining semantic/codegen gaps:
  - [x] Reject a value returned without a declared result (`E1003`,
        `test/syntax/return_without_returns_error.doxa`) and functions used
        as values (B3, regression cases in `test/cases.zig`).
  - [x] Audit related invalid-symbol cases (`unknown_names_error.doxa`). Found
        and fixed:
    - A type's name was accepted as a value. A struct's read address zero and
      crashed, an enum's became its first variant, an imported one was an
      internal error. Now `E1040` (`type_as_value_error.doxa`,
      `imported_type_as_value_error.doxa`).
    - An unknown `Type.function()` went unreported after any earlier error.
    - A store into a namespace member drew a second, follow-on error.
  - [x] uninitialized declarations: structs default field by field, and a
        type with no default is rejected with `E1030` (B1, B2, B8)
  - [x] B7: the lexer rejects unknown intrinsics (`E2001`,
        `test/syntax/unknown_builtin_error.doxa`). Lowering calls
        `reportInternal` if an unknown builtin reaches it.
  - Deeper path narrowing and in-place flat literal stores were deferred in
    the Phase 0 triage (see the Deferred list). PR #54 has since done the stores.
  - [x] Return validation: an enum, struct or union returned into a union is
        matched by identity, not kind. The wrong one was an internal error, or
        compiled and printed a corrupt value (`return_union_member_error.doxa`).
        A value returned at file scope was dropped silently; now `E1003`.
  - [x] Match: a name that is no type is `E2025`, and a literal no union member
        can hold is `E1003`. An arm the subject never holds stays legal, as
        documented, and warns (`W2010`, `match_dead_type_arms.doxa`).
  - [x] Enum variants: a repeated variant is `E1002`.
  - [x] Import types: private types, constants, functions and modules used as
        types are `E2025` (`import_*_as_type_error.doxa`).
  - [x] Alias and borrow: a `const` could be changed through `^x`, through
        `each n in ^xs`, through an element's field (`ps[0].x`) and by resizing
        an array it holds. All are `E1015` (`const_lend_error.doxa`,
        `const_element_field_error.doxa`). Passing a variable by value beside
        its own loan is safe, because the value is copied first; `docs/alias.md`
        had called it an error.
  - [x] Block comments (decided 2026-12-22): written `## ... ##`, in place of
        `/* ... */`, which is now an error naming the new form
        (`block_comments.doxa`, `slash_star_comment_error.doxa`).
  - [x] Const structs (decided 2026-12-22): a `const` struct is constant after
        its declaration. Assigning a field, at any depth, or calling a method
        that changes its receiver is `E1015` (`const_struct_write_error.doxa`,
        `const_struct_method_error.doxa`).
  - [x] A method that changes its receiver could be called on what an enclosing
        `each` borrows, and emptied it under the loop. Now `E3006`
        (`each_borrow_method_error.doxa`).
  - [x] `^` parameters on methods and struct functions, which the parser had
        refused (`method_alias_params.doxa`). A method's receiver cannot also be
        lent to it: `E3006` (`method_alias_receiver_error.doxa`).
  - [x] An array literal in a union context is typed by the union's one array
        member (`helpers.arrayContext`, `union_array_literal.doxa`). With several
        array members it keeps its own type.
- [x] No-crash gate, in `test/negative.zig`. Written in Zig rather than as
      the planned shell script, so it runs on Windows and reuses the suites'
      process runner and timeouts.
  - The corpus, `test/negative/*.doxa`, runs with the program suites on every
    target. Every file must be refused with located diagnostics only.
  - `zig build negative-fuzz` compiles 1,000 mutants of `test/misc` and
    `test/syntax` (seed 1;
    `-- --seed N --cases N` for others) and fails on a crash, hang, status
    above 1, `[Internal]`, `E8001`, a diagnostic without a code and location,
    or a message naming compiler internals. CI runs it on Linux x64 and logs
    the seed and count. A third of cases only swap a type name or a literal
    for one of another type, so they reach the checker and lowering instead
    of stopping at a syntax error. Names `std/` declares (`StdError`) are
    public, not internals.
  - Seeds 1 to 7 pass (2026-12-23, on `96387c9d`; 2 to 7 locally with the
    uncommitted `nothing[]` fixes, 1 in CI), at one to two and a half minutes
    each on 4 cores. Adding a fixture reshuffles every seed. Any new hit is a
    beta blocker. Seed 1 passes again on `18a355b7` (2026-12-24, locally).
  - Seed 3 first reported a timeout that was no hang: the two swaps undid each
    other, and `http_server.doxa` itself takes 33 seconds to build cold, more
    beside three other jobs. The limit for one compile is now 240 seconds.
- [x] Crashes the gate found, each with a regression case in `test/cases.zig`:
  - `x in xs` outside `each`/`exists`/`forall` panicked the parser. There is
    no membership operator, so it is refused (`E2001`, `in_operator_error.doxa`).
  - A loop condition was never type-checked: `while 5` panicked the checker,
    and `while i += 1` reached lowering (`E1017`,
    `loop_condition_not_tetra_error.doxa`).
  - A member read on an enum or group value (`a.Underflow`), and an unknown
    variant below another access (`Num.um.Overflow`), reached lowering as
    internal errors (`E6011`/`E1001`, `enum_value_field_error.doxa`,
    `enum_unknown_variant_nested_error.doxa`).
  - Seed 7: an empty group was refused with no location, and so were group
    cycles and empty groups used as members. All three now point at the
    name (`group_empty_error.doxa`, `group_cycle_error.doxa`,
    `group_empty_member_error.doxa`; the mutant is `test/negative/empty_group.doxa`).
  - Seed 9: an undefined name in a quantifier condition also drew a
    follow-on `ForAll condition must be tetra, got error`, twice. Quantifier
    errors now name the keyword (`'forall'`) and skip an operand that
    already failed; a name with no suggestion is named
    (`Undefined variable 'x'`). `quantifier_condition_not_tetra_error.doxa`,
    `quantifier_undefined_condition_error.doxa`.
  - Type swaps, each reaching lowering as an internal error:
    - `@int`, `@float`, `@byte` of a tetra, array, enum, `nothing` or union.
      `@int` of an `int | string` holding a string compiled and returned
      garbage. They now take int, float, byte or string only, and a union
      must be narrowed (`conversion_of_*.doxa`).
    - A literal pattern of the wrong kind (`5` against a tetra, `"red"`
      against an enum) (`match_*_pattern_*error.doxa`).
    - An `int[]` or `byte[]` value assigned where a `float[]` or `int[]` is
      expected; only a literal is retyped (`array_element_conversion_error.doxa`).
    - `@assert` as a statement never checked its condition or message
      (`assert_argument_types_error.doxa`).
    - An array returned into a union matched any array member
      (`union_array_return_member_error.doxa`).
    - `var n is -7` left `n` typed as the literal `-7`, so it widened to float
      (`negative_literal_variable_error.doxa`).
    - A `.zig` file module's diagnostics had no location; they point at the
      file now.
    - `@find`'s value was never checked: a non-string in a string reached
      lowering, and `@find([1, 2], 2.5)` truncated the float and answered 1
      (`find_string_needle_error.doxa`, `find_element_type_error.doxa`).
  - Found on 2026-12-22, each an internal error: `nothing` accepted into a
    group that does not hold it (`nothing_in_group_error.doxa`), a `:: nothing`
    annotation read as none (`nothing_annotation_error.doxa`), and a
    parenthesized int literal left an int under a float
    (`grouped_float_literal.doxa`). Also a zero-length fixed array of a type
    without a default (`zero_length_no_default.doxa`).
  - Reported by hand, and missed by the fuzzer: `@assert` after `then`, `else`,
    `defer` or in a match arm was an internal error, because only a line of its
    own parsed as one (`assert_positions.doxa`).
- [x] Add regression tests for every bug fixed in this phase; remove
      unreferenced/dead fixtures. Every fixture is now named by a test, imported
      by one, or part of the benchmark, build-script or negative corpus.
- [x] Remaining unused/discarded warnings: explicitly deferred (see Deferred list).
- [x] Locate the `E1002` for a function declared twice in an imported `.zig` file.
      It named no file or line, and in a `zig` block it named the block. Both now
      point at the second function and note the first
      (`zig_file_duplicate_function_error.doxa`, `zig_duplicate_function_error.doxa`).
- [x] Found while checking the docs, 2026-12-30:
  - [x] `if c then nothing else 1` was refused where `int | nothing` was
        expected, and beside a second type it was an internal error
        (`if_nothing_branch.doxa`, `if_block_without_lift_error.doxa`).
  - [x] A `match` arm that leaves, as in `match n { 4 then return 1, else 2 }`,
        added `nothing` to the match's type (`match_leaving_arm.doxa`).
  - [x] `do { step } { body }` with no `for` or `while` took the step as the body
        (`do_step_block.doxa`).
  - [x] Removed the unfinished `⊟` operator, whose error named a compiler
        internal (`paradoxical_not_error.doxa`).
- [x] Unused warnings name an unused struct, enum or group a "type" and come
      out in source order within each scope (`test/test_cli.zig`).
- [ ] Found in a broad review of the compiler, 2026-12-31. It ran 519 random
      valid programs against a model of what each should print, and the negative
      fuzzer on seeds 11 to 13, which were clean. Linux x64 only.
  - [x] Appending an empty string to an empty one copied out of a struct or an
        array stopped the program with a runtime panic, in a default build
        (`roomFor` in `src/runtime/strings.zig`,
        `memory/append_empty_string.doxa`).
  - [x] Methods and struct functions parsed their own parameter lists. They
        refused defaults, which the docs promise, with a misleading `E2032`;
        accepted a missing comma; and took an untyped parameter as `nothing`.
        They now share the functions' parser (`method_default_params.doxa`,
        `method_parameter_comma_error.doxa`, `method_parameter_type_error.doxa`,
        `method_default_this_error.doxa`).
  - [x] `~` for a `^` parameter was an internal error. Now `E1027`
        (`alias_default_argument_error.doxa`).
  - [x] `0.0 / 0.0` printed `-nan` or `nan` by optimizer level. NaN and the
        infinities do not fit the type system, so a `float` is now always
        finite: what would give one faults, or is a compile error in a constant
        ([math.md](docs/math.md#floating-point)). An approved exception to the
        feature lock. Beta notes: float division by zero and overflow stop the
        program, `@float` refuses `inf` and `nan`, and JSON refuses `1e400`.
        `std.math.fmin` and `fmax`, which only kept a NaN, are gone: use `@min`
        and `@max`.
  - [ ] Decide whether an out-of-bounds read whose result is unused must fault.
        It does not today, at any `--opt` level or under memcheck. Overflow and
        division by zero always do. [methods.md](docs/methods.md) says both that a
        check goes only where the fault cannot happen ("Runtime faults") and that
        it may go when nothing uses the value ("Collection"). Suggested: keep the
        behavior and correct the first.
  - [ ] An output or cache directory under a missing `/proc` directory
        (`-o /proc/x/y`) hangs: `createDirPath` in Zig 0.16 retries for ever where
        `mkdir` answers "not found" below a directory that exists. Low priority.

### 2B — Inline Zig freeze

- [x] Verify `docs/zig.md` matches the compiler's accepted signature matrix.
      Corrected: a `.zig` file's unsupported functions are left out of the module
      (calling one is `E6009`), not refused with `E7010`; `@cImport` is allowed;
      `align`, `linksection` and `addrspace` are refused; names are plain
      identifiers.
- [x] B4: support fallible float, byte, tetra and enum payloads and reject
      invalid enum/error bindings with `E8002`.
- [x] B5: report unsupported signatures at the offending token with a reason
      (`E7016`, see `test/syntax/zig_*_error.doxa`).
- [x] B6: reject void parameters and nested error returns in the parser.
      Native bridge fallbacks call `reportInternal` before returning
      `error.NotImplemented`. Verify no user input reaches them in 2A.
- [x] Test every unsupported form: a table in `test/test_inline_zig.zig` checks
      the location and reason of each refused type and declaration, and
      `test/syntax/zig_*_error.doxa` covers names that analysis resolves.
      Fixed: a quoted function name was `E8001`, and `^` on a Zig argument was
      ignored (`E1028`). `inline_zig_errors.doxa` still runs.

### 2C — Array storage stabilization

- [x] Stabilize fixed/const/dynamic conversions, fixed-buffer lifetimes, snapshots,
      and docs. `memory/array_storage_lifetimes.doxa` covers values leaving
      functions, loops, structs and unions, under run, compile and memcheck.
      Const writes are covered by the 2A fixtures, and a returned array of the
      wrong length by `fixed_return_length_fault.doxa`.
- [x] Document the current representation in [Arrays](docs/arrays.md) and
      [Memory](docs/memory.md). Unsized const literals use array headers,
      including for scalar elements. Fixed arrays use flat arena storage.

**Exit:** no compiler crashes/backtraces on invalid input; no unhandled
`NotImplemented` on the documented surface; all Phase 2 gaps implemented or
rejected with diagnostics and tests; inline-Zig matrix published; array-storage
behavior stable and documented.

---

## Phase 3 — Standard library and TUI beta decision

Steps 1 and 2 of the [plan to retire `std.zerr`](docs/drafts/stdlib-errors/migration.md)
land before the signature freeze below. Step 3, the fatal `!T` form, is post-beta.

- [x] Check generated `docs/stdlib-api.md` against exports via `zig build test` in CI.
- [x] Add `error.Kind`, `error.Err` and `error.StdError`, then migrate every
      module that returns `zerr.ZigError`, with its consumers and tests.
      Merged in PR #37 (`fc900153`, `d25e1273`, `ba1ff992`), with the kind table
      in `std/error.zig` and a JSON benchmark. No library function returns
      `ZigError` any more. `zig build test` passed on Linux x64 at `fe90f9b1`,
      2026-12-24. Then:
  - [x] check each module against the acceptance checks in the migration plan.
        Done 2026-12-26 on Linux x64. `host.cpu`'s failure cannot be provoked,
        and `std.math` has none. New cases cover `std.methods`, `std.time`,
        `std.random`, the rest of `std.file`, an unknown build target and a
        prompt that cannot be written. Found and fixed:
    - `methods.slice*` faulted with an integer overflow for a large length.
    - `process.execArgsEnv` and `execCaptureEnv` crashed when the two arrays
      differ in length, or a name is empty or holds `=`. A NUL byte silently
      cut an argument, a command or a value short.
    - `file.copyFile` crashed on a directory, `unzipFile` of one was `Other`,
      `Streaming`, and `copyDir` into its own source copied itself until the
      path was too long.
    - `file.isDir` and `isPresent` of an empty path were true on Windows.
    - A line ending in an HTTP client's URL or header entry was sent as is, and
      could add headers to the request.
  - [x] pass CI on all five targets with these fixes, at `ac09d926`
        ([run 52050313333](https://github.com/mirror-shades/doxa/actions/runs/52050313333))
  - [x] pass CI on all five targets, at `7908a351`
        ([run 51529948595](https://github.com/mirror-shades/doxa/actions/runs/51529948595))
  - [x] merge PR #36 with its fix for batches: library wrappers now share
        `std/error.zig`, which Zig refused as the root of two modules (`08b70280`)
- [x] Remove `std.zerr`, its generator and its build steps. Update README,
      [beta support](docs/supported-surface.md) and the stdlib docs. Importing it
      is an ordinary `E7005`. `zig build` now deletes files an earlier install
      left in `lib/std`, which could still be imported by path. docs/cli.md and
      release notes say to extract an upgrade into a new directory.
  - [x] pass CI on all five targets with it gone, at `897cdb04`
        ([run 51679942768](https://github.com/mirror-shades/doxa/actions/runs/51679942768))
- [ ] Repeat the Phase 0 cutoff checks on the migrated revision and record
      the new cutoff.
- [ ] Freeze public stdlib signatures per module, after the error migration.
      Reviewed 2026-12-26. `std.tui` is experimental and stays outside the freeze.
  - [x] make the changes the review called for:
    - `http.respond` takes headers as `string[]`. As one text, a line ending in
      untrusted text could add headers to the answer.
    - `http.download` and `downloadUrl` take a `Request`. No download could last
      longer than 30 seconds.
    - `ServerRequest.path()` leaves out the query string, which kept a `Router`
      from matching.
    - `json.Node.floatValue()` reads an `Integer`: `5.0` is written as `5`.
    - `http.post`, `put`, `delete` and `head` take the request by value.
    - `http.wsRead` replaces `wsNext` and `wsMessage`, and is `Closed` once the
      peer has closed. `methods.push` returns `Unexpected` instead of ending the
      program.
    - Renamed `http.localAddr` to `localPort` and `time.tick` to `unixNs`.
      Removed `build.compile`, `build.compileHost`, `file.renameDir`,
      `http.wsWrite`, `http.wsBuffered`, and the `CloseReason` and `Limit`
      variants of the deferred WebSocket client.
  - [x] pass CI on all five targets with these changes, at `c72e011b`
        ([run 52381787305](https://github.com/mirror-shades/doxa/actions/runs/52381787305))
  - [x] review the functions added since, and the rest again (2026-12-30, PR #55):
    - `http.readRequest` returns the request, `nothing` or an `Err`, in place of
      `1`, `0` and `-1`. `ServerRequest.take`, which made an empty request when
      none was waiting, is gone.
    - `http.wsAccept` returns `tetra | error.Err`. Its `false` hid a bad handle.
    - Removed `math.min`, `max` and `floor`, and `methods.clear` and `find`. The
      intrinsics cannot fail, so the wrappers added nothing.
  - [x] pass CI on all five targets with PR #55, at `a0c59690`
        ([run 52854942630](https://github.com/mirror-shades/doxa/actions/runs/52854942630))
- [x] Add an automated check that every public stdlib function is documented;
      fill gaps. `zig build test` now fails on any public declaration without a
      comment above it, and names it (`catalog.undocumented`, run by
      `scripts/gen_stdlib_docs.zig --check`). 152 of 267 had none.
- [ ] Enforce guarantees: no hidden mutable result state; failures returned
      as `error.Err`, with a stable `kind` and the native name in `res`, or as
      `error.Method`; add failure-path tests per module.
  - [x] Accept one exception (decided 2026-12-30): `std.json` holds one parsed
        document and one being written. Parsing another makes the nodes of the
        earlier one read as `Kind.Invalid`, and every write goes to the same
        document until `finish`. It is safe and documented, and listed under
        Known limitations. Lifting it is post-beta.
  - [x] check that every public function that can fail has a failure test
        (2026-12-30, by reading the tests behind each one). 23 had none, in
        `http`, `json`, `methods` and `io`; each already failed as documented
        (`http_refusals.doxa`, `json_refusals.doxa`, `std_methods_errors.doxa`,
        `test/test_redirect.zig`). Still untested: `host.cpu`, whose failure
        cannot be provoked, and what Windows calls a missing directory in
        `process.execArgsIn`.
- [x] Implement the TUI decision: `std.tui` remains experimental/headless-only;
      terminal entry returns `error.Err` with `Kind.Unsupported`; test headless and
      unsupported-terminal paths; keep docs/README consistent with no terminal
      UI promise. `test/test_tui_terminal.zig` opens a pseudo-terminal on Linux
      and macOS. A Windows console is not tested.
- [x] Explicitly defer WASI-only gaps and non-supported debug-info formats.

**Exit:** `std.zerr` removed; stdlib reference matches exports; no undocumented/stubbed public
functions on the beta surface; TUI clearly experimental and tested.

---

## Phase 4 — LSP beta scope and hardening

- [x] Publish [LSP capabilities and deferred methods](docs/supported-surface.md#language-server-preview),
      including full-document sync, completion, hover, signature help,
      inlay hints and document symbols.
- [x] Harden transport/session behavior:
  - [x] bound messages to 32 MiB and headers to 8 KiB, 64 lines and
        1 KiB per line in `src/lsp/transport.zig`. A larger message is skipped
        and answered with an error; it ended the session before.
  - [x] robust partial reads and graceful EOF/exit (no busy sleep loop). Checked
        byte by byte, cut off mid-frame, and with a client that stops reading.
  - [x] no debug output on stderr during protocol operation. Only
        `--lsp-debug-io` writes there.
  - [x] bounded memory/job work for large or rapidly edited files. One task reads
        messages into a bounded queue (`src/lsp/inbox.zig`) and analysis waits
        until the queue is empty, so a burst of edits costs one or two analyses
        instead of one each. `$/cancelRequest` drops a waiting request.
- [x] Error recovery: files with parse or semantic errors never crash or drop
      the session and still produce useful diagnostics. Found and fixed on
      2026-12-24:
  - Deep or long input overflowed the stack, in `doxa compile` too: nested
    blocks, functions, struct literals and placeholders, and chains of
    operators, members, indexes, array types and `else if`. All are `E2031` now:
    nesting past 256, or a chain past 768 (`test/negative/deep_*.doxa`,
    `long_*.doxa`, `tree_too_tall_error.doxa`).
    Those limits were first measured on Linux, where Zig raises the stack to
    16 MiB; on 8 MiB, which macOS gives, allowed files still overflowed. The
    compiler and server now run on a 64 MiB stack of their own
    (`src/main.zig`), against 14 MiB for the deepest tree found.
  - Many syntax errors, and every error in an imported file, were published as a
    clean document. An import's error now appears at the import.
  - Open documents shared one symbol index, so each answered with the symbols
    of the last one analyzed.
  - Hovering over a variant of the program's own enum sent invalid JSON.
  - Errors in imports piled up until, after 1,000, nothing was reported.
  - An `untitled:` document ended the session. It gets a warning to save it. A
    file not saved yet is analyzed from its directory.
  - `test_lsp_session.zig` opens the whole negative corpus in one session. A
    throwaway sweep also sent mutants of `test/misc` and `test/syntax`, with
    five requests each, to four sessions: the last run, about 11,900 documents,
    was clean. The sweep is not in the repository.
- [x] Integration tests cover malformed messages, large documents, repeated
      edits, missing stdlib, and multi-request sessions
      (`test/test_lsp_session.zig`, `test/test_lsp_server.zig`).
- [x] Pass CI with these changes on all five targets, at `c6959e7d`
      ([run 51614759181](https://github.com/mirror-shades/doxa/actions/runs/51614759181))
      and on `master` with PR #39 at `92af63c5`
      ([run 51667185738](https://github.com/mirror-shades/doxa/actions/runs/51667185738)).

**Exit:** documented LSP subset covered by end-to-end tests on all CI platforms;
malformed/large input does not crash or hang the server.

---

## Phase 5 — Documentation, examples, and performance baseline

- [x] README Known limitations/Roadmap match actual behavior; remove stale
      internal references and completed items.
- [x] Verify docs navigation/links: `mkdocs.yml` includes all intended pages.
      `docs/drafts` is left out of the site.
- [x] `docs/arrays.md`, `docs/debugging.md`, `docs/zig.md`,
      `docs/supported-surface.md` match implementation; document deferred
      limitations explicitly (e.g. macOS dSYM backtrace). Checked by running
      what they claim on Linux x64, 2026-12-30. The macOS and Windows parts of
      `docs/debugging.md` were read, not run.
- [x] Run all examples and README snippets in CI or archive them with a
      verification note. `test/test_docs.zig`, in `zig build test`, compiles every
      `doxa` block in README.md, demo/README.md and docs/, checks the errors
      and output a page promises, runs `demo/bf.doxa` and compiles
      `demo/ws/echo.doxa`. When it was written, 67 of the blocks failed.
      The WASI build in demo/README.md is noted there as failing.
  - [x] pass CI on all five targets with it, at `ded53c47`
        ([run 52844219774](https://github.com/mirror-shades/doxa/actions/runs/52844219774))
- [x] `demo/compiler` is a self-hosting prototype, not a demo. It is not part
      of the beta and is not expected to compile.
- [x] Run docs build in CI and verify no broken links. The Linux x64 job runs
      `mkdocs build --strict`, and passed at `ded53c47`
      ([run 52844219774](https://github.com/mirror-shades/doxa/actions/runs/52844219774)).
- [ ] Publish the docs site on each release, pre-releases included. The `docs` job
      in `release.yml` does it after the archives are published. Rehearsed against
      a local copy of the repo; the first real run is the next release tag.
- [x] Confirm `last_diagnostics.log` and `o.bin` are absent from tracked files.
- [x] Review scratch `.doxa` files and ignore rules for generated artifacts.
      `.gitignore` ignores everything it does not list, and no tracked file
      matches an ignore rule (2026-12-30). Deleted `scripts/build.doxa`, which
      did not compile and which nothing used.
- [x] Run the Linux benchmark comparison in CI (`zig build benchmark -- --runs 1`).
- [x] Condense `docs/performance.md` to the model, what the compiler does today,
      what is left and how to measure. The September table, which predates checked
      overflow, is gone; the snapshot below takes its place.
- [ ] Record a performance snapshot on the cutoff tree: run
      `doxa run test/benchmark/suite.doxa -- --runs 10 --write` (per
      `docs/performance.md`), store the raw results and methodology in
      `docs/performance.md` (or linked artifact); any unexplained major
      regression blocks beta.

**Exit:** docs build cleanly and match behavior; examples tested or labeled;
performance baseline recorded with no unexplained regressions.

---

## Phase 6 — Beta release gate

- [ ] CI green on all beta targets: Linux x64/arm64, macOS arm64/x64, Windows
      x64.
- [ ] Clean-clone build + test + release artifact smoke passes on all targets.
- [ ] Unit, run, compile, memcheck/memtrace, build-script, shim/cache, emit,
      LSP, and error snapshot suites all pass; no silent skipped/untested gaps.
- [ ] Error snapshot tests cover common failures with clean diagnostics and no
      stack traces/debug noise.
- [ ] Every item on the beta surface is implemented or listed under Known
      Limitations with an explicit deferral.
- [ ] Release candidate tag built through the release workflow; archives
      verified; installed from archive; scaffolded project built/run; version
      matches tag.
- [ ] Publish beta notes: supported platforms, toolchain requirements,
      supported language/stdlib/LSP surface, and known limitations.

**Exit:** reproducible build, working scaffold/build, clean diagnostics, frozen
language/stdlib surface, documented LSP subset, accurate docs, green
cross-platform CI, and a tested release candidate.

---

## Deferred to post-beta (unless promoted as a beta blocker)

- Performance roadmap: struct boxing/layout, array-of-struct representation,
  static escape/rehome, copy-free returns, further LLVM visibility work.
- Advanced LSP: definition, references, rename, code actions, semantic tokens.
- LSP symbols and completions while a document has an error. The index is
  emptied by design, so they return only once the document is valid.
- Analyzing imports from open editor buffers. They are read from disk.
- Inline-Zig composite/fallible edge cases beyond the frozen matrix.
- Fatal inline-Zig `!T` returns ([plan](docs/drafts/stdlib-errors/migration.md), step 3).
- Full TUI terminal backends (POSIX termios/size/SIGWINCH, Windows
  console/code page/input, kitty-keyboard cleanup).
- Warnings for discarded `if`/`as` block values and for `as` bindings unused
  because both branches return.
- Narrowing through deeper paths (`a.b.c`, `this.field`).
- Matching on an alias: `match ^g { N { p } then p.x is 9 }`, where `^` on the
  subject makes the names an arm destructures the subject's own fields, as
  `each n in ^path` does for elements. Both `match ^g` and `N { ^p }` are syntax
  errors today (`E2001`).
  - Today a destructured field is a copy: writing or replacing `g` in the arm,
    directly or through a call, does not change `p`, and writing `p` or lending
    it (`bump(^p)`) does not change `g`. The copy is made only where the arm
    could tell (`src/analysis/semantic/elements.zig`,
    `test/misc/match_destructure_copy.doxa`). A plain `match` keeps this rule.
  - Already works, and is the way to do it until then: writing through the
    subject's own name in the arm (`g.p.x is 9`), also when the subject is a `^`
    parameter or a union the arm narrows.
  - Rules to carry over from `each` (`src/analysis/semantic/borrows.zig`): the
    subject is a path not rooted at a `const` (`E3005`, `E1015`), and the arm may
    not write, lend or replace it except through the names (`E3006`).
  - Needs: the parser, a local that stands for a field (only array elements have
    one, `Local.element`), tests, and `docs/alias.md`, which says `^` is written
    on arguments and `each` collections only.
  - Open: a warning when a plain arm changes a destructured copy, which is easy
    to mistake for changing the subject; and `N { ^p }`, to choose field by
    field, which needs a borrow rule for the fields left unmarked. A name an
    `as` declares still shares its subject, so it differs from both.
- Optimizing array storage beyond the frozen semantics, including removing
  headers for unsized const literals and hoisting fixed buffers.
- Several JSON documents at once: parsing that leaves earlier nodes readable,
  and a writer that is a value, beside the functions there are.
- Unsupported targets (WASI, big-endian debug info, `.dSYM` backtraces).
- Warnings for a duplicated match arm and for arms after `else`.
- Paradoxical operators, such as `⊟`.
- New language features of any kind.
