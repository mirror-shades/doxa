# Doxa Beta Plan

**Goal:** ship a beta compiler and toolchain that is reproducible, well-diagnosed,
documented, and honest about its supported surface.

**Feature-lock rule:** during beta preparation accept only correctness fixes,
diagnostics/UX, docs, tests, packaging, and release-blocking stdlib/LSP work.
New language features go to the post-beta list. Anything unfinished must be
finished or explicitly marked experimental/deferred and removed from beta
promises.

**Tracking:**
- Cutoff commit: _TBD — record the full SHA here when Phase 0 closes; do not
  tick Phase 0 until it is filled_
- Beta owner: _TBD — assign one owner before starting Phase 0_
- Target date: _TBD — set with the owner before Phase 0 starts_
- Last updated: 2026-12-18

**Status snapshot (present on the branch; verify in Phase 0, do not rebuild):**
- Release workflow (`.github/workflows/release.yml`, `.github/workflows/ci.yml`)
  with five archive targets and `SHA256SUMS`; vendored Zig 0.16 archives in
  `external/`.
- Stdlib reference generation/currentness check (`docs/stdlib-api.md`,
  `scripts/gen_stdlib_docs.zig`), module graph, artifact cache, expanded stdlib.
- LSP subset: incremental sync, completion, hover, signature help, inlay hints,
  document symbols.
- Array-storage semantics and docs, inline-Zig binding rules (`docs/zig.md`),
  and the README Known limitations/Roadmap rewrite.
- Uncommitted work in the tree covers parts of Phases 2, 4, and 5, plus
  `build.zig` (`exe.use_lld = true`). Commit and verify it before ticking any
  box below.

---

## Beta surface decisions (resolve in Phase 0; these are the defaults)

| Surface | Beta decision |
| --- | --- |
| Language | Freeze current scalar/composite types, arrays/storage kinds, structs/methods, unions, groups, alias parameters, loops/control flow, modules, inline Zig, stdlib, LSP subset. No new features. |
| `std.tui` | **Experimental/deferred**: headless sessions under pipes only. A real terminal returns `ZigError.Unsupported`; POSIX/Windows terminal backends are post-beta. Do not advertise terminal UI as supported. |
| Uninitialized struct/group declarations | A struct defaults to its fields' defaults; a fixed array, or an array field written with a length, to that many defaulted elements; a union to its first type. Enums and groups, and anything whose default would hold one, are **rejected** with `E1030`. A struct whose default would hold itself is rejected with `E2034`. An array field written with a length is a fixed array, as a variable is: its elements may change, its length may not (`E6018`). (Changed 2026-12-18; was: reject every uninitialized struct.) |
| Discarded-value / unused-variable warnings | **Deferred** to post-beta. |
| Inline Zig | Freeze the matrix documented in `docs/zig.md`; unsupported signatures/forms must produce located compile errors, never `NotImplemented`. |
| LSP | **Beta preview** with the documented capability subset; definition/references/rename/code actions/semantic tokens are post-beta. |
| Targets | Beta targets: Linux x64/arm64, macOS arm64/x64, Windows x64. WASI, big-endian, and `.dSYM` fault backtraces are deferred. |
| Performance | Correctness and usability only; performance work beyond preventing regressions is post-beta. |

---

## Phase 0 — Reconciliation baseline and freeze

**Owner:** _TBD_ · **Target:** _TBD_

- [ ] Commit/land the reconciled tree, including the current uncommitted LSP,
      array-storage, semantic, docs, test, and `build.zig` changes; record the
      cutoff commit and assign an owner to each beta blocker B1–B9.
- [ ] Record the Phase 0 decisions above and confirm the supported beta matrix
      in `docs/supported-surface.md` (new file): types, arrays/storage kinds,
      structs/methods, unions, groups, alias parameters, control flow, modules,
      inline Zig, stdlib modules, LSP capabilities, targets.
- [ ] Run clean-checkout verification on the cutoff commit:
  - [ ] `zig fmt --check src test scripts std build.zig`
  - [ ] `zig build`
  - [ ] `zig build test`
  - [ ] clean `-Doutput-dir` release build with vendored `external/` archives
- [x] Triage every remaining `TODO` / `FIXME` / `error.NotImplemented` / docs
      stub into **Beta blocker**, **Deferred**, or **Delete**; record the list
      in this file with file:line references. No unclassified entries remain.
      (Done 2026-12-16; see [Phase 0 triage](#phase-0-triage) below.)
- [ ] Make CI matrix match the target decision: add macOS x64 (`macos-15-intel`)
      to the CI test matrix so all five beta targets run tests in CI.

**Exit:** canonical cutoff commit recorded; clean baseline passes; feature-lock
matrix published; every open stub classified and owned.

### Phase 0 triage

Taken 2026-12-16 on the uncommitted working tree (parent `bdc2a2cc`). Sweep:
`TODO|FIXME` in `src/` and `std/` (21 hits), `NotImplemented` in `src/`
(8 return sites), empty/stub sections in `docs/` (none found), and
`plan/*.md` references (the `plan/` directory is not in the repo).
Repro programs were run with `doxa/bin/doxa run`.

**Beta blockers** (each one is a crash, an internal error, or a silently
accepted invalid program; all go to Phase 2):

| # | Location | Problem | Repro / observed | Fix direction |
| --- | --- | --- | --- | --- |
| B1 (fixed) | `src/codegen/hir/lower_control.zig:137` (struct default) | `var p :: P` for a struct type reaches HIR lowering | `[Internal] ... a Struct declaration without an initializer has no default value` then `E8001 internal compiler error` | Reject in semantic analysis the way enums already are (`E1030 Enum variables must be initialized`); delete the TODO |
| B2 (fixed) | `src/codegen/hir/lower_control.zig:155` (group default) | `var g :: G` for a group boxes `nothing` into the group | `the register HIR failed verification ... boxes a Nothing as a type that has no such member` | Reject in semantic analysis (same diagnostic family as B1); delete the TODO |
| B3 (fixed) | semantic (no TODO marker) | A function used as a value is accepted | `var x is f` then `@print("{x}\n")` compiles and prints `<function>` | Reject with a located diagnostic; this is the README's "improper use of functions as values" case |
| B4 | `src/inline_zig/compiler.zig:787`, emitter | A `DoxaError_X!f64`, `!u8`, `!bool`, or `!DoxaEnum_Y` fallible payload passes semantic checks and fails in the emitter | `[Internal] build/emit_ir.zig:39 ... a fallible Zig call has an unsupported Float payload ... compilation failed: EmitFault` | Either implement the out-param for float/byte/tetra/enum (small) or reject in `src/analysis/semantic/zig_interop.zig` with a located error; keep `docs/zig.md` in step |
| B5 | `src/parser/inline_zig.zig` (`return error.InlineZigNotValid` at 61 sites; signature checks around `:431` and `parseAllowedType`) | Default params, `comptime`/modifier params, and unsupported types such as `[2]i64` are rejected, but the diagnostic only says `parse error: InlineZigNotValid; found ZIG_BLOCK` at the block name | Error points at `zig Z {`, not at the bad parameter, and leaks the Zig error name | Triage the 61 `InlineZigNotValid` sites plus `InvalidParamType`/`InvalidReturnType` into malformed Zig syntax (located generic message) and unsupported signature forms (specific message per form); keep rejecting the feature (no new features); record the form→message list with tests |
| B6 | `src/inline_zig/compiler.zig:676, 725, 752, 825, 845, 864` (the seventh site, `787`, is B4) | Six native-bridge `NotImplemented` returns: unsupported return type, param type, param array element, unresolved error set, fallible array element, return array element | Each reports `NOT_IMPLEMENTED` with the module and function name, but only at the block's location | Code audit says the parser restricts signature types and semantic analysis resolves error sets, so all six appear unreachable; add a negative test per form in 2B, then replace each with `reportInternal`. Any form a test proves reachable gets a located semantic rejection like B4 |
| B7 | `src/codegen/hir/lower_expr.zig:1011` | Unknown `@intrinsic` reaches lowering | Semantic analysis already rejects it with a located `Unknown builtin '@{s}'` at `src/analysis/semantic/infer/builtins.zig:505`, so the lowering fallback appears unreachable | Turn the lowering fallback into `reportInternal` and add a negative test for the semantic diagnostic |
| B8 (fixed) | `src/codegen/llvm/function/structs.zig` (fixed array elements) | Uninitialized fixed arrays zero-filled their elements | `var a :: P[2]` crashed on a dynamic-array or nested-struct field, and gave enums and groups invalid members | One default rule, built in HIR lowering (`defaultValue`) and copied into each element |
| B9 (fixed) | shared cache directory | Builds that share a cache race | Before: simultaneous builds failed with `E8001`, and `doxa run` of two programs with one file name (`a/main.doxa`, `b/main.doxa`) could run the other's code and exit 0 | Fixed 2026-12-18: artifacts are staged in a directory private to the build, shared sources are written whole, and a lock covers the files named after the program. Covered by `test/test_shared_cache.zig` |

**Deferred** (not on the beta surface, or behavior is correct and only a
better implementation is pending; each is listed in README Known limitations
or Roadmap, or needs no user-facing note):

| Location | Item | Why deferred |
| --- | --- | --- |
| `src/analysis/semantic/infer/cast.zig:75-76` | Discarded-value and unused-variable warnings | Beta decision table: warnings are post-beta |
| `src/analysis/semantic/infer/cast.zig:217` | Narrowing through `a.b.c` and `this.field` | Not narrowing gives a type error, not a miscompile; post-beta language improvement. Note it in `docs/unions.md` |
| `src/codegen/hir/lower_expr.zig:675` | Flat struct literal built in the arena and then copied instead of written in place | Correct today; performance only. Goes with the performance roadmap |
| `std/tui/tui.zig:17, 66`, `std/tui/posix.zig:5`, `std/tui/windows.zig:6` | Terminal backends and kitty-keyboard cleanup | `std.tui` is experimental/headless in beta |
| `std/tui/text.zig:17` | Unicode-generated width tables and UAX #29 segmentation | Experimental module; rename "Phase 7" to a post-beta label so it is not read as a phase of this plan |
| `src/build/debug_info.zig:79`, `src/debug_split.zig:19` | Big-endian debug info | Big-endian is not a beta target |
| `std/io/io.doxa:82` | WASI stdin read | WASI is not a beta target |
| `src/inline_zig/compiler.zig:570` | Zig 0.16 `netReadWindows` lacks `STATUS_LOCAL_DISCONNECT` (B058) | Upstream Zig; revisit on the next Zig bump |
| `src/codegen/llvm/emit.zig:221`, `src/runtime/instrument.zig:75` | Per-thread instrumentation counters | The language has no threads; reword as a design note |
| `src/instrument/complexity.zig:161` | Allocation summary for inline-Zig calls | Instrumentation accuracy only; document in `docs/debugging.md` |

**Delete** (stale markers or references; do with the Phase 5 hygiene pass):

| Location | Item | Action |
| --- | --- | --- |
| `src/runtime/print.zig:291` | "render Nothing with proper textual payload" | `nothing` is the documented rendering; remove the TODO |
| 114 references to `plan/*.md` across 42 files in `src/` and `std/` | The `plan/` directory is not in the repo (19 distinct files, most often `plan/strings.md`, `plan/plain-store-copies.md`, `plan/register-hir.md`) | Rewrite each as a self-contained comment or point it at `docs/`; or check the plan files in if they are meant to stay |
| `plan.md` (repo root, ignored by `.gitignore`) | Array-storage plan; all four steps are done | Its one follow-up is already in Phase 2C and the Deferred list; delete the file |

**Docs stubs:** none. Every section in `docs/` and `docs/getstarted/` has
content or subsections, and the `std.host` section that earlier drafts called
empty is filled in.

---

## Phase 1 — Build, CLI, and release reproducibility

Mostly verification of existing code; close gaps found in Phase 0.

- [ ] Fresh clone builds and tests from `external/` archives with no hidden
      local `doxa/lib/zig` state.
- [ ] Installed layout (`bin/`, `lib/std`, `lib/runtime`, `lib/zig`) works when
      moved outside the checkout.
- [ ] Verify module graph and artifact cache behavior outside the fresh-checkout
      path: cold and warm cache runs, moved stdlib, and the existing
      `test_module_graph.zig`, `test_artifact_cache.zig`, `test_shim_cache.zig`,
      and `test_native_cpu_cache.zig` suites pass with no hidden local state.
- [ ] CLI contract matches README:
  - [ ] `doxa --version` prints the build version and exits 0.
  - [ ] top-level `doxa --help` exits 0 and matches README.
  - [ ] `doxa init` validates arguments, handles existing/non-empty directories,
        and produces a buildable project; reject or sanitize unsafe paths.
  - [ ] `run`, `compile`, `report`, `init`, `--lsp`, and debug/profile/instrument
        flags match docs.
- [ ] End-to-end scaffold gate on every CI platform:
      `doxa init example && cd example && doxa run build.doxa`, then execute
      the produced binary (and keep the release-smoke `doxa run src/main.doxa`
      path covered).
- [ ] Release rehearsal:
  - [ ] all five archives produced with deterministic names
  - [ ] `SHA256SUMS` verified
  - [ ] archive smoke test from outside the checkout passes on all five targets
  - [ ] prerelease tag rules work
  - [ ] `doxa --version` matches the release tag
- [ ] Repo hygiene: remove tracked cruft, keep generated artifacts ignored, and
      keep `zig fmt --check` as a required CI gate.

**Exit:** a clean clone builds, tests, packages, installs, and runs a scaffolded
project on every supported target without hidden state.

---

## Phase 2 — Compiler correctness, diagnostics, and frozen surface

Split into three independently verifiable tracks.

### 2A — Diagnostics and semantic correctness (beta blockers)

- [ ] User errors never leak Zig error names, backtraces, or debug prints.
      Unsupported features produce a located diagnostic and clean non-zero exit;
      add negative tests for each case.
- [ ] Close or explicitly reject remaining semantic/codegen gaps:
  - [ ] return statements in void functions (already rejected with `E1003`;
        add a negative test) and improper use of functions as values (B3:
        currently accepted), plus related invalid-symbol cases
  - [x] uninitialized declarations: structs default field by field, and a
        type with no default is rejected with `E1030` (B1, B2, B8)
  - [ ] B7: unknown `@intrinsic` is already rejected in semantic analysis
        (`src/analysis/semantic/infer/builtins.zig:505`); replace the
        lowering fallback (`src/codegen/hir/lower_expr.zig:1011`) with
        `reportInternal` and add a negative test
  - Deeper path narrowing and in-place flat literal stores were deferred in
    the Phase 0 triage (see the Deferred list).
  - [ ] verify return validation, match unification, enum variant checks,
        import type resolution, and alias/borrow diagnostics with negative tests
- [ ] No-crash gate: add a checked-in negative corpus under `test/negative/`
      and a seeded mutation script `scripts/negative_fuzz.sh` (truncate/mutate
      `test/misc/*.doxa`; fixed seed, 1,000 cases) run from CI. Pass if every
      case exits cleanly with a located diagnostic and no panic, backtrace,
      `[Internal]`, `E8001`, or leaked Zig error name; any hit is a beta
      blocker. Record the seed and case count in the CI log.
- [ ] Add regression tests for every bug fixed in this phase; remove
      unreferenced/dead fixtures.
- [ ] Unused/discarded warnings: explicitly deferred (see Deferred list).

### 2B — Inline Zig freeze

- [ ] Verify `docs/zig.md` matches the compiler's accepted signature matrix
      (scalars, strings, structs, arrays, enums, error unions, fallible payload
      types) and keep it as the published reference.
- [ ] Replace remaining `error.NotImplemented` bridges with clean located
      compile errors: B4 (float/byte/tetra/enum fallible payloads currently
      fail in the emitter; implement the out-param or reject in
      `src/analysis/semantic/zig_interop.zig` and keep `docs/zig.md` in step);
      B6 (six bridge sites audited as unreachable behind parser/semantic
      restrictions — add a negative test per form, then turn each into
      `reportInternal`).
- [ ] Parser: triage the 61 `InlineZigNotValid` sites and reject default
      params/modifiers and unsupported types with located messages instead of
      `InlineZigNotValid` at the block name (B5).
- [ ] Add compile-error tests for every unsupported form and keep
      `test/misc/inline_zig_errors.doxa` coverage current.

### 2C — Array storage stabilization

- [ ] Stabilize fixed/const/dynamic conversions, flat-buffer hoisting, snapshots,
      and docs (`docs/arrays.md`, `docs/memory.md`); keep conversion and
      const-write error tests in run and compile suites.
- [ ] Document the known edge as a limitation: const literal arrays of
      non-scalars (strings, nested arrays) still use heap headers.

**Exit:** no compiler crashes/backtraces on invalid input; no unhandled
`NotImplemented` on the documented surface; all Phase 2 gaps implemented or
rejected with diagnostics and tests; inline-Zig matrix published; array-storage
behavior stable and documented.

---

## Phase 3 — Standard library and TUI beta decision

- [ ] Freeze public stdlib signatures per module; keep `docs/stdlib-api.md`
      generated and checked against exports in CI.
- [ ] Add an automated check that every public stdlib function is documented;
      fill gaps (the Phase 0 triage found no empty sections; `Host` is already
      filled).
- [ ] Enforce guarantees: no hidden mutable result state; errors returned as
      named Zig errors; add failure-path tests per module.
- [ ] Implement the TUI decision: `std.tui` remains experimental/headless-only;
      terminal entry returns `ZigError.Unsupported`; test headless and
      unsupported-terminal paths; keep docs/README consistent with no terminal
      UI promise.
- [ ] Explicitly defer WASI-only gaps and non-supported debug-info formats.

**Exit:** stdlib reference matches exports; no undocumented/stubbed public
functions on the beta surface; TUI clearly experimental and tested.

---

## Phase 4 — LSP beta scope and hardening

- [ ] Publish supported capabilities (sync, completion, hover, signature help,
      inlay hints, document symbols) in `docs/` and list unsupported methods
      (definition/references/rename/code actions/semantic tokens) as post-beta.
- [ ] Harden transport/session behavior:
  - [ ] bounded message size and header parsing
  - [ ] robust partial reads and graceful EOF/exit (no busy sleep loop)
  - [ ] no debug output on stderr during protocol operation
  - [ ] bounded memory/job work for large or rapidly edited files
- [ ] Error recovery: files with parse or semantic errors never crash or drop
      the session and still produce useful diagnostics.
- [ ] Integration tests cover malformed messages, large documents, repeated
      edits, missing stdlib, and multi-request sessions.

**Exit:** documented LSP subset covered by end-to-end tests on all CI platforms;
malformed/large input does not crash or hang the server.

---

## Phase 5 — Documentation, examples, and performance baseline

- [ ] README Known limitations/Roadmap match actual behavior; remove stale
      internal references and completed items.
- [ ] Verify docs navigation/links: `mkdocs.yml` includes all intended pages.
- [ ] `docs/arrays.md`, `docs/debugging.md`, `docs/zig.md`,
      `docs/supported-surface.md` match implementation; document deferred
      limitations explicitly (e.g. macOS dSYM backtrace).
- [ ] Run all examples and README snippets in CI or archive them with a
      verification note.
- [ ] Run docs build in CI and verify no broken links.
- [ ] Repo hygiene: remove tracked artifacts (`last_diagnostics.log`, `o.bin`,
      stale scratch `.doxa` files); keep generated artifacts out of git.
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
- Inline-Zig composite/fallible edge cases beyond the frozen matrix.
- Full TUI terminal backends (POSIX termios/size/SIGWINCH, Windows
  console/code page/input, kitty-keyboard cleanup).
- Unused-variable and discarded-value warnings.
- Narrowing through deeper paths (`a.b.c`, `this.field`).
- Writing a flat struct literal into its element in place, rather than
  building it and copying.
- Const literal arrays of non-scalars (strings, nested arrays) using heap
  headers.
- Unsupported targets (WASI, big-endian debug info, `.dSYM` backtraces).
- New language features of any kind.
