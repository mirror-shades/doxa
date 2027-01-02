# Compiler architecture

This page is for people changing the compiler. It says what each stage hands to
the next, which file owns a decision, and which rules the build enforces. Each
source file's header comment covers its own details.

## The pipeline

`src/driver/pipeline.zig` runs the stages in order:

| Stage | Where | Produces |
| --- | --- | --- |
| Lex | `src/analysis/lexical.zig` | Tokens |
| Parse | `src/parser/` | The syntax tree (`src/ast/ast.zig`) |
| Load modules | `src/module/` | The module graph, one record per file or inline `zig` block |
| Analyze | `src/analysis/semantic/` | Types, resolved names and other facts, keyed by node |
| Fold constants | `src/analysis/constant_folder.zig` | The same tree, with constant expressions replaced by literals |
| Lower | `src/codegen/hir/` | The register HIR |
| Refine arenas | `src/codegen/hir/register/arenas.zig` | The same HIR, with fewer copies and arenas |
| Verify | `src/codegen/hir/register/verify.zig` | Nothing. A fault is a compiler bug |
| Emit | `src/codegen/llvm/` | LLVM IR |
| Build | `src/build/` | The program, runtime and inline-Zig objects, linked into a binary |

`src/driver/lower.zig` runs folding through verification. The order inside it
matters: link identities are fixed first, the generator then binds each global
to its link name, and only then may folding rewrite the nodes that name them.

Modules load lazily. Importing a file only registers it. It is parsed when a
name in it is first resolved, and each record then moves through the Parse,
Declarations, Types and Analysis stages (`src/module/graph.zig`). Analysis can
therefore add modules to the program, and it repeats until no new one appears.

The language server (`src/lsp/`) uses the same lexer, parser, loader and
analyzer. It stops after analysis and builds its symbol index from the result.
It never folds or lowers, so an error reported only by those stages does not
appear in the editor.

The compiler runs on a 64 MiB stack (`src/main.zig`), because every pass
recurses over the tree. The parser limits how deep a tree can get.

## The parser

`parser.zig` holds the `Parser` state and the nesting and tree-height limits. It
also re-exports the entry points that grammar rules share, so a rule calls
`self.block()` without knowing which file has it.

| File | Owns |
| --- | --- |
| `cursor.zig` | Moving through tokens, source spans, progress checks |
| `diagnostics.zig` | Syntax errors and reserved names |
| `file_parser.zig` | Top-level declarations, imports, the entry point |
| `declaration_parser.zig`, `import_parser.zig` | Declarations and imports |
| `statement_parser.zig`, `block_parser.zig` | Statements, blocks, branch bodies |
| `precedence.zig` | The table from a token to its prefix and infix rules |
| `expression_parser.zig` | The Pratt loop, operators, names, literals |
| `postfix_parser.zig` | Calls, indexing, field access, assignment, peek |
| `control_parser.zig`, `match_parser.zig`, `quantifier_parser.zig` | Conditionals, loops, `match`, quantifiers |
| `type_parser.zig` | Type expressions |
| `literal_parser.zig` | Struct literals and `.Variant` shorthand |
| `internal_call_parser.zig`, `string_interpolation.zig` | `@` calls and interpolated strings |
| `inline_zig.zig` | Signatures in inline `zig` blocks |

The result is a tree: no expression is reachable from two places, and no two
share a node id. The tables analysis fills are keyed by that id.

## Analysis

`SemanticAnalyzer` (`semantic.zig`) holds all analysis state. The rules live in
other files as functions that take it as their first argument.

| File | Owns |
| --- | --- |
| `program.zig` | The order records are analyzed in, and checks that need every body |
| `declarations.zig`, `statements.zig`, `returns.zig` | Declarations, statements, function bodies |
| `names.zig`, `resolution.zig` | Turning a name into what it denotes |
| `infer_type.zig`, `infer/` | The type of each kind of expression |
| `patterns.zig`, `exhaustiveness.zig` | Match patterns, and whether the arms cover the subject |
| `effects.zig`, `borrows.zig`, `elements.zig` | What a body writes, borrows, and may bind without copying |
| `changes.zig` | Which places a body changes through the bodies it calls, and the loans that breaks |
| `startup.zig` | The order globals are set in, and uses of one before it is |
| `type_ops.zig` | Copying types, array sizes, annotations |
| `zig_interop.zig` | Functions declared in Zig |

`types/` answers questions about the types themselves:

| File | Question |
| --- | --- |
| `equality.zig` | Are these the same type? |
| `unification.zig` | May this value be stored there? |
| `conversions.zig` | Does this number convert implicitly? |
| `unions.zig` | Is this a member of that union or group? |
| `enum_context.zig` | Which enum does `.Variant` mean here? |
| `completeness.zig` | Can this type be stored at all? |
| `registration.zig` | Which named types exist, and what does each group contain? |
| `formatting.zig` | How is this type spelled in a message? |

`unification.zig` is the entry point for assignability and calls the others.

### Type authority

Analysis decides each fact about the source once. Codegen reads the answer and
never works it out again. If an answer is missing, codegen reports an internal
error instead of guessing.

| Fact | Table on `SemanticAnalyzer` |
| --- | --- |
| The type an expression reads as | `type_cache` |
| The storage a name or a store denotes | `store_targets` |
| The entity a name outside local scope denotes | `resolutions` |
| Constant values, by storage | `constants` |
| The branch a constant condition selects | `selected_then` (filled by folding) |
| Which declared field each one a struct literal writes sets | `struct_literals` |
| Which `@` builtin a call is | `intrinsics` |
| The source path `?` displays | `peek_paths` |
| Which parameters a body writes | `effects` |

These tables also keep facts that folding would otherwise erase. For example,
folding `if true then 1 else "a"` records the selected branch and leaves the
expression in place, so its type is still `int | string`.

Analysis and constant folding share the operator and conversion rules in
`consteval.zig`. Each pass decides which expressions to evaluate. Analysis
checks `const` initializers and array sizes. The folder walks the analyzed
tree and simplifies expressions whose operands have become literals.

## Lowering to HIR

`generator.zig` has two main types. `Generator` lowers the program, and
`Lowering` holds the state for one function. Each expression and statement is
lowered once, in order, to a `FunctionBuilder`.

| File | Owns |
| --- | --- |
| `lower_expr.zig` | Dispatch over expressions, and names and literals |
| `lower_control.zig` | Statements, `if`, scope exits, joining branches |
| `lower/loops.zig`, `lower/patterns.zig` | Loops and quantifiers, `as` and `match` |
| `lower/operators.zig`, `lower/assignments.zig` | Operators, stores and compound assignment |
| `lower/places.zig` | Where a store goes when its value may replace what its path names |
| `lower/calls.zig`, `lower/intrinsics.zig` | Calls and `^` loans, `@` builtins |
| `lower/arrays.zig`, `lower/structs.zig`, `lower/strings.zig` | Building and reading each kind of value |
| `lower/conversions.zig`, `lower/defaults.zig` | Converting a value to its destination's type, default values |
| `lower/reflection.zig` | Peek output and type names |

A lowering function returns `null` when control has left the expression, as with
a `return` inside a branch. The caller must then stop emitting.

Only `lower_control.zig` may declare a function that takes an `ast.Stmt`. A
helper elsewhere that walked statements would be deriving a fact analysis should
have recorded.

## The register HIR

`register/ir.zig` defines it. A function is a set of basic blocks. Each value is
defined once, by an instruction or a block parameter, and has one type. Where
branches merge, each jump passes arguments to the target's block parameters.
`builder.zig` creates those parameters, and `print.zig` writes the text form that
`--emit-hir` saves.

### Types and representations

A value's representation depends only on its type, never on how it was produced.
`HIRType` (`src/codegen/hir/types.zig`) is the type, `src/common/type_lowering.zig`
is the only place that makes one from an analyzed type, and
`src/codegen/llvm/layout.zig` gives its layout.

### Arenas

Heap values live in arenas, and every allocation names the one it uses: the
function's body arena, a loop's arena, the caller's, or the root arena.

When a value may outlive its arena, the generator emits a `rehome` into the
destination's arena. It does not decide whether the copy is needed. The arena
pass does, repeating these until nothing changes:

- removes a `rehome` whose value already lives long enough
- turns one that always has to copy into a `clone`
- drops arenas that nothing allocates in

It then moves small structs that nothing keeps into the function's frame
(`frame.zig`), turns empty arrays that nothing changes or keeps into constants
(`empty.zig`), and drops the arenas that leaves empty. Last, it moves the opening
of each arena that only some paths allocate in onto those paths (`sink.zig`).

### What stays a runtime check

A `rehome` that the arena pass cannot settle stays in the program. The runtime
then compares the two arenas and copies only if it has to
(`src/runtime/clone.zig`).

### Verifier

The verifier runs on every function in every build mode, after the arena pass.
It checks that definitions dominate uses, operand and store types match, arenas
close innermost first, no value outlives its arena, and `^` references are used
legally. `frame.check` covers structs that were moved into a frame, and `empty.check`
empty arrays that became constants. The rules are listed at the top of
`verify.zig`.

A failure is reported as an internal compiler error that quotes the block.

## The emitter

The LLVM emitter in `src/codegen/llvm/` maps entry-block parameters to
function arguments. For each parameter of any other block, it emits a `phi`
that selects the incoming value from the predecessor that ran. The emitter
reads types and arenas from the HIR. `emit.zig` writes the module,
`function.zig` writes each function, and `function/` holds the lowering of
each kind of instruction.

The rest of the directory makes the output faster or easier to debug.
`ranges.zig`, `counters.zig` and `versioning.zig` prove that overflow and bounds
checks can be skipped, `alias.zig` tells LLVM which accesses cannot overlap, and
`debug.zig` writes debug information. **A wrong claim in `alias.zig` is a silent
miscompile**, so read its header before changing what the emitter loads or
stores.

## Building the binary

`src/build/native.zig` compiles the emitted IR, the inline-Zig wrappers and the
runtime (`src/runtime/`) to objects, then links them. Objects are cached by
content. Those that are the same for every program go in a machine-wide cache,
and the project's own in a directory beside them (`project_cache.zig`).

## Memory

The tree, the analysis tables and the HIR all live in one arena, freed when the
compilation ends. Passes that need temporary space use a scratch arena and reset
it after each function. Nothing in a finished function may point into scratch.

## Rules the build enforces

`zig build test` reads the sources and fails when:

| Check in `build.zig` | Fails when |
| --- | --- |
| `TypeAuthority` | Codegen infers a type, reads `type_cache` or `store_targets` other than through its one accessor, or walks statements outside `lower_control.zig`; or the emitter keeps a stack or merge state |
| `TestWiring` | A file's tests would never run |
| `ArenaBytes` | The runtime frees arena memory outside `scope_arena.zig` |
| `StdResults` | A `std/` function returns a result through shared state |

## Where a change goes

| Change | Files |
| --- | --- |
| New syntax | `src/ast/ast.zig`, a rule in `src/parser/`, and `precedence.zig` if it is an operator |
| New expression kind | The above, a rule in `infer/`, a case in `constant_folder.zig`, a case in `lower_expr.zig` |
| New `@` builtin | `src/runtime/builtin_methods.zig`, `infer/builtins.zig`, `lower/intrinsics.zig` |
| New implicit conversion | `types/conversions.zig` to allow it, `lower/conversions.zig` to perform it |
| New HIR instruction | `ir.zig`, `print.zig`, `verify.zig`, `arenas.zig`, `src/codegen/llvm/function/instructions.zig` |
| New fact codegen needs | A table on `SemanticAnalyzer`, filled where the rule is checked |

For a change that should not alter the compiler's output, compile some programs
with `--emit-hir` before and after and compare the `.hir` files.
