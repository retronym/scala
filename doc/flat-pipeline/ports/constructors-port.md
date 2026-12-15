# Constructors over flat trees

Status: ported behind `-Yflat-constructors`; with `-Yflat-check` the tree phase also runs and the two results are compared node by node. The survey this follows is `doc/flat-pipeline/ports/constructors.md` on `claude/flat-prep-constructors-e6e820`.

Every class of Pekko takes the flat pass, and the classfiles are byte-identical to scalac's with and without `-Yflat-check`. On the standard library sources the classfiles are also identical; the classes there that fall back are the ones the survey said would.

partest's `run`, `jvm`, `pos` and `neg` categories pass with `-Yflat-constructors`. They were not run with `-Yflat-check`, so on partest only the tests' own checks hold, not tree equality.

## What is ported

The phase is a set of member-table edits per class, plus new rows where scalac builds new trees. All six steps of the survey's port order are in:

| Part | Flat form | Pekko |
|---|---|---|
| Member order | `Members.select`: other members in order, then the primary constructor, then the auxiliary ones, without the moved statements and omitted accessors | 3,860 of 3,948 classes reordered |
| Parameter copies | New rows `this.f = p`, and for `$outer` `if (p eq null) throw null else this.f = p`, at the head of the constructor | 3,661 |
| Moves into the constructor | A new chunk for the primary constructor: copies, its own statements, then val initialisers (as `this.f = rhs` around the moved rows) and template statements in template order, then the fence as a `FRESH` row of a tree typed once per run; each moved val keeps a chunk with an `EMPTY` right-hand side | 5,014 trees, 66 fences |
| Reference rewrite | `intoConstructor`'s rewrite as a mini-phase run by `Driver.run` while the moved rows are copied into the constructor chunk; a replaced node becomes a new `IDENT` row | 2,256 references |
| Omittable accessors | A scan for `SELECT` rows over the members that stay, the auxiliary constructors and the nested classes' rows, following the bodies of used outer accessors; omitted members leave the table | 1,611 accessors |
| Trait accessors | A getter's body moves as a call of its setter; the getter and setter keep chunks with empty bodies | 31 classes |

The phase's symbol-table writes are collected during the pass and made on import, before the trees are rebuilt: owner changes of definitions in moved rows (`VALDEF`, `LABELDEF`, `FUNCTION`, `BIND` and the other definition tags, with `InvalidateTypeCaches` as `changeOwner` does), the unlinks of omitted accessors from the class's decls, and `OuterArgCanBeElided` on the constructor. On Pekko that is 593 owner changes and 1,611 unlinks, the survey's numbers. Without the owner changes the classfiles are still identical on Pekko (measured with the first three steps), so no later phase there turns those owners into bytes; they are made to keep the symbol table as scalac leaves it.

Types of new rows are the constants of the survey's templates (`Unit` for assignments and conditionals, `Boolean` for `eq`, the null constant type, `Nothing` for `throw`, the class's `this` type, `memberType` of the field or setter seen from it, the parameter's type). A moved initialiser or copied parameter whose type does not conform to the field's falls back, so the adaptation `adapt` would insert is never needed; on Pekko and the library none does.

## What falls back, and why

A class that needs something not ported takes scalac's `TemplateTransformer`, and the classes nested in it go with it, since the tree phase transforms them as part of its enclosing class. The fallback runs a fresh `ConstructorTransformer` with the owners the tree phase would have entered to reach the class, and its result replaces the class's chunk (an `OPAQUE` row holding the tree in the enclosing member table, or for a top-level class an entry the package-level import substitutes).

| Reason | Why it is not ported | Pekko | Library |
|---|---|---|---|
| Specialized subclass | Reads the generic class's transformed constructor statements and retypes them with the `Duplicator` | 0 | 178 |
| Specialization guard (`specInstance$`) | Publishes guarded statements for the specialized subclasses | 0 | 40, 37 of them also specialized subclasses |
| DelayedInit | Creates symbols and types new definitions with a `Typer` | 0 | 1 |
| Early definitions, static initialisers, constant-typed vals and lazy vals with an initialiser | Never occur on Pekko or in the library | 0 | 0 |
| Trait parameter copies and references to parameter accessors in a trait | Different rewrite rules for traits; never occur | 0 | 0 |
| A parameter whose field conflicts with an inherited one | An error case | 0 | 0 |
| `-Xcheckinit` | Whole units take the tree phase | | |

On the library 2,431 classes are flat and 182 tree; 531 units are all flat, 9 mixed and 2 all tree.

## What is still tree-side

- Reads through scalac's symbols: `constrParamAccessors` and `decls` for the parameter copies and omission candidates, `isEffectivelyFinal`, `isOverridingSymbol` and `outerSource` for outer accessors, `specializeTypes.possiblySpecialized` (phase travel to typer), `enteringErasure` for whether a val is memoized, `exitingPickler(isAnonymousClass)` and `originalOwner` for the outer argument, `referenced` and `setterIn` for trait accessors, `memberType` and `<:<` for the types of new rows.
- The uninitialised-read warning runs `checkUninitializedReads` on each flat class's tree before the phase, as the survey suggested.
- The fence's tree is typed once per run by a `TypeAssigner` and stamped out by the importer.

## What the kernel gained

- `FlatTrees.importNew`, called by `importTree` for a row with no original tree: builds `EMPTY`, `IDENT`, `THIS`, `LITERAL`, `ASSIGN`, `IF`, `THROW` and `BLOCK`. A position on a new row is applied to the new tree with `atPos`, which gives its unpositioned children their positions; so a new tree carries its position on its root row only, as `typedPos` positions a tree. Putting the position on every row gives range positions to children that scalac gives focused ones.
- `Members.select`: keep some members in a given order and drop the rest, a reorder and removals in one step.

Not needed: a class header is never rewritten, and nested classes are reached through member tables. The omittable scan reads a nested class's rows by `size`, which is valid because a class is analysed before the classes nested in it are edited.

## What `-Yflat-check` has to do differently

The tree phase is not idempotent on the symbol table: once it has unlinked the omitted accessors, a second run finds no candidates and keeps the fields. So under the check the flat pass classifies and edits every class before the tree run and defers its own symbol writes until after it, and a class that falls back takes its tree from the tree run rather than running the tree phase a second time.

## Timing

In one JVM, eight compiles of Pekko per run with the loop harness, two alternating rounds of each build, on the laptop with other work running: indicative only, not a perflab measurement. The ranges are over the last four compiles of both rounds.

| | ms per compile |
|---|---|
| Tree constructors, whole phase | 28 to 38 |
| Flat constructors, whole phase | 38 to 52 |

| Part of the flat phase | ms |
|---|---|
| Export from trees, with member tables (901k rows) | 14 to 23 |
| Flat pass: classification, omittable scan, new and copied rows, table edits | 16 to 25 |
| Symbol-table writes and import | 4.7 to 5.8 |
| Uninitialised-read check on the trees | 1.8 to 2.4 |

What the numbers say:

- Alone, the flat phase costs more than the tree phase, and the export is why: it walks every method body, while the tree phase reads only templates, the moved trees and the members the omittable analysis visits. Constructors is a phase that pays for export only inside a wider window.
- The pass is not yet the cheap scan that cleanup's is. It reads scalac's symbols for every class (decls, `isSubClass`, `memberType`, `enteringErasure` per val) and scans whole method bodies for the omittable analysis; which of these dominates has not been profiled.
- Import is cheap, as for cleanup: unchanged members are the trees they were exported from.

## Next step

Profile the flat pass to find what its 16 to 25 ms go to, since it is the part a wider window keeps. Then widen the window from constructors through cleanup so that Pekko is exported once for both, with flatten and mixin still taking their tree phases between them until they are ported. That moves the per-class fallback into the kernel: a class that takes a tree phase inside the window has to be exported again for the phases after it.
