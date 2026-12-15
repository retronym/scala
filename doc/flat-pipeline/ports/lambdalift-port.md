# Lambdalift as a flat rewrite

`-Yflat-lambdalift` (`transform/FlatLambdaLift.scala`) replaces lambdalift's tree rewrite with a rewrite over flat rows, per top-level class. scalac's analysis (free variables, calls, the fixpoint, renaming, proxy creation) reads the unit's export rather than its trees, visiting definitions and references in the tree traverser's order with the same owners, so fresh names and the order of added parameters are scalac's. The analysis also records where the rewrite has anything to do, so the flat pass reads only those rows. A class the flat rewrite does not handle takes scalac's rewrite on its own, with the same `LambdaLifter` instance. `-Yflat-check` also runs the tree rewrite over the whole unit, compares trees node by node and compares the flat pass's symbol writes with those the tree rewrite made; a difference is a compile error. The system properties `scalac.flat.lambdalift`, `scalac.flat.check` and `scalac.flat.log` do the same for test runners that do not pass options through.

Under the window (`-Yflat-window6`) the rewritten chunks stay rows: nothing is imported at the end of the phase. A later phase that needs a member's tree (mixin's template edits, a fallback class in constructors) imports that chunk when it reads it, and the window's last import does the rest.

## Result on Pekko

- 0 mismatches under `-Yflat-check`, alone and under `-Yflat-window6`; classfiles byte-identical to the unmodified compiler's with and without the window. library, reflect and compiler compiled with `-Yflat-window6` (with and without the check) are byte-identical to the unmodified compiler's output, with no class on the tree rewrite.
- Top-level classes: all 1,778 flat (1,089 untouched: no row read, nothing copied, the class tree reused).
- 71 outer paths and 32 captured variables rewritten flat.

Timing, warm, one JVM alternating the tree phases (`-Yflatten-skip-types`) and `-Yflat-window6`, compiles 4 to 14 on the busy laptop (indicative only; median wall ms):

| | tree | window6 |
|---|---|---|
| lambdalift slot | 79.7 | 57.1 |
| of which analysis | | 16.2 |
| export | | 19.0 |
| flat pass (classifying scan 3.2) | | 20.4 |
| import | | 1.2 |
| constructors slot | 31.4 | 17.9 |
| six phases | 275.9 | 182.5 |

A CPU profile of the flat lambdalift phase, warm, per compile: the rewrite 12 ms (of it retyping 3 ms, and 1.3 ms loading the `*Ref` classes' factories, which the tree rewrite pays as well), analysis 11 ms (row scan 7 ms, renaming and fresh names 4 ms), export 10 ms, classifying scan 2 ms, import nothing.

## Result on partest

`pos`, `run` and `jvm` with `-Dscalac.flat.window6=true -Dscalac.flat.check=true` (set on the test JVM, confirmed by its statistics file): every test passes, 0 tree mismatches, 0 differing symbol writes. Of 19,829 top-level classes, 19,786 are flat (15,831 untouched) and 43 take the tree rewrite: 36 for a local trait, 7 for a method lifted out of a constructor call. 11 units take the tree rewrite whole for a `ReferenceToBoxed`, which the exporter does not take. 67 outer paths and 175 captured variables are rewritten flat. `DelayedInit` subclasses are flat: the rewrite asks the analysis's `logicallyEnclosingMember`, which already maps their template statements to the `delayedInit` placeholder.

## What stays scalac's

- The analysis's bookkeeping and symbol writes (renames, `PrivateLocal | FINAL`, proxy symbols entered in `decls`), the fixpoint and renaming, fed by the row scan.
- `logicallyEnclosingMember`, the `free` and `proxies` maps and `proxyNames`: the flat rewrite reads them, keyed by `Symbol`.
- The info transform (`lifted`, captured-variable types), lazy and global as before.
- Outer paths (`outerValue`, `outerPath`) and the `*Ref` factory calls and `elem` selections, built as trees by scalac's code with the owner, outer parameter and constructor-call state the tree rewrite would have, then exported as rows.
- Symbol writes of the rewrite (owner changes, `LIFTED`, `decls enterUnique`, `updateInfo` with cloned parameters, `resetFlag(LOCAL | PRIVATE)` on references through an outer path or a static owner) are collected per class in scalac's order and applied after the fallback classes and before import. Under the check they are not applied but compared. The `-Wperformance` warning for a boxed variable is deferred the same way.

## How the rewrite works

The analysis records, per row of the export, whether a template or package statement holds anything the rewrite changes (a local definition, a reference to a method or to a variable of another enclosure, a captured variable, a constructor of a local class, a body left as `Block(Nil, e)`, a block with lazy or module holders or an `EmptyTree` statement), with a bit for statements that define a local class; local definitions get the same bits.

- An untouched top-level class is neither read nor imported.
- In a touched class, the classifying scan reads the header rows and the touched members only, and skips the rows of an untouched local definition. It marks the rows the rewrite changes and their ancestors, and returns the reasons the class cannot be done flat.
- A member with a marked row is rewritten into the member store and replaces its table entry. Unmarked subtrees are copied as a block.
- A local method is lifted by appending its chunk to its class's member table. If nothing inside it changes it is lifted in place: the table entry points at its rows in the method's original chunk. Otherwise it is written into the chunk store of the next lift depth, so it is written once and contiguously while the chunk it leaves is still open.
- A local class becomes a header chunk (class, template, parents, self) whose template gets a member table: its statements, in place when unmarked, then its proxy fields, then what was lifted into it.
- Trees scalac builds for the rewrite (proxy parameter and field `ValDef`s, static and outer qualifiers, `*Ref` factory calls, `elem` selections) are exported as rows, so later phases read their symbols without importing them. They are not retyped, as the tree rewrite does not retype them.
- Retyping runs only over rows of members that define a local class: `lifted` changes nothing else (`-Dscalac.flat.ll.verify=true` checks every skipped row).

Measurement switches, read per run: `-Dscalac.flat.ll.treeAnalysis=true` runs the analysis over trees before the export; `-Dscalac.flat.ll.adopt=full|chunks` imports and adopts the rewritten chunks at the end of the phase. Adopting costs the phase 8 ms and the later phases gain none of it back.

## Kernel changes (additive)

- `FlatBuf.unwrap(i)`, `abandon(n)`, `reset()`, `moveTail(from, dst)` (unused).
- `LambdaLift.scala`: the analysis's maps and helpers widened to `private[transform]`; the row analysis (`computeFreeVarsFromRows`, `touchedRows`); `capturedInit`, `capturedElem`, `warnCaptured` and `outerQualifier` shared with the tree rewrite; `rewrite`, `rewriteTopLevel` and `checkLiftedDefsEmpty` for the fallback and the check.
- `FlatConstructors.scala`: the uninitialised-read check reads the member tables as they stood before the phase, and a fallback class imports its current rows.

## What stands in the way

- Export. With the analysis reading rows, the export is the first walk over the unit's trees and pays for their cold loads (10 ms). An export that leaves bodies unread until a phase needs them belongs to the kernel.
- Renaming. A quarter of the analysis is fresh names for renamed symbols (`freshTermName`, the name table), which the output depends on.
- Copying around holes. A touched method is copied whole, minus the lifted subtrees. Leaving it in place needs a kernel row kind for a hole and in-place same-size edits.
- Retyping by row: an identity-hash lookup per row of a member with a local class.
- Order constraints. The types of `Select`s of lifted methods depend on whether the method's definition was rewritten before the reference, so the flat rewrite keeps the new info per class and uses it for later references, as scalac's in-order mutation does. Under the check, the flat pass must not write symbols before the tree rewrite runs, so writes are deferred for both modes; the flat rewrite reads symbols in their pre-rewrite state where scalac reads some mid-rewrite.

## TODO

- Local traits, `STATIC` lifts from constructor calls, trait proxies, premature self references: none on Pekko; they fall back.
- `ReferenceToBoxed` units fall back whole: the exporter does not take the tree.
- A hole row kind in the kernel, so that a method that only loses lifted subtrees stays in place.
