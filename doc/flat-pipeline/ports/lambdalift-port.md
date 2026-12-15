# Lambdalift as a flat rewrite

`-Yflat-lambdalift` (`transform/FlatLambdaLift.scala`) replaces lambdalift's tree rewrite with a rewrite over flat rows, per top-level class. scalac's analysis (`computeFreeVars`: free variables, calls, the fixpoint, renaming, proxy creation) runs on the trees first, so fresh names and the order of added parameters are scalac's by construction. The analysis also records where the rewrite has anything to do, so the flat pass reads only those rows. A class the flat rewrite does not handle takes scalac's rewrite on its own, with the same `LambdaLifter` instance. `-Yflat-check` also runs the tree rewrite over the whole unit, compares trees node by node and compares the flat pass's symbol writes with those the tree rewrite made; a difference is a compile error. The system properties `scalac.flat.lambdalift`, `scalac.flat.check` and `scalac.flat.log` do the same for test runners that do not pass options through.

## Result on Pekko

- 0 mismatches under `-Yflat-check`, classfiles byte-identical to the unmodified compiler's, alone and with all five flat phases (`-Yflat-lambdalift -Yflat-constructors -Yflat-flatten -Yflat-mixin -Yflat-cleanup`, with and without the check).
- Top-level classes: 1,747 of 1,778 flat (1,089 of them untouched: no row read, nothing copied, the class tree reused), 31 on the tree rewrite: 19 for an outer path, 12 for a captured variable.
- Units: 395 all flat, 23 mixed, 5 all tree; no unit falls back whole.
- Rows: 820,297 in flat classes, 61,545 in tree classes; 314,486 read by the classifying scan. 2,259 members are rewritten; they hold 405,653 input rows, and 217,813 rows are written once each, 105,854 of them straight into lifted chunks. Everything else stays in place.
- Lifted: 1,460 methods in place (their rows never move), 1,508 methods copied, 1,205 classes. 51,554 rows retyped, 4,392 method references, 4,969 proxy references, 2,257 free arguments, 2,152 free parameters, 370 `Block(Nil, e)` bodies unwrapped.

Timing, warm, in one JVM alternating the tree phase, the flat phase and the flat phase with the check, compiles 4 to 10 on the busy laptop (indicative only; min and median, ms):

| | min | median |
|---|---|---|
| Flat pass | 16.9 | 17.8 |
| of which the classifying scan | 4.8 | 5.0 |
| Import | 3.7 | 3.9 |
| Flat pass and import | 20.6 | 21.7 |
| Tree rewrite of whole units, in the check run after the same analysis | 41.6 | 48.9 |
| Whole phase, flat (analysis, export, pass, import, fallback classes) | 72.5 | 74.9 |
| Whole phase, tree | 67.9 | 75.9 |

In the same check compile, flat pass and import take 0.45 to 0.5 of the tree rewrite. The whole phase is no cheaper: analysis (about 30 ms) is shared, and export (12 ms) and the tree rewrite of the 31 fallback classes (7 ms, against about 3 ms for their share of a whole tree rewrite) cancel the saving.

A CPU profile of the flat phase, warm, per compile: analysis 39%, export 15%, tree rewrite of the fallback classes 11%, and of the flat pass itself the rewrite of touched members 5 ms (a quarter of it the block copy of unchanged subtrees, a fifth symbol-table work the tree rewrite does as well: method infos at the phase, cloned parameters, proxy `ValDef`s), the classifying scan 3.5 ms, retyping 3 ms (an identity-cache lookup per row of a member with a local class), import 2 ms.

## Result on partest

`pos`, `run` and `jvm` with `-Dscalac.flat.lambdalift=true -Dscalac.flat.check=true` (set on the test JVM, confirmed by its statistics file): every test passes, 0 tree mismatches, 0 differing symbol writes. Of 19,829 top-level classes, 19,653 are flat (15,831 untouched) and 176 take the tree rewrite: 110 for a captured variable, 32 for a local trait, 4 for both, 23 for an outer path, 7 for a method lifted out of a constructor call. 11 units take the tree rewrite whole for a `ReferenceToBoxed`, which the exporter does not take. `DelayedInit` subclasses are flat: the rewrite asks the analysis's `logicallyEnclosingMember`, which already maps their template statements to the `delayedInit` placeholder.

## What stays scalac's

- The analysis, run once per unit before export, including its symbol writes (renames, `CAPTURED`, `PrivateLocal | FINAL`, proxy symbols entered in `decls`).
- `logicallyEnclosingMember`, the `free` and `proxies` maps and `proxyNames`: the flat rewrite reads them, keyed by `Symbol`.
- The info transform (`lifted`, captured-variable types), lazy and global as before.
- Symbol writes of the rewrite (owner changes, `LIFTED`, `decls enterUnique`, `updateInfo` with cloned parameters, `resetFlag(LOCAL | PRIVATE)` on static-owner references) are collected per class in scalac's order and applied after the fallback classes and before import. Under the check they are not applied but compared.

## How the rewrite works

While the analysis traverses a unit it lists, for each package and template body, the statements whose subtrees hold anything the rewrite changes (a local definition, a reference to a method or to a variable of another enclosure, a constructor of a local class, a body left as `Block(Nil, e)`, a block with lazy or module holders or an `EmptyTree` statement), in order, with a bit for statements that define a local class. Local definitions get the same mark by tree. The flat pass walks each member table against its body's list, so matching a member is a pointer comparison, not a hash lookup.

- An untouched top-level class is neither read nor imported: its tree is reused as it is.
- In a touched class, the classifying scan reads the header rows and the touched members only, and skips the rows of an untouched local definition. It marks the rows the rewrite changes and their ancestors, and returns the reasons the class cannot be done flat.
- A member with a marked row is rewritten into the member store and replaces its table entry. Unmarked subtrees are copied as a block.
- A local method is lifted by appending its chunk to its class's member table. If nothing inside it changes it is lifted in place: the table entry points at its rows in the method's original chunk, which the rewritten method no longer covers. Otherwise it is written into the chunk store of the next lift depth (a definition lifted out of a lifted definition goes one deeper), so it is written once and contiguously while the chunk it leaves is still open.
- A local class becomes a header chunk (class, template, parents, self) whose template gets a member table: its statements, in place when unmarked, then its proxy fields, then what was lifted into it. Its body rows are never copied unless they change.
- New rows: `Select(This(C), m)` and the `scala.Int.unbox` qualifier, proxy `Ident`s, proxy field `Select`s. Proxy parameter and field `ValDef`s are built as trees and carried as `OPAQUE` rows.
- Retyping runs only over rows of members that define a local class: `lifted` changes nothing else (`-Dscalac.flat.ll.verify=true` checks every skipped row). It writes `lifted(tpe)` into the type column and sets it in place on the tree the row was exported from, as the tree rewrite's `setType` does, so a row whose only change is a type stays unchanged and the importer reuses its tree. A class reference with a `this` prefix, the commonest type, skips the identity cache.

## Kernel changes (additive)

- `FlatBuf.unwrap(i)`: replace the last subtree by its only child.
- `FlatBuf.abandon(n)`: drop rows and open nodes after an abandoned class.
- `FlatBuf.reset()`: empty a reused buffer without nulling its rows; `clear` runs once at the end of the phase.
- `FlatBuf.moveTail(from, dst)`: move the last rows to another buffer (no longer used by this port).
- `LambdaLift.scala`: `computeFreeVars`, `free`, `proxies`, `proxyNames`, `liftedDefs`, `logicallyEnclosingMember`, `lifted` and `addFree` widened to `private[transform]`; `rewrite`, `rewriteTopLevel` and `checkLiftedDefsEmpty` added for the fallback and the check; the free-variable traverser records `touchedIn` and `touchedLocals` when the flat phase is on.

## What stands in the way

- Symbol and tree loads, not rows. What remains of the classifying scan is about 11 ns per row read, mostly the symbol of each `Ident`, `Apply` and definition (flags, owner, the `free` and `proxies` maps hashed by `Symbol`) and the identity hash of each local definition's tree. Facts as columns filled by the analysis would remove these loads, but the analysis traverses trees, not rows, and a node's row is not known to it; the alternatives are the analysis as a flat scan (it then writes facts by row) or an exporter that writes per-row facts the analysis left on symbols.
- Copying around holes. A touched method is copied whole, minus the lifted subtrees: 112k rows of enclosing methods are written so that lifted subtrees can leave them and a few `Ident`s can grow into `Select`s. Leaving the method in place needs a kernel row kind for a hole (a row whose `size` covers dead rows, skipped by every scan and by the importer) and in-place same-size edits; growing edits (`Ident` to `Select(This, m)`, added arguments) would still need a copy of the path above them. That changes every scanner, so it belongs to the kernel, not to this port.
- Retyping by row. Types are scalac's objects; deciding whether `lifted` changes one costs an identity-hash lookup per row of a member with a local class (about 120k lookups, 257k rows visited). A per-class table of the 2,713 changed types would be cheaper only with integer type columns.
- The fallback classes. Their tree rewrite costs twice their share of a whole tree rewrite (setup per class, code paths less warm).
- Order constraints were met by running scalac's analysis, not by reproducing it. The types of `Select`s of lifted methods depend on whether the method's definition was rewritten before the reference (it has its new info only then), so the flat rewrite keeps the new info per class and uses it for later references, as scalac's in-order mutation does.
- Under the check, the flat pass must not write symbols before the tree rewrite runs (the tree rewrite reads `isLocalToBlock` off owners it changes), so writes are deferred for both modes. That also means the flat rewrite reads symbols in their pre-rewrite state where scalac reads some mid-rewrite; on Pekko this made no difference.

## TODO

- Outer paths (19 classes) and captured variables (12): `outerPath` and the `*Ref` boxing, both typer calls in scalac.
- Local traits (36 partest classes), `STATIC` lifts from constructor calls (7), trait proxies, `ReferenceToBoxed` (11 units): none on Pekko; fall back.
- The analysis as a flat scan, then a per-class overlay for its symbol writes.
- A hole row kind in the kernel, so that a method that only loses lifted subtrees stays in place.
