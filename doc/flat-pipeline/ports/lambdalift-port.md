# Lambdalift as a flat rewrite

`-Yflat-lambdalift` (`transform/FlatLambdaLift.scala`) replaces lambdalift's tree rewrite with a rewrite over flat rows, per top-level class. scalac's analysis (`computeFreeVars`: free variables, calls, the fixpoint, renaming, proxy creation) runs unchanged on the trees first, so fresh names and the order of added parameters are scalac's by construction. A class the flat rewrite does not handle takes scalac's rewrite on its own, with the same `LambdaLifter` instance. `-Yflat-check` also runs the tree rewrite over the whole unit, compares trees node by node and compares the flat pass's symbol writes with those the tree rewrite made.

## Result on Pekko

- 0 mismatches under `-Yflat-check`, classfiles byte-identical to the unmodified compiler's, alone and with all five flat phases (`-Yflat-lambdalift -Yflat-constructors -Yflat-flatten -Yflat-mixin -Yflat-cleanup`, with and without the check).
- Top-level classes: 1,747 of 1,778 flat (1,089 of them untouched: no row read beyond the classifying scan, nothing copied), 31 on the tree rewrite: 19 for an outer path, 12 for a captured variable.
- Units: 395 all flat, 23 mixed, 5 all tree; no unit falls back whole.
- Rows: 820,297 in flat classes, 61,545 in tree classes. 2,259 members are rewritten; they hold 405,653 input rows, and 217,813 rows are written (to the member store and the lifted-definition store). Everything else stays in place.
- Lifted: 1,460 methods in place (their rows never move), 1,508 methods copied, 1,205 classes. 51,554 rows retyped, 4,392 method references, 4,969 proxy references, 2,257 free arguments, 2,152 free parameters, 370 `Block(Nil, e)` bodies unwrapped.

Timing of one cold compile on the busy laptop (indicative only): analysis 56 ms, export 32 ms, flat pass 126 ms (of which the classifying scan 40 ms), import 23 ms, tree rewrite of the 31 fallback classes 38 ms; the whole phase 280 ms. For comparison, the tree rewrite of all units in the check run took 105 to 108 ms after the same analysis, so the flat phase is slower than the tree phase it replaces, before any fusion.

## What stays scalac's

- The analysis, run once per unit before export, including its symbol writes (renames, `CAPTURED`, `PrivateLocal | FINAL`, proxy symbols entered in `decls`).
- `logicallyEnclosingMember`, the `free` and `proxies` maps and `proxyNames`: the flat rewrite reads them, keyed by `Symbol`.
- The info transform (`lifted`, captured-variable types), lazy and global as before.
- Symbol writes of the rewrite (owner changes, `LIFTED`, `decls enterUnique`, `updateInfo` with cloned parameters, `resetFlag(LOCAL | PRIVATE)` on static-owner references) are collected per class in scalac's order and applied after the fallback classes and before import. Under the check they are not applied but compared.

## How the rewrite works

A classifying scan over each top-level class's rows marks the rows the rewrite changes (local definitions, method `Ident`s, free-variable `Ident`s, applications of methods with free variables, definitions with proxies, bodies left as `Block(Nil, e)`, blocks with lazy or module holders) and their ancestors, and returns the reasons the class cannot be done flat. Unmarked subtrees are copied as a block or left in place.

- A member with a marked row is rewritten into the member store and replaces its table entry.
- A local method is lifted by appending its chunk to its class's member table. If nothing inside it changes it is lifted in place: the table entry points at its rows in the method's original chunk, which the rewritten method no longer covers. Otherwise it is rewritten into the member store and then moved to the lifted-definition store (copied twice).
- A local class becomes a header chunk (class, template, parents, self) whose template gets a member table: its statements, in place when unmarked, then its proxy fields, then what was lifted into it. Its body rows are never copied unless they change.
- New rows: `Select(This(C), m)` and the `scala.Int.unbox` qualifier, proxy `Ident`s, proxy field `Select`s. Proxy parameter and field `ValDef`s are built as trees and carried as `OPAQUE` rows.
- Retyping writes `lifted(tpe)` into the type column of every row of a rewritten or lifted chunk, through an identity cache, and marks the row and its ancestors changed; the importer then sets the type on the reused tree in place, which is what the tree rewrite's `setType` does.

## Kernel changes (additive)

- `FlatBuf.unwrap(i)`: replace the last subtree by its only child.
- `FlatBuf.moveTail(from, dst)`: move the last rows to another buffer.
- `FlatBuf.abandon(n)`: drop rows and open nodes after an abandoned class.
- `FlatLambdaLift`'s own `FlatTrees` overrides `importTree` to set a changed type column on the imported tree and to reuse a leaf marked changed only for its type. Not moved into `FlatTrees`, so the other ports are unaffected.
- `LambdaLift.scala`: `computeFreeVars`, `free`, `proxies`, `proxyNames`, `liftedDefs`, `logicallyEnclosingMember`, `lifted` and `addFree` widened to `private[transform]`; `rewrite`, `rewriteTopLevel` and `checkLiftedDefsEmpty` added for the fallback and the check.

## What was hard or wrong in the design

- The pass is bound by symbol lookups, not by rows. Every `Ident` asks the symbol for its flags and owner and tests membership in the set of free variables; every `Apply` looks its callee up in the `free` map; every free-variable reference walks the owner chain (`logicallyEnclosingMember`, `skipConstructor.owner`) and searches the proxy list by name. The classifying scan, which only reads, is a third of the pass and touches every row of every class, the 61% that need nothing included. Integer columns alone would not change this; the facts the scan needs (is local, is a method, is free, has free arguments) would have to be columns or a per-class side table filled by the analysis.
- A lifted subtree can leave a method's chunk without copying: the member table points at it where it is. The method cannot: its chunk is contiguous, so the method is copied around the hole. Members with a change hold 405,653 of the 820,297 rows of flat classes (49%), because lambdas are in many methods; 217,813 rows are written, the rest stay in place as lifted methods and local-class statements.
- Retyping sits badly with "unchanged members are not touched" only in appearance: on Pekko every changed type is in a member that is copied anyway or in a lifted chunk (verified with `-Dscalac.flat.ll.verify=true`: no untouched class or member has a type the map changes). But the importer must then mutate the reused trees' types in place, as scalac does, so a flat result still writes to scalac's trees. With per-class type tables, retyping would be 2,713 table entries instead of 51,554 rows.
- Order constraints were met by running scalac's analysis, not by reproducing it. The types of `Select`s of lifted methods depend on whether the method's definition was rewritten before the reference (it has its new info only then), so the flat rewrite keeps the new info per class and uses it for later references, as scalac's in-order mutation does.
- Under the check, the flat pass must not write symbols before the tree rewrite runs (the tree rewrite reads `isLocalToBlock` off owners it changes), so writes are deferred for both modes. That also means the flat rewrite reads symbols in their pre-rewrite state where scalac reads some mid-rewrite; on Pekko this made no difference.

## TODO

- Outer paths (19 classes) and captured variables (12): `outerPath` and the `*Ref` boxing, both typer calls in scalac.
- Trait proxies, `DelayedInit`, `STATIC` lifts from constructor calls, `ReferenceToBoxed`: none on Pekko; they fall back, and partest `pos`, `run` and `jvm` pass with them under `-Yflat-window6` and the check (`WINDOW.md`).
- The analysis as a flat scan, then a per-class overlay for its symbol writes.
