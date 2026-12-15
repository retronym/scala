# Mixin on the flat form

`-Yflat-mixin` does mixin's tree stage as member-table edits. The member stage stays on symbols, unchanged. The definitions mixin adds are built by the tree phase's own code, exported as new chunks, and inserted at the head of the class's table; a statement the tree phase replaces (a super accessor given a body, a `$lzycompute` method given its null assignments) is rebuilt by that same code and its chunk replaced. Parent rows of each template are rewritten in place as fresh `TypeTree`s at the template's position, as the tree phase does. No body row is scanned on the flat side.

## Result on Pekko

Same corpus and settings as the other ports. One cold run of each on a busy laptop; timings are indicative only.

- `-Yflat-mixin -Yflat-check`: 423 units flat, 0 fell back, 0 mismatches; classfiles identical to the default compile.
- `-Yflat-flatten -Yflat-mixin -Yflat-cleanup -Yflat-check`: 0 mismatches in each port; classfiles identical.
- `-Yflat-mixin` alone: 4,220 classes; 7,136 definitions inserted (73,358 new rows), 26 chunks replaced (21 `$lzycompute`, 5 existing super accessors), 0 removed, 8,468 parent rows set, 95,961 table entries read (the first row's `orig` only; each table is read twice). Mixin phase 284 ms: export 37 ms, member stage 119 ms, definitions built 79 ms, table edits and chunk export 9 ms, import 5 ms.

## What the port needed

- From the kernel: nothing new. `Members.insert`, `set` and `remove`, `exportTree` into the unit's buffer for a new chunk, and the importer returning a clean row's `orig` were enough. A replaced parent row is a `TYPETREE` row marked dirty with a `Position` as its `orig`, which the importer already turns into a fresh positioned `TypeTree`.
- From `Mixin.scala`: the tree phase's template work split into steps both paths call (`enterTemplate`, `nullLazyFields`, `templateEdits`, `markStaticImpls`). `templateEdits` returns the definitions to prepend and, for each statement, its replacement, itself, or null if dropped; `addNewDefs` is now that list flattened, so the tree phase is the same code.

## Still tree-side

- The member stage (symbols, scopes, names, required interfaces), as planned.
- Building and typing the new definitions (`TypeAssigner`, and `localTyper` for the 86 super-accessor bodies). Their rows are exported from the typed trees.
- `lazyValNullables`, which walks the bodies of the 51 classes with a lazy member, and the rebuilt `$lzycompute` methods.
- Units that may refer to a field of a trait take the tree phase: a field in a trait's table, or a base trait declaring a parameter accessor or an early definition. Also a class nested in a class's table. None on Pekko.

## One export across flatten, mixin and cleanup

`-Yflat-window` does this, with constructors at the front; `../WINDOW.md` says how each point below is met.

Each port today exports `unit.body` at the start of its phase and imports at the end. Handing one flat form through all three looks possible for units no port falls back on; this is read from the code, not run.

- Flatten to mixin works as the forms are: flat flatten moves table entries and writes no rows, so every chunk's first row still has its tree as `orig`, which is what flat mixin hands to scalac's code. Classes arrive in the package table in tree flatten's order (its check matched node by node).
- Mixin to cleanup works as the forms are: mixin's new chunks are exports of typed trees with no dirty rows, and the dirty parent rows are header rows, which cleanup's driver scans without rewriting.

What assumes a fresh export:

- Flatten and cleanup return the old `unit.body` when they changed nothing (`lifted == lifted0`, `!driver.scanUnit(...)`). After an earlier flat phase that is stale; they need a unit-level "changed since export" bit (any `Members.changed`) and must import when it is set.
- Mixin reads each member's current tree from the chunk's first-row `orig`, and the template's position and the class from the header rows. That holds after flatten but not after a port that redoes a member through the driver's scratch buffer (dirty rows): such a member would have to be imported before mixin hands it to scalac's code. Cleanup runs after mixin, so the order flatten, mixin, cleanup does not meet this; a constructors or lambdalift port ahead of mixin would.
- Fallback is per phase and per unit, on `unit.body`. In a shared window a fallback in mixin or cleanup means import, tree phase, re-export.
- `-Yflat-check` compares against the tree phase run on `unit.body`, so a check per phase needs an import at each boundary.
- Each port owns its buffer and resets it per unit. Sharing means the buffer of every unit stays alive from flatten's turn to cleanup's (all units go through one phase before the next), or the three phases run unit by unit, which has not been checked against mixin's member stage completing superclasses in other units.
