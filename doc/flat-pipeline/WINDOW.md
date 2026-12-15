# One flat form across constructors, flatten, mixin and cleanup

Status: `-Yflat-window` runs the four flat phases over one export per unit, byte-identical on Pekko, the standard library, reflect and the compiler, and partest `pos`, `run` and `jvm` pass with it and with `-Yflat-check`. It beats scalac's four tree phases by a little: about 9 to 25 ms of about 145 ms on Pekko, which does not show in the whole compile on the laptop. Read `DESIGN.md` and the `ports/` notes first.

## What the window does

Each flat phase alone exports `unit.body` and imports its result, and export costs about one tree walk, so each was slower than the tree phase it replaces. Under `-Yflat-window` (which implies `-Yflat-constructors`, `-Yflat-flatten`, `-Yflat-mixin` and `-Yflat-cleanup`) a unit is exported once, at the start of constructors, and imported once, at the end of cleanup.

- **The kept form.** Per unit: the export, in a buffer sized from the source's length by a running rows-per-character estimate, and a store for the chunks the phases add or rebuild. The forms are held in a per-run map, so a run that stops early releases them. Phases stay phase-major over units, each in its own phase slot, so every symbol read sees the phase it sees today.
- **Tables are the class body.** Every phase reaches classes and members through member tables, as the ports already did; the `size` of a structural row is stale after flatten.
- **Chunks whose tree is stale.** Constructors rebuilds chunks (the primary constructor, emptied vals and accessors) whose rows keep the pre-phase tree as `orig`. Mixin hands each member's tree to scalac's code, so it imports such a chunk at its first read, and the rows of the chunk take the imported trees as their `orig`: the chunk then reads as a fresh export, and the window's last import reuses those trees. On Pekko that is 6,295 chunks (127k rows), 3.6 ms. Cleanup's member fallback does the same for the member it hands over.
- **Symbol-table writes** stay in the phase that makes them: constructors' owner changes, unlinks and attachments are made at the end of constructors' slot, as the port made them at its import. There is no overlay.
- **Fallback.** A class that takes the tree constructors is exported again from its transformed tree into the store, so flatten and mixin see its member table; if that export fails (a `DelayedInit` class gains a `delayedEndpoint` method with no parameter list), the unit is imported at the end of constructors and leaves the window, and each later phase exports it again or takes its tree phase, as without the window. A unit that falls back whole in mixin or cleanup after the pass has edited tables has its tables (and mixin's parent rows) restored from a snapshot taken before the pass, is imported, and takes the tree phase; the next phase exports it again. Flatten edits no table before it can fall back.
- **Phase-independent import.** A `THIS` row that constructors builds carries the class's name as constructors sees it, so importing it after flatten gives the same tree as importing it at constructors.
- **`-Yflat-check`** imports at every boundary for the comparison, keeps the form, and gives the imported tree to the next phase's tree run as its input.

## `unit.body` between the phases

Between the phases of the window `unit.body` is the tree from before the window: stale. Nothing in constructors, flatten, mixin or cleanup reads another unit's body, and the window imports at a boundary, drops the form and lets the next phase export again, whenever something else could read the tree there:

- the next phase in the chain is not the window's next phase: a plugin phase between two of them, `-Yskip`, `-Ystop-after` or `-Ystop-before` inside the window, the measurement phases of `-Ynoop-walk-after` and `-Yrelayout-trees`;
- `-Vprint` (`-Xprint`), `-Ycheck`, `-Vbrowse` or `-Yvalidate-pos` names the phase, or `-Yshow-syms` is on;
- the reporter has errors, which stops the run after the phase.

Tested on a small file: `-Vprint:flatten,mixin,cleanup` and `-Vprint:cleanup` print the same trees with the window as with the four separate flags (three exports and imports for the first, one for the second); `-Ycheck` at each of the four phases gives the same warnings as the unmodified compiler; `-Ystop-after:flatten` prints the flattened trees. Under `-Yflat-check` every boundary is imported.

## Correctness

- **Pekko** (423 units): `-Yflat-window` and `-Yflat-window -Yflat-check` give classfiles identical to the base build; 0 mismatches in each of the four phases; no unit leaves the window. The four separate flags, with and without `-Yflat-check`, are unchanged.
- **Library, reflect and compiler sources**, compiled by the quick compiler with no flags, with the four separate flags, with `-Yflat-window` and with `-Yflat-window -Yflat-check`: classfiles identical in all four settings, 0 mismatches. This covers the fallback paths Pekko does not reach: 182 library classes take the tree constructors and are exported again into the window, and one library unit falls back midway in mixin ("parents change in number") and is restored from its snapshot.
- **partest** `--pos --run --jvm` with `-Dscalac.flat.window=true`, with and without `-Dscalac.flat.check=true`: all pass. With the check, 0 mismatches in every phase. Over 8,852 compiler runs: 8,997 exports, 1,181 units leave the window at constructors (a fallback class that cannot be exported again), 5 are imported for a tree phase, none restored. The statistics file named by `-Dscalac.flat.log` has a `flat window:` line for each run, which is how to confirm the property took effect.

## Timing

On the laptop with other work running: indicative only. One JVM (JDK 21, `-Xmx6g`), Pekko compiled 12 times per setting with the four settings alternating each round; medians and ranges of compiles 4 to 12, from `-Yprofile-destination`. Two runs, the second with the settings in reverse order.

Settings: (a) scalac's default; (b) `-Yflatten-skip-types`, the fair tree baseline, since flatten's type walk is known to be removable; (c) the four flat flags, each phase exporting and importing on its own; (d) `-Yflat-window`.

Wall ms per phase, first run (second run in brackets, medians only):

| | (a) default | (b) skip-types | (c) four flags | (d) window |
|---|---|---|---|---|
| constructors | 28.1 (24.6-30.8) [29.7] | 28.3 (26.1-86.8) [27.3] | 42.7 (37.3-48.1) [43.7] | 40.3 (33.7-63.9) [42.7] |
| flatten | 45.1 (39.9-48.0) [46.4] | 3.9 (3.4-4.1) [3.9] | 20.8 (16.8-25.8) [23.4] | 1.9 (1.8-2.5) [2.1] |
| mixin | 81.9 (71.7-97.5) [84.4] | 82.6 (73.7-110.3) [80.4] | 74.4 (69.2-87.2) [76.8] | 61.7 (59.1-76.8) [66.0] |
| cleanup | 27.6 (23.4-30.3) [25.0] | 26.3 (21.3-45.3) [23.6] | 35.0 (28.0-41.8) [36.0] | 19.0 (18.2-19.6) [19.5] |
| sum of the four | 185.3 (160.3-203.1) [191.5] | 146.1 (131.6-185.3) [142.0] | 176.8 (157.2-187.9) [180.7] | 121.5 (112.9-159.0) [132.7] |
| whole compile | 3402 (3337-3461) [3410] | 3346 (3258-3383) [3323] | 3361 (3302-3469) [3388] | 3280 (3238-3381) [3324] |

Allocated MB (median, both runs agree within 2 MB in the phases):

| | (a) | (b) | (c) | (d) |
|---|---|---|---|---|
| constructors | 22 | 22 | 21 | 72 |
| flatten | 8 | 1 | 5 | 1 |
| mixin | 43 | 43 | 55 | 56 |
| cleanup | 8 | 8 | 9 | 7 |
| sum of the four | 82 | 75 | 91 | 136 |
| whole compile | 2018 | 2001 | 2018 | 2064 |

Where the window's time goes, from the in-phase `nanoTime` counters (medians of the two runs, ms):

| Part | (d) window | (c) same part, separate flags |
|---|---|---|
| Export, once (901k rows, about 24 ns per row) | 22 | 21 in each of the four phases |
| Constructors pass: classification, omittable scan, new rows, table edits | 15.5 | 15.5 |
| Constructors' symbol-table writes | 1.5 | 4.8 with its import |
| Uninitialised-read check on the trees | 1.6 | 1.6 |
| Flatten: table edits, static-module unlinks | 0.7 + 0.7 | 0.2 + 0.7 |
| Mixin member stage (scalac's symbol side), including the chunk imports | 36 | 29 |
| of which chunk imports of constructors' rebuilt members | 3.6 | |
| Mixin: building and typing the new definitions (scalac's code) | 16 | 15 |
| Mixin: table edits and export of the new chunks | 1.6 | 1.5 |
| Mixin: the rest (class guards, tree transformer setup) | about 9 | about 9 |
| Cleanup: scan in place | 12.2 | 9.0 |
| Cleanup: copying scan of the 382 members with a rewrite | 1.9 | 1.8 |
| Snapshots of the tables before mixin and cleanup | 1.1 | |
| Import, once (232k rows in stores) | 3.0 | about 1 in each phase |

Per unit the export buffer is sized from the source's length; on Pekko that allocates 1.41M rows for 0.90M written, about two thirds of the window's extra 60 MB.

## Evaluation

Measured:

- The window beats scalac's four tree phases with flatten's type walk removed (b) by 9 to 25 ms on Pekko, 6 to 17% of their 142 to 146 ms, in two runs. It beats the default (a) by 59 to 64 ms, 31 to 35%, but most of that is flatten's type walk, which (b) removes without any flat form.
- Per phase against (b): constructors is 13 to 15 ms slower, because the window's export is paid there (without it, 18 to 20 ms against 27 to 28); flatten 2 ms faster; mixin 15 to 20 ms faster; cleanup 4 to 7 ms faster.
- As a share of the whole compile, the four phases go from 4.3 to 4.4% (b) to 3.7 to 4.0% (d). The whole compile is 0 to 66 ms faster than (b), inside the run-to-run noise of 100 ms and more; this measurement does not resolve a whole-compile change.
- The window allocates about 60 MB more than (b) in its phases, 136 MB against 75, and about 45 to 60 MB more over the compile.
- Keeping the form costs locality: the cleanup scan takes 12.2 ms over rows exported three phases earlier against 9.0 ms right after its own export, and flatten's table edits 0.7 against 0.2 ms. The separate phases' exports leave their rows in cache for the pass that follows.

Where the remaining 120 to 133 ms go: scalac's own code that the window calls is about half (mixin's member stage about 32 ms, building and typing mixin's new definitions 16, mixin's class guards and setup about 9, the uninitialised-read check 1.6); the export is 22; the flat passes are about 33 (constructors 15.5, cleanup 14, flatten 1.4, mixin's edits 1.6); chunk imports, snapshots and the final import about 8.

The changes that would move it most, inferred and not measured:

- **The export.** 22 ms, a sixth of the window, and the only cost that grows with the number of rows rather than with the work the passes do. It is paid once whatever the window's width, so each phase added to the window divides it further; exporting from an earlier phase's output, or having that phase write rows, removes it. Sizing the buffers exactly (export into one reused buffer, then copy to fit, at the cost of a copy) would remove most of the extra allocation.
- **Mixin's definitions as rows.** Building trees for forwarders, accessors and fields, typing them with `TypeAssigner` and then exporting them costs 16 ms plus the export of 73k rows; they are a handful of fixed shapes whose rows could be written directly, as constructors writes its parameter copies. The member stage (about 32 ms) is symbol-table work that a flat form does not change.
- **Constructors' pass reading scalac symbols.** 15.5 ms for 3,948 classes, about 4 µs per class: `decls`, `memberType`, `<:<` and `enteringErasure` per val, `isSubClass` for each class. Not profiled; the scan for omittable accessors over whole method bodies is the other candidate.
- **Integer columns.** Four reference columns per row make each exported row pay four GC write barriers and 16 to 32 bytes; integer indices into per-unit tables would cut the export, the allocation and the scans' cache footprint together, and address the locality loss above.

Lambdalift at the front (inferred): lambdalift's tree phase takes 72 to 78 ms on Pekko here (2.9% of compiler-thread cycles in the profile the design cites, against 5.7% for the other four together). In a five-phase window the export moves before lambdalift and is still paid once, so whatever a flat lambdalift pass costs below 75 ms is saved outright: a pass as cheap as constructors' (15 to 20 ms) would save another 55 ms, more than the four phases save together now, and take the window to roughly a third below the tree phases. Two things make it dearer than constructors: before lambdalift, local classes are inside method bodies, so the export would have to give them member tables and lambdalift would have to move them into their class's table; and lambdalift rewrites references to free variables and lifted methods in many members, which in this form is a copying scan at 50 to 80 ns per copied row against 8 to 12 for a scan in place.

Verdict: one window over these four phases does beat scalac's four tree phases, but by a margin (9 to 25 ms, under 1% of the compile) that the laptop's whole-compile noise hides, and it pays 60 MB of allocation for it. Most of the window's time is scalac's mixin code, which the flat form does not change, plus one export. The window becomes worth having when it is wide enough that the export is a small share: with lambdalift, and later the phases after cleanup.
