# One flat form across the late phases

Status: `-Yflat-window` runs constructors, flatten, mixin and cleanup over one export per unit; `-Yflat-window6` runs all six flat phases, lambdalift to delambdafy, over one export per unit. Both are byte-identical on Pekko, the standard library, reflect and the compiler, and partest `pos`, `run` and `jvm` pass with each, with and without `-Yflat-check`. On Pekko (laptop, indicative) the four-phase window beats scalac's four tree phases by 9 to 25 ms of about 145; the six-phase window beats scalac's six tree phases by 16 to 38 ms of about 285, and neither shows in the whole compile. Read `DESIGN.md` and the `ports/` notes first.

## What the window does

Each flat phase alone exports `unit.body` and imports its result, and export costs about one tree walk, so each was slower than the tree phase it replaces. Under `-Yflat-window` (which implies `-Yflat-constructors`, `-Yflat-flatten`, `-Yflat-mixin` and `-Yflat-cleanup`) a unit is exported once, at the start of constructors, and imported once, at the end of cleanup.

- **The kept form.** Per unit: the export, in a buffer sized from the source's length by a running rows-per-character estimate, and a store for the chunks the phases add or rebuild. The forms are held in a per-run map, so a run that stops early releases them. Phases stay phase-major over units, each in its own phase slot, so every symbol read sees the phase it sees today.
- **Tables are the class body.** Every phase reaches classes and members through member tables, as the ports already did; the `size` of a structural row is stale after flatten.
- **Chunks whose tree is stale.** Constructors rebuilds chunks (the primary constructor, emptied vals and accessors) whose rows keep the pre-phase tree as `orig`. Mixin hands each member's tree to scalac's code, so it imports such a chunk at its first read, and the rows of the chunk take the imported trees as their `orig`: the chunk then reads as a fresh export, and the window's last import reuses those trees. On Pekko that is 6,295 chunks (127k rows), 3.6 ms. Cleanup's member fallback does the same for the member it hands over.
- **Symbol-table writes** stay in the phase that makes them: constructors' owner changes, unlinks and attachments are made at the end of constructors' slot, as the port made them at its import. There is no overlay.
- **Fallback.** A class that takes the tree constructors is exported again from its transformed tree into the store, so flatten and mixin see its member table; if that export fails (a `DelayedInit` class gains a `delayedEndpoint` method with no parameter list), the unit is imported at the end of constructors and leaves the window, and each later phase exports it again or takes its tree phase, as without the window. A unit that falls back whole in mixin or cleanup after the pass has edited tables has its tables (and mixin's parent rows) restored from a snapshot taken before the pass, is imported, and takes the tree phase; the next phase exports it again. Flatten edits no table before it can fall back.
- **Phase-independent import.** A `THIS` row that constructors builds carries the class's name as constructors sees it, so importing it after flatten gives the same tree as importing it at constructors.
- **`-Yflat-check`** imports at every boundary for the comparison, keeps the form, and gives the imported tree to the next phase's tree run as its input.

## Six phases: `-Yflat-window6`

`-Yflat-window6` (system property `scalac.flat.window6`) implies the six flat flags and widens the window to lambdalift at the front and delambdafy at the back: one export at the start of lambdalift, one import at the end of delambdafy. Everything above holds for the middle four. With `-Ydelambdafy:inline` delambdafy does nothing and the window ends at cleanup.

- **Lambdalift's result as a fresh export.** Lambdalift runs scalac's analysis on `unit.body` (still current, as lambdalift is first), then its flat rewrite over the kept form, with its member store as the form's store and a lifted-definition store per unit. At the end of its slot the window makes the form read as an export of lambdalift's result, because constructors reads trees (`orig`) as well as rows: each chunk the rewrite changed is imported with lambdalift's retyping importer and adopted, and the classes and packages around it take the imported trees as their `orig`. A chunk in which lambdalift carried a tree as an opaque row (a proxy parameter or field, a static qualifier) is exported again into the store, since constructors reads those rows' symbols. On Pekko that is 13,139 chunks (368k rows), 2,202 of them exported again, 10 to 12 ms.
- **Classes that take lambdalift's tree rewrite** (31 on Pekko, for an outer path or a captured variable) are exported again from their rewritten tree into the store and replace their package table entry; if one cannot be exported the unit leaves the window after lambdalift. Under `-Yflat-check` those trees come from the whole-unit tree rewrite.
- **A class's rows are not its members.** After lambdalift a lifted class is a header chunk whose members are found only through its table, so constructors' scan for omittable fields follows nested classes' tables rather than their rows.
- **Delambdafy reads the kept form.** A row an earlier phase built has no tree: delambdafy imports such a row where it reads one (an outer argument, a reference it renames), and retypes its type column when it makes a lambda body static. The function itself is read from its row's tree, as no earlier phase changes a function's attributes or parameters. The window's last import is delambdafy's own, which rebuilds templates without symbol, type or position, and keeps the lambda factory calls' `LambdaMetaFactoryCapable` attachments, which ride on the trees scalac built for them. Positions that cleanup makes transient are dropped after that import.
- Statistics are reset in the window's first phase and the `flat window:` line is written by its last; the line counts the units kept from the first phase to the last.

## `unit.body` between the phases

Between the phases of the window `unit.body` is the tree from before the window: stale. Nothing in the window's phases reads another unit's body, and the window imports at a boundary, drops the form and lets the next phase export again, whenever something else could read the tree there:

- the next phase in the chain is not the window's next phase: a plugin phase between two of them, `-Yskip`, `-Ystop-after` or `-Ystop-before` inside the window, the measurement phases of `-Ynoop-walk-after` and `-Yrelayout-trees`;
- `-Vprint` (`-Xprint`), `-Ycheck`, `-Vbrowse` or `-Yvalidate-pos` names the phase, or `-Yshow-syms` is on;
- the reporter has errors, which stops the run after the phase.

Tested on a small file: `-Vprint:flatten,mixin,cleanup` and `-Vprint:cleanup` print the same trees with the window as with the four separate flags (three exports and imports for the first, one for the second); `-Ycheck` at each of the four phases gives the same warnings as the unmodified compiler; `-Ystop-after:flatten` prints the flattened trees. Under `-Yflat-check` every boundary is imported.

## Correctness

- **Pekko** (423 units): `-Yflat-window` and `-Yflat-window -Yflat-check` give classfiles identical to the base build; 0 mismatches in each of the four phases; no unit leaves the window. The four separate flags, with and without `-Yflat-check`, are unchanged.
- **Library, reflect and compiler sources**, compiled by the quick compiler with no flags, with the four separate flags, with `-Yflat-window` and with `-Yflat-window -Yflat-check`: classfiles identical in all four settings, 0 mismatches. This covers the fallback paths Pekko does not reach: 182 library classes take the tree constructors and are exported again into the window, and one library unit falls back midway in mixin ("parents change in number") and is restored from its snapshot.
- **`-Yflat-window6`** on Pekko, alone and with `-Yflat-check`: classfiles identical to the base build, 0 mismatches and 0 symbol writes that differ in each of the six phases, all 423 units kept from lambdalift to delambdafy. `-Yflat-window` and the six separate flags, with and without the check, are unchanged. On the library, reflect and compiler sources `-Yflat-window6` alone and with the check gives classfiles identical to no flags, 0 mismatches; there lambdalift sends 25, 23 and 88 classes to its tree rewrite (captured variables, outer paths, `DelayedInit`), which the window exports again, and the library unit that mixin restores from its snapshot takes the tree mixin as under `-Yflat-window`.
- **partest** `--pos --run --jvm` with `-Dscalac.flat.window6=true`, with and without `-Dscalac.flat.check=true`: all 4,088 pass. With the check, 0 mismatches and 0 differing symbol writes in all six phases. Over 8,851 compiler runs: 9,021 exports, 7,770 units kept from lambdalift to delambdafy, 1,181 leave the window at constructors (a fallback class that cannot be exported again, the `DelayedInit` case), 17 are imported for a tree phase, none restored. Lambdalift sends 1,404 classes (of 19,829) to its tree rewrite, mostly `DelayedInit` (1,229 with a reason that includes it), captured variables (114), local traits (36), outer paths (22), lifts from a constructor call (7); 11 units fall back whole for `ReferenceToBoxed`. Delambdafy's 1,184 whole-unit fallbacks are the units that left the window, which export again and meet the `DefDef` the exporter does not take.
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

Verdict: one window over these four phases does beat scalac's four tree phases, but by a margin (9 to 25 ms, under 1% of the compile) that the laptop's whole-compile noise hides, and it pays 60 MB of allocation for it. Most of the window's time is scalac's mixin code, which the flat form does not change, plus one export. The six-phase window below is the wider form.

## Six-phase timing

Same harness and laptop, with other sessions running (load average 10 to 17): indicative only. One JVM, Pekko compiled 12 times per setting with five settings alternating each round; medians and ranges of compiles 4 to 12. Two runs, the second in reverse order.

Settings: (a) scalac's default; (b) `-Yflatten-skip-types`, the fair tree baseline; (c) the six flat flags, each phase exporting and importing on its own; (d) `-Yflat-window` with `-Yflat-lambdalift` and `-Yflat-delambdafy`, which export and import on their own; (e) `-Yflat-window6`.

Wall ms per phase, first run (second run's medians in brackets):

| | (a) default | (b) skip-types | (c) six flags | (d) window + flat lambdalift, delambdafy | (e) window6 |
|---|---|---|---|---|---|
| lambdalift | 80.5 (73.0-90.8) [88.6] | 83.0 (75.2-92.6) [80.1] | 92.2 (79.5-171.5) [93.8] | 87.2 (80.0-103.2) [91.2] | 95.4 (83.8-153.1) [99.7] |
| constructors | 28.8 (25.5-33.8) [39.8] | 30.6 (29.0-33.2) [30.5] | 45.5 (38.1-77.2) [46.8] | 40.8 (34.9-45.8) [41.3] | 21.3 (19.8-26.4) [21.4] |
| flatten | 46.9 (40.3-58.7) [50.8] | 4.5 (4.2-4.7) [4.2] | 25.4 (17.9-44.0) [26.3] | 2.0 (1.9-3.2) [2.1] | 2.1 (1.8-4.2) [2.3] |
| mixin | 88.3 (75.5-101.6) [87.1] | 95.5 (84.7-108.1) [90.3] | 83.8 (73.9-162.2) [86.4] | 68.9 (61.6-88.7) [65.2] | 69.8 (60.8-82.2) [66.4] |
| cleanup | 29.0 (23.8-39.5) [31.1] | 31.0 (22.1-33.3) [29.9] | 38.0 (31.2-58.8) [43.2] | 19.9 (19.2-30.4) [20.5] | 17.0 (15.8-21.0) [17.7] |
| delambdafy | 42.3 (36.3-67.8) [45.2] | 46.7 (38.8-56.6) [44.6] | 58.1 (48.3-67.4) [62.8] | 59.8 (46.9-76.0) [57.9] | 40.9 (33.8-54.7) [41.2] |
| sum of the six | 308.1 (283.8-373.5) [335.2] | 288.2 (277.0-307.3) [282.3] | 354.8 (301.5-571.8) [360.4] | 285.7 (244.7-324.5) [274.7] | 250.4 (223.6-299.2) [266.3] |
| whole compile | 3784 (3509-4383) [4036] | 3918 (3491-4135) [3759] | 4152 (3539-4507) [3852] | 3952 (3472-4478) [4008] | 3799 (3272-4298) [4137] |

Allocated MB (median; the two runs agree within 2 MB):

| | (a) | (b) | (c) | (d) | (e) |
|---|---|---|---|---|---|
| lambdalift | 21 | 21 | 35 | 35 | 108 |
| constructors | 22 | 22 | 19 | 70 | 20 |
| flatten | 8 | 1 | 5 | 1 | 1 |
| mixin | 43 | 43 | 56 | 57 | 58 |
| cleanup | 8 | 8 | 9 | 7 | 6 |
| delambdafy | 15 | 15 | 34 | 34 | 27 |
| sum of the six | 118 | 111 | 157 | 204 | 220 |
| whole compile | 2041 | 2034 | 2086 | 2122 | 2136 |

Where the six-phase window's time goes, from the in-phase `nanoTime` counters (medians, first run [second run], ms), split into flat row work, scalac code the passes call, and conversion:

| Part | ms | Kind |
|---|---|---|
| Export, once (1.01M rows, including 1.8 ms exporting lambdalift's tree-rewritten classes and opaque chunks again) | 15.6 [15.3] | conversion |
| Lambdalift: scalac's analysis (free variables, renaming, proxies) | 28.5 [30.0] | scalac |
| Lambdalift: flat pass (classifying scan 13.0 [14.0], rewrite and retyping, symbol lookups throughout) | 32.9 [35.1] | rows |
| Lambdalift: tree rewrite of the 31 fallback classes | 8.0 [7.6] | scalac |
| Lambdalift: imports and adoption of the changed chunks | 10.8 [11.8] | conversion |
| Constructors pass | 16.3 [16.4] | rows |
| Constructors: symbol-table writes, uninitialised-read check | 4.4 [4.5] | scalac |
| Flatten: table edits, static-module unlinks | 1.6 [1.7] | rows |
| Mixin member stage, including chunk imports of constructors' rebuilt members (3.9 [3.9]) | 39.0 [37.5] | scalac |
| Mixin: building and typing new definitions | 16.5 [16.7] | scalac |
| Mixin: table edits and chunk export | 1.8 [1.7] | rows |
| Mixin: the rest (class guards, transformer setup, snapshot) | about 12 | scalac |
| Cleanup: scan in place, copying scan | 14.7 [15.3] | rows |
| Delambdafy: this-reference analysis, scan in place, copying scan without scalac's part | 20.8 [20.6] | rows |
| Delambdafy: scalac building and typing factory calls and bridges | 12.9 [13.7] | scalac |
| Import, once, with delambdafy's importer | 5.1 [5.3] | conversion |

Totals, first run: about 117 ms in scalac code the passes call, about 88 ms of flat row work, about 35 ms of conversion (export 15.6, imports and adoption 20), of 250.

## Six-phase evaluation

Measured:

- The six-phase window beats scalac's six tree phases with flatten's type walk removed (b): 250 against 288 ms in the first run (38 ms, 13%), 266 against 282 in the second (16 ms, 6%). It beats the four-phase window with separate flat lambdalift and delambdafy (d) by 35 and 8 ms. It beats scalac's default (a) by 58 and 69 ms, most of which is flatten's type walk.
- Per phase against (b): lambdalift is 12 to 20 ms slower (95 to 100 against 80 to 83), constructors 9 ms faster (the export moved to lambdalift), flatten 2 ms faster, mixin 24 ms faster, cleanup 12 to 14 ms faster, delambdafy 3 to 6 ms faster.
- The whole compile does not resolve the difference: its run-to-run range is 800 ms and more under this load.
- The window allocates about 110 MB more than (b) in its six phases (220 against 111), most of it in lambdalift's slot: the export buffer sized for the whole unit and the trees adopted after lambdalift.
- Widening from four phases to six removes two exports (lambdalift's 13 ms, delambdafy's 22 to 25 ms) and two imports, and costs 11 to 12 ms of adoption after lambdalift. The export is now 6% of the window.

Where the remaining 250 to 266 ms go: half is scalac code that the flat passes call (lambdalift's analysis 29, mixin's member stage, definitions and setup about 64, delambdafy's lambda building 13, the fallback tree rewrite 8); a third is flat row work, of which lambdalift's pass is the largest single part (33 to 35 ms, more than constructors and cleanup together) and is bound by symbol lookups rather than rows; conversion is about 35 ms.

The changes that would move it most, inferred and not measured:

- **Lambdalift without trees.** Its slot is the one phase the window makes slower than scalac's. The analysis (29 ms) walks trees before the flat pass and the classifying scan (13 to 14 ms) asks each row's symbol for flags, owners and set membership; facts the analysis records per symbol, read by the scan from a side table, would cut both (another session is working on that). The adoption after lambdalift (11 to 12 ms) exists because constructors reads trees: the uninitialised-read check, the class trees of its fallbacks and a position; if those read rows, and lambdalift wrote proxy parameters and fields as rows rather than opaque trees, the adoption and its allocation go.
- **Mixin's definitions as rows** (16.5 ms building and typing, plus their export), as in the four-phase evaluation. The member stage (37 to 39 ms) is symbol-table work the flat form does not change.
- **Export buffers sized exactly**, or exported into one reused buffer and copied to fit: most of the extra allocation.

Verdict: the six-phase window does beat scalac's six tree phases, by 6 to 13% of their time on Pekko, about 0.4 to 1% of the compile, which the laptop cannot resolve in whole-compile time; it allocates about 110 MB more for it. The gain is all in the five phases after lambdalift; lambdalift's slot is 12 to 20 ms slower than its tree phase, and fixing that is the next step that pays.
