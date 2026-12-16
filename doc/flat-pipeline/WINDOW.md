# One flat form across the late phases

Status: `-Yflat-window` runs constructors, flatten, mixin and cleanup over one export per unit; `-Yflat-window6` runs all six flat phases, lambdalift to delambdafy, over one export per unit; `-Yflat-window7` adds posterasure at the front, so the export is paid in posterasure's slot (`ports/posterasure-port.md`). The first two are byte-identical on Pekko, the standard library, reflect and the compiler, and partest `pos`, `run` and `jvm` pass with each, with and without `-Yflat-check`. On Pekko (laptop, indicative) the four-phase window beats scalac's four tree phases by 9 to 25 ms of about 145; the six-phase window beats scalac's six tree phases by 64 to 69 ms of 274 to 332; the seven-phase window takes 204 ms against 220 for the six-phase window with tree posterasure and 312 for the seven tree phases (all `-no-specialization`); none shows in the whole compile. `-Yflat-window7` is byte-identical on Pekko and the library, reflect and compiler sources with 0 mismatches; the compiler's test suite has not been run with it. The six- and seven-phase windows run unit by unit by default, and phase by phase under `-Yflat-phase-major` (`PARALLEL.md`): byte-identical on the same corpora in both orders, unit-major order holds 76,125 rows in kept forms at most on Pekko against 1.24 million phase-major and about 57 to 64 MB less heap through the window, and is level to 8% faster. Read `DESIGN.md` and the `ports/` notes first. `-Yflat-window-pre` is a second window before erasure over uncurry, fields, tailcalls and, under `-no-specialization`, explicitouter, with uncurry as its exporter (`ports/pre-erasure.md`, `ports/uncurry-port.md`): byte-identical on the four corpora, 174 ms against 245 for the tree phases on Pekko (laptop), about 45 ms in a compile of about 1.95 s to posterasure, within the noise. Erasure stays on trees between the two windows: joining them through a flat erasure was measured to save 5 to 15 ms (`ports/erasure.md`).

## What the window does

Each flat phase alone exports `unit.body` and imports its result, and export costs about one tree walk, so each was slower than the tree phase it replaces. Under `-Yflat-window` (which implies `-Yflat-constructors`, `-Yflat-flatten`, `-Yflat-mixin` and `-Yflat-cleanup`) a unit is exported once, at the start of constructors, and imported once, at the end of cleanup.

- **The kept form.** Per unit: the export, in a buffer sized from the source's length by a running rows-per-character estimate, and a store for the chunks the phases add or rebuild. The forms are held in a per-run map, so a run that stops early releases them. The four-phase window runs phase-major, each phase in its own slot; the six- and seven-phase windows run unit-major unless `-Yflat-phase-major` is given, each pass still run at its own phase. Either way every symbol read sees the phase it sees today.
- **Tables are the class body.** Every phase reaches classes and members through member tables, as the ports already did; the `size` of a structural row is stale after flatten.
- **Chunks whose tree is stale.** Constructors rebuilds chunks (the primary constructor, emptied vals and accessors) whose rows keep the pre-phase tree as `orig`. Mixin hands each member's tree to scalac's code, so it imports such a chunk at its first read, and the rows of the chunk take the imported trees as their `orig`: the chunk then reads as a fresh export, and the window's last import reuses those trees. On Pekko that is 6,295 chunks (127k rows), 3.6 ms. Cleanup's member fallback does the same for the member it hands over.
- **Symbol-table writes** stay in the phase that makes them: constructors' owner changes, unlinks and attachments are made at the end of constructors' slot, as the port made them at its import. There is no overlay.
- **Fallback.** A class that takes the tree constructors is exported again from its transformed tree into the store, so flatten and mixin see its member table; if that export fails (a `DelayedInit` class gains a `delayedEndpoint` method with no parameter list), the unit is imported at the end of constructors and leaves the window, and each later phase exports it again or takes its tree phase, as without the window. A unit that falls back whole in mixin or cleanup after the pass has edited tables has its tables (and mixin's parent rows) restored from a snapshot taken before the pass, is imported, and takes the tree phase; the next phase exports it again. Flatten edits no table before it can fall back.
- **Phase-independent import.** A `THIS` row that constructors builds carries the class's name as constructors sees it, so importing it after flatten gives the same tree as importing it at constructors.
- **`-Yflat-check`** imports at every boundary for the comparison, keeps the form, and gives the imported tree to the next phase's tree run as its input.

## Six phases: `-Yflat-window6`

`-Yflat-window6` (system property `scalac.flat.window6`) implies the six flat flags and widens the window to lambdalift at the front and delambdafy at the back: one export at the start of lambdalift, one import at the end of delambdafy. Everything above holds for the middle four. With `-Ydelambdafy:inline` delambdafy does nothing and the window ends at cleanup.

- **Lambdalift's result as a fresh export.** Lambdalift runs scalac's analysis on `unit.body` (still current, as lambdalift is first), then its flat rewrite over the kept form, with its member store as the form's store and a lifted-definition store per unit. At the end of its slot the window makes the form read as an export of lambdalift's result, because constructors reads trees (`orig`) as well as rows: each chunk the rewrite changed is imported with lambdalift's retyping importer and adopted, and the classes and packages around it take the imported trees as their `orig`. A chunk in which lambdalift carried a tree as an opaque row (a proxy parameter or field, a static qualifier) is exported again into the store, since constructors reads those rows' symbols. On Pekko that is 5,574 chunks (209k rows), 2,202 of them exported again, 7 to 10 ms.
- **Classes that take lambdalift's tree rewrite** (31 on Pekko, for an outer path or a captured variable) are exported again from their rewritten tree into the store and replace their package table entry; if one cannot be exported the unit leaves the window after lambdalift. Under `-Yflat-check` those trees come from the whole-unit tree rewrite.
- **A class's rows are not its members.** After lambdalift a lifted class is a header chunk whose members are found only through its table, so constructors' scan for omittable fields follows nested classes' tables rather than their rows.
- **Untouched classes and in-place retyping.** Lambdalift does not read a top-level class its analysis found nothing to rewrite in, and retypes rows by setting the type on their trees as well as in the type column; both leave rows that read as an export of lambdalift's result, so adoption passes over them.
- **A lifted block expression.** When the expression of a block is a local definition that lambdalift lifts, as specialization leaves local methods, the block keeps an `EmptyTree` row as its expression.
- **Delambdafy reads the kept form.** A row an earlier phase built has no tree: delambdafy imports such a row where it reads one (an outer argument, a reference it renames), and retypes its type column when it makes a lambda body static. The function itself is read from its row's tree, as no earlier phase changes a function's attributes or parameters. The window's last import is delambdafy's own, which rebuilds templates without symbol, type or position, and keeps the lambda factory calls' `LambdaMetaFactoryCapable` attachments, which ride on the trees scalac built for them. Positions that cleanup makes transient are dropped after that import.
- Statistics are reset in the window's first phase and the `flat window:` line is written by its last; the line counts the units kept from the first phase to the last.

## Seven phases: `-Yflat-window7`

`-Yflat-window7` (system property `scalac.flat.window7`) implies `-Yflat-posterasure` and `-Yflat-window6`, and exports each unit at the start of posterasure. Posterasure retypes trees as the export reaches them, so their rows are written with posterasure's types, and makes its rewrites as reference rows (`DESIGN.md`), which lambdalift follows; at the end of lambdalift's slot the members that hold one are copied without them, so constructors and later phases read plain rows. Under `-Xasync` the async phase sits between posterasure and lambdalift and the window ends after posterasure.

## `unit.body` between the phases

Between the phases of the window `unit.body` is the tree from before the window: stale. Nothing in the window's phases reads another unit's body, and the window imports at a boundary, drops the form and lets the next phase export again, whenever something else could read the tree there:

- the next phase in the chain is not the window's next phase: a plugin phase between two of them, `-Yskip`, `-Ystop-after` or `-Ystop-before` inside the window, the measurement phases of `-Ynoop-walk-after` and `-Yrelayout-trees`;
- `-Vprint` (`-Xprint`), `-Ycheck`, `-Vbrowse` or `-Yvalidate-pos` names the phase, or `-Yshow-syms` is on;
- the reporter has errors, which stops the run after the phase.

Tested on a small file: `-Vprint:flatten,mixin,cleanup` and `-Vprint:cleanup` print the same trees with the window as with the four separate flags (three exports and imports for the first, one for the second); `-Ycheck` at each of the four phases gives the same warnings as the unmodified compiler; `-Ystop-after:flatten` prints the flattened trees. Under `-Yflat-check` every boundary is imported.

## Correctness

- **Pekko** (423 units): `-Yflat-window` and `-Yflat-window -Yflat-check` give classfiles identical to the base build; 0 mismatches in each of the four phases; no unit leaves the window. The four separate flags, with and without `-Yflat-check`, are unchanged.
- **Library, reflect and compiler sources**, compiled by the quick compiler with no flags, with the four separate flags, with `-Yflat-window` and with `-Yflat-window -Yflat-check`: classfiles identical in all four settings, 0 mismatches. This covers the fallback paths Pekko does not reach: 182 library classes take the tree constructors and are exported again into the window, and one library unit falls back midway in mixin ("parents change in number") and is restored from its snapshot.
- **`-Yflat-window6`** on Pekko, alone and with `-Yflat-check`: classfiles identical to the base build, 0 mismatches and 0 symbol writes that differ in each of the six phases, all 423 units kept from lambdalift to delambdafy. `-Yflat-window` and the six separate flags, with and without the check, are unchanged. On the library, reflect and compiler sources `-Yflat-window6` alone and with the check gives classfiles identical to no flags, 0 mismatches; there lambdalift sends 23, 23 and 87 classes (library, reflect, compiler) to its tree rewrite (captured variables, outer paths), which the window exports again, and the library unit that mixin restores from its snapshot takes the tree mixin as under `-Yflat-window`.
- **partest** `--pos --run --jvm` with `-Dscalac.flat.window6=true`, with and without `-Dscalac.flat.check=true`: all 4,088 pass. With the check, 0 mismatches and 0 differing symbol writes in all six phases. Over 8,851 compiler runs: 9,021 exports, 7,770 units kept from lambdalift to delambdafy, 1,181 leave the window at constructors (a fallback class that cannot be exported again, the `DelayedInit` case), 17 are imported for a tree phase, none restored. Lambdalift sends 176 classes (of 19,829) to its tree rewrite, for captured variables, local traits, outer paths and lifts from a constructor call; 11 units fall back whole for `ReferenceToBoxed`. `DelayedInit` classes stay flat in lambdalift and leave the window at constructors. Delambdafy's 1,184 whole-unit fallbacks are the units that left the window, which export again and meet the `DefDef` the exporter does not take.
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

Same harness and laptop, with other sessions running (load average 9 to 12): indicative only. One JVM, Pekko compiled 12 times per setting with five settings alternating each round; medians and ranges of compiles 4 to 12. Two runs, the second in reverse order.

Settings: (a) scalac's default; (b) `-Yflatten-skip-types`, the fair tree baseline; (c) the six flat flags, each phase exporting and importing on its own; (d) `-Yflat-window` with `-Yflat-lambdalift` and `-Yflat-delambdafy`, which export and import on their own; (e) `-Yflat-window6`.

Wall ms per phase, first run (second run's medians in brackets):

| | (a) default | (b) skip-types | (c) six flags | (d) window + flat lambdalift, delambdafy | (e) window6 |
|---|---|---|---|---|---|
| lambdalift | 79.8 (71.2-133.3) [95.6] | 78.3 (71.4-123.9) [96.9] | 64.7 (58.9-104.8) [92.5] | 66.7 (61.3-126.2) [81.9] | 80.3 (62.1-136.9) [93.5] |
| constructors | 30.1 (26.1-88.1) [35.7] | 29.1 (26.0-45.1) [39.4] | 34.2 (31.4-55.2) [48.1] | 38.1 (33.4-58.0) [41.0] | 17.1 (15.9-29.6) [22.5] |
| flatten | 50.1 (38.8-71.2) [52.5] | 4.1 (3.6-7.2) [4.4] | 18.6 (15.8-25.6) [24.5] | 2.0 (1.7-3.1) [2.2] | 1.9 (1.6-3.2) [2.6] |
| mixin | 91.8 (74.8-141.4) [107.7] | 96.6 (75.2-131.8) [104.2] | 72.4 (67.5-116.4) [102.9] | 84.0 (57.3-131.6) [82.8] | 61.2 (55.5-104.6) [81.4] |
| cleanup | 30.3 (22.6-42.3) [29.8] | 29.4 (20.2-85.2) [33.0] | 28.0 (24.0-41.1) [30.4] | 13.7 (12.5-22.7) [18.0] | 10.7 (9.3-17.8) [13.0] |
| delambdafy | 42.7 (35.0-60.3) [54.0] | 38.7 (32.7-49.9) [43.9] | 48.2 (45.2-79.5) [65.6] | 47.3 (40.0-86.0) [59.4] | 34.6 (31.2-59.9) [42.5] |
| sum of the six | 327.4 (280.7-533.9) [382.4] | 274.2 (241.9-356.9) [331.5] | 267.6 (243.4-413.9) [372.4] | 258.2 (216.0-395.8) [300.5] | 205.3 (176.7-352.0) [267.7] |
| whole compile | 3580 (3136-6747) [4650] | 3547 (3094-5385) [4653] | 3442 (3193-6413) [4697] | 3471 (3078-5795) [4665] | 3400 (3018-6051) [4113] |

Allocated MB (median; the two runs agree within 2 MB):

| | (a) | (b) | (c) | (d) | (e) |
|---|---|---|---|---|---|
| lambdalift | 21 | 21 | 29 | 29 | 106 |
| constructors | 22 | 22 | 18 | 68 | 17 |
| flatten | 8 | 1 | 5 | 1 | 1 |
| mixin | 43 | 43 | 57 | 57 | 58 |
| cleanup | 8 | 8 | 10 | 7 | 6 |
| delambdafy | 15 | 15 | 34 | 34 | 27 |
| sum of the six | 118 | 111 | 153 | 197 | 216 |
| whole compile | 2010 | 2013 | 2055 | 2083 | 2104 |

Where the six-phase window's time goes, from the in-phase `nanoTime` counters (medians, first run [second run], ms), split into flat row work, scalac code the passes call, and conversion:

| Part | ms | Kind |
|---|---|---|
| Export, once (1.01M rows, including exporting lambdalift's tree-rewritten classes and opaque chunks again) | 10.8 [15.4] | conversion |
| Lambdalift: scalac's analysis (free variables, renaming, proxies, statements touched) | 26.0 [37.8] | scalac |
| Lambdalift: flat pass (classifying scan 3.3 [4.3], rewrite and retyping) | 15.8 [21.4] | rows |
| Lambdalift: tree rewrite of the 31 fallback classes | 6.6 [8.4] | scalac |
| Lambdalift: imports and adoption of the changed chunks | 6.6 [9.5] | conversion |
| Constructors pass | 12.6 [16.2] | rows |
| Constructors: symbol-table writes, uninitialised-read check | 3.7 [5.3] | scalac |
| Flatten: table edits, static-module unlinks | 1.4 [1.7] | rows |
| Mixin member stage, including chunk imports of constructors' rebuilt members (3.6 [4.8]) | 34.1 [44.6] | scalac |
| Mixin: building and typing new definitions | 16.0 [20.9] | scalac |
| Mixin: table edits and chunk export | 1.4 [1.5] | rows |
| Cleanup: scan in place, copying scan | 8.6 [10.2] | rows |
| Delambdafy: this-reference analysis, scan in place, copying scan without scalac's part | 18.2 [21.5] | rows |
| Delambdafy: scalac building and typing factory calls and bridges | 10.2 [13.8] | scalac |
| Import, once, with delambdafy's importer | 4.6 [5.7] | conversion |

Totals, first run: about 100 ms in scalac code the passes call (with mixin's class guards and setup), about 58 ms of flat row work, about 22 ms of conversion (export 10.8, imports and adoption 11), of 205.

## Six-phase evaluation

Measured:

- The six-phase window beats scalac's six tree phases with flatten's type walk removed (b): 205 against 274 ms in the first run (69 ms, 25%), 268 against 332 in the second (64 ms, 19%). It beats the four-phase window with separate flat lambdalift and delambdafy (d) by 33 to 53 ms, and scalac's default (a) by 115 to 122 ms, of which flatten's type walk is about 45.
- Per phase against (b): lambdalift's slot is level (80 against 78, 94 against 97), carrying the window's export and the adoption after lambdalift (17 to 25 ms between them) that its flat pass saves; constructors 12 to 17 ms faster, flatten 2 ms faster, mixin 23 to 35 ms faster, cleanup 19 to 20 ms faster, delambdafy 1 to 4 ms faster.
- The whole compile does not resolve the difference: its run-to-run range is 2 s and more under this load.
- The window allocates about 105 MB more than (b) in its six phases (216 against 111), most of it in lambdalift's slot: the export buffer sized for the whole unit and the trees adopted after lambdalift.

Where the remaining 205 to 268 ms go: half is scalac code that the flat passes call (mixin's member stage, definitions and setup about 60, lambdalift's analysis 26 to 38, delambdafy's lambda building 10 to 14, the fallback tree rewrite 7 to 8); flat row work is under a third, spread across the phases; conversion is about a tenth.

The changes that would move it most, inferred and not measured:

- **Lambdalift's analysis on rows.** 26 to 38 ms walking trees before the flat pass, now the largest flat-phase part outside mixin. The adoption after lambdalift (7 to 10 ms) exists because constructors reads trees: the uninitialised-read check, the class trees of its fallbacks and a position; if those read rows, and lambdalift wrote proxy parameters and fields as rows rather than opaque trees, the adoption and its allocation go.
- **Mixin's definitions as rows** (16 to 21 ms building and typing, plus their export), as in the four-phase evaluation. The member stage (34 to 45 ms) is symbol-table work the flat form does not change.
- **Export buffers sized exactly**, or exported into one reused buffer and copied to fit: most of the extra allocation.

Verdict: the six-phase window beats scalac's six tree phases by 19 to 25% of their time on Pekko, about 1.5% of the compile, which the laptop cannot resolve in whole-compile time; it allocates about 105 MB more for it. Lambdalift's slot is now level with its tree phase while carrying the export, and the gain is in the five phases after it.
