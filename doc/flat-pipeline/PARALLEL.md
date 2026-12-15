# Unit-major order and units in parallel

Status: a one-round spike on its own branch. Two questions about the six-phase window (`-Yflat-window6`, `WINDOW.md`): can each unit go through all six passes before the next (unit-major order), and which parts of the passes can run for different units on different threads. Measured on Pekko (423 units) on the laptop (Apple M5 Pro, 6 performance and 12 efficiency cores, load average 8 to 12 from other sessions throughout): timings are indicative only, and each is given as a range over runs.

## Unit-major order: `-Yflat-fused`

`-Yflat-fused` (system property `scalac.flat.fused`), with `-Yflat-window6`, takes each unit through lambdalift, constructors, flatten, mixin, cleanup and delambdafy, then imports it, before the next unit starts. Each pass runs with `phase` and `globalPhase` set to its own phase, so every symbol read sees the phase it sees phase-major. The window falls back to phase-major order whenever it would end inside (`-Vprint`, `-Ycheck`, a plugin phase and the other boundary conditions of `WINDOW.md`).

What stays phase-major: only each phase's setup and statistics, run once before the first unit and once after the last (constructors' `releaseFence` call typed once per run, cleanup's mini-phase and driver, flatten's lift table, delambdafy's SAM cache, the statistics lines). Nothing in the six passes needs the whole run: lambdalift's analysis is per unit (`LambdaLifter(unit)`), fresh names come from each unit's own `FreshNameCreator`, and the per-run caches the passes fill (cleanup's typed stamps and entry points, mixin's trait facts, lambdalift's retyping cache, constructors' parameter maps) are keyed by symbol and give the same answer whichever unit fills them first.

What had to change: member scopes of infos computed for later phases. Flatten's info transform copies a class's term members into a new scope. Unit-major, another unit's later passes ask for a class's info past flatten before the class's own unit has been through lambdalift and constructors, so that copy is made first; lambdalift's entries (lifted methods, free-variable proxies, trait setters) and constructors' unlinks (omitted fields) then go to the earlier scope only. The emitted class kept fields constructors had omitted (`PekkoException` kept `message` and `cause`) and lost methods from its `ScalaInlineInfo` (`Actor`, `Address`): 54 class files differed. `Symbol.laterDecls` lists the member scopes of infos already computed for later phases; lambdalift's entries and constructors' unlinks, flat and tree, apply to those too. This is the same fix as the fork's earlier unit-major work on the tree phases (`-Yunit-major-from`), and it is a write a phase makes to a symbol it does not own: the design's overlay has to cover it. Mixin and delambdafy enter members too, but at phases past flatten, whose infos share one scope with every later phase up to the back end, which runs after the window.

Result:

- Pekko: classfiles identical to the base build with `-Yflat-fused`, and with `-Yflat-fused -Yflat-check`: the check runs per unit, and reports 0 mismatches and 0 differing symbol writes in each phase. Without the scope fix, 54 classes differ.
- Library, reflect and compiler sources compiled by the quick compiler: identical to no flags with `-Yflat-window6 -Yflat-fused`.
- The census below counts the same symbols created, fresh names drawn and tree nodes made in both orders (70,040, 6,876, 262,712); 18 more scope unlinks (the later scopes); 15% more base type sequence computations (14,153 against 12,326) and 13% more symbol and type cache fills (71,210 against 62,919): caches stamped with a period are recomputed more often when phases alternate.

Kept rows: unit-major, the most rows held in kept forms at a unit or phase boundary is 111,176 allocated (76,125 written), against 2,100,543 allocated (1,356,319 written) phase-major, where every unit's form is kept from lambdalift to delambdafy: 19 times fewer.

Timing (one JVM, JDK 21, `-Xmx6g`, Pekko compiled 12 times per setting alternating, medians and ranges of compiles 4 to 12; three runs, the second in reverse order):

| | phase-major | unit-major |
|---|---|---|
| six phases wall ms, run 1 (load 10) | 276.5 (194.4-359.7) | 360.5 (250.0-648.0) |
| six phases wall ms, run 2 (reverse) | 205.4 (182.1-244.3) | 208.0 (175.4-233.4) |
| six phases wall ms, run 3 | 216.2 (179.9-407.6) | 198.9 (168.1-403.2) |
| six phases allocated MB (all runs) | 212 to 213 | 212 to 214 |

Run 1 ran beside heavy load, and every part of both settings, row scans included, was 20 to 35% slower than in runs 2 and 3; it does not resolve the comparison. Runs 2 and 3 put unit-major level or 8% faster. Per part, from the passes' own counters (medians, runs 2 and 3, phase-major against unit-major, ms): the row scans of the later passes are faster unit-major, as the rows are still in cache (cleanup's scan in place 7.4 against 5.1 to 5.7, delambdafy's pre-scan 4.7 to 4.8 against 2.9 to 3.0, the final import 9.8 to 10.1 against 7.5 to 8.1, flatten 1.7 against 1.1 to 1.2, constructors 18.9 to 19.7 against 15.7 to 17.8); the parts that are scalac's own code are level or slower (lambdalift's slot 77 to 79 against 86 to 88, delambdafy building lambdas 10.7 to 12.1 against 12.4 to 13.3), consistent with the extra cache recomputation above. Allocation does not change: the rows are allocated per unit either way; unit-major only shortens how long they live.

## What the passes touch that all units share

`scalac.flat.count` counts, per part of the window, operations on state shared by all units (`SharedStateCounters` in reflect; `FlatCensus` attributes them). Counts are for one phase-major compile of Pekko, the six passes' whole phases; the parts named are the largest contributors.

| Pass | Shared state touched | Count on Pekko | What would make it safe |
|---|---|---|---|
| all | `phase` (global, written by every `enteringPhase`/`exitingPhase` and by every info transform) | 365k writes: lambdalift 62k, constructors 49k, flatten 1.2k, mixin 193k, cleanup 1.3k, delambdafy 58k | a phase register per thread (the parallel typer's `Scratch`); prerequisite for any pass that calls scalac's symbol code on a thread |
| all | lazy info transforms of any symbol read at a phase it has not reached (other units' and library classes included), which write the type history, `validTo`, and for classes new member scopes | 103k transforms; mixin 56k, lambdalift 24k, constructors 14k, delambdafy 8k | pre-force the infos a part reads through the window's phases before it runs on threads, or the completion lock and stamped caches of the parallel typer |
| all | period-stamped caches on types and symbols (base type sequences and classes, `tpeCache`, `tyconCache`, `thisType`, `SingleType.underlying`) | 12k base type computations, 63k cache fills; mixin 8k and 24k, lambdalift 0.5k and 33k | stamped values (`Stamped`) written atomically, as the parallel typer found necessary (I2, I13, L2) |
| all | `uniques` (type interning) | 39k lookups: mixin 34k, constructors 2.7k, lambdalift 1.4k | synchronised uniques (fork PR 212) |
| all | `asSeenFrom`, `findMember` (a `ReusableInstance` shared by all threads) | 75k and 10k: mixin 69k and 7.5k | a `findMember` instance per thread; `asSeenFrom` itself keeps no shared cache |
| lambdalift | new symbols, `setInfo`, flags, renames (`name_=`), proxies entered in the enclosing class | 6.3k symbols, 6.4k `setInfo`, 9.7k flag writes, 4.6k renames, 4.6k owner writes, 5.1k scope enters | the class's own symbols: confined to its unit's thread, except scope entries into an info another unit already computed (`laterDecls`): an ordered commit |
| constructors | owner changes, unlinks of omitted fields, new symbols | 593 owner writes, 1.6k unlinks, 584 symbols | as lambdalift; the unlinks already wait to the end of the unit (`applySymbolWrites`) |
| flatten | lifted classes entered in the package's scope, static modules unlinked from it | 1.6k scope enters, 475 flattened names added to the name table | package scopes are shared by every unit in the package: an ordered commit; names: `synchronizeNames` |
| mixin | class guards: info transforms of each class and its traits, which build new member scopes | 53k scope enters, 4.3k transforms, 5.7k base type computations | pre-force each class's info through mixin before the parallel part |
| mixin | member stage and definitions: new forwarders, accessors and fields, typed by scalac | 54k symbols, 69k `setInfo`, 25k flag writes, 19k scope enters, 52k transforms, 34k uniques, 69k `asSeenFrom`, 172k phase writes, 12k `atPos` | everything above at once: this is scalac's mixin, run per class |
| cleanup | stamps typed once per run (`typer.typed`), String switch labels, the member fallback (reflective calls), entry points | 289 symbols, 722 scope enters, 1.5k `findMember`, 154 fresh names (per unit), entry points written to a per-run set | stamps: pre-type them or build them as rows; entry points: per thread, merged in unit order |
| delambdafy | lambda bodies made static, `$this` parameters, bridges entered in the class, factory calls built and typed by scalac | 8.5k symbols, 8.6k `setInfo`, 6.6k flag writes, 3.6k scope enters, 58k phase writes, 7.2k `atPos` | the class's own symbols, confined; the factory calls need the typer and the phase register |
| window | export | nothing: it reads trees and symbols only | already safe for a unit on one thread |
| window | final import (and lambdalift's adoption, constructors' chunk imports) | 49k `atPos` (shared `posAssigner`), 255 `duplicate` (shared `duplicator`), 122k tree nodes (`nodeCount`, a plain counter) | a position assigner and a duplicator per thread, an atomic node counter |
| ports | per-phase scratch: each port's `in`, `store`, `ownIn`, `bufs`, `redoBuf`, `chunks`, its mini-phase and driver, `FlatTrees`' `transient` and `adopting`, the window's `forms` map and `rowsPerChar`, every port's statistics object | written for every unit | one per task, statistics summed after the join |
| reporter | diagnostics | 0 on Pekko | a buffering reporter per unit, flushed in unit order |

The counters do not see reads that are safe only because nothing writes concurrently (symbol flags, owners, the infos of symbols already at the phase); those are safe while the main thread waits, as it does below, and not once passes run concurrently with symbol writes elsewhere.

## Units in parallel: `-Yflat-threads`

`-Yflat-threads N` (system property `scalac.flat.threads`), phase-major only, runs two row-only parts for all units on a pool of N daemon threads before the phase's unit loop, while the main thread waits. Each task has its own mini-phase, driver and pass objects, made on the main thread; results are kept per unit and used in unit order, so output does not depend on scheduling.

- **Cleanup's classification.** The scan in place of every member of every kept unit, recording which members neither rewrite nor throw (52,381 of 52,763 on Pekko). The phase's scan then skips those members and scans only the rest. On the pool a hook does not type a stamp, record an entry point or run a rewrite's body: it reports the member as needing the phase's scan instead. Two guards that look up a member (`wrapVarargsArrayMethod`, a `findMember`) or make an array type (`ArrayModule_apply`) are not run on the pool either.
- **Delambdafy's pre-scan.** The this-reference analysis and rewrite sites of every class of every kept unit. A pre-scan that would import a row (an outer argument an earlier phase built, without a tree) is left to the phase: none on Pekko.

What the experiment found these parts touch: run on the pool with `scalac.flat.traceWorkers`, which records the stacks at which pool threads reach any counted operation, cleanup's classification first wrote `phase` (66 times), ran info transforms (8), entered scope members (15), created symbols (2) and interned types (2), all from first-time initialisation on a worker: lazy values of `definitions` and `runDefinitions` (`Seq_apply`, `SeqModule`, `PreDef_primitives2Primitives`, `ScalaPackageObject`, the `Nil` and `List` aliases) and the info of `List` at cleanup (`isListApply` asks whether it is complete), plus one array type made by an `Array.apply` guard. With those values and that info forced on the main thread before the pool starts, and the two guards kept off the pool, the trace is empty at 1 and 4 threads. Delambdafy's pre-scan touched nothing counted from the start.

Timing, from the parts' own counters (12 compiles per setting alternating, medians and ranges of compiles 4 to 12):

Run 1 in the order 0, 1, 2, 4, 8 threads (load 9 to 12); run 2 in the reverse order (load 11 to 20). Milliseconds, median (range); "0" is no pool, where both parts run inside the phase.

| | 0 | 1 | 2 | 4 | 8 |
|---|---|---|---|---|---|
| cleanup classification on the pool, run 1 | - | 8.0 (6.8-10.2) | 3.9 (3.5-5.8) | 2.6 (2.1-3.5) | 1.6 (1.4-1.9) |
| cleanup classification on the pool, run 2 | - | 7.0 (6.6-10.0) | 4.3 (3.5-5.2) | 2.4 (1.9-2.8) | 1.6 (1.4-1.8) |
| cleanup scan in the phase, run 1 | 9.0 (6.9-14.1) | 3.2 | 2.7 | 3.1 | 2.5 |
| cleanup scan in the phase, run 2 | 7.5 (6.6-10.5) | 2.6 | 2.7 | 2.8 | 2.7 |
| delambdafy pre-scan on the pool, run 1 | - | 4.7 (4.1-7.2) | 2.7 (2.4-4.1) | 2.0 (1.7-2.8) | 1.3 (1.0-2.8) |
| delambdafy pre-scan on the pool, run 2 | - | 4.9 (4.3-12.8) | 3.3 (2.2-4.3) | 1.9 (1.3-2.2) | 1.2 (1.1-1.3) |
| delambdafy pre-scan in the phase | 4.6 to 5.0 | 0.1 | 0.1 | 0.1 | 0.1 |
| six phases wall, run 1 | 241 (195-329) | 284 (196-323) | 231 (191-344) | 275 (201-334) | 226 (177-339) |
| six phases wall, run 2 | 220 (176-502) | 232 (192-261) | 224 (175-353) | 210 (169-271) | 211 (181-262) |

The two parts scale: from 1 to 8 threads cleanup's classification goes from 7 to 8 ms to 1.6 ms (4.5 to 5 times) and delambdafy's pre-scan from about 4.8 to 1.2 ms (4 times), short of 8; the units are uneven, tasks are whole units, and this laptop has 6 performance cores. At one thread the pool costs about what the phase's own scan did (classification 7 to 8 ms against a 7.5 to 9 ms scan, plus 2.6 to 3.2 ms left in the phase for the members it found unclean and for the table walk). Their sum, about 13 ms serial against about 3 ms at 8 threads, is 5% of the six phases; the six-phase wall does not resolve the 10 ms difference under this load (its ranges span 150 ms). Allocation is unchanged (212 to 214 MB for the six phases at every setting). The first compile in a JVM is slower on the pool (cleanup's classification 33 to 47 ms, delambdafy's pre-scan 12 to 27 ms at 8 threads), as the pool's threads run the scans in the interpreter.

Determinism: Pekko at 8 threads, 5 compiles in separate JVMs, each identical to the base build, each classifying the same 52,381 members clean; at 1, 2 and 4 threads identical too, and the library, reflect and compiler sources at 8 threads identical to no flags. The trace was empty at 1 and 4 threads. `-Yflat-threads` has no effect under `-Yflat-fused`: the pool runs before a phase's unit loop, when unit-major no unit has a kept form yet; per-unit tasks in fused order would need the passes after cleanup to wait on a unit's classification.

## What this means for the design

- Unit-major order works with one fix and gives the locality the design expected for row scans (cleanup, delambdafy's pre-scan, flatten, constructors, the import 10 to 40% faster) and 19 times fewer live rows, but scalac's own code in the passes recomputes more period-stamped caches when phases alternate, and the whole window comes out level to 8% faster. It is the right order for memory; its time win is bounded by how much of the window is scalac's code.
- The scope fix shows a kind of write the overlay must capture: a pass changing the members of a class whose later-phase info another unit has already made. A complete overlay would make it a commit in class order.
- The per-class parallelism claim holds only for row work today. Of the window's roughly 200 ms on Pekko, the row-only parts that could run on threads with no change to scalac are cleanup's classification and delambdafy's pre-scan (about 13 ms serially), and they scale: about 13 ms serially, about 3 ms on 8 threads. Everything else calls scalac's symbol code, which writes the global `phase` hundreds of thousands of times per compile, runs info transforms lazily, and interns types, names and positions in shared tables. Running the passes per class on threads needs, before anything else, a phase register per thread and the completion and cache protocols of the parallel typer; mixin's member stage and definitions (about half the window) and delambdafy's lambda building would then still be scalac's typer-dependent code. The design's overlay (writes to class-owned tables, no phase travel inside the window) is the alternative, and these counts size it: about 70,000 symbols, 85,000 `setInfo`, 83,000 scope entries and 100,000 info transforms per Pekko compile, three quarters of them in mixin.

## Verification

- Pekko, base build `pk/base`: `-Yflat-window6`, `-Yflat-window6 -Yflat-fused`, `-Yflat-window6 -Yflat-fused -Yflat-check`, `-Yflat-window6 -Yflat-threads N` for N = 1, 2, 4, 8: classfiles identical.
- Library, reflect and compiler sources, by the quick compiler: identical to no flags with `-Yflat-window6 -Yflat-fused` and with `-Yflat-window6 -Yflat-threads 8` (library 2,869 classes, reflect 1,514, compiler 2,607). Peak kept rows unit-major against phase-major: library 83,600 against 1,481,860, reflect 151,690 against 1,483,432, compiler 259,365 against 4,018,205.
- `junit/testOnly scala.tools.nsc.flat.*`: passes.
