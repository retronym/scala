# FlatCleanUpBenchmark

The first timings of the flat cleanup came from `System.nanoTime` counters inside the phase, read once per compile of the whole corpus, on a busy laptop. `FlatCleanUpBenchmark` (in `test/benchmarks`, package `scala.tools.nsc.transform`) measures each part of the flat cleanup and its tree-based reference under JMH instead, on the trees of a real compile, so that each part has a time per op with an error, a time per node, and can run on a quiet testbed.

## Setup

One trial compiles the corpus with a new `Global` and stops after mixin, with the cleanup phase about to run: `globalPhase` and `phase` are cleanup's, so symbol and type queries in the hooks and in the tree cleanup give the answers they give in a real compile. The run is stopped by an exception from `Run.advancePhase` rather than by `-Ystop-before:cleanup`, which would leave cleanup out of the phase chain, and before the end-of-run cleanup that clears per-run caches.

Each unit is then put through the flat cleanup once, export and rewriting scan with its redo, to decide whether the flat phase takes it, as the phase does. Units it rejects (a String switch, a method on a boxed primitive and so on) are left out of every benchmark, the tree ones included, so all benchmarks cover the same units. Each remaining unit is exported again into a buffer of its own, sized to fit, which the benchmarks keep for the trial.

On Pekko (423 Scala units): 386 units, 834,476 rows (823,673 nodes for scalac's `Traverser`, which does not count some rows the export makes and counts some it skips); 37 units fall back. The live heap after setup is about 0.3 GB.

## Benchmarks

Every op covers all the flat units. The secondary result `nodes` is the rows per op (for `importTrees`, the rows of the units it imports); in avgt mode JMH reports it as ms per node, so ns per node is that times 10^6.

| Benchmark | What one op is |
|---|---|
| `export` | `FlatTrees.exportTree` of every unit into one reused buffer, member tables included. |
| `exportRef` | The same with the exporter as first written, a plain `match` over the tree classes, kept as the reference `export` must agree with. |
| `exportHeaders` | Packages, classes and templates as `export` writes them, and one row per other member: what an export that leaves member bodies for later would cost. |
| `scanInPlace` | The driver's walk with cleanup's hooks over the retained buffers (`Driver.scanUnitInPlace`). A member in which a hook would replace a node is abandoned at that node, as in the phase, but not redone. |
| `scanNoHooks` | The same walk with a mini-phase that handles no tag: the driver's floor. It visits packages, class headers and member tables; it reads no row of a member, since no hook wants any. |
| `scanEmptyHooks` | The same walk with hooks that do nothing, for the tags cleanup's hooks handle in a scan in place: the cost of dispatch alone. |
| `rewrite` | The flat cleanup without export and import: `Driver.scanUnit` with cleanup's hooks, including the redo of the 275 members with a rewrite into a chunk store. |
| `importTrees` | `FlatTrees.importTree` of the 88 units whose member tables a rewrite changed, from their state after one rewrite. |
| `treeCleanup` | scalac's `CleanUpTransformer` over every unit's tree, result discarded. |
| `treeWalkNoop` | A `Traverser` that only counts nodes: the pointer-chasing floor of a tree walk. |

`layout` is the second parameter. `natural` keeps the units in compile order with the heap as the compile left it. `gcShuffled` runs two full GCs after setup and visits the units in a seeded random order (the buffers and the trees alike), so that no benchmark gains from one unit's objects lying next to the previous unit's. A G1 full GC compacts in address order, so within a unit the trees keep their relative order; what it removes is the garbage between them.

## Repeatability

Each op must do the same work in every iteration.

- `export`, `scanInPlace`, `scanNoHooks`, `importTrees` and `treeWalkNoop` do not change their input: the scan in place runs on frozen buffers and stops a member at its first rewrite, and import builds new trees and reuses unchanged ones without touching them.
- `rewrite` changes the member tables (a redone member's entry points into the store). Setup snapshots every member table; before each op (`@Setup(Level.Invocation)`, fine for an op of milliseconds) the store is emptied and every table the last op changed is put back. The exported rows themselves are never written.
- `importTrees` has its own state: one rewrite in setup, kept for the trial.
- `treeCleanup` transforms the original trees in place of a fresh duplicate, which would measure the duplicate's compact layout rather than the compile's, and discards the result. The transformer builds new nodes for what it rewrites and leaves the input untouched.

`FlatCleanUpCheck` (a `main` beside the benchmark) runs each op three times and checks that the result (rows, edits, units changed, store rows, imported nodes, result nodes) is the same each time, that the input trees are the same (every node's identity, and its symbol's and type's), that no class gained a member, and that the flat result equals the tree cleanup's in every unit, as `-Yflat-check` does. On Pekko every check passes:

```
export (rows): 834476 each time
scanInPlace (members that would be redone): 275
rewrite (edits, units changed, store rows): (294, 88, 18661)
importTrees (nodes of the imported trees): 339952
treeCleanup (result nodes, nodes not in the input): (823186, 3944); 1982 symbols created each time
treeWalkNoop (nodes): 823673
flat cleanup result equals tree cleanup result in every flat unit
```

The tree cleanup creates 1,982 symbols per op, the same number every time, in 207 units. They are value parameters cloned by `asSeenFrom` when `definitions.Symbol_apply`, a `def` that looks the member up on each call, is evaluated in the guard of the Symbol-literal case, for every method call with one String literal argument; none is entered in a scope. This is part of the tree cleanup's cost in a real compile, and the flat mini-phase avoids it by resolving the symbol once per run.

## Running

Build with `bench/Jmh/compile`. The parameters `sources` (a file listing the sources, as for scalac's `@file`, or a directory of them) and `classpath` (the corpus's jars, or a directory of them) have no default; `-Dflatbench.sources` and `-Dflatbench.classpath` are read when they are empty.

```
sbt> bench/Jmh/run -p sources=<pk-srcs.txt> -p classpath=<deps dir> -p layout=natural -f 1 -wi 8 -w 1s -i 5 -r 1s FlatCleanUpBenchmark
sbt> bench/Jmh/runMain scala.tools.nsc.transform.FlatCleanUpCheck <pk-srcs.txt> <deps dir>
sbt> bench/Jmh/runMain scala.tools.nsc.transform.FlatExportAB <pk-srcs.txt> <deps dir>
sbt> bench/Jmh/runMain scala.tools.nsc.transform.FlatCensus <pk-srcs.txt> <deps dir>
```

`FlatCleanUpCheck` also checks that `export` writes the same rows as `exportRef`, every column and member table. `FlatExportAB` runs the export benchmarks and `treeWalkNoop` interleaved op by op, so that a busy machine's drift falls on all of them alike, and reports the median of each op's ratio to the walk. `FlatCensus` counts where the exported rows are at the start of each flat phase.

The forks get `-Xms4G -Xmx4G -Xss4M` from `@Fork`; the compile needs the 4M stack. Each fork compiles the corpus in setup, about 30 s for Pekko.

On a busy machine one fork can run at well over 1.5 times the speed of the next. `FlatScanCompare` (a `main` beside the benchmark, arguments sources, classpath and rounds) times `scanNoHooks`, `scanEmptyHooks` and `scanInPlace` round-robin in one JVM, so that such drift hits all three alike; comparing two hooks or two scan loops is best done there, both in one JVM.

## Numbers (m4 spike)

A spike, not a result: one fork per benchmark and layout, one round, on m4 (Apple M4, MacBook Air) through perflab, campaign `m4-flat-cleanup-pekko-spike` in the scala2 lab. Patched JDK 26 (26.0.2.1-internal, the lab's integration build), `-Xms4G -Xmx4G -Xss4M -Xmn1536m -XX:-G1UseAdaptiveIHOP`, `-bm avgt -tu ms -wi 12 -w 1s -i 6 -r 1s`. Built once by perflab with release optimizer settings (`SCALA_RELEASE_OPT=1`), so the flat and tree benchmarks share one build. Pekko, 386 flat units, 834,661 rows (344,064 for `importTrees`). Errors are JMH's 99.9% intervals over the 6 iterations of the one fork.

Every benchmark is flat from its first or second warmup iteration except `treeCleanup` (about 5). The machine ran at thermal state "fair" throughout, at 3.40 GHz (natural) and 3.28 GHz (gcShuffled); an earlier natural fork at nominal thermal state and 3.97 GHz measured every benchmark 12 to 26% faster, with the same ordering. Compare ratios within a layout, not absolute times across runs.

| Benchmark | ms/op natural | ns/node natural | ms/op gcShuffled | ns/node gcShuffled |
|---|---|---|---|---|
| export | 10.83 ± 0.44 | 12.97 ± 0.53 | 10.85 ± 0.52 | 12.99 ± 0.62 |
| scanInPlace | 6.24 ± 0.82 | 7.47 ± 0.98 | 6.67 ± 0.83 | 7.99 ± 0.99 |
| scanNoHooks | 1.44 ± 0.10 | 1.72 ± 0.12 | 3.38 ± 0.22 | 4.05 ± 0.27 |
| rewrite | 7.09 ± 1.09 | 8.50 ± 1.31 | 7.40 ± 0.73 | 8.87 ± 0.87 |
| importTrees | 0.32 ± 0.01 | 0.93 ± 0.03 | 0.34 ± 0.02 | 1.00 ± 0.06 |
| treeCleanup | 16.23 ± 1.68 | 19.44 ± 2.01 | 17.03 ± 1.14 | 20.40 ± 1.37 |
| treeWalkNoop | 6.96 ± 1.10 | 8.34 ± 1.32 | 7.60 ± 0.81 | 9.10 ± 0.97 |

- Per node, the flat scan with cleanup's hooks (7.5) costs about the same as a no-op tree walk (8.3) and 0.38 of scalac's tree cleanup (19.4).
- The driver's floor (`scanNoHooks`) is 1.7 ns/node in compile order and 4.1 shuffled: the one benchmark the order of the units moves, since the hooks' work hides it in `scanInPlace`.
- Export is 13 ns/node, more than the scan; import is under 1 ns per row of the units it imports.
- `rewrite` (8.5) is above `scanInPlace` (7.5), as it must be.
- The tree baselines move by 5 to 9% from natural to gcShuffled, within the error of one fork and of the clock difference between the two cells.

`nodes` is the exported rows, the same denominator for the flat and the tree benchmarks; for `importTrees` it is the rows of the 88 units imported.

## Export cost

Measured locally on the laptop (M-series, patched JDK 26, the lab's heap settings, a non-release build), Pekko at cleanup with 423 flat units and 1,003,804 rows. The machine was busy, so JMH's runs of one benchmark after another drifted by more than the differences; the figures are `FlatExportAB` medians and cycles counted per op with async-profiler's kperf events, interleaved, two runs agreeing within 1%:

| Op | ns/row | cycles vs `treeWalkNoop` | instructions vs `treeWalkNoop` |
|---|---|---|---|
| `exportRef` | 20.4 | 1.88 to 1.93 | 2.42 |
| `export` | 15.7 | 1.56 | 2.04 |
| `exportHeaders` | 4.4 | 0.39 | 0.22 |
| `treeWalkNoop` | 7.9 | 1 | 1 |

Interleaved, each op starts with the others' data in the caches, as an export does in a compile; run back to back in JMH, `export` was 1.42 times the walk and `exportRef` 1.83.

Export now dispatches on the tree classes in order of frequency, has no closures, reads symbols from the fields of the classes that have them, and takes the symbol of an `Apply`, `TypeApply` or `Super` from its first child's row rather than through the chain of `symbol` calls. Its remaining cost is the walk's own pointer chasing, with twice the instructions per node: most of the instructions are the row writes in `FlatBuf.leaf` (eight array stores, four with G1 barriers), which C2 does not inline into the exporter: each call site is cold, and `leaf` is already compiled larger than C2 inlines at a cold site. Variants that each removed part of the row's work saved at most 4% of cycles each: no symbol column, no type column, no `aux` and `orig`, all rows written into a 64-row sink, `leaf` inlined by a compiler directive (18% fewer instructions), the row written in one place after its children. The symbol of a `TypeTree` (`tpe.typeSymbol`, a dereference of the type) is 4%; dropping it would change what the column holds.

What would bring export under a walk is exporting less. Where the rows are at the start of each phase (`FlatCensus`):

| Phase | Rows | Package and class headers | Constructors | Other methods | Vals | Other statements | Members with a nested method, class or function |
|---|---|---|---|---|---|---|---|
| lambdalift | 884k | 2.6% | 5.0% | 86.1% | 5.6% | 0.7% | 48.4% |
| constructors | 901k | 3.5% | 7.2% | 81.9% | 5.5% | 1.9% | 13.4% |
| flatten, mixin | 930k | 3.4% | 15.0% | 78.9% | 2.5% | 0.1% | 14.1% |
| cleanup | 1,004k | 3.2% | 13.9% | 80.4% | 2.4% | 0.2% | 13.1% |

A member left unexported is one row standing for its tree, which imports as that tree when nothing marked it changed. `exportHeaders` costs a quarter of `export`, mostly in reading each member once. Flatten and mixin, which read no member bodies, would export that; constructors the headers plus its constructors, vals and statements (about 18% of rows), if the question of which parameter accessors a method uses were answered without the method's rows; lambdalift the members with a nested method, class or function (about half the rows). Cleanup reads every body. A window that ends in cleanup exports every body once anyway, so the saving is for phases that run outside such a window, or for windows without cleanup.
## Dispatch

How the scan in place reaches the hooks:

- A mini-phase names the tags its `enter` and `leave` hooks handle as bit masks (`onEnter`, `onLeave`), and may name other tags for the scan in place (`onScan`), which only decides whether a member needs a copy; the hooks tell the two walks apart by `FlatBuf.frozen`. Cleanup checks an Apply on entry in the scan, so that an Apply takes no place on the stack of open nodes.
- The scan builds a bit mask of the wanted rows 64 rows at a time, without branches, and visits only those rows, so that mispredicted branches come at wanted rows only. A leaf's `leave` runs at once; a node with children goes on the stack, and its `leave` runs before the hooks of the next wanted row past its end. With cleanup's tags 0.19 rows in 1 get a call (Apply is 14% of the rows, Literal 3.5%, the others under 1%).
- In cleanup's hooks an Apply's function row is tested first: a TypeApply, or a Select named `apply`, `Nil`, `hashCode`, `toString`, `isNaN`, `isInfinite` or one of the `xValue` conversions. Nine Applies in ten fail the test and run no extractor. The scan allocates about 40 KB per op over 1M rows.

On Pekko (the corpus now exports 423 units, 1,003,615 rows), laptop M4 with other work running, JDK 21, both builds by `sbt compiler/compile bench/Jmh/compile` without release optimizer settings; three JMH runs alternating with the build before these changes (`4829aa5ed3`), `-f 1 -wi 6 -i 5`, ns per row:

| Benchmark | before | after |
|---|---|---|
| per-row walk with no hooks (`scanNoHooks` before) | 1.49, 1.43, 1.85 | |
| `scanNoHooks` (member tables only) | | 0.46, 0.36, 0.46 |
| `scanEmptyHooks` | | 1.50, 1.45, 1.51 |
| `scanInPlace` | 11.29, 9.10, 7.90 | 3.60, 3.30, 3.70 |
| `rewrite` | 10.57, 10.53, 10.53 | 6.43, 6.53, 6.79 |

`scanInPlace` is 2.0 to 2.4 times the per-row walk of the same round, against 4.3 to 7.6 before. In one JVM (`FlatScanCompare`), the test of the function row halves the hooks' cost (10.3 to 5.5 ns per row); the bit mask beats a per-row loop and a scalar skip loop (`while (!wanted(tag[i])) i++`) by 5 to 20% on empty hooks; checking an Apply on entry rather than on leave saves 4 to 15%. An 8-way unrolled mask and a switch on a per-tag action code did not help; the mask costs 0.27 ns per row alone, and in the scan its cost is the first read of the tag column.

What remains in `scanInPlace`, from a CPU profile: the bit mask 19%, the Java entry-point check on each module class (the same work as the tree cleanup) about 10%, the test of the function row 13%, the driver's loop 12%, the rest in the hook calls and the 10% of Applies that run the cases.

## Under perflab

The scala2 lab compiles the checkout's own benchmark sources named by `SCALA_CHECKOUT_SOURCES` (paths relative to the checkout, separated by `:`), so this benchmark is built with the branch it measures. Its `@Fork` options must be `jvmArgsAppend`, not `jvmArgs`: with `jvmArgs` the forks lose the launching JVM's options, and perflab rejects the cell because they no longer name the build's snapshot. The spike ran from a local branch with that one change.

The Pekko sources and jars are passed as `-Dflatbench.sources` (the lab corpus directory `scala-lab-corpora-pekko/c1/pekko/latest`) and `-Dflatbench.classpath` (the four jars of its `deps.txt`, from the Coursier cache) in the spec's `jvmArgs`; a worker copies paths under the coordinator's home that it lacks. The spec is `labs/scala2/campaigns/m4-flat-cleanup-pekko-spike.json` in jvm-perf-lab. perflab's campaign summary and API report the first benchmark of a cell (`export`); the others are in the cell's `result.json`.

The tree benchmarks are sensitive to where the setup compile left the trees. With the lab's 1.5 GB young generation a Pekko compile sees few young collections, so the trees stay close to allocation order; with a small young generation, young collections copy them into reference order, which made the post-typer phases' L1D misses 24% lower in the young-generation campaign. A `-Xmn256m` variant beside the lab's setting would show how much of the tree baselines' cost is that layout.
