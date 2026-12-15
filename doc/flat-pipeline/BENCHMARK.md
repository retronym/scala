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
| `scanInPlace` | The driver's walk with cleanup's hooks over the retained buffers (`Driver.scanUnitInPlace`). A member in which a hook would replace a node is abandoned at that node, as in the phase, but not redone. |
| `scanNoHooks` | The same walk with a mini-phase that handles no tag: the driver's floor. |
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
```

The forks get `-Xms4G -Xmx4G -Xss4M` from `@Fork`; the compile needs the 4M stack. Each fork compiles the corpus in setup, about 30 s for Pekko.

## Smoke numbers

These are smoke numbers from the laptop while other builds ran (load average 15 to 28): they show the harness works and the order of magnitude, not results. Several are inconsistent with each other (`scanInPlace` above `rewrite`, which includes it; `treeWalkNoop` above `treeCleanup` in the natural layout), and the errors are wide. Use perflab on m4 for numbers.

JDK 21.0.12 (Temurin), `-Xms4G -Xmx4G -Xss4M`, one fork per benchmark and layout, `-bm avgt -tu ms -wi 12 -w 1s -i 8 -r 1s`; warmup from a one-fork pilot of 15 one-second iterations, where every benchmark had settled by its 11th or 12th. Pekko, 386 flat units. Errors are JMH's 99.9% intervals over the 8 iterations.

| Benchmark | layout | ms/op | nodes | ns/node |
|---|---|---|---|---|
| export | natural | 12.42 ± 1.85 | 834,476 | 14.9 ± 2.2 |
| scanInPlace | natural | 12.81 ± 1.16 | 834,476 | 15.4 ± 1.4 |
| scanNoHooks | natural | 1.11 ± 0.07 | 834,476 | 1.3 ± 0.1 |
| rewrite | natural | 6.86 ± 1.10 | 834,476 | 8.2 ± 1.3 |
| importTrees | natural | 0.71 ± 0.12 | 343,988 | 2.1 ± 0.4 |
| treeCleanup | natural | 12.65 ± 0.97 | 834,476 | 15.2 ± 1.2 |
| treeWalkNoop | natural | 19.92 ± 7.75 | 834,476 | 23.9 ± 9.3 |
| export | gcShuffled | 18.15 ± 3.26 | 834,476 | 21.8 ± 3.9 |
| scanInPlace | gcShuffled | 10.87 ± 2.44 | 834,476 | 13.0 ± 2.9 |
| scanNoHooks | gcShuffled | 1.93 ± 0.14 | 834,476 | 2.3 ± 0.2 |
| rewrite | gcShuffled | 12.10 ± 2.21 | 834,476 | 14.5 ± 2.7 |
| importTrees | gcShuffled | 0.65 ± 0.13 | 343,988 | 1.9 ± 0.4 |
| treeCleanup | gcShuffled | 24.67 ± 20.89 | 834,476 | 29.6 ± 25.0 |
| treeWalkNoop | gcShuffled | 7.85 ± 0.84 | 834,476 | 9.4 ± 1.0 |

`nodes` is the exported rows, the same denominator for the flat and the tree benchmarks; for `importTrees` it is the rows of the 88 units imported, most of which import as the trees they came from.

## Under perflab

The scala2 lab (`labs/scala2` in jvm-perf-lab, `perflab.toml` there) builds its own benchmarks in `src/` against the library, reflect and compiler of the checkout named by `SCALA_CHECKOUT`; it does not compile the checkout's `test/benchmarks`. To queue this benchmark one of two changes to the lab is needed, neither made here:

- the lab build adds the checkout's `test/benchmarks/src/main/{java,scala}/scala/tools/nsc/transform/{FlatNodes.java,FlatCleanUpBenchmark.scala}` as unmanaged sources when they exist, so the benchmark travels with the branch it measures (preferred: it uses `private[nsc]` accessors that only this branch has, so a copy in the lab's `src/` would break the lab's build for every other checkout);
- or a copy in the lab's `src/` under `scala.tools.nsc.transform`, built only against this branch.

The lab's Pekko corpus is a directory (`$COMPILER_BENCHMARK`-style `<corpora>/pekko/latest`, at `/Users/jzaugg-virtus/code/scala-lab-corpora-pekko/c1/pekko/latest` here), which `sources` accepts as it is; its jars are the four in that directory's `deps.txt`, which the lab downloads into `compilerlab.deps` (`labs/scala2/target/deps`), so `classpath` can name that directory.

A campaign would be, in the lab's format:

```json
{
  "name": "m4-flat-cleanup-parts-pekko",
  "benchmark": "transform.FlatCleanUpBenchmark",
  "testbed": "m4",
  "jvm": "<patched JDK 26>/bin/java",
  "jvmArgs": "-Xms4G -Xmx4G -Xss4M -Xmn1536m -XX:-G1UseAdaptiveIHOP",
  "builds": { "flat": { "checkout": "<this branch's worktree>", "env": { "SCALA_CHECKOUT": "{checkout}", "SCALA_RELEASE_OPT": "1" } } },
  "rounds": 3,
  "loadgate": { "maxCores": 2.0, "quietSecs": 30 },
  "corpora": {
    "pekko": "-f 1 -bm avgt -tu ms -wi 12 -w 1s -i 10 -r 1s -p sources=/Users/jzaugg-virtus/code/scala-lab-corpora-pekko/c1/pekko/latest -p classpath=<lab>/target/deps"
  },
  "variants": { "natural": "-p layout=natural", "gcShuffled": "-p layout=gcShuffled" }
}
```

- The score is avgt in ms/op; the secondary result `nodes` is ms per node (times 10^6 for ns per node), with its own error.
- `jvmArgs` are the lab's fixed settings sized to a 4 GB heap (young generation 3/8 of it, no adaptive IHOP) plus the compile's 4M stack. The live set is about 0.3 GB, so 4 GB is ample; the young generation matters only for where the setup compile leaves the trees (see below).
- `-wi 12` comes from the laptop pilot, where every benchmark had settled by its 11th or 12th one-second iteration; re-pilot on m4 before a long campaign. Each fork also spends 15 to 30 s compiling Pekko in setup.
- Selecting benchmarks is by the regexp after the options (`FlatCleanUpBenchmark.(scanInPlace|treeCleanup)`), if a campaign wants fewer than all seven.
- Release optimizer settings (`SCALA_RELEASE_OPT=1`) as for every other compiler campaign, since the kernel and the hooks are compiled code under test.

The tree benchmarks are sensitive to where the setup compile left the trees. With the lab's 1.5 GB young generation a Pekko compile sees few young collections, so the trees stay close to allocation order; with a small young generation, young collections copy them into reference order, which made the post-typer phases' L1D misses 24% lower in the young-generation campaign. A `-Xmn256m` variant beside the lab's setting would show how much of the tree baselines' cost is that layout, and `layout=gcShuffled` how much is the order of the units.
