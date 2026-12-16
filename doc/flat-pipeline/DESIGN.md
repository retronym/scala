# A flat, fused, per-class pipeline for scalac's late phases

Status: design for review. Seven phases are ported (posterasure, lambdalift, constructors, flatten, mixin, cleanup, delambdafy; `ports/`); `-Yflat-window` runs the middle four over one export per unit, `-Yflat-window6` the last six and `-Yflat-window7` all seven (`WINDOW.md`), unit by unit, or phase by phase under `-Yflat-phase-major` (`PARALLEL.md`). Classes in parallel are parked until scalac's symbol table is thread-safe. `-Yflat-window-pre` adds a second window before erasure over uncurry, fields, tailcalls and explicitouter, whose export is uncurry (`ports/pre-erasure.md`, `ports/uncurry-port.md`). Erasure between the two windows stays on trees: a flat erasure joining them was measured and saves too little (`ports/erasure.md`).

## Problem

After the typer, scalac walks every tree about 17 times. On Pekko, with the dead-weight features off, those walks are 44% of compiler-thread cycles, and the slow ones are bound by L1D misses, not by instructions: each step of a walk loads a pointer whose address was produced by the previous load. An extra walk that changes nothing costs about 1% of the compile.

Three measurements say what a different design could recover:

- A pure-Java model of the walk (`~/code/scratch/tree-layout-bench`) runs 4x faster over flat pre-order arrays than over scattered objects, and 12x faster when four phases share one scan.
- Running scalac's late phases one compilation unit at a time (PR 242 on the fork) cut their cycles by 14 to 41% and compile time by 2.2%, with identical output.
- A rewrite over flat arrays costs 11 to 12 ns per node when its output stays in L1 (in place, or through a small per-method buffer), against 20 ns per node for one walk of scattered objects that rewrites nothing.

None of these has been tried on real compiler phases, and none addresses parallelism: the late phases run on one thread because they read and write one global symbol table through phase travel.

This experiment replaces a window of scalac's late phases with a pipeline built on those three ideas, on real code, and checks it against scalac's own output.

## Goals

- Learn whether flat storage and fusion keep their gains on real phases with real symbols and types, measured per node and per compile.
- Learn what it takes for a class to be an independent task in the late phases: which reads and writes of the symbol table cross class boundaries, and what replaces them.
- Keep the result checkable at every step: same classfiles as scalac, on Pekko and on partest.

## Non-goals

- The typer and the phases before erasure. They are 40% and more of the compile and need their own design (outline typing, then bodies in parallel); this experiment leaves them untouched.
- A production back end. Compiler plugins that run after the window and `-opt` are out of scope until the design is proven. A plugin phase, `-Ycheck` or `-Vprint` at a boundary inside the window makes the window import there (`WINDOW.md`).
- A net compile-time win at this rung. The phases in the window are about 10% of compiler-thread cycles (lambdalift 2.9, constructors 1.1, flatten 1.7, mixin 1.8, cleanup 1.1, delambdafy 1.4 on Pekko), and unit-major order already recovers part of that. A pipeline three times cheaper would save about 6% before conversion costs. The rung is sized to test the design where it is cheapest to be wrong; the larger share is the phases between typer and erasure, which are the next rung.

## Baseline and oracle

The baseline is the tip of `scala2-perf-integration` on retronym/scala (5fc8192ff1 when this was written). Every timing compares against that tip built the same way (same `SCALA_RELEASE_OPT`, same JDK), on the m4 testbed, through perflab.

The oracle is the same compiler without the experiment's flags. The classfiles must be byte-identical on Pekko, and partest's `run` and `jvm` categories must pass with the flags on. Where classfiles differ, trees are compared at the window's end, which localises a difference to a pass.

## Key decisions

### A movable window, not a new compiler

`-Yflat-from:<phase>` and `-Yflat-until:<phase>` bound the phases the experiment owns. scalac runs as usual up to the window; an exporter lowers each class to the flat form; the experimental passes run; an importer rebuilds `Tree`s at the window's end and scalac continues, GenBCode included.

Both ends move so that the window can start as one phase and widen one phase at a time, each step byte-identical before the next. The importer is throwaway work, but it removes the need for a new bytecode emitter before the first result and gives the tree-level comparison above. Emitting bytecode straight from the flat form is the last step, when the window reaches GenBCode.

A class containing a tree shape the window does not yet handle goes down scalac's own phases. The share of Pekko's classes and nodes the window handles is a tracked number.

### The unit of work is a top-level class

A top-level class with everything nested in it is exported, transformed through every pass in the window and imported before the next class is touched. This is unit-major order one level finer, and it is the task boundary for parallelism: flatten and lambdalift move definitions between a class and the classes nested in it, and not across top-level classes.

### Storage: one chunk per member, flat pre-order columns inside it

A member (method, field, class header) is a chunk: parallel arrays indexed by pre-order number, holding a tag byte, a subtree size, and integer columns for symbol, type and position. Children follow their parent; the next sibling is at `i + size[i]`. This is TASTy's addressing scheme held in columns rather than a byte stream.

Chunks rather than one array per class because the late phases mostly move and add members rather than edit them: constructors moves template statements into the constructor, flatten reparents classes, mixin and delambdafy add methods. With chunks those are edits to a class's member table, and a pass that does not touch a method shares its chunk with the previous pass.

A pass rewrites a method through a scratch buffer sized for one method and reused, then copies the result to the method's chunk. The scratch buffer stays in L1 and L2, which is what made the rewrite cheap in the model.

The tag set is erased Scala: about 25 tree kinds. Everything Pekko compiles reaches it.

### Reference rows: edits below a member, in place

A rewrite of a few nodes in a member should not copy the member. A reference row (tag `REF`, `flat/FlatBuf.java`) replaces a subtree where it stands: its size is the extent it replaces, so siblings and ancestors keep their positions, and it names the row of its replacement in the same buffer, either a descendant inside the extent (a cast or an unbox that keeps the expression it wraps: no new rows at all) or a subtree written at the buffer's end, whose children can be reference rows to unchanged subtrees of the original (`refLeaf`). The rows left in the extent are dead.

- **Hooks see the target.** A mini-phase never sees a reference row as row `i`; scans, the copying walk, the importer and the checker follow it. A hook that reads a child by offset dereferences it first (`deref`). A reference row has no symbol, type or tree, so code that does not follow references fails at once rather than reading a stale node.
- **A second rewrite** of a node reached through a reference is made at the node's own row, which leaves a chain that `deref` follows; a new reference always names the end of a chain. A reference never stands at a member table's root: a rewrite of a whole member also points the table at the target.
- **Compaction.** Every copy of a subtree (the copying walk, `copySubtree`) leaves the references behind; `copySubtree` copies unflagged subtrees as blocks and follows only the paths a flag marks down to each reference. Reference rows live from posterasure to the end of lambdalift, the phases that follow them. Constructors, mixin, cleanup and delambdafy read children by offset in many places, and making them follow references would touch about fifty sites in other ports, so under the window each member chunk that holds a reference is copied once at the end of lambdalift's slot (on Pekko 1,235 members, 62,000 rows, under 1 ms).
- **Scan cost.** A buffer counts its reference rows; while the count is zero the masked scan is the old one. With references the scan adds the `REF` bit to its mask, so a block of 64 rows without one costs nothing more. A synthetic benchmark of 1 million rows (load average 40, indicative) puts the scan at 2.1 to 2.4 ns per row without references, 2.4 to 2.5 at 0.14% reference rows (a flattened copy of the same trees: 2.3 to 2.5) and 2.9 at 0.65%. Pekko's posterasure leaves 3,323 references, about 0.4% of the rows and only in 223 units.

### Symbols and types: scalac's objects at first, class-local writes from the start

Symbol and type columns index per-class tables of scalac's own `Symbol` and `Type` objects. This keeps export, import and the oracle comparison simple, and defers the question of a flat symbol table.

What changes from the start is where the passes write. Lambdalift, flatten, mixin, constructors, cleanup and delambdafy create symbols, change owners and flags, and add or remove members. In the window those writes go to tables owned by the class being transformed: an overlay over the symbol table as it stood at the window's start. Nothing in the window reads a symbol's info through phase travel; a pass asks the overlay. The importer applies the overlay to the real symbol table at the window's end, in class order.

This is the decision the parallelism result depends on. If the overlay is complete, classes are independent and the order of application is the only sequential step.

### Reads that cross classes are published, not discovered

Some late-phase facts about one class are read while transforming another: mixin reads the members of every trait a class inherits, including traits compiled in the same run, and a reference to a nested class needs its flattened name. Before the window is built, a census on Pekko (instrumenting scalac's own late phases) lists every read of a symbol owned by a different top-level class in the same run, by phase and kind.

The expected answer is a small per-class summary (members visible to other classes after the window, flattened names) that can be computed from the class's export alone, in a first stage that runs for all classes before any body is transformed. If the census shows reads that depend on another class's transformed bodies, those passes stay sequential and the document is revised.

### Fusion by pass shape

The passes in the window are of three shapes, and they fuse differently:

- Local rewrites (cleanup, most of delambdafy, the expression half of constructors and mixin) fuse into one scan with a dispatch on the tag byte, as Scala 3's MegaPhase does with its mini-phases. Each mini-phase sees a node after the earlier ones have rewritten it and its children.
- Analyses (lambdalift's free variables, constructors' field usage) are read-only scans that fill side tables before a rewriting scan. Scans are cheap in this form, so an analysis is not a reason to avoid fusing the rewrites around it.
- Member-table edits (flatten, adding forwarders and lifted methods) do not walk bodies at all.

The target is two rewriting scans per method for the whole window where scalac has six walks. How far the six fuse is a result of the experiment, not an assumption: each fused group must reproduce the output of the phases it replaces.

### A Java kernel under Scala mini-phases

The pipeline's kernel (storage, scans, mini-phase dispatch) is Java in the compiler's source tree. The mini-phases, the exporter, the importer and the settings are Scala. The JIT's treatment of the hot loops is easier to inspect and to keep stable without Scala collections and closures in them, and the model the numbers come from is Java.

## What a pass looks like

Two cases from cleanup, as they are on the baseline and as a mini-phase in the window. The API names are a sketch.

Today, each phase is a `Transformer` whose `transform` matches on tree objects, rebuilds through `treeCopy`, re-types what it builds and recurses:

```scala
def transformApply(tree: Apply, fun: Tree, args: List[Tree]): Tree = tree match {
  // scala.Nil  ~>  a direct reference to the Nil module
  case Apply(Select(qual, nm), Nil) if nm == nme.Nil && qual.symbol == ScalaPackageObject =>
    typedWithPos(tree.pos)(gen.mkNil)

  // Drop the TypeApply that erasure left around `synchronized`
  case Apply(TypeApply(sync, _), _) if sync.symbol == Object_synchronized =>
    treeCopy.Apply(tree, sync, args).transform(this)
  ...
}
```

In the window, a mini-phase declares the tags it handles and is called when a node of that tag is complete in the output buffer, its children already rewritten by this and the earlier mini-phases. It matches by reading tags and symbol ids at known offsets and edits the rows in place:

```java
final class CleanUpMini extends MiniPhase {
  CleanUpMini() { handles(APPLY); }

  @Override void leaveApply(Out o, int app) {
    int fun = app + 1;                                   // first child follows its parent

    // scala.Nil  ~>  a direct reference to the Nil module
    if (o.tag[fun] == SELECT && o.name[fun] == names.Nil
        && o.sym[fun + 1] == defs.ScalaPackageObject && o.size[app] == 1 + o.size[fun]) {
      o.replace(app, IDENT, defs.NilModule, types.NilModuleRef, o.pos[app]);
      return;
    }

    // Drop the TypeApply that erasure left around `synchronized`
    if (o.tag[fun] == TYPE_APPLY && o.sym[fun + 1] == defs.Object_synchronized) {
      int sync = fun + 1, targs = sync + o.size[sync];
      o.delete(targs, fun + o.size[fun]);                // the type arguments
      o.delete(fun, fun + 1);                            // the TypeApply row; `sync` is now the function
    }
  }
}
```

What differs:

- The driver owns the walk. A mini-phase has no `super.transform` and no recursion, so fusing phases is adding them to the driver's list for a tag; the scan visits each node once however many mini-phases handle it.
- A pattern is a few loads from rows that share cache lines with the node: `tag[fun]`, `sym[fun + 1]`. The extractor version loads each child object's header and fields.
- Edits are splices in the output buffer (`replace`, `delete`, `insert`), which holds one method and stays in L1. Sizes of enclosing nodes are written when they close, so a splice does not fix them up.
- The mini-phase assigns the type of what it builds. There is no `typedWithPos`.
- A rewrite that builds new structure around existing subtrees, such as cleanup's `List(a, b, c)` to a chain of `new ::`, moves the children's rows to make room for the new parents. It is the case where the flat form is clumsier than `foldRight(New(...))`, and a builder helper is needed for it.

Readability is the cost of writing against the arrays directly: nested patterns become index arithmetic. Mini-phases are therefore written in Scala against extractors over node indices, and only the storage and the driver are Java:

```scala
final class CleanUpMini(o: Out) extends MiniPhase(o) { import o._
  def leaveApply(tree: Node): Unit = tree match {
    case Apply(Select(qual, nme.Nil), Args()) if qual.symbol == ScalaPackageObject =>
      replace(tree)(Ident(NilModule))

    case Apply(TypeApply(sync, _), args) if sync.symbol == Object_synchronized =>
      replace(tree)(Apply(sync, args))

    case _ =>
  }
}
```

`Node` is a value class over the row index, and each extractor is name-based (`isEmpty`, `get`, `_1`, `_2`) and returns a value class, so a pattern compiles to the same tag and offset reads as the hand-written version and allocates nothing. `args` is a range of rows, packed in a `Long`. On the right-hand side, `Apply(sync, args)` describes rows to write: the parent first, then the named subtrees moved into place.

Two rules follow from indices standing in for objects. A bound name is a position in the buffer, so it is valid until the first edit: a case matches, then makes one `replace`. And the extractors belong to a buffer (`import o._`), which is how a one-field value class reaches the arrays.

A macro that compiles a block of cases into one decision tree over tags is the fallback if the extractor chains do not inline to tight code; it is not the starting point, because the compiler cannot use a macro defined in its own module without another bootstrap stage. The cleanup step checks the generated bytecode and the JIT's output for allocation and for residual calls.

## First result: cleanup as a mini-phase

`-Yflat-cleanup` runs cleanup over flat trees for whole compilation units, between mixin and delambdafy; `-Yflat-check` also runs the tree cleanup and compares the two results node by node (class, symbol, type, position, name, constant).

What it covers: every cleanup case except reflective calls and a generic `Array.apply` with a class tag that is not materialised (both need fresh locals and a typer pass over a large synthesised tree). The String switch creates label symbols and draws their names in the order the tree cleanup does: before the switch's cases are transformed, and nested switches in the order the rewritten switch reaches their bodies, which is by hash, not source order. Names are drawn only in the copying scan, which runs once per member, so a member that restarts does not draw twice. The other cases stamp out a fragment typed once per run (a static call such as `java.lang.Double.isNaN(x)`, `java.lang.Integer.TYPE`) or assign the types themselves. A new row's position follows `atPos`: it is given at the root of what the tree cleanup positioned, and the importer positions the new tree bottom-up, so unpositioned new nodes take their position as the tree cleanup's would.

A member the hooks cannot handle takes the tree cleanup on its own, in its class's typer context, and the static members it adds (the reflective-call caches) go to the front of the class's member table. The whole unit falls back only when the exporter cannot represent it (a `DefDef` without exactly one parameter list).

`-Yflat-check` compares symbols created in the phase by where they occur (name, flags, owner, info), and runs the tree cleanup with the fresh-name counters reset to where the flat phase found them, so a difference in numbering shows as a mismatch. A mismatch is a compile error. The system properties `scalac.flat.cleanup`, `scalac.flat.check` and `scalac.flat.log` turn the phase and the check on, and send statistics to a file, for test runners that do not pass options through.

On Pekko (423 Scala units, about 1.0M tree nodes):

- All 423 units go through the flat phase, with no member falling back.
- The trees it produces match the tree cleanup's in every unit, and the classfiles are byte-identical.
- Extractor patterns over value-class node indices compile to integer code with no allocation, as intended.
- 299 units need no rewrite at all, and there are 433 rewrites in 382 members of the rest.

On partest's `pos`, `run` and `jvm` categories with the phase and the check on, every test passes with no mismatch. Of 123k units compiled, 1,185 fall back whole for a `DefDef` the exporter does not take, and 485 members take the tree cleanup: 461 reflective calls, 22 generic `Array.apply` with a class tag, 2 String switches on a literal.

Storage follows the design's chunks. The exporter writes a unit's rows contiguously, and each template outside a method gets a member table (`Members`) with one entry per statement, pointing at the statement's subtree: a chunk is a buffer and a row, so the exported rows serve as the initial chunks without a copy. The table, not the rows after the template's header, is the class body, so members are added, removed, replaced and reordered without touching any chunk. A nested class that is a member has its own table; a class inside a method body stays in the method's chunk. A package's statements are a table too.

The driver walks packages and class headers itself and scans each member in place. When a hook replaces a node, the member alone is redone through a scratch buffer sized for one member and reused, the result is appended to a per-unit chunk store, and the member's table entry points at it. A mini-phase resets state that spans nodes in `startMember`, which runs before each member's scan and before its redo. Class and package rows are scanned in place and may not be rewritten. The importer rebuilds packages and templates from their tables and reuses the trees of unchanged members.

Timing, in one JVM, compiles 4 to 12 of twelve, on the laptop with other builds running (indicative only: not a perflab measurement). Each row is the range in the quieter of two alternating rounds of the two settings:

| | ms per compile |
|---|---|
| Tree cleanup, whole phase, all 423 units (`-Yflat-check` alone) | 22 to 42 |
| Flat cleanup, whole phase | 25 to 51 |

| Part of the flat phase | ms | rows | ns per row |
|---|---|---|---|
| Export from trees, with member tables | 13 to 39 | 1.0M | 13 to 39 |
| Scan in place with cleanup's hooks, all units | 8.4 to 9.4 | 1.0M | 8 to 9 |
| Copying scan of the 382 members with a rewrite | 1.6 to 2.5 | 31k | 50 to 80 |
| Import to trees | 0.9 to 1.1 | | |

Copying whole units instead of members, in an earlier session, took 6.5 to 7.5 ms for 344k rows, and export without member tables 12 to 21 ms.

A CPU profile of the phase splits the in-place scan into 4.5 parts driver to 7.2 parts hooks, with another 1.6 for the Java entry-point check on each class.

What the numbers say about the design:

- A scan with a real phase's hooks costs 7 to 10 ns per row where the tree walk costs about 27 ns per node. That is the model's factor, on real code, with patterns written as extractors.
- The hooks are cheap. Each `Apply` is matched on entry and again on leaving, against about ten cases in sequence, and that is 4 to 6 ns per row. The pattern-compiling macro is not needed yet.
- Copying is what costs per row: with four reference columns each paying a GC write barrier, a copied row costs as much as a node of the tree walk it replaces. Copying only the members a hook rewrites cuts the copied rows from 344k (41% of the rows, for whole units) to 20k for the same 294 rewrites, and the copy from as much time as the scan to a tenth of it. The copy per row is dearer than a whole-unit copy because a redone member is copied twice (to the scratch buffer, then to the chunk store) and its scan up to the rewrite is thrown away.
- Export costs about one tree walk. It is paid once per window, so a window pays for itself only when it replaces several walks.
- Import is free when it reuses the trees of unchanged members.
- A guard that reads a `def` in `Definitions` (`ArrayModule_genericApply`, `Symbol_apply`) once per node cost 80 ms before it was resolved once per run. The tree version hides this behind patterns that rarely match; flat guards run far more often.

The prototype deviates from the design above in two ways: the unit of work is the compilation unit, not the class; and columns hold object references, not indices into per-class tables.

## Second result: flatten as member-table edits

`-Yflat-flatten` lifts every class that is a member of a class to the end of its package's table, outer before inner, by moving table entries: no body row is read, copied or written. It implies `-Yflatten-skip-types`, which leaves class type prefixes alone and the static-module `Select` rewrite to the back end; the symbol-table side stays with scalac's info transformer. `ports/flatten-port.md` has the details.

On Pekko: all 423 units flat, 2,442 classes lifted, 0 mismatches against the tree phase under `-Yflatten-skip-types`, classfiles byte-identical to the unmodified compiler's, alone and with `-Yflat-cleanup`. No class is inside a method body at flatten's input.

Timing, one JVM, compiles 4 to 12 of 12, on the busy laptop (indicative):

| | ms per compile |
|---|---|
| Tree flatten, types rewritten | 42 to 70 |
| Tree flatten, `-Yflatten-skip-types` | 4 to 7 |
| Flat flatten, whole phase | 16 to 32 |
| of which export | 18 to 26 |
| of which table edits, scope unlinks and import | about 2 |

The pass is as cheap as the design said a member-table edit would be, and export is the whole cost: a standalone flat phase is slower than the skip-types tree phase, which walks only packages and templates. Flatten pays only inside a window that shares one export with its neighbours.

## Third result: one export across four phases

`-Yflat-window` exports each unit once at the start of constructors, keeps the flat form through flatten and mixin, and imports it once at the end of cleanup; each pass still runs in its own phase slot. `WINDOW.md` has the details, the timing and the evaluation.

- Byte-identical on Pekko, on the library, reflect and compiler sources, and partest `pos`, `run` and `jvm` pass, all with and without `-Yflat-check`, which reports 0 mismatches in every phase.
- On Pekko (laptop, indicative) the four phases take 121 to 133 ms with the window against 142 to 146 ms for scalac's tree phases with `-Yflatten-skip-types` and 185 to 192 ms for scalac's default: a win of 6 to 17% over the fair tree baseline, under 1% of the compile, not resolved in whole-compile time. The window allocates about 60 MB more.
- Of the window's time, about half is scalac's own mixin code (member stage, building and typing new definitions), 22 ms is the export, and the flat passes together are about 33 ms.
- A form kept across phases is colder than one just exported: cleanup's scan takes 12 ms over it against 9 ms right after its own export.
- What a pass reads as a tree must be current: a member constructors rebuilt is imported when mixin first reads it, and its rows adopt the imported trees, so the final import reuses them.

The export is paid once whatever the window's width. `-Yflat-window6` widens the window to lambdalift and delambdafy: 205 to 268 ms on Pekko against 274 to 332 for the six tree phases with `-Yflatten-skip-types`, with lambdalift's slot level and the gain in the phases after it (`WINDOW.md`).

## What is measured

- Per pass, on a replayable dump of Pekko's exported classes under JMH: ns, instructions and L1D misses per node, against the same phases of the baseline measured with `-Yprofile-enabled`.
- Whole compile on m4, paired against the tip, with export and import included and reported separately.
- Scaling over a threads axis once the overlay is complete; output with N threads must equal output with one.
- Coverage of Pekko by class and by node.

## Risks

- Conversion at both ends of a narrow window may cost more than the window saves. The replayable dump measures the passes without it; the whole-compile number says when the window is wide enough to pay for it.
- The overlay may be large: code inside the window calls into scalac helpers (`TreeGen`, `Definitions`, `typer.typed`) that read and write the symbol table freely. Passes in the window assign types themselves, as one-pass erasure (upstream PR 11462) does, and do not call the typer.
- Byte-identical output constrains member order, fresh-name numbering and symbol creation order. Fresh names need a per-class counter that reproduces scalac's sequence, or the oracle needs a normaliser; the first is preferred.
- Symbols and types remain scattered objects, and the young-generation result suggests their locality matters as much as the trees'. If the passes' misses move to symbol and type loads, a flat symbol table becomes part of this rung rather than the next.

## Prior art

- Scala 3's MegaPhase: Petrashko, Lhoták and Odersky, "Miniphases: compilation using modular and efficient tree transformations" (PLDI 2017).
- TASTy: flat pre-order trees addressed by offset, with subtree lengths and a shared name table.
- Zig and Carbon: syntax and semantic IR as struct-of-arrays with integer references.
- On the fork: unit-major order (PR 242), one-pass erasure without a typer (upstream PR 11462), the `claude/eraser-fusion` and `faster/erasure-fuse-mixin` branches, and the tree-layout model.

## Plan

Each step ends byte-identical on Pekko and committed.

- TODO Census of cross-class symbol reads and of symbol-table writes in lambdalift..delambdafy on Pekko.
- DONE Flat storage, exporter and importer, and cleanup's symbol-free cases as a mini-phase, byte-identical on Pekko (`-Yflat-cleanup`, `-Yflat-check`).
- DONE Attribute the scan's cost: hooks 4 to 6 ns per row, copying 22 to 31.
- DONE Member tables and per-member chunks: only a member with a rewrite is copied, through a reused scratch buffer, and mini-phase state restarts at each member.
- DONE Package tables; flatten as member-table edits, byte-identical on Pekko (`-Yflat-flatten`).
- TODO Integer columns.
- DONE The rest of cleanup's cases, natively or as one member through the tree cleanup; per-member fallback; partest with the check on.
- TODO Reflective calls and a generic `Array.apply` with a class tag natively: static members, fresh locals, typed fragments.
- TODO Export of a `DefDef` without exactly one parameter list, the last whole-unit fallback.
- TODO Replayable dump and the JMH harness in perflab.
- DONE Constructors as member-table edits and new rows (`-Yflat-constructors`, `ports/constructors-port.md`): every Pekko class flat and byte-identical; a class that needs specialization or DelayedInit takes the tree phase, per class. Its symbol-table writes are made on import.
- DONE Lambdalift's rewrite over flat rows after scalac's own analysis (`-Yflat-lambdalift`, `ports/lambdalift-port.md`): 1,747 of 1,778 Pekko classes flat and byte-identical, alone and with the other four flat phases; outer paths and captured variables take the tree rewrite, per class.
- DONE One export across constructors, flatten, mixin and cleanup (`-Yflat-window`, `WINDOW.md`): byte-identical on Pekko, the library and the compiler, partest with the check; 6 to 17% faster than the tree phases with `-Yflatten-skip-types`.
- DONE One export across all six phases (`-Yflat-window6`, `WINDOW.md`): byte-identical on Pekko, the library and the compiler, partest with the check; 19 to 25% faster than the six tree phases with `-Yflatten-skip-types`, with lambdalift's slot level with its tree phase.
- TODO Lambdalift without trees in the window: its analysis on rows, proxies written as rows, and constructors reading rows, so the adoption after lambdalift goes.
- TODO The overlay: each phase's symbol writes moved into it.
- TODO Export buffers sized exactly.
- DONE Mixin's forwarders written as rows rather than built, typed and exported (`ports/mixin-port.md`).
- DONE Delambdafy's body rewrites as one scan and its bridges as member-table insertions (`-Yflat-delambdafy`, `ports/delambdafy-port.md`): every Pekko unit flat and byte-identical, alone and with the other five flat phases, partest with the check; factory calls written as rows, scalac still builds each boxing bridge.
- DONE Posterasure as the window's first phase (`-Yflat-posterasure`, `-Yflat-window7`, `ports/posterasure-port.md`): types mapped through a per-type cache as the export writes them, casts and unboxes removed in the members that have one; byte-identical on Pekko, the library and the compiler; the export moves from lambdalift's slot to posterasure's, which stays level with its tree phase.
- TODO Fuse across the widened window; report scans per method.
- DONE Unit-major order across the six- and seven-phase windows (`PARALLEL.md`): byte-identical on Pekko, the library and the compiler, partest with the check; 17 times fewer live rows, level to 8% faster.
- DONE Unit-major as the window's default order; `-Yflat-phase-major` for comparison.
- PARKED Classes in parallel; threads axis: needs a thread-safe symbol table (`PARALLEL.md`).

Future work, outside this rung: bytecode emission straight from chunks; the window moved back through erasure to pickler; a flat symbol and type table; the front-end census (how many method bodies can be typed against frozen signatures).
