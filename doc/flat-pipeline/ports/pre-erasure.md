# The phases before erasure: a second flat window

Status: survey of uncurry, fields, tailcalls and explicitouter on Pekko; tailcalls ported as a standalone flat pass (`-Yflat-tailcalls`); `-Yflat-window-pre` runs uncurry, fields, tailcalls and explicitouter, with uncurry writing the rows as its export (`uncurry-port.md`), byte-identical on the four corpora; on Pekko (laptop) the five slots uncurry to explicitouter take 174 ms against 245 for the tree phases and 221 for the window starting at fields (`-Yflat-window-pre-from:fields`), with nothing clearly visible in the whole compile. Specialization is out of scope: every measurement here is taken with `-no-specialization` on both sides; with specialization on, the window ends after tailcalls and explicitouter runs on trees. Erasure and posterasure are studied elsewhere and not touched.

The question is structural: in a window of flat phases before erasure, where would trees still be built, walked and exported, and how much of each phase's time is walking and rebuilding trees, which rows replace, rather than scalac's symbol and typer work, which they do not.

## Method

- **Time split.** CPU profile (async-profiler, 100 µs, collapsed stacks) of six Pekko compiles in one JVM, `-no-specialization -Ystop-after:posterasure`, on the loaded laptop. Each sample under a phase is put in one category: typing (a `Typer`, or a `TypeAssigner` typing new trees), info transforms (`transformInfos`, reached from any `Symbol.info` read at the phase), symbol creation (`newSymbol`, `cloneSymbol`, `newLabel` and the like), rewrite (tree constructors, tree copiers, `TreeGen`), type operations (type maps, `asSeenFrom`, `memberType`, base types) and walk (the rest: the transformer's recursion and its per-node tests). The first four win wherever they appear on the stack; rewrite and type operations by the innermost frame. Shares are of the phase's samples; the ms column is that share of the phase's m4 time (uncurry 142, fields 47, tailcalls 47, explicitouter 73 ms per Pekko compile), which assumes the laptop's split holds on m4.
- **Census.** A scratch patch (not committed) wraps each phase's `apply(unit)`: it records every input node by identity, then classifies each output node as unchanged, a copy (same class, position, symbol and name as an input node: an ancestor rebuilt by a tree copier), or fresh, and counts members of each template that are unchanged, changed or added, `DefDef`s rebuilt, nodes retyped in place, symbols created, `Typer.typed` and `TypeAssigner.typed` calls, info transforms run, and whether `FlatTrees.exportTree` takes the phase's input. One Pekko compile, `-no-specialization`.

## Summary

| | uncurry | fields | tailcalls | explicitouter |
|---|---|---|---|---|
| m4 ms per Pekko compile | 142 | 47 | 47 | 73 |
| walk | 41% (58 ms) | 42% (20) | 58% (27) | 59% (43) |
| rewrite (building trees) | 11% (15) | 6% (3) | 4% (2) | 2% (1) |
| type operations | 36% (52), mostly retyping every node | 4% (2) | 3% (2) | 14% (10) |
| typing new trees (assigner + typer) | 6% (8) | 16% (7) | 4% (2) | 4% (3) |
| info transforms | 3% (4) | 32% (15) | 13% (6) | 22% (16) |
| symbol creation | 3% (4) | 0% | 19% (9) | 0% |
| input nodes | 727k | 793k | 804k | 808k |
| fresh nodes (rewrite roots) | 61.6k (42.8k) | 11.2k (3.0k) | 3.5k (0.5k) | 38.7k (20.3k) |
| nodes retyped in place | 82.9k | 0 | 0 | 1 |
| template members (40.8k): changed / added / removed | 28,817 / 1,230 / 0 | 390 / 1,567 / 598 | 221 / 0 / 0 | 4,608 / 3,529 / 0 |
| classes touched (of 4.2k) | 3,921 | 415 | 135 | 1,639 |
| `DefDef`s rebuilt (of about 32-36k) | 25,907 | 174 | 295 | 4,220 |
| symbols created | 50.5k | 2.1k | 50.5k | 4.0k |
| `Typer.typed` nodes / `TypeAssigner.typed` calls | 182 / 24.0k | 110 / 2.5k | 916 / 4.3k | 0 / 0 |
| exporter takes the input | 20 of 423 units | 93 of 423 | all, with `TypeDef` added | all, with `TypeDef` added |
| level | body: every member | class, plus rare local lazy vals and objects | body, a handful of members | body (outer paths, flag writes on every `Select`) and class (outer fields, accessors, constructor parameters) |

Ranked by the time a flat window would recover from walking and rebuilding trees:

1. **explicitouter**, about 25 to 30 ms. Its walk (43 ms) is the largest walk among the three phases the exporter can take, and its rewrites are confined: 20k rewrite roots, almost all `$outer` selections, in 4.6k of 40.8k members. But the walk is not empty work: every `Select` is checked for a private or protected symbol accessed from another class, with a flag write, so a scan must visit every `SELECT` row. Difficulty: high.
2. **tailcalls**, about 30 ms on m4 by the laptop's ratio, demonstrated below. Walk 58%; 193 of 32k members hold a call to an enclosing method. Difficulty: low; done.
3. **fields**, about 15 to 20 ms. Class-level: accessors and fields added and removed in 415 classes, body changes only for local lazy vals and local objects. Difficulty: moderate, and it needs `ModuleDef` in the exporter.
4. **uncurry: not worth porting as a flat pass.** It changes 71% of members and rebuilds 81% of `DefDef`s, so a flat uncurry copies nearly every row, which costs what a tree node costs. Its value to a window is as the exporter: if uncurry wrote rows instead of trees, the window's export would be free.

A second window over fields, tailcalls and explicitouter is worth about 50 to 60 ms of 2.76 s on m4 (2%) after paying for one export and one import, if the three passes reach the per-row costs tailcalls reaches. What blocks it: the exporter cannot take uncurry's input or fields' input (`ModuleDef`, a `DefDef` without exactly one parameter list), explicitouter's flat pass needs outer paths written as rows, and the window must import before erasure.

## Per phase

### uncurry

What it does to the trees: flattens parameter lists of every `DefDef` and every curried `Apply`; adds `()` to every reference to a nullary method (`applyUnary`); turns by-name arguments into functions and by-name references into `apply()` calls; wraps varargs in arrays; lifts lambda bodies into methods (`$anonfun$…`, with `delambdafy:method`), cloning parameter symbols; lifts `try` in expression position into a local method; rewrites non-local returns; replaces type trees by `TypeTree`s; and retypes every node with the `uncurry` type map (`result.setType(uncurry(result.tpe))`).

Measured: 28,817 of 40,786 template members changed, 25,907 of 31,948 `DefDef`s rebuilt, 61.6k fresh nodes under 42.8k rewrite roots, of which about 37k are `Apply(f, Nil)` added to nullary references, 2.8k `TypeTree`s and 2.6k `Block`s; 82.9k nodes keep their identity but take a new type. 50.5k symbols created (lifted lambda methods and cloned parameters). Typing is almost all `TypeAssigner` (24k calls); the typer proper types 182 nodes (non-local returns, class tags for varargs arrays).

Time: walk 41%, type operations 36% (the type map over each node's type: `TypeRef.mapOver`, `applyToSymbolInfo`), rewrite 11%, typing 6%.

State across units: `nonLocalReturnKeys` per run; `byNameArgs`, `noApply`, `newMembers` per unit.

Flat form: the input has curried `DefDef`s (12,050 of 31,948 without exactly one parameter list) and `ModuleDef`s; the exporter takes 20 of 423 units. Since the output differs from the input in most members, a flat uncurry is a copying rewrite of nearly every row; the per-node type map stays whatever the form. Under a looser oracle (identical bytecode, not identical trees) the per-node retyping may be avoidable, since erasure assigns types again; unmeasured. Verdict: not a pass to port; a candidate to be the window's writer of rows.

### fields

What it does: for each class and trait, synthesises fields for vals, accessor bodies (`this.x`, `this.x = v`), setters for trait vals, lazy val accessors with bitmaps and slow paths, and module accessors; removes the `ValDef`s that became fields; in method bodies, rewrites local lazy vals and local objects into a holder and an accessor.

Measured: 1,567 members added, 598 removed, 390 changed, in 415 of 4,220 classes; 174 `DefDef`s rebuilt, 887 added; 11.2k fresh nodes under 3.0k roots, nearly all new definitions (`DefDef` of accessors and setters, `ValDef` of fields and bitmaps). 2.5k `TypeAssigner` calls type the new definitions; 110 nodes go through the typer. 44k info transforms run under fields' phase, its own class-info transform among them.

Time: walk 42%, info transforms 32%, typing new definitions 15%, rewrite 6%.

State across units: `moduleOrLazyVarOf`, bitmap infos and slow-path symbols per run.

Flat form: class-level, like constructors and mixin: new members are member-table insertions, and their shapes are fixed (getter, setter, field, bitmap test and set) and could be written as typed rows, as mixin's forwarders are. The bodies need a masked scan for lazy local vals and local objects only. The exporter rejects 330 of 423 units at fields' input for `ModuleDef` (and `TypeDef`, now taken). Under a looser oracle the stamped accessor rows need not reproduce the assigner's types and positions node for node, which removes most of the difficulty. Info transforms (15 ms) stay.

### tailcalls

What it does: for each `DefDef` that is not a constructor or accessor, looks for calls to itself in tail position (through `if`, blocks, translated matches and their `matchEnd` labels, `try` without `finally`, `&&` and `||`), and when it finds one wraps the body in a `LabelDef` with a `this` copy and turns the calls into jumps with casts. It does not look inside `Function`s.

Measured: 221 members changed in 135 classes, 295 `DefDef`s rebuilt (the rewritten ones and those enclosing a rewritten local method); 3.5k fresh nodes, mostly casts and `Block`s. 50.5k symbols created: for every effectively final method the transformer forces its label (`isTransformed` reads the lazy `label`), creating a label and a parameter symbol and computing the method's type at the phase, whether or not the method is rewritten. Fewer than 200 of those labels are used.

Time: walk 58%, symbol creation 19% and info transforms 13% (both mostly the eager labels), rewrite 4%, typing 4%.

State across units: none beyond the transformer's per-unit maps.

Flat form: body-level but sparse, which is what the masked scan suits. Its typer needs are casts and a `LabelDef` of fixed shape, which could be stamped; under a looser oracle the cast types need not match the assigner's. Ported; see below.

### explicitouter

What it does: in each inner class adds an `$outer` field and accessor, and outer accessors for inner mixins (class-level); adds an outer parameter to inner class constructors and an outer argument to `new` of an inner class; rewrites references to an enclosing class's `this` into `$outer` chains; rewrites the pattern matcher's `<outer>` tests; maps `this`-types in type arguments to outer paths; and, for every `Select`, makes a private symbol accessed from another class not private and a protected one not protected (symbol flag writes). Every node is retyped with explicitouter's info transform, which returns the same type in all but one node on Pekko.

Measured: 3,529 members added (outer fields and accessors) and 4,608 changed in 1,639 classes; 20.3k rewrite roots, of which 12.2k are `Select($outer)` and 0.9k `This`; 4,220 `DefDef`s rebuilt, which is every constructor, because `copyDefDef` copies each constructor whether or not it gains a parameter. 4.0k symbols created. No typer calls counted; the outer accessors are typed with the transformer's own typing.

Time: walk 59%, info transforms 22%, type operations 14%, typing and rewrite 4%.

State across units: none of its own; it writes flags of symbols in other classes (`makeNotPrivate`, `notPROTECTED`), the cross-class writes the window design assigns to an overlay.

Flat form: the exporter takes the input (with `TypeDef`). A scan must visit `THIS`, `SELECT`, `APPLY` of constructors, `TYPEAPPLY` and `NEW` rows, and every `SELECT` row reads its symbol and owner, so the scan is a larger fraction of rows than tailcalls' 19%. Outer paths are chains of fixed shape (`this.$outer().$outer()`) that could be written as typed rows. Class-level additions are table insertions. The constructor parameter changes a `DefDef`'s parameter list in place. Under a looser oracle the outer-path rows need not carry the exact singleton types the tree phase assigns.

## What the window would cost and save

The kernel's costs from the late window carry over: export about 13 ns per row on m4 (10.8 ms for 834k rows), a masked scan about 3.5 ns per visited row, and an import that reuses unchanged members nearly free.

At explicitouter's input Pekko has about 800k nodes, so one export costs about 11 to 15 ms on m4, and one import, with most members unchanged in tailcalls and fields but a fifth changed by explicitouter, a few ms. Against that, the estimated savings: tailcalls about 30 ms (measured below on the laptop, scaled), fields 15 to 20 ms, explicitouter 25 to 30 ms. A window over the three pays about 50 to 60 ms net, 2% of the compile, provided each pass's rows-side cost stays as low as tailcalls'. Of the four phases' 309 ms, the time the window does not touch is uncurry's 142 ms, the info transforms (about 37 ms in the other three, which move to whichever phase first reads the symbols), and the symbol and typing work in fields and explicitouter.

A window that also covered uncurry would need uncurry to produce rows: its walk and per-node retyping (about 110 ms) are paid in any form, but the export after it (11 to 15 ms) would go, and the exporter's two limits at uncurry's input (`ModuleDef`, curried `DefDef`s) would not arise.

The looser oracle makes fields and explicitouter much easier (their new definitions and outer paths could be stamped as rows without reproducing the tree phase's types and positions node for node) and might remove uncurry's per-node retyping; tailcalls was ported under the exact check.

## The tailcalls port

`-Yflat-tailcalls` (system property `scalac.flat.tailcalls`) exports each unit, then for each member reads only its `DEFDEF` and `APPLY` rows, found 64 rows at a time from the tag column. It keeps a member that holds an `Apply` whose symbol is that of an enclosing `DefDef`, or a `DefDef` annotated `@tailrec` (which the transformer reports on even when it rewrites nothing). A kept member goes through scalac's tail-call transformer on its own tree, in its class's owner, and if the result differs it is exported into a store and replaces the member's table entry. A unit with no changed member keeps its tree; the others are imported from their tables. `-Yflat-check` runs the tree phase on the whole unit and compares node by node, symbols made in the phase matched by name, flags, owner, info and position, and the existential types of casts by their printed form; a mismatch is an error.

Kernel addition: the exporter carries a `TypeDef` (a type member or alias, which reaches the phases before erasure) as an opaque row. With it every unit at tailcalls' input exports; the `DefDef` limit does not arise after uncurry.

On Pekko: 423 units, 818k rows, 32,317 members; the scan visits 153,877 rows (19%) and keeps 193 members, of which 171 are rewritten (29k rows); 356 units are unchanged. On the library, reflect and compiler sources: 457, 241 and 301 members kept of 28.9k, 18.5k and 21.1k, of which 212, 130 and 180 are rewritten.

Correctness: Pekko classfiles identical to the base build with `-Yflat-tailcalls` and with `-Yflat-tailcalls -Yflat-check`, 0 mismatches; the library, reflect and compiler sources compiled by the quick compiler give classfiles identical to no flags in both settings, 0 mismatches; `FlatTailCallsTest` compares bytecode with and without the flag and the check. partest `--pos --run --jvm` with `-Dscalac.flat.tailcalls=true -Dscalac.flat.check=true`: all 4,088 pass; over 8,860 compiler runs 8,978 units go through the flat pass with 0 mismatches, 338 members kept and 179 rewritten, and 11 units fall back whole for a `ReferenceToBoxed` tree.

Timing, warm, one JVM, Pekko compiled 10 times per setting with three settings alternating (tree, flat, flat with the check), compiles 4 to 10, all with `-no-specialization`, on the loaded laptop (indicative):

| | median ms (min to max) |
|---|---|
| tailcalls phase, tree | 64.5 (42.5 to 103.7) |
| tailcalls phase, flat | 39.0 (26.1 to 49.0) |
| of which export | 23.7 (14.1 to 27.4) |
| of which scan | 4.5 (3.1 to 4.9) |
| of which redo of the kept members by the tree transformer | 9.0 (6.9 to 12.2) |
| of which import | 0.8 (0.4 to 1.1) |
| check setting: flat parts, and the tree phase on the same units in the same compile | 37.1 against 52.4 |

The pass without its export (scan, redo, import: about 14 ms) is a quarter of the tree phase; the export is the larger part of the flat phase. Part of the gain is not rows: the tree phase creates two symbols and computes a type for every final method it walks, about a third of its time, and the flat pass runs the transformer only on the kept members. In a window the export is shared; tailcalls' own share would be about 14 ms against 52 to 64, a saving of 40 to 50 ms on the laptop, about 30 on m4 by the ratio of the phase times.

For a window over fields, tailcalls and explicitouter to pay, one export and import (about 25 ms on the laptop for these rows) must cost less than the three passes save between them; tailcalls alone saves about that much.

## The window

`-Yflat-window-pre` (system property `scalac.flat.windowpre`) exports each unit at fields' start and imports it at the end of the window, before erasure. Under `-no-specialization` the window passes over specialize, whose transform does nothing then, and ends after explicitouter; otherwise it ends after tailcalls. It composes with `-Yflat-window7`, and like the late windows runs unit by unit unless `-Yflat-phase-major` is given.

- **Exporter.** An object is a class row whose symbol is the module until fields turns it into its module class's; nested objects are structural, like classes.
- **fields.** Scalac's transformer walks packages and classes, so the fields, accessors, bitmaps and module accessors a class gains are scalac's own, appended to the member table; the `ValDef`s that become fields leave the table. A member goes through the transformer only if it is an accessor or a constant-typed val that fields rewrites, or a masked scan finds a local class, a lazy val or an accessor in it. On Pekko 965 of 31.5k members are kept and 416 rewritten; 888 members are added and 117 removed; 1,206 objects become classes.
- **tailcalls.** As the standalone port, reading the window's form instead of its own export.
- **explicitouter.** The transformer walks the form's current structure, imported as a skeleton whose trees the rows then take as theirs. A member is redone by the transformer if a masked scan finds a reference to an outer class's `this`, an inner class's constructor or a call to one, the pattern matcher's outer test, a type argument the outer type map changes, a class, or a tree carried whole; every other member keeps its rows, and a second scan makes the phase's flag writes (not private at a selection from another class or an `@inline` method, not protected at a selection without a super qualifier from a subclass, both at every tree with a type symbol) through the transformer's own methods for them. On Pekko 1,070 of 32.3k members are kept (603 for a local or anonymous class, 126 for an inner constructor call, 124 for an outer `this`, 97 inner constructors), 889 rewritten, 183 outer fields and accessors added; the flag scan reads 555k of 806k rows, but does work only for private or protected symbols.
- **Unit-major order**, the default, covers fields and tailcalls; explicitouter always runs phase-major over the kept forms. Explicitouter makes a private member public by expanding its name, and fields in another unit names the module var it clones from a trait's object after that object's name, so explicitouter may only start once every unit is through fields.

`-Yflat-check` compares each phase node by node with the tree phase run on the same input, and the symbol writes: fields' flag writes are recorded under a mask of the bits the tree transform writes and restored around the tree run; explicitouter's flag decisions are recorded on both sides through the transformer's two flag methods and compared as sets. The node comparison treats an outer field that overloads its parent's as equal when the overloaded alternatives are the same, since each lookup makes a fresh overloaded symbol and type.

Correctness: with `-no-specialization`, Pekko, library, reflect and compiler classfiles are identical to the tree build with the window alone, with `-Yflat-check` (0 mismatches, 0 decisions that differ), in unit-major and phase-major order, with `-Yflat-window7`, and with all of them; with specialization on, the window (ending after tailcalls) is byte-identical to the cached baseline with and without the check. `FlatWindowPreTest` compares bytecode of a sample with outer references, objects, lazy vals and private and protected members. partest has not been run with it.

Timing, phase-major order (measured before unit-major became the default), warm, one JVM, Pekko to posterasure 14 times per setting alternating, compiles 3 to 14, `-no-specialization` on both sides, laptop load averages 10 to 20 (indicative), wall ms, median (min to max):

| | tree | window |
|---|---|---|
| fields slot | 32.8 (28.2 to 43.2) | 38.9 (33.9 to 52.1) |
| of which export | | 13.9 |
| of which the pass | | 22.6, of which members added 10.1 and redo of kept members 8.2 |
| tailcalls slot | 36.1 (31.4 to 52.1) | 9.4 (8.5 to 13.0): scan 3.4, redo 4.6 |
| specialize slot (no-op) | 4.2 | 3.8 |
| explicitouter slot | 58.3 (53.7 to 63.8) | 49.0 (45.2 to 101.6) |
| of which structure, keep scan, flag scan | | 1.9, 3.2, 5.5 |
| of which redo of kept members and added definitions | | 31.2 |
| of which import before erasure | | 0.6 |
| the four slots | 133.4 (116.8 to 192.5) | 104.5 (91.3 to 156.1) |
| compile to posterasure | 2,163 | 2,139 |

The window allocates 121 MB in these slots against 66 for the tree phases; the export alone is about 17 ms of the window's 104. Tailcalls gives the most back (27 ms), largely because the tree phase's eager labels are not made for members it does not keep. Fields is slower in the window by its export. Explicitouter saves 9 ms: its redo is three fifths of the slot, and over half the kept members are kept for a local or anonymous class, whose enclosing member is redone whole. Walking into such a class as structure, as packages and classes are walked, would leave only the members with an outer reference to redo. Uncurry, erasure and posterasure are unchanged.

Reference rows (`DESIGN.md`) would apply where a pass now copies a subtree into a new chunk only to change something around it: fields' accessor and constant-val rewrites, and explicitouter's rewritten members, where an outer path replaces a few `This` rows and an inner constructor gains a parameter but the rest of the member is unchanged; each could refer to the unchanged rows instead of re-exporting the transformer's result. They do not help the members kept for a local class, which are redone because the walk does not enter local classes as structure.

## What would fall back

- uncurry: nothing at the exporter, which is uncurry itself; lambdas, by-name and varargs arguments and lifted `try`s take scalac's transformer per subtree, and 166 members on Pekko per member (`uncurry-port.md`).
- fields: nothing on the four corpora; a member the exporter does not take after the transformer is carried as a tree.
- tailcalls: nothing on Pekko or the compiler's own sources.
- explicitouter: nothing at the exporter; outer tests of the pattern matcher (7 members on Pekko) and type arguments with an outer `this` (50) take the tree transformer per member.
