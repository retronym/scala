# Erasure over flat rows

Status: measured, and not worth porting at this rung. The question is whether erasure could run on the flat form, so that the window before it (`-Yflat-window-pre`, uncurry to explicitouter) and the window after it (`-Yflat-window7`, posterasure to delambdafy) become one, and what that would save. A census of the rows erasure would start from, and a row typer that types the members erasure only retypes, both under the system property `scalac.flat.erasure.census` (`transform/FlatErasure.scala`, off by default, measurement only), show that typing rows instead of trees saves little: for the members it can take, the row typer is within a few milliseconds of the tree erasure once each pays for the infos it forces, and a joined window would save 5 to 15 ms on Pekko against the 30 needed to justify it. Erasure stays on trees between the two windows.

Erasure on this branch is the one-traversal erasure without a `Typer` (retronym/scala#256, #259, #268): `ErasureRetyper` is a `TypeAssigner` that pre-erases each tree as it enters it (`preEraseNode`), types it from the erased infos of its symbols and the types of its children, and adapts it to its expected type with `ErasureTypeAdapter` (box, unbox, cast). A `Typer` (`Eraser`) is only the fallback, and on Pekko and the standard library no tree reaches it. "The Eraser's typing" below is therefore the type assigner's typing.

## How it was measured

Pekko (423 units) and the standard library sources, compiled by the quick compiler of this branch (no release optimizer settings) on the patched JDK 26, `-Xmx6g`, on the laptop with load averages of 20 to 26. All timings are indicative; shares and counts are what this note relies on. Every run uses `-no-specialization`: specialization is out of scope for the experiment, so its phase and its specialized members are not studied here (with specialization on, the erasure profile's split below moves by under 2 points per part).

- CPU profile: async-profiler (retronym's build), 200 µs, Java stacks, over compiles 7 to 16 of 16 in one JVM, each to `-Ystop-after:posterasure`; samples are attributed to erasure by the stack and split by the innermost erasure frame and by the innermost frame of the symbol, type, tree or collection code below it. An allocation profile of compiles 5 to 9 is split the same way.
- Per-phase wall time and allocation from `-Yprofile-enabled`, medians of compiles 5 to 16: erasure 327 ms and 89 MB, posterasure 82 ms and 7 MB, explicitouter 113 ms and 32 MB, uncurry 203 ms, refchecks 283 ms. Erasure is 1.6 times uncurry here and 1.3 times on m4 (187 against 142 ms); the m4 figures below scale the laptop shares to m4's 187 ms.
- The census (`scalac.flat.erasure.census=full`): each unit exported at erasure's start as the joined window would hold it, the tree erasure run beside it with an observer, every row classified by what erasure did to its tree, and the row typer run over every member and compared with the tree erasure row by row. With `=time` only the time of each member's typing and of the row typer is recorded; with `-Dscalac.flat.erasure.rowsafter=true` the row typer runs after the tree erasure instead of before it.
- Counters from an earlier scratch patch (not committed): every original tree the retyper types, with its pre-erasure type, what `preErase` turned it into, its type before adaptation and the tree after it; every box, unbox and cast by the site that asked for it; bridges, double-definition checks, fallbacks; info transforms by the phase in which they run.

`-Ystop-after:explicitouter` and `-Ystop-after:erasure` fail on this branch with a null phase: uncurry's `lmfOverridesOk` and erasure's double-definition check travel to a phase the truncated run does not have. The measurements stop after posterasure instead.

## Where the time goes

CPU profile, Pekko, share of the erasure phase (m4 equivalent at 187 ms):

| Part | Share | m4 ms | What it is |
|---|---|---|---|
| Pre-erasure of trees (`preEraseNode`, `preErase`) | 26.4% | 49 | Per-node case analysis, `TypeTree`s and method result types erased, extension-method and array rewrites |
| Double-definition check per class | 19.5% | 36 | Two thirds forcing the post-erasure info of every declared member (`decls.foreach(_.info)`), the rest the pairs cursor |
| Typing, dispatch and the other node kinds (`typedCore`, `typed1`) | 19.3% | 36 | The walk, `mapConserve` over children, tree copies, Block/If/ValDef/DefDef rules |
| Bridges per class | 14.4% | 27 | The overriding-pairs cursor: `memberType` and `asSeenFrom` per pair, erased infos |
| Adaptation (`adaptToType`, box, unbox, cast, qualifier adaptation) | 9.9% | 19 | 41% of it is `<:<` between erased types |
| `typedSelect` | 6.4% | 12 | 85% of it is `memberType`, mostly forcing the erased info of the selected member |
| `typedApply` | 2.4% | 4 | |
| `finishTyped`, fallback, other | 1.5% | 3 | |

The same samples by the innermost frame outside erasure's own code:

| Leaf work | Share |
|---|---|
| Erasure's and the type assigner's own code | 24.9% |
| Symbols (owners, flags, scope and definition lookups) | 21.6% |
| Type operations (type maps, type construction) | 20.5% |
| Collections (`mapConserve`, list building, hash sets) | 14.1% |
| Tree copies, attachments, `setType` | 6.3% |
| Erasure's info transform and erasure maps | 4.8% |
| Earlier phases' info transforms | 2.8% |
| `asSeenFrom`, `memberType`, `baseType` | 2.8% |
| Subtyping | 1.8% |

Counted inclusively, info transforms run inside the erasure phase take 24% of it: erasure's own `transformInfo` 11.7%, uncurry's 6.2%, explicitouter's 1.1%, the rest fields and posterasure. Erasure is the first phase to ask for the post-explicitouter info of most symbols, so it pays for the whole chain of earlier info transforms. In a full compile the erasure info transform runs 220,170 times in the erasure phase (173,572 for symbols of the compiled sources) and 26,800 times in all later phases together; explicitouter's, fields' and uncurry's run 104k to 150k times each in the erasure phase. The back end needs the erased infos of every member of every compiled class and of every member it calls, so almost all of this work moves to a later phase if erasure stops asking first; only infos forced solely by the double-definition and bridge cursors for inherited library members would not be needed later, and those are a small part (46,598 erasure info transforms of library symbols).

Allocation in the phase is 89 MB per compile and GC in the phase about 5 ms (1.5%). By site: typing 29%, bridges 23%, pre-erasure 21%, double definitions 18%, adaptation 9%. By class: types and scopes 22%, symbols 20% (cloned parameter symbols and type histories from info transforms), lists 15%, trees 10%, and 7.5% a closure allocated per pre-erased node (`enteringErasure(preEraseTree(...))` in `preEraseNode`'s default case).

Inside pre-erasure, outside bridges and double definitions: erasure maps of `TypeTree`s and method result types 28%, cloning method parameter symbols in info transforms 9%, the hash-set lookup of `interceptedMethods` for every argumentless call 7% (`Statics.anyHash` on a `Symbol`), `isMethodWithExtension` 6%; the rest is the per-node case analysis and its closure.

The node kinds' share of the retyping time (exclusive time per kind from a `nanoTime` run, inflated by the instrumentation, so shares only): Apply 24%, Select 17%, Ident 13%, DefDef 13% (its result-type erasure), ValDef 5%, Block 4%, Literal 3.5%, TypeApply 3.4%, This 3%, If 2%, LabelDef 1.7%.

## Counts

| | Pekko | Library |
|---|---|---|
| Nodes in the unit trees before / after | 871,356 / 886,363 | 509,806 / 547,562 |
| Original nodes retyped (the rest are type trees and patterns typed in place) | 614,613 | 351,348 |
| Nodes `preErase` reshapes | 15,398 (25.1 per 1,000) | 6,144 (17.5) |
| of which a type application removed (`TypeApply` to its function) | 13,454 | 4,752 |
| of which `asInstanceOf` of a conforming value to `Typed` | 1,787 | 987 |
| of which value-class construction (`InjectDerivedValue`) | 59 | 153 |
| Nodes whose result is wrapped by adaptation | 7,804 (12.7 per 1,000) | 4,464 (12.7) |
| Boxes / unboxes / casts inserted | 4,079 / 1,983 / 7,434 (6.6 / 3.2 / 12.1 per 1,000) | 2,983 / 2,294 / 5,663 (8.5 / 6.5 / 16.1) |
| of the casts, from `Object` / from another class / array | 3,751 / 3,549 / 134 | 2,035 / 3,184 / 444 |
| Adaptations by site: expected type / qualifier of a selection / branch of a conditional or match / other | 11,496 / 1,779 / 95 / 127 | 6,954 / 3,307 / 166 / 513 |
| Selections whose qualifier is adapted, of all selections | 1,365 of 161,472 | 1,941 of 79,070 |
| `adaptToType` calls / with a wildcard expected type / with the same type object | 688,726 / 455,142 / 164,428 | 418,060 / 261,846 / 113,880 |
| Classes / traits / classes with bridges / bridges | 4,220 / 415 / 944 / 1,570 | 2,508 / 411 / 775 / 3,251 |
| Lambda classes given bridges | 58 | 38 |
| Fallbacks to a `Typer` | 0 | 0 |
| Class members (top-level in a template) | 33,381 | 24,148 |
| Members with no adaptation | 90.2% (53.6% of member rows) | 88.9% (67.3%) |
| Members with neither adaptation nor reshape: only types change | 77.9% (32.3% of member rows) | 79.8% (49.0%) |
| Distinct pre-erasure type objects of retyped nodes | 141,339 | 79,112 |
| Distinct (symbol, pre-erasure type) pairs | 292,068 | 168,215 |
| Distinct type objects after retyping, before adaptation | 38,439 | 20,970 |

Adaptations are rare and concentrated: a member with one is usually a large one, so 10% of members hold nearly half of the member rows. By the kind of value adapted (Pekko): a generic result (`Object`) cast to a class 2,341, a class cast to another class 914, `Unit` boxed 882 + 375 (literal `()`), a primitive boxed 631, a value of value-class type boxed or unboxed about 650.

Distinct types are far more numerous than in lambdalift (2,713 for 51,554 rows): there are 4.3 retyped nodes per distinct pre-erasure type object and 5.1 rows per type object over all 870k rows in a run, because type maps and `asSeenFrom` build a fresh `MethodType` or refinement per use.

## Is erasure "map the type column, then insert adaptations"?

Two experiments, run after the real erasure on every retyped node, compare the type the retyper gave the node before adaptation with a prediction made without typing.

Prediction from the node's pre-erasure type, `specialScalaErasure(tpe)` with three mechanical rules (a `Unit` expression stays `Unit`, as in erased result types; a literal keeps its constant type; a method type is erased as its symbol's info is):

| Pekko, 614,613 nodes | Not adapted | Adapted |
|---|---|---|
| Prediction equals the type | 592,459 | 3,046 |
| Prediction differs | 14,350 | 4,758 |

96.9% of nodes get exactly the erasure of their pre-erasure type. Of the 14,350 mispredicted nodes that need no adaptation, 11,475 are the function of an application (a `Select` or `TypeApply` whose type is a method type as seen from an erased qualifier); most of the rest are expressions whose erased type is narrower or wider than the erasure of their type and still conform where they are used. The library gives 96.5%, with the same kinds of difference. The adapted nodes whose type is predicted (3,046) are values used where another erased type is expected: `Unit` or a primitive where `Object` is expected, a value class where its erased value type is.

Prediction from the symbol: for a reference, the erased info of its symbol; for an application, the result type of its function symbol's erased info. It agrees for 99.95% of `Ident`s (84,257 of 84,298), 98.8% of `Select`s (156,365 of 158,302) and 95.5% of `Apply`s (116,497 of 121,979) on Pekko.

So the claim holds as stated about the result, not about its cost. A node's erased type is the erasure of its pre-erasure type almost everywhere, adaptation is needed at 13 nodes in 1,000, and those are found by the test the type assigner already makes (the node's erased type does not conform to its erased expected type, which is non-trivial at about 70k of the 689k calls). But computing the type column by mapping each node's pre-erasure type is not cheap: mapping all 870k rows of Pekko with an identity cache per run took 135 ms on the laptop (170k misses), 60 ms when the infos it forces were already forced; the lookups alone took 18 ms and a plain walk reading every type 10 ms. That is the size of the typing the retyper does today, because the retyper reads erased types from symbols, whose erased infos are computed once per symbol and are needed by the back end anyway. A flat erasure should type rows as the type assigner does, from the symbol column and the children's types, and not by mapping a pre-erasure type column; the map is only for `TypeTree` rows, as it is today.

## What a flat erasure would keep, and what it would drop

Inherent symbol and type work, which a flat erasure keeps whatever form the trees take:

- Bridges and the double-definition check, 34% (63 ms on m4): class-level work over symbols, with no tree read except to add bridge definitions. On the flat form they become calls per class from its member table, and bridges become member-table insertions of chunks built by `makeBridgeDefDef`, as delambdafy's bridges are.
- Info transforms forced in the phase (24% inclusive, partly inside the bridges and the double-definition check) and erasure of `TypeTree`s and result types: paid once per symbol or type, and paid later if not here.
- `memberType` on selections, the conformance checks at expected types, and building the 13,500 boxes, unboxes and casts with scalac's adapter.
- Per-node decisions that read symbols: Java-defined or refinement owners, accessibility of the qualifier's class (`QualTypeSymAttachment`), value-class and extension-method checks.

Together about 110 to 120 ms of the 187 ms on m4.

Tree overhead that a flat erasure could drop: the recursive walk and dispatch, `mapConserve` and list building over children, copying every node whose children changed (the lazy copier rebuilds every ancestor of a changed node), the closure per pre-erased node, and per-node hash lookups (`interceptedMethods`) that a symbol bit would answer. In the profile, erasure's own code, collections and tree copies are 45% of the phase; part of that is case logic a flat version still runs. A flat version would replace it with a scan with hooks (about 10 ns per row on 0.87M rows, 9 ms), type writes in the type column, copying the members with a reshape or an adaptation (about 400k rows at 20 to 30 ns, 8 to 12 ms, less with an in-place insertion in the kernel) and exporting the wrappers built by scalac's adapter around child rows (3 to 5 ms).

## The hard cases, and how often they occur

Pekko / library, counts per compile:

- Value classes and erased value types: boxes of a value-class value 1,163 / 1,476, unboxes to an erased value type 864 / 1,135, value-class construction 59 / 153, calls rewritten to extension methods 1,269 / 566, `this` of a value class adapted 204 / 941. Posterasure undoes many of these pairs, so their exact placement matters only for the tree oracle.
- `Unit`: boxes 1,843 / 490, unboxes to `Unit` 732 / 164 (most into the result of a `matchEnd` label). The form (`BoxedUnit.UNIT` alone or in a block after the expression) depends on whether the expression is safe to inline.
- Labels: casts and boxes pushed into the right-hand side of `matchEnd` labels, which also changes the label symbol's info; label jumps not boxed (94 / 55). A flat version must write the label symbol's new info in the same order.
- Qualifier adaptation in `typedSelect`: 1,365 / 1,941 qualifiers boxed, unboxed or cast, 3,046 / 2,501 members of `Any` redirected to `Object`, the cast's target chosen by `selfTypeClass` or a `QualTypeSymAttachment` (37 / 137 for `super`, 3 / 24 for inaccessible Java classes). The cast is placed on the qualifier before the selection is typed, and the selection's type then depends on it.
- Arrays: element access of a statically known array type 475 / 2,092, generic array operations rewritten to `ScalaRunTime` calls and typed by a `Typer` 26 / 338, array casts 134 / 444 (some through `toObjectArray`), generic array type tests 4 / 1.
- `asInstanceOf`: 2,506 / 2,899, of which unboxing 48 / 245; unboxing to a value class over a reference builds a null test with a fresh name.
- `Null` and `Nothing`: no adaptation on either corpus needed a cast from `Null` or `Nothing` or an unbox of `null`; they conform to every erased reference type.
- Refinement members and structural calls: 2 / 1. Intercepted `##` and `getClass`: 34 / 66, typed by a `Typer`.
- Mixed Java generics: no separate case; a Java member's erased type comes from its info like any other, and the accessibility cases above cover the Java-specific ones.
- Bridges needing `typed`: every bridge body is built and typed by scalac; 1,570 / 3,251 bridges.

## Equivalent rather than identical trees

If the oracle need not be node-by-node equality with the tree erasure (bytecode equal after the back end, or trees equal up to cast placement and fresh names), what goes away is mostly effort, not time. Adaptation is 10% of the phase, and its placement rules are cheap; what costs is the symbol and type work above, which an equivalent result needs as much as an identical one.

What becomes easier under a looser oracle: the order and placement of casts (on the qualifier or on the selection, inside a `matchEnd` label or around it), the form of `Unit` boxing, `box(unbox(x))` elimination, the fresh names of `asInstanceOf` null tests, and everything posterasure normalizes afterwards (redundant casts, value-class box and unbox pairs). Under "trees equal up to cast placement", adaptation can be one rule applied at rows whose erased type does not conform to the erased expected type, without reproducing `typedSelect`'s qualifier adaptation and the label pushing; under "same bytecode" the cast placement still shows in the bytecode (a `checkcast` before or after a field load), so it would need to match where posterasure and the back end do not normalize it. What remains hard either way: value-class semantics (erased value types and their null handling), generic array operations, accessibility of the qualifier's class for Java members and `super` calls, bridges and double definitions, and the label symbols' infos.

## Shape of a flat erasure that reuses scalac's code

A flat erasure changes where trees are built and walked, not the erasure rules:

- Class level: per class, from its member table, scalac's double-definition check and `GenerateBridges` on symbols, unchanged; bridge definitions built by `makeBridgeDefDef`, typed by the type assigner as today, exported into the chunk store and appended to the table.
- Pre-erasure as hooks: the reshapes are few and local (a type application dropped, `asInstanceOf` to `Typed`, extension calls, array accesses, `InjectDerivedValue`); `TypeTree` rows get their erased type through an identity cache; the cases that build trees through a `Typer` (generic array operations, intercepted methods) build them with scalac's code and export them as rows.
- Typing: the type assigner's rules (`typedCore` and erasure's overrides) over rows, reading the symbol column and the children's type column, writing the type column in place. For 83% of members on Pekko only the type column changes, but they hold only 45% of the member rows (below).
- Adaptation: at a row whose erased type does not conform to its expected type, scalac's adapter builds the wrapper around a placeholder for the child, and the wrapper's rows are written around the child's rows. This needs a kernel operation that inserts parent rows around a subtree.
- Posterasure folded in: `elimErasedValueType` on the distinct types of the type column, and its three rewrites applied at the box, unbox and cast rows the erasure inserted, rather than in a walk of every node.
- Oracle: `-Yflat-check` runs the tree erasure on the window's tree at erasure's start and compares node by node (class, symbol, type, position, name, constant), and compares erasure's symbol writes: unlinked overridden members, bridges entered, `deconst` infos of constant vals, label symbols' infos changed by cast pushing, renamed members that clash with a bridge, and `requiredDirectInterfaces`. A looser first oracle compares after posterasure with casts stripped, plus identical classfiles.

## Rows at erasure's start

Pekko, one compile, `-no-specialization -Yflat-window-pre`: 854,742 rows, 32,500 members holding 832,056 of them.

| Members | Count | Rows |
|---|---|---|
| No row changes | 9,365 | 49,713 |
| Only types change, perhaps with a mechanical rewrite | 17,726 | 325,593 |
| An adaptation or a reshape | 5,409 | 456,750 |

The mechanical rewrites (in 4,984 of the type-only members) need no new rows: a type application dropped (13,454), a method's type parameters dropped (2,737), a class literal's constant erased (787), a selection redirected to another symbol (3,039). Adaptations: casts 4,124 (2,823 from `Object`), boxes of `Unit` 1,747 and of primitives 857, unboxes to `Unit` 732 and to primitives 192, value-class boxes 151; on qualifiers, 414 value-class boxes and 917 casts. Reshapes: applications rewritten 1,636 and turned into `Typed` 1,787 (`asInstanceOf` on a conforming type), match selectors typed 939, value-class constructions 59. The rows under an adapted or reshaped tree are 18% of member rows, so redoing only those subtrees would leave most rows of the big members on rows. Bridges: 1,570 in 944 of the 4,220 classes checked. The erasure of type-tree types hits a per-run identity cache 78% of the time.

Erasure's slot, steady state (compiles 5 to 8, laptop, indicative): about 256 ms, of which typing members 175 to 182, the double-definition check 39 to 47 and bridges 28 to 29; exporting the unit at erasure's start would take 14 to 17 ms.

## Typing rows

The row typer (`RowTyper` in `FlatErasure.scala`) types a member's rows by `ErasureRetyper`'s rules: references from their symbols' erased infos as seen from the erased qualifier, applications from their function's erased method type, blocks, conditionals, labels, assignments, returns, `ValDef`s and `DefDef`s from their type trees and the result type erasure gives the method. It refuses a member, from tags and symbols alone, where `preErase` would rewrite something (primary constructors, casts and type tests, class literals, extension and array methods, members of `Any`, matches, lambdas, classes in the body), and while typing where an adaptation would be needed (a non-conforming argument or result, a boxed or cast qualifier).

It takes 21,426 of the 32,500 members but only 185,157 rows (22% of member rows): mostly accessors and other small members. Every row it types gets the same type object as the tree erasure gives the tree, and it takes no member that the tree erasure adapts or reshapes. The members it refuses: primary constructors 2,482, casts and type tests 2,455, lambdas 1,235, matches 902, class literals 739, classes in members 544; after typing part of the member, boxed qualifiers 857, non-conforming arguments 746, `this` needing a cast 211, cast qualifiers 96.

Time for the members it takes (laptop, load 25 to 36, compiles 6 to 8 of 8 in one JVM):

| Order | Row typer | Tree erasure of the same members | Row typer on refused members, until it refuses |
|---|---|---|---|
| Row typer first | 25 to 48 ms | 22 to 32 ms | 10 to 16 ms |
| Tree erasure first | 9 to 12 ms | 28 to 33 ms | 5 to 7 ms |

Whichever runs first forces the erased infos of the symbols both read, and that is most of the cost. In the quietest compile of each run, with each paying for its own infos, the row typer takes 25 ms where the tree erasure takes 28; with the infos already forced, 9 against 22. The tree overhead on these members is at most 13 ms of the 28, about 70 ns a row, and the row typer spends 5 to 10 ms more on the members it then refuses. On the members erasure only retypes, typing is symbol and type work, not tree work.

## Estimate

A joined window in which the row typer's members stay on rows and every other member is erased by scalac's tree code and exported again: at most 3 to 13 ms saved in erasure's slot on the members taken, less the 5 to 10 ms spent on refusals; posterasure's export saved for the 22% of rows that stay (about 5 ms of 22); the pre-window's import saved (about 1 ms). About 5 to 15 ms on Pekko, under 1% of a compile and short of the 30 ms that would justify the port, the reworked posterasure entry and the window plumbing it needs.

Bringing the adapted and reshaped members onto rows as well (adaptations as wrapper rows, the reshapes as hooks) would at best remove the same 70 ns a row of tree overhead from the other 650k member rows, about 45 ms, less 15 to 25 ms for copying the members with an adaptation and exporting the wrappers, plus the joined window's 15 to 20 ms: about 35 to 40 ms, for a port of all of erasure's adaptation and reshaping rules with an oracle on cast placement. That is the remaining upside, and it is an upper bound.

Effort for that full port: the row typing rules (`typedCore` and erasure's overrides, about 25 tags; the row typer covers the common ones), the pre-erasure hooks, adaptation with wrapper rows and a kernel insertion around a subtree, bridges as table insertions, the oracle with symbol writes, a posterasure that starts from a kept form rather than a fresh export, and an order in which every unit finishes explicitouter before any is erased (explicitouter's flag writes and name expansion feed the double-definition check and bridges) and every unit is erased before any reaches posterasure (bridges are entered into and overridden members unlinked from class scopes).

## Recommendation

Keep erasure on trees between the two windows. The saving left is small, the work to get it is the largest of any port, and most of erasure's cost is symbol and type work that moves elsewhere rather than goes away. Two costs that do not depend on the flat form are worth taking on trees first: the double-definition check and the bridges each build an overriding-pairs cursor per class over the same members (about 28% of the slot together, though most of it is info forcing that moves elsewhere), and `interceptedMethods` is a hash-set lookup on every argumentless call (about 3% of the slot).
