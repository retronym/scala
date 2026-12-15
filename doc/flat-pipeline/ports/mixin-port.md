# Mixin on the flat form

`-Yflat-mixin` does mixin's tree stage as member-table edits. The member stage stays on symbols: scalac's `addMixedinMembers` creates the same forwarder, super-accessor and field symbols in the same order, with shortcuts that skip work whose answer is known. Forwarders are written as typed rows; the other definitions mixin adds (super accessors, and the `$lzycompute` methods given their null assignments) are built by the tree phase's own code, exported as new chunks, and inserted at the head of the class's table or replace the statement they rebuild. Parent rows of each template are rewritten in place as fresh `TypeTree`s at the template's position, as the tree phase does. No body row is scanned on the flat side.

## Result on Pekko

- `-Yflat-window -Yflat-check` and `-Yflat-constructors -Yflat-flatten -Yflat-mixin -Yflat-cleanup -Yflat-check`: 423 units flat, 0 fell back, 0 mismatches in every phase.
- Classfiles identical to the default compile with `-Yflat-window`, with the four separate flags, with `-Yflat-lambdalift -Yflat-window -Yflat-delambdafy`, and without flags (the member stage's shortcuts are in the tree phase too).
- 4,220 classes; 7,136 definitions inserted (73,358 new rows), 26 chunks replaced (21 `$lzycompute`, 5 existing super accessors), 8,468 parent rows set.

## Forwarders as rows

A forwarder is `def f(x1, .., xn): R = super[T].f(x1, .., xn)`, and its tree after the type assigner has one shape: the `Super` typed as the alias's owner (the `QualTypeSymAttachment` the type assigner consumes), the `Select` as that type's member type of the alias, the `Apply` as its result, each `Ident` as its parameter's type, the `DefDef` and `ValDef`s with `NoType`. The rows carry those types and symbols, the name each tree would have had, and positions as `addDefDef` gives them: the definition's own (`atPos`, the class's if it has none), the focus of it on the result type tree, each parameter's on its `ValDef` and the focus on its type tree, and none on the body. A new `DEFDEF` or `VALDEF` row's `orig` is a `NewDef` holding its modifiers and position; the importer builds the tree from the rows and positions it as `atPos` positioned the tree phase's, children first.

All 7,055 forwarders on Pekko are written as rows. A forwarder whose alias is stable (the type assigner stabilises such a function), that has type parameters or not exactly one parameter list, or whose alias is not a method of its arity is built by the tree phase's code; none is on Pekko. The 81 new super accessors are built (their bodies are typed by a `Typer` and transformed by mixin). Accessors and fields for trait parameter accessors and early definitions never reach the flat phase: units with them take the tree phase.

The tree for a forwarder is built at the window's last import rather than in mixin.

## Member stage

`addMixedinMembers` is shared with the tree phase. Its shortcuts:

- A trait member that no base class of the class before the trait declares by name is a member of the class and not overridden in it, so `overridingSymbol` and `findMember` are not asked. On Pekko 6,018 of 10,264 candidate members.
- Whether a forwarder is required only decides whether a missing one is an error, for a Java interface the class does not extend directly; with `-Xmixin-force-forwarders:true` (the default) and any other owner the competing-method search is skipped (7,202 members).
- The erased interface info of a generic trait's member is computed once per run (774 for 3,638 forwarders from generic traits). Where the member's info is unchanged as seen from the class (1,254), both erase alike and the comparison is skipped.

## Where mixin's slot goes

Laptop, JDK 21, `-Yflat-window`, one JVM, Pekko compiled 10 times per setting with the settings alternating, medians of compiles 4 to 10 (indicative; the laptop is shared). The system properties `scalac.mixin.old` (the member stage without its shortcuts) and `scalac.flat.mixin.builtForwarders` (every forwarder built and typed by the tree phase's code) give the comparison in one JVM; each row is the quieter run of the change it measures, ms:

| | before | after |
|---|---|---|
| mixin phase, member-stage shortcuts | 65.7 | 60.5 |
| of which member stage, including chunk imports | 35.4 | 32.3 |
| mixin phase, forwarders as rows | 67.0 | 50.5 |
| of which definitions built | 17.8 | 10.8 |
| of which table edits and chunk export | 1.4 | 0.6 |
| cleanup phase, which holds the window's last import | 14.3 | 17.9 |
| of which that import | 2.8 | 7.3 |
| the four phases of the window | 126.7 | 110.2 |

Building the forwarders' trees moves to the window's last import (about 4.5 ms there); mixin no longer types them or exports their trees. With every change on and the laptop busier, mixin's phase was 82.9 against 68.9 (minimums 61.9 and 50.0).

A CPU profile of the flat mixin phase in the window (async-profiler, 100 µs, ten compiles), after the changes, by share of the phase:

- Member stage, 48%: cloning forwarders 26% (their infos as seen from the class 7%, erasure for the comparison 6%, cloning symbols and type parameters 7%, the per-member interface erasure 3%), override matching for the 4,246 members some base class declares by name 12% (half of it forcing those members' infos), `lazyValNullables` 3%.
- Definitions, 22%: the forwarders' infos forced through erasure when their parameters are read 9%, writing the rows and their types 5%, super accessors 2%, aligning statements and finding the new symbols 4%.
- The guard's first read of each class's base classes, 14%: flatten's info transform of the class infos.
- Chunk imports 6.5%, the rest (statement lists, snapshot, tables) 8%.

## What remains

- **Info transforms first forced in mixin.** Mixin is the first phase of the window to read classes' infos past flatten, so flatten's info transform of each class runs in mixin's slot (in the guard, which reads `baseClasses`), and each new forwarder's info runs through erasure and the transforms after it when its parameters are read. Both are paid wherever the infos are first read, in the tree phase as well.
- **The member stage's own work** is per forwarder: cloning the member, its info as seen from the class (`asSeenFrom` entering erasure) and the erasure comparison for a generic trait, and override matching for members some base class declares by name.
- **Chunk imports.** A chunk constructors rebuilt is imported when mixin first reads its tree (6,295 chunks, 127k rows). Of mixin's code, `lazyValNullables` (classes with a lazy member), `nullLazyFields` (`$lzycompute` methods), `completeSuperAccessor` (existing super accessors) and `markStaticImpls` (trait methods) read trees; `implementWithNewDefs` and the alignment of statements read only a definition's kind and symbol. Reading those from rows would move the import to the window's last import, not remove it.
- **Super accessors** are typed by a `Typer`; 86 on Pekko.
- Units whose classes may refer to a field of a trait take the tree phase: a field in a trait's table, or a base trait declaring a parameter accessor or an early definition. Also a class nested in a class's table. None on Pekko.

## What the port needed

- From the kernel: `Members.insert`, `set` and `remove`; `exportTree` into the unit's store for a built chunk; the importer returning a clean row's `orig`, building `DefDef`, `ValDef` and `Super` trees for new rows, and positioning a `NewDef` row. A replaced parent row is a `TYPETREE` row marked dirty with a `Position` as its `orig`.
- From `Mixin.scala`: the tree phase's template work split into steps both paths call (`enterTemplate`, `nullLazyFields`, `templateEdits`, `markStaticImpls`). `templateEdits` returns the definitions to prepend and, for each statement, its replacement, itself, or null if dropped, and takes a hook that may supply a forwarder's definition; the tree phase passes none.

`../WINDOW.md` says how the window hands the flat form from flatten to mixin and on to cleanup.
