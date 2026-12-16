# Uncurry over flat rows

Status: `-Yflat-window-pre` starts at uncurry, which writes the window's rows as its export; `-Yflat-window-pre-from:fields` (system property `scalac.flat.windowpre.from=fields`) starts the window at fields with uncurry on trees, so both can be compared in one JVM. Byte-identical on Pekko and the library, reflect and compiler sources, with and without specialization, with 0 mismatches under `-Yflat-check`, alone, with `-Yflat-window7` and with `-Yflat-phase-major`. On Pekko (laptop, indicative) the uncurry slot takes 89 ms against 115 for the tree phase, and the five slots uncurry to explicitouter take 174 ms against 216 for the window from fields and 240 for the tree phases. partest has not been run with it. Read `pre-erasure.md` first.

## What the tree phase does

Uncurry's rewrites fall in two groups. Local to a node: `()` after a reference to a nullary method or a non-static object, one parameter list per `DefDef`, curried applications flattened into one, defaults dropped from parameters, type trees replaced by `TypeTree`s, and every node retyped with the `uncurry` type map. Not local: lambdas lifted into `$anonfun$` methods, by-name arguments turned into functions and by-name references into `apply()`, varargs wrapped into sequences or arrays, a `try` in expression position lifted into a method, non-local returns, constant-result methods, `synchronized` bodies, and Java varargs forwarders for `@varargs`.

## The design: uncurry as the exporter

The flat uncurry is the window's exporter. It walks the trees uncurry receives and writes uncurry's output for the local rewrites directly as rows, so there is no tree output and no separate export at fields. Retyping happens in place as each row is written, through a per-run cache of the type map keyed on the type's identity, with an undo log so that a member handed to scalac after all sees its trees as they were.

What the exporter does not rewrite goes to scalac's `UnCurryTransformer`, at the smallest unit it can take alone:

- A lambda is lifted on rows (next section) unless it is one of the few kinds that still go to the transformer.
- A subtree (a lambda that is not lifted on rows, an application with a by-name or varargs argument, a by-name reference, a `_*` argument, a `try` that needs lifting) is written as a placeholder row. When the member is complete, each placeholder is replaced by the transformer's output for its subtree, in the order the tree phase meets them, so fresh names agree. Deferring to the end of the member keeps a member that turns out to need a full redo free of the transformer's side effects (lambda lifting changes symbol owners).
- A member is redone whole, at the point the tree phase reaches it, when the change is not local to a subtree: a constant result, a `synchronized` body, `@varargs`, dependent parameter types, a local type definition, a constructor (where `inConstructorFlag` matters), and any subtree holding a `return`, since a non-local return changes the method it returns from.

## Lambdas

The tree phase lifts a lambda's body into a method in place, `{ def $anonfun$m(x') = body'; (x) => $anonfun$m(x) }`, where `body'` is the body with references to the lambda's parameters replaced by the method's, the definitions the lambda owned moved to the method, and `this` of an enclosing static object replaced by a reference to the object. On rows, scalac's transformer is called on the lambda with a stand-in body, which makes the method's symbol and tree, the forwarding function and their types exactly as the tree phase does. The exporter writes the real body where the stand-in was and makes the three replacements as it walks it, one frame per lambda being lifted, so a body is walked once. Symbols set on trees and owners set on symbols are logged with the types, so a lambda or member handed to the transformer after all is undone. The body takes the type the typer gave the stand-in when it adapted it to the method's result type (an existential type is skolemized there).

A subtree inside a lifted lambda that the transformer must rewrite (a by-name or varargs argument, a by-name reference, a `try` to lift, a lambda it expands) is a placeholder as anywhere else; the transformer gets a copy with the lifting's replacements made. Left whole to the transformer: a lambda whose body's adapted type mentions a parameter, one whose local definitions' types mention a parameter, one the transformer expands into a class or that eta-expands a by-name reference, and one whose transformed shape is not the expected block. `-Dscalac.flat.uncurry.lambdas=placeholder` sends every lambda to the transformer, for timing both in one JVM.

Under `-Yflat-check`, the tree phase runs on a copy that shares symbols, so the owners the flat uncurry moved are put back for it and restored afterwards.

Reference rows were measured as the alternative for the dominant edits (the `()` wraps): 35k edits on Pekko become 74k reference rows and 109k appended rows, 17 ms to write and 5 ms to compact, against 6 ms more for writing the wraps inline in the export (45 against 39 ms for a plain export). A masked scan over the form with reference rows takes 1.3 ms against 0.8 inline. Writing inline leaves no reference row, so fields, tailcalls and explicitouter need no `deref` and there is nothing to compact.

The type cache answers 93% of lookups without running the map: 55% are references to classes or abstract types with plain arguments, or method types with one plain parameter list, which the map leaves as they are; 25% are cache hits. 43k distinct types reach the map, of which 12k change.

## Counts (Pekko, `-no-specialization`)

| | |
|---|---|
| units flat / fell back | 423 / 0 |
| rows | 806k |
| members | 31,432 |
| `()` added | 41,528 |
| parameter lists made one | 11,898 |
| defaults dropped | 1,696 |
| applications flattened | 1,441 |
| type trees replaced | 4,417 |
| lambdas lifted on rows | 2,363 (74k rows) |
| lambdas left to the transformer | 74: 54 with an adapted body type that mentions a parameter, 14 not the expected shape, 3 expanded to a class, 3 eta-expanded by-name references |
| subtrees redone by the transformer | 854 (25k rows) |
| members redone whole | 166 (2.3k rows): 117 constant results, 16 `@varargs`, 15 `synchronized`, 11 subtrees holding a `return` or inside a constructor, 4 type definitions, 3 dependent parameter types |

## Timing

Lambdas on rows against the placeholder path, one JVM, Pekko to posterasure 12 times per setting alternating, compiles 4 to 12, specialization on, laptop (indicative), median wall (cpu) ms:

| | tree | window from uncurry, lambdas as placeholders | window from uncurry, lambdas on rows |
|---|---|---|---|
| uncurry slot | 115.2 (115.1) | 97.6 (94.6) | 95.0 (88.2) |
| the five slots | 305.6 (304.9) | 250.3 (235.9) | 244.2 (231.8) |
| uncurry allocation, MB | 58 | 108 | 107 |

Lifting on rows takes the transformer's time from about 39 ms to 12, but the export grows from about 50 ms to 70: per lambda the transformer still makes the method and forwarder for the stand-in (about 9 ms in all, half of it `mkLiftedFunctionBodyMethod` and typing the new block), and the frame replacements and cache invalidation add about 3 ms. Allocation does not change.

Earlier measurement, one JVM, Pekko to posterasure 12 times per setting alternating, compiles 4 to 12, `-no-specialization` everywhere, laptop load averages 6 to 16 (indicative), wall ms, median (min to max):

| | tree | window from fields | window from uncurry |
|---|---|---|---|
| uncurry slot | 115.1 (108.1 to 141.8) | 119.0 (110.5 to 128.7) | 89.3 (86.0 to 92.7) |
| fields slot | 30.9 | 47.8 | 34.3 |
| tailcalls slot | 35.2 | 0 | 0 |
| specialize slot | 3.7 | 3.4 | 3.4 |
| explicitouter slot | 54.5 | 48.3 | 45.9 |
| the five slots | 245.1 (230.6 to 264.8) | 220.7 (201.7 to 271.2) | 173.9 (165.4 to 178.6) |
| compile to posterasure | 1,993 | 1,953 | 1,948 |
| allocation in the five slots, MB | 124 | 180 | 181 |

The uncurry slot splits into export with in-place retyping about 44 ms, the transformer's subtrees and members about 37 ms (lambda lifting is two thirds of it), adopting the rows as `unit.body` for the phases that still read it about 6 ms, and import 0.2 ms. The window from uncurry no longer pays fields' export (about 14 ms), which is most of the difference between the two windows' fields slots. Uncurry allocates 107 MB against 58 for the tree phase; fields allocates 21 against 69 when it must export.

## Order

Uncurry runs over every unit before fields starts; fields, tailcalls and explicitouter then run as before. Uncurry cannot be fused unit by unit with fields: fields' info transform, run for a trait when another unit's class mixing it in goes through fields, expands the names of the trait's private members, and uncurry names a lifted lambda after its enclosing method, so a unit reaching uncurry after another unit's fields gets `$anonfun$C$$m$1` where the tree phase makes `$anonfun$m$1` (seen on Pekko's `Pump`). Uncurry's own info transform has no such dependency on other units: dependent parameter types are packed per method, `synchronized` flags and varargs forwarders are per class.

## Remaining work

- Lambda lifting: the stand-in transform per lambda costs most of what lifting on rows saves. Making the method symbol and the two new trees directly, without the transformer and typer, is the next step if lambdas stay worth it.
- Constant-result methods (117 members) could take a `LITERAL` row in place of the body.
- Allocation: the rows and the type cache double the slot's allocation against the tree phase.
