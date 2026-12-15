# Delambdafy over flat trees

Status: ported behind `-Yflat-delambdafy` (`transform/FlatDelambdafy.scala`); with `-Yflat-check` the tree phase also runs and the trees, the lambda factory attachments and the symbol writes are compared.

On Pekko every unit and class takes the flat pass: 0 mismatches and 0 symbol writes that differ under the check, and classfiles byte-identical to the unmodified compiler's with the flag alone, and with all six flat phases (`-Yflat-lambdalift -Yflat-constructors -Yflat-flatten -Yflat-mixin -Yflat-cleanup -Yflat-delambdafy`) with and without the check. `FlatDelambdafyTest` compiles a file with each case below and compares bytecode with the tree phase's.

## What the phase does, by kind of change

| Change | Flat form | Pekko |
|---|---|---|
| `Function` to a lambda factory call `Apply(Ident(anonfun), captures)` carrying `LambdaMetaFactoryCapable` | Body rewrite: hook on `FUNCTION`; free variables read from the function's rows; the call built and typed by scalac's `transformFunction` and exported in place of the function's rows | 3,024 |
| `this` in a lambda body that refers to it, to its new `$this` parameter (`gen.mkStatic`) | Body rewrite: hook on `THIS`; the `DEFDEF` row rebuilt with the parameter first; types retyped in place as `ThisSubstituter` does; references renamed to their symbol's current name as `TreeSymSubstituter` does | 492 bodies, 0 rows retyped, 165 references renamed |
| An outer argument that constructors marked elidable, to `null` | Body rewrite: hook on `APPLY` | 131 |
| Boxing bridges `$anonfun$f$1$adapted` | Member-table insertion at the end of the class's table, built by scalac's `createBoxingBridgeMethodIfNeeded` and exported | 737 |
| Lambda bodies made static; lifted methods that do not refer to `this` made static (scala/bug#9390) | Symbol writes: `STATIC`, the `$this` parameter by `updateInfo`, `notPRIVATE` on each target, `NeedStaticImpl` removed, the bridge entered in its class's scope; new symbols for each factory method and its parameters, each bridge and `$this` | 3,024 bodies, 56 lifted methods |
| Which methods refer to `this`, directly or through lifted methods and lambdas | An analysis over the rows of lambda bodies and lifted methods only, following member tables, before any class is transformed | |

`$deserializeLambda$` is not added by this phase: the back end adds it while post-processing a class whose lambdas are serializable.

The tree phase rebuilds every template with `Template(parents, self, body)`, which drops the template's symbol, type and position. The importer does the same so the trees compare equal; nothing after the phase reads them.

## Order and the check

Symbol work is made in the tree phase's order: per class, lambda bodies are made static before any member is transformed, then members in order, with each factory symbol and bridge created when its `Function` is reached. Every member with a lambda is copied (2,384 members, 153,091 of 1,004,332 rows); symbols are created only in the copying scan, so a member redone after its in-place scan creates them once. Owners for the factory symbols follow the tree phase's `OwnerStackTransformer`: the template's local dummy for a statement, then each `DEFDEF`, `VALDEF` and `FUNCTION`.

Under `-Yflat-check` the tree phase runs first and makes the symbol writes. The flat pass then decides from the `STATIC` flags as they were before the phase, creates its own new symbols (compared with the tree phase's by where they occur: name, flags, owner, info, position), does not write to existing symbols or enter its bridges, and afterwards checks that each write it would have made is present and that the tree phase made no other.

## What falls back

A whole unit takes the tree phase when it is not a package with a member table, holds a class inside a member's body, or holds a class nested in a class's table (the tree phase transforms nested templates with a shared bridge buffer). None occurs on Pekko, as flatten and lambdalift have run.

## Cost on Pekko

Two cold compiles with the flag (one with the check), on the busy laptop; indicative only.

| Part | ms |
|---|---|
| Export | 53 to 66 |
| Which methods refer to `this` | 10 to 23 |
| Scan in place, all members | 57 to 101 |
| Copying scan of the 2,384 members with a lambda | 65 to 192 |
| of which scalac building and typing factory calls and bridges | 46 to 155 |
| Import | 14 to 35 |
| Tree delambdafy of the same units, under the check | 180 |

Three quarters of the copying scan is scalac's code for each lambda (symbols, `TypeAssigner`, bridges through `postErasure`), not row work. In the six-phase window, where earlier flat phases have run, 10 rows in lambda bodies made static have a type that mentions `this` and are retyped.

## What it needs from the kernel

Nothing new. A rebuilt node that keeps its tree's attributes under a new name uses `AttrsOf`; scalac-built trees enter as exported rows whose `orig` is the tree, which the importer returns as is.

For a window that reaches the back end, the factory call's `LambdaMetaFactoryCapable` needs a home other than the tree in `orig`: an attachment column or a side table keyed by row. The factory method symbol, the captured parameters and the bridge are scalac symbols built by scalac's code; replacing that is the larger part of the phase's cost and the part that ties it to `TypeAssigner`.
