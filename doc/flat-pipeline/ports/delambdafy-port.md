# Delambdafy over flat trees

Status: ported behind `-Yflat-delambdafy` (`transform/FlatDelambdafy.scala`); with `-Yflat-check` the tree phase also runs and the trees, the lambda factory attachments and the symbol writes are compared. The system properties `scalac.flat.delambdafy`, `scalac.flat.check` and `scalac.flat.log` do the same for test runners that do not pass options through.

On Pekko every unit and class takes the flat pass: 0 mismatches and 0 symbol writes that differ under the check, and classfiles byte-identical to the unmodified compiler's with the flag alone, and with all six flat phases (`-Yflat-lambdalift -Yflat-constructors -Yflat-flatten -Yflat-mixin -Yflat-cleanup -Yflat-delambdafy`) with and without the check. `FlatDelambdafyTest` compiles a file with each case below and compares bytecode with the tree phase's.

On partest's `pos`, `run` and `jvm` categories (4,088 tests) with the phase, with and without the check, every test passes, with 0 mismatches and 0 differing symbol writes under the check. Over 8,841 compiler runs, 7,786 units are flat and 1,184 take the tree phase, all for a `DefDef` without exactly one parameter list, which the exporter does not take. All 7,033 lambda factory calls are written as rows; 1,669 of their boxing bridges are built by scalac.

## What the phase does, by kind of change

| Change | Flat form | Pekko |
|---|---|---|
| `Function` to a lambda factory call `Apply(Ident(anonfun), captures)` carrying `LambdaMetaFactoryCapable` | Rows written in place of the function's rows, typed as `typedPos` types them; free variables read from the function's rows; the attachment carried to the importer by a `PosAttachment` in `orig`. scalac's code chooses the functional interface and SAM and creates the symbols | 3,024 |
| `this` in a lambda body that refers to it, to its new `$this` parameter (`gen.mkStatic`) | The whole body redone by the mini-phase's hooks: the `DEFDEF` row rebuilt with the parameter first; types retyped in place as `ThisSubstituter` does, each distinct type once per class; references renamed to their symbol's current name as `TreeSymSubstituter` does | 492 bodies, 0 rows retyped, 165 references renamed |
| An outer argument that constructors marked elidable, to `null` | The `APPLY` rebuilt with a null literal | 131 |
| Boxing bridges `$anonfun$f$1$adapted` | Member-table insertion at the end of the class's table, built by scalac's `createBoxingBridgeMethodIfNeeded` and exported | 737 |
| Lambda bodies made static; lifted methods that do not refer to `this` made static (scala/bug#9390) | Symbol writes: `STATIC`, the `$this` parameter by `updateInfo`, `notPRIVATE` on each target, `NeedStaticImpl` removed, the bridge entered in its class's scope; new symbols for each factory method and its parameters, each bridge and `$this` | 3,024 bodies, 56 lifted methods |
| Which methods refer to `this`, directly or through lifted methods and lambdas | Facts gathered by the pre-scan from lambda bodies and lifted methods, closed when a class first needs them | |

`$deserializeLambda$` is not added by this phase: the back end adds it while post-processing a class whose lambdas are serializable.

The tree phase rebuilds every template with `Template(parents, self, body)`, which drops the template's symbol, type and position. The importer does the same so the trees compare equal; nothing after the phase reads them. A template whose member table and header rows are unchanged is rebuilt from its own body list without importing its members.

## How the pass reads the rows

One pre-scan per unit, before any class is transformed, visits only rows of the tags it needs and records, per class, each member's kind (lambda body, lifted method) and the rows it rewrites (its sites). A constructor call is found at the qualifier of its function (`NEW`, `SUPER`, or `THIS` in a constructor) and a call of a lifted method at its `THIS`, since `APPLY`, `SELECT` and the qualifier are consecutive rows; `THIS` rows are visited only in lambda bodies, lifted methods and constructors. On Pekko it visits 89,974 of 1,004,332 rows.

A member with sites is copied straight to the unit's chunk store: subtrees without a site as blocks, the rows above a site one by one, marked changed, entering the owners the tree phase's `OwnerStackTransformer` enters (the template's local dummy for a statement, then each `DEFDEF` and `VALDEF`). Of the 153,091 rows of the 2,384 members copied, 87,634 are copied in blocks and 35,523 one by one, the latter including every row of the 492 lambda bodies made static. A member without a site is not read past the pre-scan.

## Order and the check

Symbol work is made in the tree phase's order: per class, lambda bodies are made static before any member is transformed, then members in order, with each factory symbol and bridge created when its `Function` is reached.

Under `-Yflat-check` the tree phase runs first and makes the symbol writes. The flat pass then decides from the `STATIC` flags as they were before the phase, creates its own new symbols (compared with the tree phase's by where they occur: name, flags, owner, info, position), does not write to existing symbols or enter its bridges, and afterwards checks that each write it would have made is present and that the tree phase made no other.

## What falls back

A whole unit takes the tree phase when it is not a package with a member table, holds a class inside a member's body, holds a class nested in a class's table (the tree phase transforms nested templates with a shared bridge buffer) or holds a method inside a member. None occurs on Pekko or partest, as flatten and lambdalift have run. A lambda that captures a member of a class gets its factory call built by scalac; none does on Pekko or partest.

## Cost on Pekko

Warm, in one JVM: twelve to fourteen compiles stopping after delambdafy, alternating the tree phase and the flat phase, compiles 4 on; medians, on the busy laptop (indicative, JDK 21, a build without release optimizer settings).

| Part | ms |
|---|---|
| Export (paid once in a window) | 18 to 24 |
| Pre-scan: which methods refer to `this`, and the sites | 3.8 to 4.4 |
| Per class: lambda bodies made static, bridges appended | 1.3 to 1.5 |
| Copying the 2,384 members with a site | 11.6 to 13.9 |
| of which building lambda factory calls and bridges | 8.8 to 10.5 |
| Import | 1.8 to 2.1 |
| Row work: pre-scan, pass and import less the lambda building | 9.6 to 11.3 |
| Tree delambdafy, the same compile | 41 to 42 |

Pre-scan, pass and import together are 0.48 to 0.55 of the tree phase in the same compile; the row work is 0.24 to 0.28 of it.

Of the lambda building, from a CPU profile: two fifths are scalac building the 737 boxing bridges (`TypeAdapter`, `typedPos`, `postErasure`), a quarter is completing symbols from classfiles (the function interfaces and their SAMs), which the tree phase pays as well, a sixth is choosing the functional interface (`specializedFunctionName` through `exitingErasure`), and a sixth is creating the factory symbols and writing the rows.

## What it needs from the kernel

`PosAttachment`: the `orig` of a new row whose tree takes a position as `atPos` gives it and carries an attachment, so the factory call's `LambdaMetaFactoryCapable` reaches the back end through any importer, the window's included. `Driver.rowsIn` is public, for passes that walk rows with their own tag masks.

What still ties the phase to scalac's tree code is the boxing bridge: its forwarder call adapts each argument and the result by boxing, unboxing and casts as `TypeAdapter` builds them, and `postErasure` rewrites the result. Writing it as rows means reproducing those trees for each shape of adaptation.
