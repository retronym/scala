# The JVM back end over flat rows

Status: a reading of `backend/jvm` and one measurement, no code. The question is whether GenBCode could generate bytecode from the flat form directly, so that a window reaching the back end never imports trees.

## What the jvm phase spends its time on

Measured on the laptop with eight Pekko compiles in one JVM (`Bench` driver, classfiles written to a `VirtualDirectory`), `-Vstatistics:jvm` and an async-profiler CPU recording at 1 ms over all eight. Indicative only: a busy laptop, early rounds included in the profile.

The jvm phase takes 500 to 615 ms per compile in the later rounds (476 ms on m4). Its timers split it as code generation 69 to 71%, intra-method optimisations 2%, classfile writing 1 to 2%, and the rest, which no timer covers, is post-processing. Writing to the laptop's disk instead adds 500 to 700 ms of `FileOutputStream.writeBytes`, which is the file-scanning software, not the compiler.

Grouping the profile's samples by the innermost back-end frame:

| Part | Share of the jvm phase |
|---|---|
| Tree-driven code generation: `genLoad` and its cases, locals, labels, line numbers, the emission helpers it calls, and about 9 points of JIT frames under `genUnit` that the profile does not attribute | 33% |
| Symbol-driven code generation: symbol and type to `BType` (also when called from `genLoad`), generic signatures, static forwarders, annotations, inline info, `completeSilentlyAndCheckErroneous` | 42% |
| Post-processing: `ClassWriter` serialisation 12%, inner classes and `$deserializeLambda$` 9%, local optimisations 3%, writing 1% | 24% |

Only the first row reads trees. On m4 that is about 160 ms per Pekko compile, and the walk proper (loading children, matching shapes) is a part of it: each node also pays for symbol queries, a `BType` lookup and an ASM instruction, which a flat back end keeps.

## What the code generator reads, per node kind

| Read | Where | Home in the current columns |
|---|---|---|
| Kind and shape: `Apply` with `TypeApply`, `Select(Super)`, `Select(New)`, label symbol, box/unbox, primitive, LMF; `Block` ending in a `matchEnd` `LabelDef`; `Typed(Super)`; `ValDef` named `this` | `genLoadTo`, `genApply`, `genStat`, `genCond`, `genBlockTo` | tag, child tags at known offsets, sym, aux (name) |
| `tree.symbol` of references, definitions, labels, binds | everywhere | sym |
| `tree.tpe`: the value's `BType`, a qualifier's type symbol as the receiver class, cast and array element types, catch types, `fun.tpe` for parameter kinds | `tpeTK`, `paramTKs`, `genApply`, `genLoadTry` | tpe |
| Constants of `Literal`, switch keys, the bootstrap method of an `ApplyDynamic`, iinc operands | `genConstant`, `genMatchTo`, `genStat` | aux |
| Position of nearly every node, for line numbers | `lineNumber(tree)` | none: `orig` holds it only for rows that came from a tree, or a `Position` for some new rows |
| Attachments: `LambdaMetaFactoryCapable`, `UseInvokeSpecial`, `InlineAnnotatedAttachment` and `NoInlineCallsiteAttachment` (on the `Apply` or its function), `SyntheticUnitAttachment`, `DottyEnumSingleton` | `genApply`, `lineNumber`, `genLoadModule` | none: only through `orig` |
| Label parameters, case patterns (`Literal`, `Alternative`, wildcard), catch patterns (`Typed(Ident(_), tpt)`, `Bind`) | `genLoadLabelArguments`, `genMatchTo`, `genLoadTry` | children rows |
| A class's members and its first constructor | `genPlainClass`, `gen`, `methodSymbols` | the member table |

Fields, signatures, annotations, forwarders, mirror classes and inline info come from symbols, not trees.

## What holds trees across time

Most of the generator is a recursive descent that finishes with a node when it returns, which rows do directly. The state that outlives a call:

- `labelDefsAtOrUnder: Map[Tree, List[LabelDef]]`, built per method by a traversal and keyed by tree identity, answers "the labels under this node" for the method body and each finalizer. With rows it is the `LABELDEF` rows in `[i, i + size)`, no map needed.
- `labelDef: Map[Symbol, LabelDef]` finds a label's definition from a forward jump, to load its arguments into the label's parameter slots. A per-method side table from label symbol to row.
- `jumpDest` (label symbol to ASM label or load destination), `cleanups` (ASM labels), `varsInScope` and the local slots are keyed by symbols or hold ASM objects; unchanged.
- `genMatchTo` keeps `(label, body)` pairs and `genLoadTry` keeps `EHClause(caseBody)` until it emits them: row indices.
- A `finally` is generated once per exit path (`emitFinalizer` with `isDuplicate`), with the labels under it forgotten and fresh ASM labels made. Re-walking the same rows is no harder than re-walking the same tree.
- The inliner and closure optimiser work on ASM `ClassNode`s, `BType`s and inline info from symbols; their only tree-derived input is the set of call sites recorded from the inline attachments during code generation. Post-processing does not see trees.

## Tree-shaped helpers and tree building in the back end

Helpers called on trees: `treeInfo.isQualifierSafeToElide` (recursive over a qualifier), `hasSynthCaseSymbol`, `isSuperConstrCall`, `firstConstructor`, `splitAtSuper`; `tree.exists` for a `Try` inside a finalizer; `liftStringConcat` (recursive pattern over `+` chains); `isNull`, `isLiteral`, `isNonNullExpr`. All are small and port to row code.

The back end also rewrites trees before generating them, which a flat back end would either port or leave to per-member fallback:

- A static module class's constructor statements after the super call move to a new `<clinit>` with `substituteThis` and `changeOwner` (every top-level `object`).
- A trait method needing a static implementation goes through `gen.mkStatic` with cloned symbols, and a forwarder `DefDef` is built around it.
- `Typed(Super(...))` is generated as a new `This` tree.

## Size

The tree-facing code is about 1,600 lines: `BCodeBodyBuilder` (1,380 lines of code), the method and class parts of `BCodeSkelBuilder` (about 250) and `BCodeSyncAndTry` (about 200). About 330 of those lines name a tree kind or a child directly. `BCodeHelpers`, `BCodeIdiomatic`, `BTypesFromSymbols` and the post-processor are symbol- or ASM-facing and stay as they are.

## The cheapest credible first step

Code generation is per method: `genDefDef` resets all bookkeeping, so a method can be generated from rows or from its tree independently of its neighbours. That gives an incremental path:

1. `genPlainClass` takes the class's member table. For each `DEFDEF` chunk, a row generator runs if the method's rows hold only the kinds it handles; otherwise the chunk is imported and the tree generator runs on it. Fields and everything symbol-driven are unchanged.
2. The row generator starts with expressions and statements (`Apply` in its non-label forms, `Select`, `Ident`, `This`, `Literal`, `Block`, `If`, `Assign`, `Typed`, `ArrayValue`, `Throw`, `Return` without cleanups), with positions and attachments read through `orig`.
3. Then labels and pattern-matcher shapes (`LabelDef`, label jumps, `matchEnd` blocks, `Match`), then `Try` and `synchronized`.
4. The static-module `<clinit>` and trait static implementations stay on import until an earlier flat phase emits them as member-table edits.

## Is this the right next step?

No. The window's end is not where its conversion cost is. Import reuses the tree of every row that did not change, and measured 2 to 35 ms per phase on Pekko; export costs about one tree walk (25 to 65 ms per phase) and is paid once per phase today, six times for the six-phase window. Handing one flat form through all six phases removes five exports for the price of none of the back end; a flat back end would then remove one import of tens of ms and make the tree-driven third of `jvm` (about 160 ms on m4) cheaper by some fraction, since most of each node's cost there is symbol and ASM work that stays.

A flat back end becomes worth building when the window is one export from erasure (or earlier) to the end and classes run in parallel: then `jvm`'s per-method generation from rows is the natural last stage of a per-class task. What it needs from the kernel then:

- A position column (an offset into the unit's source), so new rows and line numbers do not go through `orig`.
- An attachment side table keyed by row, for the five attachments above.
- A per-member table from label symbol to row, built by the scan that already visits every row.
- Per-member fallback that imports one chunk and runs the tree generator, which the member tables already allow.
- The back end's own tree rewrites (`<clinit>` for static modules, trait static implementations) moved into a flat phase as member-table edits.
