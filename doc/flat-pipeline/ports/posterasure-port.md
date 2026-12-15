# Posterasure over flat rows

Status: `-Yflat-posterasure` runs posterasure as a flat pass, mapping types as the export writes them, and `-Yflat-window7` (system property `scalac.flat.window7`; `scalac.flat.posterasure` for the pass alone) makes it the first phase of the window, so the window's one export moves from lambdalift's slot to posterasure's. Both are byte-identical on Pekko and on the library, reflect and compiler sources, with 0 mismatches under `-Yflat-check`. Read `../DESIGN.md` and `../WINDOW.md` first.

## What the tree phase does

Posterasure removes `ErasedValueType` from every tree's type, and makes three peephole rewrites: a cast of an expression to a type it already conforms to becomes the expression, `new B(v).underlying` becomes `v`, and `new B(a) == new B(b)` (or `!=`) on a value class becomes the comparison of `a` and `b`. The info transform on symbols is lazy and unchanged by the port.

Counted with the system property `scalac.flat.pe.census` on the tree phase:

| | Pekko | library | reflect | compiler |
|---|---|---|---|---|
| trees | 887,800 | 569,859 | 498,078 | 1,297,611 |
| types changed | 10,849 | 9,067 | 4,812 | 15,687 |
| distinct types (by identity) | 51,757 | 35,725 | 34,799 | 83,682 |
| of which changed | 1,586 | 2,264 | 579 | 1,359 |
| units with a changed type | 187 of 423 | 100 | 73 | 207 |
| casts removed | 2,617 | 4,000 | 743 | 1,802 |
| unboxes of a box | 855 | 1,294 | 83 | 376 |
| comparisons of boxes | 48 | 89 | 18 | 93 |
| units with a rewrite | 223 | 167 | 73 | 166 |

So 1.2% of Pekko's trees change type, and the rewrites are not rare: half of Pekko's units have one, nearly all of them casts left by erasure. A walk of the trees costs 19 ms and the type map over every tree's type, uncached, 20 ms, of a phase that takes 40 to 70 ms on the loaded laptop.

## The pass

- **Types in place, during the export.** The exporter calls posterasure on each tree before writing its row (`ExportHook` in `FlatTrees`); posterasure maps the tree's type through a per-run cache keyed by type identity and sets a changed type on the tree, as the tree phase sets it on its trees, so the type column is written once, already mapped. The rows then read as an export of posterasure's result, with no row marked changed. A tree that appears at two rows is mapped at the first. The system property `scalac.flat.pe.scan` instead maps the types in a scan over the rows after the export, for comparison. A reference without arguments whose prefix is a `this` type, none, or again such a reference is its own result without a lookup; after erasure `this` types are references, so the chain matters.
- **Rewrites in place.** The same hook notes applications whose shape a rewrite may match, at every row a tree is exported at; after the export, the full conditions are evaluated on the retyped rows. A member holding a match is scanned in place by the mini-phase, which turns a removed cast or unbox into a reference row to the subtree it keeps (`../DESIGN.md`, reference rows): no rows are written. A comparison of boxes needs the typer to pick the primitive operator, so its member takes the tree phase, is exported at the end of the member's buffer, and its root becomes a reference to that export: 36 members on Pekko.
- **The window's first phase.** Lambdalift's analysis reads rows by position and follows reference rows, so the export stays the window's form with the references in it: no unit is copied or exported again. For measurement, `-Dscalac.flat.pe.compact=true` instead copies each rewritten member and then the whole unit into a new buffer.
- **The check.** The tree phase sets types in place, so `-Yflat-check` runs it over a copy of the unit made before the flat pass, keeping positions, and compares node by node. Posterasure writes no symbols.

## What later phases assume

Every later port reads rows and their trees as an export of its own phase's input. Types are posterasure's because rows and trees are retyped in place. Lambdalift reads the structure through the reference rows; at the end of its slot the members that hold one are copied without them, so constructors and later phases read a plain export.

## Correctness

- Pekko: `-Yflat-posterasure` and `-Yflat-window7`, each alone and with `-Yflat-check`, byte-identical to the base build; 0 mismatches in all seven phases and 0 symbol writes that differ. `-Yflat-window6` unchanged. With `-no-specialization`, `-Yflat-window7 -Yflat-check` is identical to the tree compile with `-no-specialization`, 0 mismatches.
- Library, reflect and compiler, compiled by the quick compiler: identical classfiles with no flags, `-Yflat-posterasure`, `-Yflat-window7`, and each with `-Yflat-check`; 0 mismatches. No unit falls back; 40, 16 and 41 members take the tree phase for a comparison of boxes.
- `FlatPostErasureTest` compiles each rewrite, nested, in a lambda, a nested and a local class, under the four settings.

## Timing

One JVM, Pekko 12 times per setting, settings alternating, medians of compiles 4 to 12, all with `-no-specialization`. The laptop was loaded (load average 6 to 16 in the run below, 15 to 20 in an earlier run whose medians were noisier but in the same order): indicative only.

Settings: (a) tree phases with `-Yflatten-skip-types`; (b) the same with `-Yflat-posterasure`; (c) `-Yflat-window6`, tree posterasure; (d) `-Yflat-window7`.

| ms | (a) | (b) | (c) | (d) |
|---|---|---|---|---|
| posterasure | 41.5 | 37.9 | 42.1 | 40.9 |
| lambdalift | 78.2 | 78.9 | 56.8 | 40.4 |
| sum of the seven phases | 312.4 | 299.1 | 220.0 | 204.1 |

The figures above are from a build that mapped types in a scan after the export, which the system property `scalac.flat.pe.scan` still does. The two against each other, in one JVM alternating, all with `-no-specialization`, Pekko, medians of compiles 4 to 15 or 20 from the pass's own counters, three runs at load averages 17 to 46, the window unit-major in two and phase-major in the third:

| Part of flat posterasure, ms | (d) scan after export | (d) during export | (b) scan after export | (b) during export |
|---|---|---|---|---|
| export | 20.4 to 24.4 | 28.8 to 31.6 | 17.1 to 21.2 | 31.6 to 37.1 |
| retyping scan | 15.6 to 19.6 | 0 | 13.8 to 17.1 | 0 |
| rewrites | 6.3 to 8.6 | 6.1 to 7.1 | 5.7 to 6.5 | 6.1 to 6.3 |
| import, or adoption and compaction | 5.3 to 6.9 | 5.1 to 6.3 | 1.4 to 2.2 | 1.4 to 2.0 |

- Mapping during the export saves about 5 to 7 ms of the 14 to 20 ms scan: the median per-round difference of export plus scan is 4.7 to 7.2 ms in the window and 2.9 to 6.4 alone, and posterasure's CPU time phase-major (`-Yprofile-destination`, `-Yflat-phase-major` so the phase is posterasure alone) drops from 47.1 to 38.6 ms in the window (per-round difference -6.4, interquartile range -12.3 to -4.0) and from 42.7 to 41.5 alone (per-round difference -7.5, interquartile range -11.3 to +4.7). The rest of the scan was the type map itself, which every row still pays, now inside the export; what goes is the second pass over the rows.
- In the window posterasure's slot is level with the tree phase while carrying the export, and lambdalift's slot drops by the export (57 to 40 ms). The seven-phase window is 16 ms faster than window6 with tree posterasure, and 108 ms faster than the tree phases.
- In this run the window copied each rewritten unit (now `-Dscalac.flat.pe.compact=true`); the window allocated about 26 MB more than window6, the copied buffers of rewritten units.

Reference rows against that copy, under `-Yflat-window7`, phase-major and unit-major: one JVM, settings alternating, medians of compiles 4 to 14 (4 to 16 for the unit-major pair), `-no-specialization`, load average 15 to 24 (indicative only).

| | phase-major, copy | phase-major, reference rows | unit-major, copy | unit-major, reference rows |
|---|---|---|---|---|
| posterasure: rewrites, ms | 6.5 | 3.6 | 8.8 | 6.0 |
| posterasure: import, or adoption and copy, ms | 6.3 | 2.4 | 7.3 | 2.5 |
| lambdalift: compaction, ms | | 0.9 | | 0.8 |
| seven phases, ms | 245 | 230 | 336 | 209 |
| seven phases, allocated MB | 233 | 217 | 235 | 219 |

- 3,323 reference rows replace 774,442 copied rows; at the end of lambdalift's slot 1,235 members (61,660 rows) are copied to drop them.
- The parts of the pass fall by about 7 ms, and the window allocates 16 MB less. The seven phases' medians move by 15 ms one way and 128 ms the other within ranges of 150 to 300 ms: under this load the wall time of the window does not resolve the change.

## What would move it

- **Fewer type lookups.** Every row's type is still mapped, about 900k rows on Pekko for 43k distinct types; answering more shapes that cannot contain `ErasedValueType` without the cache, as references with a plain prefix are answered, is what remains of the retyping cost.
