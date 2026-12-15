# Flatten as member-table edits

Status: flatten's tree work runs as a flat pass behind `-Yflat-flatten`, byte-identical on Pekko. Read `../DESIGN.md` first; the survey that prepared the port is `flatten.md` on the `flat-flatten-notypes` branch.

## What the pass does

With the type rewrite left out (`-Yflat-flatten` implies `-Yflatten-skip-types`), flatten's tree work is one thing: every class that is a member of a class moves to the end of the statements of the package that holds its top-level class, an outer class before the classes nested in it. In the flat form that is a sequence of `Members.remove` and `Members.add` calls between the template tables of classes and the table of their package (`flat/Lifts.java`). No row of any chunk is read beyond the tag of each table entry's first row, and none is written.

The static-module `Select` rewrite is not done: the back end loads a nested static module the same way (survey, "Tested: flatten without types or bodies").

On Pekko (423 units, 930,217 rows, measured):

- 423 units flat, 0 fall back. 2,442 classes lifted; 169 units have nothing to lift and keep their trees.
- 49,857 table entries read (the tag of one row per entry, 5% of rows); 0 body rows read, copied or written.
- No class is inside a member's chunk at flatten's input: lambdalift has made every local and anonymous class a template member. The exporter counts such classes, and a unit with one would fall back to the tree phase; none did.
- `-Yflat-flatten -Yflat-check`: 0 mismatches; `-Yflat-flatten`, and `-Yflat-flatten -Yflat-cleanup -Yflat-check`: all 4,424 classfiles byte-identical to the unmodified compiler's.

## What the port needed from the kernel

- **Package tables.** A `PACKAGEDEF` row now carries a `Members` table of its statements in `aux`, as a `TEMPLATE` row does. The exporter fills it, the importer rebuilds a package from it, and the driver walks it, so a class added to a package is visited by later scans and one removed from a template is not. Before this, package rows were navigated by `size`, which stayed valid only because no pass added a class to a package.
- **`Members.of(b, i)`**: the table of a package or of a class's template, from the class or package row.
- **`Lifts`**: the lift as table edits, with a callback per lifted class for the symbol-table side.
- **A count of classes inside member chunks** in the exporter, so a unit whose classes are not all in tables takes the tree phase.

Once a table is edited the rows under its header are stale: a template's rows still hold the classes lifted out of it. Everything that reads a class or package body has to go through the table. The driver and importer do; the `Rest` extractor and the importer's fallback for templates without a table read by `size`, and must not be used on a structural row.

## What is still tree-side

- **Symbol-table writes.** The `LIFTED` flag, the classes entered into package scopes and the reduced class scopes come from flatten's info transformer, lazily, when a later phase first asks for an info. The flat pass calls scalac's own `removeSymbolInCurrentScope` for each lifted class whose module is static, as the tree phase does; that call forces the package's info after flatten. None of this is in an overlay yet.
- **Types.** Node types keep the prefixes of nested class types, and so do symbol infos (the `TypeRef` case of the info transformer is off under the flag). Unobservable in Pekko's bytecode and in partest `pos`, `run` and `jvm` (survey); not tested on the library and compiler themselves.
- **Oracle.** `-Yflat-check` compares against the tree phase run with `-Yflatten-skip-types` semantics, node by node with the existing comparator, so it checks the lift and nothing about types. The comparison with scalac's default flatten is by classfiles only.
- **Unit of work.** The compilation unit, as for cleanup. Lifted classes go to the package's table, which every top-level class of the unit shares: with classes as tasks, the package table is the join point, appended to in class order.

## Timing

One JVM, 12 Pekko compiles per setting, two alternating rounds of the three settings, in-phase `nanoTime`; ranges over compiles 4 to 12. The laptop was busy with other builds and compiles varied from 3.4 to 8 s, so these are indicative only.

| | ms per compile |
|---|---|
| Tree flatten, types rewritten (the default) | 42 to 70 (quieter round 42 to 51) |
| Tree flatten, `-Yflatten-skip-types` | 4 to 7 |
| Flat flatten, whole phase | 16 to 32 |

| Part of the flat phase | ms |
|---|---|
| Export from trees, with member tables | 18 to 26 |
| Table edits (2,442 lifts) | 0.2 to 0.3 |
| Static-module scope unlinks (scalac's code) | 0.7 to 1.0 |
| Import to trees | 0.9 to 1.1 |

The lift itself costs nothing measurable: about 100 ns per lifted class including the tables' array shifts. The flat phase is slower than the skip-types tree phase because export is a full tree walk and the tree phase, under skip-types, walks only packages and templates. A standalone flat flatten never pays; flatten pays its way only inside a window whose export is shared with the passes around it, where it adds about 2 ms (edits, unlinks and its share of import).

## Flatten and cleanup in one window

`-Yflat-window` does this, with constructors at the front; `../WINDOW.md` says how each point below is met.

Mixin runs between them, so with today's flags each exports and imports separately: two exports (about 20 ms each) for well under 10 ms of pass work. Running both in one window without the round trip needs:

- **Mixin in the window, or a window that skips it.** Mixin reads the trees flatten produces and adds members (trait forwarders, fields and accessors, bitmaps) and rewrites bodies (super calls, trait field access). Either mixin becomes a flat pass (member-table additions plus a rewriting scan), or the window has to carry the flat form across a tree phase, which means importing for mixin and re-exporting only the classes mixin changed. The first is the design's direction; the second needs the exporter to reuse a class's rows when its imported tree comes back unchanged.
- **Mixin's ordering constraint.** Mixin must transform a trait before the classes nested in it (issues 5508 and 6231), which the package table's order already gives; a flat mixin must walk that table in order.
- **Cleanup's driver over edited tables.** Already in place: the driver follows package and template tables, so cleanup scans lifted classes where flatten put them and skips the stale rows under their old template.
- **Symbols at one phase.** Passes in one window run at one scalac phase. The flat lift reads no phase-dependent fact except inside the scope unlink, which sets its own phase with `exitingFlatten`; cleanup reads class owners and names (the Java entry-point check), which need the flattened answer. Running the window at cleanup's phase serves both, but a flat mixin between them reads infos at mixin's phase, which is the overlay question of the design.

The points in this section are read from the source, not tested.
