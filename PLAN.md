# JPMS support in scalac: status and plan

## Problem

scalac has no notion of the Java Platform Module System. It compiles against the module path as if it were a flat class path, so it accepts references to packages that a module does not export (for example `jdk.internal.misc`), or to modules that are not in the resolved graph, and these fail later with `IllegalAccessError` or `NoClassDefFoundError`. It cannot compile a `module-info.java`, cannot emit `module-info.class`, and cannot honour the javac options that build tools pass (`--module-path`, `--add-modules`, `--add-exports`, `--add-reads`, `--patch-module`). Scala projects that want to ship as named modules, or test against them, have to fall back to javac or the class path.

## Where the prototype came from

- `retronym/topic/jpms` (2018-07): first prototype on 2.13.x. Introduced a `JpmsModuleSymbol` per module and computed the module graph in `Global.Run`.
- `retronym/topic/nio-file-tooling-jpms` (2018-09 to 2019-02): reworked and simplified version. Dropped `JpmsModuleSymbol` in favour of a module name string per top level class, moved graph handling into `JpmsClassPath`, added `module-info.java` parsing, JAR package indexing and a `-Yjpms` gate. This is the branch that was rebased.

Both had WIP status and were never opened as PRs.

## Design of the prototype

- `-Yjpms` gates everything. Setting `--module-path` replaces the usual `AggregateClassPath` with a module-aware class path.
- That class path wrapped javac's `StandardJavaFileManager` configured with the javac module options, and used `java.lang.module.Configuration` to resolve the graph. Sources being compiled form either the named module declared in a jointly compiled `module-info.java`, the module named in `--patch-module`, or the unnamed module.
- The graph is resolved lazily, after the parser has seen any `module-info.java`.
- Each top level `ClassSymbol` carries `associatedJpmsModuleName`, set from the class path location (binaries) or from the module graph (sources).
- `Contexts.isAccessible` additionally requires that the accessed top level class is in the same module, or in a package exported to the accessing module by a module it reads. Automatic modules export everything.
- The build requires JDK 21, so the Java 9+ API usage lives directly in `src/compiler`.

## DONE

- Rebased onto current 2.13.x as a single commit (the original history was WIP). Conflicts resolved against the `PackageName` based classpath API, `ClassRepresentation.fileName`, the `nameOf` interning in `SymbolLoaders`, compact Java source files in `JavaParsers`, and the sbt 1.x build syntax.
- `module-info.java` gets its own `modularCompilationUnit`, selected by file name, so it no longer competes with compact source file parsing. Imports and leading annotations are accepted. Fixed `requires static` parsing and the printer for `requires static`.
- Module declaration keywords moved to `JavaRestrictedIdentifiers`.
- Classes compiled from source are now assigned their module in `Namers`. Previously only `SourcefileLoader` did this, so sources passed on the command line were always treated as members of the unnamed module, and the `--patch-module` and "missing requires" cases passed or failed for the wrong reason.
- Non-existent entries on the class or module path no longer crash `JpmsClassPath`.
- `initializeFromClassPath` keeps the upstream source-versus-binary selection; the 2019 branch had changed it in passing.
- Dropped changes that upstream already has (public `PlainNioFile`) or that were unused (`ZipArchive.dirName`/`baseName` visibility, which also tripped MiMa).
- Regression: MiMa clean, full `junit/test` (3417) and partest pos/neg/jvm (3392) pass on JDK 21.
- Tests: `JpmsTest` rewritten to be self contained (its own `Global`, ASM-written `module-info.class`), and switched from `java.xml.bind` (removed in JDK 11) to `jdk.incubator.vector`, which is observable but not resolved by default. Covers unresolved module, unexported package, `--add-modules`, `--add-exports`, joint compilation with `module-info.java` with and without the needed `requires`, clients of a named module on the module path, `--patch-module`, `module-info.java` parsing and printing, and `module-info.java` being harmless without `-Yjpms`. `neg/jpms_unsafe` now uses `jdk.internal.misc.Unsafe`, since `sun.misc` is exported by `jdk.unsupported`.
- JDK 21 is the build baseline (`-source 21 -target 21` for Java sources). The `compiler-jdk11`/`compiler-pre-jdk11` split and the `FileManagerJava9Api` shim are gone. Multi-JDK support in the build is out of scope.
- `--add-reads` and `--add-exports` now apply to the module being compiled from source, and the unnamed module exports all its packages, so `--add-reads m=ALL-UNNAMED` works. Test: a named module does not read the class path unless told to.

## How the pieces fit

This branch joins three lines of work that were spiked separately: JPMS semantics (`-Yjpms`), the cache manager that owns what compilers share (classpath JARs, class loaders), and a classpath that asks javac instead of reading the JDK itself.

- **JPMS semantics.** scalac implements the module system as specified, for both joint compilation (a `module-info.java` among the sources) and separate compilation (modules arriving as `module-info.class` on the module path, including modules that scalac itself produced). This needs matching changes in Zinc and sbt.
- **What is on the class path, and in which module.** `-release`, `-system`, the JDK image, `ct.sym`, the module path, `--patch-module`, `--limit-modules` and multi-release JARs are javac's to interpret. `JavacPlatformClassPath` creates one javac task for the options and asks it, through `javax.lang.model`, for the modules, their packages and classes, the module of each class and the file it was read from. scalac's own readers of the `jrt:` image and of `ct.sym`, and its own module path, were a second implementation of the same thing.
- **Lifetime.** The javac task, like classpath JARs, is leased from the `CacheManager`, keyed by the options and validated against the files they name, so compilers of one build share it and a build tool decides when it is closed.

The seam between the first two is `scala.tools.nsc.jpms.ModuleTable`, the module structure seen by one run. It answers which module a source file being compiled belongs to, and whether module `n` can access package `p` of module `m` (that is, `n` reads `m` and `m` exports `p` to `n`). The module of a class loaded from the class or module path is a property of its class path entry. `ModulePathClassPath` builds a fresh `ModuleTable` for each `Run` with `java.lang.module.Configuration`, taking the run's `module-info.java` into account. The descriptors of the system modules that it resolves against also come from javac.

javac is given every observable module as a root (`--add-modules ALL-SYSTEM,ALL-MODULE-PATH`). What a compilation unit reads is not known before the parser has seen a `module-info.java`, so javac only decides what exists, and the `ModuleTable` decides what may be accessed. `--add-exports` and `--add-reads` therefore go to the `ModuleTable` and not to javac.

Only public API of the JDK is used: `javax.tools`, `javax.lang.model`, `com.sun.source.util.JavacTask` and `java.lang.module`. Nothing is taken from javac's sources.

## Baseline

The branch assumes JDK 21 to build and to run. That is a simplification for this work: 2.13.x has to keep running on Java 8, and `Elements.getFileObjectOf`, which is what makes the javac task usable as a class path, is new in Java 18. Before a merge, the compiler would have to reach these implementations only through `ModuleResolver`/`ModuleTable` and the `ClassPath` interface, from a multi-release `scala-compiler.jar` or a separate JAR found with `ServiceLoader`, with the existing class path kept for older run times. This is a build decision for the team and stays parked.

## JPMS semantics

### Gaps in scalac

1. **`module-info.class` output (done in step 3).** Under `-Yjpms`, a jointly compiled `module-info.java` is written as `module-info.class` (class file version at least 53), with every directive and modifier. `uses` and `provides` type names are resolved against the symbol table and the file's imports, to binary names. Not written: the `ModulePackages` attribute, which needs all of the module's packages and which javac also leaves to the `jar` tool; `MainClass`; the compiled versions of required modules; and module annotations. `requires static` is dropped from the descriptor used for resolution, because javac treats it as mandatory at compile time.
2. **Module graph lifetime (fixed in step 1).** The graph is now resolved per `Run` (`Run.jpmsModuleTable`), so Zinc's cached compiler, the REPL and the presentation compiler see edits to `module-info.java`. A second `module-info.java` in one run is reported as an error. Multiple modules per run waits for `--module-source-path` (gap 6).
3. **Access check coverage (done in step 4).** `Contexts.isJpmsAccessible` follows JLS 6.6.1 and JVMS 5.4.4 with modules:
   - a class or object is checked by the package of its top level class;
   - a type alias is checked itself, and so is the class it stands for, because any use of the alias in bytecode names that class;
   - a method or field is checked through its qualifying type, so that public members which an exported class inherits from an unexported one are accessible, as in Java. The backend already uses the qualifying class as the owner of the member reference;
   - members of package objects are checked by the package object's class.

   The accessing module is the compilation unit's, not the enclosing class's, because top level code in a file has a package as its enclosing class. Binary classes now get their module when they are entered from the class path, not when they are completed. Before, a symbol could be access checked before completion, or, for package objects, never tagged at all. Implicits from companions in unexported packages drop out of implicit search, because they fail the same check. Not yet handled: casts to an inaccessible class that erasure inserts for an inferred type, which would fail at run time where javac reports an error. A backend check of the classes referenced from emitted bytecode would catch those, and the remaining cases too.
4. **Optimizer (done in step 4).** The inliner's `classIsAccessible` adds the module condition of JVMS 5.4.4: a public class is accessible only if its package is accessible from the module of the destination class. `memberIsAccessible` applies it to the class in the member reference, not the declaring class, matching the typer. The module of a class compiled in the run comes from its source, otherwise from its class path entry.
5. **`scala.library` (decided in step 5).** Every named module with Scala sources must read the module of package `scala`, which is checked once, at the start of namer, with an error at the module declaration that says how to fix it. Explicit uses of the library would be caught one by one, but scalac's own references (`Product` for case classes, `scala.runtime` helpers) are not access checked, so a module could compile and then fail at run time. scalac does not add the `requires` itself, because `module-info.class` must say what `module-info.java` says, for javac and the JVM. Kotlin takes the same line with `kotlin.stdlib`. With the library on the class path, the error says to move it to the module path, where it is the automatic module `scala.library`. The compiler-synthesized `Any`, `AnyRef`, `Nothing` and so on belong to no module and are always accessible. There are no split packages between the library, reflect and compiler JARs.
6. **Options (mostly done in step 5).** The module options have javac's names (`--module-path`/`-p`, `--add-modules`, `--add-exports`, `--add-reads`, `--patch-module`, ...) and syntax: one value per occurrence, commas kept, and `--opt=value` accepted. Using them without `-Yjpms` is an error, whatever the order. `--release N` (N >= 9) resolves against Java SE N's modules, read from `ct.sym` (`SystemModules.ofRelease`), and `-system <jdk>` against that JDK's. `--release 8` is an error. `--upgrade-module-path` and `--limit-modules` are passed to javac. Still not wired in: `--module-source-path` (multi-module compilation).
7. **`-Yjpms` with only a class path (fixed in step 2).** The native class path is used whenever `-Yjpms` is set, so code in the unnamed module is checked against the JDK's exports even without `--module-path`. `neg/jpms_unsafe` covers this.
8. **Diagnostics (mostly done in step 5).** JPMS access errors carry javac's explanation and a fix: "package p is declared in module m, which does not export it [to module n]", "... but module n does not read it", "... which is not in the module graph", followed by the `--add-exports`, `--add-reads`, `--add-modules` or `requires` that would help. Module directives now carry positions. Names, duplicate directives and the existence of `uses`/`provides` types are validated, but not that exported and opened packages exist in the module, nor that providers implement the service and have a public no-argument constructor or `provider()` method.
9. **Run-time concerns outside the compiler.** These need `opens` or exports in user modules, and are probably documentation rather than compiler work:
   - structural types (`reflectiveSelectable`), which use Java reflection on the receiver's class;
   - Scala runtime reflection (`scala.reflect.runtime`).

### Lookup edge cases (deliberately not handled in step 2)

Lookup through `ModulePathClassPath` is flat. A class is taken from the first entry that has it, and the module graph is consulted afterwards for accessibility. This matches javac whenever no package appears in more than one observable module. It differs where a package does:

- **An unresolved module shadows a readable package.** If a package is in a module that is observable but not resolved (on the module path but not a root or required), and the same package is also on the class path, javac uses the class path copy. scalac finds the unresolved module's class first and then reports it inaccessible. Example: the scala library patched into `scala.library` on the module path and also present through `-usejavacp`, with code in the unnamed module and no `--add-modules scala.library`. `macroFromModulePath` in `JpmsTest` needed `--add-modules` for this reason.
- **A named module's package also on the class path.** JLS 7.4.3: a package in a named module that the accessing code reads takes precedence over the same package on the class path. scalac picks whichever entry comes first. Tagged entries come before the class path, so this works today, but only because of the ordering.
- **Split packages between unread modules.** If two observable modules contain the same package and only one is read, scalac may find the class in the unread one.

The fix, when it is needed, is for the class path to drop a package's entries that belong to modules the run cannot see, given the run's `ModuleTable`. That is a per-run filter, not per-module lookup scopes. Since the classes now come from javac with every observable module as a root, the same holds for them.

### Gaps in Zinc and sbt

Tested with sbt 1.12.15 and Zinc 1.12, using the integration build `integration/scala-mixed` on the `topic/scala-jpms` branch of retronym/sbt-jpms. It has three projects: mixed Scala/Java `alpha` with whitebox munit tests, Scala `beta` run as a module, and pure Scala `gamma`. All module options go through `scalacOptions`, `javacOptions` and `javaOptions`. Its README has the details. An earlier reading of Zinc `main` (Zinc 2) predicted more problems than the experiment showed.

These work with sbt and Zinc as they are:
- joint compilation of `module-info.java` in `Mixed` order, including Java code that uses Scala classes of the same module. javac counts the output directory as part of the module it is compiling, so it needs no `--patch-module`. javac's `module-info.class` overwrites scalac's.
- separate compilation against upstream projects, as class directories or jars;
- incremental compilation of Scala sources without `module-info.java`, and Zinc's API-based invalidation across projects;
- whitebox tests in a forked `test` run, patched into the module.

Because the module path is kept a subset of the class path, which Zinc still receives as `-classpath`, Zinc's class path hashing and lookup keep working. A module path input in Zinc is not needed.

These need changes:
- **Zinc: module declaration changes are not propagated.** Editing `exports` or `requires` recompiles only `module-info.java`. Dependents in the same project and downstream are not invalidated, so they compile against the old declaration and fail at run time (`IllegalAccessError`). Changes to a `module-info.java`, or to an upstream `module-info.class`, need to invalidate the whole module and its dependents. A plugin can work around this by putting a hash of the module declarations into the compiler options, which forces a full recompile. That is tested in the integration build.
- **Zinc: `module-info.class` is not a product.** It goes stale when `module-info.java` is removed. A plugin can work around this by deleting it.
- **sbt: forked `run` can't launch a module.** `ForkRun` always appends `-classpath <cp> <mainClass>`. With `--module` in `javaOptions` those become program arguments. A plugin can provide its own `run` on `Fork.java`, so a change in sbt is welcome but not required.
- **Module path policy.** Scala jars without `Automatic-Module-Name` (`munit_2.13-1.0.0.jar`) can't be automatic modules. The build tool has to keep them on the class path and add `--add-reads <module>=ALL-UNNAMED`. That belongs in a plugin.

Found and fixed in scalac through the integration build:
- classes in the output directory now belong to the module being compiled (`ModuleTable.CurrentModule`). Before, an incremental compile that recompiled only some sources of a named module rejected their references to the module's other classes, because Zinc puts the output directory on `-classpath`, which is the unnamed module;
- a module path entry that cannot be a module is reported as an error and skipped, instead of crashing with `FindException`.

### Plan

Each step leaves the branch green.

1. DONE: Introduced `ModuleTable`/`ModuleResolver` and routed the parser, `Namers`, `SymbolLoaders` and `Contexts` through `Run.jpmsModuleTable`, removing the `jpms*` methods from `ClassPath`. The accessibility cache moved from the class path to the per-run table. Tests: one `Global` across four runs that add, change and remove `module-info.java`; two `module-info.java` files in one run.
2. DONE: `ModulePathClassPath` is the class path under `-Yjpms`. Its first version tagged scalac's own class path entries with their modules; the classes of system modules, the module path and `--patch-module` now come from javac, already tagged (see "javac as the class path"). Resolution is in `ModuleGraphResolver`. `asURLs` works, so macros load from the module path. Fixed on the way: default root modules for the unnamed module (JEP 261), `ALL-DEFAULT`/`ALL-SYSTEM`/`ALL-MODULE-PATH`, several `--add-exports` for one module, sources in the module of a `module-info.class` already in the output directory, and `--patch-module` with several paths.
3. DONE: `module-info.class` is emitted from GenBCode by `ModuleInfos`. `JpmsModuleDescriptor` is gone. The parser's `Jpms.ModuleDef` becomes a `java.lang.module.ModuleDescriptor` directly, through the strict builder, which also rejects invalid names and duplicate directives. A `module-info.class` already in the output directory makes the sources members of that module, for incremental compilation, and a `module-info.java` among the sources takes precedence over it. The parser now accepts `requires static transitive` in either order, and `requires transitive;` naming a module. `separateCompilationEndToEnd` covers: scalac module `a` (its descriptor read back with `ModuleFinder`), scalac module `b` against `a`, javac module `c` against `a` (javac rejects `a`'s unexported package), scalac against javac-built module `d`, and finally `java --module-path … -m b/b.main.Main`, including a `ServiceLoader` lookup of `a`'s provider.
4. DONE: Access checks and the inliner, as described under gaps 3 and 4. `JpmsTest` has a test per case against a module `a` that exports `a.api` but not `a.impl`: a public member inherited through an exported class (also run on the module path), a member of an inaccessible qualifying type, type aliases, package object members, implicits, Java statics, and the inliner (not inlining a method that refers to `a.impl`, inlining one that only refers to `a.api`).
5. DONE: Option syntax and `-release`/`-system` (gap 6), diagnostics (gap 8), and the `scala.library` policy (gap 5). Tests: option syntax, options without `-Yjpms`, exact diagnostics for each kind of denial, a case class in a module that doesn't require the library (and with the library on the class path), `--release 11` (Nashorn is observable, `java.sql` is a default root, internal packages are not observable, `--release 8` is rejected), and `-system`.
6. TODO: Zinc changes for module declaration invalidation and for `module-info.class` as a product. Update the sbt-jpms plugin: support scalac, choose the module path with `ModuleFinder`, apply the Zinc workarounds until Zinc is fixed, provide a module-aware `run`, move to sbt 1.12, and turn `integration/scala-mixed` into a scripted test. The integration build already exists (see above).

## javac as the class path

`JavacPlatformClassPath` replaces the prototype's `JpmsClassPath`, which configured a file manager by hand and could not do `-release` or `-system`, had no URLs for macros and did not see the output directory. `JpmsTest` runs unchanged against it, with none of the six cases that the old implementation skipped.

javac's file manager does not accept `--release`; the compiler applies it around the file manager, out of reach of the public API. Hence a task and not a file manager.

### What the differential test found

Before the readers of the `jrt:` image and of `ct.sym` were removed, `JavacOracle` compared them with javac for the running JDK and for every `-release` from 9, on JDK 21 and 25: the packages that hold classes, the classes of each package, the module of each class, and the modules and exported packages that the unnamed module sees. It ended with no differences, after these were fixed:

- scalac resolved the Java EE modules by default for Java SE 9 and 10, where `java.se` stood in for the `java.*` modules among the roots.
- `-Yjpms -release 18` to `20` failed on JDK 21, whose `ct.sym` names the main class of `jdk.httpserver` through a constant that `java.lang.module` rejects.
- Under `--release`, javac's module descriptors do not name the packages of classes outside the API that `ct.sym` nevertheless holds, because API classes extend them, permit them or reach them through such a class (`jdk.jfr.internal`, `jdk.internal.foreign.*`). `JavacPlatformClassPath` finds them by following those references from every class, which costs about 60 ms per task.

Two differences are deliberate and remain:

- A `package-info.class` is not listed as a class.
- A directory on the class path whose name is not a Java identifier (`repl-frontend`) is not a package to javac's file manager. It only matters with `-Yclasspath-file-manager:classpath`.

### Multi-release JARs

javac treats the class path and the module path alike: `--release N` selects the entries for N and older, and without `--release` the entries for the running JDK. scalac's own JAR reader shows the base entries when `-release` is not given, and still does for the class path. On the module path, which javac reads, javac's rule applies.

### Cost

A javac task takes about 25 ms once the JVM is warm, and about 90 ms with `--release`, against a `jrt:` or `ct.sym` class path that is shared from the first use. It is leased, so a build pays it once per set of options. With a directory on the module path or patched into a module the task is not shared, since nothing says when a listing of a directory is out of date; `JpmsTest`, which patches the library's class directory into `scala.library` for every compiler, runs 33 cases in 28 s this way against 3.5 s before.

### Open

- `-release 8` and older have no modules for javac to enumerate, so `CtSymClassPath` stays for those.
- The compiler now needs the `jdk.compiler` module at run time. A JRE without it cannot compile.
- Access checks stay behind `-Yjpms`. Without it everything that is observable is accessible, as before.
- Incubator modules are still excluded from the default roots by name (`ModuleGraphResolver.defaultRootModules`). javac knows which modules are not resolved by default, but asking it takes a second task with the default roots.
- A build tool's own `JavaFileManager` (`Global.javaFileManager`) is used for the class path. Whether it should also carry the module path for the task is untested.
- Not run: Zinc, Windows.

## `module-info.java` with less of our own code

Today scalac parses `module-info.java` itself (`JavaParsers`, with `Jpms` trees added to scala-reflect's `Trees`, `Printers` and `StdNames`), turns the tree into a `ModuleDescriptor`, and writes `module-info.class` with ASM (`ModuleInfos`, hooked into `GenBCode`). That is about 400 lines, part of them in scala-reflect, and it still lacks checks javac makes: that exported and opened packages exist, and that providers implement their service.

javac can do both halves through public API. Probed outside the compiler, not implemented:

- **Reading.** `JavacTask.parse()` on `module-info.java` returns a `com.sun.source.tree.ModuleTree` with every directive (`RequiresTree`, `ExportsTree`, `OpensTree`, `UsesTree`, `ProvidesTree`). It is syntax only, so it reports nothing about packages or types that javac cannot see. Requires, exports and opens are all that module resolution needs, and they are names, so the `ModuleDescriptor` for the run's `ModuleTable` follows directly. This replaces the parser changes and the trees.
- **Writing.** Given `module-info.java` and `-d <output>`, javac writes `module-info.class` and counts the classes already in the output directory as the module's: `exports a.api` is accepted when `a/api` holds classes and rejected ("package is empty or does not exist") when it does not. So scalac can run javac on `module-info.java` once its own classes are written, with the same module options, and get javac's descriptor and javac's checks. This replaces `ModuleInfos`.

When the run has other Java sources, the build tool's javac pass already compiles `module-info.java` with them (Zinc's `Mixed` order), and its `module-info.class` overwrites scalac's today. scalac would then write none. It would write one only when `module-info.java` is the only Java source of the run and the output is a directory.

What scalac keeps: recognising the file by name, the `ModuleTable` and its access checks, and the diagnostics.

## Future work

- `--module-source-path` and multi-module compilation.
- REPL and Scaladoc with a module path.
- Scala 3 has no JPMS support either. The design of `ModuleTable` and of the Zinc interface should not be specific to scalac 2.
