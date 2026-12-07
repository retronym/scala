package scala.tools.nsc

import java.io.{ByteArrayOutputStream, File}
import java.nio.file._
import java.util.jar.Attributes.Name
import java.util.jar.Manifest

import org.junit.Assert.{assertEquals, assertTrue}
import org.junit.{After, Before, Test}

import scala.jdk.CollectionConverters._
import scala.reflect.internal.util.SourceFile
import scala.tools.asm.{ClassWriter, Opcodes}
import scala.tools.nsc.reporters.StoreReporter

class JpmsTest {
  private var fileFactory: FileFactory = _

  @Before def before(): Unit = {
    fileFactory = new FileFactory()
  }
  @After def after(): Unit = if (fileFactory != null) fileFactory.close()

  // The scala library classes in the sbt / partest test run are an exploded directory rather than a JAR.
  // Model them as the automatic module `scala.library` by putting a dummy JAR with the Automatic-Module-Name
  // on the module path and patching the real classes into it.
  private lazy val libraryClasses: String =
    sys.props("java.class.path").split(File.pathSeparator).find(e => Paths.get(e).getFileName.toString == "library").get

  private lazy val scalaLibraryModule: Path = {
    val dir = fileFactory.tempDir()
    createAutomaticModuleJar(dir.resolve("scala-library.jar"), "scala.library")
  }

  private def newGlobal(outputDir: Path, modulePath: List[Path] = Nil, extraArgs: List[String] = Nil): Global = {
    val settings = new Settings(msg => throw new IllegalArgumentException(msg))
    val fullModulePath = (scalaLibraryModule :: modulePath).mkString(File.pathSeparator)
    val args = List("-Yjpms", "-d", outputDir.toString, "--module-path", fullModulePath, s"--patch-module:scala.library=$libraryClasses") ++ extraArgs
    val (ok, residual) = settings.processArguments(args, processAll = true)
    assertTrue(args.toString, ok && residual.isEmpty)
    new Global(settings, new StoreReporter(settings))
  }

  private def compileWith(global: Global, sources: List[SourceFile]): List[String] = {
    val reporter = global.reporter.asInstanceOf[StoreReporter]
    reporter.reset()
    new global.Run().compileSources(sources)
    reporter.infos.toList.filter(_.severity == reporter.ERROR).map(_.msg)
  }

  private def compile(sources: List[SourceFile], outputDir: Path, modulePath: List[Path] = Nil, extraArgs: List[String] = Nil): List[String] =
    compileWith(newGlobal(outputDir, modulePath, extraArgs), sources)

  private def assertNoErrors(errors: List[String]): Unit = assertEquals("", errors.mkString("\n"))
  private def assertSingleError(errors: List[String], expected: String): Unit = errors match {
    case msg :: Nil => assertTrue(msg, msg.contains(expected))
    case msgs       => throw new AssertionError(msgs.mkString("expected a single error, got:\n", "\n", ""))
  }

  // An incubator module is observable but not resolved by default for code in the unnamed module (JEP 11).
  private val usesIncubator =
    """package p1 {
      |  package impl {
      |    class C {
      |      def foo = jdk.incubator.vector.IntVector.SPECIES_PREFERRED
      |    }
      |  }
      |  package api {
      |    class P1Api
      |  }
      |}
      |""".stripMargin

  @Test def unnamedModuleCannotReadUnresolvedModule(): Unit = {
    val errors = compile(fileFactory(usesIncubator) :: Nil, fileFactory.tempDir())
    assertSingleError(errors, "class IntVector in package vector cannot be accessed")
  }

  @Test def addModules(): Unit = {
    assertNoErrors(compile(fileFactory(usesIncubator) :: Nil, fileFactory.tempDir(), extraArgs = List("--add-modules:jdk.incubator.vector")))
  }

  @Test def unnamedModuleCannotAccessUnexportedPackage(): Unit = {
    val code = fileFactory("class C { jdk.internal.misc.Unsafe.getUnsafe }")
    assertSingleError(compile(code :: Nil, fileFactory.tempDir()), "class Unsafe in package misc cannot be accessed")
  }

  @Test def addExportsToUnnamed(): Unit = {
    val code = fileFactory("class C { jdk.internal.misc.Unsafe.getUnsafe }")
    assertNoErrors(compile(code :: Nil, fileFactory.tempDir(), extraArgs = List("--add-exports:java.base/jdk.internal.misc=ALL-UNNAMED")))
  }

  @Test def jointCompilationWithModuleInfo(): Unit = {
    val moduleInfo = fileFactory("module-info.java",
      """module p1 {
        |  requires jdk.incubator.vector;
        |  requires scala.library;
        |  exports p1.api;
        |}
        |""".stripMargin)
    assertNoErrors(compile(fileFactory(usesIncubator) :: moduleInfo :: Nil, fileFactory.tempDir()))
  }

  @Test def jointCompilationWithModuleInfoMissingRequires(): Unit = {
    val moduleInfo = fileFactory("module-info.java",
      """module p1 {
        |  requires scala.library;
        |}
        |""".stripMargin)
    val errors = compile(fileFactory(usesIncubator) :: moduleInfo :: Nil, fileFactory.tempDir())
    assertSingleError(errors, "class IntVector in package vector cannot be accessed")
  }

  @Test def moduleDeclarationAsJavacReadsIt(): Unit = {
    val source = new scala.reflect.internal.util.BatchSourceFile("module-info.java",
      """import java.util.spi.ToolProvider;
        |@Deprecated
        |open module a.b.c {
        |  requires transitive java.sql;
        |  requires static java.desktop;
        |  requires java.compiler;
        |  requires static transitive java.logging;
        |  requires transitive;
        |  requires transitive.x;
        |  exports a.b.api;
        |  exports a.b.internal to x.y, z;
        |  opens a.b.res to x.y;
        |  uses java.util.spi.ToolProvider;
        |  provides ToolProvider with a.b.impl.MyTool, a.b.impl.MyTool2;
        |}
        |""".stripMargin)
    val declaration = scala.tools.nsc.jpms.JavacModuleInfo.parse(source)
    assertEquals(Nil, declaration.problems)
    assertEquals("a.b.c", declaration.name)
    assertEquals(source.content.indexOfSlice("@Deprecated"), declaration.offset)
    val descriptor = declaration.descriptor.get
    assertTrue(descriptor.isOpen)
    // `requires static` is mandatory at compile time.
    assertEquals(
      List("java.compiler", "java.desktop", "transitive java.logging", "transitive java.sql", "transitive", "transitive.x").sorted,
      descriptor.requires.asScala.toList.filterNot(_.name == "java.base").map(r => (r.modifiers.asScala.toList.map(_.toString.toLowerCase) :+ r.name).mkString(" ")).sorted)
    assertEquals(List("a.b.api", "a.b.internal to [x.y, z]"), descriptor.exports.asScala.toList.map(e => e.source + (if (e.targets.isEmpty) "" else e.targets.asScala.toList.sorted.mkString(" to [", ", ", "]"))).sorted)

    val malformed = scala.tools.nsc.jpms.JavacModuleInfo.parse(new scala.reflect.internal.util.BatchSourceFile("module-info.java", "module a { requires }"))
    assertEquals(None, malformed.descriptor.filter(_ => malformed.problems.isEmpty))
    assertTrue(malformed.problems.toString, malformed.problems.exists(_.message.contains("expected")))
  }

  @Test def moduleInfoIgnoredWithoutYjpms(): Unit = {
    val settings = new Settings(msg => throw new IllegalArgumentException(msg))
    settings.processArguments(List("-d", fileFactory.tempDir().toString, "-usejavacp"), processAll = true)
    val reporter = new StoreReporter(settings)
    val global = new Global(settings, reporter)
    val moduleInfo = fileFactory("module-info.java", "module p1 { requires java.sql; exports p1.api; }")
    new global.Run().compileSources(fileFactory("package p1.api; class C") :: moduleInfo :: Nil)
    assertNoErrors(reporter.infos.toList.map(_.msg))
  }

  @Test def namedModuleDoesNotReadClassPath(): Unit = {
    val libOut = fileFactory.tempDir()
    assertNoErrors(compile(fileFactory("lib/L.scala", "package lib; class L") :: Nil, libOut))
    val user = fileFactory("p1/U.scala", "package p1; class U { new lib.L }")

    // From the unnamed module, the class path is readable.
    assertNoErrors(compile(user :: Nil, fileFactory.tempDir(), extraArgs = List("-classpath", libOut.toString)))

    // A named module only reads the class path given --add-reads <module>=ALL-UNNAMED.
    val moduleInfo = fileFactory("module-info.java", "module p1 { requires scala.library; }")
    val errors = compile(user :: moduleInfo :: Nil, fileFactory.tempDir(), extraArgs = List("-classpath", libOut.toString))
    assertSingleError(errors, "class L in package lib cannot be accessed")
    assertNoErrors(compile(user :: moduleInfo :: Nil, fileFactory.tempDir(), extraArgs = List("-classpath", libOut.toString, "--add-reads:p1=ALL-UNNAMED")))
  }

  @Test def moduleGraphIsPerRun(): Unit = {
    val global = newGlobal(fileFactory.tempDir())
    val code = fileFactory(usesIncubator)
    def moduleInfo(requires: String*) =
      fileFactory("module-info.java", requires.map(r => s"requires $r;").mkString("module p1 { ", " ", " }"))

    assertSingleError(compileWith(global, code :: moduleInfo("scala.library") :: Nil), "class IntVector in package vector cannot be accessed")
    assertNoErrors(compileWith(global, code :: moduleInfo("scala.library", "jdk.incubator.vector") :: Nil))
    // Without a module-info.java, the module-info.class written by the previous run makes the sources members of p1,
    // as in an incremental compilation that doesn't recompile module-info.java.
    assertNoErrors(compileWith(global, code :: Nil))
    // A module-info.java among the sources takes precedence over the module-info.class in the output.
    assertSingleError(compileWith(global, code :: moduleInfo("scala.library") :: Nil), "class IntVector in package vector cannot be accessed")
  }

  @Test def secondModuleInfoInRunIsAnError(): Unit = {
    val m1 = fileFactory("m1/module-info.java", "module m1 { }")
    val m2 = fileFactory("m2/module-info.java", "module m2 { }")
    assertSingleError(compile(m1 :: m2 :: Nil, fileFactory.tempDir()), "module-info.java declares a second module in this compilation run")
  }

  @Test def unnamedModuleReadsDefaultRootModules(): Unit = {
    // java.sql is not required by java.base, but is a default root module for code in the unnamed module (JEP 261)
    assertNoErrors(compile(fileFactory("class C { def c: java.sql.Connection = null }") :: Nil, fileFactory.tempDir()))
  }

  @Test def checksJdkInternalsWithoutModulePath(): Unit = {
    val settings = new Settings(msg => throw new IllegalArgumentException(msg))
    settings.processArguments(List("-Yjpms", "-usejavacp", "-d", fileFactory.tempDir().toString), processAll = true)
    val reporter = new StoreReporter(settings)
    val global = new Global(settings, reporter)
    new global.Run().compileSources(fileFactory("class C { jdk.internal.misc.Unsafe.getUnsafe; java.util.List.of() }") :: Nil)
    assertSingleError(reporter.infos.toList.filter(_.severity == reporter.ERROR).map(_.msg), "class Unsafe in package misc cannot be accessed")
  }

  @Test def macroFromModulePath(): Unit = {
    val macroOut = fileFactory.tempDir()
    val macroLib = fileFactory("mac/M.scala",
      """package mac
        |import scala.language.experimental.macros
        |import scala.reflect.macros.blackbox.Context
        |object M {
        |  def m: Int = macro impl
        |  def impl(c: Context): c.Expr[Int] = c.universe.reify(42)
        |}
        |""".stripMargin)
    // From the unnamed module, modules on the module path are only resolved if named in --add-modules (JEP 261).
    assertNoErrors(compile(macroLib :: Nil, macroOut, extraArgs = List("-usejavacp", "--add-modules:scala.library")))
    val macroJar = createAutomaticModuleJar(fileFactory.tempDir().resolve("mac.jar"), "mac", contentsOf = Some(macroOut))
    // The macro class loader is built from the class path URLs, which must include the module path.
    val urls = newGlobal(fileFactory.tempDir(), List(macroJar)).classPath.asURLs
    assertTrue(urls.toString, urls.contains(macroJar.toUri.toURL))
    val client = fileFactory("client/Client.scala", "package client; class Client { def x = mac.M.m }")
    assertNoErrors(compile(client :: Nil, fileFactory.tempDir(), List(macroJar), List("-usejavacp", "--add-modules:scala.library,mac")))
  }

  @Test def separateCompilationEndToEnd(): Unit = {
    // Module `a`, compiled by scalac, including its module-info.java.
    val aOut = fileFactory.tempDir()
    val aSources = List(
      fileFactory("a/api/Api.scala", "package a.api; class Api { def hello: String = a.impl.Impl.greeting }"),
      fileFactory("a/impl/Impl.scala", "package a.impl; object Impl { def greeting = \"hello from a\" }"),
      fileFactory("a/spi/Greeter.scala", "package a.spi; trait Greeter { def greet: String }"),
      fileFactory("a/impl/DefaultGreeter.scala", "package a.impl; class DefaultGreeter extends a.spi.Greeter { def greet = \"greetings from a\" }"),
      fileFactory("a/module-info.java",
        """import a.spi.Greeter;
          |module a {
          |  requires transitive scala.library;
          |  requires static java.sql;
          |  exports a.api;
          |  exports a.spi;
          |  opens a.impl to b;
          |  uses Greeter;
          |  provides Greeter with a.impl.DefaultGreeter;
          |}
          |""".stripMargin))
    assertNoErrors(compile(aSources, aOut))

    val descriptor = java.lang.module.ModuleFinder.of(aOut).find("a").get.descriptor
    assertEquals(
      """module { name: a, [mandated java.base, static java.sql, transitive scala.library], uses: [a.spi.Greeter], exports: [a.api, a.spi], opens: [a.impl to [b]], provides: [a.spi.Greeter with [a.impl.DefaultGreeter]] }""",
      canonical(descriptor))

    // Module `b`, compiled by scalac against `a` on the module path. It reads scala.library through `requires transitive`.
    val bOut = fileFactory.tempDir()
    val bMain = fileFactory("b/main/Main.scala",
      """package b.main
        |object Main {
        |  def main(args: Array[String]): Unit = {
        |    println(new a.api.Api().hello)
        |    println(java.util.ServiceLoader.load(classOf[a.spi.Greeter]).findFirst.get.greet)
        |  }
        |}
        |""".stripMargin)
    val bModuleInfo = fileFactory("b/module-info.java", "module b { requires a; uses a.spi.Greeter; }")
    assertNoErrors(compile(bMain :: bModuleInfo :: Nil, bOut, List(aOut)))
    val bInternal = fileFactory("b/bad/Bad.scala", "package b.bad; class Bad { a.impl.Impl.greeting }")
    assertSingleError(compile(bInternal :: bModuleInfo :: Nil, fileFactory.tempDir(), List(aOut)), "object Impl in package impl cannot be accessed")

    // A Java module, compiled by javac against `a`.
    val javacModulePath = List(scalaLibraryModule, aOut).mkString(File.pathSeparator)
    val javacOptions = List("--module-path", javacModulePath, "--patch-module", s"scala.library=$libraryClasses")
    val cInfo = fileFactory("c/module-info.java", "module c { requires a; }")
    val cGood = fileFactory("c/c/C.java", "package c; public class C { public static String hello() { return new a.api.Api().hello(); } }")
    assertEquals("", javac(cInfo :: cGood :: Nil, fileFactory.tempDir(), javacOptions))
    val cBad = fileFactory("c/c/CBad.java", "package c; public class CBad { Object o = a.impl.Impl.greeting(); }")
    val javacErrors = javac(cInfo :: cBad :: Nil, fileFactory.tempDir(), javacOptions)
    assertTrue(javacErrors, javacErrors.contains("package a.impl is declared in module a, which does not export it"))

    // scalac against a module compiled by javac.
    val dOut = fileFactory.tempDir()
    val dSources = List(
      fileFactory("d/module-info.java", "module d { exports d.api; }"),
      fileFactory("d/d/api/D.java", "package d.api; public class D { public static String hello() { return \"hello from d\"; } }"),
      fileFactory("d/d/internal/Hidden.java", "package d.internal; public class Hidden { }"))
    assertEquals("", javac(dSources, dOut, Nil))
    val eInfo = fileFactory("e/module-info.java", "module e { requires d; requires scala.library; }")
    assertNoErrors(compile(fileFactory("e/E.scala", "package e; class E { d.api.D.hello() }") :: eInfo :: Nil, fileFactory.tempDir(), List(dOut)))
    assertSingleError(compile(fileFactory("e/EBad.scala", "package e; class EBad { new d.internal.Hidden }") :: eInfo :: Nil, fileFactory.tempDir(), List(dOut)),
      "class Hidden in package internal cannot be accessed")

    // Finally, run `b` on the module path.
    assertEquals("hello from a\ngreetings from a", runOnModulePath(List(aOut, bOut), "b/b.main.Main"))
  }

  /** Runs `main` (`module/class`) in a new JVM with `modules` and the scala library on the module path. */
  private def runOnModulePath(modules: List[Path], main: String): String = {
    val javaExe = Paths.get(sys.props("java.home"), "bin", "java").toString
    val modulePath = (scalaLibraryModule :: modules).mkString(File.pathSeparator)
    val process = new ProcessBuilder(javaExe, "--module-path", modulePath, "--patch-module", s"scala.library=$libraryClasses", "-m", main)
      .redirectErrorStream(true).start()
    val output = new String(process.getInputStream.readAllBytes()).trim.replace("\r\n", "\n")
    assertEquals(output, 0, process.waitFor())
    output
  }

  /** `ModuleDescriptor.toString`, with the set-valued components sorted. */
  private def canonical(d: java.lang.module.ModuleDescriptor): String = {
    import java.lang.module.ModuleDescriptor._
    def mods(ms: java.util.Set[_ <: AnyRef]) = ms.asScala.map(_.toString.toLowerCase).toList.sorted.map(_ + " ").mkString
    def tos(ts: java.util.Set[String]) = if (ts.isEmpty) "" else ts.asScala.toList.sorted.mkString(" to [", ", ", "]")
    val requires = d.requires.asScala.toList.map((r: Requires) => mods(r.modifiers) + r.name).sorted
    val exports = d.exports.asScala.toList.map((e: Exports) => e.source + tos(e.targets)).sorted
    val opens = d.opens.asScala.toList.map((o: Opens) => o.source + tos(o.targets)).sorted
    val provides = d.provides.asScala.toList.map((p: Provides) => p.service + p.providers.asScala.sorted.mkString(" with [", ", ", "]")).sorted
    s"module { name: ${d.name}, ${requires.mkString("[", ", ", "]")}, uses: ${d.uses.asScala.toList.sorted.mkString("[", ", ", "]")}, " +
      s"exports: ${exports.mkString("[", ", ", "]")}, opens: ${opens.mkString("[", ", ", "]")}, provides: ${provides.mkString("[", ", ", "]")} }"
  }

  /** Compiles Java sources with javac, returning the diagnostics. */
  private def javac(sources: List[SourceFile], outputDir: Path, options: List[String]): String = {
    val compiler = javax.tools.ToolProvider.getSystemJavaCompiler
    val out = new java.io.StringWriter
    val fileManager = compiler.getStandardFileManager(null, null, null)
    try {
      val units = fileManager.getJavaFileObjects(sources.map(_.file.file): _*)
      compiler.getTask(out, fileManager, null, ("-d" :: outputDir.toString :: options).asJava, null, units).call()
    } finally fileManager.close()
    out.toString.trim
  }

  @Test def invalidModuleDeclarations(): Unit = {
    val code = fileFactory("p1/C.scala", "package p1; class C")
    def errors(decl: String) = compile(code :: fileFactory("module-info.java", decl) :: Nil, fileFactory.tempDir())
    assertSingleError(errors("module p1 { requires scala.library; requires scala.library; }"), "Dependence upon scala.library already declared")
    assertSingleError(errors("module p1 { requires scala.library; exports p1; exports p1; }"), "Exported package p1 already declared")
    assertSingleError(errors("module p1 { requires scala.library; uses p1.Missing; }"), "cannot find symbol")
  }

  // Module `a` exports `a.api` but not `a.impl`. Some of `a.api` leaks types from `a.impl`, in ways Scala allows.
  private lazy val moduleA: Path = {
    val out = fileFactory.tempDir()
    val sources = List(
      fileFactory("a/impl/Hidden.scala",
        """package a.impl
          |class Hidden { def m = 1 }
          |class HiddenBase { def inherited = 2; val field = 3 }
          |object HiddenBase { implicit val ord: Ordering[a.api.Pub] = Ordering.by(_ => 0) }
          |object HiddenImplicits { implicit val hiddenInt: Int = 42 }
          |""".stripMargin),
      fileFactory("a/impl/package.scala", "package a; package object impl { def hiddenPkgObj = 1 }"),
      fileFactory("a/api/Api.scala",
        """package a.api
          |class Pub extends a.impl.HiddenBase
          |trait Tag { def tag = 4 }
          |class Tagged1 extends a.impl.HiddenBase with Tag
          |class Tagged2 extends a.impl.HiddenBase with Tag
          |object Api {
          |  type Alias = a.impl.Hidden
          |  type PubAlias = Pub
          |  def hidden: a.impl.Hidden = new a.impl.Hidden
          |  @inline final def inlined: Int = new a.impl.Hidden().m
          |  @inline final def inlinedPublic: Int = new Pub().inherited
          |}
          |""".stripMargin),
      fileFactory("a/api/package.scala", "package a; package object api { def fromPkgObj = 1 }"),
      fileFactory("a/module-info.java", "module a { requires transitive scala.library; exports a.api; }"))
    assertNoErrors(compile(sources, out))
    // A Java class in the unexported package, compiled by javac into the same exploded module.
    val jHidden = fileFactory("a/impl/JHidden.java", "package a.impl; public class JHidden { public static int S = 1; public static int s() { return 1; } }")
    assertEquals("", javac(jHidden :: Nil, out, List("--patch-module", s"a=$out", "--module-path", List(scalaLibraryModule, out).mkString(File.pathSeparator), "--patch-module", s"scala.library=$libraryClasses")))
    out
  }

  private def compileClientOfA(code: String, extraArgs: List[String] = Nil, out: Path = fileFactory.tempDir()): List[String] = {
    val moduleInfo = fileFactory("b/module-info.java", "module b { requires a; }")
    compile(fileFactory("b/B.scala", s"package b\n$code") :: moduleInfo :: Nil, out, List(moduleA), extraArgs)
  }

  @Test def inheritedPublicMemberThroughExportedClass(): Unit = {
    // JLS 6.6.1: access to a member goes through the qualifying type, here the exported a.api.Pub.
    val out = fileFactory.tempDir()
    assertNoErrors(compileClientOfA("object B { def main(args: Array[String]): Unit = println(new a.api.Pub().inherited + new a.api.Pub().field) }", out = out))
    // The member references in b use the exported a.api.Pub as their class, so they also link at run time.
    assertEquals("5", runOnModulePath(List(moduleA, out), "b/b.B"))
  }

  @Test def memberOfInaccessibleQualifyingType(): Unit = {
    assertNoErrors(compileClientOfA("class B { a.api.Api.hidden }"))
    assertSingleError(compileClientOfA("class B { a.api.Api.hidden.m }"), "method m in class Hidden cannot be accessed")
  }

  @Test def memberOfCompoundQualifyingType(): Unit = {
    // The least upper bound of Tagged1 and Tagged2 is `a.impl.HiddenBase with a.api.Tag`, which erases to HiddenBase.
    val tagged = "List(new a.api.Tagged1, new a.api.Tagged2).head"
    compileClientOfA(s"class B { $tagged.inherited }") match {
      case msg :: Nil => assertEquals(
        """package a.impl is declared in module a, which does not export it
          |Use --add-exports a/a.impl=b to export it anyway""".stripMargin,
        msg.linesIterator.drop(1).mkString("\n"))
      case msgs => throw new AssertionError(msgs.mkString("\n"))
    }
    // `tag` is not a member of HiddenBase, so the reference in bytecode names the exported a.api.Tag.
    val out = fileFactory.tempDir()
    assertNoErrors(compileClientOfA(s"object B { def main(args: Array[String]): Unit = println($tagged.tag) }", out = out))
    assertEquals("4", runOnModulePath(List(moduleA, out), "b/b.B"))
    assertNoErrors(compileClientOfA("class B { def f(x: a.api.Pub with a.api.Tag) = x.inherited + x.tag }"))
  }

  @Test def typeAliasToUnexportedClass(): Unit = {
    assertSingleError(compileClientOfA("class B { new a.api.Api.Alias }"), "type Alias in object Api cannot be accessed")
    assertSingleError(compileClientOfA("class B { val x: a.api.Api.Alias = null }"), "type Alias in object Api cannot be accessed")
    assertNoErrors(compileClientOfA("class B { new a.api.Api.PubAlias }"))
  }

  @Test def packageObjectMembers(): Unit = {
    assertNoErrors(compileClientOfA("class B { a.api.fromPkgObj }"))
    assertSingleError(compileClientOfA("class B { a.impl.hiddenPkgObj }"), "package object impl in package impl cannot be accessed")
  }

  @Test def implicitsFromUnexportedPackage(): Unit = {
    // HiddenBase's companion is in the implicit scope of Ordering[Pub], but is not accessible from b.
    assertSingleError(compileClientOfA("class B { implicitly[Ordering[a.api.Pub]] }"), "could not find implicit value for parameter e: Ordering[a.api.Pub]")
    compileClientOfA("import a.impl.HiddenImplicits._\nclass B { implicitly[Int] }") match {
      case List(importError, implicitError) =>
        assertTrue(importError, importError.contains("object HiddenImplicits in package impl cannot be accessed"))
        assertTrue(implicitError, implicitError.contains("could not find implicit value for parameter e: Int"))
      case errors => throw new AssertionError(errors.mkString("\n"))
    }
  }

  @Test def javaStaticsInUnexportedPackage(): Unit = {
    assertSingleError(compileClientOfA("class B { a.impl.JHidden.s() }"), "class JHidden in package impl cannot be accessed")
    assertSingleError(compileClientOfA("class B { a.impl.JHidden.S }"), "class JHidden in package impl cannot be accessed")
  }

  @Test def inlinerRespectsModuleBoundaries(): Unit = {
    val out = fileFactory.tempDir()
    assertNoErrors(compileClientOfA("class B { def x = a.api.Api.inlined; def y = a.api.Api.inlinedPublic }", List("-opt:inline:**"), out))
    val bytes = new String(Files.readAllBytes(out.resolve("b/B.class")), "ISO-8859-1")
    // Inlining `inlined` would copy `new a.impl.Hidden` into module b, which fails at run time with IllegalAccessError.
    assertTrue("a/impl/Hidden referenced from b.B", !bytes.contains("a/impl/Hidden"))
    // `inlinedPublic` only refers to the exported a.api.Pub, so it is inlined.
    assertTrue("a/api/Pub not referenced from b.B", bytes.contains("a/api/Pub"))
  }

  @Test def moduleOptionSyntax(): Unit = {
    val settings = new Settings(msg => throw new IllegalArgumentException(msg))
    val (ok, residual) = settings.processArguments(List(
      "--add-exports", "m/p=a,b", "--add-exports:m/q=c,d", "--add-exports=m/r=e",
      "--add-modules", "x,y", "--add-modules=z", "-p", "/mp", "--patch-module", "m=/one:/two", "Source.scala"), processAll = true)
    assertTrue(ok)
    assertEquals(List("Source.scala"), residual)
    assertEquals(List("m/p=a,b", "m/q=c,d", "m/r=e"), settings.addExports.value)
    assertEquals(List("x", "y", "z"), jpms.JpmsSettings.addModules(settings))
    assertEquals("/mp", settings.modulePath.value)
    assertEquals(Map("m" -> List("/one", "/two")), jpms.JpmsSettings.patches(settings))
  }

  @Test def moduleOptionsRequireYjpms(): Unit = {
    val settings = new Settings(msg => throw new IllegalArgumentException(msg))
    settings.processArguments(List("--add-modules", "java.sql", "-d", fileFactory.tempDir().toString, "-usejavacp"), processAll = true)
    val reporter = new StoreReporter(settings)
    val global = new Global(settings, reporter)
    new global.Run().compileSources(fileFactory("class C") :: Nil)
    assertSingleError(reporter.infos.toList.map(_.msg), "--add-modules requires -Yjpms")
  }

  @Test def accessDiagnostics(): Unit = {
    def errorFor(code: String, extraArgs: List[String] = Nil, moduleInfo: Option[String] = None, classPath: Option[Path] = None): String = {
      val sources = fileFactory("p1/C.scala", s"package p1; class C { $code }") :: moduleInfo.map(fileFactory("module-info.java", _)).toList
      compile(sources, fileFactory.tempDir(), extraArgs = extraArgs ++ classPath.toList.flatMap(cp => List("-classpath", cp.toString))) match {
        case msg :: Nil => msg.linesIterator.drop(1).mkString("\n")
        case msgs       => throw new AssertionError(msgs.mkString("\n"))
      }
    }
    // Qualified export (java.base exports jdk.internal.misc to some JDK modules only)
    assertEquals(
      """package jdk.internal.misc is declared in module java.base, which does not export it to the unnamed module
        |Use --add-exports java.base/jdk.internal.misc=ALL-UNNAMED to export it anyway""".stripMargin,
      errorFor("jdk.internal.misc.Unsafe.getUnsafe"))
    // Not exported at all
    compileClientOfA("class B { new a.impl.Hidden }") match {
      case msg :: Nil => assertEquals(
        """package a.impl is declared in module a, which does not export it
          |Use --add-exports a/a.impl=b to export it anyway""".stripMargin,
        msg.linesIterator.drop(1).mkString("\n"))
      case msgs => throw new AssertionError(msgs.mkString("\n"))
    }
    assertEquals(
      """package jdk.incubator.vector is declared in module jdk.incubator.vector, which is not in the module graph
        |Use --add-modules jdk.incubator.vector to resolve it""".stripMargin,
      errorFor("jdk.incubator.vector.IntVector.SPECIES_64"))
    assertEquals(
      """package java.sql is declared in module java.sql, but module p1 does not read it
        |Add `requires java.sql;` to the declaration of module p1, or use --add-reads p1=java.sql""".stripMargin,
      errorFor("java.sql.Types.ARRAY", extraArgs = List("--add-modules", "java.sql"), moduleInfo = Some("module p1 { requires scala.library; }")))
    val libOut = fileFactory.tempDir()
    assertNoErrors(compile(fileFactory("lib/L.scala", "package lib; class L") :: Nil, libOut))
    assertEquals(
      """package lib is declared in the unnamed module, but module p1 does not read it
        |Use --add-reads p1=ALL-UNNAMED""".stripMargin,
      errorFor("new lib.L", moduleInfo = Some("module p1 { requires scala.library; }"), classPath = Some(libOut)))
  }

  @Test def namedModuleMustReadScalaLibrary(): Unit = {
    // A case class has Product as a parent, which nothing in the source refers to.
    val code = fileFactory("p1/C.scala", "package p1; case class C(x: Int)")
    assertSingleError(compile(code :: fileFactory("module-info.java", "module p1 { }") :: Nil, fileFactory.tempDir()),
      "module p1 does not read the Scala library, which its Scala sources depend on\nAdd `requires scala.library;` to the declaration of module p1")
    assertNoErrors(compile(code :: fileFactory("module-info.java", "module p1 { requires scala.library; }") :: Nil, fileFactory.tempDir()))
    // With the library on the class path, a named module cannot read it.
    val settings = new Settings(msg => throw new IllegalArgumentException(msg))
    settings.processArguments(List("-Yjpms", "-usejavacp", "-d", fileFactory.tempDir().toString), processAll = true)
    val reporter = new StoreReporter(settings)
    val global = new Global(settings, reporter)
    new global.Run().compileSources(code :: fileFactory("module-info.java", "module p1 { }") :: Nil)
    assertSingleError(reporter.infos.toList.map(_.msg), "The Scala library is on the class path, in the unnamed module")
  }

  @Test def releaseUsesThatReleasesModules(): Unit = {
    // jdk.scripting.nashorn is in Java SE 11, and is a default root module there. It was removed in 15.
    val nashorn = fileFactory("p1/C.scala", "package p1; class C { def f = jdk.nashorn.api.scripting.ScriptUtils.parse(\"1\", \"\", false) }")
    assertNoErrors(compile(nashorn :: Nil, fileFactory.tempDir(), extraArgs = List("--release", "11")))
    // ct.sym only describes the API, so internal packages are not even observable, as with javac --release
    assertSingleError(compile(fileFactory("class D { jdk.internal.misc.Unsafe.getUnsafe }") :: Nil, fileFactory.tempDir(), extraArgs = List("--release", "11")),
      "is not a member of package jdk")
    // java.sql is not required by java.base; in Java SE 11 it is still a default root module for the unnamed module
    assertNoErrors(compile(fileFactory("class E { def c: java.sql.Connection = null }") :: Nil, fileFactory.tempDir(), extraArgs = List("--release", "11")))
    val settingsErrors = collection.mutable.ListBuffer[String]()
    val settings = new Settings(settingsErrors += _)
    settings.processArguments(List("-Yjpms", "--release", "8", "-d", fileFactory.tempDir().toString), processAll = true)
    new Global(settings, new StoreReporter(settings)).classPath
    assertEquals(List("-release 8 cannot be used with -Yjpms: Java SE 8 has no module system"), settingsErrors.toList)
  }

  @Test def systemOption(): Unit = {
    val code = fileFactory("class C { def c: java.sql.Connection = null; jdk.internal.misc.Unsafe.getUnsafe }")
    assertSingleError(compile(code :: Nil, fileFactory.tempDir(), extraArgs = List("-system", sys.props("java.home"))),
      "package jdk.internal.misc is declared in module java.base, which does not export it to the unnamed module")
  }

  @Test def incrementalCompilationSeesEarlierClassesInSameModule(): Unit = {
    // As Zinc does: the second compilation only has the changed source, with the output directory on the class path,
    // and module-info.java is not recompiled. The classes from the first compilation are part of module p1.
    val out = fileFactory.tempDir()
    val impl = fileFactory("p1/internal/Impl.scala", "package p1.internal; object Impl { def x = 42 }")
    val api = fileFactory("p1/api/Api.scala", "package p1.api; class Api { def x = p1.internal.Impl.x }")
    val moduleInfo = fileFactory("module-info.java", "module p1 { requires scala.library; exports p1.api; }")
    assertNoErrors(compile(impl :: api :: moduleInfo :: Nil, out))
    assertNoErrors(compile(api :: Nil, out, extraArgs = List("-classpath", out.toString)))
    // ... while sources outside the module still can't see its internals.
    val client = fileFactory("other/Client.scala", "package other; class Client { p1.internal.Impl.x }")
    assertSingleError(compile(client :: Nil, fileFactory.tempDir(), List(out), List("--add-modules:p1")), "object Impl in package internal cannot be accessed")
  }

  @Test def modulePathEntryThatIsNotAModule(): Unit = {
    // No Automatic-Module-Name, and no valid name can be derived from the file name.
    val jar = createAutomaticModuleJar(fileFactory.tempDir().resolve("foo_2.13-1.0.jar"), automaticModuleName = null)
    val errors = collection.mutable.ListBuffer[String]()
    val settings = new Settings(errors += _)
    settings.processArguments(List("-Yjpms", "--module-path", jar.toString, "-d", fileFactory.tempDir().toString), processAll = true)
    val global = new Global(settings, new StoreReporter(settings))
    global.classPath // used to throw FindException
    assertEquals(1, errors.size)
    assertTrue(errors.head, errors.head.contains("Unable to derive module descriptor"))
  }

  @Test def unresolvableModuleGraphIsAnError(): Unit = {
    // Two automatic modules with the same package, both read by the module being compiled.
    def jarWithPackageDup(name: String) = {
      val classes = fileFactory.tempDir()
      Files.createDirectories(classes.resolve("dup"))
      Files.write(classes.resolve(s"dup/$name.class"), Array[Byte](0))
      createAutomaticModuleJar(fileFactory.tempDir().resolve(s"$name.jar"), name, contentsOf = Some(classes))
    }
    val sources = fileFactory("p1/C.scala", "package p1; class C") :: fileFactory("module-info.java", "module m { requires a; }") :: Nil
    val errors = collection.mutable.ListBuffer[String]()
    val settings = new Settings(errors += _)
    val modulePath = List(jarWithPackageDup("a"), jarWithPackageDup("b")).mkString(File.pathSeparator)
    settings.processArguments(List("-Yjpms", "-usejavacp", "--module-path", modulePath, "-d", fileFactory.tempDir().toString), processAll = true)
    // Reported when the module path is read or when the graph of the run is resolved, and not thrown.
    errors ++= compileWith(new Global(settings, new StoreReporter(settings)), sources)
    assertTrue(errors.mkString("\n"), errors.exists(_.contains("package dup")))
  }

  @Test def multiReleaseJarOnModulePath(): Unit = {
    // As javac does, for the class path and the module path alike: -release N sees the entries for N and older.
    val running = Runtime.version().feature()
    val library = List("-usejavacp", "--add-modules:scala.library")
    val base, newer = fileFactory.tempDir()
    assertNoErrors(compile(fileFactory("mr/A.scala", "package mr; class A { def base = 1 }") :: Nil, base, extraArgs = library))
    assertNoErrors(compile(fileFactory("mr/A.scala", "package mr; class A { def newer = 1 }") :: Nil, newer, extraArgs = library))
    val jar = createAutomaticModuleJar(fileFactory.tempDir().resolve("mr.jar"), "mr", contentsOf = Some(base), versions = Map(running -> newer))
    def errors(member: String, release: Int) =
      compile(fileFactory(s"class Client { new mr.A().$member }") :: Nil, fileFactory.tempDir(), List(jar),
        List("-usejavacp", "--add-modules:scala.library,mr", "-release", release.toString))
    assertNoErrors(errors("base", running - 1))
    assertSingleError(errors("newer", running - 1), "value newer is not a member of mr.A")
    assertNoErrors(errors("newer", running))
    assertSingleError(errors("base", running), "value base is not a member of mr.A")
  }

  @Test def clientsOfNamedModule(): Unit = {
    val p1Out = fileFactory.tempDir()
    assertNoErrors(compile(fileFactory(usesIncubator) :: Nil, p1Out, extraArgs = List("--add-modules:jdk.incubator.vector")))
    // scalac does not (yet) emit module-info.class, write it with ASM.
    writeModuleInfo(p1Out, "p1", requires = List("jdk.incubator.vector", "scala.library"), exports = List("p1.api"), packages = List("p1.api", "p1.impl"))

    val clientOut = fileFactory.tempDir()

    // The unnamed module reads all modules, so can access the exported p1.api.
    assertNoErrors(compile(fileFactory("class Client { new p1.api.P1Api }") :: Nil, clientOut, List(p1Out), List("--add-modules:p1")))

    // ... but not the unexported p1.impl
    val clientCode = fileFactory("other/Patched.scala", "package other; class Patched { new p1.api.P1Api; new p1.impl.C }")
    assertSingleError(compile(clientCode :: Nil, clientOut, List(p1Out), List("--add-modules:p1")), "class C in package impl cannot be accessed")

    // We can add the export on the command line
    assertNoErrors(compile(clientCode :: Nil, clientOut, List(p1Out), List("--add-modules:p1", "--add-exports:p1/p1.impl=ALL-UNNAMED")))

    // Or, as for whitebox tests, patch the client sources into module `p1`, giving them access to its internals.
    assertNoErrors(compile(clientCode :: Nil, clientOut, List(p1Out), List("--add-modules:p1", s"--patch-module:p1=${fileFactory.baseDirectory}")))
  }

  private def writeModuleInfo(dir: Path, name: String, requires: List[String], exports: List[String], packages: List[String]): Unit = {
    def internal(pkg: String) = pkg.replace('.', '/')
    val cw = new ClassWriter(0)
    cw.visit(Opcodes.V9, Opcodes.ACC_MODULE, "module-info", null, null, null)
    val mv = cw.visitModule(name, 0, null)
    mv.visitRequire("java.base", Opcodes.ACC_MANDATED, null)
    requires.foreach(mv.visitRequire(_, 0, null))
    exports.foreach(e => mv.visitExport(internal(e), 0))
    packages.foreach(p => mv.visitPackage(internal(p)))
    mv.visitEnd()
    cw.visitEnd()
    Files.write(dir.resolve("module-info.class"), cw.toByteArray)
  }

  private def createAutomaticModuleJar(jar: Path, automaticModuleName: String, contentsOf: Option[Path] = None, versions: Map[Int, Path] = Map.empty): Path = {
    val manifest = new Manifest()
    manifest.getMainAttributes.put(Name.MANIFEST_VERSION, "1.0")
    if (automaticModuleName != null) manifest.getMainAttributes.put(new Name("Automatic-Module-Name"), automaticModuleName)
    if (versions.nonEmpty) manifest.getMainAttributes.put(Name.MULTI_RELEASE, "true")
    val os = new ByteArrayOutputStream()
    manifest.write(os)
    val env = java.util.Collections.singletonMap("create", "true")
    val zipfs = FileSystems.newFileSystem(java.net.URI.create("jar:" + jar.toUri), env)
    try {
      val target = zipfs.getPath("/META-INF/MANIFEST.MF")
      Files.createDirectories(target.getParent)
      Files.write(target, os.toByteArray)
      val contents = contentsOf.map("/" -> _).toList ++ versions.map { case (version, dir) => s"/META-INF/versions/$version/" -> dir }
      for ((prefix, dir) <- contents; file <- Files.walk(dir).iterator.asScala if Files.isRegularFile(file)) {
        val entry = zipfs.getPath(prefix + dir.relativize(file).toString)
        Files.createDirectories(entry.getParent)
        Files.copy(file, entry)
      }
    } finally zipfs.close()
    jar
  }
}
