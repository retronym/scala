package scala.tools.nsc.classpath

import java.io.File
import java.nio.file.Files

import org.junit.Assert._
import org.junit.Test

import scala.tools.nsc.{CloseableRegistry, Settings}
import scala.tools.nsc.util.ClassPath

class JarIndexClassPathTest {
  private def libraryJar: File = {
    val url = classOf[Option[_]].getProtectionDomain.getCodeSource.getLocation
    val file = new File(url.toURI)
    if (file.isFile) file
    else {
      // The build's tests run from class directories: pack one into a JAR.
      val jar = Files.createTempFile("library", ".jar").toFile
      val out = new java.util.jar.JarOutputStream(new java.io.FileOutputStream(jar))
      val root = file.toPath
      try Files.walk(root).filter(Files.isRegularFile(_)).forEach { p =>
        out.putNextEntry(new java.util.zip.ZipEntry(root.relativize(p).toString.replace(File.separatorChar, '/')))
        Files.copy(p, out)
        out.closeEntry()
      } finally out.close()
      jar
    }
  }

  private def allPackages(cp: ClassPath): List[String] = {
    def loop(pkg: String): List[String] = pkg :: cp.packages(PackageName(pkg)).toList.flatMap(p => loop(p.name))
    loop(ClassPath.RootPackage).sorted
  }

  @Test def sameClassesAsTheZipArchive(): Unit = {
    val jar = libraryJar
    val dir = Files.createTempDirectory("jar-index")
    val registry = new CloseableRegistry
    try {
      def classPath(index: Boolean): ClassPath = {
        val settings = new Settings
        if (index) settings.YjarIndex.value = dir.toString
        ZipAndJarClassPathFactory.create(scala.reflect.io.AbstractFile.getFile(jar), settings, registry)
      }
      val plain = classPath(index = false)
      val indexed = classPath(index = true)
      assertTrue(indexed.toString, indexed.isInstanceOf[JarIndexClassPath])
      // A second compiler reads the index that the first one wrote.
      assertTrue(Files.list(dir).count() == 1)
      val packages = allPackages(plain)
      assertTrue(packages.contains("scala.collection.immutable"))
      assertEquals(packages, allPackages(indexed))
      for (pkg <- packages) {
        val expected = plain.classes(PackageName(pkg)).map(_.fileName).sorted
        assertEquals(pkg, expected, indexed.classes(PackageName(pkg)).map(_.fileName).sorted)
      }
      val expected = plain.findClassFile("scala.Option").get
      val actual = indexed.findClassFile("scala.Option").get
      assertArrayEquals(expected.toByteArray, actual.toByteArray)
      assertEquals(expected.sizeOption, actual.sizeOption)
      assertEquals(Seq(jar.getPath), indexed.asClassPathStrings)
    } finally registry.close()
  }

  @Test def theCacheManagerSuppliesTheDirectory(): Unit = {
    val jar = libraryJar
    val dir = Files.createTempDirectory("jar-index")
    val manager = new scala.tools.nsc.DefaultCacheManager(-1) {
      override def jarIndexDirectory: Option[java.nio.file.Path] = Some(dir)
    }
    val registry = new CloseableRegistry(manager)
    try {
      val classPath = ZipAndJarClassPathFactory.create(scala.reflect.io.AbstractFile.getFile(jar), new Settings, registry)
      assertTrue(classPath.toString, classPath.isInstanceOf[JarIndexClassPath])
      assertTrue(Files.list(dir).count() == 1)
    } finally { registry.close(); manager.close() }
  }

  @Test def lookupByNameAgreesWithListing(): Unit = {
    val jar = Files.createTempFile("names", ".jar")
    val out = new java.util.jar.JarOutputStream(Files.newOutputStream(jar))
    try List("p/A.class", "p/\u00dcn\u00ef.class", "p/B.class", "p/B.tasty", "p/notes.txt", "q/C.class").foreach { name =>
      out.putNextEntry(new java.util.zip.ZipEntry(name))
      out.closeEntry()
    } finally out.close()
    val dir = Files.createTempDirectory("jar-index")
    val index = JarIndex.open(jar, dir, false)
    val cp = new JarIndexClassPath(index, jar.toFile)
    try {
      val p = index.packageIndex("p")
      for (name <- List("A.class", "\u00dcn\u00ef.class", "B.tasty", "notes.txt")) {
        val e = index.findEntry(p, name)
        assertTrue(name, e >= 0)
        assertEquals(name, index.fileName(e))
      }
      // The index has the name of a class without `.class`, as a String and as bytes.
      val a = index.findClass(p, "p.A", 2, 3)
      assertEquals(index.findEntry(p, "A.class"), a)
      assertEquals("A", index.entryName(a))
      val bytes = new Array[Byte](index.entryNameLength(a))
      index.entryNameBytes(a, bytes, 0)
      assertEquals("A", new String(bytes, java.nio.charset.StandardCharsets.UTF_8))
      assertEquals(-1, index.findEntry(p, "C.class"))
      assertEquals(-1, index.findEntry(p, "A.clas"))
      assertEquals(-1, index.findEntry(p, "A.classes"))
      assertEquals(-1, index.findEntry(p, "A"))
      assertEquals(-1, index.findEntry(p, "notes.class"))
      // Where a class file has a TASTy file beside it, the listing has the TASTy file.
      assertEquals(List("A.class", "B.tasty", "\u00dcn\u00ef.class"), cp.classes(PackageName("p")).map(_.fileName).toList.sorted)
      assertTrue(cp.findClassFile("p.A").isDefined)
      assertTrue(cp.findClassFile("p.\u00dcn\u00ef").isDefined)
      assertTrue(cp.findClassFile("p.B").isDefined)
      assertTrue(cp.findClassFile("p.C").isEmpty)
      assertEquals("q/C.class", cp.findClassFile("q.C").get.path.replace(java.io.File.separatorChar, '/').split("!?/").takeRight(2).mkString("/"))
    } finally cp.close()
  }

  private def jarOf(names: String*): java.nio.file.Path = {
    val jar = Files.createTempFile("packed", ".jar")
    val out = new java.util.jar.JarOutputStream(Files.newOutputStream(jar))
    try names.foreach { name => out.putNextEntry(new java.util.zip.ZipEntry(name)); out.closeEntry() } finally out.close()
    jar
  }

  /** An aggregate of many indexed JARs asks a package of the JARs that have it, and answers as one that asks them all. */
  @Test def anAggregateAsksTheJarsThatHaveAPackage(): Unit = {
    val indexes = Files.createTempDirectory("jar-index")
    // `Aa` and `BB` have the same hash.
    val jars = (0 until 20).map(i => jarOf(s"p/C$i.class", "shared/S.class", s"only$i/q/D.class", "shared/deep/T.class", if (i == 3) "Aa/X.class" else if (i == 5) "BB/Y.class" else s"e$i/E.class"))
    // An entry that does not know its packages, in the middle of the class path.
    val classes = Files.createTempDirectory("classes")
    for (name <- List("shared/S.class", "shared/U.class", "dir/E.class")) {
      Files.createDirectories(classes.resolve(name).getParent)
      Files.write(classes.resolve(name), Array[Byte]())
    }
    val registry = new CloseableRegistry
    try {
      def aggregate(index: Boolean): ClassPath = {
        val settings = new Settings
        if (index) settings.YjarIndex.value = indexes.toString
        val entries = jars.map(jar => ZipAndJarClassPathFactory.create(scala.reflect.io.AbstractFile.getFile(jar.toFile), settings, registry))
        assertEquals(index, entries.forall(_.isInstanceOf[JarIndexClassPath]))
        val (before, after) = entries.splitAt(10)
        AggregateClassPath(before ++ List(DirectoryClassPath(classes.toFile)) ++ after)
      }
      val plain = aggregate(index = false)
      val indexed = aggregate(index = true)
      val packages = allPackages(plain)
      assertTrue(packages.toString, List("p", "shared.deep", "only7.q", "dir").forall(packages.contains))
      assertEquals(packages, allPackages(indexed))
      // The entry a file is of, and its path there.
      def origin(f: scala.reflect.io.AbstractFile) = f.underlyingSource.fold("")(_.path) + "!" + f.path.replace(File.separatorChar, '/')
      def where(cp: ClassPath, name: String) = cp.findClassFile(name).map(origin)
      for (pkg <- packages) {
        val name = PackageName(pkg)
        assertEquals(pkg, plain.hasPackage(name), indexed.hasPackage(name))
        // In class path order: the first entry with a class is the one that is read.
        assertEquals(pkg, plain.classes(name).map(e => origin(e.file)), indexed.classes(name).map(e => origin(e.file)))
        assertEquals(pkg, plain.list(name).classesAndSources.map(e => origin(e.binary.get)), indexed.list(name).classesAndSources.map(e => origin(e.binary.get)))
        assertEquals(pkg, plain.list(name).packages.map(_.name).sorted, indexed.list(name).packages.map(_.name).sorted)
      }
      for (name <- List("shared.S", "shared.U", "p.C13", "only19.q.D", "dir.E", "shared.deep.T", "nowhere.X", "p.Missing", "Aa.X", "BB.Y", "BB.X"))
        assertEquals(name, where(plain, name), where(indexed, name))
      assertFalse(indexed.hasPackage(PackageName("nowhere")))
      assertTrue(where(indexed, "shared.S").get, where(indexed, "shared.S").get.startsWith(jars.head.toString))
    } finally registry.close()
  }

  /** One file holds the indexes of a directory: read by a second process, added to, and whole after a writer that was interrupted. */
  @Test def indexesInOnePack(): Unit = {
    val dir = Files.createTempDirectory("jar-index-pack")
    val a = jarOf("p/A.class")
    val b = jarOf("q/B.class", "q/B2.class")
    def classesOf(pack: JarIndexPack, jar: java.nio.file.Path, pkg: String) = {
      val cp = new JarIndexClassPath(pack.index(jar), jar.toFile)
      try cp.classes(PackageName(pkg)).map(_.name).toList.sorted finally cp.close()
    }
    val first = JarIndexPack.open(dir)
    assertEquals(List("A"), classesOf(first, a, "p"))
    assertEquals(List("B", "B2"), classesOf(first, b, "q"))
    val packFile = Files.list(dir).findFirst.get
    assertEquals("one file", 1L, Files.list(dir).count)
    val sizeOfTwo = Files.size(packFile)

    // Another reader finds both, and writes nothing.
    val second = JarIndexPack.open(dir)
    assertEquals(List("A"), classesOf(second, a, "p"))
    assertEquals(List("B", "B2"), classesOf(second, b, "q"))
    assertEquals(sizeOfTwo, Files.size(packFile))

    // A JAR that changes is indexed again, and the first reader sees what the second added.
    Files.delete(a)
    val out = new java.util.jar.JarOutputStream(Files.newOutputStream(a))
    try List("p/A.class", "p/Later.class").foreach { name => out.putNextEntry(new java.util.zip.ZipEntry(name)); out.closeEntry() } finally out.close()
    assertEquals(List("A", "Later"), classesOf(second, a, "p"))
    val sizeOfThree = Files.size(packFile)
    assertTrue(sizeOfThree > sizeOfTwo)
    assertEquals(List("A", "Later"), classesOf(first, a, "p"))
    assertEquals(sizeOfThree, Files.size(packFile))

    // What a writer left when it stopped before its record was whole is written over.
    Files.write(packFile, Array.fill[Byte](100)(0x7f), java.nio.file.StandardOpenOption.APPEND)
    java.nio.file.Files.write(packFile, { val bytes = Files.readAllBytes(packFile); java.util.Arrays.fill(bytes, sizeOfThree.toInt, sizeOfThree.toInt + 4, 0.toByte); bytes })
    val c = jarOf("r/C.class")
    val third = JarIndexPack.open(dir)
    assertEquals(List("C"), classesOf(third, c, "r"))
    val fourth = JarIndexPack.open(dir)
    val sizeOfFour = Files.size(packFile)
    assertEquals(List("C"), classesOf(fourth, c, "r"))
    assertEquals(List("A", "Later"), classesOf(fourth, a, "p"))
    assertEquals(List("B", "B2"), classesOf(fourth, b, "q"))
    assertEquals(sizeOfFour, Files.size(packFile))
  }

  /** A compiler given `-Yjar-index-pack` reads its class path through the pack. */
  @Test def aCompileThroughThePack(): Unit = {
    val dir = Files.createTempDirectory("jar-index-pack")
    val settings = new scala.tools.nsc.Settings(msg => throw new IllegalArgumentException(msg))
    settings.usejavacp.value = true
    settings.YjarIndex.value = dir.toString
    settings.YjarIndexPack.value = true
    settings.outputDirs.setSingleOutput(new scala.reflect.io.VirtualDirectory("out", None))
    val reporter = new scala.tools.nsc.reporters.StoreReporter(settings)
    val global = new scala.tools.nsc.Global(settings, reporter)
    try {
      new global.Run().compileSources(List(new scala.reflect.internal.util.BatchSourceFile("A.scala", "class A { def m = scala.collection.immutable.TreeMap(1 -> org.junit.Assert.fail _) }")))
      assertTrue(reporter.infos.mkString("; "), !reporter.hasErrors)
    } finally global.close()
    assertEquals("one file", 1L, Files.list(dir).count)
  }

  /** A macro is loaded through the indexes of the class path: its own class, a class of another JAR that it uses, and a resource. */
  @Test def macrosAreLoadedThroughTheIndexes(): Unit = for (pack <- List(false, true)) {
    import scala.tools.nsc.{Global, Settings}
    val dir = Files.createTempDirectory("indexed-macros")
    var macroLoaders = List.empty[ClassLoader]
    def compile(name: String, code: String, classPath: List[java.nio.file.Path], indexes: Boolean): java.nio.file.Path = {
      val out = Files.createDirectory(dir.resolve(name))
      val settings = new Settings(msg => throw new IllegalArgumentException(msg))
      settings.usejavacp.value = true
      settings.classpath.value = (classPath.map(_.toString) :+ settings.classpath.value).mkString(java.io.File.pathSeparator)
      settings.outputDirs.setSingleOutput(out.toString)
      if (indexes) { settings.YjarIndex.value = dir.resolve("indexes").toString; settings.YjarIndexPack.value = pack }
      val reporter = new scala.tools.nsc.reporters.StoreReporter(settings)
      val global = new Global(settings, reporter) {
        override def findMacroClassLoader(): ClassLoader = { val loader = super.findMacroClassLoader(); macroLoaders ::= loader; loader }
      }
      try {
        new global.Run().compileSources(List(new scala.reflect.internal.util.BatchSourceFile(name + ".scala", code)))
        assertTrue(reporter.infos.mkString("; "), !reporter.hasErrors)
      } finally global.close()
      out
    }
    def jar(name: String, classes: java.nio.file.Path, resources: Map[String, String] = Map.empty): java.nio.file.Path = {
      val file = dir.resolve(name + ".jar")
      val out = new java.util.jar.JarOutputStream(Files.newOutputStream(file))
      try {
        Files.walk(classes).filter(Files.isRegularFile(_)).forEach { f =>
          out.putNextEntry(new java.util.zip.ZipEntry(classes.relativize(f).toString.replace(java.io.File.separatorChar, '/')))
          out.write(Files.readAllBytes(f))
          out.closeEntry()
        }
        for ((n, content) <- resources) { out.putNextEntry(new java.util.zip.ZipEntry(n)); out.write(content.getBytes); out.closeEntry() }
      } finally out.close()
      file
    }
    val helper = jar("helper", compile("helper",
      """package helper
        |object Helper {
        |  def text: String = {
        |    val in = getClass.getClassLoader.getResourceAsStream("helper/data.txt")
        |    try scala.io.Source.fromInputStream(in).mkString finally in.close()
        |  }
        |}""".stripMargin, Nil, indexes = false), Map("helper/data.txt" -> "from a resource"))
    val macros = jar("macros", compile("macros",
      """package lib
        |import scala.language.experimental.macros
        |import scala.reflect.macros.blackbox.Context
        |object Macros {
        |  def answer: String = macro impl
        |  def impl(c: Context): c.Tree = { import c.universe._; q"${helper.Helper.text}" }
        |}""".stripMargin, List(helper), indexes = false))
    macroLoaders = Nil
    val out = compile("use", "object Use { val x: String = lib.Macros.answer }", List(macros, helper), indexes = true)
    assertTrue(Files.exists(out.resolve("Use.class")))
    assertTrue(macroLoaders.toString, macroLoaders.nonEmpty && macroLoaders.forall(_.isInstanceOf[IndexedClassLoader]))
  }

  @Test def packagesAreFoundByComponent(): Unit = {
    val jar = Files.createTempFile("packages", ".jar")
    val out = new java.util.jar.JarOutputStream(Files.newOutputStream(jar))
    try List("a/b/c/d/e/f/Deep.class", "a/b/x/X.class", "a/bb/Y.class", "\u00fc/\u00e9/Z.class", "Top.class").foreach { name =>
      out.putNextEntry(new java.util.zip.ZipEntry(name))
      out.closeEntry()
    } finally out.close()
    val index = JarIndex.open(jar, Files.createTempDirectory("jar-index"), false)
    val cp = new JarIndexClassPath(index, jar.toFile)
    try {
      val names = List("", "a", "a.b", "a.b.c", "a.b.c.d", "a.b.c.d.e", "a.b.c.d.e.f", "a.b.x", "a.bb", "\u00fc", "\u00fc.\u00e9")
      assertEquals(names.size, index.packageCount)
      for (name <- names) {
        val pkg = index.packageIndex(name)
        assertTrue(name, pkg >= 0)
        assertEquals(name, index.packageName(pkg))
        assertEquals(pkg, index.packageIndex("x." + name + ".y", 2, 2 + name.length))
        if (name.nonEmpty) assertEquals(name, pkg, index.subpackage(index.parent(pkg), name, name.lastIndexOf('.') + 1, name.length))
      }
      for (name <- List("b", "a.", ".a", "a..b", "a.b.", "a.c", "a.b.c.d.e.f.g", "a.bbb", "\u00fc.e")) assertEquals(name, -1, index.packageIndex(name))
      assertEquals(names.sorted, allPackages(cp))
      assertEquals(List("a.b", "a.bb"), cp.packages(PackageName("a")).map(_.name).toList)
      assertTrue(cp.hasPackage(PackageName("a.b.c.d.e.f")))
      assertFalse(cp.hasPackage(PackageName("a.b.c.d.e.g")))
      assertTrue(cp.findClassFile("a.b.c.d.e.f.Deep").isDefined)
      assertTrue(cp.findClassFile("Top").isDefined)
      assertTrue(cp.findClassFile("\u00fc.\u00e9.Z").isDefined)
      assertTrue(cp.findClassFile("a.b.Deep").isEmpty)
    } finally cp.close()
  }

  @Test def aClassWithTastyBesideItIsLeftOut(): Unit = {
    val jar = Files.createTempFile("tasty", ".jar")
    val out = new java.util.jar.JarOutputStream(Files.newOutputStream(jar))
    // `Obj$` is the class of a standalone object, whose TASTy is `Obj.tasty`. `Obj$Inner` has none.
    try List("p/Obj.class", "p/Obj.tasty", "p/Obj$.class", "p/Obj$Inner.class", "p/Obj#.class", "p/Plain.class", "p/Plain$.class",
             "p/Null$.class", "p/Null.tasty", "p/Nothing$.class", "p/Nothing.tasty", "p/$.class", "p/Src.java", "p/Src.class", "p/Obj").foreach { name =>
      out.putNextEntry(new java.util.zip.ZipEntry(name))
      out.closeEntry()
    } finally out.close()
    val index = JarIndex.open(jar, Files.createTempDirectory("jar-index"), false)
    val cp = new JarIndexClassPath(index, jar.toFile)
    val registry = new CloseableRegistry
    try {
      // As in a JAR read without an index, the TASTy file stands for the class.
      val plain = ZipAndJarClassPathFactory.create(scala.reflect.io.AbstractFile.getFile(jar.toFile), new Settings, registry)
      val expected = List("$.class", "Nothing$.class", "Nothing.tasty", "Null$.class", "Null.tasty", "Obj#.class", "Obj$Inner.class", "Obj.tasty", "Plain$.class", "Plain.class", "Src.class")
      assertEquals(expected, plain.classes(PackageName("p")).map(_.fileName).toList.sorted)
      assertEquals(expected, cp.classes(PackageName("p")).map(_.fileName).toList.sorted)
      assertEquals(plain.classes(PackageName("p")).map(_.name).toList.sorted, cp.classes(PackageName("p")).map(_.name).toList.sorted)
      for (name <- List("Obj", "Obj$", "Plain", "Null$", "$", "Missing"))
        assertEquals(name, plain.findClassFile("p." + name).map(_.name), cp.findClassFile("p." + name).map(_.name))
      val p = index.packageIndex("p")
      // Files of one name are told apart by what their names end with.
      assertEquals(List("Obj", "Obj.class", "Obj.tasty"), List("Obj", "Obj.class", "Obj.tasty").map(n => index.fileName(index.findEntry(p, n))))
      assertEquals(List("Src.class", "Src.java"), List("Src.class", "Src.java").map(n => index.fileName(index.findEntry(p, n))))
    } finally { cp.close(); registry.close() }
  }


  private def noDifferences(jar: File): Int = {
    val (differences, compared) = JarIndexDifferential.differences(jar, Files.createTempDirectory("jar-index"), readEvery = 7)
    assertEquals(differences.mkString("\n"), Nil, differences)
    compared
  }

  private def compile(sources: List[(String, String)], args: List[String]): Unit = {
    val dir = Files.createTempDirectory("jar-index-src")
    val files = sources.map { case (name, code) => Files.write(dir.resolve(name), code.getBytes("UTF-8")).toString }
    val settings = new Settings(msg => throw new IllegalArgumentException(msg))
    settings.usejavacp.value = true
    settings.processArguments(args, processAll = true)
    val global = new scala.tools.nsc.Global(settings)
    try {
      new global.Run().compile(files)
      assertFalse(global.reporter.hasErrors)
    } finally global.close()
  }

  @Test def theLibraryThroughItsIndexAndAsAZip(): Unit = assertTrue(noDifferences(libraryJar) > 1000)

  /** The output of the first half of a pipelined build: a JAR of `.sig` files, with no class files. */
  @Test def aPipelinedJar(): Unit = {
    val sigs = Files.createTempFile("pipelined", ".jar")
    Files.delete(sigs)
    val upstream = List(
      "A.scala" -> "package p; class A { def f: Int = 1; class Inner }; object A { val x = \"\" }; trait T { def t = 1 }",
      "B.scala" -> "package p.q; object B { def b(a: p.A): Int = a.f }; case class K(i: Int)",
      "J.java" -> "package p; public class J { public int j() { return 1; } }")
    compile(upstream, List("-Ypickle-write", sigs.toString, "-Ypickle-java", "-Ystop-after:pickler", "-d", Files.createTempDirectory("unused").toString))
    assertTrue(noDifferences(sigs.toFile) >= 5)

    val indexes = Files.createTempDirectory("jar-index")
    val out = Files.createTempDirectory("downstream")
    val downstream = List("C.scala" -> "package r; class C extends p.A with p.T { def c = p.q.B.b(this) + p.q.K(1).i + new p.J().j() + p.A.x.length }")
    // The downstream compiler only type checks: the class files it would link against do not exist yet.
    compile(downstream, List("-classpath", sigs.toString, "-Yjar-index", indexes.toString, "-Ystop-after:refchecks", "-d", out.toString))
    val index = JarIndex.open(sigs, indexes, false)
    try {
      val p = index.packageIndex("p")
      assertEquals(JarIndex.SIG_FILE, index.kind(index.findEntry(p, "A.sig")))
      assertEquals(-1, index.findClass(p, "p.A", 2, 3))
    } finally index.close()
  }

  /** A Scala 3 JAR: a TASTy file for each top-level class, and class files beside them. */
  @Test def aJarOfTastyFiles(): Unit = {
    val jar = Files.createTempFile("tasty", ".jar")
    val out = new java.util.jar.JarOutputStream(Files.newOutputStream(jar))
    try for (pkg <- List("", "a/", "a/b/"); name <- List("C.class", "C.tasty", "C$.class", "O$.class", "O.tasty", "O$package.class", "O$package$.class", "O$package.tasty",
                                                           "C$Inner.class", "T.class", "T.tasty", "J.class", "$.class", "Null$.class", "Null.tasty", "C$$anon$1.class")) {
      out.putNextEntry(new java.util.zip.ZipEntry(pkg + name))
      out.write(name.getBytes)
      out.closeEntry()
    } finally out.close()
    assertTrue(noDifferences(jar.toFile) > 20)
  }

  /** A Java JAR, with sources and resources beside the classes. */
  @Test def aJavaJar(): Unit = {
    val classes = JavacClassPathOracle.javac(
      "p.A" -> "package p; public class A { public static class Nested {} public Object anon() { return new Object() {}; } }",
      "p.q.B" -> "package p.q; public interface B {}",
      "Top" -> "public class Top {}")
    val jar = JavacClassPathOracle.writeJar(Files.createTempFile("java", ".jar"),
      classes ++ Map("p/A.java" -> Array[Byte](1), "p/a.properties" -> Array[Byte](2), "META-INF/services/p.q.B" -> Array[Byte](3), "p/package-info.class" -> Array[Byte](4)), multiRelease = false)
    assertTrue(noDifferences(jar.toFile) >= 5)
  }
}
