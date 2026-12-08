package scala.tools.nsc.classpath

import java.io.File
import java.nio.file.Files
import javax.tools.{JavaFileObject, StandardLocation, ToolProvider}

import org.junit.Assert._
import org.junit.Test

import scala.jdk.CollectionConverters._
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
      // Everything that reads the JAR as a module shares one index.
      val first = JarIndexes.leaseModule(registry, jar.toPath, dir)
      val second = JarIndexes.leaseModule(new CloseableRegistry(manager), jar.toPath, dir)
      assertNotNull(first)
      assertSame(first, second)
      // The name javac derives: from the manifest of the library's JAR, or from the name of the JAR packed for this test.
      assertTrue(first.moduleName, first.moduleName == "scala.library" || first.moduleName.startsWith("library"))
    } finally { registry.close(); manager.close() }
  }

  @Test def javacCompilesAgainstTheIndex(): Unit = {
    val jar = libraryJar
    val dir = Files.createTempDirectory("jar-index")
    val out = Files.createTempDirectory("jar-index-out")
    val source = Files.createTempDirectory("jar-index-src").resolve("Hello.java")
    Files.writeString(source, "public class Hello { scala.Option<String> o = scala.Option.apply(null); int n = o.toList().size(); }")
    val compiler = ToolProvider.getSystemJavaCompiler
    val standard = compiler.getStandardFileManager(null, null, null)
    standard.setLocationFromPaths(StandardLocation.CLASS_OUTPUT, java.util.List.of(out))
    val fileManager = new IndexedJavaFileManager(standard, java.util.List.of(jar.toPath), dir, null)
    try {
      val listed = fileManager.list(StandardLocation.CLASS_PATH, "scala", java.util.EnumSet.of(JavaFileObject.Kind.CLASS), false).asScala
      assertTrue(listed.exists(f => fileManager.inferBinaryName(StandardLocation.CLASS_PATH, f) == "scala.Option"))
      val ok = compiler.getTask(null, fileManager, null, java.util.List.of("-proc:none"), null, standard.getJavaFileObjects(source)).call()
      assertTrue(ok)
      assertTrue(Files.exists(out.resolve("Hello.class")))
    } finally fileManager.close()
  }

  /** A JAR with class `p.C`, which has one method of the given name.
   *
   *  @param indexable if false, the JAR has an entry under `META-INF/versions`, so it is left to javac's file manager
   */
  private def jarOfC(method: String, indexable: Boolean, moduleName: String = null): java.nio.file.Path = {
    val work = Files.createTempDirectory("jar-index-c")
    val source = work.resolve("C.java")
    Files.writeString(source, s"package p; public class C { public int $method() { return 1; } }")
    val classes = Files.createDirectory(work.resolve("classes"))
    val compiler = ToolProvider.getSystemJavaCompiler
    val standard = compiler.getStandardFileManager(null, null, null)
    try assertTrue(compiler.getTask(null, standard, null, java.util.List.of("-d", classes.toString), null, standard.getJavaFileObjects(source)).call())
    finally standard.close()
    val jar = work.resolve(s"$method.jar")
    val manifest = new java.util.jar.Manifest()
    manifest.getMainAttributes.put(java.util.jar.Attributes.Name.MANIFEST_VERSION, "1.0")
    if (moduleName != null) manifest.getMainAttributes.put(new java.util.jar.Attributes.Name("Automatic-Module-Name"), moduleName)
    val out = new java.util.jar.JarOutputStream(Files.newOutputStream(jar), manifest)
    try {
      out.putNextEntry(new java.util.zip.ZipEntry("p/C.class"))
      Files.copy(classes.resolve("p/C.class"), out)
      out.closeEntry()
      if (!indexable) {
        out.putNextEntry(new java.util.zip.ZipEntry("META-INF/versions/9/note.txt"))
        out.closeEntry()
      }
    } finally out.close()
    jar
  }

  @Test def classPathOrderIsKeptWhenAnEntryHasNoIndex(): Unit = {
    val unindexed = jarOfC("unindexed", indexable = false)
    val indexed = jarOfC("indexed", indexable = true)
    val compiler = ToolProvider.getSystemJavaCompiler
    def compiles(classPath: List[java.nio.file.Path], method: String): Boolean = {
      val source = Files.createTempDirectory("jar-index-src").resolve("Use.java")
      Files.writeString(source, s"public class Use { int n = new p.C().$method(); }")
      val standard = compiler.getStandardFileManager(null, null, null)
      standard.setLocationFromPaths(StandardLocation.CLASS_OUTPUT, java.util.List.of(Files.createTempDirectory("jar-index-out")))
      val fileManager = new IndexedJavaFileManager(standard, classPath.asJava, Files.createTempDirectory("jar-index"), null)
      try {
        val file = fileManager.getJavaFileForInput(StandardLocation.CLASS_PATH, "p.C", JavaFileObject.Kind.CLASS)
        assertTrue(file.toUri.toString, file.toUri.toString.contains(classPath.head.getFileName.toString))
        compiler.getTask(new java.io.StringWriter, fileManager, null, java.util.List.of("-proc:none"), null, standard.getJavaFileObjects(source)).call()
      } finally fileManager.close()
    }
    assertTrue(compiles(List(unindexed, indexed), "unindexed"))
    assertFalse(compiles(List(unindexed, indexed), "indexed"))
    assertTrue(compiles(List(indexed, unindexed), "indexed"))
    assertFalse(compiles(List(indexed, unindexed), "unindexed"))
  }

  @Test def modulePathIsServedInOrder(): Unit = {
    val unindexed = jarOfC("unindexed", indexable = false, moduleName = "m")
    val indexed = jarOfC("indexed", indexable = true, moduleName = "m")
    val other = jarOfC("other", indexable = true, moduleName = "other")
    val compiler = ToolProvider.getSystemJavaCompiler
    def moduleM(modulePath: List[java.nio.file.Path]): (List[String], String) = {
      val standard = compiler.getStandardFileManager(null, null, null)
      val fileManager = new IndexedJavaFileManager(standard, null, Files.createTempDirectory("jar-index"), null)
      try {
        fileManager.setModulePath(modulePath.asJava)
        val names = fileManager.listLocationsForModules(StandardLocation.MODULE_PATH).asScala.toList.flatMap(_.asScala).map(fileManager.inferModuleName)
        val m = fileManager.getLocationForModule(StandardLocation.MODULE_PATH, "m")
        val c = fileManager.list(m, "p", java.util.EnumSet.of(JavaFileObject.Kind.CLASS), false).asScala.head
        (names, c.toUri.toString)
      } finally fileManager.close()
    }
    val (names1, c1) = moduleM(List(other, indexed, unindexed))
    assertEquals(List("other", "m", "m"), names1)
    assertTrue(c1, c1.contains("indexed.jar") && !c1.contains("unindexed.jar"))
    val (names2, c2) = moduleM(List(unindexed, other, indexed))
    assertEquals(List("m", "other", "m"), names2)
    assertTrue(c2, c2.contains("unindexed.jar"))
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

  /** A JAR with no entries but a manifest whose `Class-Path` is the given value. */
  private def pathingJar(dir: java.nio.file.Path, name: String, classPath: String): java.nio.file.Path = {
    val manifest = new java.util.jar.Manifest()
    manifest.getMainAttributes.put(java.util.jar.Attributes.Name.MANIFEST_VERSION, "1.0")
    manifest.getMainAttributes.put(java.util.jar.Attributes.Name.CLASS_PATH, classPath)
    val jar = dir.resolve(name)
    new java.util.jar.JarOutputStream(Files.newOutputStream(jar), manifest).close()
    jar
  }

  @Test def theClassPathOfAManifestIsFollowed(): Unit = {
    val listed = jarOfC("listed", indexable = true)
    val nested = jarOfC("nested", indexable = true)
    val later = jarOfC("later", indexable = true)
    val dir = Files.createTempDirectory("jar-index-pathing")
    Files.createDirectory(dir.resolve("lib"))
    Files.copy(listed, dir.resolve("lib/listed.jar"))
    // A relative entry, one that is missing, and a `file:` URL of a JAR that lists another and the first one again.
    val inner = pathingJar(dir, "inner.jar", s"${nested.toUri} lib/listed.jar")
    val pathing = pathingJar(dir, "pathing.jar", s"lib/listed.jar missing.jar ${inner.toUri}")
    val compiler = ToolProvider.getSystemJavaCompiler
    def compiles(classPath: List[java.nio.file.Path], method: String, indexed: Boolean): Boolean = {
      val source = Files.createTempDirectory("jar-index-src").resolve("Use.java")
      Files.writeString(source, s"public class Use { int n = new p.C().$method(); }")
      val standard = compiler.getStandardFileManager(null, null, null)
      standard.setLocationFromPaths(StandardLocation.CLASS_OUTPUT, java.util.List.of(Files.createTempDirectory("jar-index-out")))
      val fileManager =
        if (indexed) new IndexedJavaFileManager(standard, classPath.asJava, Files.createTempDirectory("jar-index"), null)
        else { standard.setLocationFromPaths(StandardLocation.CLASS_PATH, classPath.asJava); standard }
      try compiler.getTask(new java.io.StringWriter, fileManager, null, java.util.List.of("-proc:none"), null, standard.getJavaFileObjects(source)).call()
      finally fileManager.close()
    }
    // With an index as without one: the entries of a manifest come right after its JAR, in order.
    for (indexed <- List(false, true)) {
      assertTrue(s"indexed=$indexed", compiles(List(pathing), "listed", indexed))
      assertFalse(s"indexed=$indexed", compiles(List(pathing), "nested", indexed))
      assertTrue(s"indexed=$indexed", compiles(List(inner), "nested", indexed))
      assertTrue(s"indexed=$indexed", compiles(List(pathing, later), "listed", indexed))
      assertTrue(s"indexed=$indexed", compiles(List(later, pathing), "later", indexed))
    }
    val index = JarIndex.open(pathing, Files.createTempDirectory("jar-index"), false)
    try assertEquals(List(dir.resolve("lib/listed.jar"), dir.resolve("missing.jar"), inner), index.classPath.asScala.toList)
    finally index.close()
  }
}
