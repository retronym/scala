package scala.tools.nsc.classpath

import java.io.{File, FileOutputStream}
import java.nio.file.{Files, Path}
import java.util.jar.{Attributes, JarOutputStream, Manifest}
import java.util.zip.ZipEntry

import org.junit.Assert._
import org.junit.Assume.assumeTrue
import org.junit.{Before, Test}

import scala.reflect.internal.util.BatchSourceFile
import scala.reflect.io.{AbstractFile, VirtualDirectory}
import scala.tools.nsc.reporters.StoreReporter
import scala.tools.nsc.{CacheManager, CloseableRegistry, DefaultCacheManager, DiskFile, Global, Settings}

class ZipFsClassPathTest {
  @Before def needsAZipFileSystemThatReadsWithoutALock(): Unit = assumeTrue(ZipFsClassPath.isSupported)

  private def libraryJar: File = {
    val url = classOf[Option[_]].getProtectionDomain.getCodeSource.getLocation
    val file = new File(url.toURI)
    if (file.isFile) file
    else {
      // The build's tests run from class directories: pack one into a JAR.
      val jar = Files.createTempFile("library", ".jar").toFile
      val out = new JarOutputStream(new FileOutputStream(jar))
      val root = file.toPath
      try Files.walk(root).filter(Files.isRegularFile(_)).forEach { p =>
        out.putNextEntry(new ZipEntry(root.relativize(p).toString.replace(File.separatorChar, '/')))
        Files.copy(p, out)
        out.closeEntry()
      } finally out.close()
      jar
    }
  }

  private def jar(multiRelease: Boolean, entries: (String, String)*): Path = {
    val file = Files.createTempFile("zipfs-classpath", ".jar")
    val manifest = new Manifest
    manifest.getMainAttributes.put(Attributes.Name.MANIFEST_VERSION, "1.0")
    if (multiRelease) manifest.getMainAttributes.put(new Attributes.Name("Multi-Release"), "true")
    val out = new JarOutputStream(Files.newOutputStream(file), manifest)
    try for ((name, content) <- entries) {
      out.putNextEntry(new ZipEntry(name))
      out.write(content.getBytes("UTF-8"))
      out.closeEntry()
    } finally out.close()
    file
  }

  private def zipfs(jar: Path, registry: CloseableRegistry, release: String = ""): ZipFsClassPath = {
    val settings = new Settings(msg => throw new IllegalArgumentException(msg))
    settings.YclasspathZipfs.value = true
    if (release.nonEmpty) settings.release.value = release
    ZipAndJarClassPathFactory.create(AbstractFile.getFile(jar.toFile), settings, registry).asInstanceOf[ZipFsClassPath]
  }
  private def text(file: AbstractFile) = new String(file.toByteArray, "UTF-8")

  @Test def theLibraryAsTheZipArchiveHasIt(): Unit = {
    val (differences, compared) = JarIndexDifferential.differencesFromZip(libraryJar, "zipfs", readEvery = 7)(_.YclasspathZipfs.value = true)
    assertEquals(differences.mkString("\n"), Nil, differences)
    assertTrue(compared.toString, compared > 1000)
  }

  @Test def theVersionedEntriesOfAMultiReleaseJar(): Unit = {
    val file = jar(multiRelease = true, "p/A.class" -> "base", "META-INF/versions/9/p/A.class" -> "nine", "META-INF/versions/9/p/B.class" -> "added")
    val registry = new CloseableRegistry
    try {
      def classes(release: String) = zipfs(file, registry, release).classes(PackageName("p")).map(c => c.name -> text(c.file)).sortBy(_._1)
      assertEquals(List("A" -> "base"), classes("8"))
      assertEquals(List("A" -> "nine", "B" -> "added"), classes("9"))
      assertEquals("the running JDK's release, as javac has it", List("A" -> "nine", "B" -> "added"), classes(""))
    } finally registry.close()
  }

  @Test def theFileSystemIsLeasedForAnyReaderOfTheJar(): Unit = {
    val file = jar(multiRelease = false, "p/A.class" -> "content")
    val manager = new DefaultCacheManager(-1)
    val registry = new CloseableRegistry(manager)
    def lease(release: String) =
      manager.acquire[java.nio.file.FileSystem](CacheManager.ZipFileSystem, release, new DiskFile(file) :: Nil, () => throw new AssertionError(s"no file system is leased for $release"))
    try {
      assertEquals(List("A" -> "content"), zipfs(file, registry, "").classes(PackageName("p")).map(c => c.name -> text(c.file)))
      zipfs(file, registry, "11")
      // What javac's file manager is given: the file system itself, under a key of JDK types.
      for (release <- List("runtime", "11")) {
        val shared = lease(release)
        try assertEquals("content", new String(Files.readAllBytes(shared.value.getPath("/p/A.class"))))
        finally shared.close()
      }
      val held = lease("runtime")
      registry.close()
      assertTrue("open while another reader holds it", held.value.isOpen)
      held.close()
      manager.close()
      assertFalse(held.value.isOpen)
    } finally { registry.close(); manager.close() }
  }

  @Test def aClassWithTastyBesideItIsLeftOut(): Unit = {
    val file = jar(multiRelease = false, "p/A.class" -> "", "p/A.tasty" -> "", "p/B.class" -> "", "p/q/C.class" -> "", "META-INF/x/D.class" -> "")
    val registry = new CloseableRegistry
    try {
      val cp = zipfs(file, registry)
      assertEquals(List("A.tasty", "B.class"), cp.classes(PackageName("p")).map(_.file.name).sorted)
      assertEquals(List("p.q"), cp.packages(PackageName("p")).map(_.name))
      assertEquals(List("p"), cp.packages(PackageName("")).map(_.name))
      assertTrue(cp.hasPackage(PackageName("p.q")))
      assertFalse(cp.hasPackage(PackageName("p.r")))
      assertEquals(None, cp.findClassFile("p.q"))
      val b = cp.findClassFile("p.B").get
      assertEquals("Zinc asks a class file for its JAR", Some(file.toFile), b.underlyingSource.map(_.file))
      assertTrue(b.getClass.getName, b.isInstanceOf[scala.reflect.io.ZipArchive#Entry])
      assertEquals("p/B.class", b.path)
    } finally registry.close()
  }

  @Test def aClassIsReadAfterClose(): Unit = {
    val file = jar(multiRelease = false, "p/A.class" -> "content", "q/B.class" -> "later")
    val settings = new Settings(msg => throw new IllegalArgumentException(msg))
    settings.YclasspathZipfs.value = true
    settings.YdisableFlatCpCaching.value = true
    val registry = new CloseableRegistry
    val cp = ZipAndJarClassPathFactory.create(AbstractFile.getFile(file.toFile), settings, registry)
    val a = cp.findClassFile("p.A").get
    registry.close()
    assertEquals("content", text(a))
    assertEquals(Some(7), a.sizeOption)
    assertEquals("a package that is first listed after close", List("later"), cp.classes(PackageName("q")).map(c => text(c.file)))
    assertTrue(cp.hasPackage(PackageName("q")))
    assertEquals(Some("later"), cp.findClassFile("q.B").map(text))
    assertTrue("the file system that was reopened for the read is closed again", Files.deleteIfExists(file))
  }

  @Test def aCompile(): Unit = {
    val settings = new Settings(msg => throw new IllegalArgumentException(msg))
    settings.usejavacp.value = true
    settings.YclasspathZipfs.value = true
    settings.outputDirs.setSingleOutput(new VirtualDirectory("out", None))
    val reporter = new StoreReporter(settings)
    val global = new Global(settings, reporter)
    try {
      new global.Run().compileSources(List(new BatchSourceFile("A.scala", "class A { def m = scala.collection.immutable.TreeMap(1 -> org.junit.Assert.fail _) }")))
      assertTrue(reporter.infos.mkString("; "), !reporter.hasErrors)
      val entries = global.classPath match { case a: AggregateClassPath => a.aggregates; case cp => List(cp) }
      assertTrue(entries.map(_.getClass.getSimpleName).mkString(", "), entries.exists(_.isInstanceOf[ZipFsClassPath]))
    } finally global.close()
  }
}
