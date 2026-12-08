package scala.tools.nsc

import java.io.{ByteArrayInputStream, ByteArrayOutputStream, InputStream}
import java.nio.file.{Files, Path}
import java.util.jar.{JarEntry, JarOutputStream}

import scala.jdk.CollectionConverters._
import scala.tools.nsc.reporters.StoreReporter
import scala.tools.nsc.settings.{DefaultPathFactory, PathFactory}

import org.junit.Assert._
import org.junit.Test

class FileProviderTest {
  /** A file that the build tool holds in memory, versioned by a counter. */
  private final class MemoryFile(val id: String, @volatile var bytes: Array[Byte]) extends InputFile {
    @volatile var opened = 0
    @volatile var revision = 0
    def version: AnyRef = Integer.valueOf(revision)
    def open(): InputStream = { opened += 1; new ByteArrayInputStream(bytes) }
  }

  private def withTempDir[A](body: Path => A): A = {
    val dir = Files.createTempDirectory("FileProviderTest")
    try body(dir)
    finally Files.walk(dir).iterator.asScala.toList.reverse.foreach(Files.delete)
  }

  private def compile(out: Path, sources: List[String], classpath: List[String], pathFactory: PathFactory, manager: CacheManager,
                      configure: Settings => Unit = _ => ()): Boolean = {
    val settings = new Settings(msg => throw new IllegalArgumentException(msg), pathFactory)
    settings.usejavacp.value = true
    settings.outputDirs.setSingleOutput(out.toString)
    if (classpath.nonEmpty) settings.classpath.value = classpath.mkString(java.io.File.pathSeparator)
    configure(settings)
    val reporter = new StoreReporter(settings)
    val global = new Global(settings, reporter) { override def cacheManager: CacheManager = manager }
    try {
      new global.Run().compile(sources)
      !reporter.hasErrors
    } finally global.close()
  }

  /** The bytes of a JAR of the classes compiled from `source`, and of `resources` by name. */
  private def libraryJar(source: String, resources: Map[String, String] = Map.empty): Array[Byte] = withTempDir { dir =>
    val src = Files.write(dir.resolve("Lib.scala"), source.getBytes)
    val out = Files.createDirectory(dir.resolve("out"))
    assertTrue(compile(out, List(src.toString), Nil, DefaultPathFactory, DefaultCacheManager.global))
    val bytes = new ByteArrayOutputStream
    val jar = new JarOutputStream(bytes)
    for (file <- Files.walk(out).iterator.asScala.toList if Files.isRegularFile(file)) {
      jar.putNextEntry(new JarEntry(out.relativize(file).iterator.asScala.mkString("/")))
      jar.write(Files.readAllBytes(file))
    }
    for ((name, content) <- resources) {
      jar.putNextEntry(new JarEntry(name))
      jar.write(content.getBytes)
    }
    jar.close()
    bytes.toByteArray
  }

  @Test def compilesSourcesAgainstAJarThatAreBothInMemory(): Unit = withTempDir { out =>
    val lib = new MemoryFile("/memory/lib.jar", libraryJar("package lib\nobject Lib { def answer: Int = 42 }"))
    val use = new MemoryFile("/memory/Use.scala", "object Use { val x: Int = lib.Lib.answer }".getBytes)
    val bad = new MemoryFile("/memory/Bad.scala", "object Bad { val x: String = lib.Lib.answer }".getBytes)
    val files = List(lib, use, bad)
    val pathFactory = new FileProviderPathFactory(path => files.find(_.id == path).orNull)
    val manager = new DefaultCacheManager(deferCloseMillis = -1)

    assertTrue(compile(out, List(use.id), List(lib.id), pathFactory, manager))
    assertTrue(Files.exists(out.resolve("Use.class")))
    assertFalse("the classes of the JAR are typed", compile(out, List(bad.id), List(lib.id), pathFactory, manager))
    assertEquals("the JAR is read once and shared through the cache manager", 1, lib.opened)

    lib.bytes = libraryJar("package lib\nobject Lib { def answer: String = \"42\" }")
    lib.revision += 1
    assertTrue("a new version of the JAR replaces the cached one", compile(out, List(bad.id), List(lib.id), pathFactory, manager))
    assertEquals(2, lib.opened)
    manager.close()
  }

  @Test def findsSourcesInAJarInMemoryOnTheSourcepath(): Unit = withTempDir { out =>
    val bytes = new ByteArrayOutputStream
    val jar = new JarOutputStream(bytes)
    jar.putNextEntry(new JarEntry("lib/Lib.scala"))
    jar.write("package lib\nobject Lib { def answer: Int = 42 }".getBytes)
    jar.close()
    val sources = new MemoryFile("/memory/lib-sources.jar", bytes.toByteArray)
    val use = new MemoryFile("/memory/Use.scala", "object Use { val x: Int = lib.Lib.answer }".getBytes)
    val files = List(sources, use)
    val pathFactory = new FileProviderPathFactory(path => files.find(_.id == path).orNull)
    val manager = new DefaultCacheManager(deferCloseMillis = -1)

    def compileUse() = compile(out, List(use.id), Nil, pathFactory, manager, _.sourcepath.value = sources.id)
    assertTrue(compileUse())
    assertTrue("the source found on the sourcepath is compiled too", Files.exists(out.resolve("lib/Lib.class")))
    assertTrue(compileUse())
    assertEquals("the JAR is read once and shared through the cache manager", 1, sources.opened)
    manager.close()
  }

  @Test def readersOfAJarInMemoryShareOneCopy(): Unit = {
    val lib = new MemoryFile("/memory/lib.jar", libraryJar("package lib\nobject Lib { def answer: Int = 42 }"))
    val archive = new scala.tools.nsc.classpath.InMemoryArchive(lib)
    val classes = archive.load(Some("11"))
    assertSame("not being multi-release, it reads the same under every release", classes, archive.load(None))
    new java.net.URL(archive.classLoaderURL, "lib/Lib.class").openStream().close()
    assertNotNull(archive.lookupName("lib", directory = true))
    assertEquals(1, lib.opened)

    lib.revision += 1
    assertNotSame("a new version is read again", classes, archive.load(None))
    assertEquals(2, lib.opened)
  }

  @Test def versionOfAJarOnDiskComesFromTheProvider(): Unit = withTempDir { dir =>
    val jar = Files.write(dir.resolve("lib.jar"), libraryJar("package lib\nobject Lib { def answer: Int = 42 }"))
    val out = Files.createDirectory(dir.resolve("out"))
    val use = Files.write(dir.resolve("Use.scala"), "object Use { val x: Int = lib.Lib.answer }".getBytes)
    var versionsAsked = 0
    val onDisk = new InputFile {
      def id = "lib.jar@build-42"
      def version: AnyRef = { versionsAsked += 1; "sha-of-lib" }
      def open(): InputStream = Files.newInputStream(jar)
      override def path = Some(jar)
    }
    val pathFactory = new FileProviderPathFactory(path => if (path == jar.toString) onDisk else null)
    var leased = List.empty[String]
    val manager = new DefaultCacheManager(deferCloseMillis = -1) {
      override def acquire[V <: AutoCloseable](kind: String, key: AnyRef, inputs: Seq[InputFile], create: () => V): CacheManager.Lease[V] = {
        if (kind == CacheManager.ClasspathJar) leased :::= inputs.map(_.id).toList
        super.acquire(kind, key, inputs, create)
      }
    }
    assertTrue(compile(out, List(use.toString), List(jar.toString), pathFactory, manager))
    assertTrue("the JAR is leased under the id the tool gave it", leased.contains(onDisk.id))
    assertTrue("and validated by the version the tool gave it", versionsAsked > 0)
    manager.close()
  }

  /** With a pack of indexes, the index of a JAR that the tool gives a version to is the one for that version. */
  @Test def anIndexInThePackIsOfTheVersionFromTheProvider(): Unit = withTempDir { dir =>
    val out = Files.createDirectory(dir.resolve("out"))
    val indexes = Files.createDirectory(dir.resolve("indexes"))
    val jar = Files.write(dir.resolve("lib.jar"), libraryJar("package lib\nobject Lib { def answer: Int = 42 }"))
    val intUse = Files.write(dir.resolve("IntUse.scala"), "object IntUse { val x: Int = lib.Lib.answer }".getBytes)
    val stringUse = Files.write(dir.resolve("StringUse.scala"), "object StringUse { val x: String = lib.Lib.answer }".getBytes)
    @volatile var hash = "sha-1"
    val onDisk = new InputFile {
      def id = jar.toString
      def version: AnyRef = hash
      def open(): InputStream = Files.newInputStream(jar)
      override def path = Some(jar)
    }
    val pathFactory = new FileProviderPathFactory(path => if (path == jar.toString) onDisk else null)
    def pack = Files.list(indexes).iterator.asScala.toList
    def compileWith(source: Path) = {
      // A manager of its own, as a new process has.
      val manager = new DefaultCacheManager(deferCloseMillis = -1)
      try compile(out, List(source.toString), List(jar.toString), pathFactory, manager, s => { s.YjarIndex.value = indexes.toString; s.YjarIndexPack.value = true })
      finally manager.close()
    }
    assertTrue(compileWith(intUse))
    assertEquals(1, pack.size)
    val size = Files.size(pack.head)
    assertTrue(compileWith(intUse))
    assertEquals("the index is found by the version", size, Files.size(pack.head))

    Files.write(jar, libraryJar("package lib\nobject Lib { def answer: String = \"42\" }"))
    hash = "sha-2"
    assertTrue("another version has another index", compileWith(stringUse))
    assertTrue(Files.size(pack.head) > size)
    assertFalse(compileWith(intUse))
  }

  @Test def expandsAMacroFromAJarInMemory(): Unit = withTempDir { out =>
    val macros = new MemoryFile("/memory/macros.jar", libraryJar(
      """package lib
        |import scala.language.experimental.macros
        |import scala.reflect.macros.blackbox.Context
        |object Macros {
        |  def answer: Int = macro impl
        |  def impl(c: Context): c.Tree = { import c.universe._; q"42" }
        |}
        |""".stripMargin))
    val use = new MemoryFile("/memory/Use.scala", "object Use { val x: Int = lib.Macros.answer }".getBytes)
    val files = List(macros, use)
    val pathFactory = new FileProviderPathFactory(path => files.find(_.id == path).orNull)
    var loaders = List.empty[(Seq[String], AnyRef)]
    val manager = new DefaultCacheManager(deferCloseMillis = -1) {
      override def acquire[V <: AutoCloseable](kind: String, key: AnyRef, inputs: Seq[InputFile], create: () => V): CacheManager.Lease[V] = {
        val lease = super.acquire(kind, key, inputs, create)
        if (kind == CacheManager.MacroClassLoader) loaders ::= ((inputs.map(_.id), lease.value))
        lease
      }
    }
    // Only the JAR on the macro class path, as a loader with a directory of the test's class path is not shared.
    def expand() = compile(out, List(use.id), List(macros.id), pathFactory, manager, { settings =>
      settings.YmacroClasspath.value = macros.id
      settings.YcacheMacroClassLoader.value = settings.CachePolicy.LastModified.name
    })

    assertTrue(expand())
    assertTrue(expand())
    assertEquals("the loader is leased by the id of the JAR", List(Seq(macros.id), Seq(macros.id)), loaders.map(_._1))
    assertSame("and shared between compilers", loaders(0)._2, loaders(1)._2)

    macros.revision += 1
    assertTrue(expand())
    assertNotSame("until the JAR changes", loaders(0)._2, loaders(1)._2)
    manager.close()
  }

  @Test def loadsAPluginFromAJarInMemory(): Unit = withTempDir { out =>
    val plugin = new MemoryFile("/memory/plugin.jar", libraryJar(
      """package memplugin
        |import scala.tools.nsc.Global
        |import scala.tools.nsc.plugins.{Plugin, PluginComponent}
        |class InMemory(val global: Global) extends Plugin {
        |  val name = "inmemory"
        |  val description = "records that it was loaded"
        |  val components: List[PluginComponent] = Nil
        |  override def init(options: List[String], error: String => Unit): Boolean = {
        |    System.setProperty("FileProviderTest.plugin", options.mkString(","))
        |    true
        |  }
        |}
        |""".stripMargin,
      Map("scalac-plugin.xml" -> "<plugin><name>inmemory</name><classname>memplugin.InMemory</classname></plugin>")))
    val use = new MemoryFile("/memory/Use.scala", "object Use".getBytes)
    val files = List(plugin, use)
    val pathFactory = new FileProviderPathFactory(path => files.find(_.id == path).orNull)
    val manager = new DefaultCacheManager(deferCloseMillis = -1)
    System.clearProperty("FileProviderTest.plugin")
    try {
      assertTrue(compile(out, List(use.id), Nil, pathFactory, manager, { settings =>
        settings.plugin.value = List(plugin.id)
        settings.pluginOptions.value = List("inmemory:ran")
      }))
      assertEquals("ran", System.getProperty("FileProviderTest.plugin"))
    } finally {
      System.clearProperty("FileProviderTest.plugin")
      manager.close()
    }
  }

  @Test def aClassLoaderReadsAnInMemoryJarLikeOneOnDisk(): Unit = {
    val bytes = new ByteArrayOutputStream
    val jar = new JarOutputStream(bytes)
    for (name <- List("plain.txt", "dir/with space.txt", "dir/caf\u00e9#1.txt")) {
      jar.putNextEntry(new JarEntry(name))
      jar.write(name.getBytes("UTF-8"))
    }
    jar.close()
    val archive = new scala.tools.nsc.classpath.InMemoryArchive(new MemoryFile("/memory/odd name?.jar", bytes.toByteArray))
    val loader = new java.net.URLClassLoader(Array(archive.classLoaderURL), null)
    for (name <- List("plain.txt", "dir/with space.txt", "dir/caf\u00e9#1.txt")) {
      val in = loader.getResourceAsStream(name)
      assertNotNull(name, in)
      try assertEquals(name, new String(scala.tools.nsc.classpath.InMemoryArchive.readAll(in), "UTF-8")) finally in.close()
    }
    assertNull(loader.getResource("missing.txt"))
    assertNull(loader.getResource("dir"))
    assertSame(archive, scala.tools.nsc.classpath.InMemoryArchive.ofClassLoaderURL(archive.classLoaderURL).get)
  }

  @Test def multiReleaseJarInMemoryReadsLikeOneOnDisk(): Unit = withTempDir { dir =>
    val bytes = new ByteArrayOutputStream
    val manifest = new java.util.jar.Manifest
    manifest.getMainAttributes.put(java.util.jar.Attributes.Name.MANIFEST_VERSION, "1.0")
    manifest.getMainAttributes.put(new java.util.jar.Attributes.Name("Multi-Release"), "true")
    val jar = new JarOutputStream(bytes, manifest)
    for ((name, content) <- List("a.txt" -> "base", "META-INF/versions/9/a.txt" -> "nine", "META-INF/versions/9/b.txt" -> "nine", "META-INF/versions/99/a.txt" -> "future")) {
      jar.putNextEntry(new JarEntry(name))
      jar.write(content.getBytes)
    }
    jar.close()
    val onDisk = Files.write(dir.resolve("mr.jar"), bytes.toByteArray)
    val inMemory = new scala.tools.nsc.classpath.InMemoryArchive(new MemoryFile("/memory/mr.jar", bytes.toByteArray))

    def read(file: scala.reflect.io.AbstractFile): String = if (file == null) null else new String(file.toByteArray)
    for (release <- List(None, Some("17"))) {
      val reference = new scala.reflect.io.FileZipArchive(onDisk.toFile, release)
      try
        for (name <- List("a.txt", "b.txt"))
          assertEquals(s"$name with release $release", read(reference.iterator.find(_.name == name).orNull), read(inMemory.load(release).lookupName(name, directory = false)))
      finally reference.close()
    }
  }
}
