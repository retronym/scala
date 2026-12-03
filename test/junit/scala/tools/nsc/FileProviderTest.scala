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

  private def compile(out: Path, sources: List[String], classpath: List[String], pathFactory: PathFactory, manager: CacheManager): Boolean = {
    val settings = new Settings(msg => throw new IllegalArgumentException(msg), pathFactory)
    settings.usejavacp.value = true
    settings.outputDirs.setSingleOutput(out.toString)
    if (classpath.nonEmpty) settings.classpath.value = classpath.mkString(java.io.File.pathSeparator)
    val reporter = new StoreReporter(settings)
    val global = new Global(settings, reporter) { override def cacheManager: CacheManager = manager }
    try {
      new global.Run().compile(sources)
      !reporter.hasErrors
    } finally global.close()
  }

  /** The bytes of a JAR of the classes compiled from `source`. */
  private def libraryJar(source: String): Array[Byte] = withTempDir { dir =>
    val src = Files.write(dir.resolve("Lib.scala"), source.getBytes)
    val out = Files.createDirectory(dir.resolve("out"))
    assertTrue(compile(out, List(src.toString), Nil, DefaultPathFactory, DefaultCacheManager.global))
    val bytes = new ByteArrayOutputStream
    val jar = new JarOutputStream(bytes)
    for (file <- Files.walk(out).iterator.asScala.toList if Files.isRegularFile(file)) {
      jar.putNextEntry(new JarEntry(out.relativize(file).iterator.asScala.mkString("/")))
      jar.write(Files.readAllBytes(file))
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
}
