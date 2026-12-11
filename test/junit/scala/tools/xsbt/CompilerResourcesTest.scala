package scala.tools.xsbt

import java.io.{ByteArrayInputStream, ByteArrayOutputStream, File, InputStream}
import java.nio.file.{Files, Path}
import java.util.{Arrays, ServiceLoader}
import java.util.function.Supplier
import java.util.jar.{JarEntry, JarOutputStream}

import scala.collection.mutable
import scala.jdk.CollectionConverters._
import scala.jdk.StreamConverters._

import org.junit.Assert._
import org.junit.Test

import xsbti.{BasicVirtualFileRef, PathBasedFile, VirtualFile}
import xsbti.compile.{CompilerInterface3, CompilerResources}

class CompilerResourcesTest extends BridgeTesting {

  /** A build tool that keeps what the compiler leases until told otherwise, and records what was asked of it. */
  private class Resources(classpath: Map[String, VirtualFile]) extends CompilerResources {
    val acquired = mutable.ListBuffer.empty[(String, List[String])]
    val created = mutable.ListBuffer.empty[(String, AnyRef, List[String])]
    private val values = mutable.Map.empty[(String, AnyRef, List[String]), AutoCloseable]
    private var leases = 0
    // Those of compilers. A zip file system is leased by the class path entry that reads it, which is kept here.
    def openLeases: Int = synchronized(leases)

    def acquire[V <: AutoCloseable](kind: String, key: AnyRef, inputs: java.util.List[VirtualFile], create: Supplier[V]): CompilerResources.Lease[V] = synchronized {
      val ids = inputs.asScala.toList.map(_.id)
      acquired += ((kind, ids))
      val v = values.getOrElseUpdate((kind, key, ids), { created += ((kind, key, ids)); create.get() }).asInstanceOf[V]
      val ofACompiler = kind != "zipfs"
      if (ofACompiler) leases += 1
      new CompilerResources.Lease[V] {
        private var open = true
        def value(): V = v
        def close(): Unit = Resources.this.synchronized { if (open) { open = false; if (ofACompiler) leases -= 1 } }
      }
    }

    def isStable(entry: VirtualFile): Boolean = entry.id.endsWith(".jar")
    def resolve(path: String): VirtualFile = classpath.getOrElse(path, null)
  }

  private class OnDiskFile(path: Path) extends BasicVirtualFileRef(path.toString) with PathBasedFile {
    def contentHash: Long = Arrays.hashCode(Files.readAllBytes(path)).toLong
    def input: InputStream = Files.newInputStream(path)
    def toPath: Path = path
  }

  private class InMemoryFile(id: String, content: Array[Byte]) extends BasicVirtualFileRef(id) with VirtualFile {
    def contentHash: Long = Arrays.hashCode(content).toLong
    def input: InputStream = new ByteArrayInputStream(content)
  }

  private def compile(dir: Path, name: String, source: String, classpath: Seq[String], resources: CompilerResources,
                      callback: TestCallback = new TestCallback): Path = {
    val out = Files.createDirectories(dir.resolve(s"out-$name"))
    val reporter = mkReporter
    val bridge = ServiceLoader.load(classOf[CompilerInterface3], getClass.getClassLoader).iterator.next()
    val sources = Array[VirtualFile](new StringVirtualFile(s"$name.scala", source))
    val options = Array("-usejavacp", "-cp", (classpath :+ out.toString).mkString(File.pathSeparator))
    if (resources == null)
      bridge.run(sources, emptyChanges, options, new TestOutput(out), callback, reporter, ignoreProgress, TestLogger)
    else
      bridge.run(sources, emptyChanges, options, new TestOutput(out), callback, reporter, ignoreProgress, TestLogger, resources)
    assertFalse(reporter.messages.mkString("\n"), reporter.hasErrors)
    out
  }

  private def jarOf(classes: Path): Array[Byte] = {
    val bytes = new ByteArrayOutputStream
    val out = new JarOutputStream(bytes)
    try
      for (file <- Files.walk(classes).toScala(List) if Files.isRegularFile(file)) {
        out.putNextEntry(new JarEntry(classes.relativize(file).iterator.asScala.mkString("/")))
        out.write(Files.readAllBytes(file))
      }
    finally out.close()
    bytes.toByteArray
  }

  private val librarySource = "package lib\nobject Lib { def answer: Int = 42 }"

  @Test def theCompilerLeasesItsClasspathJarsFromZinc(): Unit = withTemporaryDirectory { dir =>
    val library = Files.write(dir.resolve("lib.jar"), jarOf(compile(dir, "Lib", librarySource, Nil, null)))
    val libraryFile = new OnDiskFile(library)
    val resources = new Resources(Map(library.toString -> libraryFile))

    compile(dir, "A", "object A { val x: Int = lib.Lib.answer }", Seq(library.toString), resources)
    compile(dir, "B", "object B { val x: Int = lib.Lib.answer }", Seq(library.toString), resources)

    val leased = resources.acquired.toList.collect { case ("classpath-jar", ids) if ids.contains(libraryFile.id) => ids }
    assertEquals("each compiler leases the JAR, under the id Zinc knows it by", List(List(libraryFile.id), List(libraryFile.id)), leased)
    assertEquals("every lease is given back when its compiler is done", 0, resources.openLeases)
    assertEquals("each resource is created once", resources.created.toList.distinct.size, resources.created.size)
  }

  @Test def theCompilerReadsAJarThatZincHoldsInMemory(): Unit = withTemporaryDirectory { dir =>
    val path = dir.resolve("not-on-disk.jar").toString
    val library = new InMemoryFile(path, jarOf(compile(dir, "Lib", librarySource, Nil, null)))
    val resources = new Resources(Map(path -> library))

    val callback = new TestCallback
    compile(dir, "A", "object A { val x: Int = lib.Lib.answer }", Seq(path), resources, callback)

    assertFalse(Files.exists(dir.resolve("not-on-disk.jar")))
    assertTrue("the dependency is attributed to the JAR, by the path Zinc knows it by",
      callback.binaryDependencies.exists { case (binary, onClass, _, _) => binary.toString == path && onClass == "lib.Lib$" })
    assertEquals(0, resources.openLeases)
  }

  @Test def theCompilerReadsJarsThroughTheIndexesOfZinc(): Unit = readsJarsThroughTheIndexesOfZinc(pack = false)

  @Test def theCompilerReadsJarsThroughThePackOfZinc(): Unit = readsJarsThroughTheIndexesOfZinc(pack = true)

  private def readsJarsThroughTheIndexesOfZinc(pack: Boolean): Unit = withTemporaryDirectory { dir =>
    val library = Files.write(dir.resolve("lib.jar"), jarOf(compile(dir, "Lib", librarySource, Nil, null)))
    val indexes = dir.resolve("indexes")
    val resources = new Resources(Map(library.toString -> new OnDiskFile(library))) {
      override def jarIndexDirectory(): Path = indexes
      override def jarIndexPack(): Boolean = pack
    }

    val callback = new TestCallback
    compile(dir, "A", "object A { val x: Int = lib.Lib.answer }", Seq(library.toString), resources, callback)

    // No compiler option names the directory: it is the build tool's, through the resources.
    assertTrue(Files.list(indexes).count() >= 1)
    if (pack) assertEquals("one file", List("sjpk"), Files.list(indexes).iterator.asScala.map(_.toString.split('.').last).toList)
    assertTrue("the dependency is attributed to the JAR",
      callback.binaryDependencies.exists { case (binary, onClass, _, _) => binary.toString == library.toString && onClass == "lib.Lib$" })
    assertEquals(0, resources.openLeases)
  }
}
