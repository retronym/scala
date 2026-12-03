package scala.tools.nsc
package classpath

import java.io.File.pathSeparator
import java.nio.file.{FileSystems, Files, Path}
import java.util.jar.{Attributes, Manifest}
import javax.tools.{StandardLocation, ToolProvider}

import org.junit.Assert._
import org.junit.Test

import scala.reflect.io.ZipArchive
import scala.tools.nsc.util.ClassPath
import scala.tools.util.PathResolver

class JavaFileManagerClassPathTest {

  private def withTempDir[T](op: Path => T): T = {
    val dir = Files.createTempDirectory("jfm-classpath-test")
    try op(dir)
    finally {
      val files = Files.walk(dir)
      try files.sorted(java.util.Comparator.reverseOrder[Path]()).forEach(Files.delete(_))
      finally files.close()
    }
  }

  private def createJar(jar: Path, entries: (String, String)*): Path = {
    val env = new java.util.HashMap[String, String]()
    env.put("create", "true")
    val zipfs = FileSystems.newFileSystem(java.net.URI.create("jar:" + jar.toUri), env)
    try
      for ((name, content) <- entries) {
        val target = zipfs.getPath(name)
        if (target.getParent != null) Files.createDirectories(target.getParent)
        Files.write(target, content.getBytes)
      }
    finally zipfs.close()
    jar
  }

  private def createDir(dir: Path, entries: (String, String)*): Path = {
    for ((name, content) <- entries) {
      val target = dir.resolve(name)
      Files.createDirectories(target.getParent)
      Files.write(target, content.getBytes)
    }
    dir
  }

  /** The classpath of a new compiler, which the caller closes through the returned registry. */
  private def resolve(classpath: Seq[Path], mode: String, release: String = "", sourcepath: Seq[Path] = Nil,
                      manager: CacheManager = DefaultCacheManager.global,
                      fileManager: Option[javax.tools.JavaFileManager] = None): (ClassPath, CloseableRegistry) = {
    val settings = new Settings
    settings.classpath.value = classpath.mkString(pathSeparator)
    if (sourcepath.nonEmpty) settings.sourcepath.value = sourcepath.mkString(pathSeparator)
    settings.YclasspathFileManager.value = mode
    if (release.nonEmpty) settings.release.value = release
    val registry = new CloseableRegistry(manager)
    (new PathResolver(settings, registry, fileManager).result, registry)
  }

  private def summary(cp: ClassPath, pkgs: Seq[String]): String =
    pkgs.map { pkg =>
      val classes = cp.classes(pkg).map(_.fileName).sorted.mkString(",")
      val sources = cp.sources(pkg).map(_.fileName).sorted.mkString(",")
      val packages = cp.packages(pkg).map(_.name).sorted.mkString(",")
      val listed = cp.list(pkg).classesAndSources.map(_.name).sorted.mkString(",")
      s"[$pkg] has=${cp.hasPackage(pkg)} classes=$classes sources=$sources packages=$packages list=$listed"
    }.mkString("\n")

  @Test def sameContentsAsDefaultClassPath(): Unit = withTempDir { tmp =>
    val jar = createJar(tmp.resolve("a.jar"),
      "p/A.class" -> "", "p/A.tasty" -> "", "p/A$.class" -> "", "p/A$Inner.class" -> "", "p/J.class" -> "jar",
      "p/q/C.class" -> "", "p/q/C.tasty" -> "", "Root.class" -> "")
    val dir = createDir(tmp.resolve("classes"),
      "p/J.class" -> "dir", "p/D.class" -> "", "p/D.tasty" -> "", "p/r/E.class" -> "", "other/F.class" -> "")
    val src = createDir(tmp.resolve("src"), "p/S.scala" -> "", "p/T.java" -> "", "p/notes.txt" -> "")
    val pkgs = Seq("p", "p.q", "p.r", "other", "missing")
    for (mode <- Seq("classpath", "all")) {
      val (expected, registry1) = resolve(Seq(jar, dir), "off", sourcepath = Seq(src))
      val (actual, registry2) = resolve(Seq(jar, dir), mode, sourcepath = Seq(src))
      try {
        assertEquals(summary(expected, pkgs), summary(actual, pkgs))
        // The root package is compared without the packages of the JDK, where the file manager
        // also reports those with no classes of their own (`com`, `jdk`).
        assertEquals(expected.classes("").map(_.fileName).sorted, actual.classes("").map(_.fileName).sorted)
        assertTrue(Seq("p", "other", "java").forall(actual.packages("").map(_.name).contains))
        // The default classpath also counts the sourcepath among these.
        assertEquals(expected.asClassPathStrings.filterNot(_.endsWith("src")).map(new java.io.File(_).getCanonicalPath), actual.asClassPathStrings.map(new java.io.File(_).getCanonicalPath))
        assertEquals("jar", new String(actual.findClassFile("p.J").get.toByteArray))
        assertEquals("jar", new String(actual.classes("p").find(_.name == "J").get.file.toByteArray))
        assertTrue(actual.findClassFile("p.A").isDefined) // also when shadowed by TASTy
        assertTrue(actual.findClassFile("java.lang.String").isDefined)
        assertTrue(actual.classes("java.lang").exists(_.name == "String"))
        // What Zinc needs to attribute a class to its JAR or class file.
        val inJar = actual.classes("p").find(_.name == "A").get.file
        assertTrue(inJar.getClass.getName, inJar.isInstanceOf[ZipArchive#Entry])
        assertEquals(Some(jar.toRealPath()), inJar.underlyingSource.map(_.file.toPath.toRealPath()))
        val inDir = actual.classes("p").find(_.name == "D").get.file
        assertEquals(dir.resolve("p/D.tasty").toRealPath(), inDir.file.toPath.toRealPath())
      } finally {
        registry1.close()
        registry2.close()
      }
    }
  }

  @Test def tastyOfLaterEntryDoesNotHideClass(): Unit = withTempDir { tmp =>
    val first = createJar(tmp.resolve("first.jar"), "p/Foo.class" -> "first")
    val second = createJar(tmp.resolve("second.jar"), "p/Foo.class" -> "second", "p/Foo.tasty" -> "second")
    for (mode <- Seq("off", "classpath")) {
      val (cp, registry) = resolve(Seq(first, second), mode)
      try {
        val foo = cp.classes("p")
        assertEquals(mode, Seq("Foo.class"), foo.map(_.fileName))
        assertEquals(mode, "first", new String(foo.head.file.toByteArray))
      } finally registry.close()
    }
  }

  @Test def multiReleaseJar(): Unit = withTempDir { tmp =>
    val manifest = new Manifest
    manifest.getMainAttributes.put(Attributes.Name.MANIFEST_VERSION, "1.0")
    manifest.getMainAttributes.put(Attributes.Name.MULTI_RELEASE, "true")
    val bytes = new java.io.ByteArrayOutputStream
    manifest.write(bytes)
    val jar = createJar(tmp.resolve("mr.jar"),
      "META-INF/MANIFEST.MF" -> bytes.toString, "p/Foo.class" -> "base", "META-INF/versions/9/p/Foo.class" -> "nine")
    for ((release, expected) <- Seq("8" -> "base", "9" -> "nine", "" -> "base"); mode <- Seq("off", "classpath")) {
      val (cp, registry) = resolve(Seq(jar), mode, release)
      try assertEquals(s"$mode, release $release", expected, new String(cp.findClassFile("p.Foo").get.toByteArray))
      finally registry.close()
    }
  }

  @Test def sharedBetweenCompilersAndClosed(): Unit = withTempDir { tmp =>
    val jar = createJar(tmp.resolve("a.jar"), "p/A.class" -> "")
    val manager = new DefaultCacheManager(deferCloseMillis = 0)
    def entry(cp: ClassPath) = cp.classes("p").head.file
    val (cp1, registry1) = resolve(Seq(jar), "classpath", manager = manager)
    val (cp2, registry2) = resolve(Seq(jar), "classpath", manager = manager)
    assertSame(entry(cp1), entry(cp2))
    registry1.close()
    entry(cp2).toByteArray
    registry2.close()
    val (cp3, registry3) = resolve(Seq(jar), "classpath", manager = manager)
    try assertNotSame(entry(cp1), entry(cp3))
    finally registry3.close()
  }

  @Test def suppliedFileManagerIsUsedAndLeftOpen(): Unit = withTempDir { tmp =>
    val jar = createJar(tmp.resolve("a.jar"), "p/A.class" -> "content")
    val fileManager = ToolProvider.getSystemJavaCompiler.getStandardFileManager(null, null, null)
    try {
      fileManager.setLocationFromPaths(StandardLocation.CLASS_PATH, java.util.Collections.singletonList(jar))
      // The classpath setting is not consulted.
      val (cp, registry) = resolve(Nil, "off", fileManager = Some(fileManager))
      assertEquals(Seq("A.class"), cp.classes("p").map(_.fileName))
      registry.close()
      assertEquals("content", new String(cp.findClassFile("p.A").get.toByteArray))
    } finally fileManager.close()
  }
}
