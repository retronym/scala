package scala.tools.nsc.classpath

import java.nio.file.{Files, Path}

import org.junit.Assert.{assertEquals, assertTrue}
import org.junit.{Assume, Test}

import scala.util.Properties

class JavacClassPathOracleTest {
  import JavacClassPathOracle._

  private val current = Runtime.version().feature()
  private val names = List("p.Base", "p.Versioned", "p.Added11", "q.NewPackage17", "p.Versioned$Nested")

  private def cls(name: String, body: String) = name -> s"package ${name.takeWhile(_ != '.')}; public class ${name.dropWhile(_ != '.').tail} { $body }"

  /** A class in every release, one that changes in 9 and 17, one that exists from 11, and a package that exists from 17. */
  private def multiReleaseJar(): Path = {
    val base = javac(cls("p.Base", "public void base() {}"), cls("p.Versioned", "public void v8() {} public static class Nested { public void n8() {} }"))
    val v9 = javac(cls("p.Versioned", "public void v9() {} public static class Nested { public void n9() {} }"))
    val v11 = javac(cls("p.Added11", "public void added11() {}"))
    val v17 = javac(cls("p.Versioned", "public void v17() {} public static class Nested { public void n17() {} }"), cls("q.NewPackage17", "public void newPackage17() {}"))
    def under(release: Int, files: Map[String, Array[Byte]]) = files.map { case (name, b) => s"META-INF/versions/$release/$name" -> b }
    writeJar(Files.createTempFile("oracle-mr", ".jar"), base ++ under(9, v9) ++ under(11, v11) ++ under(17, v17))
  }

  private def show(view: View): String = view.toList.sortBy(_._1).map { case (c, ms) => s"$c(${ms.mkString(",")})" }.mkString(" ")

  private val indexes = Files.createTempDirectory("oracle-indexes")

  // The compiler reads the JAR as a zip, and through its index, which leaves a multi-release JAR to the zip reader.
  private def check(jar: Path, release: Option[String]): Unit = {
    val expected = javacView(jar :: Nil, release, names)
    for (index <- List(false, true)) {
      val (byName, listed) = compilerView(jar :: Nil, release, names, settings => if (index) settings.YjarIndex.value = indexes.toString)
      val how = s"-release $release${if (index) ", with JAR indexes" else ""}"
      assertEquals(s"$how, classes found by name", show(expected), show(byName))
      assertEquals(s"$how, classes listed", show(expected), show(listed))
    }
  }

  @Test def multiReleaseJarUnderEachRelease(): Unit = {
    Assume.assumeTrue(Properties.isJavaAtLeast("17"))
    val jar = multiReleaseJar()
    try for (release <- List(8, 9, 10, 11, 16, 17, current).distinct.filter(_ <= current)) check(jar, Some(release.toString))
    finally Files.delete(jar)
  }

  /** Without `-release`, javac reads a multi-release JAR as the running JDK would. */
  @Test def multiReleaseJarWithoutRelease(): Unit = {
    Assume.assumeTrue(Properties.isJavaAtLeast("17"))
    val jar = multiReleaseJar()
    try check(jar, None) finally Files.delete(jar)
  }

  /** One JAR, read under several releases by compilers that share the cache of class path entries. */
  @Test def oneJarUnderSeveralReleasesInTurn(): Unit = {
    Assume.assumeTrue(Properties.isJavaAtLeast("17"))
    val jar = multiReleaseJar()
    try for (release <- List("17", "8", "11", "8", "17")) check(jar, Some(release))
    finally Files.delete(jar)
  }

  /** A JAR that has versioned entries and no `Multi-Release` attribute is not a multi-release JAR. */
  @Test def versionedEntriesWithoutTheManifestAttribute(): Unit = {
    Assume.assumeTrue(Properties.isJavaAtLeast("17"))
    val base = javac(cls("p.Base", "public void base() {}"), cls("p.Versioned", "public void v8() {}"))
    val v9 = javac(cls("p.Versioned", "public void v9() {}"), cls("p.Added11", "public void added() {}"))
    val jar = writeJar(Files.createTempFile("oracle-not-mr", ".jar"), base ++ v9.map { case (n, b) => s"META-INF/versions/9/$n" -> b }, multiRelease = false)
    try for (release <- List(Some("8"), Some("11"), None)) check(jar, release)
    finally Files.delete(jar)
  }

  /** A JAR that is not multi-release is read through its index under every release. */
  @Test def plainJarThroughItsIndex(): Unit = {
    Assume.assumeTrue(Properties.isJavaAtLeast("17"))
    val classes = javac(cls("p.Base", "public void base() {}"), cls("p.Versioned", "public void v8() {} public static class Nested { public void n8() {} }"), cls("q.NewPackage17", "public void q() {}"))
    val jar = writeJar(Files.createTempFile("oracle-plain", ".jar"), classes, multiRelease = false)
    try for (release <- List(Some("8"), Some("17"), None)) check(jar, release)
    finally Files.delete(jar)
    assertTrue(Files.list(indexes).count() >= 1)
  }
}
