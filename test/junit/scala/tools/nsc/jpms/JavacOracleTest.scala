package scala.tools.nsc.jpms

import org.junit.Assert._
import org.junit.Test

import scala.tools.nsc.Settings
import scala.tools.nsc.classpath.JavacPlatformClassPath

/** The compiler's own reading of the JDK and of the module options, checked against javac's. */
class JavacOracleTest {
  private lazy val emptyDir = java.nio.file.Files.createTempDirectory("javac-oracle").toString

  private def differences(args: String*): List[String] = {
    val settings = new Settings(msg => throw new IllegalArgumentException(msg))
    // Not the default class path, which is the working directory.
    settings.processArguments("-classpath" :: emptyDir :: args.toList, processAll = true)
    JavacOracle.differences(settings)
  }
  private def assertSame(args: String*): Unit = assertEquals(args.mkString(" "), "", differences(args: _*).mkString("\n"))

  // The oldest release that the running javac still accepts.
  private def oldestRelease: Int =
    (9 until Runtime.version().feature()).find(r => new JavacPlatformClassPath(List("--release", r.toString), None).problems.isEmpty).getOrElse(Runtime.version().feature())

  @Test def runningJdk(): Unit = assertSame()

  @Test def runningJdkModules(): Unit = assertSame("-Yjpms")

  @Test def addModules(): Unit = assertSame("-Yjpms", "--add-modules", "jdk.incubator.vector")

  private def assertSameForEveryRelease(args: String*): Unit = {
    val found = for (release <- oldestRelease until Runtime.version().feature(); d <- differences(args ++ Seq("-release", release.toString): _*)) yield s"-release $release: $d"
    assertEquals("", found.mkString("\n"))
  }

  @Test def everyRelease(): Unit = assertSameForEveryRelease()

  @Test def everyReleaseModules(): Unit = assertSameForEveryRelease("-Yjpms")

  @Test def systemOfTheRunningJdk(): Unit = assertSame("-Yjpms", "-system", sys.props("java.home"))
}
