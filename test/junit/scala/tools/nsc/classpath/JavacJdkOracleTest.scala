package scala.tools.nsc.classpath

import java.nio.file.Files

import org.junit.Assert._
import org.junit.{Assume, Before, Test}

import scala.tools.nsc.Settings

/** The compiler's reading of the JDK under `-release` and `-system`, checked against javac's. */
class JavacJdkOracleTest {
  @Before def needsJava18(): Unit = Assume.assumeTrue("javac says which file a module was read from since Java 18", JavacJdkOracle.isSupported)

  private lazy val emptyDir = Files.createTempDirectory("javac-oracle").toString

  private def differences(args: String*): List[String] = {
    val settings = new Settings(msg => throw new IllegalArgumentException(msg))
    // Not the default class path, which is the working directory.
    settings.processArguments("-classpath" :: emptyDir :: args.toList, processAll = true)
    JavacJdkOracle.differences(settings)
  }
  private def assertSame(args: String*): Unit = assertEquals(args.mkString(" "), "", differences(args: _*).mkString("\n"))

  // The oldest release that the running javac still accepts.
  private def oldestRelease: Int =
    (9 until Runtime.version().feature()).find(r => new JavacJdkOracle.JavacView(List("--release", r.toString)).problems.isEmpty).getOrElse(Runtime.version().feature())

  @Test def runningJdk(): Unit = assertSame()

  @Test def everyRelease(): Unit = {
    val found = for (release <- oldestRelease until Runtime.version().feature(); d <- differences("-release", release.toString)) yield s"-release $release: $d"
    assertEquals("", found.mkString("\n"))
  }

  @Test def releaseOfTheRunningJdk(): Unit = assertSame("-release", Runtime.version().feature().toString)

  @Test def systemOfTheRunningJdk(): Unit = assertSame("-system", sys.props("java.home"))
}
