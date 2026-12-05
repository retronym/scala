package scala.tools.nsc
package classpath

import org.junit.Assert._
import org.junit.Assume.assumeTrue
import org.junit.Test

import scala.tools.nsc.util.ClassPath

class JavacPlatformClassPathTest {

  private def withClassPath[T](options: String*)(op: JavacPlatformClassPath => T): T = {
    val cp = new JavacPlatformClassPath(options.toList, None)
    try op(cp) finally cp.close()
  }

  private def classVersion(cp: ClassPath, name: String): Int = {
    val bytes = cp.findClassFile(name).get.toByteArray
    ((bytes(6) & 0xff) << 8) | (bytes(7) & 0xff)
  }

  private def packagesIn(cp: ClassPath, pkg: String) = cp.packages(pkg).map(_.name)

  @Test def runningJdk(): Unit = withClassPath() { cp =>
    assertEquals(Nil, cp.problems)
    assertTrue(packagesIn(cp, "").contains("java"))
    assertTrue(packagesIn(cp, "java").contains("java.util"))
    assertTrue(cp.classes("java.util").exists(_.name == "Map"))
    assertFalse(cp.classes("java.util").exists(_.name.contains("$")))
    assertEquals(Runtime.version().feature() + 44, classVersion(cp, "java.lang.String"))
    assertEquals("Map$Entry.class", cp.findClassFile("java.util.Map$Entry").get.name)
    assertTrue(cp.findClassFile("java.lang.invoke.MethodHandles$Lookup$ClassOption").isDefined)
    assertTrue(cp.findClassFile("java.util.NoSuchClass").isEmpty)
  }

  @Test def modulesAndExports(): Unit = withClassPath() { cp =>
    val exports = cp.exportedPackages
    assertTrue(exports("java.base")("java.util"))
    assertTrue(exports("jdk.unsupported")("sun.misc"))
    // Not exported, and still found: class files of exported packages refer to it.
    assertFalse(exports("java.base")("sun.nio.ch"))
    assertTrue(cp.findClassFile("sun.nio.ch.DirectBuffer").isDefined)
    assertEquals("java.base", cp.moduleOfPackage("sun.nio.ch"))
    assertEquals("java.sql", cp.moduleOfPackage("java.sql"))
    assertTrue(cp.classes("java.sql").forall(_.jpmsModuleName == "java.sql"))
  }

  @Test def release(): Unit = {
    assumeTrue(Runtime.version().feature() > 17)
    withClassPath("--release", "17") { cp =>
      assertEquals(Nil, cp.problems)
      // Introduced in Java 21.
      assertTrue(cp.findClassFile("java.util.SequencedCollection").isEmpty)
      assertFalse(cp.classes("java.util").exists(_.name == "SequencedCollection"))
      val string = cp.findClassFile("java.lang.String").get
      assertEquals("String.sig", string.name)
      assertTrue(string.toByteArray.length > 0)
      assertTrue(cp.findClassFile("java.util.Map$Entry").isDefined)
    }
    withClassPath()(cp => assertTrue(cp.findClassFile("java.util.SequencedCollection").isDefined))
  }

  @Test def moduleGraph(): Unit = {
    withClassPath() { cp =>
      assertTrue(cp.hasPackage("java.sql"))
      // An incubator module is not resolved by default.
      assertFalse(cp.hasPackage("jdk.incubator.vector"))
    }
    withClassPath("--limit-modules", "java.base") { cp =>
      assertFalse(cp.hasPackage("java.sql"))
      assertTrue(cp.hasPackage("java.util"))
    }
    withClassPath("--add-modules", "ALL-SYSTEM") { cp =>
      assertTrue(cp.classes("jdk.incubator.vector").nonEmpty)
      assertTrue(cp.findClassFile("jdk.internal.vm.vector.VectorSupport").isDefined)
    }
  }

  @Test def optionsFromSettings(): Unit = {
    def options(args: String*) = {
      val settings = new Settings(msg => throw new IllegalArgumentException(msg))
      settings.processArguments(args.toList, processAll = true)
      JavacPlatformClassPath.options(settings)
    }
    assertEquals(List("--add-modules", "ALL-SYSTEM"), options())
    // The module options are an error without -Yjpms, and are not passed on.
    assertEquals(List("--add-modules", "ALL-SYSTEM"), options("--module-path", "mods"))
    assertEquals(
      List("--module-path", "mods", "--limit-modules", "java.base,m", "--patch-module", "m=patch", "--add-modules", "ALL-SYSTEM,ALL-MODULE-PATH"),
      options("-Yjpms", "--module-path", "mods", "--limit-modules", "java.base,m", "--patch-module", "m=patch", "--add-exports", "m/p=ALL-UNNAMED"))
  }

  @Test def optionsThatJavacRejects(): Unit = {
    withClassPath("--release", "17", "--add-exports", "java.base/sun.nio.ch=ALL-UNNAMED") { cp =>
      assertTrue(cp.problems.toString, cp.problems.exists(_.contains("--release")))
    }
    withClassPath("--no-such-option")(cp => assertTrue(cp.problems.nonEmpty))
  }
}
