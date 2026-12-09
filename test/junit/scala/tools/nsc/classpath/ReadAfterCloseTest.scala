package scala.tools.nsc.classpath

import org.junit.Assert._
import org.junit.{Assume, Test}

import scala.tools.nsc.{Global, Settings}
import scala.util.Properties

/** A class or a package of the JDK can be completed after its compiler is closed, as one of a JAR can be. */
class ReadAfterCloseTest {
  private def completesAfterClose(className: String, args: String*): Unit = {
    val settings = new Settings(msg => throw new IllegalArgumentException(msg))
    settings.processArguments("-usejavacp" :: args.toList, processAll = true)
    val global = new Global(settings)
    new global.Run
    val sym = global.rootMirror.getClassIfDefined(className)
    assertNotEquals(global.NoSymbol, sym)
    val pkg = global.rootMirror.getPackageIfDefined("java.util.zip")
    assertNotEquals(global.NoSymbol, pkg)
    global.close()
    Thread.sleep(2500) // past scalac.filebasedcache.defer.close.ms
    assertTrue(sym.info.decls.nonEmpty)
    assertTrue(pkg.info.decls.nonEmpty)
  }

  @Test def jdkClassUnderRelease(): Unit = {
    Assume.assumeTrue(Properties.isJavaAtLeast("17"))
    completesAfterClose("java.util.concurrent.ConcurrentSkipListMap", "-release", "11")
  }

  @Test def jdkClassUnderSystem(): Unit = {
    Assume.assumeTrue(Properties.isJavaAtLeast("9"))
    completesAfterClose("java.util.concurrent.ConcurrentSkipListMap", "-system", sys.props("java.home"))
  }

  @Test def jdkClass(): Unit = completesAfterClose("java.util.concurrent.ConcurrentSkipListMap")
}
