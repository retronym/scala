package scala.tools.nsc.classpath

import java.nio.file.Files

import org.junit.Assert._
import org.junit.Test

import scala.reflect.internal.util.BatchSourceFile
import scala.tools.nsc.{Global, Settings}

class MacroClassLoaderLifetimeTest {
  import JavacClassPathOracle._

  private def check(policy: String): Unit = {
    val jar = writeJar(Files.createTempFile("macros", ".jar"), javac("p.A" -> "package p; public class A {}", "p.B" -> "package p; public class B {}"), multiRelease = false)
    val settings = new Settings(msg => throw new IllegalArgumentException(msg))
    settings.processArguments(List("-usejavacp", "-Ystop-after:parser", s"-Ymacro-classpath:$jar", s"-Ycache-macro-class-loader:$policy"), processAll = true)
    val global = new Global(settings)
    try {
      def compile(): ClassLoader = {
        val run = new global.Run
        val loader = global.analyzer.defaultMacroClassloader
        loader.loadClass("p.A")
        run.compileSources(List(new BatchSourceFile("a.scala", "class C")))
        loader
      }
      val first = compile()
      val second = compile()
      if (policy == "none") {
        assertNotSame(first, second)
        // The loader of a finished run is closed: it loads nothing more.
        assertThrows(classOf[ClassNotFoundException], () => first.loadClass("p.B"))
      } else assertSame(first, second)
    } finally { global.close(); Files.delete(jar) }
  }

  @Test def anUncachedLoaderIsClosedAtTheEndOfItsRun(): Unit = check("none")
  @Test def aCachedLoaderIsSharedByTheRunsOfACompiler(): Unit = check("last-modified")
}
