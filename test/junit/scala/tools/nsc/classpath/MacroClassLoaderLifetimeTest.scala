package scala.tools.nsc.classpath

import java.nio.file.{Files, Path}
import java.util.jar.{JarEntry, JarOutputStream}

import org.junit.Assert._
import org.junit.Test

import scala.reflect.internal.util.BatchSourceFile
import scala.tools.asm.{ClassWriter, Opcodes}
import scala.tools.nsc.{Global, Settings}

class MacroClassLoaderLifetimeTest {
  // A JAR of two empty classes, p.A and p.B.
  private def jarOfTwoClasses(): Path = {
    val jar = Files.createTempFile("macros", ".jar")
    val out = new JarOutputStream(Files.newOutputStream(jar))
    try for (name <- List("p/A", "p/B")) {
      val cw = new ClassWriter(0)
      cw.visit(Opcodes.V1_8, Opcodes.ACC_PUBLIC, name, null, "java/lang/Object", null)
      cw.visitEnd()
      out.putNextEntry(new JarEntry(name + ".class"))
      out.write(cw.toByteArray)
      out.closeEntry()
    } finally out.close()
    jar
  }

  private def check(policy: String): Unit = {
    val jar = jarOfTwoClasses()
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
