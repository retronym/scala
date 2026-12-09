package scala.tools.nsc.classpath

import java.net.URLClassLoader
import java.nio.file.{Files, Path}
import java.util.jar.{JarEntry, JarOutputStream}

import org.junit.Assert._
import org.junit.Test

import scala.jdk.CollectionConverters._
import scala.reflect.internal.util.BatchSourceFile
import scala.tools.nsc.reporters.{Reporter, StoreReporter}
import scala.tools.nsc.{Global, Settings}

/** A tool defines its own subclass of `Global` in a class loader below the compiler's, and two such loaders exist
 *  in one JVM. A macro that names a class of the tool must link against the tool that is compiling.
 */
class MacroClassLoaderParentTest {
  private def settings(args: String*): Settings = {
    val s = new Settings(msg => throw new IllegalArgumentException(msg))
    s.processArguments("-usejavacp" :: args.toList, processAll = true)
    s
  }

  private def compile(global: Global, code: String): List[String] = {
    val reporter = global.reporter.asInstanceOf[StoreReporter]
    reporter.reset()
    new global.Run().compileSources(List(new BatchSourceFile("a.scala", code)))
    reporter.infos.toList.map(_.msg)
  }

  private def compileTo(out: Path, code: String, args: String*): Unit = {
    val global = new Global(settings((Seq("-d", out.toString) ++ args): _*), new StoreReporter(new Settings))
    try assertEquals(Nil, compile(global, code)) finally global.close()
  }

  private def jarOf(dir: Path, jar: Path): Path = {
    val out = new JarOutputStream(Files.newOutputStream(jar))
    try {
      val files = Files.walk(dir)
      try files.iterator.asScala.filter(Files.isRegularFile(_)).foreach { f =>
        out.putNextEntry(new JarEntry(dir.relativize(f).iterator.asScala.mkString("/")))
        out.write(Files.readAllBytes(f))
        out.closeEntry()
      } finally files.close()
    } finally out.close()
    jar
  }

  @Test def aMacroLinksAgainstTheToolThatIsCompiling(): Unit = {
    val tool = Files.createTempDirectory("tool")
    val macroClasses = Files.createTempDirectory("macros")
    compileTo(tool, "package tool; class ToolGlobal(s: scala.tools.nsc.Settings, r: scala.tools.nsc.reporters.Reporter) extends scala.tools.nsc.Global(s, r)")
    compileTo(macroClasses,
      """package m
        |import scala.language.experimental.macros
        |import scala.reflect.macros.blackbox.Context
        |object M {
        |  def impl(c: Context): c.Tree = {
        |    val g = c.universe.asInstanceOf[tool.ToolGlobal]
        |    c.universe.Literal(c.universe.Constant(g.getClass.getName))
        |  }
        |  def m: String = macro impl
        |}""".stripMargin, "-cp", tool.toString)
    val macros = jarOf(macroClasses, Files.createTempFile("macros", ".jar"))

    def toolCompiler(): (ClassLoader, Global) = {
      val loader = new URLClassLoader(Array(tool.toUri.toURL), getClass.getClassLoader)
      val s = settings("-cp", macros.toString, s"-Ymacro-classpath:$macros", "-Ycache-macro-class-loader:last-modified", "-Ystop-after:typer")
      val global = loader.loadClass("tool.ToolGlobal").getConstructor(classOf[Settings], classOf[Reporter])
        .newInstance(s, new StoreReporter(s)).asInstanceOf[Global]
      assertSame(loader, global.getClass.getClassLoader)
      (loader, global)
    }
    val (loader1, global1) = toolCompiler()
    val (loader2, global2) = toolCompiler()
    try {
      val use = "object U { val s: String = m.M.m }"
      assertEquals(Nil, compile(global1, use))
      assertEquals(Nil, compile(global2, use))
      assertSame(loader1, global1.findMacroClassLoader().getParent)
      assertSame(loader2, global2.findMacroClassLoader().getParent)
    } finally { global1.close(); global2.close(); Files.delete(macros) }
  }

  // Zinc can make a new class loader for the bridge on each compile.
  @Test def bridgesInDifferentClassLoadersShareAMacroClassLoader(): Unit = {
    val macros = jarOf(Files.createTempDirectory("empty"), Files.createTempFile("macros", ".jar"))
    val bridge = "scala.tools.xsbt."
    def bridgeCompiler(): Global = {
      val compilerLoader = classOf[Global].getClassLoader
      val loader = new ClassLoader(compilerLoader) {
        override def loadClass(name: String, resolve: Boolean): Class[_] = getClassLoadingLock(name).synchronized {
          if (!name.startsWith(bridge)) super.loadClass(name, resolve)
          else Option(findLoadedClass(name)).getOrElse {
            val in = compilerLoader.getResourceAsStream(name.replace('.', '/') + ".class")
            if (in == null) throw new ClassNotFoundException(name)
            val bytes = try in.readAllBytes() finally in.close()
            defineClass(name, bytes, 0, bytes.length)
          }
        }
      }
      val s = settings(s"-Ymacro-classpath:$macros", "-Ycache-macro-class-loader:last-modified")
      val reporter = loader.loadClass(bridge + "DelegatingReporter").getDeclaredConstructors.head
      reporter.setAccessible(true)
      val compiler = loader.loadClass(bridge + "ZincCompiler").getDeclaredConstructors.find(_.getParameterCount == 3).get
      compiler.setAccessible(true)
      val global = compiler.newInstance(s, reporter.newInstance(s, null).asInstanceOf[AnyRef], null).asInstanceOf[Global]
      assertSame(loader, global.getClass.getClassLoader)
      global
    }
    val global1 = bridgeCompiler()
    val global2 = bridgeCompiler()
    try {
      assertSame(global1.findMacroClassLoader(), global2.findMacroClassLoader())
    } finally { global1.close(); global2.close(); Files.delete(macros) }
  }
}
