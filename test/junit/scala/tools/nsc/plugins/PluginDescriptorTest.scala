package scala.tools.nsc.plugins

import java.nio.file.{Files, Path, StandardCopyOption}
import java.util.jar.{JarEntry, JarOutputStream}

import org.junit.Assert._
import org.junit.Test

import scala.reflect.internal.util.ScalaClassLoader
import scala.reflect.io.{Path => IOPath}

class PluginDescriptorTest {
  private def writeJar(jar: Path, pluginClass: String): Unit = {
    val out = new JarOutputStream(Files.newOutputStream(jar))
    try {
      out.putNextEntry(new JarEntry(Plugin.PluginXML))
      out.write(s"<plugin><name>p</name><classname>$pluginClass</classname></plugin>".getBytes("UTF-8"))
      out.closeEntry()
    } finally out.close()
  }

  // The class is not in the JAR, so the name the descriptor gave is in the failure.
  private def classNamed(jar: Path): String = {
    val loader = new ScalaClassLoader.URLClassLoader(Seq(jar.toUri.toURL), null)
    try Plugin.loadAllFrom(List(List(IOPath(jar.toFile))), Nil, Nil, _ => loader).map(_.failed.get.getMessage).mkString
    finally loader.close()
  }

  /** The descriptor of a plugin JAR is read from the JAR as it is now, not from a copy of the JAR that the JVM kept open. */
  @Test def descriptorOfAReplacedJar(): Unit = {
    val dir = Files.createTempDirectory("plugin-descriptor")
    val jar = dir.resolve("p.jar")
    writeJar(jar, "first.Plugin")
    assertTrue(classNamed(jar), classNamed(jar).contains("first.Plugin"))
    val replacement = dir.resolve("replacement.jar")
    writeJar(replacement, "second.Plugin")
    Files.move(replacement, jar, StandardCopyOption.REPLACE_EXISTING)
    assertTrue(classNamed(jar), classNamed(jar).contains("second.Plugin"))
  }
}
