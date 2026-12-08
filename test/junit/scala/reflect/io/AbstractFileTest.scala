package scala.reflect.io

import java.nio.file.Files

import org.junit.{Assert, Test}
import org.junit.Assert.{assertEquals, assertNull, assertTrue}
import org.junit.runner.RunWith
import org.junit.runners.JUnit4

import scala.tools.testkit.TempDir

@RunWith(classOf[JUnit4])
class AbstractFileTest {
  @Test
  def handleURLEscapedCharacters(): Unit = {
    val tempDir = TempDir.createTempDir().toPath
    val scalaPath = tempDir.resolve("this is a file$.scala")
    Files.createFile(scalaPath)
    val scalaFile = scalaPath.toFile

    try {
      val fileFromURLPath = new java.io.File(scalaFile.toURI.toURL.getPath)
      Assert.assertTrue(!fileFromURLPath.exists())
      val scalacFile = AbstractFile.getURL(scalaFile.toURI.toURL)
      Assert.assertTrue(scalacFile.file.exists())
    } finally {
      Files.deleteIfExists(scalaPath)
      Files.deleteIfExists(tempDir)
    }
  }

  @Test def getDirectoryOfAClassPathEntry(): Unit = {
    val dir = java.nio.file.Files.createTempDirectory("getDirectory")
    val jar = java.nio.file.Files.createFile(dir.resolve("a.jar"))
    val text = java.nio.file.Files.createFile(dir.resolve("a.txt"))
    val dirNamedAsAJar = java.nio.file.Files.createDirectory(dir.resolve("classes.jar"))
    def both(path: java.nio.file.Path): AbstractFile = {
      val file = AbstractFile.getDirectory(new File(path.toFile))
      val byFactory = scala.tools.nsc.settings.DefaultPathFactory.getDirectory(path.toString)
      assertEquals(Option(file).map(_.getClass), Option(byFactory).map(_.getClass))
      file
    }
    try {
      assertTrue(both(jar).isInstanceOf[ZipArchive])
      assertTrue(both(dirNamedAsAJar).isInstanceOf[PlainFile])
      assertTrue(both(dirNamedAsAJar).isDirectory)
      assertTrue(both(dir).isInstanceOf[PlainFile])
      assertNull(both(text))
      assertNull(both(dir.resolve("missing.jar")))
      assertNull(both(dir.resolve("missing")))
    } finally List(jar, text, dirNamedAsAJar, dir).foreach(java.nio.file.Files.delete)
  }
}
