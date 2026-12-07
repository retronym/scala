package scala.tools.nsc.classpath

import java.io.File
import java.nio.file.Files
import javax.tools.{JavaFileObject, StandardLocation, ToolProvider}

import org.junit.Assert._
import org.junit.Test

import scala.jdk.CollectionConverters._
import scala.tools.nsc.{CloseableRegistry, Settings}
import scala.tools.nsc.util.ClassPath

class JarIndexClassPathTest {
  private def libraryJar: File = {
    val url = classOf[Option[_]].getProtectionDomain.getCodeSource.getLocation
    val file = new File(url.toURI)
    if (file.isFile) file
    else {
      // The build's tests run from class directories: pack one into a JAR.
      val jar = Files.createTempFile("library", ".jar").toFile
      val out = new java.util.jar.JarOutputStream(new java.io.FileOutputStream(jar))
      val root = file.toPath
      try Files.walk(root).filter(Files.isRegularFile(_)).forEach { p =>
        out.putNextEntry(new java.util.zip.ZipEntry(root.relativize(p).toString.replace(File.separatorChar, '/')))
        Files.copy(p, out)
        out.closeEntry()
      } finally out.close()
      jar
    }
  }

  private def allPackages(cp: ClassPath): List[String] = {
    def loop(pkg: String): List[String] = pkg :: cp.packages(PackageName(pkg)).toList.flatMap(p => loop(p.name))
    loop(ClassPath.RootPackage).sorted
  }

  @Test def sameClassesAsTheZipArchive(): Unit = {
    val jar = libraryJar
    val dir = Files.createTempDirectory("jar-index")
    val registry = new CloseableRegistry
    try {
      def classPath(index: Boolean): ClassPath = {
        val settings = new Settings
        if (index) settings.YjarIndex.value = dir.toString
        ZipAndJarClassPathFactory.create(scala.reflect.io.AbstractFile.getFile(jar), settings, registry)
      }
      val plain = classPath(index = false)
      val indexed = classPath(index = true)
      assertTrue(indexed.toString, indexed.isInstanceOf[JarIndexClassPath])
      // A second compiler reads the index that the first one wrote.
      assertTrue(Files.list(dir).count() == 1)
      val packages = allPackages(plain)
      assertTrue(packages.contains("scala.collection.immutable"))
      assertEquals(packages, allPackages(indexed))
      for (pkg <- packages) {
        val expected = plain.classes(PackageName(pkg)).map(_.fileName).sorted
        assertEquals(pkg, expected, indexed.classes(PackageName(pkg)).map(_.fileName).sorted)
      }
      val expected = plain.findClassFile("scala.Option").get
      val actual = indexed.findClassFile("scala.Option").get
      assertArrayEquals(expected.toByteArray, actual.toByteArray)
      assertEquals(expected.sizeOption, actual.sizeOption)
      assertEquals(Seq(jar.getPath), indexed.asClassPathStrings)
    } finally registry.close()
  }

  @Test def theCacheManagerSuppliesTheDirectory(): Unit = {
    val jar = libraryJar
    val dir = Files.createTempDirectory("jar-index")
    val manager = new scala.tools.nsc.DefaultCacheManager(-1) {
      override def jarIndexDirectory: Option[java.nio.file.Path] = Some(dir)
    }
    val registry = new CloseableRegistry(manager)
    try {
      val classPath = ZipAndJarClassPathFactory.create(scala.reflect.io.AbstractFile.getFile(jar), new Settings, registry)
      assertTrue(classPath.toString, classPath.isInstanceOf[JarIndexClassPath])
      assertTrue(Files.list(dir).count() == 1)
      // Everything that reads the JAR as a module shares one index.
      val first = JarIndexes.leaseModule(registry, jar.toPath, dir)
      val second = JarIndexes.leaseModule(new CloseableRegistry(manager), jar.toPath, dir)
      assertNotNull(first)
      assertSame(first, second)
      // The name javac derives: from the manifest of the library's JAR, or from the name of the JAR packed for this test.
      assertTrue(first.moduleName, first.moduleName == "scala.library" || first.moduleName.startsWith("library"))
    } finally { registry.close(); manager.close() }
  }

  @Test def javacCompilesAgainstTheIndex(): Unit = {
    val jar = libraryJar
    val dir = Files.createTempDirectory("jar-index")
    val out = Files.createTempDirectory("jar-index-out")
    val source = Files.createTempDirectory("jar-index-src").resolve("Hello.java")
    Files.writeString(source, "public class Hello { scala.Option<String> o = scala.Option.apply(null); int n = o.toList().size(); }")
    val compiler = ToolProvider.getSystemJavaCompiler
    val standard = compiler.getStandardFileManager(null, null, null)
    standard.setLocationFromPaths(StandardLocation.CLASS_OUTPUT, java.util.List.of(out))
    val fileManager = new IndexedJavaFileManager(standard, java.util.List.of(jar.toPath), dir, null)
    try {
      val listed = fileManager.list(StandardLocation.CLASS_PATH, "scala", java.util.EnumSet.of(JavaFileObject.Kind.CLASS), false).asScala
      assertTrue(listed.exists(f => fileManager.inferBinaryName(StandardLocation.CLASS_PATH, f) == "scala.Option"))
      val ok = compiler.getTask(null, fileManager, null, java.util.List.of("-proc:none"), null, standard.getJavaFileObjects(source)).call()
      assertTrue(ok)
      assertTrue(Files.exists(out.resolve("Hello.class")))
    } finally fileManager.close()
  }
}
