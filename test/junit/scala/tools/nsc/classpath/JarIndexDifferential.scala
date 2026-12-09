package scala.tools.nsc.classpath

import java.io.File
import java.nio.file.{Files, Path}
import java.util.Arrays

import scala.reflect.io.AbstractFile
import scala.tools.nsc.{CloseableRegistry, Settings}
import scala.tools.nsc.util.ClassPath

/** What a JAR's class path says when read through its index and when read as a zip file. They must agree.
 *
 *  Run as a program over any JARs: `junit/Test/runMain scala.tools.nsc.classpath.JarIndexDifferential a.jar b.jar`.
 */
object JarIndexDifferential {
  private def allPackages(cp: ClassPath): List[String] = {
    def loop(pkg: String): List[String] = pkg :: cp.packages(PackageName(pkg)).toList.flatMap(p => loop(p.name))
    loop(ClassPath.RootPackage).sorted
  }

  /** The differences, and how many classes were compared. `readEvery` reads the bytes of one class in that many. */
  def differences(jar: File, indexDirectory: Path, readEvery: Int = 50, pack: Boolean = false): (List[String], Int) =
    differencesFromZip(jar, "index", readEvery) { settings =>
      settings.YjarIndex.value = indexDirectory.toString
      if (pack) settings.YjarIndexPack.value = true
    }

  /** As `differences`, between the JAR read as a zip file and read under the settings that `configure` makes. */
  def differencesFromZip(jar: File, other: String, readEvery: Int)(configure: Settings => Unit): (List[String], Int) = {
    val registry = new CloseableRegistry
    try {
      def classPath(index: Boolean): ClassPath = {
        val settings = new Settings
        settings.YclasspathZipfs.value = false
        if (index) configure(settings)
        ZipAndJarClassPathFactory.create(AbstractFile.getFile(jar), settings, registry)
      }
      val plain = classPath(index = false)
      val indexed = classPath(index = true)
      val out = List.newBuilder[String]
      def same(what: String, expected: Any, actual: Any): Unit = if (expected != actual) out += s"$what: zip $expected, $other $actual"
      // A directory with a dot in its name is no package. Read as a zip, it is listed as one that nothing can be
      // found in; the index has it as nested packages. Neither has classes that a compiler can reach.
      val listed = allPackages(plain)
      val unreachable = listed.filter(p => p.nonEmpty && !listed.contains(p.take(math.max(0, p.lastIndexOf('.')))))
      def reachable(p: String) = !unreachable.exists(u => u == p || u.startsWith(p + ".") || p.startsWith(u + "."))
      val packages = listed.filter(reachable)
      same("packages", packages, allPackages(indexed).filter(reachable))
      var compared = 0
      for (name <- packages) {
        val pkg = PackageName(name)
        same(s"hasPackage $name", plain.hasPackage(pkg), indexed.hasPackage(pkg))
        val expected = plain.classes(pkg).sortBy(_.fileName)
        val actual = indexed.classes(pkg).sortBy(_.fileName)
        same(s"files of $name", expected.map(_.fileName), actual.map(_.fileName))
        same(s"names of $name", expected.map(_.name), actual.map(_.name))
        same(s"list of $name", plain.list(pkg).classesAndSources.map(_.name).sorted, indexed.list(pkg).classesAndSources.map(_.name).sorted)
        same(s"sources of $name", plain.sources(pkg).map(_.name), indexed.sources(pkg).map(_.name))
        if (expected.map(_.fileName) == actual.map(_.fileName)) for ((e, a) <- expected.zip(actual)) {
          compared += 1
          val className = if (name.isEmpty) e.name else name + "." + e.name
          val byName = (plain.findClassFile(className), indexed.findClassFile(className))
          same(s"findClassFile $className", byName._1.map(_.name), byName._2.map(_.name))
          same(s"findClass $className", plain.findClass(className).map(_.name), indexed.findClass(className).map(_.name))
          same(s"size of $className", e.file.sizeOption, a.file.sizeOption)
          if (compared % readEvery == 0 && !Arrays.equals(e.file.toByteArray, a.file.toByteArray)) out += s"bytes of $className"
        }
        same(s"a class that is not in $name", plain.findClassFile(name + ".NoSuchClass$$").isDefined, indexed.findClassFile(name + ".NoSuchClass$$").isDefined)
      }
      (out.result(), compared)
    } finally registry.close()
  }

  def main(args: Array[String]): Unit = {
    val dir = Files.createTempDirectory("jar-index-differential")
    var failed = false
    // `-Ddifferential.pack=true`: through one pack of the indexes.
    val pack = java.lang.Boolean.getBoolean("differential.pack")
    for (arg <- args) {
      val (diffs, compared) = differences(new File(arg), dir, readEvery = 1, pack)
      println(s"$arg: $compared classes compared, ${diffs.size} differences")
      diffs.take(20).foreach(d => println("  " + d))
      failed ||= diffs.nonEmpty
    }
    if (failed) sys.exit(1)
  }
}
