package scala.tools.nsc.classpath

import java.io.File
import java.util.Arrays

import scala.reflect.io.AbstractFile
import scala.tools.nsc.{CloseableRegistry, Settings}
import scala.tools.nsc.util.ClassPath

/** Compares two readers of one JAR: every package, every class name, and the bytes of some classes. */
object ClassPathDifferential {
  private def allPackages(cp: ClassPath): List[String] = {
    def loop(pkg: String): List[String] = pkg :: cp.packages(PackageName(pkg)).toList.flatMap(p => loop(p.name))
    loop(ClassPath.RootPackage).sorted
  }

  /** The differences between the JAR read as a zip file and read under the settings that `configure` makes, and how
   *  many classes were compared. `readEvery` reads the bytes of one class in that many.
   */
  def differencesFromZip(jar: File, how: String, readEvery: Int)(configure: Settings => Unit): (List[String], Int) = {
    val registry = new CloseableRegistry
    try {
      def classPath(configured: Boolean): ClassPath = {
        val settings = new Settings
        settings.YclasspathZipfs.value = false
        if (configured) configure(settings)
        ZipAndJarClassPathFactory.create(AbstractFile.getFile(jar), settings, registry)
      }
      val plain = classPath(configured = false)
      val other = classPath(configured = true)
      val out = List.newBuilder[String]
      def same(what: String, expected: Any, actual: Any): Unit = if (expected != actual) out += s"$what: zip $expected, $how $actual"
      // A directory with a dot in its name is no package. Read as a zip, it is listed as one that nothing can be
      // found in; another reader may have it as nested packages. Neither has classes that a compiler can reach.
      val listed = allPackages(plain)
      val unreachable = listed.filter(p => p.nonEmpty && !listed.contains(p.take(math.max(0, p.lastIndexOf('.')))))
      def reachable(p: String) = !unreachable.exists(u => u == p || u.startsWith(p + ".") || p.startsWith(u + "."))
      val packages = listed.filter(reachable)
      same("packages", packages, allPackages(other).filter(reachable))
      var compared = 0
      for (name <- packages) {
        val pkg = PackageName(name)
        same(s"hasPackage $name", plain.hasPackage(pkg), other.hasPackage(pkg))
        val expected = plain.classes(pkg).sortBy(_.fileName)
        val actual = other.classes(pkg).sortBy(_.fileName)
        same(s"files of $name", expected.map(_.fileName), actual.map(_.fileName))
        same(s"names of $name", expected.map(_.name), actual.map(_.name))
        same(s"list of $name", plain.list(pkg).classesAndSources.map(_.name).sorted, other.list(pkg).classesAndSources.map(_.name).sorted)
        same(s"sources of $name", plain.sources(pkg).map(_.name), other.sources(pkg).map(_.name))
        if (expected.map(_.fileName) == actual.map(_.fileName)) for ((e, a) <- expected.zip(actual)) {
          compared += 1
          val className = if (name.isEmpty) e.name else name + "." + e.name
          val byName = (plain.findClassFile(className), other.findClassFile(className))
          same(s"findClassFile $className", byName._1.map(_.name), byName._2.map(_.name))
          same(s"findClass $className", plain.findClass(className).map(_.name), other.findClass(className).map(_.name))
          same(s"size of $className", e.file.sizeOption, a.file.sizeOption)
          if (compared % readEvery == 0 && !Arrays.equals(e.file.toByteArray, a.file.toByteArray)) out += s"bytes of $className"
        }
        same(s"a class that is not in $name", plain.findClassFile(name + ".NoSuchClass$$").isDefined, other.findClassFile(name + ".NoSuchClass$$").isDefined)
      }
      (out.result(), compared)
    } finally registry.close()
  }
}
