package scala.tools.nsc.classpath

import java.io.File
import java.nio.file.{Files, Path}

import scala.tools.nsc.Settings
import scala.tools.nsc.util.ClassPath

/** What a JAR's class path says when read through its index and when read as a zip file. They must agree.
 *
 *  Run as a program over any JARs: `junit/Test/runMain scala.tools.nsc.classpath.JarIndexDifferential a.jar b.jar`.
 */
object JarIndexDifferential {
  /** The differences, and how many classes were compared. `readEvery` reads the bytes of one class in that many. */
  def differences(jar: File, indexDirectory: Path, readEvery: Int = 50, pack: Boolean = false): (List[String], Int) =
    differencesFromZip(jar, "index", readEvery) { settings =>
      settings.YjarIndex.value = indexDirectory.toString
      if (pack) settings.YjarIndexPack.value = true
    }

  /** As `differences`, between the JAR read as a zip file and read under the settings that `configure` makes. */
  def differencesFromZip(jar: File, other: String, readEvery: Int)(configure: Settings => Unit): (List[String], Int) =
    ClassPathDifferential.differencesFromZip(jar, other, readEvery)(configure)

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
