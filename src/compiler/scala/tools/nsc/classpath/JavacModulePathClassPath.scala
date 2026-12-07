/*
 * Scala (https://www.scala-lang.org)
 *
 * Copyright EPFL and Lightbend, Inc. dba Akka
 *
 * Licensed under Apache License 2.0
 * (http://www.apache.org/licenses/LICENSE-2.0).
 *
 * See the NOTICE file distributed with this work for
 * additional information regarding copyright ownership.
 */

package scala.tools.nsc.classpath

import java.io.{Closeable, File => JFile}
import java.net.{URI, URL}
import java.nio.file.{Files, Path => JPath}
import javax.tools.{JavaFileManager, JavaFileObject, StandardJavaFileManager, StandardLocation, ToolProvider}

import scala.collection.mutable
import scala.jdk.CollectionConverters._
import scala.reflect.io.{AbstractFile, ForeignZipArchive, PlainFile}
import scala.tools.nsc.{CacheManager, CloseableRegistry, Settings}
import scala.tools.nsc.jpms.{JpmsClassFileEntry, JpmsSettings}
import scala.tools.nsc.util.ClassPath

/** One entry of the module path, as javac's file manager reads it: a module, or a directory of modules.
 *
 *  The file manager decides what the entry holds and what each module is called. No compilation task is
 *  involved, so no class is read until the compiler asks for it, and an entry that cannot change (a JAR) can
 *  be kept by the cache manager while the entries beside it (class directories) are read again.
 *
 *  The index is built once and not changed, so an entry can be shared between compilers.
 */
final class JavacModulePathEntry(val path: JPath) extends Closeable {
  import JavacModulePathEntry._

  private[this] val fileManager: StandardJavaFileManager = ToolProvider.getSystemJavaCompiler.getStandardFileManager(null, null, null)

  private[this] val problemsBuffer = mutable.ListBuffer.empty[String]

  /** The modules of the entry, in the order the file manager lists them. */
  val modules: List[Module] =
    try {
      fileManager.setLocationFromPaths(StandardLocation.MODULE_PATH, java.util.Collections.singletonList(path))
      val locations = fileManager.listLocationsForModules(StandardLocation.MODULE_PATH).asScala.iterator.flatMap(_.asScala).toList
      locations.flatMap(read)
    } catch {
      case e @ (_: java.io.IOException | _: IllegalArgumentException | _: IllegalStateException) =>
        problemsBuffer += s"module path entry $path: ${e.getMessage}"
        Nil
    }

  /** What is wrong with the entry, in javac's terms. */
  def problems: List[String] = problemsBuffer.toList

  private def read(location: JavaFileManager.Location): Option[Module] = {
    val name = fileManager.inferModuleName(location)
    // javac names an exploded module in a directory of modules after its directory, and rejects it when it reads
    // the declaration and finds another name.
    val declared = fileManager.getJavaFileForInput(location, "module-info", JavaFileObject.Kind.CLASS) match {
      case null => None
      case obj =>
        val in = obj.openInputStream()
        try Some(java.lang.module.ModuleDescriptor.read(in).name)
        catch { case _: java.lang.module.InvalidModuleDescriptorException => None }
        finally in.close()
    }
    if (name == null) None
    else if (declared.exists(_ != name)) {
      problemsBuffer += s"module path entry $path: module name ${declared.get} does not match expected name $name"
      None
    } else {
      val classes = mutable.LinkedHashMap.empty[String, mutable.ArrayBuffer[ClassFileEntry]]
      val archives = mutable.HashMap.empty[java.nio.file.FileSystem, ForeignZipArchive]
      fileManager.list(location, "", java.util.EnumSet.of(JavaFileObject.Kind.CLASS), true).forEach { obj =>
        val (pkg, simpleName) = PackageNameUtils.separatePkgAndClassNames(fileManager.inferBinaryName(location, obj))
        if (simpleName != "module-info")
          classes.getOrElseUpdate(pkg, mutable.ArrayBuffer.empty) += JpmsClassFileEntry(wrap(simpleName + ".class", obj, archives), name)
      }
      Some(new Module(name, classes.iterator.map { case (pkg, entries) => pkg -> entries.toVector }.toMap))
    }
  }

  private def wrap(fileName: String, obj: JavaFileObject, archives: mutable.HashMap[java.nio.file.FileSystem, ForeignZipArchive]): AbstractFile = {
    val path = fileManager.asPath(obj)
    if (path.getFileSystem eq java.nio.file.FileSystems.getDefault) new PlainFile(new scala.reflect.io.File(path.toFile))
    else {
      // A class of a JAR. Zinc finds the JAR through the type of the file.
      val archive = archives.getOrElseUpdate(path.getFileSystem, {
        val ssp = obj.toUri.getRawSchemeSpecificPart
        new ForeignZipArchive(new JFile(URI.create(ssp.substring(0, ssp.indexOf("!/")))))
      })
      new archive.Member(path.toString.stripPrefix("/"), () => obj.openInputStream(), () => obj.getLastModified, () => Files.size(path).toInt)
    }
  }

  def close(): Unit = fileManager.close()

  override def toString: String = s"JavacModulePathEntry($path)"
}

object JavacModulePathEntry {
  /** @param classes the class files of each package of the module, nested classes included */
  final class Module(val name: String, val classes: Map[String, Vector[ClassFileEntry]]) {
    /** Every package that holds a class or another package, with the packages directly inside it. */
    val subpackages: Map[String, Set[String]] = {
      val result = mutable.HashMap.empty[String, Set[String]]
      def enter(pkg: String): Unit = if (pkg != ClassPath.RootPackage) {
        val parent = PackageNameUtils.separatePkgAndClassNames(pkg)._1
        val known = result.getOrElse(parent, Set.empty)
        if (!known(pkg)) {
          result(parent) = known + pkg
          enter(parent)
        }
      }
      classes.keysIterator.foreach(enter)
      result.toMap
    }
    def hasPackage(pkg: String): Boolean = classes.contains(pkg) || subpackages.contains(pkg)
  }
}

/** The classes of the module path, each tagged with its module.
 *
 *  As on javac's module path, the first module of a name hides later ones.
 */
final class JavacModulePathClassPath(entries: List[JavacModulePathEntry], urls: Seq[URL]) extends ClassPath with NoSourcePaths {
  import JavacModulePathEntry.Module

  private[this] val modules: List[Module] = {
    val seen = mutable.HashSet.empty[String]
    entries.flatMap(_.modules).filter(m => seen.add(m.name))
  }

  def moduleNames: List[String] = modules.map(_.name)

  private[nsc] def hasPackage(pkg: PackageName): Boolean = modules.exists(_.hasPackage(pkg.dottedString))

  private[nsc] def packages(inPackage: PackageName): Seq[PackageEntry] = {
    val name = inPackage.dottedString
    modules.iterator.flatMap(_.subpackages.getOrElse(name, Set.empty)).toSet.iterator.map(PackageEntryImpl(_)).toVector
  }

  private[nsc] def classes(inPackage: PackageName): Seq[ClassFileEntry] = {
    val name = inPackage.dottedString
    modules.iterator.flatMap(_.classes.getOrElse(name, Vector.empty)).toVector
  }

  private[nsc] def list(inPackage: PackageName): ClassPathEntries = ClassPathEntries(packages(inPackage), classes(inPackage))

  def findClassFile(className: String): Option[AbstractFile] = {
    val (pkg, simpleName) = PackageNameUtils.separatePkgAndClassNames(className)
    val fileName = simpleName + ".class"
    modules.iterator.flatMap(_.classes.getOrElse(pkg, Vector.empty)).collectFirst { case entry if entry.file.name == fileName => entry.file }
  }

  def asURLs: Seq[URL] = urls
  def asClassPathStrings: Seq[String] = urls.flatMap(u => if (u.getProtocol == "file") Some(new JFile(u.toURI).getPath) else None)

  override def toString: String = s"JavacModulePathClassPath(${entries.map(_.path).mkString(JFile.pathSeparator)})"
}

object JavacModulePathClassPath {
  /** Each entry is kept by the cache manager if it says the entry is stable, and read for this compiler alone otherwise. */
  def apply(settings: Settings, registry: CloseableRegistry): JavacModulePathClassPath = {
    val caching = !settings.YdisableFlatCpCaching.value || settings.YforceFlatCpCaching.value
    val paths = settings.modulePath.value.split(JFile.pathSeparator).iterator.filter(_.nonEmpty).map(java.nio.file.Paths.get(_)).toList
    val entries = paths.map { path =>
      if (caching && registry.cacheManager.isStable(path))
        registry.acquire(CacheManager.ClasspathFileManager, CacheKey(("javac-module-path-entry", path)), List(path))(new JavacModulePathEntry(path))
      else {
        val entry = new JavacModulePathEntry(path)
        registry.registerCloseable(entry)
        entry
      }
    }
    entries.flatMap(_.problems).foreach(settings.errorFn)
    new JavacModulePathClassPath(entries, JpmsSettings.moduleUrls(settings))
  }
}
