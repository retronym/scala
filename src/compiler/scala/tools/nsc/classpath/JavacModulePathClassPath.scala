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
import java.lang.module.ModuleDescriptor
import java.net.{URI, URL}
import java.nio.file.{Files, Path => JPath}
import javax.tools.{JavaFileManager, JavaFileObject, StandardJavaFileManager, StandardLocation, ToolProvider}

import scala.collection.mutable
import scala.jdk.CollectionConverters._
import scala.reflect.io.{AbstractFile, ForeignZipArchive, PlainFile}
import scala.tools.nsc.{CacheManager, CloseableRegistry, Settings}
import scala.tools.nsc.jpms.JpmsClassFileEntry
import scala.tools.nsc.util.ClassPath

/** One entry of the module path, as javac's file manager reads it: a module, or a directory of modules.
 *
 *  The file manager decides what the entry holds and what each module is called. No compilation task is
 *  involved, so no class is read until the compiler asks for it, and an entry that cannot change (a JAR) can
 *  be kept by the cache manager while the entries beside it (class directories) are read again.
 *
 *  The index is built once and not changed, so an entry can be shared between compilers.
 */
final class JavacModulePathEntry(val path: JPath, jarIndexes: Option[JPath] = None) extends Closeable {
  import JavacModulePathEntry._

  // A JAR whose index records what javac calls it as a module. Such a JAR is read through the index, and javac's
  // file manager is not created for it.
  private[this] val index: JarIndex = jarIndexes match {
    case Some(directory) if Files.isRegularFile(path) =>
      val opened = try JarIndex.open(path, directory, false, IndexedJavaFileManager.javacModuleName(_)) catch { case _: java.io.IOException => null }
      if (opened != null && ((opened.flags & JarIndex.MULTI_RELEASE) != 0 || opened.moduleName == null)) { opened.close(); null }
      else opened
    case _ => null
  }

  private[this] lazy val fileManager: StandardJavaFileManager = ToolProvider.getSystemJavaCompiler.getStandardFileManager(null, null, null)

  private[this] val problemsBuffer = mutable.ListBuffer.empty[String]

  /** The modules of the entry, in the order the file manager lists them. */
  val modules: List[Module] =
    if (index != null) readIndexed().toList
    else try {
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
    val declaration = fileManager.getJavaFileForInput(location, "module-info", JavaFileObject.Kind.CLASS) match {
      case null => None
      case obj  => Some { val in = obj.openInputStream(); try in.readAllBytes() finally in.close() }
    }
    val declared =
      try declaration.map(bytes => ModuleDescriptor.read(java.nio.ByteBuffer.wrap(bytes)).name)
      catch { case _: java.lang.module.InvalidModuleDescriptorException => None }
    if (name == null) None
    else if (declared.exists(_ != name)) {
      problemsBuffer += s"module path entry $path: module name ${declared.get} does not match expected name $name"
      None
    } else try {
      val classes = mutable.LinkedHashMap.empty[String, mutable.ArrayBuffer[ClassFileEntry]]
      val archives = mutable.HashMap.empty[java.nio.file.FileSystem, ForeignZipArchive]
      fileManager.list(location, "", java.util.EnumSet.of(JavaFileObject.Kind.CLASS), true).forEach { obj =>
        val (pkg, simpleName) = PackageNameUtils.separatePkgAndClassNames(fileManager.inferBinaryName(location, obj))
        if (simpleName != "module-info")
          classes.getOrElseUpdate(pkg, mutable.ArrayBuffer.empty) += JpmsClassFileEntry(wrap(simpleName + ".class", obj, archives), name)
      }
      // A declaration compiled by javac names only the packages it exports or opens.
      val packages = classes.keysIterator.filter(_ != ClassPath.RootPackage).toSet.asJava
      val descriptor = declaration match {
        case Some(bytes) => ModuleDescriptor.read(java.nio.ByteBuffer.wrap(bytes), () => packages)
        case None        => ModuleDescriptor.newAutomaticModule(name).packages(packages).build()
      }
      val url = fileManager.getLocationAsPaths(location).iterator.next().toUri.toURL
      Some(new Module(name, descriptor, url, classes.iterator.map { case (pkg, entries) => pkg -> entries.toVector }.toMap))
    } catch {
      case e: java.lang.module.InvalidModuleDescriptorException =>
        problemsBuffer += s"module path entry $path: Error reading module: ${e.getMessage}"
        None
      // The name that the file manager derives from a file name need not be a module name.
      case e: IllegalArgumentException =>
        problemsBuffer += s"module path entry $path: Unable to derive module descriptor for ${path.getFileName} (${e.getMessage})"
        None
    }
  }

  private def readIndexed(): Option[Module] = {
    val name = index.moduleName
    val archive = new ForeignZipArchive(path.toFile)
    val modified = path.toFile.lastModified
    try {
      val classes = mutable.LinkedHashMap.empty[String, Vector[ClassFileEntry]]
      var declaration: Option[Array[Byte]] = None
      var pkg = 0
      while (pkg < index.packageCount) {
        val pkgName = index.packageName(pkg)
        if (!pkgName.startsWith("META-INF")) {
          val builder = Vector.newBuilder[ClassFileEntry]
          val first = index.firstEntry(pkg)
          var e = first
          while (e < first + index.entryCount(pkg)) {
            val entry = e
            val fileName = index.entryName(entry)
            if (pkgName.isEmpty && fileName == "module-info.class") declaration = Some(index.read(entry))
            else if (fileName.endsWith(".class")) {
              val inJar = if (pkgName.isEmpty) fileName else pkgName.replace('.', '/') + "/" + fileName
              builder += JpmsClassFileEntry(new archive.Member(inJar, () => new java.io.ByteArrayInputStream(index.read(entry)), () => modified, () => index.size(entry)), name)
            }
            e += 1
          }
          val entries = builder.result()
          if (entries.nonEmpty) classes(pkgName) = entries
        }
        pkg += 1
      }
      val packages = classes.keysIterator.filter(_ != ClassPath.RootPackage).toSet.asJava
      val descriptor = declaration match {
        case Some(bytes) => ModuleDescriptor.read(java.nio.ByteBuffer.wrap(bytes), () => packages)
        case None        => ModuleDescriptor.newAutomaticModule(name).packages(packages).build()
      }
      Some(new Module(name, descriptor, path.toUri.toURL, classes.toMap))
    } catch {
      case e: java.lang.module.InvalidModuleDescriptorException =>
        problemsBuffer += s"module path entry $path: Error reading module: ${e.getMessage}"
        None
      case e: IllegalArgumentException =>
        problemsBuffer += s"module path entry $path: Unable to derive module descriptor for ${path.getFileName} (${e.getMessage})"
        None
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

  def close(): Unit = if (index != null) index.close() else fileManager.close()

  override def toString: String = s"JavacModulePathEntry($path)"
}

object JavacModulePathEntry {
  /** @param descriptor the declaration of the module, or what an automatic module is taken to declare
   *  @param url        where the module is
   *  @param classes    the class files of each package of the module, nested classes included
   */
  final class Module(val name: String, val descriptor: ModuleDescriptor, val url: URL, val classes: Map[String, Vector[ClassFileEntry]]) {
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
final class JavacModulePathClassPath(entries: List[JavacModulePathEntry]) extends ClassPath with NoSourcePaths {
  import JavacModulePathEntry.Module

  private[this] val modules: List[Module] = {
    val seen = mutable.HashSet.empty[String]
    entries.flatMap(_.modules).filter(m => seen.add(m.name))
  }

  /** The declarations of the modules, for resolving the module graph of a run. */
  def descriptors: List[ModuleDescriptor] = modules.map(_.descriptor)

  private[this] val urls: Seq[URL] = modules.map(_.url)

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
    val jarIndexes = Option(settings.YjarIndex.value).filter(_.nonEmpty).map(java.nio.file.Paths.get(_))
    val entries = paths.map { path =>
      if (caching && registry.cacheManager.isStable(path))
        registry.acquire(CacheManager.ClasspathFileManager, CacheKey(("javac-module-path-entry", path, jarIndexes)), List(path))(new JavacModulePathEntry(path, jarIndexes))
      else {
        val entry = new JavacModulePathEntry(path, jarIndexes)
        registry.registerCloseable(entry)
        entry
      }
    }
    entries.flatMap(_.problems).foreach(settings.errorFn)
    new JavacModulePathClassPath(entries)
  }
}
