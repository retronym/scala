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

import java.io.{ByteArrayInputStream, Closeable, File => JFile}
import java.net.{URI, URL}
import java.nio.file.{Files, FileSystem, Path => JPath}
import java.util.{EnumSet, LinkedHashMap, Objects}
import java.util.concurrent.ConcurrentHashMap
import javax.tools.{JavaFileManager, JavaFileObject, StandardJavaFileManager, StandardLocation, ToolProvider}
import javax.tools.JavaFileManager.Location
import javax.tools.JavaFileObject.Kind

import scala.collection.mutable
import scala.jdk.CollectionConverters._
import scala.reflect.internal.FatalError
import scala.reflect.io.{AbstractFile, ForeignZipArchive, PlainFile, PlainNioFile, VirtualDirectory, VirtualFile}
import scala.tools.nsc.{CacheManager, CloseableRegistry, Settings}
import scala.tools.nsc.util.ClassPath

/** A classpath that takes its contents from a `javax.tools.JavaFileManager`, the abstraction through
 *  which javac sees files. Archive handling, multi-release JARs and the module image of the JDK are
 *  then those of the file manager, and a tool that already configures one for javac can hand the
 *  same one to this compiler.
 *
 *  A file manager can list the files of a package but not its sub-packages, so the locations are
 *  listed in full, once, on first use. Changes made to a class directory after that are not seen.
 *
 *  Files are expected to be listed in classpath order, as javac's file manager does, so that the
 *  first of several files of the same name is the one that shadows the others.
 *
 *  @param classPath     Consult the `CLASS_PATH` location of the file manager. Left unset, that
 *                       location is the classpath of the running JVM.
 *  @param systemModules Consult the modules of its `SYSTEM_MODULES` location.
 *  @param owned         Whether closing this classpath closes the file manager.
 */
final class JavaFileManagerClassPath(fileManager: JavaFileManager, classPath: Boolean, systemModules: Boolean, owned: Boolean) extends ClassPath with Closeable {
  import JavaFileManagerClassPath._

  private[this] val standard: StandardJavaFileManager = fileManager match {
    case fm: StandardJavaFileManager => fm
    case _ => null
  }

  private[this] val archivesByFileSystem = new ConcurrentHashMap[FileSystem, ForeignZipArchive]
  private[this] val archivesByUri = new ConcurrentHashMap[String, ForeignZipArchive]

  /** A file found in a location, and where it stood in the listing. */
  private final class Listed(val fileName: String, val obj: JavaFileObject, val seq: Int) {
    lazy val file: AbstractFile = {
      val path = pathOf(obj)
      if (path == null) {
        // A file object says nothing of its size, which the classfile parser asks for.
        lazy val bytes = { val in = obj.openInputStream(); try in.readAllBytes() finally in.close() }
        val uri = obj.toUri
        val member = if (uri.getScheme == "jar") uri.getRawSchemeSpecificPart.indexOf("!/") else -1
        if (member >= 0) {
          val archive = archivesByUri.computeIfAbsent(uri.getRawSchemeSpecificPart.substring(0, member), newArchive(_))
          new archive.Member(uri.getRawSchemeSpecificPart.substring(member + 2), () => new ByteArrayInputStream(bytes), () => obj.getLastModified, () => bytes.length)
        }
        else if (uri.getScheme == "file") new PlainFile(new scala.reflect.io.File(new JFile(uri)))
        else new VirtualFile(fileName, obj.getName) {
          override def input = new ByteArrayInputStream(bytes)
          override def lastModified = obj.getLastModified
          override def sizeOption = Some(bytes.length)
        }
      }
      else if (path.getFileSystem.provider.getScheme == "jar") {
        // Zinc records a dependency on a class in a JAR as one on the JAR, which it finds through the type of the file.
        val uriOfArchive = (_: FileSystem) => { val ssp = obj.toUri.getRawSchemeSpecificPart; newArchive(ssp.substring(0, ssp.indexOf("!/"))) }
        val archive = archivesByFileSystem.computeIfAbsent(path.getFileSystem, uriOfArchive(_))
        new archive.Member(path.toString.stripPrefix("/"), () => obj.openInputStream(), () => obj.getLastModified, () => Files.size(path).toInt)
      }
      // A file in a directory is the same file as the one a `DirectoryClassPath` or a source given
      // on the command line would denote, so it has to compare equal to it.
      else if (path.getFileSystem eq java.nio.file.FileSystems.getDefault) new PlainFile(new scala.reflect.io.File(path.toFile))
      else new PlainNioFile(path)
    }
    private def newArchive(uri: String) = new ForeignZipArchive(new JFile(URI.create(uri)))
  }

  /** The files of one package across all locations. */
  private final class Package(val name: String) {
    val subpackages = mutable.LinkedHashSet.empty[String]
    val binaries = new LinkedHashMap[String, Listed]
    val sources = new LinkedHashMap[String, Listed]

    lazy val packageEntries: Seq[PackageEntry] = subpackages.iterator.map(PackageEntryImpl(_)).toVector

    /** TASTy files, and the class files that have no TASTy file next to them in the same classpath entry. */
    lazy val classEntries: Seq[ClassFileEntry] = {
      val seen = mutable.HashSet.empty[String]
      val result = Vector.newBuilder[ClassFileEntry]
      binaries.values.forEach { listed =>
        val required =
          if (listed.fileName.endsWith(".class")) {
            val tasty = binaries.get(FileUtils.classNameToTasty(listed.fileName))
            // A TASTy file of the same name from a later entry does not make this class file redundant.
            tasty == null || (!sameDirectory(listed.obj, tasty.obj) && listed.seq < tasty.seq)
          } else true
        if (required && seen.add(FileUtils.stripClassExtension(listed.fileName)))
          result += ClassFileEntryImpl(listed.file)
      }
      result.result()
    }

    lazy val sourceEntries: Seq[SourceFileEntry] =
      sources.values.iterator.asScala.map(listed => SourceFileEntryImpl(listed.file)).toVector
  }

  private def pathOf(obj: JavaFileObject): JPath =
    if (standard == null) null
    else try standard.asPath(obj) catch { case _: UnsupportedOperationException => null }

  private def sameDirectory(a: JavaFileObject, b: JavaFileObject): Boolean = {
    val pathA = pathOf(a)
    val pathB = pathOf(b)
    if (pathA != null && pathB != null) Objects.equals(pathA.getParent, pathB.getParent)
    else a.toUri.resolve(".") == b.toUri.resolve(".")
  }

  private[this] lazy val index: java.util.HashMap[String, Package] = {
    val packages = new java.util.HashMap[String, Package]
    def packageNamed(name: String): Package = packages.get(name) match {
      case null =>
        val pkg = new Package(name)
        packages.put(name, pkg)
        if (name != ClassPath.RootPackage)
          packageNamed(PackageNameUtils.separatePkgAndClassNames(name)._1).subpackages += name
        pkg
      case pkg => pkg
    }
    packageNamed(ClassPath.RootPackage)

    var seq = 0
    def scan(location: Location, kinds: java.util.Set[Kind], isSource: Boolean, isModule: Boolean): Unit = {
      val files = fileManager.list(location, "", kinds, /* recurse = */ true).iterator
      while (files.hasNext) {
        val obj = files.next()
        val ext = extensionOf(obj)
        val wanted =
          if (isSource) ext == ".scala" || ext == ".java"
          else ext == ".class" || ext == ".tasty"
        if (wanted) {
          val binaryName = fileManager.inferBinaryName(location, obj)
          if (binaryName != null && !(isModule && binaryName == "module-info")) {
            val (packageName, simpleName) = PackageNameUtils.separatePkgAndClassNames(binaryName)
            val fileName = simpleName + ext
            val listed = new Listed(fileName, obj, seq)
            seq += 1
            val pkg = packageNamed(packageName)
            (if (isSource) pkg.sources else pkg.binaries).putIfAbsent(fileName, listed)
          }
        }
      }
    }

    if (systemModules)
      for (modules <- fileManager.listLocationsForModules(StandardLocation.SYSTEM_MODULES).asScala; module <- modules.asScala)
        scan(module, EnumSet.of(Kind.CLASS), isSource = false, isModule = true)
    if (classPath)
      // TASTy files have no `Kind` of their own.
      scan(StandardLocation.CLASS_PATH, EnumSet.of(Kind.CLASS, Kind.OTHER), isSource = false, isModule = false)
    if (fileManager.hasLocation(StandardLocation.SOURCE_PATH))
      scan(StandardLocation.SOURCE_PATH, EnumSet.of(Kind.SOURCE, Kind.OTHER), isSource = true, isModule = false)
    packages
  }

  private[nsc] def hasPackage(pkg: PackageName): Boolean = index.containsKey(pkg.dottedString)

  private[nsc] def packages(inPackage: PackageName): Seq[PackageEntry] = index.get(inPackage.dottedString) match {
    case null => Nil
    case pkg => pkg.packageEntries
  }

  private[nsc] def classes(inPackage: PackageName): Seq[ClassFileEntry] = index.get(inPackage.dottedString) match {
    case null => Nil
    case pkg => pkg.classEntries
  }

  private[nsc] def sources(inPackage: PackageName): Seq[SourceFileEntry] = index.get(inPackage.dottedString) match {
    case null => Nil
    case pkg => pkg.sourceEntries
  }

  private[nsc] def list(inPackage: PackageName): ClassPathEntries = index.get(inPackage.dottedString) match {
    case null => ClassPathEntries.empty
    case pkg => ClassPathEntries(pkg.packageEntries, pkg.classEntries ++ pkg.sourceEntries)
  }

  def findClassFile(className: String): Option[AbstractFile] = {
    val (pkg, simpleName) = PackageNameUtils.separatePkgAndClassNames(className)
    index.get(pkg) match {
      case null => None
      case p => p.binaries.get(simpleName + ".class") match {
        case null => None
        case listed => Some(listed.file)
      }
    }
  }

  private def paths(location: Location): Seq[JPath] =
    if (standard != null && standard.hasLocation(location)) standard.getLocationAsPaths(location).asScala.toList
    else Nil
  private def classPathEntries = if (classPath) paths(StandardLocation.CLASS_PATH) else Nil

  def asURLs: Seq[URL] = classPathEntries.map(_.toUri.toURL)
  def asClassPathStrings: Seq[String] = classPathEntries.map(_.toString)
  def asSourcePathString: String = paths(StandardLocation.SOURCE_PATH).mkString(JFile.pathSeparator)

  def close(): Unit = if (owned) fileManager.close()

  override def toString: String = s"JavaFileManagerClassPath(${asClassPathString})"
}

object JavaFileManagerClassPath {
  /** The values of `-Yclasspath-file-manager`. */
  final val Off = "off"
  final val ClassPathOnly = "classpath"
  final val All = "all"

  /** How much of the classpath comes from a file manager. A tool that supplies one means it to be used. */
  def mode(settings: Settings, supplied: Option[JavaFileManager]): String = {
    val setting = settings.YclasspathFileManager.value
    if (setting == Off && supplied.isDefined) ClassPathOnly else setting
  }

  /** Whether the classes of the JDK also come from the file manager. Its public API cannot select
   *  the API of an older release, which is left to `CtSymClassPath`.
   */
  def coversJdk(settings: Settings, supplied: Option[JavaFileManager]): Boolean =
    mode(settings, supplied) == All && settings.releaseValue.forall(_.toInt == Runtime.version().feature())

  /** The classpath of the file manager supplied by the tool that embeds the compiler, which stays in charge of closing it. */
  def supplied(fileManager: JavaFileManager, systemModules: Boolean): ClassPath =
    new JavaFileManagerClassPath(fileManager, classPath = true, systemModules, owned = false)

  /** Classpaths for the given entries, in order.
   *
   *  One file manager covers each run of consecutive entries that the `CacheManager` considers
   *  stable, and is shared with other compilers through it. The entries in between, typically the
   *  class directories of other projects, get a file manager for this compiler alone, as nothing
   *  tells when the listing of a directory is out of date. Entries that are not files keep their
   *  usual classpath.
   */
  def create(classes: List[AbstractFile], sources: List[AbstractFile], systemModules: Boolean, settings: Settings, registry: CloseableRegistry): List[ClassPath] = {
    val release = settings.releaseValue
    val system = settings.systemPathValue
    val caching = !settings.YdisableFlatCpCaching.value || settings.YforceFlatCpCaching.value

    def owned(classes: List[JPath], sources: List[JPath], systemModules: Boolean): ClassPath = {
      val result = open(classes, sources, release, system, systemModules)
      registry.registerCloseable(result)
      result
    }

    val Shared = 0; val Owned = 1; val Other = 2
    def kind(entry: AbstractFile): Int =
      if (entry.isInstanceOf[VirtualDirectory] || entry.file == null) Other
      else if (caching && registry.cacheManager.isStable(entry.file.toPath)) Shared
      else Owned

    def runs(entries: List[AbstractFile]): List[ClassPath] = entries match {
      case Nil => Nil
      case head :: _ =>
        val k = kind(head)
        val (run, rest) = entries.span(kind(_) == k)
        val paths = run.map(_.file.toPath)
        val classPaths = k match {
          case Shared =>
            registry.acquire(CacheManager.ClasspathFileManager, CacheKey(release), paths)(
              open(paths, Nil, release, None, systemModules = false)) :: Nil
          case Owned => owned(paths, Nil, systemModules = false) :: Nil
          case _ => run.map(ClassPathFactory.newClassPath(_, settings, registry))
        }
        classPaths ::: runs(rest)
    }

    // The image of a JDK does not change, so its listing has no inputs to validate.
    val jdk =
      if (!systemModules) Nil
      else if (!caching) owned(Nil, Nil, systemModules = true) :: Nil
      else registry.acquire(CacheManager.ClasspathFileManager, CacheKey(("system-modules", system)), Nil)(
        open(Nil, Nil, release, system, systemModules = true)) :: Nil
    val sourcePaths = sources.collect { case s if s.file != null => s.file.toPath }
    jdk ::: runs(classes) ::: (if (sourcePaths.isEmpty) Nil else owned(Nil, sourcePaths, systemModules = false) :: Nil)
  }

  private def open(classes: List[JPath], sources: List[JPath], release: Option[String], system: Option[String], systemModules: Boolean): JavaFileManagerClassPath = {
    val compiler = ToolProvider.getSystemJavaCompiler
    if (compiler == null)
      throw new FatalError("-Yclasspath-file-manager needs the Java compiler (module jdk.compiler) at run time")
    val fileManager = compiler.getStandardFileManager(null, null, null)
    // Without `-release`, the base entries of a multi-release JAR are seen, as with the compiler's own JAR handling.
    release.foreach(r => fileManager.handleOption("--multi-release", java.util.Collections.singletonList(r).iterator))
    if (systemModules) system.foreach(home => fileManager.handleOption("--system", java.util.Collections.singletonList(home).iterator))
    if (classes.nonEmpty) fileManager.setLocationFromPaths(StandardLocation.CLASS_PATH, classes.asJava)
    if (sources.nonEmpty) fileManager.setLocationFromPaths(StandardLocation.SOURCE_PATH, sources.asJava)
    new JavaFileManagerClassPath(fileManager, classes.nonEmpty, systemModules, owned = true)
  }

  /** A file manager names an archive member `archive(member)`, and other files by their path.
   *  Short of building its URI, that name is the only way to tell the extension of a file that is
   *  neither a class nor a Java source.
   */
  private def extensionOf(obj: JavaFileObject): String = obj.getKind match {
    case Kind.CLASS => ".class"
    case Kind.SOURCE => ".java"
    case _ =>
      val name = obj.getName
      val end = if (name.endsWith(")")) name.length - 1 else name.length
      val dot = name.lastIndexOf('.', end - 1)
      if (dot < 0) "" else name.substring(dot, end)
  }
}
