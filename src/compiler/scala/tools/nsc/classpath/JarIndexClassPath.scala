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

import java.io.{ByteArrayInputStream, Closeable, File, InputStream, IOException}
import java.net.URL
import java.nio.file.attribute.BasicFileAttributes
import java.nio.file.{Path => JPath, Paths}
import java.util.concurrent.ConcurrentHashMap

import scala.reflect.io.{AbstractFile, ForeignZipArchive}
import scala.tools.nsc.{CloseableRegistry, Settings}
import scala.tools.nsc.util.{ClassRepresentation, EfficientClassPath}

/** The classes of a JAR, found through its [[JarIndex]].
 *
 *  Creating one reads nothing of the index. The JAR is not opened until a class file is read, and its central
 *  directory is never read: the index was written from it and is valid for the JAR's size and modification time.
 */
final class JarIndexClassPath(index: JarIndex, jar: File) extends EfficientClassPath with NoSourcePaths with KnowsItsPackages with Closeable {
  // Zinc finds the JAR of a class through the type of its file.
  private[this] val jarModified = index.jarLastModified
  private[this] val archive = new ForeignZipArchive(jar, new ForeignZipArchive.Reader {
    def input(entry: Int): InputStream = new ByteArrayInputStream(index.read(entry))
    def size(entry: Int): Int = index.size(entry)
    def lastModified: Long = jarModified
  })
  private[this] val listed = new ConcurrentHashMap[String, Vector[ClassFileEntry]]

  private[nsc] def hasPackage(pkg: PackageName): Boolean = index.packageIndex(pkg.dottedString) >= 0

  private[nsc] def packageHashCount: Int = if (index.hasPackageHashes) index.packageCount else -1
  private[nsc] def foreachPackageHash(f: Int => Unit): Unit = {
    var slot = 0
    val slots = index.slotCount
    while (slot < slots) { if (index.slotPackage(slot) >= 0) f(index.slotHash(slot)); slot += 1 }
  }

  /** A reader of the index of this JAR for a class loader, which closes it. None for a JAR whose manifest lists
   *  others, which a `URLClassLoader` follows.
   */
  private[nsc] def indexForClassLoader: Option[JarIndex] = if (index.classPath().isEmpty) Some(index.duplicate()) else None

  private[nsc] def packages(inPackage: PackageName): Seq[PackageEntry] = {
    val name = inPackage.dottedString
    packagesOf(name, index.packageIndex(name))
  }

  // Asked of every JAR that has the package, for each package a compiler opens: most have one subpackage or none.
  private def packagesOf(name: String, pkg: Int): Seq[PackageEntry] = {
    val count = if (pkg < 0) 0 else index.subpackageCount(pkg)
    if (count == 0) Nil
    else {
      val prefix = if (name.isEmpty) "" else name + "."
      val first = index.firstSubpackage(pkg)
      var result: List[PackageEntry] = Nil
      var i = count - 1
      while (i >= 0) {
        val simple = index.packageSimpleName(first + i)
        // As for a JAR read without an index: `META-INF` and its like are directories, and not packages.
        if (FileUtils.mayBeValidPackage(simple)) result ::= PackageEntryImpl(prefix + simple)
        i -= 1
      }
      result
    }
  }

  private[nsc] def classes(inPackage: PackageName): Seq[ClassFileEntry] = {
    val name = inPackage.dottedString
    classesOf(name, index.packageIndex(name))
  }

  // Most JARs of a class path lack most packages, which is not worth an entry in the map of each.
  private def classesOf(name: String, pkg: Int): Seq[ClassFileEntry] =
    if (pkg < 0) Vector.empty
    else {
      val cached = listed.get(name)
      if (cached != null) cached
      else {
        val first = index.firstEntry(pkg)
        val builder = Vector.newBuilder[ClassFileEntry]
        val prefix = pathPrefix(name)
        var e = first
        while (e < first + index.entryCount(pkg)) {
          // The name of any other file is not decoded. Where a class file has a TASTy file beside it, the TASTy
          // file is the class to a compiler, as it is in a JAR read without an index.
          // A pickle written by `-Ypickle-write` is the class to a compiler that reads the output of a pipelined build.
          val kind = index.kind(e)
          if (kind == JarIndex.TASTY_FILE) builder += classFile(prefix, index.entryName(e), ".tasty", e)
          else if (kind == JarIndex.SIG_FILE) builder += classFile(prefix, index.entryName(e), ".sig", e)
          else if (index.isClass(e) && !index.hasTastySibling(pkg, e)) builder += classFile(prefix, index.entryName(e), ".class", e)
          e += 1
        }
        val result = builder.result()
        val raced = listed.putIfAbsent(name, result)
        if (raced != null) raced else result
      }
    }

  private def pathPrefix(pkg: String): String = if (pkg.isEmpty) "" else pkg.replace('.', '/') + "/"

  private def classFile(pathPrefix: String, className: String, extension: String, entry: Int): ClassFileEntry =
    new ClassFile(pathPrefix, className, extension, entry)

  /** A class of this JAR. The index has the name of the class apart from its extension.
   *
   *  A listing creates one for every class of a package, and a class that an earlier class path entry also has is
   *  never read. So the file, with its path, is not made until it is asked for.
   */
  private final class ClassFile(pathPrefix: String, val name: String, extension: String, entry: Int) extends ClassFileEntry {
    private[this] var made: Some[AbstractFile] = null
    def fileName: String = name + extension
    def binary: Option[AbstractFile] = {
      // Two threads may each make one. Either will do.
      var result = made
      if (result == null) {
        val fileName = name + extension
        result = Some(new archive.Member(fileName, pathPrefix + fileName, entry))
        made = result
      }
      result
    }
    def file: AbstractFile = binary.get
    def source: Option[AbstractFile] = None
    override def toString: String = s"ClassFileEntry($jar($pathPrefix$name$extension))"
  }

  override private[nsc] def list(inPackage: PackageName): ClassPathEntries = {
    val name = inPackage.dottedString
    val pkg = index.packageIndex(name)
    ClassPathEntries(packagesOf(name, pkg), classesOf(name, pkg))
  }

  // An aggregate asks this of every JAR for each package that a compiler opens: one look in the index for a JAR that lacks it.
  private[nsc] def list(inPackage: PackageName, onPackageEntry: PackageEntry => Unit, onClassesAndSources: ClassRepresentation => Unit): Unit = {
    val name = inPackage.dottedString
    val pkg = index.packageIndex(name)
    if (pkg >= 0) {
      packagesOf(name, pkg).foreach(onPackageEntry)
      classesOf(name, pkg).foreach(onClassesAndSources)
    }
  }

  override def findClass(className: String): Option[ClassRepresentation] = {
    // Found in the index by name, without listing the package or taking the name apart.
    val dot = className.lastIndexOf('.')
    val pkg = if (dot < 0) JarIndex.ROOT else index.packageIndex(className, 0, dot)
    val entry = if (pkg < 0) -1 else index.findClass(pkg, className, dot + 1, className.length)
    if (entry < 0) None
    else Some(classFile(if (dot < 0) "" else pathPrefix(className.substring(0, dot)), className.substring(dot + 1), ".class", entry))
  }

  def findClassFile(className: String): Option[AbstractFile] = findClass(className).flatMap(_.binary)

  def asURLs: Seq[URL] = Seq(jar.toURI.toURL)
  def asClassPathStrings: Seq[String] = Seq(jar.getPath)

  def close(): Unit = index.close()

  override def toString: String = s"JarIndexClassPath($jar)"
}

/** A class path entry that can give `String.hashCode` of the dotted name of every package it has, the ancestors of its
 *  packages included, for less than it costs to be asked about each package.
 */
private[nsc] trait KnowsItsPackages {
  /** How many `foreachPackageHash` gives, or -1 if this entry cannot. */
  private[nsc] def packageHashCount: Int
  private[nsc] def foreachPackageHash(f: Int => Unit): Unit
}

private[nsc] object JarIndexes {
  /** Where indexes are kept for this compiler, if it reads JARs through them: the setting, or else the cache manager's. */
  def directory(settings: Settings, registry: CloseableRegistry): Option[JPath] =
    if (settings.YjarIndex.value.nonEmpty) Some(Paths.get(settings.YjarIndex.value))
    else registry.cacheManager.jarIndexDirectory

  /** The pack of the indexes of a directory, shared by the compilers that read through it, if `-Yjar-index-pack` or
   *  the cache manager whose directory it is asks for one.
   */
  def pack(directory: JPath, settings: Settings, registry: CloseableRegistry): Option[JarIndexPack] =
    if (!settings.YjarIndexPack.value && !(settings.YjarIndex.value.isEmpty && registry.cacheManager.jarIndexPack)) None
    else Some(registry.jarIndexPack(directory))
}

object JarIndexClassPath {
  /** A class path for the JAR if it can be indexed. A multi-release JAR is not: which of its entries are seen
   *  depends on `-release`, and the index records the base entries.
   */
  def create(jar: File, indexDirectory: JPath, pack: Option[JarIndexPack] = None, attributes: BasicFileAttributes = null, version: Option[String] = None): Option[JarIndexClassPath] = {
    val index =
      try pack match {
        case Some(p) if version.isDefined => p.index(jar.toPath, version.get)
        case Some(p) => p.index(jar.toPath, attributes)
        case None    => JarIndex.open(jar.toPath, indexDirectory, false, attributes)
      } catch { case _: IOException => null }
    if (index == null) None
    else if ((index.flags & JarIndex.MULTI_RELEASE) != 0) { index.close(); None }
    else Some(new JarIndexClassPath(index, jar))
  }
}
