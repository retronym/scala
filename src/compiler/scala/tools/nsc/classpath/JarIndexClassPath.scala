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

import java.io.{ByteArrayInputStream, Closeable, File}
import java.net.URL
import java.nio.file.{Path => JPath}
import java.util.concurrent.ConcurrentHashMap

import scala.reflect.io.{AbstractFile, ForeignZipArchive}
import scala.tools.nsc.util.{ClassPath, ClassRepresentation}

/** The classes of a JAR, found through its [[JarIndex]].
 *
 *  Creating one reads the package names of the index. The JAR is not opened until a class file is read, and its
 *  central directory is never read: the index was written from it and is valid for the JAR's size and
 *  modification time.
 */
final class JarIndexClassPath(index: JarIndex, jar: File) extends ClassPath with NoSourcePaths with Closeable {
  // Zinc finds the JAR of a class through the type of its file.
  private[this] val archive = new ForeignZipArchive(jar)
  private[this] val jarModified = jar.lastModified
  private[this] val classesOf = new ConcurrentHashMap[String, Vector[ClassFileEntry]]

  private[nsc] def hasPackage(pkg: PackageName): Boolean = index.packageIndex(pkg.dottedString) >= 0

  private[nsc] def packages(inPackage: PackageName): Seq[PackageEntry] = {
    val pkg = index.packageIndex(inPackage.dottedString)
    if (pkg < 0) Nil
    else index.subpackages(pkg).iterator.map(sub => PackageEntryImpl(index.packageName(sub))).toVector
  }

  private[nsc] def classes(inPackage: PackageName): Seq[ClassFileEntry] = {
    val name = inPackage.dottedString
    val cached = classesOf.get(name)
    if (cached != null) cached
    else {
      val pkg = index.packageIndex(name)
      val result =
        if (pkg < 0) Vector.empty
        else {
          val first = index.firstEntry(pkg)
          val builder = Vector.newBuilder[ClassFileEntry]
          val hasTasty = index.hasTasty(pkg)
          val prefix = pathPrefix(name)
          var e = first
          while (e < first + index.entryCount(pkg)) {
            // The name of a file that is not a class is not decoded.
            if (index.isClass(e)) {
              val fileName = index.entryName(e)
              // A class file with a TASTy file beside it is for the JVM, not for a compiler.
              if (!hasTasty || index.findEntry(pkg, FileUtils.classNameToTasty(fileName)) < 0)
                builder += ClassFileEntryImpl(member(prefix, fileName, e))
            }
            e += 1
          }
          builder.result()
        }
      val raced = classesOf.putIfAbsent(name, result)
      if (raced != null) raced else result
    }
  }

  private def pathPrefix(pkg: String): String = if (pkg.isEmpty) "" else pkg.replace('.', '/') + "/"

  private def member(pathPrefix: String, fileName: String, entry: Int): AbstractFile =
    new archive.Member(pathPrefix + fileName, () => new ByteArrayInputStream(index.read(entry)), () => jarModified, () => index.size(entry))

  private[nsc] def list(inPackage: PackageName): ClassPathEntries = ClassPathEntries(packages(inPackage), classes(inPackage))

  override def findClass(className: String): Option[ClassRepresentation] = {
    val (pkgName, simpleName) = PackageNameUtils.separatePkgAndClassNames(className)
    // Found in the index by name, without listing the package.
    val pkg = index.packageIndex(pkgName)
    val entry = if (pkg < 0) -1 else index.findEntry(pkg, simpleName, ".class")
    if (entry < 0 || (index.hasTasty(pkg) && index.findEntry(pkg, FileUtils.classNameToTasty(simpleName + ".class")) >= 0)) None
    else Some(ClassFileEntryImpl(member(pathPrefix(pkgName), simpleName + ".class", entry)))
  }

  def findClassFile(className: String): Option[AbstractFile] = findClass(className).flatMap(_.binary)

  def asURLs: Seq[URL] = Seq(jar.toURI.toURL)
  def asClassPathStrings: Seq[String] = Seq(jar.getPath)

  def close(): Unit = index.close()

  override def toString: String = s"JarIndexClassPath($jar)"
}

private[nsc] object JarIndexes {
  /** Where indexes are kept for this compiler, if it reads JARs through them: the setting, or else the cache manager's. */
  def directory(settings: scala.tools.nsc.Settings, registry: scala.tools.nsc.CloseableRegistry): Option[JPath] =
    if (settings.YjarIndex.value.nonEmpty) Some(java.nio.file.Paths.get(settings.YjarIndex.value))
    else registry.cacheManager.jarIndexDirectory

  private final class Handle(val index: JarIndex) extends AutoCloseable {
    def close(): Unit = if (index != null) index.close()
  }

  /** The index of a module path JAR, shared through the cache manager by everything that reads the JAR as a module:
   *  the module path of each compiler and each javac task. Null if the JAR cannot be read through an index.
   */
  def leaseModule(registry: scala.tools.nsc.CloseableRegistry, jar: JPath, directory: JPath): JarIndex =
    registry.acquire(scala.tools.nsc.CacheManager.JarIndex, CacheKey(("module", directory)), List(jar)) {
      val opened = try JarIndex.open(jar, directory, false, IndexedJavaFileManager.javacModuleName(_)) catch { case _: java.io.IOException => null }
      if (opened != null && ((opened.flags & JarIndex.MULTI_RELEASE) != 0 || opened.moduleName == null)) { opened.close(); new Handle(null) }
      else new Handle(opened)
    }.index
}

object JarIndexClassPath {
  /** A class path for the JAR if it can be indexed. A multi-release JAR is not: which of its entries are seen
   *  depends on `-release`, and the index records the base entries.
   */
  def create(jar: File, indexDirectory: JPath): Option[JarIndexClassPath] = {
    val index = try JarIndex.open(jar.toPath, indexDirectory, false) catch { case _: java.io.IOException => null }
    if (index == null) None
    else if ((index.flags & JarIndex.MULTI_RELEASE) != 0) { index.close(); None }
    else Some(new JarIndexClassPath(index, jar))
  }
}
