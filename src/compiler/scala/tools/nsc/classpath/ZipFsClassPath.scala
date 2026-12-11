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

import java.io.{Closeable, File}
import java.net.URL
import java.nio.file.{FileSystem, Files, Path}
import java.nio.file.spi.FileSystemProvider
import java.util.HashMap
import java.util.concurrent.ConcurrentHashMap

import scala.collection.mutable.ArrayBuffer
import scala.jdk.CollectionConverters._
import scala.reflect.io.{AbstractFile, ForeignZipArchive, PlainNioFile}
import scala.tools.nsc.{CacheManager, InputFile}
import scala.tools.nsc.util.{ClassPath, ClassRepresentation, EfficientClassPath}

import FileUtils.{classNameToTasty, endsClass, mayBeValidPackage}

/** The classes of a JAR, read through the JDK's zip file system, as javac reads a JAR.
 *
 *  Compilers that share this entry read class files at the same time, and since JDK 17 the zip file system reads
 *  file data without a lock (JDK-8265448), where every `java.util.zip.ZipFile` on one JAR reads under one. The file
 *  system also selects the versioned entries of a multi-release JAR.
 *
 *  A package is listed when it is first asked for, and the listing kept for the compilers that follow.
 */
final class ZipFsClassPath private (val zipFile: File, release: Option[String], lease: CacheManager.Lease[FileSystem]) extends EfficientClassPath with NoSourcePaths with Closeable {
  /** An entry with a file system of its own. */
  def this(zipFile: File, release: Option[String]) = this(zipFile, release, null)

  /** An entry that reads the JAR through the file system that `manager` shares with every other reader of it. */
  def this(zipFile: File, release: Option[String], input: InputFile, manager: CacheManager) =
    this(zipFile, release, manager.acquire[FileSystem](CacheManager.ZipFileSystem, ZipFsClassPath.releaseVersion(release), input :: Nil, () => ZipFsClassPath.open(zipFile.toPath, release)))

  import ZipFsClassPath._

  // A class is read, and a package listed, after `close` when a symbol is completed after its compiler is closed.
  // The file system is then opened again for that one read.
  private val reopen = () => open(zipFile.toPath, release)
  private def reading[T](path: Path)(f: Path => T): T = JrtClassPath.reading(path, reopen)(f)
  private val fileSystem: FileSystem = if (lease != null) lease.value else reopen()

  // A class file is an entry of an archive, so that a tool that asks it for its JAR gets one, as Zinc does through
  // the type of the file.
  private val archive = new ForeignZipArchive(zipFile, null)
  private def member(file: Path): AbstractFile = {
    val path = file.toString
    new archive.FileMember(file.getFileName.toString, if (path.startsWith("/")) path.substring(1) else path, new PlainNioFile(file, reopen))
  }

  private val listings = new ConcurrentHashMap[String, Listing]

  private def directory(pkg: PackageName): Path = fileSystem.getPath("/" + pkg.dirPathTrailingSlash)

  private def listing(pkg: PackageName): Listing = {
    val cached = listings.get(pkg.dottedString)
    if (cached != null) cached
    else {
      // The listing of a package that this JAR lacks is not kept: most packages are in few of the JARs of a class path.
      reading(directory(pkg)) { dir => if (!Files.isDirectory(dir)) NoListing else {
        val packages = new ArrayBuffer[String]
        val names = new java.util.HashSet[String]
        val files = new ArrayBuffer[Path]
        val stream = Files.newDirectoryStream(dir)
        try stream.iterator.asScala.foreach { child =>
          val name = child.getFileName.toString.stripSuffix("/")
          if (Files.isDirectory(child)) { if (mayBeValidPackage(name)) packages += name }
          else if (endsClass(name)) { names.add(name); files += child }
        } finally stream.close()
        val classes = files.iterator.filterNot { f =>
          val name = f.getFileName.toString
          name.endsWith(".class") && names.contains(classNameToTasty(name))
        }.map(f => ClassFileEntryImpl(member(f))).toArray
        val result = new Listing(packages.toArray, classes)
        val raced = listings.putIfAbsent(pkg.dottedString, result)
        if (raced != null) raced else result
      }}
    }
  }

  override def asURLs: Seq[URL] = Seq(zipFile.toURI.toURL)
  override def asClassPathStrings: Seq[String] = Seq(zipFile.getPath)

  override private[nsc] def hasPackage(pkg: PackageName): Boolean = listings.containsKey(pkg.dottedString) || reading(directory(pkg))(Files.isDirectory(_))

  override private[nsc] def packages(inPackage: PackageName): Seq[PackageEntry] =
    listing(inPackage).packages.iterator.map(name => PackageEntryImpl(inPackage.entryName(name))).toList

  override private[nsc] def classes(inPackage: PackageName): Seq[ClassFileEntry] = listing(inPackage).classes.toList

  override private[nsc] def list(inPackage: PackageName, onPackageEntry: PackageEntry => Unit, onClassesAndSources: ClassRepresentation => Unit): Unit = {
    val l = listing(inPackage)
    l.packages.foreach(name => onPackageEntry(PackageEntryImpl(inPackage.entryName(name))))
    l.classes.foreach(onClassesAndSources)
  }

  private def classFile(className: String): Option[AbstractFile] = {
    val (pkg, simpleClassName) = PackageNameUtils.separatePkgAndClassNames(className)
    val file = directory(PackageName(pkg)).resolve(simpleClassName + ".class")
    if (reading(file)(Files.isRegularFile(_))) Some(member(file)) else None
  }
  override def findClassFile(className: String): Option[AbstractFile] = classFile(className)
  // Used by sbt's dependency extraction for every class that a compile refers to.
  override def findClass(className: String): Option[ClassRepresentation] = classFile(className).map(ClassFileEntryImpl(_))

  override def close(): Unit = if (lease != null) lease.close() else fileSystem.close()
}

object ZipFsClassPath {
  private final class Listing(val packages: Array[String], val classes: Array[ClassFileEntryImpl])
  private val NoListing = new Listing(Array.empty, Array.empty)

  private lazy val provider: FileSystemProvider =
    FileSystemProvider.installedProviders.asScala.find(_.getScheme == "jar").getOrElse(throw new RuntimeException("No jar file system provider"))

  /** Whether the zip file system of the running JDK reads file data without a lock (JDK-8265448). */
  val isSupported: Boolean = scala.util.Properties.isJavaAtLeast("17")

  // A file system from the provider is not registered by its path, so several can be open on one JAR.
  private def releaseVersion(release: Option[String]): String = release.getOrElse("runtime")

  private def open(jar: Path, release: Option[String]): FileSystem = {
    val env = new HashMap[String, Any]
    // The release whose view of a multi-release JAR is read: that of `-release`, or else of the running JDK, as javac has it.
    env.put("releaseVersion", releaseVersion(release))
    // As javac has it: the times of entries are not read from their extra fields.
    env.put("zipinfo-time", "false")
    provider.newFileSystem(jar, env)
  }
}
