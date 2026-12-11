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

package scala.tools.nsc

import java.io.InputStream
import java.nio.file.{Files, NoSuchFileException, Path}
import java.nio.file.attribute.{BasicFileAttributes, FileTime}
import java.util.concurrent.ConcurrentHashMap

import scala.reflect.io.{AbstractFile, Path => IOPath, VirtualFile, ZipArchive}
import scala.tools.nsc.classpath.InMemoryArchive
import scala.tools.nsc.settings.{DefaultPathFactory, PathFactory}

/** A file that the compiler reads: a JAR on the class path, a source file, a plugin.
 *
 *  A build tool supplies its own through a `FileProvider`, for a file that it holds in memory,
 *  fetches on demand, or already knows the hash of. The compiler uses `DiskFile` for the files
 *  it finds on disk.
 */
trait InputFile {
  /** Identifies the file. Two files with equal ids are the same file, perhaps at different times. */
  def id: String

  /** Equal to an earlier result if and only if the content is unchanged since: a content hash,
   *  or attributes that change whenever the file is written. Has value equality.
   *
   *  A version that is a `String` is also what an index of the file kept on disk is valid for (`-Yjar-index-pack`),
   *  so it must mean the same to a later process.
   */
  def version: AnyRef

  /** The content. */
  def open(): InputStream

  /** A file on disk with this content, if there is one, which the compiler then reads in place of `open`. */
  def path: Option[Path] = None
}

/** Supplies the files behind the paths that the compiler is given: class path entries and source files.
 *
 *  Lets a build tool compile against JARs and sources that are not on disk. It is installed as the
 *  `PathFactory` of the compiler's `Settings`, wrapped in a `FileProviderPathFactory`.
 */
trait FileProvider {
  /** The file for a path given in the compiler's arguments, or `null` for the compiler to look on disk.
   *
   *  A file without a `path` is read into memory. As a class path entry it must be a JAR.
   */
  def resolve(path: String): InputFile
}

/** A file on disk, as the compiler sees one that no `FileProvider` claims.
 *  Its version is its modification time, size and, where the platform has one, its file key.
 */
final class DiskFile(file: Path) extends InputFile {
  private[this] val absolute = file.toAbsolutePath.normalize
  val id: String = absolute.toString
  @volatile private[this] var read: BasicFileAttributes = null
  /** The attributes that the last look at `version` read, once, or null. Saves whoever creates a value from this file,
   *  for the version it was just asked for, from reading them again.
   */
  private[nsc] def takeAttributesOfVersion(): BasicFileAttributes = { val result = read; read = null; result }
  def version: AnyRef =
    try {
      val attrs = Files.readAttributes(absolute, classOf[BasicFileAttributes])
      read = attrs
      // The file key is only null on some platforms, where the other attributes have to suffice.
      val fileKey = attrs.fileKey()
      DiskFile.Stamp(attrs.lastModifiedTime(), attrs.size(), if (fileKey == null) DiskFile.NoFileKey else fileKey)
    } catch {
      // Equal to no other version, so that a value created from a missing file is never reused.
      case _: NoSuchFileException => new Object
    }
  def open(): InputStream = Files.newInputStream(absolute)
  override def path: Option[Path] = Some(file)
}

object DiskFile {
  private case class Stamp(lastModified: FileTime, size: Long, fileKey: Object)
  private val NoFileKey = new Object
}

/** Resolves the paths given to the compiler through a `FileProvider`, and through `fallback` for those it does not claim. */
final class FileProviderPathFactory(provider: FileProvider, fallback: PathFactory = DefaultPathFactory) extends PathFactory {
  // The file that the provider gave for each file on disk, by its path, for the versions it supplies.
  private[this] val onDiskFiles = new ConcurrentHashMap[Path, InputFile]

  /** The file to give the `CacheManager` as the input read from `path`. */
  def inputFile(path: Path): InputFile = onDiskFiles.get(path.toAbsolutePath.normalize) match {
    case null => new DiskFile(path)
    case file => file
  }

  override def getDirectory(path: String): AbstractFile = provider.resolve(path) match {
    case null => fallback.getDirectory(path)
    case file => file.path match {
      case Some(onDisk) =>
        onDiskFiles.put(onDisk.toAbsolutePath.normalize, file)
        // The provider vouches for a file that it supplies, so a JAR is not looked at to learn that it is one.
        if (IOPath.isExtensionJarOrZip(onDisk.toFile)) ZipArchive.fromFile(onDisk.toFile)
        else fallback.getDirectory(onDisk.toString)
      case None => new InMemoryArchive(file)
    }
  }

  override def getFile(path: String): AbstractFile = provider.resolve(path) match {
    case null => fallback.getFile(path)
    case file => file.path match {
      case Some(onDisk) => fallback.getFile(onDisk.toString)
      case None =>
        val result = new VirtualFile(path.substring(path.lastIndexOf('/') + 1), file.id)
        val out = result.output
        try out.write(InMemoryArchive.readAll(file.open())) finally out.close()
        result
    }
  }
}
