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

import java.io.{ByteArrayInputStream, ByteArrayOutputStream, File, FileNotFoundException, InputStream, OutputStream}
import java.net.{URI, URL, URLConnection, URLStreamHandler}
import java.util.jar.{Attributes, Manifest}
import java.util.zip.ZipInputStream

import scala.collection.mutable
import scala.reflect.io.{AbstractFile, VirtualDirectory, VirtualFile}
import scala.tools.nsc.InputFile

/** A JAR that is not a file on disk. Its contents are read into memory when a class path is made of it.
 *
 *  @param inputFile Where the bytes come from, and what identifies them to the `CacheManager`.
 */
final class InMemoryArchive(val inputFile: InputFile) extends AbstractFile {
  import InMemoryArchive._

  // One copy of the contents for each way of seeing them, so that the class path and the class loaders made
  // of this archive share theirs. All releases see the same contents unless the JAR is multi-release.
  private[this] val loaded = mutable.Map.empty[Option[String], VirtualDirectory]
  private[this] var loadedVersion: AnyRef = null
  private[this] var multiRelease = true

  /** The contents as seen under `-release`, which selects the entries of a multi-release JAR. */
  def load(release: Option[String]): VirtualDirectory = synchronized {
    val version = inputFile.version
    if (version != loadedVersion) {
      loaded.clear()
      loadedVersion = version
      multiRelease = true
    }
    val view = if (multiRelease) release else None
    loaded.get(view) match {
      case Some(root) => root
      case None =>
        val contents = mutable.LinkedHashMap.empty[String, Array[Byte]]
        val in = new ZipInputStream(inputFile.open())
        try {
          var entry = in.getNextEntry
          while (entry != null) {
            if (!entry.isDirectory) contents(entry.getName) = readAll(in)
            entry = in.getNextEntry
          }
        } finally in.close()
        multiRelease = isMultiRelease(contents)

        val root = new Directory(this, path, None)
        for ((name, bytes) <- selectRelease(contents, multiRelease, release)) {
          val segments = name.split('/').filter(_.nonEmpty)
          if (segments.nonEmpty) {
            val dir = segments.init.foldLeft[AbstractFile](root)(_.subdirectoryNamed(_))
            val out = dir.fileNamed(segments.last).output
            try out.write(bytes) finally out.close()
          }
        }
        loaded(if (multiRelease) release else None) = root
        root
    }
  }

  private def unversioned = load(None)

  /** Where a `java.net.URLClassLoader` finds the contents, as it would see those of the JAR on disk:
   *  with the entries of a multi-release JAR that apply to the running JVM.
   */
  lazy val classLoaderURL: URL = {
    lazy val contents = load(Some(scala.util.Properties.javaSpecVersion.stripPrefix("1.")))
    // Names the archive for a reader of the URL. The handler is what ties the URL to the archive.
    val root = "/" + path.stripPrefix("/").replaceAll("[^A-Za-z0-9._/-]", "_") + "!/"
    val handler = new URLStreamHandler {
      def openConnection(location: URL): URLConnection = new Connection(InMemoryArchive.this, location) {
        // The class loader escapes the name of the entry that it asks for.
        private lazy val entryName = new URI(location.getPath.stripPrefix(root)).getPath
        private lazy val entry = entryName.split('/').filter(_.nonEmpty).foldLeft[AbstractFile](contents) {
          (dir, name) => if (dir == null || !dir.isDirectory) null else dir.lookupName(name, directory = false) match {
            case null => dir.lookupName(name, directory = true)
            case file => file
          }
        }
        def connect(): Unit = if (entry == null || entry.isDirectory) throw new FileNotFoundException(location.toString)
        override def getInputStream: InputStream = { connect(); entry.input }
        override def getContentLength: Int = { connect(); entry.sizeOption.getOrElse(-1) }
      }
    }
    newURL(root, handler)
  }

  def name: String = path.substring(path.lastIndexOf('/') + 1)
  def path: String = inputFile.id
  def absolute: AbstractFile = this
  def container: AbstractFile = unsupported()
  def file: File = null
  def create(): Unit = unsupported()
  def delete(): Unit = unsupported()
  def isDirectory: Boolean = true
  override def isVirtual: Boolean = true
  def lastModified: Long = 0
  def input: InputStream = inputFile.open()
  def output: OutputStream = unsupported()
  def iterator: Iterator[AbstractFile] = unversioned.iterator
  def lookupName(name: String, directory: Boolean): AbstractFile = unversioned.lookupName(name, directory)
  def lookupNameUnchecked(name: String, directory: Boolean): AbstractFile = unsupported()
}

object InMemoryArchive {
  /** A file in an in-memory JAR, which knows the JAR that it is in so that a dependency on it can be attributed. */
  final class Entry(val archive: InMemoryArchive, name: String, path: String) extends VirtualFile(name, path)

  // A `VirtualDirectory` whose files are `Entry`s.
  private final class Directory(archive: InMemoryArchive, name: String, parent: Option[VirtualDirectory]) extends VirtualDirectory(name, parent) {
    private[this] val members = mutable.LinkedHashMap.empty[String, AbstractFile]
    override def iterator: Iterator[AbstractFile] = members.values.toList.iterator
    override def lookupName(name: String, directory: Boolean): AbstractFile =
      members.get(name).filter(_.isDirectory == directory).orNull
    override def fileNamed(name: String): AbstractFile =
      Option(lookupName(name, directory = false)).getOrElse {
        val file = new Entry(archive, name, path + '/' + name)
        members(name) = file
        file
      }
    override def subdirectoryNamed(name: String): AbstractFile =
      Option(lookupName(name, directory = true)).getOrElse {
        val dir = new Directory(archive, name, Some(this))
        members(name) = dir
        dir
      }
    override def clear(): Unit = members.clear()
  }

  private final val Protocol = "scala-in-memory"

  private abstract class Connection(val archive: InMemoryArchive, url: URL) extends URLConnection(url)

  /** The archive that the entry of a class loader's class path reads, if it is one that is not on disk. */
  def ofClassLoaderURL(url: URL): Option[InMemoryArchive] =
    if (url.getProtocol != Protocol) None
    else url.openConnection() match {
      case connection: Connection => Some(connection.archive)
      case _                      => None
    }

  @annotation.nowarn("cat=deprecation") // The replacement, `URL.of`, came with JDK 20.
  private def newURL(file: String, handler: URLStreamHandler): URL = new URL(Protocol, null, -1, file, handler)

  private val VersionsPrefix = "META-INF/versions/"

  private[nsc] def readAll(in: InputStream): Array[Byte] = {
    val out = new ByteArrayOutputStream
    val buffer = new Array[Byte](8192)
    var read = in.read(buffer)
    while (read >= 0) {
      out.write(buffer, 0, read)
      read = in.read(buffer)
    }
    out.toByteArray
  }

  private def isMultiRelease(contents: collection.Map[String, Array[Byte]]): Boolean =
    contents.keysIterator.exists(_.startsWith(VersionsPrefix)) && contents.get("META-INF/MANIFEST.MF").exists { bytes =>
      "true".equalsIgnoreCase(new Manifest(new ByteArrayInputStream(bytes)).getMainAttributes.getValue(new Attributes.Name("Multi-Release")))
    }

  // What javac reads of a JAR for a release: for a multi-release JAR, each path's entry of the highest version up to
  // the release, or up to the running JDK's without one. As in `FileZipArchive`.
  private def selectRelease(contents: collection.Map[String, Array[Byte]], multiRelease: Boolean, release: Option[String]): collection.Map[String, Array[Byte]] = {
    val (versioned, base) = contents.partition(_._1.startsWith(VersionsPrefix))
    if (!multiRelease) base
    else {
      import scala.reflect.internal.JDK9Reflectors
      def running = if (scala.util.Properties.isJavaAtLeast("9")) JDK9Reflectors.runtimeVersionMajor(JDK9Reflectors.runtimeVersion()).intValue else 8
      val target = release.flatMap(_.toIntOption).getOrElse(running)
      val result = mutable.LinkedHashMap.empty[String, Array[Byte]] ++= base
      val applicable = for {
        (name, bytes) <- versioned.toList
        rest = name.stripPrefix(VersionsPrefix)
        slash = rest.indexOf('/')
        if slash > 0
        version <- rest.substring(0, slash).toIntOption
        path = rest.substring(slash + 1)
        if version >= 9 && version <= target && path.nonEmpty && !path.startsWith("META-INF/")
      } yield (version, path, bytes)
      for ((_, name, bytes) <- applicable.sortBy(_._1)) result(name) = bytes
      result
    }
  }
}
