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

import scala.reflect.io.{AbstractFile, VirtualDirectory}
import scala.tools.nsc.{CacheManager, CloseableRegistry, Settings}
import FileUtils.AbstractFileOps
import scala.tools.nsc.util.ClassPath, ClassPath.{expandDir, expandPath}

/**
 * Provides factory methods for classpath. When creating classpath instances for a given path,
 * it uses proper type of classpath depending on a types of particular files containing sources or classes.
 */
class ClassPathFactory(settings: Settings, closeableRegistry: CloseableRegistry = new CloseableRegistry) {

  /**
    * Create a new classpath based on the abstract file.
    */
  def newClassPath(file: AbstractFile): ClassPath = ClassPathFactory.newClassPath(file, settings, closeableRegistry)

  /**
    * Creators for sub classpaths which preserve this context.
    */
  def sourcesInPath(path: String): List[ClassPath] =
    for {
      file <- expandPath(path, expandStar = false)
      dir <- Option(settings.pathFactory.getDirectory(file))
    } yield createSourcePath(dir)

  def contentsOfDirsInPath(path: String): List[ClassPath] =
    for {
      dir <- expandPath(path, expandStar = false)
      name <- expandDir(dir)
      entry <- Option(settings.pathFactory.getDirectory(name))
    } yield newClassPath(entry)

  def classesInExpandedPath(path: String): IndexedSeq[ClassPath] =
    classesInPathImpl(path, expandStar = true).toIndexedSeq

  def classesInPath(path: String): List[ClassPath] = classesInPathImpl(path, expandStar = false)

  def classesInManifest(useManifestClassPath: Boolean): List[ClassPath] =
    if (useManifestClassPath) scala.tools.nsc.util.ClassPath.manifests.map(url => newClassPath(AbstractFile getResources url))
    else Nil

  /** The directories and archives named by `path`, for a classpath that opens them itself. */
  def classContainersInPath(path: String, expandStar: Boolean): List[AbstractFile] =
    for {
      file <- expandPath(path, expandStar)
      dir <- {
        def asImage = if (file.endsWith(".jimage")) Some(settings.pathFactory.getFile(file)) else None
        Option(settings.pathFactory.getDirectory(file)).orElse(asImage)
      }
    } yield dir

  /** The directories and archives in the directories named by `path`, a la extdir. */
  def classContainersOfDirsInPath(path: String): List[AbstractFile] =
    for {
      dir <- expandPath(path, expandStar = false)
      name <- expandDir(dir)
      entry <- Option(settings.pathFactory.getDirectory(name))
    } yield entry

  // Internal
  protected def classesInPathImpl(path: String, expandStar: Boolean): List[ClassPath] =
    classContainersInPath(path, expandStar).map(newClassPath)

  private def createSourcePath(file: AbstractFile): ClassPath = file match {
    case archive: InMemoryArchive =>
      def load() = new ClassPathFactory.InMemoryClassPath(new VirtualDirectorySourcePath(archive.load(None)))
      if (settings.YdisableFlatCpCaching.value && !settings.YforceFlatCpCaching.value) load().classPath
      else closeableRegistry.acquire(CacheManager.SourcepathJar, CacheKey("in-memory"), archive.inputFile :: Nil)(load()).classPath
    case _ => createSourcePathOnDisk(file)
  }

  private def createSourcePathOnDisk(file: AbstractFile): ClassPath =
    if (file.isJarOrZip)
      ZipAndJarSourcePathFactory.create(file, settings, closeableRegistry)
    else if (file.isDirectory)
      DirectorySourcePath(file.file)
    else
      throw new IllegalArgumentException(s"Unsupported sourcepath element: $file")
}

object ClassPathFactory {
  // The classes of a JAR held in memory, as a value that a `CacheManager` can hold. There is nothing to close.
  private final class InMemoryClassPath(val classPath: ClassPath) extends AutoCloseable {
    def close(): Unit = ()
  }

  def newClassPath(file: AbstractFile, settings: Settings, closeableRegistry: CloseableRegistry = new CloseableRegistry): ClassPath = file match {
    case vd: VirtualDirectory => VirtualDirectoryClassPath(vd)
    case archive: InMemoryArchive =>
      val release = settings.releaseValue
      def load() = new InMemoryClassPath(new VirtualDirectoryClassPath(archive.load(release)) {
        // For the macro class loader, which reads the class path by its URLs.
        override def asURLs: Seq[java.net.URL] = Seq(archive.classLoaderURL)
      })
      if (settings.YdisableFlatCpCaching.value && !settings.YforceFlatCpCaching.value) load().classPath
      // Keyed apart from a JAR on disk, whose value is of another class.
      else closeableRegistry.acquire(CacheManager.ClasspathJar, CacheKey(("in-memory", release)), archive.inputFile :: Nil)(load()).classPath
    case _ =>
      if (file.isJarOrZip)
        ZipAndJarClassPathFactory.create(file, settings, closeableRegistry)
      else if (file.isDirectory)
        DirectoryClassPath(file.file)
      else
        throw new IllegalArgumentException(s"Unsupported classpath element: $file")
  }
}
