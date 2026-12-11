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
import scala.annotation.tailrec
import scala.collection.mutable
import scala.reflect.io.{AbstractFile, FileZipArchive, ManifestResources}
import scala.tools.nsc.util.{ClassPath, ClassRepresentation}
import scala.tools.nsc.{CacheManager, CloseableRegistry, DefaultCacheManager, DiskFile, FileProviderPathFactory, InputFile, Settings}
import FileUtils._
import scala.tools.nsc.io.Jar

/**
 * A trait providing an optional cache for classpath entries obtained from zip and jar files.
 * It allows us to e.g. reduce significantly memory used by PresentationCompilers in Scala IDE
 * when there are a lot of projects having a lot of common dependencies.
 */
sealed trait ZipAndJarFileLookupFactory {
  /** The `CacheManager` kind of the entries this factory creates. */
  protected def kind: String

  def create(zipFile: AbstractFile, settings: Settings, closeableRegistry: CloseableRegistry): ClassPath = {
    val disabled = (settings.YdisableFlatCpCaching.value && !settings.YforceFlatCpCaching.value) || zipFile.file == null
    if (disabled || !isJarOnDisk(zipFile)) {
      // Includes a JAR without a file, which `ClassPathFactory` handles unless it is a `ManifestResources`.
      val result = createForZipFile(zipFile, settings, closeableRegistry)
      closeableRegistry.registerCloseable(result)
      result
    } else
    {
      val input = inputFile(zipFile, settings)
      closeableRegistry.acquire[ClassPath with Closeable](kind, CacheKey(discriminator(settings)), input :: Nil)(createForZipFile(zipFile, settings, closeableRegistry))
    }
  }

  // An archive that `AbstractFile.getDirectory` made was a JAR on disk when it looked. Its version is read next, so
  // one that has gone since is found then, without a further look at the file system here.
  protected def isJarOnDisk(zipFile: AbstractFile): Boolean = zipFile match {
    case _: FileZipArchive => true
    case _                                  => Jar.isJarOrZip(zipFile.file)
  }

  protected def inputFile(zipFile: AbstractFile, settings: Settings): InputFile = settings.pathFactory match {
    case files: FileProviderPathFactory => files.inputFile(zipFile.file.toPath)
    case _                              => new DiskFile(zipFile.file.toPath)
  }

  /** What distinguishes the entries that this factory creates for one JAR. */
  protected def discriminator(settings: Settings): Any = settings.releaseValue

  protected def createForZipFile(zipFile: AbstractFile, settings: Settings, closeableRegistry: CloseableRegistry): ClassPath with Closeable
}

/**
 * Manages creation of classpath for class files placed in zip and jar files.
 * It should be the only way of creating them as it provides caching.
 */
object ZipAndJarClassPathFactory extends ZipAndJarFileLookupFactory {
  protected def kind: String = CacheManager.ClasspathJar

  /** With a directory of JAR indexes, a JAR on disk is read through its index, kept under a key of its own beside the unindexed entry. */
  override def create(zipFile: AbstractFile, settings: Settings, closeableRegistry: CloseableRegistry): ClassPath = {
    val directory = JarIndexes.directory(settings, closeableRegistry)
    val input: InputFile = if (directory.isEmpty || zipFile.file == null || !isJarOnDisk(zipFile)) null else inputFile(zipFile, settings)
    if (input == null || input.path.isEmpty) super.create(zipFile, settings, closeableRegistry)
    else {
      val indexDirectory = directory.get
      val caching = !settings.YdisableFlatCpCaching.value || settings.YforceFlatCpCaching.value
      val pack = JarIndexes.pack(indexDirectory, settings, closeableRegistry)
      val packed = pack.isDefined
      // `DefaultCacheManager` reads the version of the JAR just before it creates the entry for that version.
      def attributes = input match {
        case disk: DiskFile if caching && closeableRegistry.cacheManager.isInstanceOf[DefaultCacheManager] => disk.takeAttributesOfVersion()
        case _ => null
      }
      // A build tool that names the content of a JAR, by a hash of it or by a name that is never reused, has said what an index is of.
      def version = input match {
        case _: DiskFile => None
        case _           => input.version match { case s: String => Some(s); case _ => None }
      }
      def indexed: ClassPath with Closeable =
        JarIndexClassPath.create(zipFile.file, indexDirectory, pack, attributes, version).getOrElse(createForZipFile(zipFile, settings, closeableRegistry))
      if (caching) closeableRegistry.acquire[ClassPath with Closeable](kind, CacheKey(("jar-index", indexDirectory, packed, discriminator(settings))), input :: Nil)(indexed)
      else {
        val result = indexed
        closeableRegistry.registerCloseable(result)
        result
      }
    }
  }

  private case class ZipArchiveClassPath(zipFile: File, override val release: Option[String])
    extends ZipArchiveFileLookup[ClassFileEntryImpl]
    with NoSourcePaths {

    override def findClassFile(className: String): Option[AbstractFile] = {
      val (pkg, simpleClassName) = PackageNameUtils.separatePkgAndClassNames(className)
      file(PackageName(pkg), simpleClassName + ".class").map(_.file)
    }
    // This method is performance sensitive as it is used by sbt's ExtractDependencies phase.
    override def findClass(className: String): Option[ClassRepresentation] = {
      val (pkg, simpleClassName) = PackageNameUtils.separatePkgAndClassNames(className)
      file(PackageName(pkg), simpleClassName + ".class")
    }

    override private[nsc] def classes(inPackage: PackageName): Seq[ClassFileEntry] = files(inPackage)

    override protected def createFileEntry(file: FileZipArchive#Entry): ClassFileEntryImpl = ClassFileEntryImpl(file)
    override protected def isRequiredFileType(file: AbstractFile, siblingExists: String => Boolean): Boolean = {
      file.isClass && !(file.hasExtension("class") && siblingExists(classNameToTasty(file.name)))
    }
  }

  /**
   * This type of classpath is closely related to the support for JSR-223.
   * Its usage can be observed e.g. when running:
   * jrunscript -classpath scala-compiler.jar;scala-reflect.jar;scala-library.jar -l scala
   * with a particularly prepared scala-library.jar. It should have all classes listed in the manifest like e.g. this entry:
   * Name: scala/Function2$mcFJD$sp.class
   */
  private case class ManifestResourcesClassPath(file: ManifestResources) extends ClassPath with NoSourcePaths with Closeable {
    override def findClassFile(className: String): Option[AbstractFile] = {
      val (pkg, simpleClassName) = PackageNameUtils.separatePkgAndClassNames(className)
      classes(PackageName(pkg)).find(_.name == simpleClassName).map(_.file)
    }

    override def asClassPathStrings: Seq[String] = Seq(file.path)

    override def asURLs: Seq[URL] = file.toURLs()
    override def close(): Unit = file.close()

    import ManifestResourcesClassPath.PackageFileInfo
    import ManifestResourcesClassPath.PackageInfo

    /**
     * A cache mapping package name to abstract file for package directory and subpackages of given package.
     *
     * ManifestResources can iterate through the collections of entries from e.g. remote jar file.
     * We can't just specify the path to the concrete directory etc. so we can't just 'jump' into
     * given package, when it's needed. On the other hand we can iterate over entries to get
     * AbstractFiles, iterate over entries of these files etc.
     *
     * Instead of traversing a tree of AbstractFiles once and caching all entries or traversing each time,
     * when we need subpackages of a given package or its classes, we traverse once and cache only packages.
     * Classes for given package can be then easily loaded when they are needed.
     */
    private lazy val cachedPackages: mutable.HashMap[String, PackageFileInfo] = {
      val packages = mutable.HashMap[String, PackageFileInfo]()
      def getSubpackages(dir: AbstractFile): List[AbstractFile] = dir.iterator.filter(_.isPackage).toList
      def traverse(subpackagesQueue: mutable.Queue[PackageInfo]): Unit =
        while (subpackagesQueue.nonEmpty) {
          val PackageInfo(packagePrefix, filesForPrefix) = subpackagesQueue.dequeue()
          @tailrec def loop(remainingFiles: List[AbstractFile]): Unit = remainingFiles match {
            case pkgFile :: rest =>
              val subpackages = getSubpackages(pkgFile)
              val fullPkgName = packagePrefix + pkgFile.name
              packages.update(fullPkgName, PackageFileInfo(pkgFile, subpackages))
              val newPackagePrefix = fullPkgName + "."
              subpackagesQueue.enqueue(PackageInfo(newPackagePrefix, subpackages))
              loop(rest)
            case Nil =>
          }
          loop(filesForPrefix)
        }
      val subpackages = getSubpackages(file)
      packages.update(ClassPath.RootPackage, PackageFileInfo(file, subpackages))
      val infos = mutable.Queue(PackageInfo(ClassPath.RootPackage, subpackages))
      traverse(infos)
      packages
    }

    override private[nsc] def packages(inPackage: PackageName): Seq[PackageEntry] = cachedPackages.get(inPackage.dottedString) match {
      case None => Seq.empty
      case Some(PackageFileInfo(_, subpackages)) =>
        subpackages.map(packageFile => PackageEntryImpl(inPackage.entryName(packageFile.name)))
    }

    override private[nsc] def classes(inPackage: PackageName): Seq[ClassFileEntry] = cachedPackages.get(inPackage.dottedString) match {
      case None => Seq.empty
      case Some(PackageFileInfo(pkg, _)) => pkg.iterator.filter(_.isClass).map(ClassFileEntryImpl(_)).toList
    }

    override private[nsc] def hasPackage(pkg: PackageName) = cachedPackages.contains(pkg.dottedString)
    override private[nsc] def list(inPackage: PackageName): ClassPathEntries = ClassPathEntries(packages(inPackage), classes(inPackage))
  }

  private object ManifestResourcesClassPath {
    case class PackageFileInfo(packageFile: AbstractFile, subpackages: Seq[AbstractFile])
    case class PackageInfo(packageName: String, subpackages: List[AbstractFile])
  }

  private def zipfs(settings: Settings): Boolean = settings.YclasspathZipfs.value && ZipFsClassPath.isSupported

  override protected def discriminator(settings: Settings): Any =
    if (zipfs(settings)) ("zipfs", settings.releaseValue) else settings.releaseValue

  override protected def createForZipFile(zipFile: AbstractFile, settings: Settings, closeableRegistry: CloseableRegistry): ClassPath with Closeable =
    if (zipFile.file == null) createWithoutUnderlyingFile(zipFile)
    else if (zipfs(settings) && isJarOnDisk(zipFile)) new ZipFsClassPath(zipFile.file, settings.releaseValue, inputFile(zipFile, settings), closeableRegistry.cacheManager)
    else if (zipfs(settings)) new ZipFsClassPath(zipFile.file, settings.releaseValue)
    else ZipArchiveClassPath(zipFile.file, settings.releaseValue)

  private def createWithoutUnderlyingFile(zipFile: AbstractFile) = zipFile match {
    case manifestRes: ManifestResources =>
      ManifestResourcesClassPath(manifestRes)
    case _ =>
      val errorMsg = s"Abstract files which don't have an underlying file and are not ManifestResources are not supported. There was $zipFile"
      throw new IllegalArgumentException(errorMsg)
  }
}

/**
 * Manages creation of classpath for source files placed in zip and jar files.
 * It should be the only way of creating them as it provides caching.
 */
object ZipAndJarSourcePathFactory extends ZipAndJarFileLookupFactory {
  protected def kind: String = CacheManager.SourcepathJar

  private case class ZipArchiveSourcePath(zipFile: File)
    extends ZipArchiveFileLookup[SourceFileEntryImpl]
    with NoClassPaths {
    def release: Option[String] = None

    override def asSourcePathString: String = asClassPathString

    override private[nsc] def sources(inPackage: PackageName): Seq[SourceFileEntry] = files(inPackage)

    override protected def createFileEntry(file: FileZipArchive#Entry): SourceFileEntryImpl = SourceFileEntryImpl(file)
    override protected def isRequiredFileType(file: AbstractFile, siblingExists: String => Boolean): Boolean = file.isScalaOrJavaSource
  }

  override protected def createForZipFile(zipFile: AbstractFile, settings: Settings, closeableRegistry: CloseableRegistry): ClassPath with Closeable = ZipArchiveSourcePath(zipFile.file)
}

/** The compiler's part of a cache key. As a class of this compiler, it never equals a key made
 *  by another version of the compiler that shares the `CacheManager`.
 *
 *  @param discriminator What distinguishes values derived from the same input files, such as the
 *                       `-release` that selects the entries seen in a multi-release JAR.
 */
private[nsc] final case class CacheKey(discriminator: Any)
