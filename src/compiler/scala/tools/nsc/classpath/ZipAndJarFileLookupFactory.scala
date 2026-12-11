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
import java.nio.file.{Files, NoSuchFileException}
import java.nio.file.attribute.{BasicFileAttributes, FileTime}
import java.util.concurrent.{ScheduledFuture, ScheduledThreadPoolExecutor, ThreadFactory, TimeUnit}
import java.util.concurrent.atomic.AtomicBoolean
import scala.annotation.tailrec
import scala.collection.mutable
import scala.reflect.io.{AbstractFile, FileZipArchive, ManifestResources}
import scala.tools.nsc.util.{ClassPath, ClassRepresentation}
import scala.tools.nsc.{CloseableRegistry, Settings}
import FileUtils._
import scala.tools.nsc.io.Jar
import scala.util.control.NonFatal

/**
 * A trait providing an optional cache for classpath entries obtained from zip and jar files.
 * It allows us to e.g. reduce significantly memory used by PresentationCompilers in Scala IDE
 * when there are a lot of projects having a lot of common dependencies.
 */
sealed trait ZipAndJarFileLookupFactory {
  case class ZipSettings(releaseValue: Option[String])
  private val cache = new FileBasedCache[Any, ClassPath with Closeable]

  def create(zipFile: AbstractFile, settings: Settings, closeableRegistry: CloseableRegistry): ClassPath = {
    val disabled = (settings.YdisableFlatCpCaching.value && !settings.YforceFlatCpCaching.value) || zipFile.file == null
    val zipSettings = ZipSettings(settings.releaseValue)
    cache.checkCacheability(zipFile.toURL :: Nil, checkStamps = true, disableCache = disabled) match {
      case Left(_) =>
        val result: ClassPath with Closeable = createForZipFile(zipFile, zipSettings, settings)
        closeableRegistry.registerCloseable(result)
        result
      case Right(paths) =>
        cache.getOrCreate(cacheKey(zipSettings, settings), paths, () => createForZipFile(zipFile, zipSettings, settings), closeableRegistry, checkStamps = true)
    }
  }

  /** What distinguishes the entries that this factory creates for one JAR. */
  protected def cacheKey(zipSettings: ZipSettings, settings: Settings): Any = zipSettings

  protected def createForZipFile(zipFile: AbstractFile, zipSettings: ZipSettings, settings: Settings): ClassPath with Closeable
}

/**
 * Manages creation of classpath for class files placed in zip and jar files.
 * It should be the only way of creating them as it provides caching.
 */
object ZipAndJarClassPathFactory extends ZipAndJarFileLookupFactory {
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

  override protected def cacheKey(zipSettings: ZipSettings, settings: Settings): Any =
    if (zipfs(settings)) ("zipfs", zipSettings) else zipSettings

  override protected def createForZipFile(zipFile: AbstractFile, zipSettings: ZipSettings, settings: Settings): ClassPath with Closeable =
    if (zipFile.file == null) createWithoutUnderlyingFile(zipFile)
    else if (zipfs(settings)) new ZipFsClassPath(zipFile.file, zipSettings.releaseValue)
    else ZipArchiveClassPath(zipFile.file, zipSettings.releaseValue)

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
  private case class ZipArchiveSourcePath(zipFile: File)
    extends ZipArchiveFileLookup[SourceFileEntryImpl]
    with NoClassPaths {
    def release: Option[String] = None

    override def asSourcePathString: String = asClassPathString

    override private[nsc] def sources(inPackage: PackageName): Seq[SourceFileEntry] = files(inPackage)

    override protected def createFileEntry(file: FileZipArchive#Entry): SourceFileEntryImpl = SourceFileEntryImpl(file)
    override protected def isRequiredFileType(file: AbstractFile, siblingExists: String => Boolean): Boolean = file.isScalaOrJavaSource
  }

  override protected def createForZipFile(zipFile: AbstractFile, zipSettings: ZipSettings, settings: Settings): ClassPath with Closeable = ZipArchiveSourcePath(zipFile.file)
}

/**
 * A cache of values derived from a set of files, shared by every compiler in the JVM.
 *
 * A compiler that obtains a value holds a reference to it until its `CloseableRegistry` is closed.
 * A value that is no longer referenced is closed and evicted, after a delay that gives the next
 * compiler a chance to reuse it. A value whose files have since changed is replaced, and closed
 * as soon as its last reference is released.
 *
 * @param deferCloseMs how long an unreferenced value stays in the cache, in milliseconds
 */
final class FileBasedCache[K, T] private[nsc] (deferCloseMs: Int) {
  def this() = this(FileBasedCache.deferCloseMs)

  import java.nio.file.Path
  import FileBasedCache.closer

  private type Key = (K, Seq[Path])
  private case class Stamp(lastModified: FileTime, size: Long, fileKey: Object)
  private final class Entry(val key: Key, val stamps: Seq[Stamp], val value: T) {
    var references = 0
    var deferredClose: ScheduledFuture[_] = null
  }

  // All state, including that of the entries, is guarded by the monitor of `cache`.
  private val cache = mutable.Map.empty[Key, Entry]
  private val NoFileKey = new Object

  def checkCacheability(urls: Seq[URL], checkStamps: Boolean, disableCache: Boolean): Either[String, Seq[Path]] = {
    import scala.reflect.io.{AbstractFile, Path => IOPath}
    // Null for a URL that is not of a file, as is that of a virtual directory.
    lazy val urlsAndFiles = urls.filterNot(_.getProtocol == "jrt").map { u =>
      u -> (try AbstractFile.getURL(u) catch { case _: IllegalArgumentException => null })
    }
    lazy val paths = urlsAndFiles.map(t => IOPath(t._2.file).jfile.toPath)
    def notFiles = urlsAndFiles.filter { case (_, file) => file == null || file.file == null }
    if (disableCache) Left("caching is disabled due to a policy setting")
    else if (notFiles.nonEmpty) Left(s"caching is disabled because of the following classpath elements, which are not files: ${notFiles.map(_._1).mkString(", ")}.")
    else if (!checkStamps) Right(paths)
    else {
      // The contents of a directory can change without its attributes changing.
      val nonJarZips = urlsAndFiles.filter { case (_, file) => file == null || !Jar.isJarOrZip(file.file) }
      if (nonJarZips.nonEmpty) Left(s"caching is disabled because of the following classpath elements: ${nonJarZips.map(_._1).mkString(", ")}.")
      else Right(paths)
    }
  }

  def getOrCreate(k: K, paths: Seq[Path], create: () => T, closeableRegistry: CloseableRegistry, checkStamps: Boolean): T = cache.synchronized {
    val key: Key = (k, paths)
    val stamps = if (checkStamps) paths.map(stamp) else Nil
    val entry = cache.get(key) match {
      // A compiler that does not check stamps takes the value as it is, and leaves it for those that do.
      case Some(e) if !checkStamps || e.stamps == stamps => e
      case stale =>
        stale.foreach(retire)
        val e = new Entry(key, stamps, create())
        cache(key) = e
        e
    }
    entry.references += 1
    cancelDeferredClose(entry)
    closeableRegistry.registerCloseable(new Reference(entry))
    entry.value
  }

  /** Evicts all entries. Those still referenced are closed when their last reference is released. */
  def clear(): Unit = cache.synchronized {
    cache.values.toList.foreach(retire)
  }

  private def stamp(path: Path): Stamp =
    try {
      val attrs = Files.readAttributes(path, classOf[BasicFileAttributes])
      // The file key is only null on some platforms, where the other attributes have to suffice.
      val fileKey = attrs.fileKey()
      Stamp(attrs.lastModifiedTime(), attrs.size(), if (fileKey == null) NoFileKey else fileKey)
    } catch {
      case _: NoSuchFileException =>
        // Equal to no other stamp, so that a value created from a missing file is never reused.
        Stamp(FileTime.fromMillis(0), -1, new Object)
    }

  /** One compiler's hold on an entry, released when the compiler is closed. */
  private final class Reference(entry: Entry) extends Closeable {
    private[this] val released = new AtomicBoolean(false)
    override def close(): Unit = if (released.compareAndSet(false, true)) cache.synchronized {
      entry.references -= 1
      if (entry.references == 0) {
        if (isCurrent(entry) && deferCloseMs > 0) deferClose(entry)
        else retire(entry)
      }
    }
  }

  private def isCurrent(entry: Entry): Boolean = cache.get(entry.key).exists(_ eq entry)

  /** Removes the entry from the cache, and closes its value unless a compiler is still using it. */
  private def retire(entry: Entry): Unit = {
    cancelDeferredClose(entry)
    if (isCurrent(entry)) cache.remove(entry.key)
    if (entry.references == 0) entry.value match {
      case c: Closeable => try c.close() catch { case NonFatal(_) => }
      case _ =>
    }
  }

  private def deferClose(entry: Entry): Unit = {
    // A compiler may take and release the entry before the task runs, which cancels the task and schedules
    // another. A task that had already started then finds that the entry no longer waits for it.
    lazy val scheduled: ScheduledFuture[_] = closer.schedule(new Runnable {
      override def run(): Unit = cache.synchronized {
        if (entry.deferredClose eq scheduled) retire(entry)
      }
    }, deferCloseMs.toLong, TimeUnit.MILLISECONDS)
    // Under the monitor of `cache`, so the task does not look at the entry before this assignment.
    entry.deferredClose = scheduled
  }

  private def cancelDeferredClose(entry: Entry): Unit =
    if (entry.deferredClose != null) {
      entry.deferredClose.cancel(false)
      entry.deferredClose = null
    }
}

object FileBasedCache {
  // How long an unreferenced value stays in the cache. Too long, and (on Windows) the JARs it holds
  // open cannot be overwritten. Too short, and it is evicted before the next sub-project compilation
  // can reuse it. A more comprehensive solution would involve build tools in the policy: they could
  // ask for the eviction of an unreferenced value when one of its JARs is about to be overwritten.
  private val deferCloseMs: Int = Integer.getInteger("scalac.filebasedcache.defer.close.ms", 1000)

  // One thread that ends when it has been idle, so that it does not hold on to what it inherited from the thread
  // that happened to close the first compiler: an `InheritableThreadLocal` such as the streams of `Console`.
  // Its context class loader would be that thread's too.
  private lazy val closer: ScheduledThreadPoolExecutor = {
    val executor = new ScheduledThreadPoolExecutor(1, new ThreadFactory {
      override def newThread(r: Runnable): Thread = {
        val thread = new Thread(r, "scalac-filebasedcache-close")
        thread.setDaemon(true)
        thread.setContextClassLoader(null)
        thread
      }
    })
    executor.setKeepAliveTime(math.max(2L * deferCloseMs, 1000L), TimeUnit.MILLISECONDS)
    executor.allowCoreThreadTimeOut(true)
    executor.setRemoveOnCancelPolicy(true)
    executor
  }
}
