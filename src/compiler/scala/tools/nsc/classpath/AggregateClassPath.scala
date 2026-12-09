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

import java.net.URL
import java.util.Arrays
import java.util.concurrent.ConcurrentHashMap

import scala.collection.immutable.ArraySeq.unsafeWrapArray
import scala.collection.mutable.ArrayBuffer
import scala.reflect.internal.FatalError
import scala.reflect.io.AbstractFile
import scala.tools.nsc.util.{ClassPath, ClassRepresentation, EfficientClassPath}

/**
 * A classpath unifying multiple class- and sourcepath entries.
 * The Classpath can obtain entries for classes and sources independently
 * so it tries to do operations quite optimally - iterating only these collections
 * which are needed in the given moment and only as far as it's necessary.
 *
 * @param aggregates classpath instances containing entries which this class processes
 */
case class AggregateClassPath(aggregates: Seq[ClassPath]) extends ClassPath {
  override def findClassFile(className: String): Option[AbstractFile] = {
    val (pkg, _) = PackageNameUtils.separatePkgAndClassNames(className)
    aggregatesForPackage(PackageName(pkg)).iterator.map(_.findClassFile(className)).collectFirst {
      case Some(x) => x
    }
  }
  private[this] val packageIndex: collection.mutable.Map[String, Seq[ClassPath]] = collection.mutable.Map()
  private def aggregatesForPackage(pkg: PackageName): Seq[ClassPath] = packageIndex.synchronized {
    packageIndex.getOrElseUpdate(pkg.dottedString, candidates(pkg).filter(_.hasPackage(pkg)))
  }

  // Where many entries know their packages (a class path of indexed JARs), the entries to ask about a package are
  // found in a table of package to entries, in place of asking each entry whether it has the package. That is work
  // of entries times packages opened for every compiler, however its class path is cached.
  private[this] lazy val packageTable: AggregateClassPath.PackageTable =
    if (aggregates.count(AggregateClassPath.knowsItsPackages) < AggregateClassPath.MinEntriesForPackageTable) null
    else new AggregateClassPath.PackageTable(aggregates)

  /** The entries that may have the package, in class path order. */
  private def candidates(pkg: PackageName): Seq[ClassPath] = {
    val table = packageTable
    if (table == null) aggregates else table.entries(pkg.dottedString)
  }

  // This method is performance sensitive as it is used by sbt's ExtractDependencies phase.
  override def findClass(className: String): Option[ClassRepresentation] = {
    // workaround a performance bug in exiting versions of Zinc.
    // https://github.com/sbt/zinc/issues/757
    // Retire this code once the Zinc releases a fix and it is widely used.
    val noByteCode = className match {
      case s if s.indexOf('<') >= 0 => true
      case "scala.Nothing" => true
      case "scala.Singleton" => true
      case "scala.Null" => true
      case _ => false
    }
    if (noByteCode) None
    else {
      val (pkg, _) = PackageNameUtils.separatePkgAndClassNames(className)
      val packageName = PackageName(pkg)

      def findEntry(isSource: Boolean): Option[ClassRepresentation] = {
        aggregatesForPackage(packageName).iterator.map(_.findClass(className)).collectFirst {
          case Some(s: SourceFileEntry) if isSource => s
          case Some(s: ClassFileEntry) if !isSource => s
        }
      }

      val classEntry  = findEntry(isSource = false)
      val sourceEntry = findEntry(isSource = true)

      (classEntry, sourceEntry) match {
        case (Some(c: ClassFileEntry), Some(s: SourceFileEntry)) => Some(ClassAndSourceFilesEntry(c.file, s.file, c.jpmsModuleName))
        case (c@Some(_), _)                                      => c
        case (_, s)                                              => s
      }
    }
  }

  override def asURLs: Seq[URL] = aggregates.flatMap(_.asURLs)

  override def asClassPathStrings: Seq[String] = aggregates.map(_.asClassPathString).distinct

  override def asSourcePathString: String = ClassPath.join(aggregates map (_.asSourcePathString): _*)

  override private[nsc] def packages(inPackage: PackageName): Seq[PackageEntry] = {
    val aggregatedPackages = candidates(inPackage).flatMap(_.packages(inPackage)).distinct
    aggregatedPackages
  }

  override private[nsc] def classes(inPackage: PackageName): Seq[ClassFileEntry] =
    getDistinctEntries(inPackage, _.classes(inPackage))

  override private[nsc] def sources(inPackage: PackageName): Seq[SourceFileEntry] =
    getDistinctEntries(inPackage, _.sources(inPackage))

  override private[nsc] def hasPackage(pkg: PackageName) = candidates(pkg).exists(_.hasPackage(pkg))
  override private[nsc] def list(inPackage: PackageName): ClassPathEntries = {
    val packages: java.util.HashSet[PackageEntry] = new java.util.HashSet[PackageEntry]()
    val classesAndSourcesBuffer = collection.mutable.ArrayBuffer[ClassRepresentation]()
    val onPackage: PackageEntry => Unit = packages.add(_)
    val onClassesAndSources: ClassRepresentation => Unit = classesAndSourcesBuffer += _

    candidates(inPackage).foreach { cp =>
      try {
        cp match {
          case ecp: EfficientClassPath =>
            ecp.list(inPackage, onPackage, onClassesAndSources)
          case _ =>
            val entries = cp.list(inPackage)
            entries._1.foreach(entry => packages.add(entry))
            classesAndSourcesBuffer ++= entries._2
        }
      } catch {
        case ex: java.io.IOException =>
          val e = FatalError(ex.getMessage)
          e.initCause(ex)
          throw e
      }
    }

    val distinctPackages: Seq[PackageEntry] = if (packages == null) Nil else unsafeWrapArray(packages.toArray(new Array[PackageEntry](packages.size())))
    val distinctClassesAndSources = mergeClassesAndSources(classesAndSourcesBuffer)
    ClassPathEntries(distinctPackages, distinctClassesAndSources)
  }

  /**
   * Returns only one entry for each name. If there's both a source and a class entry, it
   * creates an entry containing both of them. If there would be more than one class or source
   * entries for the same class it always would use the first entry of each type found on a classpath.
   */
  private def mergeClassesAndSources(entries: scala.collection.Seq[ClassRepresentation]): Seq[ClassRepresentation] = {
    var count = 0
    val indices = new java.util.HashMap[String, Int]((entries.size * 1.25).toInt)
    val mergedEntries = new ArrayBuffer[ClassRepresentation](entries.size)
    for {
      entry <- entries
    } {
      val name = entry.name
      if (indices.containsKey(name)) {
        val index = indices.get(name)
        val existing = mergedEntries(index)

        if (existing.binary.isEmpty && entry.binary.isDefined)
          mergedEntries(index) = ClassAndSourceFilesEntry(entry.binary.get, existing.source.get, entry.jpmsModuleName) // TODO JPMS
        if (existing.source.isEmpty && entry.source.isDefined)
          mergedEntries(index) = ClassAndSourceFilesEntry(existing.binary.get, entry.source.get, existing.jpmsModuleName) // TODO JPMS
      }
      else {
        indices.put(name, count)
        mergedEntries += entry
        count += 1
      }
    }
    if (mergedEntries.isEmpty) Nil else mergedEntries.toIndexedSeq
  }

  private def getDistinctEntries[EntryType <: ClassRepresentation](inPackage: PackageName, getEntries: ClassPath => Seq[EntryType]): Seq[EntryType] = {
    val seenNames = collection.mutable.HashSet[String]()
    val entriesBuffer = new ArrayBuffer[EntryType](1024)
    for {
      cp <- candidates(inPackage)
      entry <- getEntries(cp)
    } {
      if (seenNames.add(entry.name)) entriesBuffer += entry
    }
    if (entriesBuffer.isEmpty) Nil else entriesBuffer.toIndexedSeq
  }
}

object AggregateClassPath {
  // Below this a table costs more to build than the questions it saves.
  private final val MinEntriesForPackageTable = 16

  private def knowsItsPackages(cp: ClassPath): Boolean = cp match {
    case k: KnowsItsPackages => k.packageHashCount >= 0
    case _                   => false
  }

  /** Which entries have a package, by the hash of its name. Two packages may share a hash, so the entries given for
   *  a package are those that may have it, and each is still asked.
   *
   *  Each compiler makes its own, so it is made without decoding a name or allocating per package.
   */
  private final class PackageTable(aggregates: Seq[ClassPath]) {
    private[this] val all = aggregates.toArray
    // Entries that do not know their packages are asked about every package.
    private[this] val always: Array[Int] = all.indices.filterNot(i => knowsItsPackages(all(i))).toArray
    private[this] val alwaysOnly: Seq[ClassPath] = always.iterator.map(all).toIndexedSeq
    private[this] val merged = new ConcurrentHashMap[String, Seq[ClassPath]]

    // Open addressing by hash. `last(slot)` is the latest entry with the hash, and `previous` chains to those before it.
    private[this] val total = all.iterator.collect { case k: KnowsItsPackages if k.packageHashCount > 0 => k.packageHashCount }.sum
    private[this] val mask = Integer.highestOneBit(math.max(1, total * 2 - 1)) * 2 - 1
    private[this] val hashes = new Array[Int](mask + 1)
    private[this] val last = new Array[Int](mask + 1)
    private[this] val previous = new Array[Int](total)
    private[this] val ordinals = new Array[Int](total)

    {
      Arrays.fill(last, -1)
      var n = 0
      var ordinal = 0
      val add: Int => Unit = { h =>
        var slot = (h ^ (h >>> 16)) & mask
        while (last(slot) >= 0 && hashes(slot) != h) slot = (slot + 1) & mask
        // An index that gives more hashes than it said is not relied on for any.
        if (n < total) {
          hashes(slot) = h
          previous(n) = last(slot)
          ordinals(n) = ordinal
          last(slot) = n
          n += 1
        }
      }
      while (ordinal < all.length) {
        all(ordinal) match {
          case k: KnowsItsPackages if k.packageHashCount >= 0 => k.foreachPackageHash(add)
          case _ =>
        }
        ordinal += 1
      }
    }

    def entries(pkg: String): Seq[ClassPath] = {
      val h = pkg.hashCode
      var slot = (h ^ (h >>> 16)) & mask
      while (last(slot) >= 0 && hashes(slot) != h) slot = (slot + 1) & mask
      if (last(slot) < 0) alwaysOnly
      else {
        val cached = merged.get(pkg)
        if (cached != null) cached
        else {
          var count = 0
          var at = last(slot)
          while (at >= 0) { count += 1; at = previous(at) }
          // The chain is in descending class path order.
          val result = new Array[ClassPath](count + always.length)
          var n = result.length - 1
          var b = always.length - 1
          at = last(slot)
          while (n >= 0) {
            if (b < 0 || (at >= 0 && ordinals(at) > always(b))) { result(n) = all(ordinals(at)); at = previous(at) }
            else { result(n) = all(always(b)); b -= 1 }
            n -= 1
          }
          val seq: Seq[ClassPath] = unsafeWrapArray(result)
          merged.put(pkg, seq)
          seq
        }
      }
    }
  }

  def createAggregate(parts: ClassPath*): ClassPath = {
    val elems = new ArrayBuffer[ClassPath]()
    parts foreach {
      case AggregateClassPath(ps) => elems ++= ps
      case p => elems += p
    }
    if (elems.size == 1) elems.head
    else AggregateClassPath(elems.toIndexedSeq)
  }
}
