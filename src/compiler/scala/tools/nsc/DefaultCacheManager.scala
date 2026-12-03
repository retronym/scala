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

import java.io.Closeable
import java.nio.file.{Files, NoSuchFileException, Path}
import java.nio.file.attribute.{BasicFileAttributes, FileTime}
import java.util.{Timer, TimerTask}
import java.util.concurrent.atomic.AtomicBoolean

import scala.collection.mutable
import scala.util.control.NonFatal

/** A `CacheManager` that shares a value between the compilers that lease it, and closes it once none does.
 *
 *  @param deferCloseMillis  How long a value that is no longer leased stays available for reuse.
 *                           Zero closes it at once. A negative value keeps it until `releaseUnused`,
 *                           `invalidate` or `close` is called, which suits a build tool that knows when
 *                           a build ends or a file is about to be overwritten.
 *  @param checkStamps       Whether a value is replaced when the modification time, size or identity of one of
 *                           its input files has changed. A tool whose inputs are immutable can turn this off.
 */
class DefaultCacheManager(deferCloseMillis: Long, checkStamps: Boolean = true) extends CacheManager with Closeable {
  import DefaultCacheManager.timer

  private case class Key(kind: String, key: AnyRef, inputs: Seq[Path])
  private case class Stamp(lastModified: FileTime, size: Long, fileKey: Object)
  private final class Entry(val key: Key, val stamps: Seq[Stamp], val value: AutoCloseable) {
    var leases = 0
    var deferredClose: TimerTask = null
  }

  // All state, including that of the entries, is guarded by the monitor of `entries`.
  private val entries = mutable.Map.empty[Key, Entry]
  private val NoFileKey = new Object

  def acquire[V <: AutoCloseable](kind: String, key: AnyRef, inputs: Seq[Path], create: () => V): CacheManager.Lease[V] =
    entries.synchronized {
      val k = Key(kind, key, inputs.toList)
      val stamps = if (checkStamps) k.inputs.map(stamp) else Nil
      val entry = entries.get(k) match {
        case Some(e) if e.stamps == stamps => e
        case stale =>
          stale.foreach(retire)
          val e = new Entry(k, stamps, create())
          entries(k) = e
          e
      }
      entry.leases += 1
      cancelDeferredClose(entry)
      new EntryLease[V](entry)
    }

  /** Stops sharing every value derived from `file`, and closes those that are not leased.
   *  To be called before overwriting or deleting the file.
   */
  def invalidate(file: Path): Unit = entries.synchronized {
    val target = file.toAbsolutePath.normalize
    entries.values.filter(_.key.inputs.exists(_.toAbsolutePath.normalize == target)).toList.foreach(retire)
  }

  /** Closes every value that is not leased. */
  def releaseUnused(): Unit = entries.synchronized {
    entries.values.filter(_.leases == 0).toList.foreach(retire)
  }

  /** Stops sharing every value. Those still leased are closed when their last lease ends. */
  def close(): Unit = entries.synchronized {
    entries.values.toList.foreach(retire)
  }

  /** The number of values available for sharing. */
  def size: Int = entries.synchronized(entries.size)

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

  private final class EntryLease[V](entry: Entry) extends CacheManager.Lease[V] {
    private[this] val ended = new AtomicBoolean(false)
    def value: V = entry.value.asInstanceOf[V]
    def close(): Unit = if (ended.compareAndSet(false, true)) entries.synchronized {
      entry.leases -= 1
      if (entry.leases == 0) {
        if (!isCurrent(entry) || deferCloseMillis == 0) retire(entry)
        else if (deferCloseMillis > 0) deferClose(entry)
      }
    }
  }

  private def isCurrent(entry: Entry): Boolean = entries.get(entry.key).exists(_ eq entry)

  /** Stops sharing the entry, and closes its value unless a compiler is still using it. */
  private def retire(entry: Entry): Unit = {
    cancelDeferredClose(entry)
    if (isCurrent(entry)) entries.remove(entry.key)
    if (entry.leases == 0)
      try entry.value.close() catch { case NonFatal(_) => }
  }

  private def deferClose(entry: Entry): Unit = {
    val task: TimerTask = new TimerTask {
      override def run(): Unit = entries.synchronized {
        if (entry.deferredClose eq this) retire(entry)
      }
    }
    entry.deferredClose = task
    timer.schedule(task, deferCloseMillis)
  }

  private def cancelDeferredClose(entry: Entry): Unit =
    if (entry.deferredClose != null) {
      entry.deferredClose.cancel()
      entry.deferredClose = null
    }
}

object DefaultCacheManager {
  // How long an unleased value stays available by default. Too long, and (on Windows) the JARs it
  // holds open cannot be overwritten. Too short, and it is closed before the next sub-project
  // compilation can reuse it. A build tool can do better with a manager of its own.
  private val defaultDeferCloseMillis: Long = Integer.getInteger("scalac.filebasedcache.defer.close.ms", 1000).toLong
  private lazy val timer = new Timer("scalac-cache-close", true)

  /** The manager used by a compiler that is not given one, shared by all such compilers in the JVM. */
  val global: DefaultCacheManager = new DefaultCacheManager(defaultDeferCloseMillis)
}
