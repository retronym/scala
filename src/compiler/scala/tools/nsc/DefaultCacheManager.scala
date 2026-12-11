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
import java.nio.file.Path
import java.util.concurrent.{ScheduledFuture, ScheduledThreadPoolExecutor, ThreadFactory, TimeUnit}
import java.util.concurrent.atomic.AtomicBoolean

import scala.collection.mutable
import scala.util.{Success, Try}
import scala.util.control.NonFatal

/** A `CacheManager` that shares a value between the compilers that lease it, and closes it once none does.
 *
 *  @param deferCloseMillis  How long a value that is no longer leased stays available for reuse.
 *                           Zero closes it at once. A negative value keeps it until `releaseUnused`,
 *                           `invalidate` or `close` is called, which suits a build tool that knows when
 *                           a build ends or a file is about to be overwritten.
 *  @param checkStamps       Whether a value is replaced when the version of one of its input files has changed.
 *                           A tool whose inputs are immutable can turn this off.
 *  @param maxUnused         How many values that are not leased stay available for reuse, at most. Beyond that the
 *                           least recently acquired are closed. A negative value sets no limit. It bounds the open
 *                           files and the heap of a manager that otherwise keeps every value, for a tool whose
 *                           compilers have many class paths.
 */
class DefaultCacheManager(deferCloseMillis: Long, checkStamps: Boolean = true, maxUnused: Int = -1) extends CacheManager with Closeable {
  import DefaultCacheManager.closer

  private case class Key(kind: String, key: AnyRef, inputs: Seq[String])
  private final class Entry(val key: Key, val stamps: Seq[AnyRef], create: () => AutoCloseable) {
    var leases = 0
    var lastAcquired = 0L
    var deferredClose: ScheduledFuture[_] = null

    // Created on first use under the monitor of the entry, so that compilers creating different
    // values do not wait for each other.
    private[this] var created: Try[AutoCloseable] = null
    def value: AutoCloseable = synchronized {
      if (created == null) created = Try(create())
      created.get
    }
    def closeValue(): Unit = synchronized {
      created match {
        case Success(v) => try v.close() catch { case NonFatal(_) => }
        case _ =>
      }
    }
  }

  // All other state, including that of the entries, is guarded by the monitor of `entries`.
  private val entries = mutable.Map.empty[Key, Entry]
  private var acquisitions = 0L
  private var evictedCount = 0L
  private var evicting = false

  def acquire[V <: AutoCloseable](kind: String, key: AnyRef, inputs: Seq[InputFile], create: () => V): CacheManager.Lease[V] = {
    val entry = entries.synchronized {
      val k = Key(kind, key, inputs.toList.map(_.id))
      val stamps = if (checkStamps) inputs.toList.map(_.version) else Nil
      val entry = entries.get(k) match {
        case Some(e) if e.stamps == stamps => e
        case stale =>
          stale.foreach(retire)
          val e = new Entry(k, stamps, create)
          entries(k) = e
          e
      }
      entry.leases += 1
      acquisitions += 1
      entry.lastAcquired = acquisitions
      cancelDeferredClose(entry)
      entry
    }
    val lease = new EntryLease[V](entry)
    try entry.value
    catch {
      case ex: Throwable =>
        // Not to be handed to the next compiler, which gets to try again.
        entries.synchronized(if (isCurrent(entry)) entries.remove(entry.key))
        lease.close()
        throw ex
    }
    lease
  }

  /** Stops sharing every value derived from the file with this id, and closes those that are not leased. */
  def invalidate(id: String): Unit = entries.synchronized {
    entries.values.filter(_.key.inputs.contains(id)).toList.foreach(retire)
  }

  /** Stops sharing every value derived from this file on disk, and closes those that are not leased.
   *  To be called before overwriting or deleting the file.
   */
  def invalidate(file: Path): Unit = invalidate(new DiskFile(file).id)

  /** Closes every value that is not leased. */
  def releaseUnused(): Unit = entries.synchronized {
    // Closing a value ends the leases that it holds, as a class path entry does that of its file system.
    def unused = entries.values.filter(_.leases == 0).toList
    var closing = unused
    while (closing.nonEmpty) {
      closing.foreach(retire)
      closing = unused
    }
  }

  /** Stops sharing every value. Those still leased are closed when their last lease ends. */
  def close(): Unit = entries.synchronized {
    entries.values.toList.foreach(retire)
  }

  /** The number of values available for sharing. */
  def size: Int = entries.synchronized(entries.size)

  /** The number of values closed so far because more than `maxUnused` were not leased. */
  def evicted: Long = entries.synchronized(evictedCount)

  private final class EntryLease[V](entry: Entry) extends CacheManager.Lease[V] {
    private[this] val ended = new AtomicBoolean(false)
    def value: V = entry.value.asInstanceOf[V]
    def close(): Unit = if (ended.compareAndSet(false, true)) entries.synchronized {
      entry.leases -= 1
      if (entry.leases == 0) {
        if (!isCurrent(entry) || deferCloseMillis == 0) retire(entry)
        else {
          if (deferCloseMillis > 0) deferClose(entry)
          evictOverLimit()
        }
      }
    }
  }

  private def isCurrent(entry: Entry): Boolean = entries.get(entry.key).exists(_ eq entry)

  /** Stops sharing the entry, and closes its value unless a compiler is still using it. */
  private def retire(entry: Entry): Unit = {
    cancelDeferredClose(entry)
    if (isCurrent(entry)) entries.remove(entry.key)
    if (entry.leases == 0) entry.closeValue()
  }

  /** Closes the least recently acquired of the values that are not leased, until no more than `maxUnused` remain. */
  private def evictOverLimit(): Unit =
    if (maxUnused >= 0 && !evicting && entries.size > maxUnused) {
      evicting = true
      try {
        def unused = entries.values.filter(_.leases == 0).toList
        var candidates = unused
        // Closing a value ends the leases that it holds, as a class path entry does that of its file system, which
        // then counts as not leased and is older than any value acquired since.
        while (candidates.length > maxUnused) {
          val oldest = candidates.sortBy(_.lastAcquired).take(candidates.length - maxUnused)
          oldest.foreach(retire)
          evictedCount += oldest.length
          candidates = unused
        }
      } finally evicting = false
    }

  private def deferClose(entry: Entry): Unit = {
    lazy val scheduled: ScheduledFuture[_] = closer.schedule(new Runnable {
      override def run(): Unit = entries.synchronized {
        if (entry.deferredClose eq scheduled) retire(entry)
      }
    }, deferCloseMillis, TimeUnit.MILLISECONDS)
    // Under the monitor of `entries`, so the task does not look at the entry before this assignment.
    entry.deferredClose = scheduled
  }

  private def cancelDeferredClose(entry: Entry): Unit =
    if (entry.deferredClose != null) {
      entry.deferredClose.cancel(false)
      entry.deferredClose = null
    }
}

object DefaultCacheManager {
  // How long an unleased value stays available by default. Too long, and (on Windows) the JARs it
  // holds open cannot be overwritten. Too short, and it is closed before the next sub-project
  // compilation can reuse it. A build tool can do better with a manager of its own.
  private val defaultDeferCloseMillis: Long = Integer.getInteger("scalac.filebasedcache.defer.close.ms", 1000).toLong

  // One thread that ends when it has been idle, so that it does not hold on to what it inherited from the thread
  // that happened to close the first compiler: an `InheritableThreadLocal` such as the streams of `Console`.
  // Its context class loader would be that thread's too.
  private lazy val closer: ScheduledThreadPoolExecutor = {
    val executor = new ScheduledThreadPoolExecutor(1, new ThreadFactory {
      override def newThread(r: Runnable): Thread = {
        val thread = new Thread(r, "scalac-cache-close")
        thread.setDaemon(true)
        thread.setContextClassLoader(null)
        thread
      }
    })
    executor.setKeepAliveTime(2000L, TimeUnit.MILLISECONDS)
    executor.allowCoreThreadTimeOut(true)
    executor.setRemoveOnCancelPolicy(true)
    executor
  }


  /** The manager used by a compiler that is not given one, shared by all such compilers in the JVM. */
  val global: DefaultCacheManager = new DefaultCacheManager(defaultDeferCloseMillis, maxUnused = Integer.getInteger("scalac.cache.max.unused", -1))
}
