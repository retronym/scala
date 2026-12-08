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

import scala.util.control.NonFatal

/** The resources to close when a `Global` is closed.
 *
 *  @param cacheManager Where its compiler obtains the resources that can outlive it.
 */
final class CloseableRegistry(val cacheManager: CacheManager) extends Closeable {
  def this() = this(DefaultCacheManager.global)

  private[this] var closeables: List[AutoCloseable] = Nil

  def registerCloseable(c: AutoCloseable): Unit = synchronized {
    closeables ::= c
  }

  /** A value from the cache manager, held until this registry is closed. */
  def acquire[V <: AutoCloseable](kind: String, key: AnyRef, inputs: Seq[InputFile])(create: => V): V = {
    val lease = cacheManager.acquire[V](kind, key, inputs, () => create)
    registerCloseable(lease)
    lease.value
  }

  // The pack of JAR indexes that this registry holds a lease on, with its directory.
  private[this] var jarIndexPack: (java.nio.file.Path, classpath.JarIndexPack) = null

  /** The pack of the JAR indexes of a directory, leased once however many JARs are read through it. */
  private[nsc] def jarIndexPack(directory: java.nio.file.Path): classpath.JarIndexPack = synchronized {
    if (jarIndexPack == null || jarIndexPack._1 != directory)
      jarIndexPack = (directory, acquire(CacheManager.JarIndexPack, classpath.CacheKey(directory), Nil)(classpath.JarIndexPack.open(directory)))
    jarIndexPack._2
  }

  /** Closes the registered resources, most recently registered first. Further resources can be registered and closed afterwards. */
  def close(): Unit = {
    val toClose = synchronized {
      val cs = closeables
      closeables = Nil
      jarIndexPack = null
      cs
    }
    for (c <- toClose) {
      try c.close()
      catch { case NonFatal(_) => }
    }
  }
}
