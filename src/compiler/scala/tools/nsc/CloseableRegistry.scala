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

/** The resources to close when a `Global` is closed. */
final class CloseableRegistry extends Closeable {
  private[this] var closeables: List[Closeable] = Nil

  def registerCloseable(c: Closeable): Unit = synchronized {
    closeables ::= c
  }

  /** Closes the registered resources, most recently registered first. Further resources can be registered and closed afterwards. */
  def close(): Unit = {
    val toClose = synchronized {
      val cs = closeables
      closeables = Nil
      cs
    }
    for (c <- toClose) {
      try c.close()
      catch { case NonFatal(_) => }
    }
  }
}
