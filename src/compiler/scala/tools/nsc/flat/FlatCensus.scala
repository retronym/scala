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

package scala.tools.nsc.flat

import scala.collection.mutable
import scala.reflect.internal.util.SharedStateCounters
import scala.tools.nsc.Global

/**
 * Measurement only (system property `scalac.flat.count`): what each part of the window's passes does to state shared by
 * all compilation units, counted by [[SharedStateCounters]] plus tree nodes made, names in the table and diagnostics.
 * Counts are meaningful only while one thread runs the compiler.
 */
final class FlatCensus(val global: Global) {
  def on: Boolean = SharedStateCounters.ON

  private[this] val extra = Array("tree nodes made", "names added to the table", "diagnostics")
  private[this] val parts = mutable.LinkedHashMap.empty[String, Array[Long]]

  private def snap(): Array[Long] =
    SharedStateCounters.snapshot() ++ Array(global.nodeCount.toLong, global.nameTableSize.toLong, (global.reporter.warningCount + global.reporter.errorCount).toLong)

  def measure[T](part: String)(body: => T): T =
    if (!on) body
    else {
      val a = snap()
      try body
      finally {
        val b = snap()
        val acc = parts.getOrElseUpdate(part, new Array[Long](a.length))
        var k = 0
        while (k < a.length) { acc(k) += b(k) - a(k); k += 1 }
      }
    }

  def reset(): Unit = parts.clear()

  /** One line per part: its nonzero counts. */
  def report(): Seq[String] = {
    val names = SharedStateCounters.NAMES ++ extra
    parts.toList.map { case (p, acc) =>
      s"census $p: " + acc.indices.filter(acc(_) != 0).map(k => s"${names(k)} ${acc(k)}").mkString(", ")
    }
  }
}
