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
package transform

import scala.collection.mutable
import scala.tools.nsc.flat._

/** Measurement only: delambdafy over flat trees (`-Yflat-delambdafy`). */
trait FlatDelambdafy { self: Delambdafy =>
  import global._

  private object flatTrees extends FlatTrees { val global: self.global.type = self.global }

  private[this] val in = new FlatBuf(1 << 14)

  private object dlStats {
    var flatUnits, fallbackUnits = 0
    var exportNs, fallbackNs, phaseNs = 0L
    val reasons = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    def reset(): Unit = { flatUnits = 0; fallbackUnits = 0; exportNs = 0; fallbackNs = 0; phaseNs = 0; reasons.clear() }
  }

  class FlatPhase(prev: scala.tools.nsc.Phase) extends Phase(prev) {
    override def apply(unit: CompilationUnit): Unit = {
      val t0 = System.nanoTime
      flatApply(unit)
      dlStats.phaseNs += System.nanoTime - t0
    }
    override def run(): Unit = {
      dlStats.reset()
      super.run()
      import dlStats._
      def ms(ns: Long) = f"${ns / 1e6}%.1f ms"
      reporter.echo(s"delambdafy phase ${ms(phaseNs)}")
      reporter.echo(s"flat delambdafy: $flatUnits units flat, $fallbackUnits fell back; export ${ms(exportNs)}, tree delambdafy of fallback units ${ms(fallbackNs)}")
      reasons.toList.sortBy(-_._2).foreach { case (r, n) => reporter.echo(s"  fallback: $n x $r") }
    }
  }

  private def flatApply(unit: CompilationUnit): Unit = {
    import dlStats._
    in.n = 0
    val t0 = System.nanoTime
    val reason = try {
      flatTrees.exportTree(unit.body, in)
      "not yet ported"
    } catch { case u: Unsupported => u.reason }
    exportNs += System.nanoTime - t0
    fallbackUnits += 1; reasons(reason) += 1
    val t1 = System.nanoTime
    newTransformer(unit).transformUnit(unit)
    fallbackNs += System.nanoTime - t1
  }
}
