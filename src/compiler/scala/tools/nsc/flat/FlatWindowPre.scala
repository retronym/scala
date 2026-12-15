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

/**
 * Measurement only (`-Yflat-window-pre`, system property `scalac.flat.windowpre`): a second window, in front of erasure,
 * over fields, tailcalls and explicitouter, with one export at the start of fields and one import at the end of the
 * window. Specialize sits between tailcalls and explicitouter; under `-no-specialization` it reads and writes no tree
 * and the window spans it, otherwise the window ends after tailcalls and explicitouter is the tree phase.
 */
abstract class FlatWindowPre extends FlatWindow with FlatFused {
  import global._

  override def phaseNames: List[String] =
    if (settings.nospecialization.value) FlatWindowPre.phases else FlatWindowPre.phases.filter(_ != "explicitouter")
  override def six = false
  override def seven = false
  override def on: Boolean = settings.YflatWindowPre.value || FlatWindowPre.sysprop
  override def fusedRequested: Boolean = on && (settings.YflatFused.value || FlatFused.sysprop)
  override protected def passesOver(ph: scala.tools.nsc.Phase): Boolean = ph.name == "specialize" && settings.nospecialization.value

  override def report(): String = {
    import stats._
    def ms(ns: Long) = f"${ns / 1e6}%.1f ms"
    s"flat window pre: $orderReport; $endToEnd units end to end, $exports exports ($exportRows rows written, $capacityRows rows allocated for exports, $storeRows rows in stores at import), $imports imports, " +
      s"$adopted chunks imported for a later phase ($adoptedRows rows), $restores units restored and $released imported for a tree phase, $dropped left the window early; " +
      s"export ${ms(exportNs)}, import ${ms(importNs)}, chunk imports ${ms(adoptNs)}, snapshots ${ms(snapshotNs)}"
  }
}

object FlatWindowPre {
  private val phases = List("tailcalls")
  private val sysprop = java.lang.Boolean.getBoolean("scalac.flat.windowpre")
}
