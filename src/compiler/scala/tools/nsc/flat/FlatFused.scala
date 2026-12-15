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

/** A flat phase of the window whose run is split around its loop over units, so the window can run it unit by unit. */
trait FusedPhase {
  /** What the phase does before its first unit. */
  def begin(): Unit
  /** What the phase does after its last unit: its statistics. */
  def end(): Unit
}

/**
 * Under `-Yflat-window6` or `-Yflat-window7`, each unit is taken through all of the window's phases, each pass at its own
 * phase, before the next unit; with `-Yflat-fused-batch N`, each group of N units. Phase-major under `-Yflat-phase-major`
 * (system property `scalac.flat.phasemajor`), for comparison, and when the window would end inside (see [[FlatWindow.endsAfter]]).
 */
trait FlatFused { self: FlatWindow =>
  import global._

  def fusedRequested: Boolean = six && !(settings.YflatPhaseMajor.value || FlatFused.phaseMajorProp)

  /** Whether the current run takes the window unit by unit; decided at the window's first phase. */
  private[this] var fusing = false

  /** Live rows of the kept forms: the most allocated and written at a phase or unit boundary, over the run. */
  object live {
    var peakCapacity, peakRows = 0L
    def reset(): Unit = { peakCapacity = 0; peakRows = 0 }
  }

  def sampleLive(): Unit = {
    var cap, rows = 0L
    foreachForm { f => cap += f.buf.tag.length + f.store.tag.length; rows += f.buf.n + f.store.n }
    if (cap > live.peakCapacity) live.peakCapacity = cap
    if (rows > live.peakRows) live.peakRows = rows
  }

  /** Runs phase `p` of the window: as its own run phase-major, as all of the window's phases at its first if fused, else nothing. */
  def runPhase(p: scala.tools.nsc.Phase with FusedPhase)(phaseMajor: => Unit): Unit =
    if (!on || !phaseNames.contains(p.name)) { p.begin(); phaseMajor; p.end() }
    else runWindowPhase(p)(phaseMajor)

  private def runWindowPhase(p: scala.tools.nsc.Phase with FusedPhase)(phaseMajor: => Unit): Unit = {
    val first = p.name == phaseNames.head
    if (first) {
      live.reset()
      fusing = fusedRequested && fusedNames.init.forall(n => !endsAfter(currentRun.phaseNamed(n))) &&
        fusedNames.forall(n => currentRun.phaseNamed(n).isInstanceOf[FusedPhase])
    }
    if (!fusing || !fusedNames.contains(p.name)) { p.begin(); phaseMajor; sampleLive(); p.end() }
    else if (p.name == fusedNames.head) runFused()
    if (on && (if (fusing && fusedNames == phaseNames) first else p.name == phaseNames.last)) log(List(liveReport()))
  }

  private def runFused(): Unit = {
    val ps = fusedNames.map(n => currentRun.phaseNamed(n).asInstanceOf[GlobalPhase with FusedPhase])
    def at[T](p: scala.tools.nsc.Phase)(op: => T): T = {
      val g0 = globalPhase; val p0 = phase
      globalPhase = p; phase = p
      try op finally { globalPhase = g0; phase = p0 }
    }
    ps.foreach(p => at(p)(p.begin()))
    currentRun.units.grouped(fusedBatch).foreach { us =>
      ps.foreach { p => at(p)(us.foreach(p.applyPhase)); sampleLive() }
    }
    ps.foreach(p => at(p)(p.end()))
  }

  /** The window's phases taken unit-major when fused, consecutive phases of [[phaseNames]]; the rest run phase-major over the kept forms. */
  protected def fusedNames: List[String] = phaseNames

  /** `-Yflat-fused-batch`, or the system property `scalac.flat.fused.batch`: units taken through each phase before the next phase. */
  def fusedBatch: Int = math.max(1, math.max(settings.YflatFusedBatch.value, FlatFused.batchProp))

  def orderReport: String = s"${if (fusing) s"unit-major${if (fusedBatch > 1) s" in batches of $fusedBatch" else ""}" else "phase-major"}, peak ${live.peakRows} rows in kept forms (${live.peakCapacity} allocated)"

  def liveReport(): String = s"flat live: ${if (fusing) "unit-major" else "phase-major"}, peak ${live.peakCapacity} rows allocated, ${live.peakRows} written in kept forms"
}

object FlatFused {
  private[flat] val phaseMajorProp = java.lang.Boolean.getBoolean("scalac.flat.phasemajor")
  private val batchProp = Integer.getInteger("scalac.flat.fused.batch", 0)
}
