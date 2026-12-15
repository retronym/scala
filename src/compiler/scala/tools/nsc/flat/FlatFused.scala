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
  /** Work for `units` that runs on threads (`-Yflat-threads`), before the phase's pass over them. */
  def prepare(units: Array[scala.tools.nsc.Global#CompilationUnit]): Unit = ()
}

/**
 * Measurement only (`-Yflat-fused`, system property `scalac.flat.fused`): under `-Yflat-window6`, each unit is taken
 * through all of the window's phases, each pass at its own phase, before the next unit; with `-Yflat-fused-batch N`, each
 * group of N units. Phase-major otherwise, and also when the window would end inside (see [[FlatWindow.endsAfter]]).
 */
trait FlatFused { self: FlatWindow =>
  import global._

  def fusedRequested: Boolean = six && (settings.YflatFused.value || FlatFused.sysprop)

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
  def runPhase(p: scala.tools.nsc.Phase with FusedPhase)(phaseMajor: => Unit): Unit = {
    val first = p.name == phaseNames.head
    if (first) {
      live.reset()
      fusing = fusedRequested && phaseNames.init.forall(n => !endsAfter(currentRun.phaseNamed(n))) &&
        phaseNames.forall(n => currentRun.phaseNamed(n).isInstanceOf[FusedPhase])
    }
    if (!fusing) { p.begin(); if (flatThreads > 0) p.prepare(currentRun.units.toArray[scala.tools.nsc.Global#CompilationUnit]); phaseMajor; sampleLive(); p.end() }
    else if (first) runFused()
    if (on && (if (fusing) first else p.name == phaseNames.last)) log(liveReport() :: Nil)
  }

  private def runFused(): Unit = {
    val ps = phaseNames.map(n => currentRun.phaseNamed(n).asInstanceOf[GlobalPhase with FusedPhase])
    def at[T](p: scala.tools.nsc.Phase)(op: => T): T = {
      val g0 = globalPhase; val p0 = phase
      globalPhase = p; phase = p
      try op finally { globalPhase = g0; phase = p0 }
    }
    ps.foreach(p => at(p)(p.begin()))
    val threads = flatThreads > 0
    currentRun.units.grouped(fusedBatch).foreach { us =>
      val batch = us.toArray[scala.tools.nsc.Global#CompilationUnit]
      ps.foreach { p => at(p) { if (threads) p.prepare(batch); us.foreach(p.applyPhase) }; sampleLive() }
    }
    ps.foreach(p => at(p)(p.end()))
  }

  /** `-Yflat-fused-batch`, or the system property `scalac.flat.fused.batch`: units taken through each phase before the next phase. */
  def fusedBatch: Int = math.max(1, math.max(settings.YflatFusedBatch.value, FlatFused.batchProp))

  /** `-Yflat-threads`, or the system property `scalac.flat.threads`: threads for the parts that run units in parallel; 0 for none. */
  def flatThreads: Int = if (!on || checkOn) 0 else math.max(settings.YflatThreads.value, FlatFused.threadsProp)

  /**
   * Runs `task(0)` to `task(n - 1)` on [[flatThreads]] threads, the largest by `size` first, and returns their results in
   * task order. The calling thread waits; an exception of a task is thrown here.
   */
  def inParallel[T: scala.reflect.ClassTag](n: Int, size: Int => Long)(task: Int => T): Array[T] = {
    val pool = FlatFused.pool(flatThreads)
    val order = (0 until n).sortBy(i => -size(i))
    val futures = new Array[java.util.concurrent.Future[T]](n)
    order.foreach(i => futures(i) = pool.submit(new java.util.concurrent.Callable[T] { def call(): T = task(i) }))
    val result = new Array[T](n)
    var i = 0
    while (i < n) {
      try result(i) = futures(i).get()
      catch { case e: java.util.concurrent.ExecutionException => throw e.getCause }
      i += 1
    }
    result
  }

  def liveReport(): String = s"flat live: ${if (fusing) "unit-major" else "phase-major"}, peak ${live.peakCapacity} rows allocated, ${live.peakRows} written in kept forms"
}

object FlatFused {
  private val sysprop = java.lang.Boolean.getBoolean("scalac.flat.fused")
  private val threadsProp = Integer.getInteger("scalac.flat.threads", 0)
  private val batchProp = Integer.getInteger("scalac.flat.fused.batch", 0)

  private[this] val pools = new java.util.concurrent.ConcurrentHashMap[Integer, java.util.concurrent.ExecutorService]
  /** A pool of `n` daemon threads, kept for the JVM's life, so that a warm measurement does not start threads. */
  def pool(n: Int): java.util.concurrent.ExecutorService = pools.computeIfAbsent(n, _ =>
    java.util.concurrent.Executors.newFixedThreadPool(n, { (r: Runnable) =>
      val t = new Thread(r, "scalac-flat-worker"); t.setDaemon(true); t
    }))
}
