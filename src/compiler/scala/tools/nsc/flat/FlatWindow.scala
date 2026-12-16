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
import scala.tools.nsc.Global

/**
 * The flat form of one compilation unit, kept from the first phase of the window to the last. `buf` holds the export;
 * `store` the chunks the phases add or rebuild.
 */
final class UnitForm(val buf: FlatBuf, val store: FlatBuf) {
  /** Classes the exports into this form found inside member chunks. */
  var classesInMembers = 0
  /** Whether the form was exported at the window's first phase, for the count of units kept to its end. */
  var fromStart = false
}

/**
 * As lambdalift's tree rewrite, which gives each tree `lifted` of its type: a row whose type column differs from its
 * tree's gives the tree that type, in place when the tree is reused. A leaf marked changed only for its type is its own
 * tree, and is no longer marked once imported.
 */
abstract class RetypingTrees extends FlatTrees {
  import global._
  override def importTree(b: FlatBuf, i: Int): Tree = {
    val t = b.orig(i) match {
      case ot: Tree if b.size(i) == 1 && (b.flags(i) & FlatBuf.DIRTY) != 0 && retypedLeaf(b.tag(i)) =>
        b.flags(i) = (b.flags(i) & ~FlatBuf.DIRTY).toByte
        ot
      case _ => super.importTree(b, i)
    }
    b.tpe(i) match {
      case tp: Type if (t.tpe ne tp) && (t ne EmptyTree) => t.setType(tp)
      case _ =>
    }
    t
  }
  private def retypedLeaf(t: Byte) = t == Tags.IDENT || t == Tags.THIS || t == Tags.LITERAL || t == Tags.TYPETREE
}

/**
 * Measurement only (`-Yflat-window`): one export per unit before the first flat phase of the window and one import after
 * the last, with the flat form kept between them. Each flat phase still runs in its own phase slot, over all units, so
 * symbol reads see the phase they see today.
 *
 * Between the phases of the window `unit.body` is the tree from before the window. The flat form is imported at a
 * boundary when something outside the window could read the tree there (see [[endsAfter]]), and then the next phase
 * exports again.
 */
abstract class FlatWindow {
  val global: Global
  import global._

  object trees extends FlatTrees { val global: FlatWindow.this.global.type = FlatWindow.this.global }

  /**
   * The phases of the window, in order: constructors to cleanup, or under [[six]] lambdalift to cleanup and delambdafy,
   * which runs only when lambdas are compiled to methods (`-Ydelambdafy:method`).
   */
  def phaseNames: List[String] =
    if (!six) FlatWindow.fourPhases
    else if (settings.Ydelambdafy.value == "method") { if (seven) FlatWindow.sevenPhases else FlatWindow.sixPhases }
    else if (seven) "posterasure" :: FlatWindow.fivePhases else FlatWindow.fivePhases

  /** `-Yflat-window6`, or the system property `scalac.flat.window6`: the window reaches from lambdalift to delambdafy. */
  def six: Boolean = settings.YflatWindow6.value || FlatWindow.sysprop6 || seven

  /** `-Yflat-window7`, or the system property `scalac.flat.window7`: the window reaches from posterasure to delambdafy. */
  def seven: Boolean = settings.YflatWindow7.value || FlatWindow.sysprop7

  /** `-Yflat-window` or [[six]], or the system property `scalac.flat.window` for test runners that do not pass options through. */
  def on: Boolean = settings.YflatWindow.value || FlatWindow.sysprop || six

  /** Whether phase `name` is the window's last, which reports the window's statistics. */
  def isLast(name: String): Boolean = phaseNames.last == name

  /** At the start of phase `name`: resets the statistics if it is the window's first. */
  def startPhase(name: String): Unit = if (phaseNames.head == name) stats.reset()

  /** `-Yflat-check`, or the system property `scalac.flat.check` with the window on, for test runners. */
  def checkOn: Boolean = settings.YflatCheck.value || on && java.lang.Boolean.getBoolean("scalac.flat.check")

  private[this] val forms = perRunCaches.newMap[CompilationUnit, UnitForm]()

  object stats {
    var exports, imports, adopted, restores, released, dropped, refreshed, reexported, endToEnd = 0
    var exportRows, capacityRows, adoptedRows, storeRows, refreshedRows = 0L
    var exportNs, importNs, adoptNs, snapshotNs, refreshNs = 0L
    def reset(): Unit = {
      exports = 0; imports = 0; adopted = 0; restores = 0; released = 0; dropped = 0; refreshed = 0; reexported = 0; endToEnd = 0
      exportRows = 0; capacityRows = 0; adoptedRows = 0; storeRows = 0; refreshedRows = 0
      exportNs = 0; importNs = 0; adoptNs = 0; snapshotNs = 0; refreshNs = 0
    }
  }

  /** Rows per source character over the exports so far, to size each unit's buffer so it seldom grows. */
  private[this] var rowsPerChar = 0.06

  /** Each kept form, for measurement. */
  def foreachForm(f: UnitForm => Unit): Unit = forms.valuesIterator.foreach(f)

  /** The form of `unit` kept by an earlier phase of the window, or null. */
  def kept(unit: CompilationUnit): UnitForm = forms.getOrElse(unit, null)

  /** The form of `unit`: kept by an earlier phase, or exported from `unit.body` now. Throws [[Unsupported]] if the export fails. */
  def formOf(unit: CompilationUnit): UnitForm = {
    val f = kept(unit)
    if (f ne null) f else exportUnit(unit)
  }

  private def exportUnit(unit: CompilationUnit): UnitForm = {
    val t0 = System.nanoTime
    val chars = unit.source.content.length
    val buf = new FlatBuf(math.max(256, (chars * rowsPerChar * 1.15).toInt))
    trees.exportTree(unit.body, buf)
    if (!Driver.isStructural(buf, 0) || buf.tag(0) != Tags.PACKAGEDEF) throw new Unsupported("unit is not a package")
    val f = new UnitForm(buf, new FlatBuf(256))
    f.classesInMembers = trees.classesInMembers
    f.fromStart = globalPhase.name == phaseNames.head
    stats.exports += 1; stats.exportRows += buf.n; stats.capacityRows += buf.tag.length
    if (chars > 0) rowsPerChar = rowsPerChar * 0.9 + (buf.n.toDouble / chars) * 0.1
    stats.exportNs += System.nanoTime - t0
    f
  }

  /** Exports `tree` into the form's store, returning its row there: a class that took a tree phase inside the window. */
  def exportToStore(f: UnitForm, tree: Tree): Int = {
    val t0 = System.nanoTime
    val at = f.store.n
    trees.exportTree(tree, f.store)
    f.classesInMembers += trees.classesInMembers
    stats.exportRows += f.store.n - at
    stats.exportNs += System.nanoTime - t0
    at
  }

  /**
   * Whether the window ends after phase `ph`: it is the last phase of the window, the next phase is not the window's
   * next, or something outside the window reads the trees at the boundary after it (`-Vprint`, `-Ycheck`, `-Vbrowse`,
   * `-Yvalidate-pos`, `-Yshow-syms`, an error that stops the run).
   */
  def endsAfter(ph: scala.tools.nsc.Phase): Boolean = {
    val i = phaseNames.indexOf(ph.name)
    def readsTrees(p: scala.tools.nsc.Phase) =
      settings.Xprint.containsPhase(p) || settings.check.containsPhase(p) || settings.browse.containsPhase(p) || settings.Yvalidatepos.containsPhase(p)
    var next = ph.next
    var spanned = false
    // a run that stops early (`-Ystop-after`) has no phase after its last
    while (next != null && passesOver(next) && (next.next ne next)) { spanned ||= readsTrees(next); next = next.next }
    i < 0 || i == phaseNames.length - 1 || next == null || next.name != phaseNames(i + 1) || spanned ||
      readsTrees(ph) || settings.Yshowsyms.value || reporter.hasErrors
  }

  /** A phase between two of the window's that reads and writes no tree, which the window spans: none by default. */
  protected def passesOver(ph: scala.tools.nsc.Phase): Boolean = false

  /**
   * At the end of phase `ph` for `unit`: keeps the form for the next phase, or imports it if the window ends here. Returns
   * the tree for `unit.body`, which the caller assigns; null when `unit.body` stays the tree from before the window.
   * Under `-Yflat-check` the form is imported at every boundary for the comparison, and kept.
   */
  def finish(unit: CompilationUnit, f: UnitForm, ph: scala.tools.nsc.Phase, importer: Importer = trees): Tree =
    if (endsAfter(ph)) {
      forms.remove(unit)
      if (f.fromStart && ph.name == phaseNames.last) stats.endToEnd += 1
      importForm(f, importer)
    }
    else {
      forms(unit) = f
      if (checkOn) importForm(f, importer) else null
    }

  /** Before a tree phase runs on `unit`: imports the kept form, if any, into `unit.body` and drops it. */
  def release(unit: CompilationUnit): Unit = {
    val f = kept(unit)
    if (f ne null) { forms.remove(unit); unit.body = importForm(f); stats.released += 1 }
  }

  /** Drops the kept form of `unit`, which the caller has imported itself. */
  def drop(unit: CompilationUnit): Unit = { forms.remove(unit); stats.dropped += 1 }

  /** A converter of this window's global; a phase whose tree phase imports differently passes its own to [[finish]]. */
  type Importer = FlatTrees { val global: FlatWindow.this.global.type }

  private def importForm(f: UnitForm, importer: Importer = trees): Tree = {
    val t0 = System.nanoTime
    val t = importer.importTree(f.buf, 0)
    importer.dropTransientPositions()
    stats.imports += 1; stats.storeRows += f.store.n
    stats.importNs += System.nanoTime - t0
    t
  }

  /**
   * The current tree of the member chunk at row `s` of `b`. A chunk that an earlier phase of the window rebuilt is
   * imported, and its rows take the imported trees as theirs, so the window's last import reuses them.
   */
  def currentTree(b: FlatBuf, s: Int): Tree = b.orig(s) match {
    case t: Tree if (b.flags(s) & FlatBuf.DIRTY) == 0 => t
    case _ =>
      val t0 = System.nanoTime
      val t = trees.adoptTree(b, s)
      stats.adopted += 1; stats.adoptedRows += b.size(s)
      stats.adoptNs += System.nanoTime - t0
      t
  }

  private[this] lazy val retyping = new RetypingTrees { val global: FlatWindow.this.global.type = FlatWindow.this.global }

  /**
   * At the end of lambdalift for the form `f`: the top-level classes that took the tree rewrite, `replaced` by their row in
   * `f.buf`, are exported into the store, and every chunk the flat rewrite changed is imported as lambdalift's importer
   * imports it and adopted, as are the classes and packages around it. The form then reads as a fresh export of
   * lambdalift's result, which is what constructors and the uninitialised-read check read. Returns false, with the form's
   * rows as they were, if a replaced class cannot be exported; the unit then leaves the window.
   */
  def afterLambdaLift(f: UnitForm, replaced: collection.Map[Int, Tree]): Boolean = {
    val t0 = System.nanoTime
    f.classesInMembers = 0
    if (replaced.nonEmpty) {
      val sets = mutable.ArrayBuffer.empty[(Members, Int, Int)]
      try replaced.foreach { case (row, t) => val (m, k) = entryOf(f.buf, 0, row); sets += ((m, k, exportToStore(f, t))) }
      catch { case _: Unsupported => return false }
      sets.foreach { case (m, k, s) => m.set(k, f.store, s) }
    }
    refresh(f, f.buf, 0)
    stats.refreshNs += System.nanoTime - t0
    true
  }

  /** The table and index of the entry for row `row` of `b` among the package tables under the package at row `i` of `b`. */
  private def entryOf(b: FlatBuf, i: Int, row: Int): (Members, Int) = {
    val m = Members.of(b, i)
    var k = 0
    while (k < m.count) {
      val mb = m.buf(k); val s = m.start(k)
      if ((mb eq b) && s == row) return (m, k)
      if (mb.tag(s) == Tags.PACKAGEDEF) { val r = entryOf(mb, s, row); if (r ne null) return r }
      k += 1
    }
    null
  }

  private def stale(b: FlatBuf, i: Int): Boolean = (b.flags(i) & FlatBuf.DIRTY) != 0 || !b.orig(i).isInstanceOf[Tree]

  private def adopt(b: FlatBuf, i: Int): Unit = { retyping.adoptTree(b, i); stats.refreshed += 1; stats.refreshedRows += b.size(i) }

  /**
   * Member `k` of `m`, a chunk lambdalift changed: adopted, or if lambdalift carried a tree as an opaque row (a proxy
   * parameter or field, a static qualifier), imported and exported again into the store, as the later phases read those
   * rows' symbols.
   */
  private def refreshMember(f: UnitForm, m: Members, k: Int): Unit = {
    val b = m.buf(k); val s = m.start(k); val e = s + b.size(s)
    var r = s
    while (r < e && b.tag(r) != Tags.OPAQUE) r += 1
    if (r == e) adopt(b, s)
    else {
      val t = retyping.importTree(b, s)
      stats.refreshed += 1; stats.refreshedRows += b.size(s); stats.reexported += 1
      m.set(k, f.store, exportToStore(f, t))
    }
  }

  /**
   * Adopts the stale chunks of the package or class at row `i` of `b` and of what it contains, then the package or class
   * itself if anything in it changed. Returns whether it did.
   */
  private def refresh(f: UnitForm, b: FlatBuf, i: Int): Boolean = {
    val m = Members.of(b, i)
    var changed = m.changed || (b.flags(i) & FlatBuf.DIRTY) != 0
    if (b.tag(i) == Tags.CLASSDEF) {
      val t = i + 1
      if ((b.flags(t) & FlatBuf.DIRTY) != 0) changed = true
      // The parents and the self definition.
      var c = t + 1; var n = b.n1(t) + 1
      while (n > 0) { if (stale(b, c)) { adopt(b, c); changed = true }; c += b.size(c); n -= 1 }
    }
    var k = 0
    while (k < m.count) {
      val mb = m.buf(k); val s = m.start(k)
      if (Driver.isStructural(mb, s)) { if (refresh(f, mb, s)) changed = true }
      // A proxy field is an opaque row with its tree as `orig`.
      else if (stale(mb, s) || mb.tag(s) == Tags.OPAQUE) { refreshMember(f, m, k); changed = true }
      k += 1
    }
    if (changed) {
      val t = retyping.importTree(b, i)
      b.orig(i) = t; b.flags(i) = (b.flags(i) & ~FlatBuf.DIRTY).toByte
      t match {
        case cd: ClassDef => b.orig(i + 1) = cd.impl; b.flags(i + 1) = (b.flags(i + 1) & ~FlatBuf.DIRTY).toByte
        case _ =>
      }
    }
    changed
  }

  /** The member tables under the package at row 0 of `f.buf`, with their contents, to undo a phase that falls back midway. */
  final class Snapshot(f: UnitForm) {
    private[this] val tables = mutable.ArrayBuffer.empty[(Members, Members)]
    private[this] val rows = mutable.ArrayBuffer.empty[(FlatBuf, Int, AnyRef, AnyRef, Byte)]
    locally {
      val t0 = System.nanoTime
      def walk(m: Members): Unit = {
        tables += ((m, m.copy()))
        var k = 0
        while (k < m.count) {
          val mb = m.buf(k); val s = m.start(k)
          if (Driver.isStructural(mb, s)) walk(Members.of(mb, s))
          k += 1
        }
      }
      walk(Members.of(f.buf, 0))
      stats.snapshotNs += System.nanoTime - t0
    }
    /** Records row `i` of `b` before a phase writes its type, tree or flags in place. */
    def row(b: FlatBuf, i: Int): Unit = rows += ((b, i, b.tpe(i), b.orig(i), b.flags(i)))
    def restore(): Unit = {
      tables.foreach { case (m, c) => m.restore(c) }
      rows.reverseIterator.foreach { case (b, i, tp, o, fl) => b.tpe(i) = tp; b.orig(i) = o; b.flags(i) = fl }
      stats.restores += 1
    }
  }

  /** The statistics of the run so far, for the log of the window's last phase. */
  /** The order the window ran in and the most rows its kept forms held (`FlatFused`). */
  def orderReport: String

  def report(): String = {
    import stats._
    def ms(ns: Long) = f"${ns / 1e6}%.1f ms"
    s"flat window: $orderReport; $endToEnd units end to end, $exports exports ($exportRows rows written, $capacityRows rows allocated for exports, $storeRows rows in stores at import), $imports imports, " +
      s"$adopted chunks imported for a later phase ($adoptedRows rows), $refreshed chunks imported after lambdalift ($refreshedRows rows, $reexported of them exported again), $restores units restored and $released imported for a tree phase, $dropped left the window early; " +
      s"export ${ms(exportNs)}, import ${ms(importNs)}, chunk imports ${ms(adoptNs)}, imports after lambdalift ${ms(refreshNs)}, snapshots ${ms(snapshotNs)}"
  }

  /** Statistics lines go to the file named by the system property `scalac.flat.log`, else to the console. */
  def log(lines: Seq[String]): Unit = FlatWindow.log(reporter.echo(_), lines, currentRun.units.map(_.source.path).take(1).mkString)
}

object FlatWindow {
  private val fourPhases = List("constructors", "flatten", "mixin", "cleanup")
  private val fivePhases = "lambdalift" :: fourPhases
  private val sixPhases = fivePhases :+ "delambdafy"
  private val sevenPhases = "posterasure" :: sixPhases
  private val sysprop = java.lang.Boolean.getBoolean("scalac.flat.window")
  private val sysprop6 = java.lang.Boolean.getBoolean("scalac.flat.window6")
  private val sysprop7 = java.lang.Boolean.getBoolean("scalac.flat.window7")
  private val statsFile = System.getProperty("scalac.flat.log")
  def log(echo: String => Unit, lines: Seq[String], src: => String): Unit =
    if (statsFile == null) lines.foreach(echo)
    else {
      val w = new java.io.FileWriter(statsFile, true)
      try w.write(lines.map(l => s"$src | $l\n").mkString) finally w.close()
    }
}
