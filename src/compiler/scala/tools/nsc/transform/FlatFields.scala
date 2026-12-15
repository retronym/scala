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
import Tags._
import symtab.Flags

/**
 * Measurement only: fields over the pre-erasure window's flat form (`-Yflat-window-pre`). Scalac's transformer walks
 * packages and classes, so every owner and typer context is the tree phase's, but a statement list it reaches is the
 * member table of the row it came from: the accessors and fields a class gains are inserted into the table, an object
 * becomes its module class's row, and a member is handed to the transformer only if a test of its symbol or a masked
 * scan of its rows finds something fields rewrites (a constant or lazy accessor, a trait val, a local lazy val, object
 * or class). Other members keep their rows.
 */
trait FlatFields { self: Fields =>
  import global._

  private[this] lazy val window: global.flatWindowPre.type = global.flatWindowPre

  private[transform] def flatFieldsOn: Boolean = window.on

  private object fStats {
    var flatUnits, fallbackUnits, mismatches, members, candidates, rewritten, added, removed, modules, opaque = 0
    var rows, visitedRows = 0L
    var exportNs, passNs, redoNs, addNs, importNs, treeNs, fallbackNs, phaseNs = 0L
    val reasons = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    def reset(): Unit = {
      flatUnits = 0; fallbackUnits = 0; mismatches = 0; members = 0; candidates = 0; rewritten = 0; added = 0; removed = 0; modules = 0; opaque = 0
      rows = 0; visitedRows = 0
      exportNs = 0; passNs = 0; redoNs = 0; addNs = 0; importNs = 0; treeNs = 0; fallbackNs = 0; phaseNs = 0
      reasons.clear()
    }
  }

  class FlatPhase(prev: scala.tools.nsc.Phase) extends InfoPhase(prev) with FusedPhase {
    override def apply(unit: CompilationUnit): Unit = {
      val t0 = System.nanoTime
      flatApply(unit, this)
      fStats.phaseNs += System.nanoTime - t0
    }
    override def run(): Unit = window.runPhase(this)(super.run())
    def begin(): Unit = { fStats.reset(); window.startPhase(phaseName) }
    def end(): Unit = {
      import fStats._
      def ms(ns: Long) = f"${ns / 1e6}%.1f ms"
      val lines = mutable.ListBuffer(s"fields phase ${ms(phaseNs)}")
      lines += s"flat fields: $flatUnits units ($rows rows, $visitedRows visited by the scan, $members members, $candidates kept by the scan, $rewritten rewritten, $added added, $removed removed, $modules objects made classes, $opaque carried as trees) flat, $fallbackUnits units fell back; " +
        s"export ${ms(exportNs)}, pass ${ms(passNs)} (of which members added ${ms(addNs)}, redo of the kept members ${ms(redoNs)}), import ${ms(importNs)}, tree fields of fallback units ${ms(fallbackNs)}" +
        (if (window.checkOn) s"; tree fields for the check ${ms(treeNs)}; $mismatches mismatches" else "")
      reasons.toList.sortBy(-_._2).foreach { case (r, n) => lines += s"  fallback: $n x $r" }
      if (window.isLast(phaseName)) lines += window.report()
      window.log(lines.toList)
      if (mismatches > 0) reporter.error(NoPosition, s"flat fields: $mismatches mismatches")
    }
  }

  /** The flags fields' tree transform writes: `checkAndClear` of the members it synthesizes, and local lazy vals' `resetFlag`. */
  private final val TreeWrites = Flags.NEEDS_TREES | Flags.TRANS_FLAG | Flags.STABLE | Flags.ACCESSOR

  private def flatApply(unit: CompilationUnit, ph: scala.tools.nsc.Phase): Unit = {
    import fStats._
    val t0 = System.nanoTime
    val check = window.checkOn
    val firstId = global.getCurrentSymbolIdCount + 1
    val before = unit.body
    val form = try window.formOf(unit) catch {
      case u: Unsupported =>
        fallbackUnits += 1; reasons(u.reason) += 1
        val t = System.nanoTime
        newTransformer(unit).transformUnit(unit)
        fallbackNs += System.nanoTime - t
        return
    }
    val t1 = System.nanoTime
    exportNs += t1 - t0
    val states = if (check) new window.SymStates(TreeWrites) else null
    val tr = new FlatFieldsTransformer(unit, form, states)
    tr.run()
    val t2 = System.nanoTime
    passNs += t2 - t1
    flatUnits += 1; rows += form.buf.n
    val result = window.finish(unit, form, ph)
    importNs += System.nanoTime - t2
    if (check) {
      // The tree phase from the state the flat pass started in; then the flat pass's state again.
      val t3 = System.nanoTime
      val flatState = states.current()
      states.restoreInitial()
      val expected = newTransformer(unit).transform(before)
      val treeState = states.current()
      treeNs += System.nanoTime - t3
      val diff = new window.NewSymbolDiff(firstId)
      var d = diff.diff(result, expected)
      if (d == null) d = states.compare(flatState, treeState, diff)
      states.restore(flatState)
      if (d != null) { mismatches += 1; reporter.error(NoPosition, s"flat fields mismatch in ${unit.source}: $d") }
    }
    if (result ne null) unit.body = result
  }

  /**
   * Scalac's transformer, which walks the unit's packages and classes and hands each statement list it reaches to
   * [[flatStats]] with the member table of the row the list came from. Inside a member it is handed it behaves as it
   * does in the tree phase.
   */
  private final class FlatFieldsTransformer(unit: CompilationUnit, form: UnitForm, states: window.SymStates) extends FieldsTransformer(unit) {
    // The package or class row whose statements `transformStats` is given next, or null.
    private[this] var tableBuf: FlatBuf = null
    private[this] var tableRow = 0
    private[this] var redoing = false

    def run(): Unit = {
      tableBuf = form.buf; tableRow = 0
      transform(unit.body)
      if (tableBuf ne null) throw new IllegalStateException("flat fields: the unit's statements were not reached")
    }

    override def transformStats(stats: List[Tree], exprOwner: Symbol): List[Tree] =
      if (redoing || (tableBuf eq null)) { if (states ne null) recordDecls(currentOwner); super.transformStats(stats, exprOwner) }
      else {
        val b = tableBuf; val i = tableRow
        tableBuf = null
        flatStats(b, i, stats, exprOwner)
        stats
      }

    /** The fields phase over the members of the package or class at row `i` of `b`, whose statements are `stats`. */
    private def flatStats(b: FlatBuf, i: Int, stats: List[Tree], exprOwner: Symbol): Unit = {
      val m = Members.of(b, i)
      val clazz = currentOwner
      if (m.count != stats.length) throw new IllegalStateException(s"flat fields: ${m.count} members for ${stats.length} statements of $clazz")
      // Members the class gains, made before its statements are transformed, as the tree phase makes them.
      val t0 = System.nanoTime
      if (states ne null) recordDecls(clazz)
      val added = if (!clazz.isClass || clazz.isPackageClass) Nil else fieldsAndAccessors(clazz).flatMap(explodeThicket)
      fStats.addNs += System.nanoTime - t0
      var out: mutable.ArrayBuffer[AnyRef] = null // the new table, as (buffer, row) pairs, once it differs
      def startOut(upTo: Int): Unit = {
        out = new mutable.ArrayBuffer[AnyRef](m.count * 2 + added.length * 2)
        added.foreach { t => val (eb, er) = exportNew(t); out += eb; out += Integer.valueOf(er) }
        var j = 0
        while (j < upTo) { out += m.buf(j); out += Integer.valueOf(m.start(j)); j += 1 }
      }
      if (added.nonEmpty) { startOut(0); fStats.added += added.length }
      var k = 0; var l = stats
      while (k < m.count) {
        val stat = l.head
        val mb = m.buf(k); val s = m.start(k)
        if (mb.orig(s) ne stat) throw new IllegalStateException(s"flat fields: member $k of $clazz is not its statement")
        var replaced: List[Tree] = null
        if (Driver.isStructural(mb, s)) {
          tableBuf = mb; tableRow = s
          val r = transform(stat)
          if (tableBuf ne null) throw new IllegalStateException(s"flat fields: the statements of $stat were not reached")
          if (stat.isInstanceOf[ModuleDef]) r match {
            case cd: ClassDef => mb.orig(s) = cd; mb.sym(s) = cd.symbol; mb.tpe(s) = cd.tpe; fStats.modules += 1
            case _ => throw new IllegalStateException(s"flat fields: $stat became ${r.shortClass}")
          }
        } else {
          fStats.members += 1
          if (keep(mb, s, stat, clazz)) {
            fStats.candidates += 1
            if (states ne null) recordDefs(mb, s)
            val t1 = System.nanoTime
            redoing = true
            val r = try { if (exprOwner != currentOwner && stat.isTerm) atOwner(exprOwner)(transform(stat)) else transform(stat) } finally redoing = false
            fStats.redoNs += System.nanoTime - t1
            if (r ne stat) { replaced = explodeThicket(r); fStats.rewritten += 1; if (replaced.isEmpty) fStats.removed += 1 }
          }
        }
        if (replaced ne null) {
          if (out eq null) startOut(k)
          replaced.foreach { t => val (eb, er) = exportNew(t); out += eb; out += Integer.valueOf(er) }
        } else if (out ne null) { out += mb; out += Integer.valueOf(s) }
        k += 1; l = l.tail
      }
      if (out ne null) {
        m.select(Array.emptyIntArray, 0)
        var j = 0
        while (j < out.length) { m.add(out(j).asInstanceOf[FlatBuf], out(j + 1).asInstanceOf[Integer].intValue); j += 2 }
      }
    }

    /** For the check: the members of class `clazz` after fields, whose flags the info transform has just set and the tree transform clears. */
    private def recordDecls(clazz: Symbol): Unit =
      if (clazz.isClass && !clazz.isPackageClass) afterOwnPhase(clazz.info.decls).foreach(states.recordNow)

    /** For the check: the symbols defined in the member at row `s` of `b`, whose owners and flags a redo may change. */
    private def recordDefs(b: FlatBuf, s: Int): Unit = {
      var r = s; val e = s + b.size(s)
      while (r < e) {
        b.tag(r) match {
          case VALDEF | DEFDEF | CLASSDEF | FUNCTION | LABELDEF | BIND => states.record(b.sym(r).asInstanceOf[Symbol])
          case _ =>
        }
        r += 1
      }
    }

    /** `t` exported into the form's store, or carried as one opaque row if the exporter does not take it. */
    private def exportNew(t: Tree): (FlatBuf, Int) =
      try (form.store, window.exportToStore(form, t))
      catch { case _: Unsupported => fStats.opaque += 1; (form.store, form.store.leaf(OPAQUE, null, null, null, t)) }

    private[this] final val ScanMask = (1L << CLASSDEF) | (1L << VALDEF) | (1L << DEFDEF)

    /**
     * Whether the tree phase could change the member `stat` at row `s` of `b`, a statement of `clazz`: an accessor
     * with a constant type, a val without a field, a val with a constant type, or rows holding a class, an object, a
     * lazy val or an accessor.
     */
    private def keep(b: FlatBuf, s: Int, stat: Tree, clazz: Symbol): Boolean = {
      val sym = stat.symbol
      stat match {
        case dd: DefDef =>
          if (sym.hasFlag(Flags.ACCESSOR) && (dd.rhs ne EmptyTree) && !sym.hasFlag(Flags.PRESUPER) && !clazz.isTrait &&
            fieldMemoizationIn(sym, clazz).constantTyped) return true
        case vd: ValDef =>
          if (sym.hasFlag(Flags.ACCESSOR)) return true
          if ((vd.rhs ne EmptyTree) && !sym.hasFlag(Flags.PRESUPER) && clazz.isClass && fieldMemoizationIn(sym, clazz).constantTyped) return true
        case _ =>
          if (b.tag(s) == OPAQUE) return !stat.isInstanceOf[TypeDef]
      }
      val tag = b.tag; val syms = b.sym
      val to = s + b.size(s)
      var base = s + 1; var visited = 0
      try {
        while (base < to) {
          var bits = Driver.rowsIn(tag, ScanMask, base, Math.min(to, base + 64))
          while (bits != 0) {
            val r = base + java.lang.Long.numberOfTrailingZeros(bits)
            bits &= bits - 1
            visited += 1
            if (tag(r) == CLASSDEF) return true
            val rs = syms(r); if ((rs ne null) && rs.asInstanceOf[Symbol].hasFlag(Flags.ACCESSOR | Flags.LAZY)) return true
          }
          base += 64
        }
        false
      } finally fStats.visitedRows += visited
    }
  }
}
