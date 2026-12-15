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
 * Measurement only: explicitouter over the pre-erasure window's flat form, as the window's last phase (`-Yflat-window-pre
 * -no-specialization`). As in [[FlatFields]], scalac's transformer walks packages and classes, here over the form's
 * current structure, so the outer fields and accessors a class gains are scalac's, appended to its member table. A
 * member is handed to the transformer if a masked scan finds something explicitouter rewrites (a reference to an outer
 * class's `this`, a constructor of an inner class or a call to one, a pattern matcher's outer test, a type argument
 * that mentions an outer `this`, a class, a tree carried whole); every other member keeps its rows, and a second scan
 * makes the flag writes the tree phase makes at each selection and each tree with a type symbol, through the
 * transformer's own methods for them.
 */
trait FlatExplicitOuter { self: ExplicitOuter =>
  import global._

  private[this] lazy val window: global.flatWindowPre.type = global.flatWindowPre

  /** The pre-erasure window is on and reaches explicitouter, which it does under `-no-specialization`. */
  private[transform] def flatOuterOn: Boolean = window.on && window.phaseNames.contains(phaseName)

  private object oStats {
    var flatUnits, fallbackUnits, mismatches, decisionMismatches, members, candidates, rewritten, added = 0
    var rows, scannedRows = 0L
    var exportNs, structureNs, keepNs, scanNs, redoNs, importNs, treeNs, fallbackNs, phaseNs = 0L
    val reasons = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    val kept = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    def reset(): Unit = {
      flatUnits = 0; fallbackUnits = 0; mismatches = 0; decisionMismatches = 0; members = 0; candidates = 0; rewritten = 0; added = 0
      rows = 0; scannedRows = 0
      exportNs = 0; structureNs = 0; keepNs = 0; scanNs = 0; redoNs = 0; importNs = 0; treeNs = 0; fallbackNs = 0; phaseNs = 0
      reasons.clear(); kept.clear()
    }
  }

  class FlatPhase(prev: scala.tools.nsc.Phase) extends InfoPhase(prev) with FusedPhase {
    override val checkable = false
    override def apply(unit: CompilationUnit): Unit = {
      val t0 = System.nanoTime
      flatApply(unit, this)
      oStats.phaseNs += System.nanoTime - t0
    }
    override def run(): Unit = window.runPhase(this)(super.run())
    def begin(): Unit = { oStats.reset(); window.startPhase(phaseName) }
    def end(): Unit = {
      import oStats._
      def ms(ns: Long) = f"${ns / 1e6}%.1f ms"
      val lines = mutable.ListBuffer(s"explicitouter phase ${ms(phaseNs)}")
      lines += s"flat explicitouter: $flatUnits units ($rows rows, $scannedRows scanned for flags, $members members, $candidates kept by the scan, $rewritten rewritten, $added added) flat, $fallbackUnits units fell back; " +
        s"export ${ms(exportNs)}, structure ${ms(structureNs)}, keep scan ${ms(keepNs)}, flag scan ${ms(scanNs)}, redo of the kept members ${ms(redoNs)}, import ${ms(importNs)}, tree explicitouter of fallback units ${ms(fallbackNs)}" +
        (if (window.checkOn) s"; tree explicitouter for the check ${ms(treeNs)}; $mismatches mismatches, $decisionMismatches decisions that differ" else "")
      kept.toList.sortBy(-_._2).foreach { case (r, n) => lines += s"  kept: $n x $r" }
      reasons.toList.sortBy(-_._2).foreach { case (r, n) => lines += s"  fallback: $n x $r" }
      if (window.isLast(phaseName)) lines += window.report()
      window.log(lines.toList)
      if (mismatches + decisionMismatches > 0) reporter.error(NoPosition, s"flat explicitouter: $mismatches mismatches, $decisionMismatches decisions that differ")
    }
  }

  private def flatApply(unit: CompilationUnit, ph: scala.tools.nsc.Phase): Unit = {
    import oStats._
    val t0 = System.nanoTime
    val check = window.checkOn
    val firstId = global.getCurrentSymbolIdCount + 1
    val form = try window.formOf(unit) catch {
      case u: Unsupported =>
        fallbackUnits += 1; reasons(u.reason) += 1
        val t = System.nanoTime
        newTransformer(unit).transformUnit(unit)
        fallbackNs += System.nanoTime - t
        return
    }
    exportNs += System.nanoTime - t0
    // Under the check `unit.body` is the window's input to this phase; the tree phase sets types in place, so it runs on a copy.
    val before = if (check) duplicateAndKeepPositions(unit.body) else null
    val decisions = if (check) new mutable.HashSet[(Int, Symbol)] else null
    val tr = new FlatOuterTransformer(unit, form, decisions)
    exitingExplicitOuter(tr.run())
    flatUnits += 1; rows += form.buf.n
    val t2 = System.nanoTime
    val result = window.finish(unit, form, ph)
    importNs += System.nanoTime - t2
    if (check) {
      val t3 = System.nanoTime
      val treeDecisions = new mutable.HashSet[(Int, Symbol)]
      val ct = new RecordingTransformer(unit, treeDecisions)
      val expected = exitingExplicitOuter(ct.transform(before))
      treeNs += System.nanoTime - t3
      val d = new window.NewSymbolDiff(firstId).diff(result, expected)
      if (d != null) { mismatches += 1; reporter.error(NoPosition, s"flat explicitouter mismatch in ${unit.source}: $d") }
      if (decisions != treeDecisions) {
        decisionMismatches += 1
        def show(s: collection.Set[(Int, Symbol)]) = s.take(5).map { case (k, sym) => s"${Decision(k)} ${sym.fullLocationString}" }.mkString(", ")
        reporter.error(NoPosition, s"flat explicitouter flag decisions differ in ${unit.source}: flat only ${show(decisions diff treeDecisions)}; tree only ${show(treeDecisions diff decisions)}")
      }
    }
    if (result ne null) unit.body = result
  }

  private final val AccessFlags = Flags.PRIVATE | Flags.PROTECTED
  private final val TypeSym = 0
  private final val NotPrivate = 1
  private final val NotProtected = 2
  private val Decision = Vector("type symbol", "select not private", "select not protected")

  /**
   * For `-Yflat-check`: records, for the symbols that are private or protected, where the tree phase decides to make
   * them neither, independently of whether an earlier write already did. Both sides record through it.
   */
  private def record(clazz: Symbol, decisions: mutable.HashSet[(Int, Symbol)], kind: Int, sym: Symbol, qual: Tree, owner: Symbol): Unit = {
    val raw = sym.rawflags
    kind match {
      case TypeSym => if ((raw & (Flags.PRIVATE | Flags.PROTECTED)) != 0) decisions += ((TypeSym, sym))
      case _ =>
        if ((raw & Flags.PRIVATE) != 0 && (clazz != sym.owner || (closestEnclMethod(owner) hasAnnotation definitions.ScalaInlineClass)) && !sym.isMethodWithExtension)
          decisions += ((NotPrivate, sym))
        val qsym = qual.tpe.widen.typeSymbol
        if ((raw & Flags.PROTECTED) != 0 && (qsym.isTrait || !(qual.isInstanceOf[Super] || (qsym isSubClass clazz))))
          decisions += ((NotProtected, sym))
    }
  }

  /** The tree phase for the check, recording its flag decisions. */
  private final class RecordingTransformer(unit: CompilationUnit, decisions: mutable.HashSet[(Int, Symbol)]) extends ExplicitOuterTransformer(unit) {
    override def typeSymbolSeen(sym: Symbol): Unit = { record(currentClass, decisions, TypeSym, sym, null, null); super.typeSymbolSeen(sym) }
    override def selectFlags(sym: Symbol, qual: Tree, owner: Symbol): Unit = { record(currentClass, decisions, NotPrivate, sym, qual, owner); super.selectFlags(sym, qual, owner) }
  }

  /**
   * Scalac's transformer over the current structure of the form: each statement list it reaches is the member table
   * of the row it came from, followed by the definitions the class gains.
   */
  private final class FlatOuterTransformer(unit: CompilationUnit, form: UnitForm, decisions: mutable.HashSet[(Int, Symbol)]) extends ExplicitOuterTransformer(unit) {
    override def typeSymbolSeen(sym: Symbol): Unit = { if (decisions ne null) record(currentClass, decisions, TypeSym, sym, null, null); super.typeSymbolSeen(sym) }
    override def selectFlags(sym: Symbol, qual: Tree, owner: Symbol): Unit = { if (decisions ne null) record(currentClass, decisions, NotPrivate, sym, qual, owner); super.selectFlags(sym, qual, owner) }

    // The package or class row whose statements `transformStats` is given next, or null.
    private[this] var tableBuf: FlatBuf = null
    private[this] var tableRow = 0
    private[this] var redoing = false

    def run(): Unit = {
      val t0 = System.nanoTime
      // The form's structure as trees, which the rows then take as theirs, so the window's import reuses them.
      val skeleton = window.trees.importTree(form.buf, 0)
      adoptStructure(form.buf, 0, skeleton)
      oStats.structureNs += System.nanoTime - t0
      tableBuf = form.buf; tableRow = 0
      transform(skeleton)
      if (tableBuf ne null) throw new IllegalStateException("flat explicitouter: the unit's statements were not reached")
    }

    private def adoptStructure(b: FlatBuf, i: Int, t: Tree): Unit = {
      b.orig(i) = t
      val body = t match {
        case cd: ClassDef => b.orig(i + 1) = cd.impl; cd.impl.body
        case pd: PackageDef => pd.stats
        case _ => throw new IllegalStateException("flat explicitouter: structure " + t.shortClass)
      }
      val m = Members.of(b, i)
      var k = 0; var l = body
      while (k < m.count) {
        val mb = m.buf(k); val s = m.start(k)
        if (Driver.isStructural(mb, s)) adoptStructure(mb, s, l.head)
        k += 1; l = l.tail
      }
    }

    override def transformStats(stats: List[Tree], exprOwner: Symbol): List[Tree] =
      if (redoing || (tableBuf eq null)) super.transformStats(stats, exprOwner)
      else {
        val b = tableBuf; val i = tableRow
        tableBuf = null
        flatStats(b, i, stats, exprOwner)
        stats
      }

    /** Explicitouter over the members of the package or class at row `i` of `b`, whose statements are `stats`, then the definitions the class gains. */
    private def flatStats(b: FlatBuf, i: Int, stats: List[Tree], exprOwner: Symbol): Unit = {
      val m = Members.of(b, i)
      val clazz = currentOwner
      val n0 = m.count
      var k = 0; var l = stats
      while (k < n0) {
        if (l.isEmpty) throw new IllegalStateException(s"flat explicitouter: $n0 members for ${stats.length} statements of $clazz")
        val stat = l.head
        val mb = m.buf(k); val s = m.start(k)
        if (mb.orig(s) ne stat) throw new IllegalStateException(s"flat explicitouter: member $k of $clazz is not its statement")
        val term = exprOwner != currentOwner && stat.isTerm
        if (Driver.isStructural(mb, s)) {
          tableBuf = mb; tableRow = s
          transform(stat)
          if (tableBuf ne null) throw new IllegalStateException(s"flat explicitouter: the statements of $stat were not reached")
        } else {
          oStats.members += 1
          val t0 = System.nanoTime
          val keep = keepMember(mb, s, clazz)
          val t1 = System.nanoTime
          oStats.keepNs += t1 - t0
          if (keep != null) {
            oStats.candidates += 1; oStats.kept(keep) += 1
            redoing = true
            val r = try { if (term) atOwner(exprOwner)(transform(stat)) else transform(stat) } finally redoing = false
            if (r ne stat) { m.set(k, form.store, exportNew(r)); oStats.rewritten += 1 }
            oStats.redoNs += System.nanoTime - t1
          } else {
            scanFlags(mb, s, if (term) exprOwner else clazz)
            oStats.scanNs += System.nanoTime - t1
          }
        }
        k += 1; l = l.tail
      }
      // The outer field and accessors the class gains, which the tree phase transforms after its statements.
      while (!l.isEmpty) {
        val t0 = System.nanoTime
        val r = transform(l.head)
        m.add(form.store, exportNew(r)); oStats.added += 1
        oStats.redoNs += System.nanoTime - t0
        l = l.tail
      }
    }

    /** `t` exported into the form's store, or carried as one opaque row if the exporter does not take it. */
    private def exportNew(t: Tree): Int =
      try window.exportToStore(form, t)
      catch { case _: Unsupported => form.store.leaf(OPAQUE, null, null, null, t) }

    private[this] final val KeepMask = (1L << THIS) | (1L << APPLY) | (1L << TYPEAPPLY) | (1L << DEFDEF) | (1L << CLASSDEF) | (1L << OPAQUE)
    private[this] var typeMap: OuterTypeMap = null
    private[this] var typeMapClass: Symbol = NoSymbol

    /**
     * Why the tree phase could change the member at row `s` of `b`, a statement of `clazz`, or null: it refers to an
     * outer class's `this`, is or calls a constructor of an inner class, holds an outer test of the pattern matcher or
     * a type argument the outer type map changes, or holds a class or a tree carried whole.
     */
    private def keepMember(b: FlatBuf, s: Int, clazz: Symbol): String = {
      val tag = b.tag; val syms = b.sym
      val to = s + b.size(s)
      var base = s
      while (base < to) {
        var bits = Driver.rowsIn(tag, KeepMask, base, Math.min(to, base + 64))
        while (bits != 0) {
          val r = base + java.lang.Long.numberOfTrailingZeros(bits)
          bits &= bits - 1
          tag(r) match {
            case THIS =>
              val sym = syms(r).asInstanceOf[Symbol]
              if (sym != clazz && !(sym.hasModuleFlag && sym.isStatic)) return "outer this"
            case APPLY =>
              val f = r + 1
              if (tag(f) == SELECT) {
                if ((b.aux(f) eq nme.CONSTRUCTOR) && isInner(syms(f).asInstanceOf[Symbol].owner)) return "inner class constructor call"
                if (tag(f + 1) == APPLY && tag(f + 2) == SELECT && (b.aux(f + 2) eq nme.OUTER_SYNTH)) return "outer test"
              }
            case TYPEAPPLY =>
              var c = r + 1 + b.size(r + 1); val e = r + b.size(r)
              while (c < e) {
                val tp = rowType(b, c)
                if (tp ne null) {
                  if (typeMapClass ne clazz) { typeMap = new OuterTypeMap(clazz); typeMapClass = clazz }
                  if (typeMap(tp.dealias) ne tp) return "type argument"
                }
                c += b.size(c)
              }
            case DEFDEF =>
              val sym = syms(r).asInstanceOf[Symbol]
              if (sym.isClassConstructor && isInner(sym.owner)) return "inner class constructor"
            case CLASSDEF => return "class"
            case _ => return "tree carried whole"
          }
        }
        base += 64
      }
      null
    }

    private def rowType(b: FlatBuf, i: Int): Type = b.tpe(i) match {
      case tp: Type => tp
      case _ => b.orig(i) match { case t: Tree => t.tpe case _ => null }
    }

    private[this] var ends = new Array[Int](16)
    private[this] var owners = new Array[Symbol](16)

    /**
     * The flag writes of the tree phase in the member at row `s` of `b`, which the transformer would enter with owner
     * `owner`: at each row with a type symbol, and at each selection, with the owner the transformer would have there.
     */
    private def scanFlags(b: FlatBuf, s: Int, owner: Symbol): Unit = {
      val tag = b.tag; val size = b.size; val syms = b.sym
      val to = s + size(s)
      var sp = 0
      var r = s
      try {
        while (r < to) {
          while (sp > 0 && ends(sp - 1) <= r) sp -= 1
          val t = tag(r)
          val sym = syms(r) match { case x: Symbol => x case _ => null }
          // Only a private or protected symbol has a flag to write.
          if ((sym ne null) && (sym.rawflags & AccessFlags) != 0) {
            if (sym.isType) typeSymbolSeen(sym)
            if (t == SELECT) selectFlags(sym, b.orig(r + 1).asInstanceOf[Tree], if (sp > 0) owners(sp - 1) else owner)
          }
          if (t == DEFDEF || t == VALDEF || t == FUNCTION) {
            if (sp == ends.length) { ends = java.util.Arrays.copyOf(ends, sp * 2); owners = java.util.Arrays.copyOf(owners, sp * 2) }
            ends(sp) = r + size(r); owners(sp) = sym; sp += 1
          }
          r += 1
        }
      } finally {
        oStats.scannedRows += to - s
        java.util.Arrays.fill(owners.asInstanceOf[Array[AnyRef]], 0, sp, null)
      }
    }
  }
}
