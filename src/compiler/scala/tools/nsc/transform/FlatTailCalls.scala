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

/**
 * Measurement only: tailcalls over flat trees (`-Yflat-tailcalls`). A masked scan of each member's `DefDef` and
 * `Apply` rows rejects every member without a call to an enclosing method or a `@tailrec` method; the members it keeps
 * take scalac's tail-call transformer on their own and are exported again. Other members are not copied, and a unit
 * none of whose members changed keeps its tree.
 */
trait FlatTailCalls extends Transform { self: TailCalls =>
  import global._
  import definitions._

  private object flatTrees extends FlatTrees { val global: self.global.type = self.global }

  private[this] val ownIn = new FlatBuf(1 << 14)
  private[this] val ownStore = new FlatBuf(1 << 10)
  private[this] var in: FlatBuf = ownIn
  private[this] var store: FlatBuf = ownStore
  private[this] lazy val window: global.flatWindowPre.type = global.flatWindowPre

  /** `-Yflat-tailcalls` and `-Yflat-check`, or the system properties `scalac.flat.tailcalls` and `scalac.flat.check` for test runners; the pre-erasure window implies it. */
  protected def flatTailcallsOn: Boolean = settings.YflatTailcalls.value || java.lang.Boolean.getBoolean("scalac.flat.tailcalls") || window.on
  private def flatCheckOn: Boolean = settings.YflatCheck.value || java.lang.Boolean.getBoolean("scalac.flat.check")

  private object flatStats {
    var flatUnits, sharedUnits, fallbackUnits, mismatches, members, candidates, rewritten = 0
    var rows, visitedRows, redoneRows = 0L
    var exportNs, scanNs, redoNs, importNs, treeNs, fallbackNs, phaseNs = 0L
    val reasons = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    def reset(): Unit = {
      flatUnits = 0; sharedUnits = 0; fallbackUnits = 0; mismatches = 0; members = 0; candidates = 0; rewritten = 0
      rows = 0; visitedRows = 0; redoneRows = 0
      exportNs = 0; scanNs = 0; redoNs = 0; importNs = 0; treeNs = 0; fallbackNs = 0; phaseNs = 0
      reasons.clear()
    }
  }

  override def newPhase(prev: scala.tools.nsc.Phase): StdPhase = if (flatTailcallsOn) new FlatPhase(prev) else super.newPhase(prev)

  class FlatPhase(prev: scala.tools.nsc.Phase) extends StdPhase(prev) with FusedPhase {
    override def apply(unit: CompilationUnit): Unit = {
      val t0 = System.nanoTime
      flatApply(unit, this)
      flatStats.phaseNs += System.nanoTime - t0
    }
    override def run(): Unit = window.runPhase(this)(super.run())
    def begin(): Unit = {
      flatStats.reset()
      tailrecClass = TailrecClass
      if (window.on) window.startPhase(phaseName)
    }
    def end(): Unit = {
      ownIn.clear(); ownStore.clear(); in = ownIn; store = ownStore
      import flatStats._
      def ms(ns: Long) = f"${ns / 1e6}%.1f ms"
      val lines = mutable.ListBuffer(s"tailcalls phase ${ms(phaseNs)}")
      lines += s"flat tailcalls: $flatUnits units ($rows rows, $visitedRows visited by the scan, $members members, $candidates kept by the scan, $rewritten rewritten ($redoneRows rows), $sharedUnits units unchanged) flat, $fallbackUnits units fell back; " +
        s"export ${ms(exportNs)}, scan ${ms(scanNs)}, redo of the kept members ${ms(redoNs)}, import ${ms(importNs)}, tree tailcalls of fallback units ${ms(fallbackNs)}" +
        (if (flatCheckOn) s"; tree tailcalls of the flat units ${ms(treeNs)}; $mismatches mismatches" else "")
      reasons.toList.sortBy(-_._2).foreach { case (r, n) => lines += s"  fallback: $n x $r" }
      if (window.on && window.isLast(phaseName)) lines += window.report()
      window.log(lines.toList)
    }
  }

  private[this] var tailrecClass: Symbol = NoSymbol
  private[this] var transformer: TailCallElimination = null
  private[this] var unitChanged = false
  private[this] var inWindow = false

  private def flatApply(unit: CompilationUnit, ph: scala.tools.nsc.Phase): Unit = {
    import flatStats._
    val firstId = global.getCurrentSymbolIdCount + 1
    val t0 = System.nanoTime
    var form: UnitForm = null
    var undo: window.Snapshot = null
    try {
      inWindow = window.on
      if (inWindow) {
        form = window.formOf(unit); in = form.buf; store = form.store
        undo = new window.Snapshot(form)
      } else {
        in = ownIn; store = ownStore
        in.n = 0; store.n = 0
        flatTrees.exportTree(unit.body, in)
        if (!Driver.isStructural(in, 0)) throw new Unsupported("unit is not a package")
      }
      val t1 = System.nanoTime
      exportNs += t1 - t0
      transformer = null; unitChanged = false
      val redo0 = redoNs
      structural(in, 0, unit)
      val t2 = System.nanoTime
      scanNs += (t2 - t1) - (redoNs - redo0)
      val result =
        if (form ne null) window.finish(unit, form, ph)
        else if (unitChanged) flatTrees.importTree(in, 0) else { sharedUnits += 1; unit.body }
      importNs += System.nanoTime - t2
      flatUnits += 1; rows += in.n
      if (flatCheckOn) {
        val t4 = System.nanoTime
        val expected = newTransformer(unit).transform(unit.body)
        treeNs += System.nanoTime - t4
        val d = new NewSymbolDiff(firstId).diff(if (result ne null) result else unit.body, expected)
        if (d != null) { mismatches += 1; reporter.error(NoPosition, s"flat tailcalls mismatch in ${unit.source}: $d") }
      }
      if (result ne null) unit.body = result
    } catch {
      case u: Unsupported =>
        fallbackUnits += 1; reasons(u.reason) += 1
        if (form ne null) { undo.restore(); window.release(unit) }
        val t = System.nanoTime
        newTransformer(unit).transformUnit(unit)
        fallbackNs += System.nanoTime - t
    } finally {
      transformer = null
      if (!inWindow) { in.clear(); store.clear() }
    }
  }

  /** Visits the members of the package or class at row `i` of `b`, and of the classes among them. */
  private def structural(b: FlatBuf, i: Int, unit: CompilationUnit): Unit = {
    val m = Members.of(b, i)
    // The owner the tree transformer would have for a statement of this table: the class, or the template's dummy for an expression.
    val clazz = b.sym(i).asInstanceOf[Symbol]
    val tmplSym = if (b.tag(i) == CLASSDEF) b.sym(i + 1).asInstanceOf[Symbol] else clazz
    var k = 0
    while (k < m.count) {
      val mb = m.buf(k); val s = m.start(k)
      if (Driver.isStructural(mb, s)) structural(mb, s, unit)
      else {
        flatStats.members += 1
        if (keep(mb, s, s + mb.size(s))) {
          flatStats.candidates += 1
          val t0 = System.nanoTime
          redo(m, k, mb, s, if (mb.tag(s) == DEFDEF || mb.tag(s) == VALDEF) clazz else tmplSym, unit)
          flatStats.redoNs += System.nanoTime - t0
        }
      }
      k += 1
    }
  }

  private[this] var ends = new Array[Int](16)
  private[this] var syms = new Array[AnyRef](16)
  private[this] final val ScanMask = (1L << DEFDEF) | (1L << APPLY)

  /**
   * Whether the tree transformer could change the member in rows `[from, to)`: it holds a call to an enclosing method,
   * or a `@tailrec` method, which the transformer reports on even when it rewrites nothing. Only `DEFDEF` and `APPLY`
   * rows are read; an `APPLY` row's symbol is its function's.
   */
  private def keep(b: FlatBuf, from: Int, to: Int): Boolean = {
    // A member an earlier phase of the window carried as a tree.
    if (b.tag(from) == OPAQUE) return !b.orig(from).isInstanceOf[TypeDef]
    val tag = b.tag; val size = b.size; val sym = b.sym
    var sp = 0; var base = from; var visited = 0
    try {
      while (base < to) {
        var bits = Driver.rowsIn(tag, ScanMask, base, Math.min(to, base + 64))
        while (bits != 0) {
          val i = base + java.lang.Long.numberOfTrailingZeros(bits)
          bits &= bits - 1
          visited += 1
          while (sp > 0 && ends(sp - 1) <= i) sp -= 1
          if (tag(i) == DEFDEF) {
            val d = sym(i).asInstanceOf[Symbol]
            if (d.hasAnnotation(tailrecClass)) return true
            if (sp == ends.length) { ends = java.util.Arrays.copyOf(ends, sp * 2); syms = java.util.Arrays.copyOf(syms, sp * 2) }
            ends(sp) = i + size(i); syms(sp) = d; sp += 1
          } else {
            val f = sym(i); var j = sp - 1
            while (j >= 0) { if (syms(j) eq f) return true; j -= 1 }
          }
        }
        base += 64
      }
      false
    } finally {
      flatStats.visitedRows += visited
      java.util.Arrays.fill(syms, 0, sp, null)
    }
  }

  /** Runs the tree transformer over member `k` of `m`; if it changes the member, exports the result as its new chunk. */
  private def redo(m: Members, k: Int, b: FlatBuf, s: Int, owner: Symbol, unit: CompilationUnit): Unit = {
    val tree = if (inWindow) window.currentTree(b, s) else b.orig(s).asInstanceOf[Tree]
    if (transformer == null) transformer = new TailCallElimination(unit)
    val t = transformer
    val result = t.atOwner(owner)(t.transform(tree))
    if (result ne tree) {
      val at = store.n
      flatTrees.exportTree(result, store)
      m.set(k, store, at)
      unitChanged = true
      flatStats.rewritten += 1; flatStats.redoneRows += b.size(s)
    }
  }

  /** As `FlatTrees.diff`, but a symbol created in the phase matches the one in the same place by name, flags, owner, info and position. */
  private final class NewSymbolDiff(firstId: Int) {
    private[this] val map = mutable.HashMap.empty[Symbol, Symbol]
    private def isNew(s: Symbol) = s != null && s != NoSymbol && s.id >= firstId
    def sameSym(x: Symbol, y: Symbol): Boolean = (x eq y) || isNew(x) && isNew(y) && (map.get(x) match {
      case Some(z) => z eq y
      case None =>
        map(x) = y
        x.name == y.name && x.flags == y.flags && sameSym(x.owner, y.owner) && sameType(x.info, y.info) && x.pos == y.pos
    })
    def sameType(x: Type, y: Type): Boolean = (x eq y) || x != null && y != null && ((x =:= y) || mentionsNew(x) && mentionsNew(y) && x.toString == y.toString)
    /** A cast to an existential type quantifies over symbols made for it, a different one on each side. */
    private def mentionsNew(t: Type) = t.exists(p => isNew(p.typeSymbolDirect) || isNew(p.termSymbol))
    def diff(a: Tree, b: Tree): String =
      if (a eq b) null
      else if (a.getClass ne b.getClass) s"${a.shortClass} vs ${b.shortClass}: $a vs $b"
      else if (!sameSym(a.symbol, b.symbol)) s"symbol of ${a.shortClass}: ${a.symbol} vs ${b.symbol} in $a"
      else if (!sameType(a.tpe, b.tpe)) s"type of ${a.shortClass}: ${a.tpe} vs ${b.tpe} in $a"
      else if (a.pos != b.pos) s"position of ${a.shortClass}: ${a.pos} vs ${b.pos} in $a"
      else {
        val same = (a, b) match {
          case (Literal(x), Literal(y)) => x == y
          case (x: NameTree, y: NameTree) => x.name == y.name
          case _ => true
        }
        if (!same) s"$a vs $b"
        else {
          var as = a.children; var bs = b.children
          while (!as.isEmpty && !bs.isEmpty) {
            val d = diff(as.head, bs.head)
            if (d != null) return d
            as = as.tail; bs = bs.tail
          }
          if (as.isEmpty && bs.isEmpty) null else s"arity of ${a.shortClass}: $a vs $b"
        }
      }
  }
}
