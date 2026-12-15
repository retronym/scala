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
 * Measurement only: lambdalift's rewrite over flat trees (`-Yflat-lambdalift`). scalac's analysis (free variables,
 * renaming, proxies) runs as it does in the tree phase; the flat pass replaces the rewrite for the top-level classes
 * it handles, and a class it does not handle takes scalac's rewrite.
 */
object FlatLambdaLift {
  /** Bits of `LambdaLifter.touchedIn`: the statement holds something the rewrite changes; it defines a local class. */
  final val TOUCHED = 1
  final val HAS_LOCAL_CLASS = 2
  /** In `LambdaLifter.touchedRows`, the shift of a local definition's bits. */
  final val LOCAL_SHIFT = 2

  /** Statements of one template or package body, in order, with their bits. */
  final class Touched {
    var trees = new Array[AnyRef](4)
    var bits = new Array[Int](4)
    var n = 0
    def add(t: AnyRef, b: Int): Int = {
      if (n == trees.length) { trees = java.util.Arrays.copyOf(trees, n * 2); bits = java.util.Arrays.copyOf(bits, n * 2) }
      trees(n) = t; bits(n) = b; n += 1
      n - 1
    }
  }

  /** Walks a body's statements in order against its `Touched`: `bitsOf` is called with each statement in turn. */
  final class TouchedCursor(l: Touched) {
    private[this] var p = 0
    def bitsOf(stat: AnyRef): Int =
      if ((l ne null) && p < l.n && (l.trees(p) eq stat)) { p += 1; l.bits(p - 1) } else 0
  }
}

trait FlatLambdaLift { self: LambdaLift =>
  import global._
  import FlatLambdaLift.HAS_LOCAL_CLASS

  private object flatTrees extends RetypingTrees { val global: self.global.type = self.global }

  private[this] val ownIn = new FlatBuf(1 << 14)
  private[this] val ownBufs = mutable.ArrayBuffer(new FlatBuf(1 << 12))
  /** The unit's rows; under `-Yflat-window6` the kept form's export. */
  private[this] var in = ownIn
  /**
   * Chunks the flat rewrite wrote: rewritten members in `bufs(0)`, and a definition lifted out of a chunk of
   * `bufs(d - 1)` in `bufs(d)`, so that each chunk is written once, contiguously, while the one it leaves is open.
   * Under `-Yflat-window6` the kept form's store, then buffers of the unit's own, kept with the form.
   */
  private[this] var bufs = ownBufs
  private[this] def store = bufs(0)
  private def buf(d: Int): FlatBuf = { while (bufs.length <= d) bufs += new FlatBuf(1 << 10); bufs(d) }

  private object llStats {
    var flatUnits, mixedUnits, fallbackUnits, flatClassCount, untouchedClasses, treeClasses, mismatches, retypeBugs, writeMismatches = 0
    var liftedClasses, retypedRows, liftedInPlace, liftedCopied, copiedMembers, methodRefs, proxyRefs, freeArgs, freeParams, unwraps, outerPaths, capturedVars, compactedMembers, inPlaceMembers, liftEdited = 0
    var copiedRows, rowsWritten, liftedRowsWritten, scannedRows, compactedRows, inPlaceRows, inPlaceWritten = 0L
    var compactNs = 0L
    var flatRows, treeRows = 0L
    var classifyNs, analysisNs, exportNs, passNs, fallbackNs, importNs, treeNs, phaseNs = 0L
    val classReasons = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    val unitReasons = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    def reset(): Unit = {
      flatUnits = 0; liftedClasses = 0; retypedRows = 0; liftedInPlace = 0; liftedCopied = 0; copiedMembers = 0; methodRefs = 0; proxyRefs = 0; freeArgs = 0; freeParams = 0; unwraps = 0; outerPaths = 0; capturedVars = 0; copiedRows = 0; rowsWritten = 0; liftedRowsWritten = 0; scannedRows = 0; writeMismatches = 0; mixedUnits = 0; fallbackUnits = 0; flatClassCount = 0; untouchedClasses = 0; treeClasses = 0; mismatches = 0; retypeBugs = 0
      flatRows = 0; treeRows = 0; compactedMembers = 0; compactedRows = 0; compactNs = 0; inPlaceMembers = 0; inPlaceRows = 0; inPlaceWritten = 0; liftEdited = 0
      classifyNs = 0; analysisNs = 0; exportNs = 0; passNs = 0; fallbackNs = 0; importNs = 0; treeNs = 0; phaseNs = 0
      classReasons.clear(); unitReasons.clear()
    }
  }

  /** `lifted` of the types retyping met in the run. */
  private[this] val liftedCache = new java.util.IdentityHashMap[Type, Type](1 << 16)

  private val verifyRetype = java.lang.Boolean.getBoolean("scalac.flat.ll.verify")

  /** `-Yflat-lambdalift` and `-Yflat-check`, or the system properties `scalac.flat.lambdalift` and `scalac.flat.check` for test runners that do not pass options through. */
  private[transform] def flatLambdaliftOn: Boolean = settings.YflatLambdalift.value || java.lang.Boolean.getBoolean("scalac.flat.lambdalift") || window.six
  private def flatCheckOn: Boolean = settings.YflatCheck.value || java.lang.Boolean.getBoolean("scalac.flat.check")
  private[this] lazy val window: global.flatWindow.type = global.flatWindow

  class FlatPhase(prev: scala.tools.nsc.Phase) extends InfoPhase(prev) with FusedPhase {
    override def apply(unit: CompilationUnit): Unit = {
      val t0 = System.nanoTime
      flatApply(unit, this)
      llStats.phaseNs += System.nanoTime - t0
    }
    override def run(): Unit = window.runPhase(this)(super.run())
    def begin(): Unit = {
      llStats.reset()
      treeAnalysis = java.lang.Boolean.getBoolean("scalac.flat.ll.treeAnalysis")
      inPlaceMode = System.getProperty("scalac.flat.ll.inplace", "never")
      adopt = System.getProperty("scalac.flat.ll.adopt", "none")
      window.startPhase(phaseName)
      liftedCache.clear()
    }
    def end(): Unit = {
      liftedCache.clear(); ownIn.clear(); ownBufs.foreach(_.clear())
      in = ownIn; bufs = ownBufs
      import llStats._
      def ms(ns: Long) = f"${ns / 1e6}%.1f ms"
      val lines = new mutable.ListBuffer[String]
      lines += s"lambdalift phase ${ms(phaseNs)}"
      lines += (s"flat lambdalift: classes $flatClassCount flat ($untouchedClasses untouched), $treeClasses tree; units $flatUnits all flat, $mixedUnits mixed, $fallbackUnits all tree; rows $flatRows in flat classes, $treeRows in tree classes, $scannedRows scanned; $copiedMembers members copied ($copiedRows rows in, $rowsWritten rows written, $liftedRowsWritten of them in lifted chunks), $inPlaceMembers rewritten in place ($inPlaceRows rows in, $inPlaceWritten rows written, $liftEdited methods lifted from them with edits), lifted $liftedInPlace methods in place, $liftedCopied copied and $liftedClasses classes, $retypedRows rows retyped, $methodRefs method refs, $proxyRefs proxy refs, $freeArgs free args, $freeParams free params, $unwraps unwraps, $outerPaths outer paths, $capturedVars captured variables, $compactedMembers members with reference rows compacted ($compactedRows rows); " +
        s"analysis ${ms(analysisNs)}, export ${ms(exportNs)}, flat pass ${ms(passNs)} (of which classifying scan ${ms(classifyNs)}), import ${ms(importNs)} (of which compaction ${ms(compactNs)}), tree rewrite of fallback classes ${ms(fallbackNs)}" +
        (if (verifyRetype) s"; $retypeBugs untouched classes with a type lambdalift changes" else "") +
        (if (flatCheckOn) s"; tree rewrite of whole units for the check ${ms(treeNs)}; $mismatches mismatches, $writeMismatches symbol writes that differ" else ""))
      classReasons.toList.sortBy(-_._2).foreach { case (r, n) => lines += s"  class fallback: $n x $r" }
      unitReasons.toList.sortBy(-_._2).foreach { case (r, n) => lines += s"  unit fallback: $n x $r" }
      window.log(lines.toList)
      if (writeMismatches > 0) reporter.error(NoPosition, s"flat lambdalift: $writeMismatches symbol writes differ from the tree rewrite's")
    }
  }

  /** The system property `scalac.flat.ll.treeAnalysis`, read per run: the analysis traverses trees before the export rather than reading rows after it. */
  private[this] var treeAnalysis = false

  /**
   * The system property `scalac.flat.ll.inplace`, read per run, for measurement: `never` (the default) copies every
   * touched member; `imported` rewrites in place the members `inPlaceable` accepts when the phase's result is imported,
   * not when the window keeps the form for constructors, which would copy them again to drop their reference rows;
   * `always`. In place writes half the rows and is no faster on Pekko.
   */
  private[this] var inPlaceMode = "never"
  private[this] var inPlaceOn = true

  private def flatApply(unit: CompilationUnit, ph: scala.tools.nsc.Phase): Unit = {
    import llStats._
    val lifter = new LambdaLifter(unit)
    val t0 = System.nanoTime
    if (treeAnalysis) lifter.computeFreeVars()
    val t1 = System.nanoTime
    analysisNs += t1 - t0
    var form: UnitForm = null
    try {
      if (window.six) {
        form = window.formOf(unit)
        in = form.buf; bufs = mutable.ArrayBuffer(form.store)
      } else {
        in.reset()
        flatTrees.exportTree(unit.body, in)
        if (!Driver.isStructural(in, 0) || in.tag(0) != PACKAGEDEF) throw new Unsupported("unit is not a package")
      }
    } catch {
      case u: Unsupported =>
        fallbackUnits += 1; unitReasons(u.reason) += 1
        val t = System.nanoTime
        if (!treeAnalysis) lifter.computeFreeVars()
        unit.body = lifter.rewrite(unit.body)
        lifter.checkLiftedDefsEmpty()
        fallbackNs += System.nanoTime - t
        return
    }
    val t2a = System.nanoTime
    exportNs += t2a - t1
    if (!treeAnalysis) lifter.computeFreeVarsFromRows(in)
    val t2 = System.nanoTime
    analysisNs += t2 - t2a

    inPlaceOn = inPlaceMode match { case "always" => true case "imported" => (form eq null) || window.endsAfter(ph) case _ => false }
    bufs.foreach(_.reset())
    val pass = new UnitPass(lifter)
    afterOwnPhase(pass.pkg(in, 0, Nil))
    bufs.foreach(rowsWritten += _.n); bufs.iterator.drop(1).foreach(liftedRowsWritten += _.n)
    val t3 = System.nanoTime
    passNs += t3 - t2

    val check = flatCheckOn
    val expected = if (check) lifter.rewrite(unit.body) else null
    val t4 = System.nanoTime
    treeNs += t4 - t3

    if (pass.fallbacks.nonEmpty) {
      val bySym = if (check) expected.collect { case cd: ClassDef => cd.symbol -> (cd: Tree) }.toMap else null
      pass.fallbacks.foreach { f =>
        pass.topReplaced(f.row) = if (check) bySym(f.cd.symbol) else lifter.rewriteTopLevel(f.pkgs, f.cd)
      }
    }
    val t5 = System.nanoTime
    fallbackNs += t5 - t4

    // The tree rewrite consumes the lifted-definition buffer of each class it reaches; the flat classes' stay empty.
    if (!check) lifter.liftedDefs.filterInPlace((_, ds) => ds.nonEmpty)
    pass.applySymbolWrites(check)
    val result =
      if ((form ne null) && (if (adopt == "full") window.afterLambdaLift(form, pass.topReplaced) else replaceFallbacks(form, pass.topReplaced))) {
        if (adopt == "chunks") adoptChunks(form.buf, 0)
        if (form.buf.refs > 0) compactRefs(form)
        window.finish(unit, form, ph, flatTrees)
      }
      else { if (form ne null) window.drop(unit); pass.importPackage(in, 0) }
    importNs += System.nanoTime - t5
    lifter.checkLiftedDefsEmpty()

    if (pass.fallbacks.isEmpty) flatUnits += 1
    else if (pass.flatCount == 0) fallbackUnits += 1
    else mixedUnits += 1

    if (check) {
      val d = flatTrees.diff(result, expected)
      if (d != null) { mismatches += 1; reporter.error(NoPosition, s"flat lambdalift mismatch in ${unit.source}: $d") }
    }
    if (result ne null) unit.body = result
  }

  /**
   * The system property `scalac.flat.ll.adopt`, read per run, for measurement: under the window, `full` imports and
   * adopts every chunk the rewrite changed at the end of the phase, with the classes and packages around it; `chunks`
   * adopts the changed member chunks only; `none` (the default) leaves them rows until a later phase reads their trees
   * or the window's last import.
   */
  private[this] var adopt = "none"

  /**
   * Under the window, before constructors, the first phase that does not read reference rows: each member chunk that
   * holds one is copied into the store without them, and its table entry names the copy.
   */
  private def compactRefs(f: UnitForm): Unit = {
    val t0 = System.nanoTime
    def walk(m: Members): Unit = {
      var k = 0
      while (k < m.count) {
        val mb = m.buf(k); val s = m.start(k)
        if (Driver.isStructural(mb, s)) walk(Members.of(mb, s))
        else if (mb.refs > 0 && (mb.flags(s) & FlatBuf.REFS) != 0) {
          val at = f.store.n
          f.store.copySubtree(mb, s)
          m.set(k, f.store, at)
          llStats.compactedMembers += 1; llStats.compactedRows += f.store.n - at
        }
        k += 1
      }
    }
    walk(Members.of(f.buf, 0))
    llStats.compactNs += System.nanoTime - t0
  }

  /** Adopts the member chunks under the package or class at row `i` of `b` that the rewrite changed. */
  private def adoptChunks(b: FlatBuf, i: Int): Unit = {
    val m = Members.of(b, i)
    var k = 0
    while (k < m.count) {
      val mb = m.buf(k); val s = m.start(k)
      if (Driver.isStructural(mb, s)) adoptChunks(mb, s)
      else if ((mb.flags(s) & FlatBuf.DIRTY) != 0 || !mb.orig(s).isInstanceOf[Tree]) flatTrees.adoptTree(mb, s)
      k += 1
    }
  }

  /**
   * Under the window, after the rewrite: the top-level classes that took the tree rewrite, `replaced` by their row in
   * `f.buf`, are exported into the store in place of their rows. Returns false, with the tables as they were, if one
   * cannot be exported; the unit then leaves the window.
   */
  private def replaceFallbacks(f: UnitForm, replaced: collection.Map[Int, Tree]): Boolean = {
    f.classesInMembers = 0
    if (replaced.nonEmpty) {
      val sets = mutable.ArrayBuffer.empty[(Members, Int, Int)]
      def entryOf(b: FlatBuf, i: Int, row: Int): (Members, Int) = {
        val m = Members.of(b, i)
        var k = 0
        while (k < m.count) {
          val mb = m.buf(k); val s = m.start(k)
          if ((mb eq b) && s == row) return (m, k)
          if (mb.tag(s) == PACKAGEDEF) { val r = entryOf(mb, s, row); if (r ne null) return r }
          k += 1
        }
        null
      }
      try replaced.foreach { case (row, t) => val (m, k) = entryOf(f.buf, 0, row); sets += ((m, k, window.exportToStore(f, t))) }
      catch { case _: Unsupported => return false }
      sets.foreach { case (m, k, s) => m.set(k, f.store, s) }
    }
    true
  }

  /** A top-level class that takes scalac's rewrite: its tree, the packages around it, and its row in `in`. */
  private final class Fallback(val cd: ClassDef, val pkgs: List[Tree], val row: Int)

  /** Thrown by the flat rewrite of a class for a case it does not handle; the top-level class takes the tree rewrite. */
  private final class ClassFallback(val reason: String) extends scala.util.control.ControlThrowable

  // Bits of `need`: the row itself is rewritten; some row in its subtree is.
  private final val SELF = 1
  private final val DEEP = 2
  /** On the row of a top-level class the analysis found nothing to rewrite in. */
  private final val UNTOUCHED_TOP = 4
  /** On the first row of a member that defines a local class. */
  private final val LOCAL_CLASS = 8

  private final class UnitPass(lifter: LambdaLifter) {
    val fallbacks = mutable.ArrayBuffer.empty[Fallback]
    /** Rows of top-level classes in `in` whose trees are not imported from rows. */
    val topReplaced = mutable.HashMap.empty[Int, Tree]
    var flatCount = 0

    private[this] val need = new Array[Byte](in.n)

    private def sym(b: FlatBuf, i: Int): Symbol = b.sym(i).asInstanceOf[Symbol]

    def pkg(b: FlatBuf, i: Int, pkgs: List[Tree]): Unit = {
      val pd = b.orig(i).asInstanceOf[PackageDef]
      val ps = pkgs :+ pd
      val end = i + b.size(i)
      val cur = cursor(pd)
      var c = i + 1 + b.size(i + 1)
      while (c < end) {
        val bits = statBits(cur, b, c)
        if (b.tag(c) == PACKAGEDEF) pkg(b, c, ps)
        else if (b.tag(c) == CLASSDEF) topLevel(b, c, ps, bits)
        c += b.size(c)
      }
    }

    private def fallBack(b: FlatBuf, i: Int, pkgs: List[Tree], reasons: String): Unit = {
      llStats.treeClasses += 1; llStats.classReasons(reasons) += 1
      llStats.treeRows += b.size(i)
      fallbacks += new Fallback(b.orig(i).asInstanceOf[ClassDef], pkgs, i)
    }

    /** The analysis's bits by row of `in`, or null if it traversed trees and recorded them by tree. */
    private[this] val rowBits = lifter.touchedRows

    /** The statements of a template or package in order, when the analysis recorded them by tree. */
    private def cursor(body: AnyRef) = if (rowBits ne null) null else new FlatLambdaLift.TouchedCursor(lifter.touchedIn.get(body))

    /** The bits of the statement at row `i` of `b`, whose body's statements are being walked with `cur`. */
    private def statBits(cur: FlatLambdaLift.TouchedCursor, b: FlatBuf, i: Int): Int =
      if (rowBits eq null) cur.bitsOf(b.orig(i))
      else { if (b ne in) throw new IllegalStateException("statement outside the export"); rowBits(i) & 3 }

    /** The bits of the local definition at row `i`. */
    private def touchedLocal(b: FlatBuf, i: Int): Int =
      if (rowBits ne null) { if (b ne in) throw new IllegalStateException("local definition outside the export"); rowBits(i) >> FlatLambdaLift.LOCAL_SHIFT }
      else {
        val v = lifter.touchedLocals.get(b.orig(i))
        if (v eq null) 0 else v.intValue
      }

    private def topLevel(b: FlatBuf, i: Int, pkgs: List[Tree], bits: Int): Unit = {
      val tc = System.nanoTime
      if (bits == 0) {
        // The analysis found nothing to rewrite in the class: no row is read, and the class imports as its tree.
        if (verifyRetype && retypes(b, i, i + b.size(i))) llStats.retypeBugs += 1
        need(i) = UNTOUCHED_TOP
        llStats.flatClassCount += 1; flatCount += 1; llStats.untouchedClasses += 1
        llStats.flatRows += b.size(i)
        llStats.classifyNs += System.nanoTime - tc
        return
      }
      resetReasons()
      classifyClass(b, i)
      val reasons = reasonString(i)
      llStats.classifyNs += System.nanoTime - tc
      if (reasons.nonEmpty) fallBack(b, i, pkgs, reasons)
      else {
        val job = new ClassJob
        val ns = bufs.map(_.n).toArray
        val ok = (need(i) & DEEP) == 0 || {
          try { job.cls(b, i); true }
          catch { case f: ClassFallback => bufs.indices.foreach(d => bufs(d).abandon(if (d < ns.length) ns(d) else 0)); fallBack(b, i, pkgs, f.reason); false }
        }
        if (ok) {
          job.commit()
          llStats.flatClassCount += 1; flatCount += 1
          if ((need(i) & DEEP) == 0) llStats.untouchedClasses += 1
          llStats.flatRows += b.size(i)
        }
      }
    }

    /**
     * Marks the rows in `[from, to)` that the flat rewrite changes, and returns what in them it does not handle,
     * joined by `+`; empty if none.
     */
    private[this] var localClass, castAssign, emptyStat = false
    private def resetReasons(): Unit = { localClass = false; castAssign = false; emptyStat = false }
    private def reasonString(i: Int): String = {
      val sb = new StringBuilder
      def add(c: Boolean, r: String) = if (c) { if (sb.nonEmpty) sb += '+'; sb ++= r }
      add(localClass, "local trait")
      add(emptyStat, "EmptyTree statement"); add(castAssign, "assignment to a cast")
      sb.toString
    }

    /**
     * Classifies the class with a member table at row `i` of `b`: its header rows, and the members the analysis
     * touched; the others are left unmarked without reading them. Marks the class's rows `DEEP` if a member is.
     */
    private def classifyClass(b: FlatBuf, i: Int): Unit = {
      var hdrEnd = i + 2; var k = b.n1(i + 1) + 1
      while (k > 0) { hdrEnd += b.size(hdrEnd); k -= 1 }
      classify(b, i, hdrEnd)
      val m = Members.of(b, i)
      val cur = cursor(b.orig(i + 1))
      var deep = false
      k = 0
      while (k < m.count) {
        val mb = m.buf(k); val s = m.start(k)
        val bits = statBits(cur, mb, s)
        if (bits != 0) {
          if (Driver.isStructural(mb, s)) classifyClass(mb, s)
          else {
            classify(mb, s, s + mb.size(s))
            if ((bits & HAS_LOCAL_CLASS) != 0) need(s) = (need(s) | LOCAL_CLASS).toByte
          }
          if ((need(s) & DEEP) != 0) deep = true
        } else if (verifyRetype && retypes(mb, s, s + mb.size(s))) llStats.retypeBugs += 1
        k += 1
      }
      if (deep) { need(i) = (need(i) | DEEP).toByte; need(i + 1) = (need(i + 1) | DEEP).toByte }
    }

    private[this] var stack = new Array[Int](256)
    private[this] var ends = new Array[Int](256)
    private[this] var sp = 0

    /** Marks the rows in `[from, to)`, one or more whole subtrees or a class header, that the flat rewrite changes. */
    private def classify(b: FlatBuf, from: Int, to: Int): Unit = { sp = 0; classify0(b, from, to, 0) }

    /**
     * As `classify`, leaving the stack entries below `floor` to the caller. A reference row is an entry of its own, so
     * that a mark in its target reaches it and its ancestors, and its target is classified in its place.
     */
    private def classify0(b: FlatBuf, from: Int, to: Int, floor: Int): Unit = {
      def mark(i: Int): Unit = {
        need(i) = (need(i) | SELF | DEEP).toByte
        var k = sp - 1
        while (k >= 0 && (need(stack(k)) & DEEP) == 0) { need(stack(k)) = (need(stack(k)) | DEEP).toByte; k -= 1 }
      }
      def push(i: Int): Unit = {
        if (sp == stack.length) { stack = java.util.Arrays.copyOf(stack, sp * 2); ends = java.util.Arrays.copyOf(ends, sp * 2) }
        stack(sp) = i; ends(sp) = i + b.size(i); sp += 1
      }
      var i = from; var visited = 0
      while (i < to) {
        visited += 1
        while (sp > floor && ends(sp - 1) <= i) sp -= 1
        need(i) = 0
        var skip = false
        (b.tag(i): @annotation.switch) match {
          case DEFDEF =>
            val s = sym(b, i)
            if (s.isLocalToBlock) { mark(i); skip = touchedLocal(b, i) == 0 }
            else if (!s.isConstructor) {
              val rhs = b.deref(lastChild(b, i))
              if (b.tag(rhs) == BLOCK && liftsAllStats(b, rhs)) mark(i)
            }
            if (lifter.proxies.contains(s)) mark(i)
          case CLASSDEF =>
            val s = sym(b, i)
            if (s.isLocalToBlock) { mark(i); if (s.isTrait) localClass = true; skip = touchedLocal(b, i) == 0 }
          case VALDEF =>
            if (sym(b, i).isCapturedVariable) mark(i)
          case IDENT =>
            val s = sym(b, i)
            if ((s ne null) && s != NoSymbol && s.isTerm && !s.isLabel) {
              if (s.isMethod || s.isCapturedVariable || (s.isLocalToBlock && allFree(s))) mark(i)
            }
          case APPLY =>
            val s = sym(b, i)
            if ((s ne null) && lifter.free.contains(s)) mark(i)
          case BLOCK =>
            val l = lastChild(b, i)
            var c = i + 1
            while (c < l) {
              val d = b.deref(c)
              if (b.tag(d) == VALDEF && isHolder(sym(b, d))) mark(i)
              else if (b.tag(d) == EMPTY) emptyStat = true
              c += b.size(c)
            }
          case ASSIGN =>
            val lhs = b.deref(i + 1)
            if (b.tag(lhs) == APPLY && b.tag(lhs + 1) == TYPEAPPLY && b.tag(lhs + 2) == SELECT) castAssign = true
          case REF =>
            push(i)
            val f = sp
            val d = b.deref(i)
            classify0(b, d, d + b.size(d), f)
            sp = f - 1
            skip = true
          case _ =>
        }
        if (skip) i += b.size(i) // a local definition with nothing to rewrite inside, or a reference row
        else {
          if (b.size(i) > 1) push(i)
          i += 1
        }
      }
      llStats.scannedRows += visited
    }

    private def isHolder(s: Symbol) = s.isLazy || s.isModuleVar

    /** Whether every statement of the block at row `i` is a local definition, so that the rewrite leaves it with none. */
    private def liftsAllStats(b: FlatBuf, i: Int): Boolean = {
      val l = lastChild(b, i)
      var c = i + 1
      while (c < l) {
        val d = b.deref(c)
        val t = b.tag(d)
        if (!((t == DEFDEF || t == CLASSDEF) && sym(b, d).isLocalToBlock)) return false
        c += b.size(c)
      }
      true
    }

    /** `lifted(tp)`. A reference to a class with a `this` prefix and no arguments, the commonest type, is its own result. */
    private[this] val noType: Type = NoType
    private def liftedCached(tp: Type): Type = tp match {
      case tr: TypeRef if tr.args.isEmpty && tr.pre.isInstanceOf[ThisType] => tp
      case _ if tp eq noType => tp
      case _ =>
        val c = liftedCache.get(tp)
        if (c ne null) c else { val l = lifted(tp); liftedCache.put(tp, l); l }
    }

    private[this] lazy val allFree: collection.Set[Symbol] = {
      val s = mutable.HashSet.empty[Symbol]
      lifter.free.valuesIterator.foreach(s ++= _)
      s
    }

    /** Whether lambdalift's type map changes the type of any row in `[from, to)`. */
    private def retypes(b: FlatBuf, from: Int, to: Int): Boolean = {
      var i = from; var found = false
      while (i < to && !found) {
        b.tpe(i) match {
          case t: Type => found = !(lifted(t) eq t)
          case _ =>
        }
        i += 1
      }
      found
    }

    private def lastChild(b: FlatBuf, i: Int): Int = { val e = i + b.size(i); var c = i + 1; var l = c; while (c < e) { l = c; c += b.size(c) }; l }

    // Symbol-table writes of the flat classes, in the order the tree rewrite makes them.
    private[this] val newInfos = mutable.ArrayBuffer.empty[(Symbol, Type)]
    private[this] val liftedSyms = mutable.ArrayBuffer.empty[(Symbol, Symbol)]
    /** Each write as a closure, in order; for the check, what to compare instead. */
    private[this] val writes = mutable.ArrayBuffer.empty[() => Unit]
    /** The definitions of captured variables in the flat classes, for the warning the tree rewrite gives. */
    private[this] val capturedDefs = mutable.ArrayBuffer.empty[Tree]

    /** Makes the flat classes' symbol-table writes, or under the check compares them with those the tree rewrite made. */
    def applySymbolWrites(check: Boolean): Unit =
      if (!check) { capturedDefs.foreach(lifter.warnCaptured); afterOwnPhase(writes.foreach(_.apply())) }
      else {
        liftedSyms.foreach { case (s, owner) => if (s.owner != owner || (s.isMethod && !s.hasFlag(symtab.Flags.LIFTED))) llStats.writeMismatches += 1 }
        newInfos.foreach { case (s, tp) => if (!(afterOwnPhase(s.info) =:= tp)) llStats.writeMismatches += 1 }
      }

    /** The flat rewrite of one top-level class: member-table edits and symbol writes, kept until `commit`. */
    private final class ClassJob {
      private[this] val sets = mutable.ArrayBuffer.empty[(Members, Int, FlatBuf, Int)]
      private[this] val adds = mutable.ArrayBuffer.empty[(Members, FlatBuf, Int)]
      private[this] val jobWrites = mutable.ArrayBuffer.empty[() => Unit]
      private[this] val jobInfos = mutable.ArrayBuffer.empty[(Symbol, Type)]
      private[this] val jobLifted = mutable.ArrayBuffer.empty[(Symbol, Symbol)]
      private[this] val jobCaptured = mutable.ArrayBuffer.empty[Tree]
      /** The new info of each lifted method whose definition was rewritten, for references that follow it. */
      private[this] val infoNow = mutable.HashMap.empty[Symbol, Type]
      private[this] var copied, copiedRowsJob, inPlace, liftCopied, liftedCls, retyped, mrefs, prefs, fargs, fparams, unwrapsJob, outerPaths, capturedVars, inPlace1 = 0
      private[this] var inPlaceRows1, inPlaceWritten1 = 0L
      private[this] var liftEdited = 0
      /** The root of the member being rewritten in place. */
      private[this] var root = -1

      def commit(): Unit = {
        sets.foreach { case (m, k, b, s) => m.set(k, b, s) }
        adds.foreach { case (m, b, s) => m.add(b, s) }
        writes ++= jobWrites; newInfos ++= jobInfos; liftedSyms ++= jobLifted; capturedDefs ++= jobCaptured
        llStats.copiedMembers += copied; llStats.copiedRows += copiedRowsJob; llStats.liftedInPlace += inPlace; llStats.liftedCopied += liftCopied
        llStats.liftedClasses += liftedCls; llStats.retypedRows += retyped
        llStats.methodRefs += mrefs; llStats.proxyRefs += prefs; llStats.freeArgs += fargs; llStats.freeParams += fparams; llStats.unwraps += unwrapsJob
        llStats.outerPaths += outerPaths; llStats.capturedVars += capturedVars
        llStats.inPlaceMembers += inPlace1; llStats.inPlaceRows += inPlaceRows1; llStats.inPlaceWritten += inPlaceWritten1; llStats.liftEdited += liftEdited
      }

      private[this] var clazz: Symbol = NoSymbol
      /** The buffer rewritten rows go to, and its index in `bufs`. */
      private[this] var out: FlatBuf = store
      private[this] var depth = 0
      private[this] var lifts: mutable.ArrayBuffer[(FlatBuf, Int)] = null
      /** `OuterPathTransformer.selfOrSuperCalls`: the classes whose self or super constructor call or early definition is being rewritten. */
      private[this] var constructing: List[Symbol] = Nil
      /** `OuterPathTransformer.outerParam`: the outer parameter of the constructor being rewritten. */
      private[this] var outerParamSym: Symbol = NoSymbol

      /** The class at row `i` of `b`, with a member table, and the member classes in it. */
      def cls(b: FlatBuf, i: Int): Unit = {
        val m = Members.of(b, i)
        val saved = (clazz, lifts, outerParamSym)
        clazz = sym(b, i); lifts = mutable.ArrayBuffer.empty; outerParamSym = NoSymbol
        val localDummy = sym(b, i + 1)
        var k = 0
        while (k < m.count) {
          val mb = m.buf(k); val s = m.start(k)
          if (Driver.isStructural(mb, s)) { if ((need(s) & DEEP) != 0) cls(mb, s) }
          else if (verifyRetype && (need(s) & DEEP) == 0 && retypes(mb, s, s + mb.size(s))) llStats.retypeBugs += 1
          else if ((need(s) & DEEP) != 0 && inPlaceOn && (mb eq in) && inPlaceable(mb, s)) {
            val t = mb.tag(s)
            val owner = if (t == VALDEF || t == DEFDEF) clazz else localDummy
            val n0 = mb.n
            val savedOut = out
            out = mb; root = s
            try ip(mb, s, owner) finally out = savedOut
            inPlace1 += 1; inPlaceRows1 += mb.size(s); inPlaceWritten1 += mb.n - n0
          }
          else if ((need(s) & DEEP) != 0) {
            val at = store.n
            val t = mb.tag(s)
            val owner = if (t == VALDEF || t == DEFDEF) clazz else localDummy
            retypeOn = (need(s) & LOCAL_CLASS) != 0
            rw(mb, s, owner)
            if (store.n == at || store.size(at) != store.n - at) throw new ClassFallback("member became other than one tree")
            retype(store, at, store.n)
            sets += ((m, k, store, at))
            copied += 1; copiedRowsJob += mb.size(s)
          }
          k += 1
        }
        lifts.foreach { case (lb, ls) => adds += ((m, lb, ls)) }
        clazz = saved._1; lifts = saved._2; outerParamSym = saved._3
      }

      /**
       * Whether the member at row `s` of `b` can be rewritten in place: it defines no local class, and every node it
       * rewrites is a reference (to a method, a proxy or a captured variable), an application that gains free
       * arguments, a local method, which is lifted where it is, or a block, which loses its local methods; each
       * becomes a reference row to its rewrite. The definition and assignment of a captured variable are not.
       */
      private def inPlaceable(b: FlatBuf, s: Int): Boolean = {
        if ((need(s) & LOCAL_CLASS) != 0) return false
        if ((need(s) & SELF) != 0 && (b.tag(s) != DEFDEF || lifter.proxies.contains(sym(b, s)))) return false
        val e = s + b.size(s)
        var r = s
        while (r < e) {
          val t = b.tag(r)
          if ((need(r) & SELF) != 0) { if (t != IDENT && t != APPLY && t != DEFDEF && t != BLOCK) return false }
          else if (t == ASSIGN && (need(r) & DEEP) != 0) {
            val lhs = b.deref(r + 1)
            if (b.tag(lhs) == IDENT && (b.sym(lhs) match { case v: Symbol => v.isCapturedVariable case _ => false })) return false
          }
          r += 1
        }
        true
      }

      /**
       * As `rw`, for a member `inPlaceable` accepts, whose root is `root`: a node it rewrites becomes a reference row
       * to its rewrite, written at the end of `b`, which takes its unchanged children in place through references.
       */
      private def ip(b: FlatBuf, i: Int, owner: Symbol): Unit = {
        if ((need(i) & DEEP) == 0) return
        if (b.tag(i) == REF) { ip(b, b.deref(i), owner); return }
        val uc = isSelfOrSuperCall(b, i)
        val savedConstructing = constructing
        if (uc) constructing = owner.owner :: constructing
        val end = i + b.size(i)
        def kids(o: Symbol): Unit = { var c = i + 1; while (c < end) { ip(b, c, o); c += b.size(c) } }
        (b.tag(i): @annotation.switch) match {
          case IDENT =>
            val s = sym(b, i); val p = pos(b, i)
            val at = b.n
            if (s.isMethod) memberRef(s, owner, p)
            else if (s.isCapturedVariable) capturedRef(b, i, owner, lhs = false)
            else if (s.isLocalToBlock && !sameEnclosure(s, owner)) proxyRef(s, owner, p)
            if (b.n > at) b.refer(root, i, at)
          case DEFDEF => ipDefDef(b, i)
          case BLOCK =>
            val l = lastChild(b, i)
            def holder(c: Int) = { val d = b.deref(c); b.tag(d) == VALDEF && isHolder(sym(b, d)) }
            def localDef(c: Int) = { val d = b.deref(c); b.tag(d) == DEFDEF && sym(b, d).isLocalToBlock }
            var c = i + 1; var rebuild = localDef(l)
            while (c < l && !rebuild) { rebuild = holder(c) || localDef(c); c += b.size(c) }
            if (!rebuild) kids(owner)
            else {
              // As `block`: the holders first, then the other statements, whose local methods are lifted out.
              val stats = { val l1 = mutable.ArrayBuffer.empty[Int]; var c = i + 1; while (c < l) { l1 += c; c += b.size(c) }; l1 }
              val holders = stats.filter(holder); val others = stats.filterNot(holder)
              val lifted = stats.filter(localDef).toSet; val exprLifted = localDef(l)
              holders.foreach(ip(b, _, owner)); others.foreach(ip(b, _, owner)); ip(b, l, owner)
              val at = b.n
              b.reopen(b, i)
              holders.foreach(b.refLeaf(_)); others.foreach(c => if (!lifted(c)) b.refLeaf(c))
              if (exprLifted) b.leaf(EMPTY, null, null, null, EmptyTree) else b.refLeaf(l)
              b.close()
              b.refer(root, i, at)
            }
          case APPLY =>
            val s = sym(b, i)
            val fvs = if (s eq null) Nil else lifter.freeArgsOrNil(s)
            kids(owner)
            if (fvs.nonEmpty) {
              // The arguments are rewritten first; their rewrites build no symbols, so the order does not show.
              val p = pos(b, i)
              val pre = prepends(s)
              val at = b.n
              b.reopen(b, i)
              val fun = i + 1
              b.refLeaf(fun)
              if (pre) fvs.foreach(fv => proxyRef(fv, owner, p))
              var c = fun + b.size(fun)
              while (c < end) { b.refLeaf(c); c += b.size(c) }
              if (!pre) fvs.foreach(fv => proxyRef(fv, owner, p))
              b.close()
              b.refer(root, i, at)
              fargs += fvs.length
            }
          case VALDEF | FUNCTION => kids(sym(b, i))
          case CLASSDEF => throw new ClassFallback("member class in a block")
          case TEMPLATE | PACKAGEDEF => throw new ClassFallback("template in a rewritten subtree")
          case _ => kids(owner)
        }
        constructing = savedConstructing
      }

      /**
       * As `defDef`, in place: a local method is lifted where it is, and a method that gains proxy parameters becomes a
       * reference to a definition at the end of `b` that takes its other children in place.
       */
      private def ipDefDef(b: FlatBuf, i: Int): Unit = {
        val s = sym(b, i)
        val local = s.isLocalToBlock
        val ps = lifter.proxiesOrNil(s)
        val rhs = lastChild(b, i)
        val unwrap = !s.isConstructor && b.tag(b.deref(rhs)) == BLOCK && liftsAllStats(b, b.deref(rhs))
        if (local && constructing.nonEmpty) throw new ClassFallback("lifted from a constructor call")
        if (local && (need(rhs) & DEEP) == 0 && ps.isEmpty && !unwrap && !subtreeNeeds(b, i)) {
          lift(s, b, i)
          inPlace += 1
          return
        }
        val savedParam = outerParamSym
        if (s.isClassConstructor && !s.owner.isPackageClass && !s.owner.outerClass.isStaticOwner) {
          val p = i + 1 + b.size(i + 1)
          if (p < rhs) outerParamSym = sym(b, p)
        }
        var c = i + 1
        while (c < rhs) { ip(b, c, s); c += b.size(c) }
        ip(b, rhs, s)
        outerParamSym = savedParam
        // The rewritten right-hand side, a block left without statements, is unwrapped as `defDef` does.
        def unwrapped(r: Int): Int = { val d = b.deref(r); if (!s.isConstructor && b.tag(d) == BLOCK && b.size(d) == 1 + b.size(d + 1)) { unwrapsJob += 1; d + 1 } else r }
        if (ps.nonEmpty) {
          val pre = prepends(s)
          val dpos = pos(b, i)
          val at = b.n
          b.reopen(b, i)
          b.refLeaf(i + 1)
          def proxyParams(): Unit = ps.foreach(p => exportNew(ValDef(p).setPos(dpos).setType(NoType), b))
          if (pre) proxyParams()
          c = i + 1 + b.size(i + 1)
          while (c < rhs) { b.refLeaf(c); c += b.size(c) }
          if (!pre) proxyParams()
          b.refLeaf(unwrapped(rhs))
          b.close()
          b.refer(root, i, at)
          val paramSyms = cloneSymbols(ps).map(_.setFlag(symtab.Flags.PARAM))
          val info = lifted(MethodType(addFree(s, free = paramSyms, original = s.info.params), s.info.resultType))
          infoNow(s) = info
          jobInfos += ((s, info))
          jobWrites += (() => s.updateInfo(info))
          fparams += ps.length
        } else {
          val u = unwrapped(rhs)
          if (u != rhs) b.refer(root, b.deref(rhs), u)
        }
        if (local) {
          lift(s, b, b.deref(i))
          liftEdited += 1
        }
      }

      private def isSelfOrSuperCall(b: FlatBuf, i: Int): Boolean = (b.tag(i): @annotation.switch) match {
        case APPLY => isConstructorApply(b, i) && treeInfo.isSelfOrSuperConstrCall(b.orig(i).asInstanceOf[Tree])
        case BLOCK => isConstructorApply(b, b.deref(lastChild(b, i))) && treeInfo.isSelfOrSuperConstrCall(b.orig(i).asInstanceOf[Tree])
        case VALDEF => b.orig(i) match { case t: Tree => treeInfo.isEarlyDef(t) case _ => false }
        case _ => false
      }
      private def isConstructorApply(b: FlatBuf, i: Int) =
        b.tag(i) == APPLY && b.orig(i).isInstanceOf[Tree] && (b.sym(i) match { case s: Symbol => s.isConstructor case _ => false })

      /**
       * Appends the rewrite of the subtree at row `i` of `b` to `out`: one subtree, or none for a lifted definition. A
       * reference row is rewritten as its target, and an unchanged subtree is copied without reference rows.
       */
      private def rw(b: FlatBuf, i: Int, owner: Symbol): Unit = {
        if ((need(i) & DEEP) == 0) { out.copySubtree(b, i); return }
        if (b.tag(i) == REF) { rw(b, b.deref(i), owner); return }
        val uc = isSelfOrSuperCall(b, i)
        val savedConstructing = constructing
        if (uc) constructing = owner.owner :: constructing
        (b.tag(i): @annotation.switch) match {
          case IDENT => ident(b, i, owner)
          case DEFDEF => defDef(b, i)
          case APPLY => apply(b, i, owner)
          case VALDEF if sym(b, i).isCapturedVariable => capturedDef(b, i)
          case ASSIGN if b.tag(b.deref(i + 1)) == IDENT && (b.sym(b.deref(i + 1)) match { case s: Symbol => s.isCapturedVariable case _ => false }) =>
            // An assignment to a captured variable, `ref.elem = rhs`.
            out.reopen(b, i)
            capturedRef(b, b.deref(i + 1), owner, lhs = true)
            rw(b, i + 1 + b.size(i + 1), owner)
            out.close()
          case VALDEF | FUNCTION => generic(b, i, sym(b, i))
          case CLASSDEF =>
            if (!sym(b, i).isLocalToBlock) throw new ClassFallback("member class in a block")
            val lb = buf(depth + 1)
            val at = classDef(b, i)
            lift(sym(b, i), lb, at)
            liftedCls += 1
          case BLOCK => block(b, i, owner)
          case TEMPLATE | PACKAGEDEF => throw new ClassFallback("template in a rewritten subtree")
          case _ => generic(b, i, owner)
        }
        constructing = savedConstructing
      }

      private def children(b: FlatBuf, from: Int, to: Int, owner: Symbol): Unit = {
        var c = from
        while (c < to) { rw(b, c, owner); c += b.size(c) }
      }

      private def generic(b: FlatBuf, i: Int, owner: Symbol): Unit = {
        out.reopen(b, i)
        children(b, i + 1, i + b.size(i), owner)
        out.close()
      }

      /** A block, with the lazy-val and module holders among its statements moved to the front. */
      private def block(b: FlatBuf, i: Int, owner: Symbol): Unit = {
        val l = lastChild(b, i)
        out.reopen(b, i)
        def holder(c: Int) = { val d = b.deref(c); b.tag(d) == VALDEF && isHolder(sym(b, d)) }
        var c = i + 1
        while (c < l) { if (holder(c)) rw(b, c, owner); c += b.size(c) }
        c = i + 1
        while (c < l) { if (!holder(c)) rw(b, c, owner); c += b.size(c) }
        // A lifted definition as the block's expression, as specialization leaves local methods, becomes EmptyTree.
        val e = out.n
        rw(b, l, owner)
        if (out.n == e) out.leaf(EMPTY, null, null, null, EmptyTree)
        out.close()
      }

      private def pos(b: FlatBuf, i: Int): Position = b.orig(i).asInstanceOf[Tree].pos

      private def ident(b: FlatBuf, i: Int, owner: Symbol): Unit = {
        val s = sym(b, i)
        if (s.isMethod) memberRef(s, owner, pos(b, i))
        else if (s.isCapturedVariable) capturedRef(b, i, owner, lhs = false)
        else if (s.isLocalToBlock && !sameEnclosure(s, owner)) proxyRef(s, owner, pos(b, i))
        else out.row(b, i)
      }

      /**
       * A reference to the captured variable at row `i`, `ref.elem` as `LambdaLifter.capturedElem` builds it, where
       * `ref` is the variable or its proxy; as the left-hand side of an assignment, without the cast to its type.
       */
      private def capturedRef(b: FlatBuf, i: Int, owner: Symbol, lhs: Boolean): Unit = {
        val s = sym(b, i)
        val p = pos(b, i)
        val ref =
          if (s.isLocalToBlock && !sameEnclosure(s, owner)) { prefs += 1; proxyRefTree(s, owner, p) }
          else b.orig(i) match {
            case t: Ident => t.shallowDuplicate // its position is the one the tree rewrite's casts take
            case _ => atPos(p)(gen.mkAttributedIdent(s))
          }
        val tp = liftedCached(b.tpe(i).asInstanceOf[Type])
        val elem = lifter.capturedElem(ref, s, tp, p) match {
          case Apply(TypeApply(sel @ Select(qual, _), _), Nil) if lhs && sel.symbol == definitions.Object_asInstanceOf => qual
          case t => t
        }
        exportNew(elem, out)
      }

      /** A captured variable's definition: a `*Ref` holding its initial value. */
      private def capturedDef(b: FlatBuf, i: Int): Unit = {
        val s = sym(b, i)
        val tpt = i + 1
        val rhsRow = tpt + b.size(tpt)
        out.reopen(b, i)
        exportNew(TypeTree(s.tpe) setPos pos(b, tpt), out)
        val rhs =
          if (b.tag(b.deref(rhsRow)) == EMPTY) EmptyTree
          else {
            // The rewritten initial value goes in as a tree, the factory call's argument.
            val savedOut = out
            val tb = new FlatBuf(b.size(rhsRow) + 4)
            out = tb
            try rw(b, rhsRow, s) finally out = savedOut
            retype(tb, 0, tb.n)
            flatTrees.importTree(tb, 0)
          }
        exportNew(lifter.capturedInit(s, rhs), out)
        out.close()
        jobCaptured += b.orig(i).asInstanceOf[Tree]
        capturedVars += 1
      }

      private def sameEnclosure(s: Symbol, owner: Symbol) =
        lifter.logicallyEnclosingMember(s.owner) == lifter.logicallyEnclosingMember(owner)

      /** `LambdaLifter.memberRef`, at `pos`, for a reference from `owner` in the current class. */
      private def memberRef(s: Symbol, owner: Symbol, pos: Position): Unit = {
        val c = s.owner.enclClass
        val tp = infoNow.getOrElse(s, s.tpe)
        out.open(SELECT, s, tp, s.name, pos)
        if (c == clazz) out.leaf(THIS, c, c.thisType, null, null)
        else exportNew(atPos(pos)(qualifier(s, owner)), out)
        out.close()
        mrefs += 1
      }

      /** `LambdaLifter.memberRef`'s tree. */
      private def memberRefTree(s: Symbol, owner: Symbol, pos: Position): Tree = {
        val c = s.owner.enclClass
        val qual = if (c == clazz) gen.mkAttributedThis(c) else qualifier(s, owner)
        mrefs += 1
        atPos(pos)(Select(qual, s) setType infoNow.getOrElse(s, s.tpe))
      }

      /** The qualifier of a reference from `owner` to `s`, a member of a class other than the current one. */
      private def qualifier(s: Symbol, owner: Symbol): Tree = {
        val c = s.owner.enclClass
        jobWrites += (() => s.resetFlag(symtab.Flags.LOCAL | symtab.Flags.PRIVATE))
        if (constructing.contains(c)) throw new ClassFallback("premature self reference")
        else if (c.isStaticOwner) gen.mkAttributedQualifier(c.thisType)
        else lifter.outerQualifier(c, owner, outerParamSym, constructing) match {
          case EmptyTree => throw new ClassFallback("premature self reference")
          case q => outerPaths += 1; q
        }
      }

      /** `LambdaLifter.proxy`. */
      private def proxy(s: Symbol, owner: Symbol): Symbol =
        if (sameEnclosure(s, owner)) s
        else {
          val name = lifter.proxyNames.getOrElse(s, s.name)
          def searchIn(enclosure: Symbol): Symbol = {
            if (enclosure eq NoSymbol) throw new ClassFallback("no proxy")
            lifter.proxiesOrNil(lifter.logicallyEnclosingMember(enclosure)).find(_.name == name) match {
              case Some(p) => p
              case None => searchIn(enclosure.skipConstructor.owner)
            }
          }
          searchIn(owner)
        }

      /** `LambdaLifter.proxyRef`, at `pos`, for a proxy that is a parameter. */
      private def proxyRef(s: Symbol, owner: Symbol, pos: Position): Unit = {
        val p = proxy(s, owner)
        if (p.isLocalToBlock) out.leaf(IDENT, p, p.tpeHK, p.name, pos)
        else if (p.isMethod) throw new ClassFallback("trait proxy")
        else memberRef(p, owner, pos)
        prefs += 1
      }

      /** `LambdaLifter.proxyRef`'s tree. */
      private def proxyRefTree(s: Symbol, owner: Symbol, pos: Position): Tree = {
        val p = proxy(s, owner)
        if (p.isLocalToBlock) atPos(pos)(gen.mkAttributedIdent(p))
        else if (p.isMethod) throw new ClassFallback("trait proxy")
        else memberRefTree(p, owner, pos)
      }

      private def prepends(s: Symbol): Boolean = addFree(s, free = List(true), original = List(false)).head

      private def apply(b: FlatBuf, i: Int, owner: Symbol): Unit = {
        val s = sym(b, i)
        val fvs = if (s eq null) Nil else lifter.freeArgsOrNil(s)
        if (fvs.isEmpty) { generic(b, i, owner); return }
        val p = pos(b, i)
        out.reopen(b, i)
        val fun = i + 1
        rw(b, fun, owner)
        val pre = prepends(s)
        if (pre) fvs.foreach(fv => proxyRef(fv, owner, p))
        children(b, fun + b.size(fun), i + b.size(i), owner)
        if (!pre) fvs.foreach(fv => proxyRef(fv, owner, p))
        out.close()
        fargs += fvs.length
      }

      private def defDef(b: FlatBuf, i: Int): Unit = {
        val s = sym(b, i)
        val local = s.isLocalToBlock
        val ps = lifter.proxiesOrNil(s)
        val rhs = lastChild(b, i)
        val unwrap = !s.isConstructor && b.tag(b.deref(rhs)) == BLOCK && liftsAllStats(b, b.deref(rhs))
        if (local && constructing.nonEmpty) throw new ClassFallback("lifted from a constructor call")
        if (local && (need(rhs) & DEEP) == 0 && ps.isEmpty && !unwrap && !subtreeNeeds(b, i)) {
          retype(b, i, i + b.size(i))
          lift(s, b, i)
          inPlace += 1
          return
        }
        val savedParam = outerParamSym
        if (s.isClassConstructor && !s.owner.isPackageClass && !s.owner.outerClass.isStaticOwner) {
          val p = i + 1 + b.size(i + 1)
          if (p < rhs) outerParamSym = sym(b, p)
        }
        // A lifted method is written straight to its own chunk.
        val savedOut = out
        val lb = if (local) buf(depth + 1) else out
        if (local) { depth += 1; out = lb }
        val at = out.n
        out.reopen(b, i)
        rw(b, i + 1, s)
        val pre = ps.nonEmpty && prepends(s)
        val dpos = pos(b, i)
        def proxyParams(): Unit = ps.foreach { p =>
          exportNew(ValDef(p).setPos(dpos).setType(NoType), out)
        }
        if (pre) proxyParams()
        children(b, i + 1 + b.size(i + 1), rhs, s)
        if (!pre) proxyParams()
        val rhsAt = out.n
        rw(b, rhs, s)
        if (!s.isConstructor && out.tag(rhsAt) == BLOCK && out.size(rhsAt) == 1 + out.size(rhsAt + 1)) { out.unwrap(rhsAt); unwrapsJob += 1 }
        out.close()
        outerParamSym = savedParam
        if (ps.nonEmpty) {
          val paramSyms = cloneSymbols(ps).map(_.setFlag(symtab.Flags.PARAM))
          val info = lifted(MethodType(addFree(s, free = paramSyms, original = s.info.params), s.info.resultType))
          infoNow(s) = info
          jobInfos += ((s, info))
          jobWrites += (() => s.updateInfo(info))
          fparams += ps.length
        }
        if (local) {
          depth -= 1; out = savedOut
          retype(lb, at, lb.n)
          lift(s, lb, at)
          liftCopied += 1
        }
      }

      /**
       * The class at row `i` of `b`, a local class or a member of one, as a header chunk in the next lift depth's buffer whose template
       * has a member table: its statements, in place or rewritten, then its proxy fields, then the definitions lifted
       * into it. Returns the header's row.
       */
      private def classDef(b: FlatBuf, i: Int): Int = {
        val c = sym(b, i)
        val saved = (clazz, lifts, outerParamSym)
        clazz = c; lifts = mutable.ArrayBuffer.empty; outerParamSym = NoSymbol
        val tmpl = i + 1
        val localDummy = sym(b, tmpl)
        // The header: the class and template rows, the parents and the self definition.
        val savedOut = out
        val lb = buf(depth + 1)
        depth += 1; out = lb
        val hdr = out.n
        out.reopen(b, i); out.reopen(b, tmpl)
        var r = tmpl + 1
        var k = b.n1(tmpl) + 1
        while (k > 0) { rw(b, r, c); r += b.size(r); k -= 1 }
        out.close(); out.close()
        val m = new Members(8)
        out.aux(hdr + 1) = m
        retype(lb, hdr, lb.n)
        val end = i + b.size(i)
        while (r < end) {
          val rd = b.deref(r)
          val t = b.tag(rd)
          if (t == CLASSDEF) {
            if (sym(b, rd).isLocalToBlock) throw new ClassFallback("local class in a template")
            val nb = buf(depth + 1)
            val at = classDef(b, rd)
            m.init(nb, at)
          } else if ((need(r) & DEEP) == 0) {
            retype(b, rd, rd + b.size(rd))
            m.init(b, rd)
          } else {
            val at = out.n
            rw(b, r, if (t == VALDEF || t == DEFDEF) c else localDummy)
            if (out.n == at || out.size(at) != out.n - at) throw new ClassFallback("statement became other than one tree")
            retype(lb, at, lb.n)
            m.init(lb, at)
          }
          r += b.size(r)
        }
        val ps = lifter.proxiesOrNil(c)
        if (ps.nonEmpty) {
          if (c.isTrait) throw new ClassFallback("trait proxies")
          val cpos = pos(b, i)
          ps.foreach { p =>
            val at = lb.n
            exportNew(ValDef(p).setPos(cpos).setType(NoType), lb)
            m.init(lb, at)
          }
        }
        lifts.foreach { case (lb, ls) => m.init(lb, ls) }
        m.changed = true
        clazz = saved._1; lifts = saved._2; outerParamSym = saved._3
        depth -= 1; out = savedOut
        hdr
      }

      /**
       * Appends the rows of `t`, a tree scalac builds for the rewrite (a proxy parameter or field, a static qualifier),
       * as an export of it: the later phases of the window read their symbols, and import them as `t`.
       */
      private def exportNew(t: Tree, b: FlatBuf): Unit = {
        val at = b.n
        try flatTrees.exportTree(t, b)
        catch { case u: Unsupported => throw new ClassFallback(u.reason) }
        var bs = exported.get(b)
        if (bs eq null) { bs = new java.util.BitSet; exported.put(b, bs) }
        bs.set(at, b.n)
      }

      /** By buffer, the rows of trees built for the rewrite, which the tree rewrite does not retype. */
      private[this] val exported = new java.util.IdentityHashMap[FlatBuf, java.util.BitSet]

      /** Whether the member being rewritten defines a local class, so that `lifted` can change a type in it. */
      private[this] var retypeOn = false

      /**
       * `setType(lifted(tpe))` on rows `[from, to)` of `rb`: in the type column, and in place on the trees the rows
       * were exported from, which the importer reuses or copies. Rows whose only change is a type stay unchanged.
       */
      private def retype(rb: FlatBuf, from: Int, to: Int): Unit = {
        if (!retypeOn) {
          // No local class is defined in the member, so no type in it names one.
          if (verifyRetype && retypes(rb, from, to)) llStats.retypeBugs += 1
          return
        }
        val skip = if (exported.isEmpty) null else exported.get(rb)
        var r = from
        while (r < to) {
          if ((skip ne null) && skip.get(r)) r = skip.nextClearBit(r)
          if (r < to) rb.tpe(r) match {
            case tp: Type =>
              val nt = liftedCached(tp)
              if (nt ne tp) {
                rb.tpe(r) = nt; retyped += 1
                rb.orig(r) match { case t: Tree => t.setType(nt) case _ => }
              }
            case _ =>
          }
          r += 1
        }
      }

      /** Whether a row below `i`, other than in its right-hand side, is rewritten. */
      private def subtreeNeeds(b: FlatBuf, i: Int): Boolean = {
        var c = i + 1; val rhs = lastChild(b, i)
        while (c < rhs) { if ((need(c) & DEEP) != 0) return true; c += b.size(c) }
        false
      }

      /** `LambdaLifter.liftDef` for the definition at row `s` of `lb`. */
      private def lift(sym: Symbol, lb: FlatBuf, s: Int): Unit = {
        val to = sym.owner.enclClass
        if (to != clazz) throw new ClassFallback("lifted to another class")
        lifts += ((lb, s))
        jobLifted += ((sym, to))
        jobWrites += { () =>
          sym.owner = to
          if (sym.isMethod) sym.setFlag(symtab.Flags.LIFTED)
          to.info.decls enterUnique sym
          // flatten's info transform keeps only the terms of a class's members; it moves classes to the package
          if (sym.isTerm) to.laterDecls.foreach(_ enter sym)
        }
      }
    }

    private[this] lazy val copier = newLazyTreeCopier

    /** The package at row `i` of `b`, with the trees of top-level classes that took the tree rewrite. */
    def importPackage(b: FlatBuf, i: Int): Tree = {
      val pd = b.orig(i).asInstanceOf[PackageDef]
      val end = i + b.size(i)
      val stats = List.newBuilder[Tree]
      var c = i + 1 + b.size(i + 1)
      while (c < end) {
        stats += (topReplaced.get(c) match {
          case Some(t) => t
          case None =>
            if (b.tag(c) == PACKAGEDEF) importPackage(b, c)
            else if (need(c) == UNTOUCHED_TOP) b.orig(c).asInstanceOf[Tree]
            else flatTrees.importTree(b, c)
        })
        c += b.size(c)
      }
      copier.PackageDef(pd, pd.pid, stats.result())
    }
  }
}
