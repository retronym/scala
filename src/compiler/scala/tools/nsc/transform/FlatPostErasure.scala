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
 * Measurement only: posterasure over flat trees (`-Yflat-posterasure`). Types lose their `ErasedValueType`s in place,
 * on each tree as the export reaches it, so the type column is written already mapped, as the tree phase sets them on
 * its trees; the peephole rewrites run as a mini-phase over the members that have one, in place: a rewritten
 * application becomes a reference row to the subtree it keeps. Under `-Yflat-window7` posterasure is the window's first
 * phase; lambdalift reads its result by row position, following the reference rows.
 */
trait FlatPostErasure { self: PostErasure =>
  import global._
  import definitions._

  // A rewrite's result is a subtree of its input, whose root the driver marks changed; a leaf so marked is its own tree.
  private object flatTrees extends RetypingTrees { val global: self.global.type = self.global }

  private[this] val ownIn = new FlatBuf(1 << 14)
  private[this] val ownStore = new FlatBuf(1 << 12)
  private[this] lazy val window: global.flatWindow.type = global.flatWindow

  /** `-Yflat-posterasure`, or the system property `scalac.flat.posterasure`, or the seven-phase window. */
  private[transform] def flatPosterasureOn: Boolean =
    settings.YflatPosterasure.value || java.lang.Boolean.getBoolean("scalac.flat.posterasure") || window.seven
  private def flatCheckOn: Boolean = settings.YflatCheck.value || java.lang.Boolean.getBoolean("scalac.flat.check")
  /** Measurement only: the system property `scalac.flat.pe.census` counts what the tree phase does, and times its parts. */
  private[transform] val flatPosterasureCensus: Boolean = java.lang.Boolean.getBoolean("scalac.flat.pe.census")
  private val verbose = System.getProperty("scalac.flat.verbose") != null

  private object peStats {
    var flatUnits, fallbackUnits, rewrittenUnits, reexported, mismatches, candidates, matches, fallbackMembers = 0
    var rows, retyped, distinct, changedTypes, refRows, copiedRows = 0L
    var exportNs, retypeNs, rewriteNs, importNs, treeNs, fallbackNs, phaseNs = 0L
    val reasons = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    val kinds = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    // The census.
    var cNodes, cTyped, cChanged, cEvt, cDistinct, cDistinctChanged, cUnitsChanged, cUnitsRewritten = 0L
    var cWalkNs, cMapNs = 0L
    def reset(): Unit = {
      flatUnits = 0; fallbackUnits = 0; rewrittenUnits = 0; reexported = 0; mismatches = 0; candidates = 0; matches = 0; fallbackMembers = 0
      rows = 0; retyped = 0; distinct = 0; changedTypes = 0; refRows = 0; copiedRows = 0
      exportNs = 0; retypeNs = 0; rewriteNs = 0; importNs = 0; treeNs = 0; fallbackNs = 0; phaseNs = 0
      reasons.clear(); kinds.clear()
      cNodes = 0; cTyped = 0; cChanged = 0; cEvt = 0; cDistinct = 0; cDistinctChanged = 0; cUnitsChanged = 0; cUnitsRewritten = 0
      cWalkNs = 0; cMapNs = 0
    }
  }

  /** `elimErasedValueType` of the types met in the run, by identity. */
  private[this] var cache: java.util.IdentityHashMap[Type, Type] = null
  private[this] val noType: Type = NoType

  /**
   * `elimErasedValueType(tp)`. A reference without arguments whose prefix is a `this` type, none, or again such a
   * reference, the commonest type after erasure, is its own result.
   */
  private def elim(tp: Type): Type = tp match {
    case tr: TypeRef if plain(tr) => tp
    case _ if tp eq noType => tp
    case _ =>
      val c = cache.get(tp)
      if (c ne null) c
      else {
        val r = elimErasedValueType(tp)
        cache.put(tp, r); peStats.distinct += 1
        if (r ne tp) peStats.changedTypes += 1
        r
      }
  }

  private def plain(tr: TypeRef): Boolean = tr.args.isEmpty && (tr.pre match {
    case p: TypeRef => plain(p)
    case p => p.isInstanceOf[ThisType] || (p eq NoPrefix)
  })

  class FlatPhase(prev: scala.tools.nsc.Phase) extends InfoPhase(prev) with scala.tools.nsc.flat.FusedPhase {
    override def apply(unit: CompilationUnit): Unit = {
      val t0 = System.nanoTime
      if (flatPosterasureOn) flatApply(unit, this) else censusApply(unit)
      peStats.phaseNs += System.nanoTime - t0
    }
    override def run(): Unit = window.runPhase(this)(super.run())
    def begin(): Unit = {
      peStats.reset()
      compactPath = java.lang.Boolean.getBoolean("scalac.flat.pe.compact")
      if (flatPosterasureOn) window.startPhase(phaseName)
      cache = new java.util.IdentityHashMap[Type, Type](1 << 12)
      scanAfterExport = java.lang.Boolean.getBoolean("scalac.flat.pe.scan")
    }
    def end(): Unit = {
      cache = null; ownIn.clear(); ownStore.clear(); scratch.clear()
      import peStats._
      def ms(ns: Long) = f"${ns / 1e6}%.1f ms"
      val lines = new mutable.ListBuffer[String]
      lines += s"posterasure phase ${ms(phaseNs)}"
      if (flatPosterasureOn) {
        lines += s"flat posterasure: $flatUnits units flat ($rows rows, $retyped rows retyped, $distinct distinct types met of which $changedTypes changed), $fallbackUnits units fell back; " +
          s"$candidates candidate applications, $matches rewrites in $rewrittenUnits units ($refRows reference rows, $copiedRows rows copied), $fallbackMembers members took the tree phase, $reexported units compacted or exported again; " +
          s"export ${ms(exportNs)}, retyping scan ${ms(retypeNs)}, rewrites ${ms(rewriteNs)}, import ${ms(importNs)}, tree phase of fallback units ${ms(fallbackNs)}" +
          (if (flatCheckOn) s"; tree posterasure for the check ${ms(treeNs)}; $mismatches mismatches" else "")
        kinds.toList.sortBy(-_._2).foreach { case (r, n) => lines += s"  rewrite: $n x $r" }
        reasons.toList.sortBy(-_._2).foreach { case (r, n) => lines += s"  fallback: $n x $r" }
      }
      if (flatPosterasureCensus && !flatPosterasureOn)
        lines += s"posterasure census: $cNodes trees ($cTyped typed), $cChanged types changed by identity ($cEvt containing ErasedValueType), $cDistinct distinct types of which $cDistinctChanged changed; " +
          s"$cUnitsChanged units with a changed type, $cUnitsRewritten units with a rewrite; walk ${ms(cWalkNs)}, uncached type map ${ms(cMapNs)}"
      if (flatPosterasureCensus && !flatPosterasureOn) kinds.toList.sortBy(-_._2).foreach { case (r, n) => lines += s"  rewrite: $n x $r" }
      window.log(lines.toList)
      if (mismatches > 0) reporter.error(NoPosition, s"flat posterasure: $mismatches mismatches")
    }
  }

  // ---- The census: what the tree phase does ----

  private def kindOf(t: Tree): String = t match {
    case Apply(TypeApply(_, _), _) => "cast of a subtype"
    case Apply(Select(Apply(_, _), _), Nil) => "unbox of a box"
    case _ => "comparison of boxes"
  }

  private def censusApply(unit: CompilationUnit): Unit = {
    import peStats._
    val t0 = System.nanoTime
    val types = new mutable.ArrayBuffer[Type](1 << 12)
    new Traverser {
      override def traverse(t: Tree): Unit = { cNodes += 1; if (t.tpe ne null) types += t.tpe; super.traverse(t) }
    }.traverse(unit.body)
    val t1 = System.nanoTime
    cWalkNs += t1 - t0
    var changed = 0
    types.foreach(tp => if (elimErasedValueType(tp) ne tp) changed += 1)
    cMapNs += System.nanoTime - t1
    cTyped += types.length; cChanged += changed
    if (changed > 0) cUnitsChanged += 1
    types.foreach { tp =>
      if (!cache.containsKey(tp)) {
        val r = elimErasedValueType(tp); cache.put(tp, r); cDistinct += 1
        if (r ne tp) cDistinctChanged += 1
      }
      if (tp.exists(_.isInstanceOf[ErasedValueType])) cEvt += 1
    }
    var rewrites = 0
    val tr = new PostErasureTransformer(unit) {
      override def transform(tree: Tree): Tree = {
        val r = super.transform(tree)
        tree match {
          case a: Apply if (r ne tree) && !(r match { case b: Apply => b.fun.symbol eq a.fun.symbol case _ => false }) =>
            rewrites += 1; kinds(kindOf(tree)) += 1
          case _ =>
        }
        r
      }
    }
    unit.body = tr.transform(unit.body)
    if (rewrites > 0) cUnitsRewritten += 1
  }

  // ---- The flat phase ----

  private[this] var asInstanceOfSym: Symbol = null

  private def flatApply(unit: CompilationUnit, ph: scala.tools.nsc.Phase): Unit = {
    import peStats._
    val t0 = System.nanoTime
    val check = flatCheckOn
    // The tree phase sets types in place, so the check runs it over a copy made before the flat phase.
    val before = if (check) duplicateAndKeepPositions(unit.body) else null
    val t0a = System.nanoTime
    treeNs += t0a - t0
    var form: UnitForm = null
    var in: FlatBuf = null
    if (asInstanceOfSym eq null) asInstanceOfSym = Object_asInstanceOf
    val hook = if (scanAfterExport) null else new Retyper
    try {
      if (window.seven) {
        window.trees.exportHook = hook
        try form = window.formOf(unit) finally window.trees.exportHook = null
        in = form.buf
      } else {
        in = ownIn; in.reset(); ownStore.reset()
        flatTrees.exportHook = hook
        try flatTrees.exportTree(unit.body, in) finally flatTrees.exportHook = null
        if (!Driver.isStructural(in, 0) || in.tag(0) != PACKAGEDEF) throw new Unsupported("unit is not a package")
      }
    } catch {
      case u: Unsupported =>
        fallbackUnits += 1; reasons(u.reason) += 1
        if (verbose) reporter.echo(s"flat posterasure fallback in ${unit.source}: ${u.reason}")
        val t = System.nanoTime
        newTransformer(unit).transformUnit(unit)
        fallbackNs += System.nanoTime - t
        return
    }
    val t1 = System.nanoTime
    exportNs += t1 - t0a

    // A form kept from before posterasure, if the window ever had one, was not exported through the hook.
    val cands = if (hook != null && hook.rows > 0) { peStats.retyped += hook.retyped; hook.cands } else retype(in)
    val t2 = System.nanoTime
    retypeNs += t2 - t1
    rows += in.n

    // Rows of the applications a rewrite matches as they are, in order; a rewrite that matches only after another is
    // inside a member that has one of these.
    var nh = 0
    var k = 0
    while (k < cands.n) { if (matchAt(in, cands.rows(k)) != 0) { cands.rows(nh) = cands.rows(k); nh += 1 }; k += 1 }
    candidates += cands.n
    val rewritten = nh > 0
    var result: Tree = null
    try {
      if (rewritten) {
        rewrittenUnits += 1
        val store = if (form ne null) form.store else ownStore
        val mini = new PostErasureMini(unit)
        val refs0 = in.refs
        if (compactPath) new Redo(in, cands.rows, nh, store, mini).structural(in, 0)
        else new InPlace(in, cands.rows, nh, mini).structural(in, 0)
        matches += mini.rewrites; refRows += in.refs - refs0
        val t3 = System.nanoTime
        rewriteNs += t3 - t2
        if (form ne null) {
          // Lambdalift reads the form as an export of posterasure's result: trees current, rows in one buffer.
          if (reexport) { unit.body = flatTrees.importTree(in, 0); form = window.formOf(unit); reexported += 1 }
          else if (compactPath) { form = compacted(form); unit.body = form.buf.orig(0).asInstanceOf[Tree]; reexported += 1 }
          else { refresh(in, 0); unit.body = in.orig(0).asInstanceOf[Tree] }
        } else unit.body = flatTrees.importTree(in, 0)
        importNs += System.nanoTime - t3
      } else rewriteNs += System.nanoTime - t2
      val t4 = System.nanoTime
      result = if (form ne null) window.finish(unit, form, ph, flatTrees) else unit.body
      importNs += System.nanoTime - t4
    } catch {
      case u: Unsupported =>
        // Types are already in place, which the tree phase leaves as they are.
        fallbackUnits += 1; reasons(u.reason) += 1
        if (form ne null) window.drop(unit)
        val t = System.nanoTime
        newTransformer(unit).transformUnit(unit)
        fallbackNs += System.nanoTime - t
        return
    }
    flatUnits += 1

    if (check) {
      val t5 = System.nanoTime
      val expected = newTransformer(unit).transform(before)
      treeNs += System.nanoTime - t5
      val d = flatTrees.diff(if (result ne null) result else unit.body, expected)
      if (d != null) { mismatches += 1; reporter.error(NoPosition, s"flat posterasure mismatch in ${unit.source}: $d") }
    }
    if (result ne null) unit.body = result
  }

  /** Measurement only: the system property `scalac.flat.pe.reexport` exports a unit with a rewrite again, rather than compacting its form. */
  private[this] val reexport = java.lang.Boolean.getBoolean("scalac.flat.pe.reexport")

  /**
   * Measurement only: the system property `scalac.flat.pe.compact`, read per run, redoes each member with a rewrite by
   * copying it and, in the window, copies a unit with a rewrite into a new buffer, as before reference rows.
   */
  private[this] var compactPath = false

  /**
   * The form `f` after a rewrite, as a fresh export of its result: the chunks the rewrite changed take their imported
   * trees, as do the classes and packages around them, and the rows are copied in pre-order into one buffer with new
   * member tables.
   */
  private def compacted(f: UnitForm): UnitForm = {
    refresh(f.buf, 0)
    val out = new FlatBuf(f.buf.n + f.store.n / 2 + 16)
    copyStructural(f.buf, 0, out)
    peStats.copiedRows += out.n
    val g = new UnitForm(out, f.store)
    f.store.clear()
    g.fromStart = f.fromStart; g.classesInMembers = f.classesInMembers
    g
  }

  private def stale(b: FlatBuf, i: Int): Boolean = (b.flags(i) & FlatBuf.DIRTY) != 0 || !b.orig(i).isInstanceOf[Tree]

  /** Adopts the changed chunks of the package or class at row `i` of `b`, then the package or class if any changed. */
  private def refresh(b: FlatBuf, i: Int): Boolean = {
    val m = Members.of(b, i)
    var changed = m.changed
    var k = 0
    while (k < m.count) {
      val mb = m.buf(k); val s = m.start(k)
      if (Driver.isStructural(mb, s)) { if (refresh(mb, s)) changed = true }
      else if (stale(mb, s)) { flatTrees.adoptTree(mb, s); changed = true }
      k += 1
    }
    if (changed) {
      val t = flatTrees.importTree(b, i)
      b.orig(i) = t; b.flags(i) = (b.flags(i) & ~FlatBuf.DIRTY).toByte
      t match {
        case cd: ClassDef => b.orig(i + 1) = cd.impl; b.flags(i + 1) = (b.flags(i + 1) & ~FlatBuf.DIRTY).toByte
        case _ =>
      }
    }
    changed
  }

  /** Appends the package or class with a member table at row `i` of `b` to `out`, members in table order, with new tables. */
  private def copyStructural(b: FlatBuf, i: Int, out: FlatBuf): Unit = {
    val at = out.n
    val m = Members.of(b, i)
    val nm = new Members(math.max(m.count, 1))
    if (b.tag(i) == PACKAGEDEF) {
      out.row(b, i); out.aux(at) = nm
      out.copySubtree(b, i + 1)
    } else {
      out.row(b, i); out.row(b, i + 1); out.aux(at + 1) = nm
      // The parents and the self definition.
      var c = i + 2; var n = b.n1(i + 1) + 1
      while (n > 0) { out.copySubtree(b, c); c += b.size(c); n -= 1 }
    }
    var k = 0
    while (k < m.count) {
      val mb = m.buf(k); val s = m.start(k)
      nm.init(out, out.n)
      if (Driver.isStructural(mb, s)) copyStructural(mb, s, out) else out.copySubtree(mb, s)
      k += 1
    }
    if (b.tag(i) == CLASSDEF) out.size(at + 1) = out.n - at - 1
    out.size(at) = out.n - at
  }

  private[this] val scratch = new FlatBuf(1 << 10)

  /**
   * Redoes the members of a fresh export `in` that hold one of the `n` rows in `hits`, in ascending order, through the
   * mini-phase's copying walk, and puts the result in `store`.
   */
  private final class Redo(in: FlatBuf, hits: Array[Int], n: Int, store: FlatBuf, mini: PostErasureMini) {
    private[this] var h = 0
    def structural(b: FlatBuf, i: Int): Unit = {
      val owner = { val s = b.sym(i).asInstanceOf[Symbol]; if (b.tag(i) == PACKAGEDEF) s.moduleClass else s }
      val m = Members.of(b, i)
      var k = 0
      while (k < m.count && h < n) {
        val mb = m.buf(k); val s = m.start(k); val e = s + mb.size(s)
        if (mb ne in) throw new IllegalStateException("not a fresh export")
        while (h < n && hits(h) < s) h += 1
        if (h < n && hits(h) < e) {
          if (Driver.isStructural(mb, s)) structural(mb, s)
          else {
            member(m, k, mb, s, e, owner)
            while (h < n && hits(h) < e) h += 1
          }
        }
        k += 1
      }
    }
    private def member(m: Members, k: Int, b: FlatBuf, s: Int, e: Int, owner: Symbol): Unit =
      try {
        scratch.reset()
        mini.driver.run(b, s, e, scratch)
        if (scratch.size(0) != scratch.n) throw new IllegalStateException("a member became " + scratch.n + " rows in more than one subtree")
        val at = store.n
        store.copy(scratch, 0, scratch.n)
        m.set(k, store, at)
        peStats.copiedRows += scratch.n
      } catch { case u: Unsupported => mini.fallback(m, k, store, owner, u) }
  }

  /**
   * Rewrites in place the members of a fresh export `in` that hold one of the `n` rows in `hits`, in ascending order:
   * each member is scanned with the mini-phase's hooks, which replace a rewritten application by a reference row to
   * the subtree it keeps. A member that takes the tree phase is exported at the end of `in`, and its root becomes a
   * reference to it.
   */
  private final class InPlace(in: FlatBuf, hits: Array[Int], n: Int, mini: PostErasureMini) {
    private[this] var h = 0
    def structural(b: FlatBuf, i: Int): Unit = {
      val owner = { val s = b.sym(i).asInstanceOf[Symbol]; if (b.tag(i) == PACKAGEDEF) s.moduleClass else s }
      val m = Members.of(b, i)
      var k = 0
      while (k < m.count && h < n) {
        val mb = m.buf(k); val s = m.start(k); val e = s + mb.size(s)
        if (mb ne in) throw new IllegalStateException("not a fresh export")
        while (h < n && hits(h) < s) h += 1
        if (h < n && hits(h) < e) {
          if (Driver.isStructural(mb, s)) structural(mb, s)
          else {
            val tree = mb.orig(s).asInstanceOf[Tree]
            try {
              mini.driver.scan(mb, s, e)
              // A rewritten expression statement: the table names the node the reference stands for.
              if (mb.tag(s) == REF) m.set(k, mb, mb.deref(s))
            } catch { case u: Unsupported => mini.fallbackInPlace(m, k, tree, owner, u) }
            while (h < n && hits(h) < e) h += 1
          }
        }
        k += 1
      }
    }
  }

  /** Measurement only: the system property `scalac.flat.pe.scan` retypes in a scan after the export rather than during it. */
  private[this] var scanAfterExport = false

  /**
   * During the export: sets each tree's type to `elimErasedValueType` of it before its row is written, and collects the
   * applications whose shape a rewrite may match, as [[retype]] does after it.
   */
  private final class Retyper extends ExportHook {
    val cands = new Candidates
    var rows, retyped = 0
    private[this] val cast = asInstanceOfSym
    private[this] val ctor = nme.CONSTRUCTOR
    def enter(tree: AnyRef, row: Int): Unit = {
      val t = tree.asInstanceOf[Tree]
      rows += 1
      val tp = t.tpe
      if (tp ne null) { val r = elim(tp); if (r ne tp) { t.setType(r); retyped += 1 } }
      t match {
        case a: Apply => a.fun match {
          case f: TypeApply => if (f.symbol eq cast) cands.add(row)
          case f: Select => f.qualifier match {
            case q: Apply => q.fun match {
              case c: Select if (c.name eq ctor) && c.qualifier.isInstanceOf[New] => cands.add(row)
              case _ =>
            }
            case _ =>
          }
          case _ =>
        }
        case _ =>
      }
    }
  }

  /** Rows of applications that a rewrite may match. */
  private final class Candidates {
    var rows = new Array[Int](16)
    var n = 0
    def add(i: Int): Unit = { if (n == rows.length) rows = java.util.Arrays.copyOf(rows, n * 2); rows(n) = i; n += 1 }
  }

  /**
   * Sets each row's type to `elimErasedValueType` of it, in the type column and on its tree, over the rows of a fresh
   * export. Returns the applications whose shape a rewrite may match. Used when the export did not retype ([[Retyper]]).
   */
  private def retype(b: FlatBuf): Candidates = {
    val cands = new Candidates
    val tags = b.tag; val tpes = b.tpe; val origs = b.orig
    val n = b.n
    val ctor = nme.CONSTRUCTOR
    val cast = asInstanceOfSym
    var retyped = 0
    var i = 0
    while (i < n) {
      val t = tags(i)
      tpes(i) match {
        case tp: Type =>
          val r = elim(tp)
          if (r ne tp) { tpes(i) = r; origs(i).asInstanceOf[Tree].setType(r); retyped += 1 }
        case _ =>
          if (t == OPAQUE) {
            val tree = origs(i).asInstanceOf[Tree]; val tp = tree.tpe
            if (tp ne null) { val r = elim(tp); if (r ne tp) { tree.setType(r); retyped += 1 } }
          }
      }
      if (t == APPLY && i + 4 < n) {
        val f = tags(i + 1)
        if (f == TYPEAPPLY) { if (b.sym(i + 1) eq cast) cands.add(i) }
        else if (f == SELECT && tags(i + 2) == APPLY && tags(i + 3) == SELECT && tags(i + 4) == NEW && (b.aux(i + 3) eq ctor)) cands.add(i)
      }
      i += 1
    }
    peStats.retyped += retyped
    cands
  }

  private def rowType(b: FlatBuf, i: Int): Type = b.tpe(i) match {
    case tp: Type => tp
    case _ => b.orig(i) match { case t: Tree => t.tpe case _ => null }
  }

  private final val CAST = 1
  private final val UNBOX = 2
  private final val COMPARE = 3

  /** The last child of row `i`. */
  private def lastChild(b: FlatBuf, i: Int): Int = { val e = i + b.size(i); var c = i + 1; var l = c; while (c < e) { l = c; c += b.size(c) }; l }

  /** At row `a`, not a reference row, `new B(v)`: the row of `v`, which may be one, or -1. Returns the boxed type in `boxType`. */
  private[this] var boxType: Type = null
  private def box(b: FlatBuf, a: Int): Int =
    if (b.tag(a) != APPLY || b.tag(a + 1) != SELECT || (b.aux(a + 1) ne nme.CONSTRUCTOR) || b.tag(a + 2) != NEW) -1
    else {
      val v = a + 1 + b.size(a + 1)
      if (v >= a + b.size(a) || v + b.size(v) != a + b.size(a)) -1
      else { boxType = rowType(b, a + 3).finalResultType; v }
    }

  private def isValueClass(tpe: Type) = enteringErasure(tpe.typeSymbol.isDerivedValueClass)

  /**
   * Which rewrite of the tree phase matches the application at row `i`, whose children are as the tree phase leaves
   * them: `CAST`, `UNBOX`, `COMPARE`, or 0. Only applications are rewritten, so only an operand may be a reference row.
   */
  private def matchAt(b: FlatBuf, i: Int): Int = {
    val end = i + b.size(i)
    val f = i + 1
    val noArgs = f + b.size(f) == end
    if (b.tag(f) == TYPEAPPLY) {
      // x.asInstanceOf[X]  ==>  x, if x conforms
      val sel = f + 1
      if (!noArgs || b.tag(sel) != SELECT || (b.sym(sel) ne asInstanceOfSym)) return 0
      val targ = sel + b.size(sel)
      if (targ + b.size(targ) != f + b.size(f)) return 0
      val v = b.deref(sel + 1)
      if (rowType(b, v) <:< rowType(b, targ)) CAST else 0
    } else if (b.tag(f) == SELECT) {
      val q = b.deref(f + 1)
      if (noArgs) {
        // (new B(v)).unbox  ==>  v
        val s = b.sym(f).asInstanceOf[Symbol]
        if (box(b, q) >= 0 && s.isParamAccessor && enteringErasure(rowType(b, q).typeSymbol.derivedValueClassUnbox) == s && isValueClass(boxType)) UNBOX else 0
      } else {
        // new B(v1) == new B(v2)  ==>  v1 == v2
        val arg = f + b.size(f)
        val op = b.sym(f)
        if (arg + b.size(arg) != end || !((op eq Object_==) || (op eq Object_!=))) return 0
        if (box(b, q) < 0) return 0
        val t1 = boxType
        if (box(b, b.deref(arg)) < 0) return 0
        if (isValueClass(t1) && t1 =:= boxType) COMPARE else 0
      }
    } else 0
  }

  /**
   * The rewrites, at each application: in place by a reference row in a scan in place, else by detaching and copying.
   * A comparison of boxes, which the tree phase types with the typer, sends the member to the tree phase.
   */
  private final class PostErasureMini(unit: CompilationUnit) extends MiniPhase {
    onLeave(APPLY)
    var rewrites = 0
    val driver = new Driver(this)

    override def leave(o: FlatBuf, i: Int): Unit =
        matchAt(o, i) match {
          case 0 =>
          case CAST =>
            // The receiver follows the TypeApply and the Select.
            if (o.frozen) o.refer(driver.root(), i, i + 3)
            else { val s = o.detach(i); o.copySubtree(s, 3) }
            count("cast of a subtype")
          case UNBOX =>
            val v = box(o, o.deref(i + 2))
            if (o.frozen) o.refer(driver.root(), i, v)
            else { val s = o.detach(i); o.copySubtree(s, v - i) }
            count("unbox of a box")
          case _ => throw new Unsupported("comparison of boxes")
        }

    private def count(kind: String): Unit = { rewrites += 1; peStats.kinds(kind) += 1 }

    /**
     * Member `k` of `m`, whose tree was `tree` and whose rows a scan in place may have partly rewritten, takes the tree
     * phase: its result is exported at the end of the member's buffer, and the member's root refers to it.
     */
    def fallbackInPlace(m: Members, k: Int, tree: Tree, owner: Symbol, u: Unsupported): Unit = {
      val b = m.buf(k); val s = m.start(k)
      val tr = new PostErasureTransformer(unit)
      val r = tr.atOwner(owner)(tr.transform(tree))
      val at = b.n
      flatTrees.exportTree(r, b)
      if (b.tag(s) == REF) b.n1(s) = at else b.refer(s, s, at)
      m.set(k, b, at)
      peStats.fallbackMembers += 1; peStats.reasons("member: " + u.reason) += 1
      rewrites += 1; peStats.kinds(u.reason) += 1
    }

    /** Member `k` of `m`, owned by `owner`, takes the tree phase: its tree is transformed and exported into `store`. */
    def fallback(m: Members, k: Int, store: FlatBuf, owner: Symbol, u: Unsupported): Unit = {
      val b = m.buf(k); val s = m.start(k)
      val orig = b.orig(s).asInstanceOf[Tree]
      val tr = new PostErasureTransformer(unit)
      val r = tr.atOwner(owner)(tr.transform(orig))
      val at = store.n
      flatTrees.exportTree(r, store)
      m.set(k, store, at)
      peStats.fallbackMembers += 1; peStats.reasons("member: " + u.reason) += 1
      rewrites += 1; peStats.kinds(u.reason) += 1
    }
  }
}
