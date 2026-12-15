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
 * in the type column and on the tree a row was exported from, as the tree phase sets them on its trees; the peephole
 * rewrites run as a mini-phase over the members that have one. Under `-Yflat-window7` posterasure is the window's
 * first phase, and its result must read as a fresh export, which is what lambdalift reads: a unit with a rewrite is
 * imported and exported again.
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
    var rows, retyped, distinct, changedTypes = 0L
    var exportNs, retypeNs, rewriteNs, importNs, treeNs, fallbackNs, phaseNs = 0L
    val reasons = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    val kinds = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    // The census.
    var cNodes, cTyped, cChanged, cEvt, cDistinct, cDistinctChanged, cUnitsChanged, cUnitsRewritten = 0L
    var cWalkNs, cMapNs = 0L
    def reset(): Unit = {
      flatUnits = 0; fallbackUnits = 0; rewrittenUnits = 0; reexported = 0; mismatches = 0; candidates = 0; matches = 0; fallbackMembers = 0
      rows = 0; retyped = 0; distinct = 0; changedTypes = 0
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
   * `elimErasedValueType(tp)`. A reference to a class without arguments whose prefix is a `this` type or none, the
   * commonest type, is its own result.
   */
  private def elim(tp: Type): Type = tp match {
    case tr: TypeRef if tr.args.isEmpty && { val p = tr.pre; p.isInstanceOf[ThisType] || (p eq NoPrefix) } => tp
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

  class FlatPhase(prev: scala.tools.nsc.Phase) extends InfoPhase(prev) {
    override def apply(unit: CompilationUnit): Unit = {
      val t0 = System.nanoTime
      if (flatPosterasureOn) flatApply(unit, this) else censusApply(unit)
      peStats.phaseNs += System.nanoTime - t0
    }
    override def run(): Unit = {
      peStats.reset()
      if (flatPosterasureOn) window.startPhase(phaseName)
      cache = new java.util.IdentityHashMap[Type, Type](1 << 12)
      super.run()
      cache = null; ownIn.clear(); ownStore.clear()
      import peStats._
      def ms(ns: Long) = f"${ns / 1e6}%.1f ms"
      val lines = new mutable.ListBuffer[String]
      lines += s"posterasure phase ${ms(phaseNs)}"
      if (flatPosterasureOn) {
        lines += s"flat posterasure: $flatUnits units flat ($rows rows, $retyped rows retyped, $distinct distinct types met of which $changedTypes changed), $fallbackUnits units fell back; " +
          s"$candidates candidate applications, $matches rewrites in $rewrittenUnits units, $fallbackMembers members took the tree phase, $reexported units exported again; " +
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
    try {
      if (window.seven) { form = window.formOf(unit); in = form.buf }
      else {
        in = ownIn; in.reset(); ownStore.reset()
        flatTrees.exportTree(unit.body, in)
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
    if (asInstanceOfSym eq null) asInstanceOfSym = Object_asInstanceOf

    val cands = retype(in)
    val t2 = System.nanoTime
    retypeNs += t2 - t1
    rows += in.n

    var rewritten = false
    var k = 0
    while (k < cands.n && !rewritten) { if (matchAt(in, cands.rows(k)) != 0) rewritten = true; k += 1 }
    candidates += cands.n
    var result: Tree = null
    try {
      if (rewritten) {
        rewrittenUnits += 1
        val store = if (form ne null) form.store else ownStore
        val mini = new PostErasureMini(unit)
        val driver = new Driver(mini)
        driver.fallback = mini
        driver.scanUnit(in, 0, store)
        matches += mini.rewrites
        val t3 = System.nanoTime
        rewriteNs += t3 - t2
        unit.body = flatTrees.importTree(in, 0)
        if (form ne null) {
          // Lambdalift reads the form as a fresh export of posterasure's result.
          form = window.formOf(unit); reexported += 1
        }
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

  /** Rows of applications that a rewrite may match. */
  private final class Candidates {
    var rows = new Array[Int](16)
    var n = 0
    def add(i: Int): Unit = { if (n == rows.length) rows = java.util.Arrays.copyOf(rows, n * 2); rows(n) = i; n += 1 }
  }

  /**
   * Sets each row's type to `elimErasedValueType` of it, in the type column and on its tree, over the rows of a fresh
   * export. Returns the applications whose shape a rewrite may match.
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

  /** At row `a`, `new B(v)`: the row of `v`, or -1. Returns the boxed type in `boxType`. */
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
   * them: `CAST`, `UNBOX`, `COMPARE`, or 0.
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
      val v = sel + 1
      if (rowType(b, v) <:< rowType(b, targ)) CAST else 0
    } else if (b.tag(f) == SELECT) {
      val q = f + 1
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
        if (box(b, arg) < 0) return 0
        if (isValueClass(t1) && t1 =:= boxType) COMPARE else 0
      }
    } else 0
  }

  /**
   * The rewrites, at each application. A comparison of boxes, which the tree phase types with the typer, sends the
   * member to the tree phase.
   */
  private final class PostErasureMini(unit: CompilationUnit) extends MiniPhase with Driver.Fallback {
    onEnter(PACKAGEDEF, CLASSDEF)
    onLeave(APPLY, PACKAGEDEF, CLASSDEF)
    var rewrites = 0
    private[this] var owners = new Array[Symbol](8)
    private[this] var depth = 0

    // The owners of the members, for a member that takes the tree phase: packages and classes with a member table.
    override def enter(in: FlatBuf, i: Int): Unit = if (Driver.isStructural(in, i)) {
      val s = in.sym(i).asInstanceOf[Symbol]
      if (depth == owners.length) owners = java.util.Arrays.copyOf(owners, depth * 2)
      owners(depth) = if (in.tag(i) == PACKAGEDEF) s.moduleClass else s; depth += 1
    }

    override def leave(o: FlatBuf, i: Int): Unit = (o.tag(i): @annotation.switch) match {
      case APPLY =>
        matchAt(o, i) match {
          case 0 =>
          case CAST =>
            // The receiver follows the TypeApply and the Select.
            val s = o.detach(i); o.copySubtree(s, 3); count("cast of a subtype")
          case UNBOX =>
            val v = box(o, i + 2) - i
            val s = o.detach(i); o.copySubtree(s, v); count("unbox of a box")
          case _ => throw new Unsupported("comparison of boxes")
        }
      case _ => if (Driver.isStructural(o, i)) depth -= 1
    }

    private def count(kind: String): Unit = { rewrites += 1; peStats.kinds(kind) += 1 }

    def member(m: Members, k: Int, store: FlatBuf, t: Throwable): Int = t match {
      case u: Unsupported =>
        val b = m.buf(k); val s = m.start(k)
        val orig = b.orig(s) match { case t: Tree if (b.flags(s) & FlatBuf.DIRTY) == 0 => t case _ => return -1 }
        val tr = new PostErasureTransformer(unit)
        val r = tr.atOwner(owners(depth - 1))(tr.transform(orig))
        val at = store.n
        flatTrees.exportTree(r, store)
        m.set(k, store, at)
        peStats.fallbackMembers += 1; peStats.reasons("member: " + u.reason) += 1
        rewrites += 1; peStats.kinds(u.reason) += 1
        k
      case _ => -1
    }
  }
}
