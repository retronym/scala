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
 * Measurement only: constructors over flat trees (`-Yflat-constructors`), as edits to member tables. A class that needs
 * a part of the phase not ported here takes scalac's `TemplateTransformer`, with the classes nested in it.
 */
trait FlatConstructors { self: Constructors =>
  import global._
  import definitions._

  private object flatTrees extends FlatTrees { val global: self.global.type = self.global }

  private[this] val in = new FlatBuf(1 << 14)
  /** Chunks of the members the flat pass rebuilt, and placeholders for classes that take the tree phase. */
  private[this] val store = new FlatBuf(1 << 12)

  private object ctorStats {
    var flatUnits, fallbackUnits, mixedUnits, flatClassCount, treeClassCount, mismatches, reordered = 0
    var flatRows = 0L
    var exportNs, passNs, fallbackNs, importNs, readsNs, treeNs, phaseNs = 0L
    /** Classes that took the tree phase, by the parts of the phase they needed. */
    val classReasons = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    val unitReasons = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    def reset(): Unit = {
      flatUnits = 0; fallbackUnits = 0; mixedUnits = 0; flatClassCount = 0; treeClassCount = 0; mismatches = 0; reordered = 0
      flatRows = 0; exportNs = 0; passNs = 0; fallbackNs = 0; importNs = 0; readsNs = 0; treeNs = 0; phaseNs = 0
      classReasons.clear(); unitReasons.clear()
    }
  }

  class FlatConstructorsPhase(prev: scala.tools.nsc.Phase) extends Phase(prev) {
    override def apply(unit: CompilationUnit): Unit = {
      val t0 = System.nanoTime
      if (settings.YflatConstructors.value && !settings.checkInit.value) flatApply(unit)
      else newTransformer(unit).transformUnit(unit)
      ctorStats.phaseNs += System.nanoTime - t0
    }
    override def run(): Unit = {
      ctorStats.reset()
      super.run()
      import ctorStats._
      def ms(ns: Long) = f"${ns / 1e6}%.1f ms"
      reporter.echo(s"constructors phase ${ms(phaseNs)}")
      if (settings.YflatConstructors.value) {
        reporter.echo(s"flat constructors: classes $flatClassCount flat, $treeClassCount tree ($reordered reordered); units $flatUnits all flat, $mixedUnits mixed, $fallbackUnits all tree ($flatRows rows exported); " +
          s"export ${ms(exportNs)}, flat pass ${ms(passNs)}, import ${ms(importNs)}, uninitialised-read check ${ms(readsNs)}, tree constructors of fallback classes ${ms(fallbackNs)}" +
          (if (settings.YflatCheck.value) s"; tree constructors of whole units for the check ${ms(treeNs)}; $mismatches mismatches" else ""))
        classReasons.toList.sortBy(-_._2).foreach { case (r, n) => reporter.echo(s"  class fallback: $n x $r") }
        unitReasons.toList.sortBy(-_._2).foreach { case (r, n) => reporter.echo(s"  unit fallback: $n x $r") }
      }
    }
  }

  private def flatApply(unit: CompilationUnit): Unit = {
    import ctorStats._
    in.n = 0; store.n = 0
    val t0 = System.nanoTime
    try {
      flatTrees.exportTree(unit.body, in)
      if (!Driver.isStructural(in, 0) || in.tag(0) != PACKAGEDEF) throw new Unsupported("unit is not a package")
    } catch {
      case u: Unsupported =>
        fallbackUnits += 1; unitReasons(u.reason) += 1
        val t = System.nanoTime
        newTransformer(unit).transformUnit(unit)
        fallbackNs += System.nanoTime - t
        return
    }
    val t1 = System.nanoTime
    exportNs += t1 - t0
    flatRows += in.n

    val pass = new UnitPass(unit)
    pass.pkg(in, 0, Nil)
    val t2 = System.nanoTime
    passNs += t2 - t1

    val check = settings.YflatCheck.value
    val expected = if (check) newTransformer(unit).transform(unit.body) else null
    val t3 = System.nanoTime
    treeNs += t3 - t2

    // Classes that take the tree phase: under the check their trees come from the whole-unit run, which has already
    // made the phase's symbol-table writes for them; otherwise from a run of the tree phase on each.
    if (pass.fallbacks.nonEmpty) {
      val bySym = if (check) expected.collect { case cd: ClassDef => cd.symbol -> (cd: Tree) }.toMap else null
      pass.fallbacks.foreach { f =>
        val tree = if (check) bySym(f.cd.symbol) else f.run()
        if (f.topRow >= 0) pass.topReplaced(f.topRow) = tree else store.orig(f.storeRow) = tree
      }
    }
    if (!check) pass.checkReads()
    val t4 = System.nanoTime
    fallbackNs += t4 - t3 - pass.readsNs; readsNs += pass.readsNs

    val result = pass.importPackage(in, 0)
    importNs += System.nanoTime - t4

    if (pass.fallbacks.isEmpty) flatUnits += 1
    else if (pass.flatCount == 0) fallbackUnits += 1
    else mixedUnits += 1

    if (check) {
      val d = flatTrees.diff(result, expected)
      if (d != null) { mismatches += 1; reporter.echo(s"flat constructors mismatch in ${unit.source}: $d") }
    }
    unit.body = result
  }

  /** A class that takes the tree phase, with the owners the tree phase would have entered to reach it. */
  private final class Fallback(val unit: CompilationUnit, val cd: ClassDef, frames: List[(Tree, Symbol)], val topRow: Int, val storeRow: Int) {
    def run(): Tree = {
      val ct = new ConstructorTransformer(unit)
      def go(fs: List[(Tree, Symbol)]): Tree = fs match {
        case (t, o) :: rest => ct.atOwner(t, o)(go(rest))
        case Nil => ct.transform(cd)
      }
      go(frames)
    }
  }

  private final class UnitPass(unit: CompilationUnit) {
    val fallbacks = mutable.ArrayBuffer.empty[Fallback]
    /** Rows of top-level classes in `in` that took the tree phase, and their trees. */
    val topReplaced = mutable.HashMap.empty[Int, Tree]
    private[this] val flatClassDefs = mutable.ArrayBuffer.empty[ClassDef]
    var flatCount = 0
    var readsNs = 0L

    private def classOf(b: FlatBuf, i: Int): Symbol = b.sym(i).asInstanceOf[Symbol]
    private def members(b: FlatBuf, i: Int): Members = b.aux(i + 1).asInstanceOf[Members]

    def pkg(b: FlatBuf, i: Int, frames: List[(Tree, Symbol)]): Unit = {
      val pd = b.orig(i).asInstanceOf[PackageDef]
      val fr = frames :+ ((pd, pd.symbol))
      val end = i + b.size(i)
      var c = i + 1 + b.size(i + 1)
      while (c < end) {
        if (b.tag(c) == PACKAGEDEF) pkg(b, c, fr)
        else if (Driver.isStructural(b, c)) viaTransformer(b, c, fr, c, null, -1)
        c += b.size(c)
      }
    }

    /**
     * A class reached as `ConstructorTransformer.transform` reaches it: from a package, from a class without a
     * constructor, or as a class nested in a template being transformed. `frames` are the owners entered on the way.
     * The class is member `k` of `outer`, or the top-level class at row `top` of `in`.
     */
    private def viaTransformer(b: FlatBuf, i: Int, frames: List[(Tree, Symbol)], top: Int, outer: Members, k: Int): Unit = {
      val clazz = classOf(b, i)
      if (!isPrimitiveValueClass(clazz) && clazz.primaryConstructor != NoSymbol) {
        if (clazz ne AnyValClass) template(b, i, frames, top, outer, k)
      } else {
        val cd = b.orig(i).asInstanceOf[ClassDef]
        val fr = frames :+ ((cd, clazz)) :+ ((cd.impl, clazz))
        val m = members(b, i)
        var j = 0
        while (j < m.count) {
          if (Driver.isStructural(m.buf(j), m.start(j))) viaTransformer(m.buf(j), m.start(j), fr, -1, m, j)
          j += 1
        }
      }
    }

    private def template(b: FlatBuf, i: Int, frames: List[(Tree, Symbol)], top: Int, outer: Members, k: Int): Unit = {
      val cd = b.orig(i).asInstanceOf[ClassDef]
      val c = new ClassEdit(b, i)
      val reasons = c.classify()
      if (reasons.nonEmpty) {
        ctorStats.treeClassCount += 1
        ctorStats.classReasons(reasons) += 1
        val nested = countNested(b, i)
        ctorStats.treeClassCount += nested
        if (nested > 0) ctorStats.classReasons("nested in a class that falls back") += nested
        val storeRow = if (top >= 0) -1 else { val r = store.leaf(OPAQUE, null, null, null, null); outer.set(k, store, r); r }
        fallbacks += new Fallback(unit, cd, frames, top, storeRow)
      } else {
        c.edit()
        ctorStats.flatClassCount += 1; flatCount += 1
        flatClassDefs += cd
        // Classes nested in the template, as `Triage` reaches them: an interface is left alone with what it contains.
        val m = c.m
        var j = 0
        while (j < m.count) {
          val mb = m.buf(j); val s = m.start(j)
          if (Driver.isStructural(mb, s) && !classOf(mb, s).isInterface) viaTransformer(mb, s, Nil, -1, m, j)
          j += 1
        }
      }
    }

    /**
     * The classes nested in the class at row `i` that the tree phase transforms along with it: those `Triage` reaches
     * if the class is transformed (`triage`), else those `ConstructorTransformer.transform` reaches.
     */
    private def countNested(b: FlatBuf, i: Int, triage: Boolean = true): Int = {
      val m = members(b, i)
      var n = 0; var j = 0
      while (j < m.count) {
        val mb = m.buf(j); val s = m.start(j)
        if (Driver.isStructural(mb, s)) {
          val sym = classOf(mb, s)
          if (!(triage && sym.isInterface)) {
            if (!isPrimitiveValueClass(sym) && sym.primaryConstructor != NoSymbol) {
              if (sym ne AnyValClass) n += 1 + countNested(mb, s, triage = true)
            } else n += countNested(mb, s, triage = false)
          }
        }
        j += 1
      }
      n
    }

    /** Warnings for reads of vals before their definition, read from the trees before the phase. */
    def checkReads(): Unit = if (flatClassDefs.nonEmpty) {
      val t = System.nanoTime
      val ct = new ConstructorTransformer(unit)
      flatClassDefs.foreach(ct.checkUninitializedReads)
      readsNs += System.nanoTime - t
    }

    private[this] lazy val copier = newLazyTreeCopier

    /** The package at row `i` of `b`, with the trees of top-level classes that took the tree phase. */
    def importPackage(b: FlatBuf, i: Int): Tree = {
      val pd = b.orig(i).asInstanceOf[PackageDef]
      val end = i + b.size(i)
      val stats = List.newBuilder[Tree]
      var c = i + 1 + b.size(i + 1)
      while (c < end) {
        stats += (topReplaced.get(c) match {
          case Some(t) => t
          case None => if (b.tag(c) == PACKAGEDEF) importPackage(b, c) else flatTrees.importTree(b, c)
        })
        c += b.size(c)
      }
      copier.PackageDef(pd, pd.pid, stats.result())
    }
  }

  /** The flat constructors of the class at row `ci` of `cb`. */
  private final class ClassEdit(cb: FlatBuf, ci: Int) {
    val clazz: Symbol = cb.sym(ci).asInstanceOf[Symbol]
    val m: Members = cb.aux(ci + 1).asInstanceOf[Members]
    private[this] var primary = -1

    private def sym(b: FlatBuf, i: Int): Symbol = b.sym(i).asInstanceOf[Symbol]

    /** The parts of the phase the class needs that are not ported, joined by `+`; empty if none. */
    def classify(): String = {
      val reasons = mutable.LinkedHashSet.empty[String]
      if (clazz isSubClass DelayedInitClass) reasons += "DelayedInit"
      if (clazz.hasFlag(symtab.Flags.SPECIALIZED)) reasons += "specialized subclass"
      if (clazz.info.decl(nme.SPECIALIZED_INSTANCE) != NoSymbol) reasons += "specialization guard"
      if (reasons.nonEmpty) return reasons.mkString("+")

      val primaryCtor = clazz.primaryConstructor
      var k = 0
      while (k < m.count) {
        val b = m.buf(k); val s = m.start(k)
        (b.tag(s): @annotation.switch) match {
          case DEFDEF =>
            val ms = sym(b, s)
            if (ms.isConstructor) {
              if (primary < 0 && ms.isPrimaryConstructor && b.tag(lastChild(b, s)) == BLOCK) {
                primary = k
                val blk = lastChild(b, s); val e = blk + b.size(blk)
                var c = blk + 1
                while (c < e) {
                  if (b.tag(c) == VALDEF && sym(b, c).hasFlag(symtab.Flags.PRESUPER)) reasons += "early definitions"
                  c += b.size(c)
                }
              }
            } else if (b.tag(lastChild(b, s)) != EMPTY && clazz.isTrait && ms.isAccessor && !ms.isLazy && !ms.isSpecialized && (ms.isSetter || memoized(ms)))
              reasons += "trait accessor"
          case VALDEF =>
            val vs = sym(b, s)
            if (b.tag(lastChild(b, s)) != EMPTY) {
              if (!memoized(vs)) reasons += "constant-typed val"
              else if (vs.isLazy) reasons += "lazy val with initialiser"
              else if (vs.hasFlag(symtab.Flags.STATIC)) reasons += "static initialiser"
              else if (vs.hasFlag(symtab.Flags.PRESUPER | symtab.Flags.PARAMACCESSOR)) reasons += "early definitions"
              else reasons += "val initialiser"
            }
          case CLASSDEF if Driver.isStructural(b, s) =>
          case _ =>
            reasons += "template statement"
        }
        k += 1
      }
      if (primary < 0) reasons += "no primary constructor with a block"
      if (omittableCandidates(clazz).nonEmpty) reasons += "omittable candidates"
      val paramAccessors =
        if (clazz.isTrait) clazz.info.decls.toList.filter(sym => sym.hasAllFlags(symtab.Flags.STABLE | symtab.Flags.PARAMACCESSOR))
        else clazz.constrParamAccessors
      if (paramAccessors.nonEmpty) reasons += "parameter copies"
      if (primaryCtor.hasAttachment[ConstructorNeedsFence.type]) reasons += "release fence"
      reasons.mkString("+")
    }

    /** Constant-typed vals are not memoized. */
    private def memoized(s: Symbol) = enteringErasure(!s.info.resultType.isInstanceOf[FoldableConstantType])

    private def lastChild(b: FlatBuf, i: Int): Int = { val e = i + b.size(i); var c = i + 1; var l = c; while (c < e) { l = c; c += b.size(c) }; l }

    /** Members other than constructors in their order, then the primary constructor, then the auxiliary ones. */
    def edit(): Unit = {
      val order = new Array[Int](m.count)
      var n = 0; var k = 0
      while (k < m.count) {
        val b = m.buf(k); val s = m.start(k)
        if (!(b.tag(s) == DEFDEF && sym(b, s).isConstructor)) { order(n) = k; n += 1 }
        k += 1
      }
      order(n) = primary; n += 1
      k = 0
      while (k < m.count) {
        val b = m.buf(k); val s = m.start(k)
        if (k != primary && b.tag(s) == DEFDEF && sym(b, s).isConstructor) { order(n) = k; n += 1 }
        k += 1
      }
      var same = true; k = 0
      while (k < n) { if (order(k) != k) same = false; k += 1 }
      if (!same) { m.permute(order); ctorStats.reordered += 1 }
    }
  }
}
