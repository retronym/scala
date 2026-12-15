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
trait FlatLambdaLift { self: LambdaLift =>
  import global._

  private object flatTrees extends FlatTrees { val global: self.global.type = self.global }

  private[this] val in = new FlatBuf(1 << 14)

  private object llStats {
    var flatUnits, mixedUnits, fallbackUnits, flatClassCount, untouchedClasses, treeClasses, mismatches, retypeBugs = 0
    var flatRows, treeRows = 0L
    var analysisNs, exportNs, passNs, fallbackNs, importNs, treeNs, phaseNs = 0L
    val classReasons = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    val unitReasons = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    def reset(): Unit = {
      flatUnits = 0; mixedUnits = 0; fallbackUnits = 0; flatClassCount = 0; untouchedClasses = 0; treeClasses = 0; mismatches = 0; retypeBugs = 0
      flatRows = 0; treeRows = 0
      analysisNs = 0; exportNs = 0; passNs = 0; fallbackNs = 0; importNs = 0; treeNs = 0; phaseNs = 0
      classReasons.clear(); unitReasons.clear()
    }
  }

  private val verifyRetype = java.lang.Boolean.getBoolean("scalac.flat.ll.verify")

  class FlatPhase(prev: scala.tools.nsc.Phase) extends InfoPhase(prev) {
    override def apply(unit: CompilationUnit): Unit = {
      val t0 = System.nanoTime
      flatApply(unit)
      llStats.phaseNs += System.nanoTime - t0
    }
    override def run(): Unit = {
      llStats.reset()
      super.run()
      import llStats._
      def ms(ns: Long) = f"${ns / 1e6}%.1f ms"
      reporter.echo(s"lambdalift phase ${ms(phaseNs)}")
      reporter.echo(s"flat lambdalift: classes $flatClassCount flat ($untouchedClasses untouched), $treeClasses tree; units $flatUnits all flat, $mixedUnits mixed, $fallbackUnits all tree; rows $flatRows in flat classes, $treeRows in tree classes; " +
        s"analysis ${ms(analysisNs)}, export ${ms(exportNs)}, flat pass ${ms(passNs)}, import ${ms(importNs)}, tree rewrite of fallback classes ${ms(fallbackNs)}" +
        (if (verifyRetype) s"; $retypeBugs untouched classes with a type lambdalift changes" else "") +
        (if (settings.YflatCheck.value) s"; tree rewrite of whole units for the check ${ms(treeNs)}; $mismatches mismatches" else ""))
      classReasons.toList.sortBy(-_._2).foreach { case (r, n) => reporter.echo(s"  class fallback: $n x $r") }
      unitReasons.toList.sortBy(-_._2).foreach { case (r, n) => reporter.echo(s"  unit fallback: $n x $r") }
    }
  }

  private def flatApply(unit: CompilationUnit): Unit = {
    import llStats._
    val lifter = new LambdaLifter(unit)
    val t0 = System.nanoTime
    lifter.computeFreeVars()
    val t1 = System.nanoTime
    analysisNs += t1 - t0
    in.clear()
    try {
      flatTrees.exportTree(unit.body, in)
      if (!Driver.isStructural(in, 0) || in.tag(0) != PACKAGEDEF) throw new Unsupported("unit is not a package")
    } catch {
      case u: Unsupported =>
        fallbackUnits += 1; unitReasons(u.reason) += 1
        val t = System.nanoTime
        unit.body = lifter.rewrite(unit.body)
        lifter.checkLiftedDefsEmpty()
        fallbackNs += System.nanoTime - t
        return
    }
    val t2 = System.nanoTime
    exportNs += t2 - t1

    val pass = new UnitPass(lifter)
    pass.pkg(in, 0, Nil)
    val t3 = System.nanoTime
    passNs += t3 - t2

    val check = settings.YflatCheck.value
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

    // The tree rewrite consumes the lifted-definition buffer of each class it reaches; the flat classes' are empty.
    if (!check) lifter.liftedDefs --= pass.flatClassSyms
    val result = pass.importPackage(in, 0)
    importNs += System.nanoTime - t5
    lifter.checkLiftedDefsEmpty()

    if (pass.fallbacks.isEmpty) flatUnits += 1
    else if (pass.flatCount == 0) fallbackUnits += 1
    else mixedUnits += 1

    if (check) {
      val d = flatTrees.diff(result, expected)
      if (d != null) { mismatches += 1; reporter.echo(s"flat lambdalift mismatch in ${unit.source}: $d") }
    }
    unit.body = result
  }

  /** A top-level class that takes scalac's rewrite: its tree, the packages around it, and its row in `in`. */
  private final class Fallback(val cd: ClassDef, val pkgs: List[Tree], val row: Int)

  private final class UnitPass(lifter: LambdaLifter) {
    val fallbacks = mutable.ArrayBuffer.empty[Fallback]
    /** Rows of top-level classes in `in` whose trees are not imported from rows. */
    val topReplaced = mutable.HashMap.empty[Int, Tree]
    var flatCount = 0
    /** The classes in the flat top-level classes. */
    val flatClassSyms = mutable.ArrayBuffer.empty[Symbol]

    private def sym(b: FlatBuf, i: Int): Symbol = b.sym(i).asInstanceOf[Symbol]

    def pkg(b: FlatBuf, i: Int, pkgs: List[Tree]): Unit = {
      val pd = b.orig(i).asInstanceOf[PackageDef]
      val ps = pkgs :+ pd
      val end = i + b.size(i)
      var c = i + 1 + b.size(i + 1)
      while (c < end) {
        if (b.tag(c) == PACKAGEDEF) pkg(b, c, ps)
        else if (b.tag(c) == CLASSDEF) topLevel(b, c, ps)
        c += b.size(c)
      }
    }

    private def topLevel(b: FlatBuf, i: Int, pkgs: List[Tree]): Unit = {
      val reasons = classify(b, i, i + b.size(i))
      if (reasons.isEmpty) {
        llStats.flatClassCount += 1; llStats.untouchedClasses += 1; flatCount += 1
        llStats.flatRows += b.size(i)
        var c = i; val e = i + b.size(i)
        while (c < e) { if (b.tag(c) == CLASSDEF) flatClassSyms += sym(b, c); c += 1 }
      } else {
        llStats.treeClasses += 1; llStats.classReasons(reasons) += 1
        llStats.treeRows += b.size(i)
        fallbacks += new Fallback(b.orig(i).asInstanceOf[ClassDef], pkgs, i)
      }
    }

    /** What in rows `[from, to)` the flat rewrite does not handle, joined by `+`; empty if none. */
    private def classify(b: FlatBuf, from: Int, to: Int): String = {
      var localMethod, localClass, methodIdent, freeVar, holders, emptyBody, castAssign = false
      var i = from
      while (i < to) {
        (b.tag(i): @annotation.switch) match {
          case DEFDEF =>
            val s = sym(b, i)
            if (s.isLocalToBlock) localMethod = true
            val rhs = lastChild(b, i)
            if (b.tag(rhs) == BLOCK && b.size(rhs) == 1 + b.size(rhs + 1) && !s.isConstructor) emptyBody = true
          case CLASSDEF =>
            if (sym(b, i).isLocalToBlock) localClass = true
          case IDENT =>
            val s = sym(b, i)
            if ((s ne null) && s != NoSymbol && s.isTerm && !s.isLabel) {
              if (s.isMethod) methodIdent = true
              else if (s.isLocalToBlock && isFree(s)) freeVar = true
            }
          case BLOCK =>
            val l = lastChild(b, i)
            var c = i + 1
            while (c < l) {
              if (b.tag(c) == VALDEF) { val s = sym(b, c); if (s.isLazy || s.isModuleVar) holders = true }
              c += b.size(c)
            }
          case ASSIGN =>
            val lhs = i + 1
            if (b.tag(lhs) == APPLY && b.tag(lhs + 1) == TYPEAPPLY && b.tag(lhs + 2) == SELECT) castAssign = true
          case _ =>
        }
        i += 1
      }
      val sb = new StringBuilder
      def add(c: Boolean, r: String) = if (c) { if (sb.nonEmpty) sb += '+'; sb ++= r }
      add(localClass, "local class"); add(localMethod, "local method"); add(freeVar, "free variable")
      add(methodIdent, "method Ident"); add(holders, "lazy or module holder"); add(emptyBody, "Block(Nil, _) body")
      add(castAssign, "assignment to a cast")
      if (sb.isEmpty && verifyRetype && retypes(b, from, to)) { llStats.retypeBugs += 1; add(true, "retype") }
      sb.toString
    }

    private[this] lazy val allFree: collection.Set[Symbol] = {
      val s = mutable.HashSet.empty[Symbol]
      lifter.free.valuesIterator.foreach(s ++= _)
      s
    }
    private def isFree(s: Symbol) = allFree(s)

    /** Whether lambdalift's type map changes the type of any row in `[from, to)`. */
    private def retypes(b: FlatBuf, from: Int, to: Int): Boolean = afterOwnPhase {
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
          case None => if (b.tag(c) == PACKAGEDEF) importPackage(b, c) else flatTrees.importTree(b, c)
        })
        c += b.size(c)
      }
      copier.PackageDef(pd, pd.pid, stats.result())
    }
  }
}
