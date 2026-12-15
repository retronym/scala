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

import scala.reflect.internal.Flags

/**
 * Measurement only (`-Yflat-window-pre`, system property `scalac.flat.windowpre`): a second window, in front of erasure,
 * over uncurry, fields, tailcalls and explicitouter, exported by uncurry (`FlatUnCurry`), or at the start of fields under
 * `-Yflat-window-pre-from:fields`, and imported once at the end of the window. Specialize sits between tailcalls and explicitouter; under `-no-specialization` it reads and writes no tree
 * and the window spans it, otherwise the window ends after tailcalls and explicitouter is the tree phase.
 */
abstract class FlatWindowPre extends FlatWindow with FlatFused {
  import global._

  override def phaseNames: List[String] = {
    val ps = if (settings.nospecialization.value) FlatWindowPre.phases else FlatWindowPre.phases.filter(_ != "explicitouter")
    if (fromUncurry) ps else ps.tail
  }
  /** Whether the window starts at uncurry, which then writes the export: unless `-Yflat-window-pre-from:fields` or the system property `scalac.flat.windowpre.from=fields`. */
  def fromUncurry: Boolean = settings.YflatWindowPreFrom.value != "fields" && FlatWindowPre.fromProp != "fields"

  override def six = false
  override def seven = false
  override def on: Boolean = settings.YflatWindowPre.value || FlatWindowPre.sysprop
  override def fusedRequested: Boolean = on && !(settings.YflatPhaseMajor.value || FlatFused.phaseMajorProp)
  /**
   * Explicitouter makes private members accessed from elsewhere public by expanding their names, and fields in another
   * unit clones a trait's module var from its object's name, so explicitouter only follows fields once every unit is
   * through fields. Fields' info transform, run for a trait from another unit's fields, expands the names of the
   * trait's private members, and uncurry names a lifted lambda after its enclosing method, so every unit is through
   * uncurry before the first is through fields.
   */
  override protected def fusedNames: List[String] = phaseNames.filter(n => n != "explicitouter" && n != "uncurry")

  override protected def passesOver(ph: scala.tools.nsc.Phase): Boolean = ph.name == "specialize" && settings.nospecialization.value

  /**
   * For `-Yflat-check`: the flags in `mask` and the owners of the symbols recorded so far, as each was when first
   * recorded, so the tree phase can run after the flat pass from the state the flat pass started in, and the two
   * results be compared. `mask` holds the flags the tree phase writes; info transforms, which the flat pass may run in
   * another order, write others.
   */
  final class SymStates(mask: Long) {
    private[this] val initial = new java.util.IdentityHashMap[Symbol, (Long, Symbol)]
    def record(sym: Symbol): Unit = if ((sym ne null) && (sym ne NoSymbol) && !initial.containsKey(sym)) initial.put(sym, (sym.rawflags & mask, sym.owner))
    /** Records `sym` as it is now, even if it was recorded before: a symbol an info transform has just written to. */
    def recordNow(sym: Symbol): Unit = initial.put(sym, (sym.rawflags & mask, sym.owner))
    def recordRows(b: FlatBuf): Unit = { var i = 0; while (i < b.n) { b.sym(i) match { case s: Symbol => record(s) case _ => }; i += 1 } }
    def current(): Map[Symbol, (Long, Symbol)] = { val m = Map.newBuilder[Symbol, (Long, Symbol)]; initial.forEach((s, _) => m += ((s, (s.rawflags & mask, s.owner)))); m.result() }
    private def set(s: Symbol, st: (Long, Symbol)): Unit = { s.rawflags = (s.rawflags & ~mask) | st._1; if (s.owner ne st._2) s.owner = st._2 }
    def restoreInitial(): Unit = initial.forEach((s, st) => set(s, st))
    def restore(states: Map[Symbol, (Long, Symbol)]): Unit = states.foreach { case (s, st) => set(s, st) }
    /** The first symbol whose flags or owner differ between `a` and `b`, owners created in the phase matched by `diff`, or null. */
    def compare(a: Map[Symbol, (Long, Symbol)], b: Map[Symbol, (Long, Symbol)], diff: NewSymbolDiff): String =
      a.collectFirst {
        case (s, (f1, o1)) if b.get(s).exists { case (f2, o2) => f1 != f2 || !diff.sameSym(o1, o2) } =>
          val (f2, o2) = b(s)
          s"$s: flags ${Flags.flagsToString(f1)} owner $o1 after the flat pass, flags ${Flags.flagsToString(f2)} owner $o2 after the tree phase"
      }.orNull
  }

  /** As `FlatTrees.diff`, but a symbol created in the phase matches the one in the same place by name, flags, owner, info and position. */
  final class NewSymbolDiff(firstId: Int) {
    private[this] val map = scala.collection.mutable.HashMap.empty[Symbol, Symbol]
    private def isNew(s: Symbol) = s != null && s != NoSymbol && s.id >= firstId
    def sameSym(x: Symbol, y: Symbol): Boolean = (x eq y) || sameOverloaded(x, y) || isNew(x) && isNew(y) && (map.get(x) match {
      case Some(z) => z eq y
      case None =>
        map(x) = y
        x.name == y.name && x.flags == y.flags && sameSym(x.owner, y.owner) && sameType(x.info, y.info) && x.pos == y.pos
    })
    /** Explicitouter defines an outer field that overloads its parent's with the overloaded symbol and type, made afresh by each lookup. */
    private def sameOverloaded(x: Symbol, y: Symbol) = x != null && y != null && x.isOverloaded && y.isOverloaded && x.alternatives == y.alternatives
    def sameType(x: Type, y: Type): Boolean = (x eq y) || x != null && y != null && ((x, y) match {
      case (OverloadedType(p1, a1), OverloadedType(p2, a2)) => p1 =:= p2 && a1 == a2
      // A polymorphic overloaded type, as a type map gives it afresh with new type parameters, which its prefix's type arguments name.
      case (PolyType(ps1, OverloadedType(p1, a1)), PolyType(ps2, OverloadedType(p2, a2))) =>
        ps1.length == ps2.length && a1 == a2 && p1.toString == p2.toString
      case _ => (x =:= y) || mentionsNew(x) && mentionsNew(y) && x.toString == y.toString
    })
    private def mentionsNew(t: Type) = t.exists(p => isNew(p.typeSymbolDirect) || isNew(p.termSymbol))
    def diff(a: Tree, b: Tree): String =
      if (a eq b) null
      else if (a.getClass ne b.getClass) s"${a.shortClass} vs ${b.shortClass}: $a vs $b"
      // A type tree's symbol is its type's: a refinement mapped by a type map twice has two refinement classes.
      else if (!sameSym(a.symbol, b.symbol) && !(a.isInstanceOf[TypeTree] && sameType(a.tpe, b.tpe))) s"symbol of ${a.shortClass}: ${a.symbol} vs ${b.symbol} in $a"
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

  override def report(): String = {
    import stats._
    def ms(ns: Long) = f"${ns / 1e6}%.1f ms"
    s"flat window pre: $orderReport; $endToEnd units end to end, $exports exports ($exportRows rows written, $capacityRows rows allocated for exports, $storeRows rows in stores at import), $imports imports, " +
      s"$adopted chunks imported for a later phase ($adoptedRows rows), $restores units restored and $released imported for a tree phase, $dropped left the window early; " +
      s"export ${ms(exportNs)}, import ${ms(importNs)}, chunk imports ${ms(adoptNs)}, snapshots ${ms(snapshotNs)}"
  }
}

object FlatWindowPre {
  private val phases = List("uncurry", "fields", "tailcalls", "explicitouter")
  private def fromProp = System.getProperty("scalac.flat.windowpre.from", "")
  private val sysprop = java.lang.Boolean.getBoolean("scalac.flat.windowpre")
}
