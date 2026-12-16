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
 * Measurement only: what erasure does to the rows of its input. Under the system property `scalac.flat.erasure.census`
 * the tree phase runs as usual, and beside it each unit is exported at erasure's start and every row classified by what
 * erasure does to its tree: a new type only, an adaptation wrapped around it (box, unbox, cast), or a structural rewrite
 * by `preErase`; with the class-level work (bridges, the double-definition check) and the types erasure would have to
 * map. With the value `time` only the time of each member's typing is recorded, without the per-row records.
 */
trait FlatErasure { self: Erasure =>
  import global._
  import definitions._

  /** Measurement only: told what the tree erasure does to each tree it types, while set. */
  private[transform] var erasureObserver: ErasureObserver = null

  abstract class ErasureObserver {
    def start(tree: Tree): Unit
    def typed(orig: Tree, preTpe: Type, entered: Tree, typedNode: Tree, res: Tree, pt: Type): Unit
    def qualifierAdapted(sel: Select, qual: Tree, adapted: Tree): Unit
    def classLevel(clazz: Symbol, doubleDefNs: Long, bridgeNs: Long, bridges: Int): Unit
  }

  private[transform] def flatErasureCensus: Boolean = FlatErasure.census != null

  private[this] lazy val window: global.flatWindow.type = global.flatWindow

  // ---- Census statistics ----

  private object cStats {
    val counts = mutable.LinkedHashMap.empty[String, Long].withDefaultValue(0L)
    def inc(k: String, n: Long = 1L): Unit = counts(k) += n
    var units = 0
    var exportNs, treeNs, phaseNs, memberNs, classNs, doubleDefNs, bridgeNs, typeOnlyNs, needsNs, untouchedNs, mapNs, mapFastNs = 0L
    var types: java.util.IdentityHashMap[Type, Type] = null
    def reset(): Unit = {
      counts.clear(); units = 0
      exportNs = 0; treeNs = 0; phaseNs = 0; memberNs = 0; classNs = 0; doubleDefNs = 0; bridgeNs = 0; typeOnlyNs = 0; needsNs = 0; untouchedNs = 0; mapNs = 0; mapFastNs = 0
      types = new java.util.IdentityHashMap[Type, Type](1 << 16)
    }
  }

  class CensusPhase(prev: scala.tools.nsc.Phase) extends InfoPhase(prev) {
    override def run(): Unit = {
      cStats.reset()
      super.run()
      report()
      cStats.types = null
    }
    override def apply(unit: CompilationUnit): Unit = {
      val t0 = System.nanoTime
      censusApply(unit)
      cStats.phaseNs += System.nanoTime - t0
    }
  }

  // Record flags of an original tree.
  private final val ADAPTED = 1
  private final val RESHAPED = 2      // a rewrite that needs scalac's code or new rows
  private final val MECHANICAL = 4    // a rewrite of a row in place: a symbol, a constant, a type application dropped
  private final val SAMETYPE = 8      // the erased type is =:= the type before erasure
  private final val SAMEOBJ = 16      // ... and the same object
  private final val MAPPED = 32       // the erased type is =:= the erasure map of the type before
  private final val SYMPRED = 64      // ... or the symbol-based prediction
  private final val FASTPATH = 128    // the type before is a plain class reference the map leaves as it is

  private final class Rec(var flags: Int, var adaptKind: String, var reshapeKind: String)

  private final class Census(memberRoots: java.util.IdentityHashMap[Tree, Integer], val timeOnly: Boolean) extends ErasureObserver {
    val recs = new java.util.IdentityHashMap[Tree, Rec](1 << 14)
    val memberNs = new Array[Long](memberRoots.size)
    private[this] var stack = new Array[Long](64)
    private[this] var depth = 0
    def start(tree: Tree): Unit = {
      val k = memberRoots.get(tree)
      if (k ne null) { if (depth == stack.length) stack = java.util.Arrays.copyOf(stack, depth * 2); stack(depth) = System.nanoTime; depth += 1 }
    }
    private def rec(t: Tree): Rec = { var r = recs.get(t); if (r eq null) { r = new Rec(0, null, null); recs.put(t, r) }; r }

    def typed(orig: Tree, preTpe: Type, entered: Tree, typedNode: Tree, res: Tree, pt: Type): Unit = {
      val k = memberRoots.get(orig)
      if (k ne null) { depth -= 1; memberNs(k.intValue) += System.nanoTime - stack(depth) }
      if (timeOnly || (preTpe eq null)) return
      val r = rec(orig)
      if (res ne typedNode) { r.flags |= ADAPTED; r.adaptKind = adaptKind(res, typedNode) }
      val rk = reshapeKind(orig, entered, typedNode)
      if (rk ne null) {
        if (isMechanical(rk)) r.flags |= MECHANICAL else r.flags |= RESHAPED
        r.reshapeKind = rk
      }
      val tp = typedNode.tpe
      if (tp ne null) {
        if (tp eq preTpe) r.flags |= SAMEOBJ | SAMETYPE
        else if (tp =:= preTpe) r.flags |= SAMETYPE
        val t0 = System.nanoTime
        val m = mapType(preTpe)
        cStats.mapNs += System.nanoTime - t0
        if ((m eq tp) || (m ne null) && m =:= tp) r.flags |= MAPPED
        val sp = symPrediction(orig, typedNode)
        if ((sp ne null) && ((sp eq tp) || sp =:= tp)) r.flags |= SYMPRED
        if (fast(preTpe)) r.flags |= FASTPATH
      }
    }

    def qualifierAdapted(sel: Select, qual: Tree, adapted: Tree): Unit = if (!timeOnly) {
      // `qual` is the typed qualifier: find the original it was typed from, the first original under `sel` with no record yet of adaptation.
      val orig = sel.qualifier
      val r = rec(orig)
      r.flags |= ADAPTED
      r.adaptKind = "qualifier " + adaptKind(adapted, qual)
    }

    def classLevel(clazz: Symbol, doubleDefNs: Long, bridgeNs: Long, bridges: Int): Unit = {
      cStats.doubleDefNs += doubleDefNs; cStats.bridgeNs += bridgeNs
      cStats.inc("class.checked")
      if (bridges > 0) { cStats.inc("class.withBridges"); cStats.inc("bridges", bridges.toLong) }
    }
  }

  /** The adaptation that turned `typed` into `res`, by the outermost wrapper. */
  private def adaptKind(res: Tree, typed: Tree): String = {
    def kind(t: Tree): String = t match {
      case _: LabelDef => "label pushed"
      case Apply(TypeApply(sel: Select, _), Nil) if sel.symbol == Object_asInstanceOf =>
        val from = sel.qualifier.tpe
        val f = if (from eq null) "?" else from.typeSymbol match {
          case ObjectClass => "Object"
          case ArrayClass => "array"
          case _ => "class"
        }
        "cast from " + f
      case Apply(fn, List(_)) if currentRun.runDefinitions.isBox(fn.symbol) => "box primitive"
      case Apply(fn, List(_)) if currentRun.runDefinitions.isUnbox(fn.symbol) => "unbox primitive"
      case r: RefTree if r.symbol == BoxedUnit_UNIT => "box unit"
      case Block(_, r: RefTree) if r.symbol == BoxedUnit_UNIT => "box unit"
      case Literal(Constant(())) => "unbox unit"
      case Block(_, Literal(Constant(()))) => "unbox unit"
      case Apply(Select(New(_), nme.CONSTRUCTOR), _) => "box value class"
      case Apply(Select(_, _), Nil) if t.symbol != null && t.symbol.isParamAccessor => "unbox value class"
      case Apply(q, Nil) if q eq typed => "apply ()"
      case _: If => "unboxing cast with null test"
      case _ => "other " + t.shortClass
    }
    kind(res)
  }

  /** What `preErase` did to `orig`, if more than retyping: null for a node it leaves, or a description. */
  private def reshapeKind(orig: Tree, entered: Tree, typedNode: Tree): String = {
    if (entered.getClass ne orig.getClass) return s"${orig.shortClass} to ${entered.shortClass}"
    (orig, entered) match {
      case (o: Match, e: Match) if e.selector.isInstanceOf[Typed] && !o.selector.isInstanceOf[Typed] => "Match selector typed"
      case (o: DefDef, _) if o.tparams.nonEmpty => "DefDef type parameters dropped"
      case (o: ClassDef, _) if o.tparams.nonEmpty => "ClassDef type parameters dropped"
      case (Literal(c1), Literal(c2)) if c1 != c2 => "Literal class constant"
      case (o: Apply, e: Apply) if (o ne e) && (o.fun ne e.fun) => "Apply rewritten"
      case _ =>
        (orig, typedNode) match {
          case (o: Select, t: Select) if (o.symbol ne t.symbol) => "Select symbol redirected"
          case (o: Ident, t: Ident) if (o.symbol ne t.symbol) => "Ident symbol redirected"
          case _ => null
        }
    }
  }

  /** Whether a rewrite of this kind is made on the rows in place: a symbol or constant written, a type application dropped by a reference row, a shell. */
  private def isMechanical(kind: String): Boolean = kind match {
    case "TypeApply to Select" | "TypeApply to Ident" | "DefDef type parameters dropped" | "ClassDef type parameters dropped" |
         "Literal class constant" | "Select symbol redirected" | "Ident symbol redirected" => true
    case _ => false
  }

  /** The erasure of `tp` as the tree erasure would type a tree of that type, from a per-run identity cache. */
  private def mapType(tp: Type): Type = {
    if (tp eq null) return null
    val c = cStats.types.get(tp)
    if (c ne null) { cStats.inc("type.hit"); return c }
    cStats.inc("type.miss")
    val r = enteringErasure(specialScalaErasure(tp))
    cStats.types.put(tp, r)
    r
  }

  /** A plain reference to a class that erasure leaves as it is: no arguments, a `this` or no prefix, or again such a reference, not a value class, `Any`, `AnyVal`, `Unit` or an array. */
  private def fast(tp: Type): Boolean = tp match {
    case tr: TypeRef =>
      val s = tr.sym
      tr.args.isEmpty && s.isClass && !s.isRefinementClass && !s.isDerivedValueClass && (s ne AnyClass) && (s ne AnyValClass) && (s ne SingletonClass) && (s ne UnitClass) && (s ne ArrayClass) &&
        (tr.pre match {
          case p: TypeRef => fast(p)
          case p => p.isInstanceOf[ThisType] || (p eq NoPrefix)
        })
    case _ => false
  }

  /** The erased type of `typed` from symbols: a reference's symbol's erased info, an application's function's result type. */
  private def symPrediction(orig: Tree, typed: Tree): Type = typed match {
    case _: Ident | _: Select if (typed.symbol ne null) && typed.symbol.isTerm && !typed.symbol.isOverloaded => exitingErasure(typed.symbol.info)
    case Apply(fun, _) if (fun.tpe ne null) => fun.tpe.resultType
    case _ => null
  }

  // ---- The census ----

  private def censusApply(unit: CompilationUnit): Unit = {
    import cStats._
    units += 1
    val timeOnly = FlatErasure.census == "time"
    val chars = unit.source.content.length
    val buf = new FlatBuf(math.max(256, (chars * 0.07).toInt))
    val t0 = System.nanoTime
    try window.trees.exportTree(unit.body, buf)
    catch { case u: Unsupported => inc("unit.unsupported " + u.reason); newTransformer(unit).transformUnit(unit); return }
    val t1 = System.nanoTime
    exportNs += t1 - t0
    // Member roots, by index, and each row's member.
    val roots = new java.util.IdentityHashMap[Tree, Integer]
    val chunks = mutable.ArrayBuffer.empty[(FlatBuf, Int)]
    def walk(b: FlatBuf, i: Int): Unit = {
      val m = Members.of(b, i)
      var k = 0
      while (k < m.count) {
        val mb = m.buf(k); val s = m.start(k)
        if (Driver.isStructural(mb, s)) walk(mb, s)
        else mb.orig(s) match {
          case t: Tree if !t.isEmpty && !roots.containsKey(t) => roots.put(t, chunks.length); chunks += ((mb, s))
          case _ =>
        }
        k += 1
      }
    }
    walk(buf, 0)
    val obs = new Census(roots, timeOnly)
    erasureObserver = obs
    val t2 = System.nanoTime
    try newTransformer(unit).transformUnit(unit) finally erasureObserver = null
    val t3 = System.nanoTime
    treeNs += t3 - t2
    inc("rows", buf.n.toLong)
    var ms = 0L
    var k = 0
    while (k < chunks.length) { ms += obs.memberNs(k); k += 1 }
    memberNs += ms
    if (timeOnly) {
      k = 0
      while (k < chunks.length) { inc("members"); k += 1 }
      return
    }
    // Rows.
    k = 0
    while (k < chunks.length) {
      val (b, s) = chunks(k)
      val e = s + b.size(s)
      var adapted, reshaped, mechanical, changedType = 0
      var r = s
      while (r < e) {
        val tag = b.tag(r)
        b.orig(r) match {
          case t: Tree =>
            val rc = obs.recs.get(t)
            if (rc eq null) inc("row.unobserved." + tagName(tag))
            else {
              inc("row.observed")
              val f = rc.flags
              if ((f & ADAPTED) != 0) { adapted += 1; inc("adapt." + rc.adaptKind); inc("adaptAt." + tagName(tag)) }
              if ((f & RESHAPED) != 0) { reshaped += 1; inc("reshape." + rc.reshapeKind) }
              if ((f & MECHANICAL) != 0) { mechanical += 1; inc("mechanical." + rc.reshapeKind) }
              if ((f & SAMETYPE) == 0) changedType += 1
              if ((f & (ADAPTED | RESHAPED)) == 0) {
                inc("plain")
                if ((f & SAMEOBJ) != 0) inc("plain.sameObject")
                else if ((f & SAMETYPE) != 0) inc("plain.sameType")
                if ((f & MAPPED) != 0) inc("plain.mapped")
                if ((f & SYMPRED) != 0) inc("plain.symPredicted")
                if ((f & (MAPPED | SYMPRED | SAMETYPE)) == 0) { inc("plain.unpredicted"); inc("plain.unpredicted." + tagName(tag)) }
                if ((f & FASTPATH) != 0) { inc("plain.fastPath"); if ((f & SAMETYPE) == 0) inc("plain.fastPath.butChanged") }
              }
            }
          case _ => inc("row.noTree")
        }
        r += 1
      }
      val rows = (e - s).toLong
      inc("members"); inc("memberRows", rows)
      val ns = obs.memberNs(k)
      if (adapted == 0 && reshaped == 0) {
        if (mechanical == 0 && changedType == 0) { inc("member.untouched"); inc("memberRows.untouched", rows); untouchedNs += ns }
        else { inc("member.typeOnly"); inc("memberRows.typeOnly", rows); typeOnlyNs += ns; if (mechanical > 0) inc("member.typeOnly.withMechanical") }
      } else { inc("member.needs"); inc("memberRows.needs", rows); needsNs += ns }
      // Rows a subtree redo would cover: under an adapted or reshaped original tree, nested roots counted once.
      var covered = 0L; var coveredA = 0L
      r = s
      while (r < e) {
        val rc = b.orig(r) match { case t: Tree => obs.recs.get(t) case _ => null }
        if ((rc ne null) && (rc.flags & (ADAPTED | RESHAPED)) != 0) {
          covered += b.size(r)
          if ((rc.flags & RESHAPED) == 0 && b.size(r) == 1) coveredA += 1
          r += b.size(r)
        } else r += 1
      }
      inc("subtree.coveredRows", covered); inc("subtree.adaptedLeaves", coveredA)
      k += 1
    }
  }

  private def tagName(t: Byte): String = t match {
    case PACKAGEDEF => "PackageDef" case CLASSDEF => "ClassDef" case TEMPLATE => "Template" case DEFDEF => "DefDef" case VALDEF => "ValDef"
    case BLOCK => "Block" case APPLY => "Apply" case TYPEAPPLY => "TypeApply" case SELECT => "Select" case IDENT => "Ident" case THIS => "This"
    case SUPER => "Super" case LITERAL => "Literal" case NEW => "New" case TYPED => "Typed" case ASSIGN => "Assign" case IF => "If"
    case MATCH => "Match" case CASEDEF => "CaseDef" case TRY => "Try" case THROW => "Throw" case RETURN => "Return" case LABELDEF => "LabelDef"
    case ARRAYVALUE => "ArrayValue" case FUNCTION => "Function" case APPLYDYNAMIC => "ApplyDynamic" case ALTERNATIVE => "Alternative"
    case BIND => "Bind" case TYPETREE => "TypeTree" case OPAQUE => "Opaque" case EMPTY => "Empty" case _ => "tag" + t
  }

  private def report(): Unit = {
    import cStats._
    def ms(ns: Long) = f"${ns / 1e6}%.1f ms"
    val lines = mutable.ListBuffer(
      s"erasure census: $units units; phase ${ms(phaseNs)}, export ${ms(exportNs)}, tree erasure ${ms(treeNs)}, of which members ${ms(memberNs)} " +
        s"(untouched ${ms(untouchedNs)}, type only ${ms(typeOnlyNs)}, needing more ${ms(needsNs)}), double definitions ${ms(doubleDefNs)}, bridges ${ms(bridgeNs)}; census type map ${ms(mapNs)}")
    counts.toList.sortBy(_._1).foreach { case (k, v) => lines += s"  $k\t$v" }
    window.log(lines.toList)
  }
}

object FlatErasure {
  private val census = System.getProperty("scalac.flat.erasure.census")
}
