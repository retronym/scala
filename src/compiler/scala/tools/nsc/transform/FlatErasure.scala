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
 *
 * Beside it, a row typer (`RowTyper`) types the rows of each member in which erasure only retypes, and is compared
 * with the tree erasure row by row and in time. `ports/erasure.md` has the results: not enough to port erasure.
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
    var exportNs, treeNs, phaseNs, memberNs, classNs, doubleDefNs, bridgeNs, typeOnlyNs, needsNs, untouchedNs, mapNs, mapFastNs, rowClaimedNs, treeClaimedNs, rowUnclaimedNs = 0L
    var types: java.util.IdentityHashMap[Type, Type] = null
    def reset(): Unit = {
      counts.clear(); units = 0
      exportNs = 0; treeNs = 0; phaseNs = 0; memberNs = 0; classNs = 0; doubleDefNs = 0; bridgeNs = 0; typeOnlyNs = 0; needsNs = 0; untouchedNs = 0; mapNs = 0; mapFastNs = 0; rowClaimedNs = 0; treeClaimedNs = 0; rowUnclaimedNs = 0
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

  private final class Rec(var flags: Int, var adaptKind: String, var reshapeKind: String) { var tpe: Type = null }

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
      r.tpe = typedNode.tpe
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

  // ---- Typing rows as the tree erasure types their trees ----

  private object NotPlain extends scala.util.control.ControlThrowable

  /**
   * The erased types of a member's rows as `ErasureRetyper` would give their trees, for a member in which erasure only
   * retypes: `member` returns false, with the reason in `why`, at the first row that `preErase` would rewrite, that
   * would need an adaptation, or that this typer does not know. Rows that vanish (a type application `preErase`
   * drops, with its type arguments) get no type. Run `exitingErasure`.
   */
  private final class RowTyper {
    var b: FlatBuf = _
    var out: Array[Type] = _
    var why: String = null
    /** Rewrites of the tree that need no new rows: a dropped type application, a method's type parameters dropped. */
    var mechanical = 0
    private[this] var enclResult: Type = NoType
    private[this] val ptypes = cStats.types

    private def no(reason: String): Nothing = { why = reason; throw NotPlain }

    def member(buf: FlatBuf, s: Int, types: Array[Type]): Boolean = {
      b = buf; out = types; why = null; mechanical = 0; enclResult = NoType
      why = prescan(s)
      if (why ne null) return false
      try { ty(s, WildcardType, qualMode = false); true }
      catch { case NotPlain => false }
    }

    /** The first reason, from tags and symbols alone, that `ty` would refuse the member at row `s`, or null. */
    private def prescan(s: Int): String = {
      val e = s + b.size(s)
      var i = s
      while (i < e) {
        (b.tag(i): @annotation.switch) match {
          case CLASSDEF | TEMPLATE | MATCH | TRY | FUNCTION | OPAQUE | SUPER | APPLYDYNAMIC | CASEDEF | BIND | ALTERNATIVE | PACKAGEDEF | REF =>
            return "pre " + tagName(b.tag(i))
          case LITERAL => if (b.aux(i).asInstanceOf[Constant].tag == ClazzTag) return "pre class literal"
          case APPLY =>
            val sym = symOf(i)
            if ((sym eq NoSymbol) || (sym eq Any_asInstanceOf) || (sym eq Any_isInstanceOf) || (sym eq Object_asInstanceOf) || (sym eq Object_isInstanceOf) || (sym eq Object_synchronized)) return "pre Apply special"
            if ((sym.owner eq ArrayClass) || sym.isOnlyRefinementMember || sym.isMethodWithExtension || sym.isClassConstructor && sym.owner.isDerivedValueClass) return "pre Apply rewritten"
            if (((sym eq Any_##) || (sym eq Object_##) || primitiveGetClassMethods.contains(sym)) && b.size(i + 1) + 1 == b.size(i)) return "pre intercepted method"
          case DEFDEF =>
            val meth = symOf(i)
            if (meth.isClassConstructor && meth.isPrimaryConstructor) return "pre primary constructor"
            if (fields.symbolAnnotationsTargetFieldAndGetter(meth)) return "pre getter annotations"
          case SELECT =>
            val sym = symOf(i)
            if (sym ne NoSymbol) {
              val owner = sym.owner
              if ((owner eq AnyClass) || (owner eq AnyValClass) || (owner eq ArrayClass) || owner.isRefinementClass) return "pre Select rewritten"
            }
          case _ =>
        }
        i += 1
      }
      null
    }

    /** The erasure of a type tree's type, `enteringErasure`, from a per-run cache. */
    private def erasedTypeTree(tp: Type): Type = {
      val c = ptypes.get(tp)
      if (c ne null) c
      else { val r = enteringErasure(specialScalaErasure(tp)); ptypes.put(tp, r); r }
    }

    private def typeTree(i: Int): Type = {
      if (b.tag(i) != TYPETREE) no("type tree " + tagName(b.tag(i)))
      val t = erasedTypeTree(b.tpe(i).asInstanceOf[Type]); out(i) = t; t
    }

    private def isJvmAccessibleClass(cls: Symbol) = !cls.isJavaDefined || cls.isPublic && cls.enclosingRootClass == rootMirror.RootClass

    private def symOf(i: Int): Symbol = b.sym(i) match { case s: Symbol => s case _ => NoSymbol }

    /** The type of row `i` adapted to `pt`, or `no` if adapting would change it. */
    private def ty(i: Int, pt: Type, qualMode: Boolean): Type = {
      val tp = ty1(i, pt, qualMode)
      if ((tp ne null) && !((tp eq pt) || (pt eq WildcardType) || tp <:< pt)) no("adapt " + tagName(b.tag(i)))
      // A dropped type application leaves no row to type.
      out(i) = if (b.tag(i) == TYPEAPPLY) null else tp
      tp
    }

    private def ty1(i: Int, pt: Type, qualMode: Boolean): Type = {
      val tag = b.tag(i)
      (tag: @annotation.switch) match {
        case IDENT =>
          val sym = symOf(i)
          if ((sym eq NoSymbol) || (sym eq ArrayClass) || sym.isOverloaded) no("Ident symbol")
          val pre = if (sym.isTopLevel) sym.owner.thisType else NoPrefix
          pre.memberType(sym)
        case SELECT => select(i, pt, qualMode)
        case APPLY => apply(i, pt)
        case TYPEAPPLY =>
          // Dropped by `preErase` unless a type test, a cast, `synchronized` or a member of `Any`.
          val fun = i + 1
          val sym = symOf(fun)
          if ((sym eq NoSymbol) || (sym.owner eq AnyClass) || (sym eq Object_asInstanceOf) || (sym eq Object_isInstanceOf) || (sym eq Object_synchronized)) no("TypeApply kept")
          if (b.tag(fun) != SELECT && b.tag(fun) != IDENT) no("TypeApply of " + tagName(b.tag(fun)))
          mechanical += 1
          ty(fun, pt, qualMode)
        case LITERAL =>
          val c = b.aux(i).asInstanceOf[Constant]
          if (c.tag == ClazzTag) no("class literal")
          if (c.tag == UnitTag) UnitTpe else ConstantType(c)
        case THIS =>
          val clazz = symOf(i)
          if (clazz eq NoSymbol) no("This symbol")
          val ptSym = pt.typeSymbol
          if (ptSym.isAbstractType || ptSym.isRefinementClass) no("This pt")
          if (qualMode || pt.isStable) clazz.thisType else clazz.thisType.underlying
        case BLOCK =>
          val e = i + b.size(i)
          var c = i + 1
          var last = c
          while (c < e) { last = c; c += b.size(c) }
          c = i + 1
          while (c < last) { ty(c, WildcardType, qualMode = false); c += b.size(c) }
          // A block ending in a label is typed without an expected type, and adapted as a whole.
          val et = ty(last, if (b.tag(last) == LABELDEF) WildcardType else pt, qualMode = false)
          val d = et.deconst
          if (d ne et) no("Block constant")
          et
        case IF =>
          val cond = i + 1; val thenp = cond + b.size(cond); val elsep = thenp + b.size(thenp)
          ty(cond, BooleanTpe, qualMode = false)
          if (b.tag(elsep) == EMPTY) { ty(thenp, UnitTpe, qualMode = false); UnitTpe }
          else {
            val t1 = ty(thenp, pt, qualMode = false); val t2 = ty(elsep, pt, qualMode = false)
            if (analyzer.isFullyDefined(pt)) pt
            else {
              val d1 = t1.deconst
              if ((d1 eq t2.deconst) && (d1 eq t1)) d1 else no("If lub")
            }
          }
        case VALDEF =>
          val sym = symOf(i)
          val tpt = i + 1; val rhs = tpt + b.size(tpt)
          val tt = typeTree(tpt)
          if (tt.isInstanceOf[ConstantType] && b.tag(rhs) != LITERAL) no("ValDef constant")
          if (b.tag(rhs) != EMPTY) {
            if (sym.hasDefault) no("ValDef default")
            ty(rhs, tt, qualMode = false)
          }
          NoType
        case DEFDEF =>
          val meth = symOf(i)
          if (meth.isClassConstructor && meth.isPrimaryConstructor) no("primary constructor")
          if (meth.isOverloaded) no("DefDef overloaded")
          if (b.orig(i).asInstanceOf[DefDef].tparams.nonEmpty) mechanical += 1
          if (fields.symbolAnnotationsTargetFieldAndGetter(meth)) no("getter annotations")
          val tpt = i + 1
          val rt = enteringErasure(specialErasure(meth)(meth.tpe).resultType)
          out(tpt) = rt
          val e = i + b.size(i)
          var c = tpt + b.size(tpt)
          var rhs = c
          while (c < e) { rhs = c; c += b.size(c) }
          c = tpt + b.size(tpt)
          while (c < rhs) { ty(c, WildcardType, qualMode = false); c += b.size(c) }
          val saved = enclResult
          enclResult = rt
          try ty(rhs, if (meth.name == nme.CONSTRUCTOR && !meth.hasStaticFlag) WildcardType else rt, qualMode = false)
          finally enclResult = saved
          NoType
        case NEW => typeTree(i + 1)
        case TYPED =>
          val expr = i + 1; val tpt = expr + b.size(expr)
          val tt = typeTree(tpt)
          ty(expr, tt.deconst, qualMode = false)
          tt
        case ASSIGN =>
          val lhs = i + 1; val rhs = lhs + b.size(lhs)
          val lt = ty(lhs, WildcardType, qualMode = false)
          val v = symOf(lhs)
          if ((v eq NoSymbol) || treeInfo.mayBeVarGetter(v)) no("Assign setter")
          ty(rhs, lt, qualMode = false)
          UnitTpe
        case THROW => ty(i + 1, ThrowableTpe, qualMode = false); NothingTpe
        case RETURN =>
          if (enclResult eq NoType) no("Return outside method")
          ty(i + 1, enclResult, qualMode = false); NothingTpe
        case LABELDEF =>
          val sym = symOf(i)
          val restpe = sym.tpe.resultType
          val e = i + b.size(i)
          var c = i + 1; var rhs = c
          while (c < e) { rhs = c; c += b.size(c) }
          c = i + 1
          while (c < rhs) { val p = symOf(c); if (b.tag(c) != IDENT || (p eq NoSymbol)) no("label param"); out(c) = p.tpe; c += b.size(c) }
          ty(rhs, restpe, qualMode = false)
          restpe
        case ARRAYVALUE =>
          val et = i + 1
          if (b.tag(et) != TYPETREE) no("ArrayValue element type")
          val elemTp = enteringErasure(specialScalaErasure.applyInArray(b.tpe(et).asInstanceOf[Type]))
          out(et) = elemTp
          val e = i + b.size(i)
          var c = et + 1
          while (c < e) { ty(c, elemTp, qualMode = false); c += b.size(c) }
          arrayType(elemTp)
        case EMPTY => null
        case _ => no(tagName(tag))
      }
    }

    private def select(i: Int, pt: Type, qualMode: Boolean): Type = {
      val sym = symOf(i)
      val qual = i + 1
      if (sym eq NoSymbol) no("Select symbol")
      if (sym eq ArrayClass) no("Array")
      if (b.tag(qual) == SUPER) no("super")
      val owner = sym.owner
      if (owner.isRefinementClass) no("Select of refinement member")
      // `preErase` gives a selection of a Java member the class it is selected from where the owner is not accessible.
      if ((owner.isJavaDefined || sym.isJavaDefined) && (!isJvmAccessibleClass(owner) || sym.isProtected)) no("Select of Java member")
      if ((owner eq AnyClass) || (owner eq AnyValClass) || (owner eq ArrayClass)) no("Select of Any, AnyVal or Array member")
      if (sym.isOverloaded) no("Select overloaded")
      val qt = ty(qual, WildcardType, qualMode = true)
      if (b.sym(i + 1).isInstanceOf[Symbol] && symOf(qual).hasPackageFlag && owner.isPackageObjectClass) no("package object member")
      if (sym.name != nme.CONSTRUCTOR) {
        // `adaptQualifier` leaves the qualifier as it is.
        if (isPrimitiveValueClass(qt.typeSymbol) || isPrimitiveValueClass(owner) || qt.isInstanceOf[ErasedValueType]) no("qualifier boxing")
        if (qt.isInstanceOf[MethodType] && qt.params.isEmpty) no("qualifier applied")
        val qs = qt.typeSymbol
        if (!isJvmAccessibleClass(qs) || !qs.isSubClass(owner)) no("qualifier cast")
      }
      qt.memberType(sym)
    }

    private def apply(i: Int, pt: Type): Type = {
      val fun = i + 1
      val sym = symOf(i)
      if ((sym eq NoSymbol) || (sym eq Any_asInstanceOf) || (sym eq Any_isInstanceOf) || (sym eq Object_asInstanceOf) || (sym eq Object_isInstanceOf) || (sym eq Object_synchronized)) no("Apply special")
      if (sym.owner eq ArrayClass) no("array method")
      val e = i + b.size(i)
      val firstArg = fun + b.size(fun)
      if (firstArg == e && ((sym eq Any_##) || (sym eq Object_##) || primitiveGetClassMethods.contains(sym))) no("intercepted method")
      if (sym.isOnlyRefinementMember) no("structural call")
      if (sym.isMethodWithExtension) no("extension method")
      if (sym.isClassConstructor && sym.owner.isDerivedValueClass) no("value class constructor")
      if (b.tag(fun) == BLOCK) no("Apply of Block")
      if (sym.isMethod && sym.isStable && sym.hasFlag(scala.reflect.internal.Flags.MODULE)) no("stable module function")
      val ft = ty(fun, WildcardType, qualMode = false)
      ft match {
        case mt @ MethodType(params, _) =>
          var ps = params
          var c = firstArg
          while (c < e) {
            if (ps.isEmpty) no("Apply arity")
            val o = b.orig(c)
            if (o.isInstanceOf[Typed] && treeInfo.isWildcardStarArg(o.asInstanceOf[Tree])) no("Apply star")
            ty(c, ps.head.tpe, qualMode = false)
            ps = ps.tail; c += b.size(c)
          }
          if (!ps.isEmpty) no("Apply arity")
          mt.resultType
        case _ => no("Apply of " + ft.getClass.getSimpleName)
      }
    }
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
    // The row typer, before the tree erasure forces the infos it reads.
    val rowTypes = new Array[Type](buf.n)
    val claimed = new Array[Boolean](chunks.length)
    val rowNs = new Array[Long](chunks.length)
    def runRowTyper(): Unit = exitingErasure {
      val rt = new RowTyper
      var k = 0
      while (k < chunks.length) {
        val (mb, s) = chunks(k)
        val r0 = System.nanoTime
        val ok = rt.member(mb, s, rowTypes)
        rowNs(k) = System.nanoTime - r0
        claimed(k) = ok
        if (ok) { inc("rowTyper.claimed"); inc("rowTyper.claimedRows", mb.size(s).toLong); if (rt.mechanical > 0) inc("rowTyper.claimed.withMechanical") }
        else { inc("rowTyper.unclaimed"); inc("rowTyper.why." + rt.why) }
        k += 1
      }
    }
    if (!FlatErasure.rowsAfter) runRowTyper()
    val obs = new Census(roots, timeOnly)
    erasureObserver = obs
    val t2 = System.nanoTime
    try newTransformer(unit).transformUnit(unit) finally erasureObserver = null
    val t3 = System.nanoTime
    if (FlatErasure.rowsAfter) runRowTyper()
    treeNs += t3 - t2
    inc("rows", buf.n.toLong)
    var ms = 0L
    var k = 0
    while (k < chunks.length) {
      ms += obs.memberNs(k)
      if (claimed(k)) { rowClaimedNs += rowNs(k); treeClaimedNs += obs.memberNs(k) } else rowUnclaimedNs += rowNs(k)
      k += 1
    }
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
      if (claimed(k)) {
        if (adapted > 0 || reshaped > 0) { inc("rowTyper.falseClaim"); if (counts("rowTyper.falseClaim") <= 5) window.log(List(s"false claim: ${b.orig(s)}")) }
        r = s
        while (r < e) {
          val mine = rowTypes(r)
          b.orig(r) match {
            case t: Tree if mine ne null =>
              // The function of a dropped type application is typed in its place.
              val rc = obs.recs.get(if (r > s && b.tag(r - 1) == TYPEAPPLY) b.orig(r - 1) else t)
              val theirs = if (rc ne null) rc.tpe else t.tpe
              if (theirs eq mine) inc("rowTyper.eq")
              else if ((theirs ne null) && (theirs =:= mine)) inc("rowTyper.same")
              else {
                inc("rowTyper.mismatch"); inc("rowTyper.mismatch." + tagName(b.tag(r)))
                if (counts("rowTyper.mismatch") <= 20) window.log(List(s"mismatch ${tagName(b.tag(r))}: mine $mine, tree $theirs in $t"))
              }
            case _ => inc("rowTyper.untyped." + tagName(b.tag(r)))
          }
          r += 1
        }
      }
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
        s"(untouched ${ms(untouchedNs)}, type only ${ms(typeOnlyNs)}, needing more ${ms(needsNs)}), double definitions ${ms(doubleDefNs)}, bridges ${ms(bridgeNs)}; census type map ${ms(mapNs)}",
      s"row typer: claimed members ${ms(rowClaimedNs)} against ${ms(treeClaimedNs)} for their trees, unclaimed members ${ms(rowUnclaimedNs)} until the first refusal")
    counts.toList.sortBy(_._1).foreach { case (k, v) => lines += s"  $k\t$v" }
    window.log(lines.toList)
  }
}

object FlatErasure {
  private val census = System.getProperty("scalac.flat.erasure.census")
  /** Measurement only: the row typer runs after the tree erasure, which has forced the infos it reads. */
  private val rowsAfter = java.lang.Boolean.getBoolean("scalac.flat.erasure.rowsafter")
}
