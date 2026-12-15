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
import scala.tools.nsc.Reporting.WarningCategory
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

  private[this] val ownIn = new FlatBuf(1 << 14)
  private[this] val ownStore = new FlatBuf(1 << 12)
  /** The unit's rows; under `-Yflat-window` its kept form's export. */
  private[this] var in = ownIn
  /** Chunks of the members the flat pass rebuilt, and placeholders for classes that take the tree phase. */
  private[this] var store = ownStore
  private[this] lazy val window: global.flatWindow.type = global.flatWindow

  private object ctorStats {
    var flatUnits, fallbackUnits, mixedUnits, flatClassCount, treeClassCount, mismatches, reordered, paramCopies, moved, fences, ownerChanges, rewrites, omitted = 0
    var flatRows = 0L
    var exportNs, passNs, fallbackNs, importNs, writesNs, readsNs, treeNs, phaseNs = 0L
    /** Classes that took the tree phase, by the parts of the phase they needed. */
    val classReasons = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    val unitReasons = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    def reset(): Unit = {
      flatUnits = 0; fallbackUnits = 0; mixedUnits = 0; flatClassCount = 0; treeClassCount = 0; mismatches = 0; reordered = 0; paramCopies = 0; moved = 0; fences = 0; ownerChanges = 0; rewrites = 0; omitted = 0
      flatRows = 0; exportNs = 0; passNs = 0; fallbackNs = 0; importNs = 0; writesNs = 0; readsNs = 0; treeNs = 0; phaseNs = 0
      classReasons.clear(); unitReasons.clear()
    }
  }

  /** `scala.runtime.Statics.releaseFence()`, typed once per run as the tree phase types it; imported as copies. */
  private[this] var releaseFence: Tree = null

  /** By class, during a run of the phase: whether it is a subclass of `DelayedInit`. */
  private[this] val delayedInitKnown, delayedInitValue = new java.util.BitSet

  /**
   * `c isSubClass DelayedInitClass`, from the parents of `c` and its base classes. `isSubClass` reads the base type
   * sequence, which is computed afresh at this phase for each class and is not valid after the next info transform.
   */
  private def isDelayedInitSubclass(c: Symbol): Boolean =
    (c eq DelayedInitClass) || {
      val id = c.id
      if (delayedInitKnown.get(id)) delayedInitValue.get(id)
      else {
        var r = false
        var ps = c.info.parents
        while (!r && !ps.isEmpty) { r = isDelayedInitSubclass(ps.head.typeSymbol); ps = ps.tail }
        delayedInitKnown.set(id)
        if (r) delayedInitValue.set(id)
        r
      }
    }

  class FlatConstructorsPhase(prev: scala.tools.nsc.Phase) extends Phase(prev) with FusedPhase {
    override def apply(unit: CompilationUnit): Unit = {
      val t0 = System.nanoTime
      if (flatOn && !settings.checkInit.value) flatApply(unit, this)
      else { if (window.on) window.release(unit); newTransformer(unit).transformUnit(unit) }
      ctorStats.phaseNs += System.nanoTime - t0
    }
    override def run(): Unit = window.runPhase(this)(super.run())
    def begin(): Unit = {
      ctorStats.reset()
      window.startPhase(phaseName)
      releaseFence = new TypeAssigner {}.typed(gen.mkMethodCall(RuntimeStaticsModule, nme.releaseFence, Nil), WildcardType)
      delayedInitKnown.clear(); delayedInitValue.clear()
    }
    def end(): Unit = {
      releaseFence = null
      delayedInitKnown.clear(); delayedInitValue.clear()
      import ctorStats._
      def ms(ns: Long) = f"${ns / 1e6}%.1f ms"
      val lines = mutable.ListBuffer(s"constructors phase ${ms(phaseNs)}")
      if (flatOn) {
        lines += (s"flat constructors: classes $flatClassCount flat, $treeClassCount tree ($reordered reordered, $paramCopies parameter copies, $moved trees moved, $fences fences, $ownerChanges owner changes, $rewrites references to parameters, $omitted accessors omitted); units $flatUnits all flat, $mixedUnits mixed, $fallbackUnits all tree ($flatRows rows exported); " +
          s"export ${ms(exportNs)}, flat pass ${ms(passNs)}, import with symbol-table writes ${ms(importNs)} (writes ${ms(writesNs)}), uninitialised-read check ${ms(readsNs)}, tree constructors of fallback classes ${ms(fallbackNs)}" +
          (if (checkOn) s"; tree constructors of whole units for the check ${ms(treeNs)}; $mismatches mismatches" else ""))
        classReasons.toList.sortBy(-_._2).foreach { case (r, n) => lines += s"  class fallback: $n x $r" }
        unitReasons.toList.sortBy(-_._2).foreach { case (r, n) => lines += s"  unit fallback: $n x $r" }
      }
      window.log(lines.toList)
    }
  }

  private def checkOn = window.checkOn
  private def flatOn = settings.YflatConstructors.value || window.on

  private def flatApply(unit: CompilationUnit, ph: scala.tools.nsc.Phase): Unit = {
    import ctorStats._
    val t0 = System.nanoTime
    var form: UnitForm = null
    try {
      if (window.on) {
        form = window.formOf(unit)
        in = form.buf; store = form.store
      } else {
        in = ownIn; store = ownStore
        in.n = 0; store.n = 0
        flatTrees.exportTree(unit.body, in)
        if (!Driver.isStructural(in, 0) || in.tag(0) != PACKAGEDEF) throw new Unsupported("unit is not a package")
      }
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

    val check = checkOn
    val expected = if (check) newTransformer(unit).transform(unit.body) else null
    val t3 = System.nanoTime
    treeNs += t3 - t2

    // Classes that take the tree phase: under the check their trees come from the whole-unit run, which has already
    // made the phase's symbol-table writes for them; otherwise from a run of the tree phase on each.
    var windowed = form ne null
    if (pass.fallbacks.nonEmpty) {
      val bySym = if (check) expected.collect { case cd: ClassDef => cd.symbol -> (cd: Tree) }.toMap else null
      val trees = pass.fallbacks.map(f => if (check) bySym(f.cd.symbol) else f.run())
      // In the window each class's tree is exported again, so the later phases see its rows and its member table. If one
      // cannot be exported, the unit leaves the window here, and the later phases export it again or take their tree phase.
      if (windowed)
        try pass.fallbacks.lazyZip(trees).foreach((f, t) => f.outer.set(f.k, store, window.exportToStore(form, t)))
        catch { case _: Unsupported => windowed = false; pass.fallbacks.foreach(f => f.outer.set(f.k, store, f.storeRow)) }
      if (!windowed) pass.fallbacks.lazyZip(trees).foreach((f, t) => store.orig(f.storeRow) = t)
    }
    if (!check) pass.checkReads()
    val t4 = System.nanoTime
    fallbackNs += t4 - t3 - pass.readsNs; readsNs += pass.readsNs

    pass.applySymbolWrites()
    writesNs += System.nanoTime - t4
    val result =
      if (windowed) window.finish(unit, form, ph)
      else { if (form ne null) window.drop(unit); flatTrees.importTree(in, 0) }
    importNs += System.nanoTime - t4

    if (pass.fallbacks.isEmpty) flatUnits += 1
    else if (pass.flatCount == 0) fallbackUnits += 1
    else mixedUnits += 1

    if (check) {
      val d = flatTrees.diff(result, expected)
      if (d != null) { mismatches += 1; reporter.echo(s"flat constructors mismatch in ${unit.source}: $d") }
    }
    if (result ne null) unit.body = result
  }

  /** A class that takes the tree phase, with the owners the tree phase would have entered to reach it. */
  private final class Fallback(val unit: CompilationUnit, val cd: ClassDef, frames: List[(Tree, Symbol)], val outer: Members, val k: Int, val storeRow: Int) {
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
    /** The flat classes, with their member tables as they were before the phase, for the uninitialised-read check. */
    private[this] val flatClassDefs = mutable.ArrayBuffer.empty[Symbol]
    private[this] val flatClassMembers = mutable.ArrayBuffer.empty[Members]
    var flatCount = 0
    var readsNs = 0L

    /** Moved subtrees, rows `[from, to)` of `b`, whose definitions owned by `from` become owned by `to`. */
    private[this] val ownerChanges = mutable.ArrayBuffer.empty[(FlatBuf, Int, Int, Symbol, Symbol)]
    def changeOwner(b: FlatBuf, from: Int, to: Int, oldOwner: Symbol, newOwner: Symbol): Unit = ownerChanges += ((b, from, to, oldOwner, newOwner))

    /** `changeOwner` on the symbols of the moved rows, as the tree phase applies it to the moved trees. */
    private[this] val unlinks = mutable.ArrayBuffer.empty[(Symbol, collection.Set[Symbol])]
    private[this] val elidedOuterArgs = mutable.ArrayBuffer.empty[Symbol]
    def unlink(clazz: Symbol, syms: collection.Set[Symbol]): Unit = unlinks += ((clazz, syms))
    def elideOuterArg(ctor: Symbol): Unit = elidedOuterArgs += ctor

    /** The phase's writes to the symbol table for the flat classes: owner changes, unlinks and attachments. */
    def applySymbolWrites(): Unit = {
      applyOwnerChanges()
      unlinks.foreach { case (clazz, syms) =>
        val decls = clazz.info.decls
        val omitted = decls.toList.filter(syms)
        omitted.foreach(decls.unlink)
        if (omitted.nonEmpty) clazz.laterDecls.foreach(later => omitted.foreach(later.unlink))
      }
      elidedOuterArgs.foreach(_.updateAttachment(OuterArgCanBeElided))
    }

    private def applyOwnerChanges(): Unit = ownerChanges.foreach { case (b, from, to, oldOwner, newOwner) =>
      var changed: mutable.Set[Symbol] = null
      def change(s: Symbol): Unit = if ((s ne null) && s != NoSymbol && s.owner == oldOwner) {
        if (changed eq null) changed = mutable.Set.empty[Symbol]
        s.owner = newOwner; changed += s
        if (s.isModule) { s.moduleClass.owner = newOwner; changed += s.moduleClass }
      }
      var i = from
      while (i < to) {
        (b.tag(i): @annotation.switch) match {
          case VALDEF | DEFDEF | CLASSDEF | LABELDEF | BIND | FUNCTION => change(b.sym(i).asInstanceOf[Symbol])
          case _ =>
        }
        i += 1
      }
      if (changed ne null) {
        ctorStats.ownerChanges += changed.size
        val types = mutable.Set.empty[Type]
        i = from
        while (i < to) { b.tpe(i) match { case t: Type => types += t case _ => }; i += 1 }
        new InvalidateTypeCaches(changed).invalidate(types)
      }
    }

    private def classOf(b: FlatBuf, i: Int): Symbol = b.sym(i).asInstanceOf[Symbol]
    private def members(b: FlatBuf, i: Int): Members = b.aux(i + 1).asInstanceOf[Members]

    def pkg(b: FlatBuf, i: Int, frames: List[(Tree, Symbol)]): Unit = {
      val pd = b.orig(i).asInstanceOf[PackageDef]
      val fr = frames :+ ((pd, pd.symbol))
      val m = Members.of(b, i)
      var k = 0
      while (k < m.count) {
        val mb = m.buf(k); val s = m.start(k)
        if (mb.tag(s) == PACKAGEDEF) pkg(mb, s, fr)
        else if (Driver.isStructural(mb, s)) viaTransformer(mb, s, fr, m, k)
        k += 1
      }
    }

    /**
     * A class reached as `ConstructorTransformer.transform` reaches it: from a package, from a class without a
     * constructor, or as a class nested in a template being transformed. `frames` are the owners entered on the way.
     * The class is member `k` of `outer`, a package's or a class's table.
     */
    private def viaTransformer(b: FlatBuf, i: Int, frames: List[(Tree, Symbol)], outer: Members, k: Int): Unit = {
      val clazz = classOf(b, i)
      if (!isPrimitiveValueClass(clazz) && clazz.primaryConstructor != NoSymbol) {
        if (clazz ne AnyValClass) template(b, i, frames, outer, k)
      } else {
        val cd = b.orig(i).asInstanceOf[ClassDef]
        val fr = frames :+ ((cd, clazz)) :+ ((cd.impl, clazz))
        val m = members(b, i)
        var j = 0
        while (j < m.count) {
          if (Driver.isStructural(m.buf(j), m.start(j))) viaTransformer(m.buf(j), m.start(j), fr, m, j)
          j += 1
        }
      }
    }

    private def template(b: FlatBuf, i: Int, frames: List[(Tree, Symbol)], outer: Members, k: Int): Unit = {
      val cd = b.orig(i).asInstanceOf[ClassDef]
      val c = new ClassEdit(this, b, i)
      val reasons = c.classify()
      if (reasons ne null) {
        ctorStats.treeClassCount += 1
        ctorStats.classReasons(reasons) += 1
        val nested = countNested(b, i)
        ctorStats.treeClassCount += nested
        if (nested > 0) ctorStats.classReasons("nested in a class that falls back") += nested
        // Under the window the class's rows may have changed since the export (lambdalift's rewrite), so its tree is imported.
        val current = if (window.on) flatTrees.importTree(b, i).asInstanceOf[ClassDef] else cd
        val storeRow = store.leaf(OPAQUE, null, null, null, null)
        outer.set(k, store, storeRow)
        fallbacks += new Fallback(unit, current, frames, outer, k, storeRow)
      } else {
        if (!checkOn) { flatClassDefs += c.clazz; flatClassMembers += c.m.copy() }
        c.edit()
        ctorStats.flatClassCount += 1; flatCount += 1
        // Classes nested in the template, as `Triage` reaches them: an interface is left alone with what it contains.
        val m = c.m
        var j = 0
        while (j < m.count) {
          val mb = m.buf(j); val s = m.start(j)
          if (Driver.isStructural(mb, s) && !classOf(mb, s).isInterface) viaTransformer(mb, s, Nil, m, j)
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

    /** Warnings for reads of vals before their definition, read from the rows before the phase. */
    def checkReads(): Unit = if (flatClassDefs.nonEmpty) {
      val t = System.nanoTime
      var k = 0
      while (k < flatClassDefs.length) { checkUninitializedReads(flatClassDefs(k), flatClassMembers(k)); k += 1 }
      readsNs += System.nanoTime - t
    }

    /**
     * `ConstructorTransformer.checkUninitializedReads` over the class's member table, as it stood before the phase:
     * the statements are its members and a reference is a `SELECT` row whose qualifier's symbol is the class.
     */
    private def checkUninitializedReads(clazz: Symbol, m: Members): Unit = {
      def checkableForInit(sym: Symbol) =
        (sym ne null) && (sym.isVal || sym.isVar) && !(sym hasFlag symtab.Flags.LAZY | symtab.Flags.DEFERRED | symtab.Flags.SYNTHETIC)
      val uninitializedVals = mutable.Set.empty[Symbol]
      var k = 0
      while (k < m.count) {
        val b = m.buf(k); val s = m.start(k)
        if (b.tag(s) == VALDEF) { val vs = classOf(b, s); if (checkableForInit(vs)) uninitializedVals += vs.accessedOrSelf }
        k += 1
      }
      if (uninitializedVals.size > 1)
        log("Checking constructor for init order issues among: " + uninitializedVals.toList.map(_.name.toString.trim).distinct.sorted.mkString(", "))
      def check(b: FlatBuf, from: Int, to: Int): Unit = {
        var i = from
        while (i < to) {
          if (b.tag(i) == SELECT) {
            val s = classOf(b, i)
            if ((s ne null) && uninitializedVals(s.accessedOrSelf) && rowSymbol(b, i + 1) == clazz)
              runReporting.warning(rowPos(b, i), s"Reference to uninitialized ${s.accessedOrSelf}", WarningCategory.Other, s)
          }
          i += 1
        }
      }
      k = 0
      while (uninitializedVals.nonEmpty && k < m.count) {
        val b = m.buf(k); val s = m.start(k)
        (b.tag(s): @annotation.switch) match {
          case VALDEF =>
            val vs = classOf(b, s)
            uninitializedVals -= vs.accessedOrSelf
            if (!vs.isLazy) { val rhs = s + 1 + b.size(s + 1); check(b, rhs, rhs + b.size(rhs)) }
          case DEFDEF | CLASSDEF =>
          case _ => check(b, s, s + b.size(s))
        }
        k += 1
      }
    }
  }

  /** `tree.symbol` of the tree at row `i` of `b`. */
  private def rowSymbol(b: FlatBuf, i: Int): Symbol = b.sym(i) match {
    case s: Symbol => s
    case _ => b.orig(i) match { case t: Tree if b.tag(i) == OPAQUE => t.symbol case _ => null }
  }

  /** The position of the tree at row `i` of `b`: a row built after the export has its position as `orig`. */
  private def rowPos(b: FlatBuf, i: Int): Position = b.orig(i) match {
    case t: Tree => t.pos
    case p: Position => p
    case _ => flatTrees.importTree(b, i).pos
  }

  private final class ClassEdit(pass: UnitPass, cb: FlatBuf, ci: Int) {
    val clazz: Symbol = cb.sym(ci).asInstanceOf[Symbol]
    val m: Members = cb.aux(ci + 1).asInstanceOf[Members]
    private[this] var primary = -1

    private def sym(b: FlatBuf, i: Int): Symbol = b.sym(i).asInstanceOf[Symbol]

    private[this] val isTrait = clazz.isTrait
    private[this] lazy val thisType = clazz.thisType

    /**
     * `clazz.thisType.memberType(s)` for a member `s` of the class, or `NoPrefix.memberType(s)` for a parameter: after
     * erasure `asSeenFrom` leaves a type as it is unless the prefix is the `Array` class's.
     */
    private def memberTpe(s: Symbol): Type = s.tpeHK match {
      case tp if !phase.erasedTypes || (clazz eq ArrayClass) || tp.isInstanceOf[OverloadedType] =>
        if (s.owner eq clazz) thisType.memberType(s) else NoPrefix.memberType(s)
      case tp => tp
    }

    private[this] var reasons: mutable.LinkedHashSet[String] = null
    private def reason(r: String): Unit = { if (reasons eq null) reasons = mutable.LinkedHashSet.empty[String]; reasons += r }
    private def reasonString: String = if (reasons eq null) null else reasons.mkString("+")

    /** The parts of the phase the class needs that are not ported, joined by `+`; null if none. */
    def classify(): String = {
      if (isDelayedInitSubclass(clazz)) reason("DelayedInit")
      if (clazz.hasFlag(symtab.Flags.SPECIALIZED)) reason("specialized subclass")
      readDecls()
      if (reasons ne null) return reasonString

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
                  if (b.tag(c) == VALDEF && sym(b, c).hasFlag(symtab.Flags.PRESUPER)) reason("early definitions")
                  c += b.size(c)
                }
              }
            } else if (isTrait && movesTraitAccessor(b, s)) {
              // A trait's getter: its body moves into the constructor as a call of the setter; a setter loses its body.
              empties(nEmpties) = k; nEmpties += 1
              if (ms.isGetter) {
                val assignSym = ms.asTerm.referenced.orElse(ms.setterIn(clazz))
                if (assignSym ne NoSymbol) {
                  if (ms.hasFlag(symtab.Flags.PRESUPER | symtab.Flags.PARAMACCESSOR)) reason("early definitions")
                  val rhs = lastChild(b, s)
                  val pt = if (assignSym.isSetter) thisType.memberType(assignSym).params.head.tpe else thisType.memberType(assignSym)
                  if (!conforms(b.tpe(rhs).asInstanceOf[Type], pt)) reason("initialiser needs adaptation")
                  checkMoved(b, rhs, ms, k)
                  moves(nMoves) = k; nMoves += 1
                  if (traitAssigns eq null) traitAssigns = new Array[Symbol](m.count)
                  traitAssigns(k) = assignSym
                }
              }
            }
          case VALDEF =>
            val vs = sym(b, s)
            if (b.tag(lastChild(b, s)) != EMPTY) {
              if (!memoized(vs)) reason("constant-typed val")
              else if (vs.isLazy) reason("lazy val with initialiser")
              else if (vs.hasFlag(symtab.Flags.STATIC)) reason("static initialiser")
              else if (vs.hasFlag(symtab.Flags.PRESUPER | symtab.Flags.PARAMACCESSOR)) reason("early definitions")
              else {
                empties(nEmpties) = k; nEmpties += 1
                val rhs = lastChild(b, s)
                val rhsTpe = rewrittenParam(b, rhs) match { case NoSymbol => b.tpe(rhs).asInstanceOf[Type] case p => p.tpeHK }
                val fieldTpe = memberTpe(vs)
                if (!conforms(rhsTpe, fieldTpe)) reason("initialiser needs adaptation")
                checkMoved(b, rhs, vs, k)
                if (fieldTpes eq null) fieldTpes = new Array[Type](m.count)
                fieldTpes(k) = fieldTpe
                moves(nMoves) = k; nMoves += 1
              }
            }
          case CLASSDEF if Driver.isStructural(b, s) =>
          case _ =>
            checkMoved(b, s, localDummy, k)
            moves(nMoves) = k; nMoves += 1
        }
        k += 1
      }
      if (primary < 0) { reason("no primary constructor with a block"); return reasonString }
      omitted()
      if (nParamAccs > 0) {
        if (isTrait) reason("trait parameter copies")
        else {
          copyAcc = new Array[Symbol](nParamAccs); copyParam = new Array[Symbol](nParamAccs)
          copyAccTpe = new Array[Type](nParamAccs); copyParamTpe = new Array[Type](nParamAccs)
          var j = 0
          while (j < nParamAccs) {
            val acc = paramAccs(j)
            if (!isOmitted(acc)) {
              if (conflictsWithField(acc)) reason("parameter conflicts with a field")
              val param = paramFor(acc)
              val paramTpe = memberTpe(param); val accTpe = memberTpe(acc)
              if (!conforms(paramTpe, accTpe)) reason("parameter copy needs adaptation")
              copyAcc(nCopies) = acc; copyParam(nCopies) = param; copyAccTpe(nCopies) = accTpe; copyParamTpe(nCopies) = paramTpe
              nCopies += 1
            }
            j += 1
          }
        }
      }
      fence = primaryCtor.hasAttachment[ConstructorNeedsFence.type]
      reasonString
    }

    /**
     * One pass over the class's decls: the specialization guard, the omission candidates (`omittableCandidates`) and
     * the parameter accessors (`constrParamAccessors`, or a trait's stable ones), in decls order.
     */
    private def readDecls(): Unit = {
      val decls = clazz.info.decls
      val isEffectivelyFinal = clazz.isEffectivelyFinal
      // The scope's entries, last entered first.
      var e = decls.elems
      while ((e ne null) && (e.owner eq decls)) {
        val d = e.sym
        val dn = d.name
        if (dn eq nme.SPECIALIZED_INSTANCE) reason("specialization guard")
        if (dn.endsWith(' ') && dn.isTermName && dn.endsWith(nme.LOCAL_SUFFIX_STRING)) {
          if (localDecls eq null) localDecls = new Array[Symbol](4)
          else if (nLocalDecls == localDecls.length) localDecls = java.util.Arrays.copyOf(localDecls, nLocalDecls * 2)
          localDecls(nLocalDecls) = d; nLocalDecls += 1
        }
        val isParamAcc = d.isParamAccessor
        // An outer accessor is a candidate only if it overrides nothing; `omitted` asks that of those left unused.
        if ((isParamAcc && isOmittableParamAcc(d)) || (isEffectivelyFinal && isOuterAccessor(d))) addCandidate(d)
        if (isParamAcc && (if (isTrait) d.hasAllFlags(symtab.Flags.STABLE | symtab.Flags.PARAMACCESSOR) else !d.isMethod)) {
          if (paramAccs eq null) paramAccs = new Array[Symbol](4)
          else if (nParamAccs == paramAccs.length) paramAccs = java.util.Arrays.copyOf(paramAccs, nParamAccs * 2)
          paramAccs(nParamAccs) = d; nParamAccs += 1
        }
        e = e.next
      }
      var i = 0; var j = nParamAccs - 1
      while (i < j) { val t = paramAccs(i); paramAccs(i) = paramAccs(j); paramAccs(j) = t; i += 1; j -= 1 }
    }

    /** `clazz.info.decl(name).filter(_ ne sym) ne NoSymbol`. */
    private def declaresOther(name: Name, sym: Symbol): Boolean = {
      val decls = clazz.info.decls
      var e = decls.lookupEntry(name)
      while (e ne null) { if (e.sym ne sym) return true; e = decls.lookupNextEntry(e) }
      false
    }

    private def isOmittableParamAcc(s: Symbol) = s.isParamAccessor && s.isPrivateLocal && !s.isVariable

    /** `s.isOuterAccessor`, whose unexpanded name, a suffix of the name, is `$outer`. */
    private def isOuterAccessor(s: Symbol): Boolean = s.name.endsWith('r') && s.name.endsWith(nme.OUTER) && s.isOuterAccessor

    /** The decls with a term name with a local suffix. */
    private[this] var localDecls: Array[Symbol] = null
    private[this] var nLocalDecls = 0
    private[this] var paramAccs: Array[Symbol] = null
    private[this] var nParamAccs = 0

    /** The omission candidates that are still unused, in `cands(0 until nCands)`. */
    private[this] var cands: Array[Symbol] = null
    private[this] var nCands = 0
    private def addCandidate(s: Symbol): Unit = {
      if (cands eq null) cands = new Array[Symbol](4)
      else if (nCands == cands.length) cands = java.util.Arrays.copyOf(cands, nCands * 2)
      cands(nCands) = s; nCands += 1
    }
    private def candidateIndex(s: Symbol): Int = { var j = 0; while (j < nCands) { if (cands(j) eq s) return j; j += 1 }; -1 }
    /** Whether `s` is omitted: after `omitted`, the candidates that remain. */
    private def isOmitted(s: Symbol): Boolean = nCands > 0 && candidateIndex(s) >= 0

    private[this] val localDummy = cb.sym(ci + 1).asInstanceOf[Symbol]
    /** Members whose initialiser or whole statement moves into the constructor, in template order. */
    private[this] val moves = new Array[Int](m.count)
    private[this] var nMoves = 0
    private[this] var fence = false
    /** Members that keep their definition without initialiser or body: moved vals, trait getters and setters. */
    private[this] val empties = new Array[Int](m.count)
    private[this] var nEmpties = 0
    /** By member: for a trait getter whose body moves, the setter or field it assigns; for a moved val, its type as a member. */
    private[this] var traitAssigns: Array[Symbol] = null
    private[this] var fieldTpes: Array[Type] = null

    /**
     * Notes what the tree at row `i` of `b` needs on its way into the constructor that is not ported: the references
     * to parameter accessors that `intoConstructor` rewrites, and a `return` that the owner change would retarget.
     */
    private def checkMoved(b: FlatBuf, i: Int, owner: Symbol, k: Int): Unit = {
      val e = i + b.size(i)
      val tag = b.tag
      var rewrites, defines = false
      var c = i
      while (c < e) {
        (tag(c): @annotation.switch) match {
          case VALDEF | DEFDEF | CLASSDEF | LABELDEF | BIND | FUNCTION => defines = true
          case APPLY | SELECT =>
            if (!isTrait) { if (!rewrites && (rewrittenParam(b, c) ne NoSymbol)) rewrites = true }
            else if (tag(c) == SELECT && tag(c + 1) == THIS) {
              val s = sym(b, c)
              if (canBeSupplanted(s) || isOuterSourceOf(s)) reason("parameter reference in a trait")
            }
          case RETURN => if (sym(b, c) == owner) reason("return in a moved tree")
          case _ =>
        }
        c += 1
      }
      moveFlags(k) = ((if (rewrites) REWRITES else 0) | (if (defines) DEFINES else 0)).toByte
    }

    /**
     * By member: whether `intoConstructor` rewrites a reference in the rows that move, and whether those rows define
     * symbols, whose owner the move may change.
     */
    private[this] val moveFlags = new Array[Byte](m.count)
    private final val REWRITES = 1
    private final val DEFINES = 2
    private def needsRewrite(k: Int) = (moveFlags(k) & REWRITES) != 0
    private def hasDefinitions(k: Int) = (moveFlags(k) & DEFINES) != 0

    /** `s.outerSource == clazz`; `outerSource` is NoSymbol unless the unexpanded name, a suffix of the name, ends in `$outer`. */
    private def isOuterSourceOf(s: Symbol): Boolean = s.name.endsWith(nme.OUTER) && s.outerSource == clazz

    /** The primary constructor's parameters. */
    lazy val params: List[Symbol] = {
      val pb = m.buf(primary); val ps = m.start(primary)
      val lb = List.newBuilder[Symbol]; val l = lastChild(pb, ps); var c = ps + 1 + pb.size(ps + 1)
      while (c < l) { lb += sym(pb, c); c += pb.size(c) }
      lb.result()
    }

    /**
     * The parameter that `intoConstructor` puts in place of the tree at row `i`, or NoSymbol: a parameter accessor
     * applied to no arguments, or selected; an outer accessor applied to no arguments. Not for a trait.
     */
    def rewrittenParam(b: FlatBuf, i: Int): Symbol = {
      val tag = b.tag
      if (tag(i) == APPLY && b.size(i) == 3 && tag(i + 1) == SELECT && tag(i + 2) == THIS) {
        val acc = sym(b, i + 1)
        if (canBeSupplanted(acc)) paramFor(acc)
        else if (isOuterSourceOf(acc)) constrParamNamed(params, nme.OUTER).fold(abort, identity)
        else NoSymbol
      } else if (tag(i) == SELECT && tag(i + 1) == THIS) {
        val f = sym(b, i)
        if (canBeSupplanted(f)) paramFor(f) else NoSymbol
      } else NoSymbol
    }

    /** `intoConstructor.canBeSupplanted` for a class that is not a DelayedInit subclass. */
    def canBeSupplanted(s: Symbol) =
      s.isParamAccessor && (s.owner == clazz) && !(s.isGetter && s.accessed.isVariable) && !s.isSetter && !s.isVariable &&
      !specializeTypes.possiblySpecialized(s)

    /**
     * `constrParamFor(params, acc)`. When no name involved has a `$`, the accessor's unexpanded and decoded names are its
     * name, so the parameter is the one whose name is the accessor's without the setter and local suffixes.
     */
    private def paramFor(acc: Symbol): Symbol = {
      val n = acc.name
      if (!n.containsChar('$')) {
        var end = n.length
        if (n.endsWith(scala.reflect.NameTransformer.SETTER_SUFFIX_STRING, end)) end -= scala.reflect.NameTransformer.SETTER_SUFFIX_STRING.length
        if (n.endsWith(nme.LOCAL_SUFFIX_STRING, end)) end -= nme.LOCAL_SUFFIX_STRING.length
        val keys = paramKeys
        var j = 0
        while (j < keys.length) {
          val pn = keys(j)
          if (pn.length == end && n.startsWith(pn)) return paramArray(j)
          j += 1
        }
      }
      var j = 0
      while (j < nSlowParams) { if (slowAccs(j) eq acc) return slowParams(j); j += 1 }
      val p = constrParamFor(params, acc)
      if (slowAccs eq null) { slowAccs = new Array[Symbol](2); slowParams = new Array[Symbol](2) }
      else if (nSlowParams == slowAccs.length) { slowAccs = java.util.Arrays.copyOf(slowAccs, nSlowParams * 2); slowParams = java.util.Arrays.copyOf(slowParams, nSlowParams * 2) }
      slowAccs(nSlowParams) = acc; slowParams(nSlowParams) = p; nSlowParams += 1
      p
    }
    // The accessors with a `$` in their name, which `constrParamFor` matched, and their parameters.
    private[this] var slowAccs, slowParams: Array[Symbol] = null
    private[this] var nSlowParams = 0
    private[this] lazy val paramArray: Array[Symbol] = params.toArray
    /** The names `constrParamNamed` compares, decoded, of the primary constructor's parameters. */
    private[this] lazy val paramKeys: Array[Name] = paramArray.map { p => val pn = p.name; if (pn.isTermName && !pn.containsChar('$')) pn else pn.decodedName }

    /**
     * `clazz.info.decl(acc.name.localName).filter(_ ne acc) ne NoSymbol`, without making the local name: it is the
     * getter name, the name without a setter and then a local suffix, followed by a local suffix.
     */
    private def conflictsWithField(acc: Symbol): Boolean = {
      val n = acc.name
      if (!n.isTermName || n.indexOf(nme.TRAIT_SETTER_SEPARATOR_STRING) != -1) return declaresOther(n.localName, acc)
      var end = n.length
      if (n.endsWith(scala.reflect.NameTransformer.SETTER_SUFFIX_STRING, end)) end -= scala.reflect.NameTransformer.SETTER_SUFFIX_STRING.length
      if (n.endsWith(nme.LOCAL_SUFFIX_STRING, end)) end -= nme.LOCAL_SUFFIX_STRING.length
      var j = 0
      while (j < nLocalDecls) {
        val d = localDecls(j); val dn = d.name
        if ((d ne acc) && dn.length == end + nme.LOCAL_SUFFIX_STRING.length && samePrefix(dn, n, end)) return true
        j += 1
      }
      false
    }

    private def samePrefix(a: Name, b: Name, len: Int): Boolean = {
      var i = 0
      while (i < len) { if (a.charAt(i) != b.charAt(i)) return false; i += 1 }
      true
    }

    /** As `TypeAdapter.adaptToType`, whether a tree of type `tp` needs no adaptation to `pt`. */
    private def conforms(tp: Type, pt: Type) = (tp eq pt) || tp <:< pt

    /** Field, parameter and their types for each parameter copy, in the order of the class's decls. */
    private[this] var copyAcc, copyParam: Array[Symbol] = null
    private[this] var copyAccTpe, copyParamTpe: Array[Type] = null
    private[this] var nCopies = 0

    /**
     * The omittable accessors (`OmittablesHelper`): candidates to which no `Select` refers in the members that stay in
     * the class after the moves, in nested classes or in auxiliary constructors. Nested classes are read as they were
     * before the phase, which gives the same answer: their own rewrites replace only references to their own accessors.
     * Leaves the omitted ones in `cands`.
     */
    private def omitted(): Unit = {
      if (nCands == 0) return
      // The members that are omittable outer accessors, whose bodies are read only if they are used.
      var outerSyms: Array[Symbol] = null; var outerBufs: Array[FlatBuf] = null; var outerRows: Array[Int] = null; var nOuter = 0
      var k = 0
      while (k < m.count) {
        val b = m.buf(k); val s = m.start(k)
        if (b.tag(s) == DEFDEF) {
          val ds = sym(b, s)
          if ((ds.owner eq clazz) && isOuterAccessor(ds) && candidateIndex(ds) >= 0) {
            if (outerSyms eq null) { outerSyms = new Array[Symbol](2); outerBufs = new Array[FlatBuf](2); outerRows = new Array[Int](2) }
            else if (nOuter == outerSyms.length) {
              outerSyms = java.util.Arrays.copyOf(outerSyms, nOuter * 2); outerBufs = java.util.Arrays.copyOf(outerBufs, nOuter * 2); outerRows = java.util.Arrays.copyOf(outerRows, nOuter * 2)
            }
            outerSyms(nOuter) = ds; outerBufs(nOuter) = b; outerRows(nOuter) = lastChild(b, s); nOuter += 1
          }
        }
        k += 1
      }
      def outerIndex(s: Symbol): Int = { var j = 0; while (j < nOuter) { if (outerSyms(j) eq s) return j; j += 1 }; -1 }
      def scan(b: FlatBuf, from: Int, to: Int): Unit = {
        val tag = b.tag
        var i = from
        while (i < to && nCands > 0) {
          if (tag(i) == SELECT) {
            val used = sym(b, i)
            val j = candidateIndex(used)
            if (j >= 0) {
              nCands -= 1; cands(j) = cands(nCands); cands(nCands) = null
              val o = outerIndex(used)
              if (o >= 0) { val ob = outerBufs(o); val r = outerRows(o); scan(ob, r, r + ob.size(r)) }
            }
          }
          i += 1
        }
      }
      // A class's rows hold its members only in a fresh export; under `-Yflat-window6` lambdalift has moved them.
      def scanClass(b: FlatBuf, s: Int): Unit = Members.of(b, s) match {
        case null => scan(b, s, s + b.size(s))
        case cm =>
          val t = s + 1; var c = t + 1; var n = b.n1(t) + 1
          while (n > 0) { c += b.size(c); n -= 1 }
          scan(b, s, c)
          var j = 0
          while (j < cm.count) { val mb = cm.buf(j); val ms = cm.start(j); if (Driver.isStructural(mb, ms)) scanClass(mb, ms) else scan(mb, ms, ms + mb.size(ms)); j += 1 }
      }
      k = 0
      while (k < m.count && nCands > 0) {
        val b = m.buf(k); val s = m.start(k)
        (b.tag(s): @annotation.switch) match {
          case DEFDEF =>
            // The primary constructor and moved trait accessor bodies are not read; an omittable outer accessor's body
            // is read only if the accessor is used.
            if (k != primary && (nOuter == 0 || outerIndex(sym(b, s)) < 0) && !movesTraitAccessor(b, s)) scan(b, s, s + b.size(s))
          case CLASSDEF => scanClass(b, s)
          case _ => // fields keep no initialiser, other statements move into the constructor
        }
        k += 1
      }
      // An unused outer accessor that overrides something was never a candidate: it stays, and its body is read.
      var j = 0
      while (j < nCands) {
        val c = cands(j)
        if (!isOmittableParamAcc(c) && c.isOverridingSymbol) {
          nCands -= 1; cands(j) = cands(nCands); cands(nCands) = null
          val o = outerIndex(c)
          if (o >= 0) { val ob = outerBufs(o); val r = outerRows(o); scan(ob, r, r + ob.size(r)) }
          j = 0
        } else j += 1
      }
    }

    private def movesTraitAccessor(b: FlatBuf, s: Int): Boolean = isTrait && {
      val ms = sym(b, s)
      b.tag(lastChild(b, s)) != EMPTY && ms.isAccessor && !ms.isLazy && !ms.isSpecialized && (ms.isSetter || memoized(ms))
    }

    /**
     * Constant-typed vals are not memoized. Erasure maps a constant type to the type of its constant, so only a val of
     * one of those types now can have had a constant type before erasure.
     */
    private def memoized(s: Symbol) = {
      val ts = s.info.resultType.typeSymbol
      val mayBeConstant = ts.isPrimitiveValueClass || (ts eq StringClass) || (ts eq ClassClass) || (ts eq NullClass) || ts.isJavaEnum
      !mayBeConstant || enteringErasure(!s.info.resultType.isInstanceOf[FoldableConstantType])
    }

    private def lastChild(b: FlatBuf, i: Int): Int = { val e = i + b.size(i); var c = i + 1; var l = c; while (c < e) { l = c; c += b.size(c) }; l }

    /** Members other than constructors in their order, then the primary constructor, then the auxiliary ones. */
    def edit(): Unit = {
      val order = new Array[Int](m.count)
      var n = 0; var k = 0; var mv = 0
      while (k < m.count) {
        val b = m.buf(k); val s = m.start(k)
        val isMoved = mv < nMoves && moves(mv) == k
        if (isMoved) mv += 1
        val keep = b.tag(s) match {
          case DEFDEF => val ds = sym(b, s); !ds.isConstructor && !isOmitted(ds)
          case VALDEF => !isOmitted(sym(b, s))
          case _      => !isMoved
        }
        if (keep) { order(n) = k; n += 1 }
        k += 1
      }
      order(n) = primary; n += 1
      k = 0
      while (k < m.count) {
        val b = m.buf(k); val s = m.start(k)
        if (k != primary && b.tag(s) == DEFDEF && sym(b, s).isConstructor) { order(n) = k; n += 1 }
        k += 1
      }
      var same = n == m.count; k = 0
      while (k < n) { if (order(k) != k) same = false; k += 1 }
      val ctor = clazz.primaryConstructor
      if (nCopies > 0 || nMoves > 0 || fence) rebuildPrimary()
      else { val pb = m.buf(primary); val blk = lastChild(pb, m.start(primary)); statsBuf = pb; statsFrom = blk + 1; statsTo = lastChild(pb, blk) }
      k = 0
      while (k < nEmpties) { emptyMember(empties(k)); k += 1 }
      if (nCands > 0) {
        val omittable = mutable.Set.empty[Symbol]
        k = 0
        while (k < nCands) { omittable += cands(k); k += 1 }
        pass.unlink(clazz, omittable)
        ctorStats.omitted += nCands
        if (omittable.exists(s => s.name.endsWith(nme.OUTER_LOCAL) && s.isOuterField) && (exitingPickler(clazz.isAnonymousClass) || clazz.originalOwner.isTerm) && !refersToOuterParam)
          pass.elideOuterArg(ctor)
      }
      if (!same) { m.select(order, n); ctorStats.reordered += 1 }
    }

    /**
     * The primary constructor's body: the parameter copies, its own statements, then the moved initialisers and
     * statements in template order, then the release fence. A moved val keeps its definition without the initialiser.
     */
    private def rebuildPrimary(): Unit = {
      val pb = m.buf(primary); val ps = m.start(primary)
      val ctor = sym(pb, ps)
      val blk = lastChild(pb, ps); val expr = lastChild(pb, blk)
      val at = store.n
      store.reopen(pb, ps)
      store.copy(pb, ps + 1, blk)
      store.reopen(pb, blk)
      var j = 0
      while (j < nCopies) { emitCopy(j); j += 1 }
      statsBuf = store; statsFrom = store.n
      store.copy(pb, blk + 1, expr)
      j = 0
      while (j < nMoves) {
        val mk = moves(j)
        val b = m.buf(mk); val s = m.start(mk)
        if (b.tag(s) == VALDEF) {
          val field = sym(b, s); val rhs = lastChild(b, s)
          val from = store.n
          openAssign(field, fieldTpes(mk), field.pos); intoConstructor(b, rhs, mk); store.close()
          if (hasDefinitions(mk)) pass.changeOwner(store, from, store.n, field, ctor)
        } else if (b.tag(s) == DEFDEF) {
          val getter = sym(b, s); val rhs = lastChild(b, s); val to = traitAssigns(mk)
          val from = store.n
          if (to.isSetter) {
            store.open(APPLY, null, thisType.memberType(to).resultType, null, to.pos)
            store.open(SELECT, to, thisType.memberType(to), to.name, null)
            store.leaf(THIS, clazz, thisType, clazz.name, null)
            store.close()
            intoConstructor(b, rhs, mk)
            store.close()
          } else { openAssign(to, thisType.memberType(to), to.pos); intoConstructor(b, rhs, mk); store.close() }
          if (hasDefinitions(mk)) pass.changeOwner(store, from, store.n, getter, ctor)
        } else {
          val from = store.n
          intoConstructor(b, s, mk)
          if (hasDefinitions(mk)) pass.changeOwner(store, from, store.n, localDummy, ctor)
        }
        j += 1
      }
      statsTo = store.n
      if (fence) { store.leaf(FRESH, null, null, releaseFence, ctor.pos); ctorStats.fences += 1 }
      store.copySubtree(pb, expr)
      store.close()
      store.close()
      m.set(primary, store, at)
      ctorStats.paramCopies += nCopies; ctorStats.moved += nMoves
    }

    /** Member `k`, a val or a method, without its initialiser or body. */
    private def emptyMember(k: Int): Unit = {
      val b = m.buf(k); val s = m.start(k)
      val at = store.n
      store.reopen(b, s); store.copy(b, s + 1, lastChild(b, s)); store.leaf(EMPTY, null, null, null, null); store.close()
      m.set(k, store, at)
    }

    // The constructor's statements other than the parameter copies and the fence: rows `[statsFrom, statsTo)` of `statsBuf`.
    private[this] var statsBuf: FlatBuf = null
    private[this] var statsFrom, statsTo = 0

    /** Whether the constructor's statements, other than the parameter copies, refer to an outer parameter. */
    private def refersToOuterParam: Boolean = {
      var i = statsFrom
      while (i < statsTo) {
        if (statsBuf.tag(i) == IDENT && sym(statsBuf, i).isOuterParam) return true
        i += 1
      }
      false
    }

    /** Copies the subtree at row `i` of `b` to the store, with `intoConstructor`'s rewrites, unless it is a trait's. */
    private def intoConstructor(b: FlatBuf, i: Int, k: Int): Unit =
      if (isTrait || !needsRewrite(k)) store.copySubtree(b, i)
      else {
        // The rewritten references, in row order. A replaced tree contains no other: it is `this.f` or `this.f()`.
        nSites = 0
        val e = i + b.size(i)
        var c = i
        while (c < e) {
          val p = rewrittenParam(b, c)
          if (p ne NoSymbol) {
            if (sites eq null) { sites = new Array[Int](8); siteParams = new Array[Symbol](8) }
            else if (nSites == sites.length) { sites = java.util.Arrays.copyOf(sites, nSites * 2); siteParams = java.util.Arrays.copyOf(siteParams, nSites * 2) }
            sites(nSites) = c; siteParams(nSites) = p; nSites += 1
            c += b.size(c)
          } else c += 1
        }
        nextSite = 0
        copyRewriting(b, i)
        ctorStats.rewrites += nSites
      }

    private[this] var sites: Array[Int] = null
    private[this] var siteParams: Array[Symbol] = null
    private[this] var nSites, nextSite = 0

    /**
     * Appends the subtree at row `c` of `b` with the references in `sites` replaced by their parameters. Subtrees
     * without one are copied as blocks; the rows above a replacement are marked changed.
     */
    private def copyRewriting(b: FlatBuf, c: Int): Unit = {
      val end = c + b.size(c)
      if (nextSite == nSites || sites(nextSite) >= end) store.copySubtree(b, c)
      else if (sites(nextSite) == c) {
        val p = siteParams(nextSite); nextSite += 1
        store.leaf(IDENT, p, p.tpeHK, p.name, rowPos(b, c))
      } else {
        val o = store.row(b, c)
        store.flags(o) = (store.flags(o) | FlatBuf.DIRTY).toByte
        var ch = c + 1
        while (ch < end) { copyRewriting(b, ch); ch += b.size(ch) }
        store.size(o) = store.n - o
      }
    }

    // A new tree's position is on its root row only: the importer gives the children theirs, as `atPos` does for a
    // tree that `typedPos` types.

    /** Opens `this.field = rhs` at `pos`, with `fieldTpe` the field's type as a member; the caller writes `rhs` and closes. */
    private def openAssign(field: Symbol, fieldTpe: Type, pos: Position): Unit = {
      store.open(ASSIGN, null, UnitTpe, null, pos)
      store.open(SELECT, field, fieldTpe, field.name, null)
      store.leaf(THIS, clazz, thisType, clazz.name, null)
      store.close()
    }

    private def ident(param: Symbol, paramTpe: Type): Unit = store.leaf(IDENT, param, paramTpe, param.name, null)

    /** `Constructors.copyParam` for parameter copy `j`: with a null check for an outer parameter. */
    private def emitCopy(j: Int): Unit = {
      val field = copyAcc(j); val param = copyParam(j); val paramTpe = copyParamTpe(j)
      val pos = field.pos
      if (param.name != nme.OUTER || param.tpe.typeSymbol.isPrimitiveValueClass) { openAssign(field, copyAccTpe(j), pos); ident(param, paramTpe); store.close() }
      else {
        store.open(IF, null, UnitTpe, null, pos)
        store.open(APPLY, null, BooleanTpe, null, null)
        store.open(SELECT, Object_eq, paramTpe.memberType(Object_eq), Object_eq.name, null)
        ident(param, paramTpe)
        store.close()
        store.leaf(LITERAL, null, ConstantType(Constant(null)), Constant(null), null)
        store.close()
        store.open(THROW, null, NothingTpe, null, null)
        store.leaf(LITERAL, null, ThrowableTpe, Constant(null), null)
        store.close()
        openAssign(field, copyAccTpe(j), pos); ident(param, paramTpe); store.close()
        store.close()
      }
    }
  }
}
