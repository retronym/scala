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
    var exportNs, passNs, fallbackNs, importNs, readsNs, treeNs, phaseNs = 0L
    /** Classes that took the tree phase, by the parts of the phase they needed. */
    val classReasons = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    val unitReasons = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    def reset(): Unit = {
      flatUnits = 0; fallbackUnits = 0; mixedUnits = 0; flatClassCount = 0; treeClassCount = 0; mismatches = 0; reordered = 0; paramCopies = 0; moved = 0; fences = 0; ownerChanges = 0; rewrites = 0; omitted = 0
      flatRows = 0; exportNs = 0; passNs = 0; fallbackNs = 0; importNs = 0; readsNs = 0; treeNs = 0; phaseNs = 0
      classReasons.clear(); unitReasons.clear()
    }
  }

  /** `scala.runtime.Statics.releaseFence()`, typed once per run as the tree phase types it; imported as copies. */
  private[this] var releaseFence: Tree = null

  class FlatConstructorsPhase(prev: scala.tools.nsc.Phase) extends Phase(prev) {
    override def apply(unit: CompilationUnit): Unit = {
      val t0 = System.nanoTime
      if (flatOn && !settings.checkInit.value) flatApply(unit, this)
      else { if (window.on) window.release(unit); newTransformer(unit).transformUnit(unit) }
      ctorStats.phaseNs += System.nanoTime - t0
    }
    override def run(): Unit = {
      ctorStats.reset()
      window.startPhase(phaseName)
      releaseFence = new TypeAssigner {}.typed(gen.mkMethodCall(RuntimeStaticsModule, nme.releaseFence, Nil), WildcardType)
      super.run()
      releaseFence = null
      import ctorStats._
      def ms(ns: Long) = f"${ns / 1e6}%.1f ms"
      val lines = mutable.ListBuffer(s"constructors phase ${ms(phaseNs)}")
      if (flatOn) {
        lines += (s"flat constructors: classes $flatClassCount flat, $treeClassCount tree ($reordered reordered, $paramCopies parameter copies, $moved trees moved, $fences fences, $ownerChanges owner changes, $rewrites references to parameters, $omitted accessors omitted); units $flatUnits all flat, $mixedUnits mixed, $fallbackUnits all tree ($flatRows rows exported); " +
          s"export ${ms(exportNs)}, flat pass ${ms(passNs)}, import with symbol-table writes ${ms(importNs)}, uninitialised-read check ${ms(readsNs)}, tree constructors of fallback classes ${ms(fallbackNs)}" +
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
    private[this] val flatClassDefs = mutable.ArrayBuffer.empty[ClassDef]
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
        decls.toList.filter(syms).foreach(decls.unlink)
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
      if (reasons.nonEmpty) {
        ctorStats.treeClassCount += 1
        ctorStats.classReasons(reasons) += 1
        val nested = countNested(b, i)
        ctorStats.treeClassCount += nested
        if (nested > 0) ctorStats.classReasons("nested in a class that falls back") += nested
        val storeRow = store.leaf(OPAQUE, null, null, null, null)
        outer.set(k, store, storeRow)
        fallbacks += new Fallback(unit, cd, frames, outer, k, storeRow)
      } else {
        c.edit()
        ctorStats.flatClassCount += 1; flatCount += 1
        flatClassDefs += cd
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

    /** Warnings for reads of vals before their definition, read from the trees before the phase. */
    def checkReads(): Unit = if (flatClassDefs.nonEmpty) {
      val t = System.nanoTime
      val ct = new ConstructorTransformer(unit)
      flatClassDefs.foreach(ct.checkUninitializedReads)
      readsNs += System.nanoTime - t
    }
  }

  /** The flat constructors of the class at row `ci` of `cb`. */
  /**
   * `intoConstructor`'s rewrite of references to parameter accessors into references to the constructor's parameters,
   * over the rows that move into the constructor.
   */
  private final class ParamRefs extends MiniPhase {
    var clazz: ClassEdit = null
    onEnter(APPLY, SELECT)
    onLeave(APPLY, SELECT)
    // For each open APPLY or SELECT, from `enter`, the parameter that replaces it, or null.
    private[this] var applies, selects = new Array[Symbol](16)
    private[this] var na, ns = 0
    // The row of the input whose SELECT is the function of an APPLY that is replaced whole.
    private[this] var funOfReplaced = -1

    override def startMember(): Unit = { na = 0; ns = 0; funOfReplaced = -1 }

    override def enter(in: FlatBuf, i: Int): Unit = {
      val p = if (in.tag(i) == SELECT && i == funOfReplaced) NoSymbol else clazz.rewrittenParam(in, i)
      val r = if (p eq NoSymbol) null else p
      if (in.tag(i) == APPLY) {
        if (r ne null) funOfReplaced = i + 1
        if (na == applies.length) applies = java.util.Arrays.copyOf(applies, na * 2)
        applies(na) = r; na += 1
      } else {
        if (ns == selects.length) selects = java.util.Arrays.copyOf(selects, ns * 2)
        selects(ns) = r; ns += 1
      }
    }

    override def leave(out: FlatBuf, i: Int): Unit = {
      val p = if (out.tag(i) == APPLY) { na -= 1; applies(na) } else { ns -= 1; selects(ns) }
      if (p ne null) {
        val pos = out.orig(i).asInstanceOf[Tree].pos
        out.detach(i)
        out.leaf(IDENT, p, p.tpeHK, p.name, pos)
      }
    }
  }
  private[this] lazy val paramRefs = new ParamRefs
  private[this] lazy val paramDriver = new Driver(paramRefs)

  private final class ClassEdit(pass: UnitPass, cb: FlatBuf, ci: Int) {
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
            } else if (movesTraitAccessor(b, s)) {
              // A trait's getter: its body moves into the constructor as a call of the setter; a setter loses its body.
              empties += k
              if (ms.isGetter) {
                val assignSym = ms.asTerm.referenced.orElse(ms.setterIn(clazz))
                if (assignSym ne NoSymbol) {
                  if (ms.hasFlag(symtab.Flags.PRESUPER | symtab.Flags.PARAMACCESSOR)) reasons += "early definitions"
                  val rhs = lastChild(b, s)
                  val pt = if (assignSym.isSetter) clazz.thisType.memberType(assignSym).params.head.tpe else clazz.thisType.memberType(assignSym)
                  if (!conforms(b.tpe(rhs).asInstanceOf[Type], pt)) reasons += "initialiser needs adaptation"
                  checkMoved(b, rhs, ms, reasons)
                  moves += k; traitAssigns(k) = assignSym
                }
              }
            }
          case VALDEF =>
            val vs = sym(b, s)
            if (b.tag(lastChild(b, s)) != EMPTY) {
              if (!memoized(vs)) reasons += "constant-typed val"
              else if (vs.isLazy) reasons += "lazy val with initialiser"
              else if (vs.hasFlag(symtab.Flags.STATIC)) reasons += "static initialiser"
              else if (vs.hasFlag(symtab.Flags.PRESUPER | symtab.Flags.PARAMACCESSOR)) reasons += "early definitions"
              else {
                empties += k
                val rhs = lastChild(b, s)
                val rhsTpe = rewrittenParam(b, rhs) match { case NoSymbol => b.tpe(rhs).asInstanceOf[Type] case p => p.tpeHK }
                if (!conforms(rhsTpe, clazz.thisType.memberType(vs))) reasons += "initialiser needs adaptation"
                checkMoved(b, rhs, vs, reasons)
                moves += k
              }
            }
          case CLASSDEF if Driver.isStructural(b, s) =>
          case _ =>
            checkMoved(b, s, localDummy, reasons)
            moves += k
        }
        k += 1
      }
      if (primary < 0) return (reasons += "no primary constructor with a block").mkString("+")
      omittable = omitted()
      val paramAccessors =
        if (clazz.isTrait) clazz.info.decls.toList.filter(sym => sym.hasAllFlags(symtab.Flags.STABLE | symtab.Flags.PARAMACCESSOR))
        else clazz.constrParamAccessors
      if (paramAccessors.nonEmpty) {
        if (clazz.isTrait) reasons += "trait parameter copies"
        else {
          paramAccessors.filterNot(omittable).foreach { acc =>
            if (clazz.info.decl(acc.name.localName).filter(_ ne acc) ne NoSymbol) reasons += "parameter conflicts with a field"
            val param = constrParamFor(params, acc)
            if (!conforms(NoPrefix.memberType(param), clazz.thisType.memberType(acc))) reasons += "parameter copy needs adaptation"
            copies += ((acc, param))
          }
        }
      }
      fence = primaryCtor.hasAttachment[ConstructorNeedsFence.type]
      reasons.mkString("+")
    }

    private[this] val localDummy = cb.sym(ci + 1).asInstanceOf[Symbol]
    /** The fields and outer accessors that nothing refers to: their definitions go, and they leave the class's decls. */
    private[this] var omittable: collection.Set[Symbol] = Set.empty
    /** Members whose initialiser or whole statement moves into the constructor, in template order. */
    private[this] val moves = mutable.ArrayBuilder.make[Int]
    private[this] var fence = false
    /** Members that keep their definition without initialiser or body: moved vals, trait getters and setters. */
    private[this] val empties = mutable.ArrayBuilder.make[Int]
    /** For a trait getter whose body moves: the setter or field it assigns. */
    private[this] val traitAssigns = mutable.HashMap.empty[Int, Symbol]

    /**
     * Notes what the tree at row `i` of `b` needs on its way into the constructor that is not ported: the references
     * to parameter accessors that `intoConstructor` rewrites, and a `return` that the owner change would retarget.
     */
    private def checkMoved(b: FlatBuf, i: Int, owner: Symbol, reasons: mutable.LinkedHashSet[String]): Unit = {
      val e = i + b.size(i)
      var c = i
      while (c < e) {
        (b.tag(c): @annotation.switch) match {
          case SELECT if clazz.isTrait && b.tag(c + 1) == THIS =>
            val s = sym(b, c)
            if (canBeSupplanted(s) || s.outerSource == clazz) reasons += "parameter reference in a trait"
          case RETURN if sym(b, c) == owner => reasons += "return in a moved tree"
          case _ =>
        }
        c += 1
      }
    }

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
      if (b.tag(i) == APPLY && b.size(i) == 3 && b.tag(i + 1) == SELECT && b.tag(i + 2) == THIS) {
        val acc = sym(b, i + 1)
        if (canBeSupplanted(acc)) constrParamFor(params, acc)
        else if (acc.outerSource == clazz) constrParamNamed(params, nme.OUTER).fold(abort, identity)
        else NoSymbol
      } else if (b.tag(i) == SELECT && b.tag(i + 1) == THIS) {
        val f = sym(b, i)
        if (canBeSupplanted(f)) constrParamFor(params, f) else NoSymbol
      } else NoSymbol
    }

    /** `intoConstructor.canBeSupplanted` for a class that is not a DelayedInit subclass. */
    def canBeSupplanted(s: Symbol) =
      s.isParamAccessor && (s.owner == clazz) && !(s.isGetter && s.accessed.isVariable) && !s.isSetter && !s.isVariable &&
      !specializeTypes.possiblySpecialized(s)

    /** As `TypeAdapter.adaptToType`, whether a tree of type `tp` needs no adaptation to `pt`. */
    private def conforms(tp: Type, pt: Type) = (tp eq pt) || tp <:< pt

    /** Field and parameter of each parameter copy, in the order of the class's decls. */
    private[this] val copies = mutable.ListBuffer.empty[(Symbol, Symbol)]

    /**
     * The omittable accessors (`OmittablesHelper`): candidates to which no `Select` refers in the members that stay in
     * the class after the moves, in nested classes or in auxiliary constructors. Nested classes are read as they were
     * before the phase, which gives the same answer: their own rewrites replace only references to their own accessors.
     */
    private def omitted(): collection.Set[Symbol] = {
      val omittables = omittableCandidates(clazz)
      if (omittables.isEmpty) return omittables
      def outerAcc(s: Symbol) = (s.owner eq clazz) && s.isOuterAccessor && omittables(s)
      val outerBodies = mutable.HashMap.empty[Symbol, (FlatBuf, Int)]
      var k = 0
      while (k < m.count) {
        val b = m.buf(k); val s = m.start(k)
        if (b.tag(s) == DEFDEF && outerAcc(sym(b, s))) outerBodies(sym(b, s)) = (b, lastChild(b, s))
        k += 1
      }
      def scan(b: FlatBuf, from: Int, to: Int): Unit = {
        var i = from
        while (i < to && omittables.nonEmpty) {
          if (b.tag(i) == SELECT && omittables(sym(b, i))) {
            val used = sym(b, i)
            omittables -= used
            outerBodies.get(used).foreach { case (ob, r) => scan(ob, r, r + ob.size(r)) }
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
      while (k < m.count && omittables.nonEmpty) {
        val b = m.buf(k); val s = m.start(k)
        (b.tag(s): @annotation.switch) match {
          case DEFDEF =>
            val ms = sym(b, s)
            // The primary constructor and moved trait accessor bodies are not read; an omittable outer accessor's body
            // is read only if the accessor is used.
            if (k != primary && !outerBodies.contains(ms) && !movesTraitAccessor(b, s)) scan(b, s, s + b.size(s))
          case CLASSDEF => scanClass(b, s)
          case _ => // fields keep no initialiser, other statements move into the constructor
        }
        k += 1
      }
      omittables
    }

    private def movesTraitAccessor(b: FlatBuf, s: Int): Boolean = {
      val ms = sym(b, s)
      b.tag(lastChild(b, s)) != EMPTY && clazz.isTrait && ms.isAccessor && !ms.isLazy && !ms.isSpecialized && (ms.isSetter || memoized(ms))
    }

    /** Constant-typed vals are not memoized. */
    private def memoized(s: Symbol) = enteringErasure(!s.info.resultType.isInstanceOf[FoldableConstantType])

    private def lastChild(b: FlatBuf, i: Int): Int = { val e = i + b.size(i); var c = i + 1; var l = c; while (c < e) { l = c; c += b.size(c) }; l }

    /** Members other than constructors in their order, then the primary constructor, then the auxiliary ones. */
    def edit(): Unit = {
      val moved = moves.result()
      val order = new Array[Int](m.count)
      var n = 0; var k = 0; var mv = 0
      while (k < m.count) {
        val b = m.buf(k); val s = m.start(k)
        val isMoved = mv < moved.length && moved(mv) == k
        if (isMoved) mv += 1
        val keep = b.tag(s) match {
          case DEFDEF => val ds = sym(b, s); !ds.isConstructor && !omittable(ds)
          case VALDEF => !omittable(sym(b, s))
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
      if (copies.nonEmpty || moved.length > 0 || fence) rebuildPrimary(moved)
      else { val pb = m.buf(primary); val blk = lastChild(pb, m.start(primary)); statsBuf = pb; statsFrom = blk + 1; statsTo = lastChild(pb, blk) }
      for (e <- empties.result()) emptyMember(e)
      if (omittable.nonEmpty) {
        pass.unlink(clazz, omittable)
        ctorStats.omitted += omittable.size
        if ((exitingPickler(clazz.isAnonymousClass) || clazz.originalOwner.isTerm) && omittable.exists(_.isOuterField) && !refersToOuterParam)
          pass.elideOuterArg(ctor)
      }
      if (!same) { m.select(order, n); ctorStats.reordered += 1 }
    }

    /**
     * The primary constructor's body: the parameter copies, its own statements, then the moved initialisers and
     * statements in template order, then the release fence. A moved val keeps its definition without the initialiser.
     */
    private def rebuildPrimary(moved: Array[Int]): Unit = {
      val pb = m.buf(primary); val ps = m.start(primary)
      val ctor = sym(pb, ps)
      val blk = lastChild(pb, ps); val expr = lastChild(pb, blk)
      val at = store.n
      store.reopen(pb, ps)
      store.copy(pb, ps + 1, blk)
      store.reopen(pb, blk)
      copies.foreach { case (acc, param) => copyParam(acc, param) }
      statsBuf = store; statsFrom = store.n
      store.copy(pb, blk + 1, expr)
      var j = 0
      while (j < moved.length) {
        val b = m.buf(moved(j)); val s = m.start(moved(j))
        if (b.tag(s) == VALDEF) {
          val field = sym(b, s); val rhs = lastChild(b, s)
          val from = store.n
          assign(field, field.pos)(intoConstructor(b, rhs))
          pass.changeOwner(store, from, store.n, field, ctor)
        } else if (b.tag(s) == DEFDEF) {
          val getter = sym(b, s); val rhs = lastChild(b, s); val to = traitAssigns(moved(j))
          val from = store.n
          if (to.isSetter) {
            store.open(APPLY, null, clazz.thisType.memberType(to).resultType, null, to.pos)
            store.open(SELECT, to, clazz.thisType.memberType(to), to.name, null)
            store.leaf(THIS, clazz, clazz.thisType, clazz.name, null)
            store.close()
            intoConstructor(b, rhs)
            store.close()
          } else assign(to, to.pos)(intoConstructor(b, rhs))
          pass.changeOwner(store, from, store.n, getter, ctor)
        } else {
          val from = store.n
          intoConstructor(b, s)
          pass.changeOwner(store, from, store.n, localDummy, ctor)
        }
        j += 1
      }
      statsTo = store.n
      if (fence) { store.leaf(FRESH, null, null, releaseFence, ctor.pos); ctorStats.fences += 1 }
      store.copySubtree(pb, expr)
      store.close()
      store.close()
      m.set(primary, store, at)
      ctorStats.paramCopies += copies.length; ctorStats.moved += moved.length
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
    private def intoConstructor(b: FlatBuf, i: Int): Unit =
      if (clazz.isTrait) store.copySubtree(b, i)
      else {
        paramRefs.clazz = this
        paramRefs.startMember()
        val edits = store.edits
        paramDriver.run(b, i, i + b.size(i), store)
        ctorStats.rewrites += store.edits - edits
      }

    // A new tree's position is on its root row only: the importer gives the children theirs, as `atPos` does for a
    // tree that `typedPos` types.

    /** `this.field = rhs`, with the rows of `rhs` written by `writeRhs`, at the field's position. */
    private def assign(field: Symbol, pos: Position)(writeRhs: => Unit): Unit = {
      store.open(ASSIGN, null, UnitTpe, null, pos)
      store.open(SELECT, field, clazz.thisType.memberType(field), field.name, null)
      store.leaf(THIS, clazz, clazz.thisType, clazz.name, null)
      store.close()
      writeRhs
      store.close()
    }

    private def ident(param: Symbol): Unit = store.leaf(IDENT, param, NoPrefix.memberType(param), param.name, null)

    /** `Constructors.copyParam`: the copy of a parameter to its field, with a null check for an outer parameter. */
    private def copyParam(field: Symbol, param: Symbol): Unit = {
      val pos = field.pos
      if (param.name != nme.OUTER || param.tpe.typeSymbol.isPrimitiveValueClass) assign(field, pos)(ident(param))
      else {
        store.open(IF, null, UnitTpe, null, pos)
        store.open(APPLY, null, BooleanTpe, null, null)
        store.open(SELECT, Object_eq, NoPrefix.memberType(param).memberType(Object_eq), Object_eq.name, null)
        ident(param)
        store.close()
        store.leaf(LITERAL, null, ConstantType(Constant(null)), Constant(null), null)
        store.close()
        store.open(THROW, null, NothingTpe, null, null)
        store.leaf(LITERAL, null, ThrowableTpe, Constant(null), null)
        store.close()
        assign(field, pos)(ident(param))
        store.close()
      }
    }
  }
}
