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

import scala.annotation.switch
import scala.collection.mutable
import scala.tools.nsc.flat.{AttrsOf, Driver, FlatBuf, FlatTrees, Members, MiniPhase, UnitForm, Unsupported}
import scala.tools.nsc.flat.Tags._
import symtab.Flags._

/**
 * Measurement only: delambdafy over flat trees (`-Yflat-delambdafy`). The body rewrites (a `Function` to a lambda
 * factory call, `this` to the `$this` parameter of a lambda body made static, an elided outer argument to null) are
 * hooks of one scan; the boxing bridges are appended to their class's member table. scalac's code builds and types
 * each factory call and bridge, and creates their symbols.
 */
trait FlatDelambdafy { self: Delambdafy =>
  import global._

  private object flatTrees extends FlatTrees {
    val global: self.global.type = self.global
    /** As the tree phase, which rebuilds every template with `Template(parents, self, body)`: no symbol, type or position. */
    override def importTree(b: FlatBuf, i: Int): Tree =
      if (b.tag(i) == TEMPLATE) { val t = super.importTree(b, i).asInstanceOf[Template]; Template(t.parents, t.self, t.body) }
      else super.importTree(b, i)
  }

  private[this] val ownIn = new FlatBuf(1 << 14)
  /** The unit's rows; under `-Yflat-window6` the kept form's export. */
  private[this] var in = ownIn
  private[this] lazy val window: global.flatWindow.type = global.flatWindow
  private def checkOn = window.checkOn
  /** Chunks of the members a hook rewrote, for the current unit. */
  private[this] val store = new FlatBuf(1 << 12)
  /** Chunks of the boxing bridges, for the current unit. */
  private[this] val chunks = new FlatBuf(1 << 10)

  private object dlStats {
    var flatUnits, fallbackUnits, classes, renamed, lambdas, bridges, targetsStatic, targetsSelf, liftedStatic, elided, retyped, copiedMembers, mismatches, writeMismatches = 0
    var flatRows, copiedRows, fallbackRows = 0L
    var exportNs, thisRefsNs, passNs, copyNs, lambdaNs, importNs, treeNs, fallbackNs, phaseNs = 0L
    val reasons = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    def reset(): Unit = {
      flatUnits = 0; fallbackUnits = 0; classes = 0; renamed = 0; lambdas = 0; bridges = 0; targetsStatic = 0; targetsSelf = 0; liftedStatic = 0; elided = 0; retyped = 0; copiedMembers = 0; mismatches = 0; writeMismatches = 0
      flatRows = 0; copiedRows = 0; fallbackRows = 0
      exportNs = 0; thisRefsNs = 0; passNs = 0; copyNs = 0; lambdaNs = 0; importNs = 0; treeNs = 0; fallbackNs = 0; phaseNs = 0
      reasons.clear()
    }
  }

  class FlatPhase(prev: scala.tools.nsc.Phase) extends Phase(prev) {
    override def apply(unit: CompilationUnit): Unit = {
      val t0 = System.nanoTime
      flatApply(unit, this)
      dlStats.phaseNs += System.nanoTime - t0
    }
    override def run(): Unit = {
      dlStats.reset()
      super.run()
      import dlStats._
      def ms(ns: Long) = f"${ns / 1e6}%.1f ms"
      val lines = mutable.ListBuffer(s"delambdafy phase ${ms(phaseNs)}")
      lines += (s"flat delambdafy: $flatUnits units ($flatRows rows, $classes classes) flat, $fallbackUnits units ($fallbackRows rows) fell back; " +
        s"$lambdas lambdas, $bridges bridges appended, $targetsStatic lambda bodies made static ($targetsSelf with a $$this parameter, $retyped rows retyped, $renamed references renamed), $liftedStatic lifted methods made static, $elided outer arguments elided; " +
        s"$copiedMembers members copied ($copiedRows rows); export ${ms(exportNs)}, this-reference analysis ${ms(thisRefsNs)}, flat pass ${ms(passNs)} (of which scan in place ${ms(passNs - copyNs)}, copying scan ${ms(copyNs)}, of which scalac building lambdas ${ms(lambdaNs)}), import ${ms(importNs)}, tree delambdafy of fallback units ${ms(fallbackNs)}" +
        (if (checkOn) s"; tree delambdafy of the flat units ${ms(treeNs)}; $mismatches mismatches, $writeMismatches symbol writes that differ" else ""))
      reasons.toList.sortBy(-_._2).foreach { case (r, n) => lines += s"  fallback: $n x $r" }
      if (window.on && window.isLast(phaseName)) lines += window.report()
      window.log(lines.toList)
    }
  }

  private def sym(b: FlatBuf, i: Int): Symbol = b.sym(i).asInstanceOf[Symbol]

  private def flatApply(unit: CompilationUnit, ph: scala.tools.nsc.Phase): Unit = {
    import dlStats._
    store.n = 0; chunks.n = 0
    val t0 = System.nanoTime
    val classRows = mutable.ArrayBuffer.empty[(Members, Int)]
    var form: UnitForm = null
    try {
      if (window.six) {
        form = window.formOf(unit); in = form.buf
        if (form.classesInMembers > 0) throw new Unsupported("class inside a member")
      } else {
        in = ownIn; in.n = 0
        flatTrees.exportTree(unit.body, in)
        if (in.tag(0) != PACKAGEDEF || Members.of(in, 0) == null) throw new Unsupported("unit is not a package")
        if (flatTrees.classesInMembers > 0) throw new Unsupported("class inside a member")
      }
      collectClasses(in, 0, classRows)
    } catch {
      case u: Unsupported =>
        exportNs += System.nanoTime - t0
        fallbackUnits += 1; fallbackRows += in.n; reasons(u.reason) += 1
        val t = System.nanoTime
        if (window.six) window.release(unit)
        newTransformer(unit).transformUnit(unit)
        fallbackNs += System.nanoTime - t
        return
    }
    val exported = in.n
    val t1 = System.nanoTime
    exportNs += t1 - t0

    // Under the check the tree phase runs first and makes the symbol writes; the flat pass then compares its own with them.
    val check = checkOn
    val firstId = global.getCurrentSymbolIdCount + 1
    val pass = new UnitPass(unit, check)
    pass.snapshot(classRows)
    val expected = if (check) newTransformer(unit).transform(unit.body) else null
    val t2 = System.nanoTime
    treeNs += t2 - t1
    pass.thisRefsIfNeeded()
    classRows.foreach { case (pkg, k) => pass.cls(pkg.buf(k), pkg.start(k)) }
    val t3 = System.nanoTime
    passNs += t3 - t2
    val result = if (form ne null) window.finish(unit, form, ph, flatTrees) else flatTrees.importTree(in, 0)
    importNs += System.nanoTime - t3
    flatUnits += 1; flatRows += exported
    if (check) {
      val d = new NewSymbolDiff(firstId).diff(result, expected)
      if (d != null) { mismatches += 1; reporter.error(NoPosition, s"flat delambdafy mismatch in ${unit.source}: $d") }
      pass.checkWrites()
    }
    if (result ne null) unit.body = result
  }

  /** The current tree of the subtree at row `i` of `b`: under the window its rows may have changed since it was exported. */
  private def current(b: FlatBuf, i: Int): Tree = b.orig(i) match {
    case t: Tree if (b.flags(i) & FlatBuf.DIRTY) == 0 => t
    case _ => flatTrees.importTree(b, i)
  }

  /** The classes of the package at row `i` of `b` and of the packages in it, in tree order, as (table, index). */
  private def collectClasses(b: FlatBuf, i: Int, acc: mutable.ArrayBuffer[(Members, Int)]): Unit = {
    val pkg = Members.of(b, i)
    var k = 0
    while (k < pkg.count) {
      val mb = pkg.buf(k); val s = pkg.start(k)
      mb.tag(s) match {
        case PACKAGEDEF => collectClasses(mb, s, acc)
        case CLASSDEF   =>
          val m = Members.of(mb, s)
          if (m == null) throw new Unsupported("class without a member table")
          var j = 0
          while (j < m.count) { if (m.buf(j).tag(m.start(j)) == CLASSDEF) throw new Unsupported("class nested in a class"); j += 1 }
          acc += ((pkg, k))
        case _ =>
      }
      k += 1
    }
  }

  private final class UnitPass(unit: CompilationUnit, check: Boolean) {
    import dlStats._
    val tr = new DelambdafyTransformer(unit)
    tr.enterBridges = !check
    private[this] val mini = new DelambdafyMini(this)
    private[this] val driver = new Driver(mini)

    /** Whether each member method that is a lambda body or lifted was static at the phase's start. */
    private[this] val wasStaticAtStart = mutable.HashMap.empty[Symbol, Boolean]
    private def wasStatic(d: Symbol): Boolean = wasStaticAtStart.getOrElse(d, d.hasFlag(STATIC))

    def snapshot(classRows: mutable.ArrayBuffer[(Members, Int)]): Unit = classRows.foreach { case (pkg, k) =>
      val m = Members.of(pkg.buf(k), pkg.start(k))
      var j = 0
      while (j < m.count) {
        val mb = m.buf(j); val s = m.start(j)
        if (mb.tag(s) == DEFDEF) { val d = sym(mb, s); if (d.isDelambdafyTarget || d.isLiftedMethod) wasStaticAtStart(d) = d.hasFlag(STATIC) }
        j += 1
      }
    }

    // ---- Symbol writes, made in the tree phase's order, or under the check recorded and compared ----

    /** Lambda bodies made static with a `$this` parameter, and the parameter. */
    val staticized = new java.util.IdentityHashMap[Symbol, Symbol]
    private[this] val madeStatic = mutable.LinkedHashSet.empty[Symbol]
    private[this] val liftedMade = mutable.LinkedHashSet.empty[Symbol]
    private[this] val bridgeSyms = mutable.ArrayBuffer.empty[Symbol]

    /** A lambda body that refers to `this` becomes static with an explicit `$this` parameter: the symbol half of `gen.mkStatic`. */
    private def staticize(d: Symbol): Unit = {
      assert(!d.hasFlag(SYNCHRONIZED), d.defString)
      if (!check) { d.setName(d.name); d.setFlag(STATIC) }
      val selfParam = d.newSyntheticValueParam(d.owner.typeConstructor, nme.SELF).setFlag(ARTIFACT)
      if (!check) d.updateInfo(d.info match {
        case mt @ MethodType(params, res) => copyMethodType(mt, selfParam :: params, res)
        case x                            => throw new MatchError(x)
      })
      staticized.put(d, selfParam); targetsStatic += 1; targetsSelf += 1
    }
    private def makeStatic(d: Symbol): Unit = { if (!check) d.setFlag(STATIC); madeStatic += d; targetsStatic += 1 }

    /** scala/bug#9390: a lifted method that does not refer to `this` is static. Idempotent, as a redone member enters its definitions twice. */
    def lifted(d: Symbol): Unit =
      if (d.isLiftedMethod && !d.isDelambdafyTarget && !wasStatic(d) && !refsThis(d)) {
        if (!check) { d.setFlag(STATIC); d.removeAttachment[mixer.NeedStaticImpl.type] }
        if (liftedMade.add(d)) liftedStatic += 1
      }

    def checkWrites(): Unit = {
      def bad(what: String): Unit = { writeMismatches += 1; reporter.error(NoPosition, s"flat delambdafy symbol write mismatch in ${unit.source}: $what") }
      madeStatic.foreach(d => if (!d.hasFlag(STATIC)) bad(s"$d is not static"))
      staticized.forEach { (d, sp) =>
        d.info.params match {
          case p :: _ if d.hasFlag(STATIC) && p.name == sp.name && p.flags == sp.flags && p.info =:= sp.info =>
          case ps => bad(s"$d has parameters $ps")
        }
      }
      liftedMade.foreach(d => if (!d.hasFlag(STATIC) || d.hasAttachment[mixer.NeedStaticImpl.type]) bad(s"lifted $d not made static"))
      wasStaticAtStart.foreach { case (d, st) =>
        if (!st && d.hasFlag(STATIC) && !madeStatic(d) && !staticized.containsKey(d) && !liftedMade(d)) bad(s"$d made static by the tree phase only")
      }
      bridgeSyms.foreach(b => if (b.owner.info.decls.lookup(b.name) == NoSymbol) bad(s"bridge $b not entered"))
    }

    // ---- Which methods refer to `this`: `ThisReferringMethodsTraverser` over the rows ----

    private[this] var thisRefs: mutable.Set[Symbol] = null
    def refsThis(d: Symbol): Boolean = { if (thisRefs eq null) computeThisRefs(); thisRefs(d) }
    /** The tree phase computes the set when a member needs it; that is when a lambda body or lifted method is not yet static. */
    def thisRefsIfNeeded(): Unit = if (wasStaticAtStart.valuesIterator.exists(!_)) computeThisRefs()

    private def computeThisRefs(): Unit = {
      val t0 = System.nanoTime
      val refs = mutable.Set.empty[Symbol]
      val liftedRefs = mutable.Map.empty[Symbol, mutable.Set[Symbol]]
      var cur: Symbol = NoSymbol
      def note(callee: Symbol): Unit = if (cur.exists) liftedRefs.getOrElseUpdate(cur, mutable.Set()) += callee
      def table(m: Members): Unit = { var k = 0; while (k < m.count) { trav(m.buf(k), m.start(k)); k += 1 } }
      def kids(b: FlatBuf, from: Int, end: Int): Unit = { var c = from; while (c < end) { trav(b, c); c += b.size(c) } }
      def trav(b: FlatBuf, i: Int): Unit = {
        val end = i + b.size(i)
        (b.tag(i): @switch) match {
          case PACKAGEDEF => table(Members.of(b, i))
          case CLASSDEF =>
            if (sym(b, i).isTopLevel) {
              // Parents and self, then the statements from the member table.
              val t = i + 1; var c = t + 1; var k = b.n1(t)
              while (k >= 0) { trav(b, c); c += b.size(c); k -= 1 }
              table(Members.of(b, i))
            }
          case DEFDEF =>
            val d = sym(b, i)
            if (d.hasFlag(SYNCHRONIZED)) refs += d
            else if (d.isDelambdafyTarget || d.isLiftedMethod) {
              if (cur.exists) devWarning("Found a def within a def at a phase where defs are expected to be flattened out.")
              cur = d; kids(b, i + 1, end); cur = NoSymbol
            }
          case FUNCTION =>
            if (cur.exists) note(sym(b, funBody(b, i) + 1))
          case APPLY =>
            val f = i + 1; val args = f + b.size(f); val fs = sym(b, f)
            if (b.tag(f) == SELECT && b.tag(f + 1) == THIS && fs.isLiftedMethod) { note(fs); kids(b, args, end) }
            else if (args < end && (fs ne null) && fs.isConstructor && shouldElideOuterArg(fs, current(b, args))) {
              trav(b, f); kids(b, args + b.size(args), end)
            }
            else kids(b, f, end)
          case THIS =>
            if (cur.exists && (sym(b, i) eq cur.enclClass)) refs += cur
          case _ => kids(b, i + 1, end)
        }
      }
      trav(in, 0)
      def refersToThis(symbol: Symbol): Boolean = {
        val seen = mutable.Set[Symbol]()
        def loop(symbol: Symbol): Boolean =
          if (seen(symbol)) false
          else {
            seen += symbol
            refs(symbol) || (liftedRefs.contains(symbol) && liftedRefs(symbol).exists(loop)) && { refs += symbol; true }
          }
        loop(symbol)
      }
      liftedRefs.keys.foreach(refersToThis)
      thisRefs = refs
      thisRefsNs += System.nanoTime - t0
    }

    // ---- Per class ----

    def cls(b: FlatBuf, s: Int): Unit = {
      val clazz = sym(b, s)
      val m = Members.of(b, s)
      // The template's lambda bodies become static before any member is transformed.
      var k = 0
      while (k < m.count) {
        val mb = m.buf(k); val ms = m.start(k)
        if (mb.tag(ms) == DEFDEF) {
          val d = sym(mb, ms)
          if (d.isDelambdafyTarget) { if (!wasStatic(d) && refsThis(d)) staticize(d) else makeStatic(d) }
        }
        k += 1
      }
      mini.startClass(clazz, sym(b, s + 1))
      val redoNs0 = driver.redoNs; val redone0 = driver.redoneMembers; val redoneRows0 = driver.redoneRows
      driver.scanUnit(b, s, store)
      copyNs += driver.redoNs - redoNs0; copiedMembers += driver.redoneMembers - redone0; copiedRows += driver.redoneRows - redoneRows0
      if (tr.boxingBridgeMethods.nonEmpty) {
        tr.boxingBridgeMethods.foreach { t =>
          val at = chunks.n; flatTrees.exportTree(t, chunks); m.add(chunks, at)
          bridgeSyms += t.symbol; bridges += 1
        }
        tr.boxingBridgeMethods.clear()
      }
      classes += 1
    }

    // ---- Rewrites, called by the mini-phase on complete subtrees of the output ----

    /** `(args) => target(...)`  ~>  the lambda factory call scalac builds, with free variables read from the rows. */
    def lambda(o: FlatBuf, i: Int, owner: Symbol): Unit = {
      val t0 = System.nanoTime
      // Only the function's attributes and parameters are read, and no earlier phase changes them.
      val fun = o.orig(i) match { case f: Function => f case _ => current(o, i).asInstanceOf[Function] }
      val end = i + o.size(i)
      val body = funBody(o, i)
      if (o.tag(body) != APPLY) abort(s"could not understand function with tree $fun")
      val target = sym(o, body + 1)
      // `FreeVarTraverser`: definitions are visited before the references that follow them in pre-order.
      val declared = mutable.HashSet.empty[Symbol]; val free = mutable.LinkedHashSet.empty[Symbol]
      var r = i
      while (r < end) {
        (o.tag(r): @switch) match {
          case VALDEF | BIND => declared += sym(o, r)
          case IDENT =>
            val s = sym(o, r)
            if ((s ne null) && s != NoSymbol && s.isLocalToBlock && s.isTerm && !s.isMethod && !declared(s)) free += s
          case _ =>
        }
        r += 1
      }
      val res = tr.atOwner(owner)(tr.transformFunction(fun, target, free))
      o.detach(i)
      flatTrees.exportTree(res, o)
      lambdas += 1
      lambdaNs += System.nanoTime - t0
    }

    /** The lambda body at row `i` made static: `$this` first among its parameters. */
    def addSelfParam(o: FlatBuf, i: Int, selfParam: Symbol): Unit = {
      val s = o.detach(i)
      o.reopen(s, 0); o.copySubtree(s, 1)
      flatTrees.exportTree(ValDef(selfParam), o)
      o.copy(s, 1 + s.size(1), s.n); o.close()
    }

    /** As `ThisSubstituter`, which retypes every tree of the body in place before replacing `this`. */
    def retype(b: FlatBuf, i: Int, clazz: Symbol, selfTpe: Type): Unit = {
      val end = i + b.size(i)
      var r = lastChild(b, i)
      while (r < end) {
        b.orig(r) match {
          case t: Tree =>
            val before = t.tpe
            t.modifyType(_.substThis(clazz, selfTpe))
            if (t.tpe ne before) { b.tpe(r) = t.tpe; retyped += 1 }
          case _ =>
            // A row an earlier phase of the window built: its type is the column.
            b.tpe(r) match {
              case tp: Type => val nt = tp.substThis(clazz, selfTpe); if (nt ne tp) { b.tpe(r) = nt; retyped += 1 }
              case _ =>
            }
        }
        r += 1
      }
    }

    /**
     * In a lambda body made static, a reference takes its symbol's current name, as `TreeSymSubstituter` renames
     * every reference it visits (`gen.mkStatic` substitutes the parameters, though they stay the same).
     */
    def rename(o: FlatBuf, i: Int): Unit = o.sym(i) match {
      case s: Symbol if s != NoSymbol && (o.aux(i) ne s.name) =>
        val t = o.orig(i) match { case t: Tree => t case _ => current(o, i) }
        if (o.tag(i) == IDENT) {
          val tp = o.tpe(i)
          o.detach(i)
          o.leaf(IDENT, s, tp, s.name, new AttrsOf(t))
        } else {
          val sc = o.detach(i)
          val r = o.reopen(sc, 0); o.aux(r) = s.name; o.orig(r) = new AttrsOf(t)
          o.copy(sc, 1, sc.n); o.close()
        }
        renamed += 1
      case _ =>
    }

    /** `new C(outer, ...)` where the outer argument is not needed  ~>  `new C(null, ...)`. */
    def elideOuter(o: FlatBuf, i: Int): Unit = {
      val f = i + 1
      o.sym(f) match {
        case fs: Symbol if fs.isConstructor && fs.hasAttachment[OuterArgCanBeElided.type] =>
          val a = f + o.size(f)
          if (a < i + o.size(i)) {
            val outer = o.orig(a) match {
              case t: Tree if (o.flags(a) & FlatBuf.DIRTY) == 0 => t
              case _ => flatTrees.importTree(o, a)
            }
            if (shouldElideOuterArg(fs, outer)) {
              val zero = gen.mkZero(outer.tpe)
              val ra = a - i
              val s = o.detach(i)
              o.reopen(s, 0); o.copySubtree(s, 1); flatTrees.exportTree(zero, o); o.copy(s, ra + s.size(ra), s.n); o.close()
              elided += 1
            }
          }
        case _ =>
      }
    }
  }

  private def lastChild(b: FlatBuf, i: Int): Int = { val e = i + b.size(i); var c = i + 1; var l = c; while (c < e) { l = c; c += b.size(c) }; l }
  /** The body of the FUNCTION at row `i`: its last child. */
  private def funBody(b: FlatBuf, i: Int): Int = lastChild(b, i)

  /** Owners as the tree phase's `OwnerStackTransformer` enters them, and the hooks of the body rewrites. */
  private final class DelambdafyMini(pass: UnitPass) extends MiniPhase {
    onEnter(DEFDEF, VALDEF, FUNCTION)
    onLeave(DEFDEF, VALDEF, FUNCTION, THIS, APPLY, IDENT, SELECT)

    private[this] var owners = new Array[Symbol](16)
    private[this] var depth = 0
    private[this] var clazz: Symbol = NoSymbol
    /** The owner of a template statement that is not a definition. */
    private[this] var localDummy: Symbol = NoSymbol
    /** The `$this` parameter of the member being scanned if it is a lambda body made static, else null. */
    private[this] var selfParam: Symbol = null
    private[this] var selfTpe: Type = null

    def startClass(c: Symbol, dummy: Symbol): Unit = { clazz = c; localDummy = dummy }
    override def startMember(): Unit = { depth = 0; selfParam = null; selfTpe = null }

    private def push(s: Symbol): Unit = {
      if (depth == owners.length) owners = java.util.Arrays.copyOf(owners, depth * 2)
      owners(depth) = s; depth += 1
    }
    private def owner: Symbol = if (depth == 0) localDummy else owners(depth - 1)

    override def enter(in: FlatBuf, i: Int): Unit = (in.tag(i): @switch) match {
      case DEFDEF =>
        val d = sym(in, i)
        if (depth == 0) {
          val sp = pass.staticized.get(d)
          if (sp != null) {
            if (in.frozen) throw FlatBuf.NEEDS_COPY
            selfParam = sp; selfTpe = sp.tpeHK
            pass.retype(in, i, clazz, selfTpe)
          }
        }
        pass.lifted(d)
        push(d)
      case VALDEF => push(sym(in, i))
      case FUNCTION =>
        // Symbols are created only in the copying scan, which runs once per member.
        if (in.frozen) throw FlatBuf.NEEDS_COPY
        push(sym(in, i))
      case _ =>
    }

    override def leave(o: FlatBuf, i: Int): Unit = (o.tag(i): @switch) match {
      case DEFDEF =>
        depth -= 1
        if (depth == 0 && (selfParam ne null)) pass.addSelfParam(o, i, selfParam)
      case VALDEF => depth -= 1
      case FUNCTION =>
        depth -= 1
        pass.lambda(o, i, owner)
      case THIS =>
        if ((selfParam ne null) && (o.sym(i) eq clazz)) {
          o.detach(i)
          o.leaf(IDENT, selfParam, selfTpe, selfParam.name, null)
        }
      case APPLY => pass.elideOuter(o, i)
      case IDENT | SELECT => if (selfParam ne null) pass.rename(o, i)
      case _ =>
    }
  }

  /** As `FlatTrees.diff`, but a symbol created since `firstId` matches the one at the same place in the other tree, and lambda factory calls' attachments are compared. */
  private final class NewSymbolDiff(firstId: Int) {
    private[this] val map = mutable.HashMap.empty[Symbol, Symbol]
    private def isNew(s: Symbol) = s != null && s != NoSymbol && s.id >= firstId
    def sameSym(x: Symbol, y: Symbol): Boolean = (x eq y) || isNew(x) && isNew(y) && (map.get(x) match {
      case Some(z) => z eq y
      case None =>
        map(x) = y
        x.name == y.name && x.flags == y.flags && sameSym(x.owner, y.owner) && sameType(x.info, y.info) && x.pos == y.pos
    })
    def sameType(x: Type, y: Type): Boolean = (x eq y) || x != null && y != null && (x =:= y)
    private def sameLmf(a: Tree, b: Tree): Boolean = (a.attachments.get[LambdaMetaFactoryCapable], b.attachments.get[LambdaMetaFactoryCapable]) match {
      case (None, None) => true
      case (Some(x), Some(y)) =>
        sameSym(x.lambdaTarget, y.lambdaTarget) && x.arity == y.arity && (x.functionalInterface eq y.functionalInterface) &&
          (x.sam eq y.sam) && x.bridges == y.bridges && x.isSerializable == y.isSerializable
      case _ => false
    }
    def diff(a: Tree, b: Tree): String =
      if (a eq b) null
      else if (a.getClass ne b.getClass) s"${a.shortClass} vs ${b.shortClass}: $a vs $b"
      else if (!sameSym(a.symbol, b.symbol)) s"symbol of ${a.shortClass}: ${a.symbol} vs ${b.symbol} in $a"
      else if (!sameType(a.tpe, b.tpe)) s"type of ${a.shortClass}: ${a.tpe} vs ${b.tpe} in $a"
      else if (a.pos != b.pos) s"position of ${a.shortClass}: ${a.pos} vs ${b.pos} in $a"
      else if (!sameLmf(a, b)) s"lambda factory attachment of $a"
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
}
