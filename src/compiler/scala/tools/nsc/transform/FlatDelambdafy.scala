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
import scala.tools.nsc.flat.{AttrsOf, Driver, FlatBuf, FlatTrees, FusedPhase, Members, MiniPhase, PosAttachment, UnitForm, Unsupported}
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
      if (b.tag(i) == TEMPLATE) {
        val t = if (unchanged(b, i)) b.orig(i).asInstanceOf[Template] else super.importTree(b, i).asInstanceOf[Template]
        Template(t.parents, t.self, t.body)
      }
      else super.importTree(b, i)

    /** Whether the template at row `i` is the tree it was exported from: its table and its header rows unchanged. */
    private def unchanged(b: FlatBuf, i: Int): Boolean = b.aux(i) match {
      case m: Members if !m.changed && b.orig(i).isInstanceOf[Template] && (b.flags(i) & FlatBuf.DIRTY) == 0 =>
        var c = i + 1; var k = b.n1(i)
        while (k >= 0) {
          if ((b.flags(c) & FlatBuf.DIRTY) != 0 || !b.orig(c).isInstanceOf[Tree]) return false
          c += b.size(c); k -= 1
        }
        var j = 0
        while (j < m.count) { if (Driver.isStructural(m.buf(j), m.start(j))) return false; j += 1 }
        true
      case _ => false
    }
  }

  private[this] val ownIn = new FlatBuf(1 << 14)
  /** The unit's rows; under `-Yflat-window6` the kept form's export. */
  private[this] var in = ownIn
  private[this] lazy val window: global.flatWindow.type = global.flatWindow
  private def checkOn = window.checkOn
  /** Chunks of the members a hook rewrote, for the current unit. */
  private[this] val store = new FlatBuf(1 << 12)
  /** The abstract method of each built-in function interface, for the run. */
  private[this] val sams = new java.util.IdentityHashMap[Symbol, Symbol]
  /** A lambda body made static, as the mini-phase's hooks redo it. */
  private[this] val redoBuf = new FlatBuf(1 << 10)
  /** Chunks of the boxing bridges, for the current unit. */
  private[this] val chunks = new FlatBuf(1 << 10)

  /** `-Yflat-delambdafy` and `-Yflat-check`, or the system properties `scalac.flat.delambdafy` and `scalac.flat.check` for test runners that do not pass options through. */
  protected def flatDelambdafyOn: Boolean = settings.YflatDelambdafy.value || global.flatWindow.six || java.lang.Boolean.getBoolean("scalac.flat.delambdafy")
  private def flatCheckOn: Boolean = checkOn || java.lang.Boolean.getBoolean("scalac.flat.check")

  private object dlStats {
    var flatUnits, fallbackUnits, classes, renamed, lambdas, bridges, targetsStatic, targetsSelf, liftedStatic, elided, retyped, copiedMembers, mismatches, writeMismatches = 0
    var members, membersWithSites, rowLambdas, bridgedRowLambdas = 0
    val lambdaReasons = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    var flatRows, copiedRows, fallbackRows, visitedRows, blockRows, pathRows = 0L
    var exportNs, thisRefsNs, passNs, copyNs, lambdaNs, importNs, treeNs, fallbackNs, phaseNs = 0L
    val reasons = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    def reset(): Unit = {
      flatUnits = 0; fallbackUnits = 0; classes = 0; renamed = 0; lambdas = 0; bridges = 0; targetsStatic = 0; targetsSelf = 0; liftedStatic = 0; elided = 0; retyped = 0; copiedMembers = 0; mismatches = 0; writeMismatches = 0
      members = 0; membersWithSites = 0; rowLambdas = 0; bridgedRowLambdas = 0; lambdaReasons.clear()
      flatRows = 0; copiedRows = 0; fallbackRows = 0; visitedRows = 0; blockRows = 0; pathRows = 0
      exportNs = 0; thisRefsNs = 0; passNs = 0; copyNs = 0; lambdaNs = 0; importNs = 0; treeNs = 0; fallbackNs = 0; phaseNs = 0
      reasons.clear()
    }
  }

  class FlatPhase(prev: scala.tools.nsc.Phase) extends Phase(prev) with FusedPhase {
    override def apply(unit: CompilationUnit): Unit = {
      val t0 = System.nanoTime
      flatApply(unit, this)
      dlStats.phaseNs += System.nanoTime - t0
    }
    override def run(): Unit = window.runPhase(this)(super.run())
    def begin(): Unit = {
      dlStats.reset()
      sams.clear()
      prepared = null; par.units = 0; par.ns = 0; par.mainThread = 0
      if (window.flatThreads > 0) window.census.measure("delambdafy: pre-scan (threads)")(prescanInParallel(window.flatThreads))
    }
    def end(): Unit = {
      sams.clear()
      val parLine = if (prepared eq null) Nil else List(f"flat threads: delambdafy pre-scanned ${par.units} units on ${window.flatThreads} threads in ${par.ns / 1e6}%.2f ms; ${par.mainThread} left to the phase (an outer argument without a tree)")
      prepared = null
      import dlStats._
      def ms(ns: Long) = f"${ns / 1e6}%.1f ms"
      val lines = new mutable.ListBuffer[String]
      lines += s"delambdafy phase ${ms(phaseNs)}"
      lines += (s"flat delambdafy: $flatUnits units ($flatRows rows, $classes classes) flat, $fallbackUnits units ($fallbackRows rows) fell back; " +
        s"$lambdas lambdas, $bridges bridges appended, $targetsStatic lambda bodies made static ($targetsSelf with a $$this parameter, $retyped rows retyped, $renamed references renamed), $liftedStatic lifted methods made static, $elided outer arguments elided; " +
        s"pre-scan visited $visitedRows rows of $members members, $membersWithSites with a rewrite; $copiedMembers members copied ($copiedRows rows: $blockRows copied in blocks, $pathRows one by one); " +
        s"export ${ms(exportNs)}, pre-scan (this-reference analysis and sites) ${ms(thisRefsNs)}, flat pass ${ms(passNs)} (of which per class ${ms(passNs - copyNs)}, copying ${ms(copyNs)}, of which scalac building lambdas ${ms(lambdaNs)}), import ${ms(importNs)}, tree delambdafy of fallback units ${ms(fallbackNs)}" +
        (if (checkOn) s"; tree delambdafy of the flat units ${ms(treeNs)}; $mismatches mismatches, $writeMismatches symbol writes that differ" else ""))
      reasons.toList.sortBy(-_._2).foreach { case (r, n) => lines += s"  fallback: $n x $r" }
      lines += (s"flat delambdafy: $rowLambdas of $lambdas lambda factory calls written as rows ($bridgedRowLambdas with a boxing bridge built by scalac)" + lambdaReasons.toList.sortBy(-_._2).map { case (r, n) => s"; $n built by scalac: $r" }.mkString)
      if (window.on && window.isLast(phaseName)) lines += window.report()
      lines ++= parLine
      window.log(lines.toList)
    }
  }

  /** Per unit with a kept form, its pass with the pre-scan made (`-Yflat-threads`); null when not pre-scanned in parallel. */
  private[this] var prepared: java.util.IdentityHashMap[CompilationUnit, UnitPass] = null
  private object par { var units, mainThread = 0; var ns = 0L }

  /**
   * Makes the pass of every unit with a kept form here and runs its pre-scan on `n` threads, before the phase's first
   * unit. The pre-scan reads rows and symbols and writes only its pass; one that would import a row (an outer argument
   * without a tree) is left to the phase, as is one that throws.
   */
  private def prescanInParallel(n: Int): Unit = {
    val units = currentRun.units.toArray
    val todo = mutable.ArrayBuffer.empty[(CompilationUnit, mutable.ArrayBuffer[(Members, Int)], UnitPass, Long)]
    units.foreach { u =>
      val f = window.kept(u)
      if ((f ne null) && !u.isJava && f.classesInMembers == 0) {
        val classRows = mutable.ArrayBuffer.empty[(Members, Int)]
        try { collectClasses(f.buf, 0, classRows); todo += ((u, classRows, new UnitPass(u, checkOn), f.buf.n.toLong)) }
        catch { case _: Unsupported => }
      }
    }
    val t0 = System.nanoTime
    val ok = window.inParallel(todo.length, i => todo(i)._4) { i =>
      val (_, classRows, pass, _) = todo(i)
      pass.parallel = true
      try { pass.prescan(classRows); true }
      catch { case e: VirtualMachineError => throw e case _: Throwable => false }
      finally pass.parallel = false
    }
    par.ns = System.nanoTime - t0
    prepared = new java.util.IdentityHashMap
    var i = 0
    while (i < todo.length) {
      if (ok(i)) { prepared.put(todo(i)._1, todo(i)._3); par.units += 1 } else par.mainThread += 1
      i += 1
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
    val ready = if (prepared ne null) prepared.remove(unit) else null
    val pass = if (ready ne null) ready else new UnitPass(unit, check)
    try { if (ready eq null) window.census.measure("delambdafy: pre-scan")(pass.prescan(classRows)); pass.flushPrescanStats() }
    catch {
      case u: Unsupported =>
        fallbackUnits += 1; fallbackRows += in.n; reasons(u.reason) += 1
        val t = System.nanoTime
        newTransformer(unit).transformUnit(unit)
        fallbackNs += System.nanoTime - t
        return
    }
    val t1a = System.nanoTime
    thisRefsNs += t1a - t1
    val expected = if (check) newTransformer(unit).transform(unit.body) else null
    val t2 = System.nanoTime
    treeNs += t2 - t1a
    window.census.measure("delambdafy: flat pass")(classRows.foreach { case (pkg, k) => pass.cls(pkg.buf(k), pkg.start(k)) })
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

    /**
     * Under the check, whether each member method that is a lambda body or lifted was static at the phase's start, as
     * the tree phase has run by the time the flat pass reads the flags. Without it, the flags read are those at the
     * start: each is read before the pass writes it.
     */
    private[this] val wasStaticAtStart = mutable.HashMap.empty[Symbol, Boolean]
    private def wasStatic(d: Symbol): Boolean = if (check) wasStaticAtStart.getOrElse(d, d.hasFlag(STATIC)) else d.hasFlag(STATIC)

    // ---- Pre-scan: which methods refer to `this`, and the rows each member rewrites ----

    /**
     * The rows of each member's rewrites (a `FUNCTION`, or an `APPLY` whose outer argument is elided), in class,
     * member and row order. Member `k` of a class has `sites(siteIndex(k))` until `sites(siteIndex(k + 1))`.
     */
    private[this] var sites = new Array[Int](256)
    private[this] var nSites = 0
    /** Per class, in `classRows` order: the index of each member's sites, and its kind. */
    private[this] val siteIndexes = mutable.ArrayBuffer.empty[Array[Int]]
    private[this] val memberKinds = mutable.ArrayBuffer.empty[Array[Byte]]
    private[this] var visited = 0

    /**
     * One scan of every member, before any class is transformed: the snapshot of `STATIC` flags, the facts of
     * `ThisReferringMethodsTraverser` (from lambda bodies and lifted methods only, the members where it notes any) and
     * the rewrite sites. Only rows of the tags these need are visited.
     */
    def prescan(classRows: mutable.ArrayBuffer[(Members, Int)]): Unit = {
      visited = 0
      classRows.foreach { case (pkg, k) =>
        val m = Members.of(pkg.buf(k), pkg.start(k))
        val n = m.count
        val idx = new Array[Int](n + 1)
        val kinds = new Array[Byte](n)
        var j = 0
        while (j < n) {
          idx(j) = nSites
          val mb = m.buf(j); val s = m.start(j)
          var cur: Symbol = null
          if (mb.tag(s) == DEFDEF) {
            val d = sym(mb, s)
            val kind = if (d.isDelambdafyTarget) TargetKind else if (d.isLiftedMethod) LiftedKind else 0
            kinds(j) = kind.toByte
            if (kind != 0 && check) wasStaticAtStart(d) = d.hasFlag(STATIC)
            if (d.hasFlag(SYNCHRONIZED)) refs += d
            else if (kind != 0) cur = d
          }
          scanMember(mb, s, cur)
          if (idx(j) != nSites) prescanSites += 1
          j += 1
        }
        idx(n) = nSites
        siteIndexes += idx; memberKinds += kinds
        prescanMembers += n
      }
    }

    private[this] var prescanSites, prescanMembers = 0
    /** While the pre-scan runs on another thread: it may not import a row. */
    var parallel = false
    /** Adds the pre-scan's counts to the phase's, on the phase's thread. */
    def flushPrescanStats(): Unit = { membersWithSites += prescanSites; members += prescanMembers; visitedRows += visited }

    /**
     * A constructor call `APPLY(SELECT(q, <init>), ...)` is found at its qualifier `q`, a `NEW`, `SUPER` or `THIS`, and
     * a call of a lifted method `APPLY(SELECT(THIS, m), ...)` at its `THIS`: the three rows are consecutive in
     * pre-order, and these tags are much rarer than `APPLY`.
     */
    private[this] final val SitesMask = 1 << FUNCTION | 1 << NEW | 1 << SUPER | 1 << THIS | 1 << DEFDEF

    /** Records the sites of the member at row `s` of `b`, and if `cur` is not null, the analysis facts of the method `cur`. */
    private def scanMember(b: FlatBuf, s: Int, cur: Symbol): Unit = {
      val end = s + b.size(s)
      val tag = b.tag
      val encl = if (cur ne null) cur.enclClass else null
      val ctor = nme.CONSTRUCTOR
      // `THIS` rows are needed for the analysis, and for a call of another constructor, which only a constructor makes.
      val mask = if ((cur ne null) || tag(s) == DEFDEF && (b.aux(s) eq ctor)) SitesMask else SitesMask & ~(1 << THIS)
      var base = s; var skipTo = s
      while (base < end) {
        val lim = Math.min(end, base + 64)
        var bits = Driver.rowsIn(tag, mask, base, lim)
        while (bits != 0) {
          val i = base + java.lang.Long.numberOfTrailingZeros(bits)
          bits &= bits - 1
          if (i >= skipTo) {
            visited += 1
            val t = tag(i)
            // The row is the qualifier of a selection that is the function of an application.
            val qualOfFun = t != FUNCTION && t != DEFDEF && i - 2 >= s && tag(i - 1) == SELECT && tag(i - 2) == APPLY
            if (qualOfFun && (b.aux(i - 1) eq ctor) && elidable(b, i - 2)) {
              // The function's other rows and the elided outer argument are neither analysed nor rewritten.
              addSite(i - 2); val a = i - 1 + b.size(i - 1); skipTo = a + b.size(a)
            } else (t: @switch) match {
              case FUNCTION =>
                // Not drilled into: its body is a call of the lambda body, and the tree phase replaces it whole.
                addSite(i)
                if (cur ne null) note(cur, sym(b, funBody(b, i) + 1))
                skipTo = i + b.size(i)
              case THIS =>
                if (cur ne null) {
                  if (qualOfFun && sym(b, i - 1).isLiftedMethod) note(cur, sym(b, i - 1))
                  else if (sym(b, i) eq encl) refs += cur
                }
              case DEFDEF => if (i != s) throw new Unsupported("method inside a member")
              case _ =>
            }
          }
        }
        base = if (skipTo > lim) skipTo else lim
      }
    }

    private def addSite(i: Int): Unit = {
      if (nSites == sites.length) sites = java.util.Arrays.copyOf(sites, nSites * 2)
      sites(nSites) = i; nSites += 1
    }

    /** Whether the `APPLY` at row `i` is a constructor call whose outer argument the tree phase replaces by null. */
    private def elidable(b: FlatBuf, i: Int): Boolean = {
      val f = i + 1
      b.sym(f) match {
        case fs: Symbol if fs.isConstructor && fs.hasAttachment[OuterArgCanBeElided.type] =>
          val a = f + b.size(f)
          a < i + b.size(i) && shouldElideOuterArg(fs, outerTree(b, a))
        case _ => false
      }
    }
    private def outerTree(b: FlatBuf, a: Int): Tree = b.orig(a) match {
      case t: Tree if (b.flags(a) & FlatBuf.DIRTY) == 0 => t
      case _ =>
        if (parallel) throw new Unsupported("pre-scan on another thread would import a row")
        flatTrees.importTree(b, a)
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
      if (!wasStatic(d) && d.isLiftedMethod && !d.isDelambdafyTarget && !refsThis(d)) {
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

    // ---- Which methods refer to `this`: `ThisReferringMethodsTraverser`'s facts, from the pre-scan ----

    /** Methods that refer to `this` directly, and once closed, through the lambda bodies and lifted methods they call. */
    private[this] val refs = mutable.Set.empty[Symbol]
    /** The lambda bodies and lifted methods each lambda body or lifted method calls. */
    private[this] val liftedRefs = mutable.Map.empty[Symbol, mutable.Set[Symbol]]
    private[this] var closed = false
    private def note(cur: Symbol, callee: Symbol): Unit = liftedRefs.getOrElseUpdate(cur, mutable.Set()) += callee

    def refsThis(d: Symbol): Boolean = {
      if (!closed) {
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
        closed = true
      }
      refs(d)
    }

    // ---- Per class ----

    private[this] var classIndex = 0

    /** Class `classRows(classIndex)`, at row `s` of `b`; called in `classRows` order. */
    def cls(b: FlatBuf, s: Int): Unit = {
      val clazz = sym(b, s)
      val m = Members.of(b, s)
      val idx = siteIndexes(classIndex); val kinds = memberKinds(classIndex)
      classIndex += 1
      val count = idx.length - 1
      // The template's lambda bodies become static before any member is transformed. A lambda body that gets a
      // `$this` parameter is redone by the mini-phase's hooks, as every row of it may change.
      var redo: Array[Boolean] = null
      var k = 0
      while (k < count) {
        if (kinds(k) == TargetKind) {
          val d = sym(m.buf(k), m.start(k))
          if (!wasStatic(d) && refsThis(d)) {
            staticize(d)
            if (redo eq null) redo = new Array[Boolean](count)
            redo(k) = true
          } else makeStatic(d)
        }
        k += 1
      }
      mini.startClass(clazz, sym(b, s + 1))
      localDummy = sym(b, s + 1)
      k = 0
      while (k < count) {
        val mb = m.buf(k); val ms = m.start(k)
        if (kinds(k) == LiftedKind) lifted(sym(mb, ms))
        if ((redo ne null) && redo(k)) redoWithHooks(m, k, mb, ms)
        else if (idx(k) < idx(k + 1)) copyMember(m, k, mb, ms, idx(k), idx(k + 1))
        k += 1
      }
      if (tr.boxingBridgeMethods.nonEmpty) {
        tr.boxingBridgeMethods.foreach { t =>
          val at = chunks.n; flatTrees.exportTree(t, chunks); m.add(chunks, at)
          bridgeSyms += t.symbol; bridges += 1
        }
        tr.boxingBridgeMethods.clear()
      }
      classes += 1
    }

    // ---- Copying a member around its sites ----

    /** The owner of a template statement that is not a definition: the template's local dummy. */
    private[this] var localDummy: Symbol = NoSymbol
    private[this] var owners = new Array[Symbol](16)
    private[this] var depth = 0
    private def owner: Symbol = if (depth == 0) localDummy else owners(depth - 1)
    private[this] var siteAt, siteEnd = 0

    /** Member `k` of `m`, at row `s` of `b`, with its sites `sites(from until to)` rewritten, appended to the store. */
    private def copyMember(m: Members, k: Int, b: FlatBuf, s: Int, from: Int, to: Int): Unit = {
      val t0 = System.nanoTime
      siteAt = from; siteEnd = to; depth = 0
      val at = store.n
      copyRewriting(b, s)
      m.set(k, store, at)
      copiedMembers += 1; copiedRows += b.size(s)
      copyNs += System.nanoTime - t0
    }

    /**
     * Appends the subtree at row `c` of `b` with the sites in it rewritten. A subtree without a site is copied as a
     * block; the rows above a site are copied one by one and marked changed, and enter the owners the tree phase's
     * `OwnerStackTransformer` would.
     */
    private def copyRewriting(b: FlatBuf, c: Int): Unit = {
      val end = c + b.size(c)
      if (siteAt == siteEnd || sites(siteAt) >= end) { store.copy(b, c, end); blockRows += end - c }
      else if (sites(siteAt) == c) {
        siteAt += 1
        if (b.tag(c) == FUNCTION) writeLambda(b, c, owner, store)
        else {
          // `new C(outer, ...)`  ~>  `new C(null, ...)`, the function and the other arguments as rewritten.
          store.reopen(b, c); pathRows += 1
          val f = c + 1; val a = f + b.size(f)
          store.copy(b, f, a)
          flatTrees.exportTree(gen.mkZero(outerTree(b, a).tpe), store)
          var ch = a + b.size(a)
          while (ch < end) { copyRewriting(b, ch); ch += b.size(ch) }
          store.close()
          elided += 1
        }
      } else {
        store.reopen(b, c); pathRows += 1
        val t = b.tag(c)
        val enters = t == DEFDEF || t == VALDEF
        if (enters) {
          if (depth == owners.length) owners = java.util.Arrays.copyOf(owners, depth * 2)
          owners(depth) = sym(b, c); depth += 1
        }
        var ch = c + 1
        while (ch < end) { copyRewriting(b, ch); ch += b.size(ch) }
        if (enters) depth -= 1
        store.close()
      }
    }

    /** A lambda body made static with a `$this` parameter: every row may change, so the mini-phase's hooks redo it. */
    private def redoWithHooks(m: Members, k: Int, b: FlatBuf, s: Int): Unit = {
      val t0 = System.nanoTime
      val out = redoBuf
      out.n = 0; out.edits = 0
      mini.startMember()
      driver.run(b, s, s + b.size(s), out)
      if (out.n == 0 || out.size(0) != out.n) abort(s"flat delambdafy: lambda body ${sym(b, s)} became other than one tree")
      val at = store.n
      store.copy(out, 0, out.n)
      m.set(k, store, at)
      copiedMembers += 1; copiedRows += b.size(s); pathRows += b.size(s)
      copyNs += System.nanoTime - t0
    }

    // ---- Rewrites ----

    /** The rows of a lambda factory call written by `buildLambda`, rather than built as a tree by scalac. */
    private[this] val lambdaBuf = new FlatBuf(64)

    /** Appends the lambda factory call for the `FUNCTION` at row `i` of `src` to `out`. */
    private def writeLambda(src: FlatBuf, i: Int, owner: Symbol, out: FlatBuf): Unit = {
      val t = buildLambda(src, i, owner)
      if (t ne null) flatTrees.exportTree(t, out) else out.copy(lambdaBuf, 0, lambdaBuf.n)
    }

    /**
     * `(args) => target(...)` at row `i` of `o`  ~>  the lambda factory call, with free variables read from the rows:
     * written as rows in `lambdaBuf`, typed as scalac's `typedPos` types it, and null returned, when the lambda
     * needs no boxing bridge and implements a built-in function interface; else the tree scalac builds.
     */
    private def buildLambda(o: FlatBuf, i: Int, owner: Symbol): Tree = {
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
      val (functionalInterface, isSpecialized, samUserDefined, synthCls) = tr.lambdaInterface(fun, target)
      val res =
        if (free.exists(v => v.owner.isClass || v.owner.isStaticOwner)) {
          lambdaReasons("capture of a member") += 1
          tr.atOwner(owner)(tr.mkLambdaMetaFactoryCall(fun, target, functionalInterface, samUserDefined, synthCls, isSpecialized, free))
        } else {
          stampLambda(fun, target, functionalInterface, isSpecialized, samUserDefined, synthCls, free, owner)
          rowLambdas += 1
          null
        }
      lambdas += 1
      lambdaNs += System.nanoTime - t0
      res
    }

    /**
     * `mkLambdaMetaFactoryCall` with the call written to `lambdaBuf` as rows, typed as `typedPos` types it. Its
     * symbols, and the boxing bridge if the target needs one, are made in the same order.
     */
    private def stampLambda(fun: Function, target: Symbol, functionalInterface: Symbol, isSpecialized: Boolean,
                            samUserDefined: Symbol, userSamCls: Symbol, free: collection.Set[Symbol], owner: Symbol): Unit = {
      assert(definitions.isFunctionType(fun.tpe) || (samUserDefined.exists && userSamCls.isClass), s"$fun / ${fun.symbol} / ${fun.tpe}")
      val pos = fun.pos
      def isSelfParam(p: Symbol) = p.isSynthetic && p.name == nme.SELF
      val hasSelfParam = isSelfParam(target.firstParam)
      val captures = if (hasSelfParam) free.toList else free.iterator.filterNot(isSelfParam).toList
      var enclMethod = owner
      while (!(enclMethod.isMethod || enclMethod == NoSymbol)) enclMethod = enclMethod.owner
      val thisClass = if (hasSelfParam && !enclMethod.hasFlag(STATIC)) fun.symbol.enclClass else null
      val captureTypes = captures.map(_.tpeHK)
      val meth = owner.newMethod(nme.ANON_FUN_NAME, pos, ARTIFACT)
      val capturedParams = meth.newSyntheticValueParams(if (thisClass ne null) thisClass.thisType :: captureTypes else captureTypes)
      meth.setInfo(MethodType(capturedParams, fun.tpe))
      val sam =
        if (samUserDefined ne NoSymbol) samUserDefined
        else {
          var s = sams.get(functionalInterface)
          if (s eq null) { s = builtinSam(functionalInterface, isSpecialized); sams.put(functionalInterface, s) }
          s
        }
      val lambdaTarget =
        if (isSpecialized) target
        else {
          val t = tr.atOwner(owner)(tr.createBoxingBridgeMethodIfNeeded(fun, target, functionalInterface, sam))
          if (t ne target) bridgedRowLambdas += 1
          t
        }
      val isSerializable = samUserDefined == NoSymbol || functionalInterface.isNonBottomSubClass(definitions.SerializableClass)
      val samBridges =
        if (userSamCls == NoSymbol) Nil
        else userSamCls.info.findMember(sam.name, excludedFlags = 0L, requiredFlags = BRIDGE, stableOnly = false) match {
          case NoSymbol => Nil
          case bridges if bridges.isOverloaded => bridges.alternatives
          case bridge => bridge :: Nil
        }
      val lmf = LambdaMetaFactoryCapable(lambdaTarget, fun.vparams.length, functionalInterface, sam, samBridges, isSerializable)
      val o = lambdaBuf
      o.reset()
      // The call and its function are positioned as `atPos` positions them; the captures have the position already.
      val app = o.leaf(APPLY, meth, fun.tpe, null, new PosAttachment(pos, lmf))
      o.leaf(IDENT, meth, meth.info, nme.ANON_FUN_NAME, null)
      if (thisClass ne null) o.leaf(THIS, thisClass, thisClass.thisType, null, pos)
      var cs = captures
      while (!cs.isEmpty) { val v = cs.head; o.leaf(IDENT, v, v.tpeHK, v.name, pos); cs = cs.tail }
      o.size(app) = o.n - app
    }

    /** The mini-phase's rewrite of the `FUNCTION` at row `i` of the output, the last subtree there. */
    def lambda(o: FlatBuf, i: Int, owner: Symbol): Unit = {
      val res = buildLambda(o, i, owner)
      o.detach(i)
      if (res ne null) flatTrees.exportTree(res, o) else o.copy(lambdaBuf, 0, lambdaBuf.n)
    }

    /** The lambda body at row `i` made static: `$this` first among its parameters. */
    def addSelfParam(o: FlatBuf, i: Int, selfParam: Symbol): Unit = {
      val s = o.detach(i)
      o.reopen(s, 0); o.copySubtree(s, 1)
      flatTrees.exportTree(ValDef(selfParam), o)
      o.copy(s, 1 + s.size(1), s.n); o.close()
    }

    /** `substThis(retypeClass, retypeSelf)` of the types met in the class's lambda bodies, by identity. */
    private[this] val substituted = new java.util.IdentityHashMap[Type, Type]
    private[this] var retypeClass: Symbol = null
    private[this] var retypeSelf: Type = null

    /** As `ThisSubstituter`, which retypes every tree of the body in place before replacing `this`. */
    def retype(b: FlatBuf, i: Int, clazz: Symbol, selfTpe: Type): Unit = {
      if ((clazz ne retypeClass) || (selfTpe ne retypeSelf)) { substituted.clear(); retypeClass = clazz; retypeSelf = selfTpe }
      val end = i + b.size(i)
      var r = lastChild(b, i)
      while (r < end) {
        b.orig(r) match {
          case t: Tree if t.tpe ne null =>
            val before = t.tpe
            var after = substituted.get(before)
            if (after eq null) { after = before.substThis(clazz, selfTpe); substituted.put(before, after) }
            if (after ne before) { t.setType(after); b.tpe(r) = after; retyped += 1 }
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

  /** Kinds of member, from the pre-scan: a lambda body, or a lifted method that is not one. */
  private final val TargetKind = 1
  private final val LiftedKind = 2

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
