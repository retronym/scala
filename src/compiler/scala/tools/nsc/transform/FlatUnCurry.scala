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
import symtab.Flags

/**
 * Measurement only: uncurry as the export of the pre-erasure window (`-Yflat-window-pre`). The exporter writes
 * uncurry's output for the rewrites that are local to a node: `()` after a reference to a nullary method, one parameter
 * list for a method with none or several, default arguments dropped from parameters, curried applications flattened,
 * type trees replaced by `TypeTree`s, and every type passed through the `uncurry` type map, once per distinct type. A
 * member holding anything else (a lambda, a by-name or varargs argument, a `try` that must be lifted, a non-local
 * return, ...) is exported by scalac's own transformer instead, on its own tree, at the point the tree phase would
 * reach it, so fresh names are drawn in the same order.
 *
 * Under `-Yflat-uncurry-census` (system property `scalac.flat.uncurry.census`) with the window off, the exporter runs
 * beside the tree phase and reports what it would do, and the cost of the same edits made as reference rows.
 */
trait FlatUnCurry { self: UnCurry =>
  import global._
  import definitions._

  private[this] lazy val window: global.flatWindowPre.type = global.flatWindowPre

  /** The pre-erasure window is on and starts at uncurry. */
  private[transform] def flatUncurryOn: Boolean = window.on && window.phaseNames.contains(phaseName)
  private[transform] def flatUncurryCensus: Boolean = FlatUnCurry.census

  private object uStats {
    var flatUnits, fallbackUnits, mismatches, members, redone, opaque, units, subtrees, lambdas = 0
    var lambdaRows = 0L
    val lambdaFallbacks = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    var rows, redoneRows, subtreeRows, wraps, paramLists, flattenedApplies, defaultsDropped, typeTrees, shells = 0L
    var typed, fast, hits, distinct, changedTypes, retyped = 0L
    var exportNs, redoNs, adoptNs, importNs, treeNs, fallbackNs, phaseNs = 0L
    // census: reference rows instead
    var refEdits, refRows, refAppended, refMembers, refMemberRows, compactRows = 0L
    var refNs, compactNs, scanPlainNs, scanRefNs, inlineExportNs, plainExportNs, plainRows = 0L
    var scanPlainVisited, scanRefVisited = 0L
    val reasons = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    val subtreeReasons = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    val fallbacks = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    def reset(): Unit = {
      flatUnits = 0; fallbackUnits = 0; mismatches = 0; members = 0; redone = 0; opaque = 0; units = 0; subtrees = 0; lambdas = 0; lambdaRows = 0; lambdaFallbacks.clear()
      rows = 0; redoneRows = 0; subtreeRows = 0; wraps = 0; paramLists = 0; flattenedApplies = 0; defaultsDropped = 0; typeTrees = 0; shells = 0
      typed = 0; fast = 0; hits = 0; distinct = 0; changedTypes = 0; retyped = 0
      exportNs = 0; redoNs = 0; adoptNs = 0; importNs = 0; treeNs = 0; fallbackNs = 0; phaseNs = 0
      refEdits = 0; refRows = 0; refAppended = 0; refMembers = 0; refMemberRows = 0; compactRows = 0
      refNs = 0; compactNs = 0; scanPlainNs = 0; scanRefNs = 0; inlineExportNs = 0; plainExportNs = 0; plainRows = 0
      scanPlainVisited = 0; scanRefVisited = 0
      reasons.clear(); subtreeReasons.clear(); fallbacks.clear()
    }
  }

  /** Lambda census: shapes of the lambdas left to the transformer, and where its time goes. */
  private object lStats {
    val shapes = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    val ns = mutable.LinkedHashMap.empty[String, Long].withDefaultValue(0L)
    val rows = mutable.LinkedHashMap.empty[String, Long].withDefaultValue(0L)
    def reset(): Unit = { shapes.clear(); ns.clear(); rows.clear() }
  }

  // ---- The type map, once per distinct type ----

  private[this] var cache: java.util.IdentityHashMap[Type, Type] = null

  /** `uncurry(tp)`, from a per-run cache keyed on the type's identity. A reference to a class without arguments, whose prefix is a `this` type, none, or again such a reference, is its own result. */
  private def mapType(tp: Type): Type = {
    uStats.typed += 1
    if (tp eq null) return null
    tp match {
      case tr: TypeRef if plain(tr) => uStats.fast += 1; tp
      case mt: MethodType if plainMethod(mt) => uStats.fast += 1; tp
      case _ if tp eq NoType => tp
      case _ =>
        val c = cache.get(tp)
        if (c ne null) { uStats.hits += 1; c }
        else {
          val r = uncurry(tp)
          cache.put(tp, r); uStats.distinct += 1
          if (r ne tp) uStats.changedTypes += 1
          r
        }
    }
  }

  /**
   * Whether `uncurry` leaves `tr` as it is: a reference to a class, other than the classes of by-name and repeated
   * parameters, or to an abstract type, whose arguments are again such references and whose prefix is a `this` type,
   * none, or such a reference. Neither has an alias to expand.
   */
  private def plain(tr: TypeRef): Boolean = {
    val s = tr.sym
    ((s.isClass && !s.isRefinementClass && (tr.args.isEmpty || !isByNameOrRepeated(s))) || (s.isAbstractType && tr.args.isEmpty)) &&
      plainArgs(tr.args) && (tr.pre match {
        case p: TypeRef => plain(p)
        case p => p.isInstanceOf[ThisType] || (p eq NoPrefix)
      })
  }
  /** Whether `uncurry` leaves `mt` as it is: one parameter list, not implicit, whose parameter and result types are plain. */
  private def plainMethod(mt: MethodType): Boolean = {
    val ps = mt.params
    (ps.isEmpty || !ps.head.isImplicit) && (mt.resultType match { case r: TypeRef => plain(r) case _ => false }) && {
      var l = ps
      while (!l.isEmpty) { l.head.info match { case a: TypeRef if plain(a) => case _ => return false }; l = l.tail }
      true
    }
  }
  private def plainArgs(as: List[Type]): Boolean = {
    var l = as
    while (!l.isEmpty) { l.head match { case a: TypeRef if plain(a) => case _ => return false }; l = l.tail }
    true
  }
  private def isByNameOrRepeated(s: Symbol) = (s eq ByNameParamClass) || (s eq RepeatedParamClass) || (s eq JavaRepeatedParamClass)

  class FlatPhase(prev: scala.tools.nsc.Phase) extends InfoPhase(prev) with FusedPhase {
    override def apply(unit: CompilationUnit): Unit = {
      val t0 = System.nanoTime
      if (flatUncurryOn) flatApply(unit, this) else censusApply(unit)
      uStats.phaseNs += System.nanoTime - t0
    }
    override def run(): Unit = window.runPhase(this)(super.run())
    def begin(): Unit = {
      uStats.reset(); lStats.reset()
      cache = new java.util.IdentityHashMap[Type, Type](1 << 16)
      if (flatUncurryOn) window.startPhase(phaseName)
    }
    def end(): Unit = {
      cache = null
      import uStats._
      def ms(ns: Long) = f"${ns / 1e6}%.1f ms"
      val lines = mutable.ListBuffer(s"uncurry phase ${ms(phaseNs)}")
      val types = s"types: $typed looked up, $fast plain, $hits cache hits, $distinct distinct of which $changedTypes changed, $retyped trees retyped"
      val edits = s"$wraps () added, $paramLists parameter lists made one, $defaultsDropped defaults dropped, $flattenedApplies applications flattened, $typeTrees type trees replaced, $shells definitions with new modifiers or type parameters"
      if (flatUncurryOn) {
        lines += s"flat uncurry: $flatUnits units ($rows rows, $members members, $redone redone by the tree transformer ($redoneRows rows), $subtrees subtrees redone by it ($subtreeRows rows), $lambdas lambdas lifted on rows ($lambdaRows rows), $opaque carried as trees) flat, $fallbackUnits units fell back; $edits; $types; " +
          s"export ${ms(exportNs - redoNs)}, redo ${ms(redoNs)}, adopt ${ms(adoptNs)}, import ${ms(importNs)}, tree uncurry of fallback units ${ms(fallbackNs)}" +
          (if (window.checkOn) s"; tree uncurry for the check ${ms(treeNs)}; $mismatches mismatches" else "")
      } else {
        lines += s"uncurry census: $units units, $rows rows, $members members, $redone would be redone ($redoneRows rows); $edits; $types; " +
          s"inline export ${ms(inlineExportNs)}; plain export ${ms(plainExportNs)} ($plainRows rows), reference rows ${ms(refNs)} ($refEdits edits, $refRows reference rows, $refAppended rows appended, in $refMembers members of $refMemberRows rows), " +
          s"compaction ${ms(compactNs)} ($compactRows rows copied), masked scan inline ${ms(scanPlainNs)} ($scanPlainVisited visited), with reference rows ${ms(scanRefNs)} ($scanRefVisited visited); tree uncurry ${ms(treeNs)}"
      }
      reasons.toList.sortBy(-_._2).foreach { case (r, n) => lines += s"  redo: $n x $r" }
      subtreeReasons.toList.sortBy(-_._2).foreach { case (r, n) => lines += s"  subtree: $n x $r" }
      lambdaFallbacks.toList.sortBy(-_._2).foreach { case (r, n) => lines += s"  lambda left to the transformer: $n x $r" }
      fallbacks.toList.sortBy(-_._2).foreach { case (r, n) => lines += s"  fallback: $n x $r" }
      if (FlatUnCurry.lambdaCensus) {
        lStats.shapes.foreach { case (k, n) => lines += s"  lambda shape: $n x $k" }
        lStats.ns.foreach { case (k, n) => lines += s"  subtree time: $k ${ms(n)}, ${lStats.rows(k)} rows" }
      }
      if (flatUncurryOn && window.isLast(phaseName)) lines += window.report()
      window.log(lines.toList)
      if (mismatches > 0) reporter.error(NoPosition, s"flat uncurry: $mismatches mismatches")
    }
  }

  // ---- The flat phase ----

  private def flatApply(unit: CompilationUnit, ph: scala.tools.nsc.Phase): Unit = {
    import uStats._
    val t0 = System.nanoTime
    val check = window.checkOn
    val firstId = global.getCurrentSymbolIdCount + 1
    // The tree phase sets types in place, so the check runs it on a copy made before the export, which retypes in place too.
    val before = if (check) duplicateAndKeepPositions(unit.body) else null
    val counters0 = if (check) freshCounters(unit) else null
    val t0a = System.nanoTime
    treeNs += t0a - t0
    if (settings.elidebelow.value != scala.annotation.elidable.MINIMUM) { fallback(unit, "-Xelide-below"); return }
    val chars = unit.source.content.length
    val buf = new FlatBuf(math.max(256, (chars * 0.07).toInt))
    val store = new FlatBuf(256)
    val x = new Exporter(unit, new FlatUnCurryTransformer(unit), census = false, store)
    if (check) x.paramInfos = mutable.ListBuffer.empty
    try x.unitTree(unit.body, buf)
    catch {
      case u: Unsupported =>
        x.restoreAll()
        fallback(unit, u.reason)
        return
    }
    val t1 = System.nanoTime
    exportNs += t1 - t0a
    redoNs += x.redoNs
    x.addEditStats()
    flatUnits += 1; rows += buf.n
    val form = new UnitForm(buf, store)
    form.classesInMembers = x.classesInMembers
    form.fromStart = true
    window.stats.exports += 1; window.stats.exportRows += buf.n; window.stats.capacityRows += buf.tag.length; window.stats.exportNs += t1 - t0a
    // The form as a fresh export of uncurry's result: rewritten chunks take their imported trees, and so do the
    // packages and classes, so `unit.body` is current for the phases that walk it.
    adopt(buf, 0)
    unit.body = adoptStructure(buf)
    val t2 = System.nanoTime
    adoptNs += t2 - t1
    val result = window.finish(unit, form, ph)
    importNs += System.nanoTime - t2
    if (check) {
      val t3 = System.nanoTime
      val flatCounters = freshCounters(unit)
      setFreshCounters(unit, counters0)
      val flatInfos = x.paramInfos.map { case (p, _) => (p, infoState(p)) }
      x.paramInfos.foreach { case (p, st) => setInfoState(p, st) }
      // Lambda lifting on rows moved the definitions of lambda bodies to their lifted methods; the tree phase finds them where they were.
      x.ownersBefore()
      val expected = newTransformer(unit).transform(before)
      x.ownersAfter()
      flatInfos.foreach { case (p, st) => setInfoState(p, st) }
      setFreshCounters(unit, flatCounters)
      treeNs += System.nanoTime - t3
      val d = new window.NewSymbolDiff(firstId).diff(if (result ne null) result else unit.body, expected)
      if (d != null) { mismatches += 1; reporter.error(NoPosition, s"flat uncurry mismatch in ${unit.source}: $d") }
    }
    if (result ne null) unit.body = result
  }

  private def fallback(unit: CompilationUnit, reason: String): Unit = {
    uStats.fallbackUnits += 1; uStats.fallbacks(reason) += 1
    val t = System.nanoTime
    newTransformer(unit).transformUnit(unit)
    uStats.fallbackNs += System.nanoTime - t
  }

  /** Adopts the chunks under the package or class at row `i` of `b` that the export rewrote. */
  private def adopt(b: FlatBuf, i: Int): Unit = {
    val m = Members.of(b, i)
    var k = 0
    while (k < m.count) {
      val mb = m.buf(k); val s = m.start(k)
      if (Driver.isStructural(mb, s)) adopt(mb, s)
      else if ((mb.flags(s) & FlatBuf.DIRTY) != 0 || !mb.orig(s).isInstanceOf[Tree]) window.trees.adoptTree(mb, s)
      k += 1
    }
  }

  /** The unit imported from `b`, its packages and classes taking the imported trees as theirs. */
  private def adoptStructure(b: FlatBuf): Tree = {
    val t = window.trees.importTree(b, 0)
    def walk(b: FlatBuf, i: Int, t: Tree): Unit = {
      b.orig(i) = t; b.flags(i) = (b.flags(i) & ~FlatBuf.DIRTY).toByte
      val body = t match {
        case cd: ClassDef => b.orig(i + 1) = cd.impl; b.flags(i + 1) = (b.flags(i + 1) & ~FlatBuf.DIRTY).toByte; cd.impl.body
        case md: ModuleDef => b.orig(i + 1) = md.impl; b.flags(i + 1) = (b.flags(i + 1) & ~FlatBuf.DIRTY).toByte; md.impl.body
        case pd: PackageDef => pd.stats
        case _ => throw new IllegalStateException("flat uncurry: structure " + t.shortClass)
      }
      // The parents and self definition of a class are rows of its own, imported with it.
      if (b.tag(i) == CLASSDEF) {
        val impl = b.orig(i + 1).asInstanceOf[Template]
        var c = i + 2; var ps = impl.parents
        while (!ps.isEmpty) { setOrig(b, c, ps.head); c += b.size(c); ps = ps.tail }
        setOrig(b, c, impl.self)
      }
      val m = Members.of(b, i)
      var k = 0; var l = body
      while (k < m.count) {
        val mb = m.buf(k); val s = m.start(k)
        if (Driver.isStructural(mb, s)) walk(mb, s, l.head)
        k += 1; l = l.tail
      }
    }
    walk(b, 0, t)
    t
  }

  /** Row `c` of `b`, a subtree that `t` was imported from, as an export of `t`. */
  private def setOrig(b: FlatBuf, c: Int, t: Tree): Unit =
    if ((b.flags(c) & FlatBuf.DIRTY) != 0 || !b.orig(c).isInstanceOf[Tree]) {
      if (b.size(c) == 1) { b.orig(c) = t; b.flags(c) = (b.flags(c) & ~FlatBuf.DIRTY).toByte }
      else window.trees.adoptTree(b, c)
    }

  // ---- Type histories, for the check: the tree transformer gives parameters of dependent methods new types ----

  private def symbolField(suffix: String) = {
    val f = classOf[scala.reflect.internal.Symbols#Symbol].getDeclaredFields.find(f => f.getName == suffix || f.getName.endsWith("$" + suffix)).get
    f.setAccessible(true); f
  }
  private lazy val infosField = symbolField("infos")
  private lazy val validToField = symbolField("_validTo")
  private def infoState(s: Symbol): AnyRef = (infosField.get(s), validToField.get(s))
  private def setInfoState(s: Symbol, st: AnyRef): Unit = st match {
    case (i, v) => infosField.set(s, i); validToField.set(s, v)
  }

  // ---- Fresh names, for the check ----

  private lazy val countersMethod = {
    val m = classOf[scala.reflect.internal.util.FreshNameCreator].getDeclaredMethod("counters")
    m.setAccessible(true); m
  }
  private def counterMap(unit: CompilationUnit) =
    countersMethod.invoke(unit.fresh).asInstanceOf[java.util.concurrent.ConcurrentHashMap[String, java.util.concurrent.atomic.AtomicLong]]
  private def freshCounters(unit: CompilationUnit): Map[String, Long] = {
    var m = Map.empty[String, Long]
    counterMap(unit).forEach((k, v) => if (v.get != 0) m = m.updated(k, v.get))
    m
  }
  private def setFreshCounters(unit: CompilationUnit, m: Map[String, Long]): Unit =
    counterMap(unit).forEach((k, v) => v.set(m.getOrElse(k, 0L)))

  // ---- The census ----

  private def censusApply(unit: CompilationUnit): Unit = {
    import uStats._
    units += 1
    if (!flatUncurryCensus || settings.elidebelow.value != scala.annotation.elidable.MINIMUM) {
      val t = System.nanoTime
      newTransformer(unit).transformUnit(unit)
      treeNs += System.nanoTime - t
      return
    }
    val chars = unit.source.content.length
    def newBuf = new FlatBuf(math.max(256, (chars * 0.07).toInt))
    // Alternate which export runs first, so neither always finds the type cache warm.
    val inlineFirst = (units & 1) == 0
    var inl: FlatBuf = null; var pln: FlatBuf = null
    var xp: Exporter = null
    var ok = true
    def runInline(): Unit = {
      val b = newBuf; val x = new Exporter(unit, new FlatUnCurryTransformer(unit), census = true, new FlatBuf(64))
      val t = System.nanoTime
      try { x.unitTree(unit.body, b); inl = b } catch { case u: Unsupported => fallbacks(u.reason) += 1; ok = false }
      inlineExportNs += System.nanoTime - t
      x.restoreFrom(0)
      if (ok) { rows += b.n; members += x.membersSeen; redone += x.redoMembers; redoneRows += x.redoRows; x.reasonsSeen.foreach { case (r, n) => reasons(r) += n }; x.addEditStats() }
    }
    def runPlain(): Unit = {
      val b = newBuf; val x = new Exporter(unit, new FlatUnCurryTransformer(unit), census = true, new FlatBuf(64))
      x.wrapping = false
      val t = System.nanoTime
      try { x.unitTree(unit.body, b); pln = b; xp = x } catch { case _: Unsupported => ok = false }
      plainExportNs += System.nanoTime - t
      x.restoreFrom(0)
      if (pln ne null) plainRows += b.n
    }
    if (inlineFirst) { runInline(); if (ok) runPlain() } else { runPlain(); if (ok) runInline() }
    if (ok && (inl ne null) && (pln ne null)) {
      // The `()` edits as reference rows: each reference replaced in place by a reference row to an application
      // appended to the buffer, whose function is a copy of the reference row with references back to its children.
      val t1 = System.nanoTime
      val b = pln
      val sites = xp.sites; val roots = xp.siteRoots
      val refs0 = b.refs
      var k = 0
      while (k < xp.nSites) {
        val i = sites(k)
        val a = b.open(APPLY, b.sym(i), null, null, null)
        b.reopen(b, i)
        var c = i + 1; val e = i + b.size(i)
        while (c < e) { b.refLeaf(c); c += b.size(c) }
        b.close(); b.close()
        b.refer(roots(k), i, a)
        k += 1
      }
      refRows += b.refs - refs0; refEdits += xp.nSites
      val t2 = System.nanoTime
      refNs += t2 - t1
      // Compaction: each member chunk holding a reference row copied out without them.
      val out = new FlatBuf(1024)
      def compact(m: Members): Unit = {
        var j = 0
        while (j < m.count) {
          val mb = m.buf(j); val s = m.start(j)
          if (Driver.isStructural(mb, s)) compact(Members.of(mb, s))
          else if ((mb.flags(s) & FlatBuf.REFS) != 0) {
            refMembers += 1; refMemberRows += mb.size(s)
            out.reset(); out.copySubtree(mb, s); compactRows += out.n
          }
          j += 1
        }
      }
      compact(Members.of(b, 0))
      val t3 = System.nanoTime
      compactNs += t3 - t2
      refAppended += b.n - xp.exportedRows
      // A masked scan of DEFDEF and APPLY rows, as tailcalls makes, over both forms.
      scanPlainVisited += maskedScan(inl, Members.of(inl, 0))
      val t4 = System.nanoTime
      scanPlainNs += t4 - t3
      scanRefVisited += maskedScan(b, Members.of(b, 0))
      scanRefNs += System.nanoTime - t4
    }
    val t = System.nanoTime
    newTransformer(unit).transformUnit(unit)
    treeNs += System.nanoTime - t
  }

  private[this] final val ScanMask = (1L << DEFDEF) | (1L << APPLY)

  /** Visits the DEFDEF and APPLY rows of every member under `m`, following reference rows; returns how many. */
  private def maskedScan(b0: FlatBuf, m: Members): Long = {
    var visited = 0L
    var j = 0
    while (j < m.count) {
      val b = m.buf(j); val s = m.start(j)
      if (Driver.isStructural(b, s)) visited += maskedScan(b, Members.of(b, s))
      else visited += scanRows(b, s, s + b.size(s))
      j += 1
    }
    visited
  }

  private def scanRows(b: FlatBuf, from: Int, to: Int): Long = {
    val tag = b.tag
    val mask = if (b.refs > 0) ScanMask | (1L << REF) else ScanMask
    var visited = 0L
    var base = from
    while (base < to) {
      var bits = Driver.rowsIn(tag, mask, base, Math.min(to, base + 64))
      while (bits != 0) {
        val r = base + java.lang.Long.numberOfTrailingZeros(bits)
        bits &= bits - 1
        if (tag(r) == REF) { val t = b.n1(r); visited += scanRows(b, t, t + b.size(t)) }
        else visited += 1
      }
      base += 64
    }
    visited
  }

  // ---- Scalac's transformer, with its owner frames entered from outside ----

  private final class FlatUnCurryTransformer(unit: CompilationUnit) extends UnCurryTransformer(unit) {
    def enterFrame(tree: Tree, owner: Symbol): Int = enterOwner(tree, owner)
    def exitFrame(i: Int): Unit = exitOwner(i)
  }

  /** Thrown inside a member's export when the member needs scalac's transformer. */
  private object RedoMember extends scala.util.control.ControlThrowable
  /** Thrown inside a lambda lifted on rows when it needs the tree transformer after all. */
  private final class LambdaFallback(val why: String) extends scala.util.control.ControlThrowable

  /**
   * The exporter. Each tree's type is mapped as it is written, in place, and the old type logged, so a member that
   * is handed to the tree transformer after all, or a unit that falls back, sees its trees as they were.
   */
  private final class Exporter(unit: CompilationUnit, tr: FlatUnCurryTransformer, census: Boolean, store: FlatBuf) {
    private[this] var b: FlatBuf = _
    var classesInMembers = 0
    /** Under the check: symbols whose types the tree transformer may update, with their types before it runs. */
    var paramInfos: mutable.ListBuffer[(Symbol, AnyRef)] = null

    private def isDependent(mt: Type) = mt.isDependentMethodType && mexists(mt.paramss)(_.info exists (_.isImmediatelyDependent))

    /**
     * Under the check: when `t` holds a method whose parameter types are dependent, the types of
     * every symbol `t` defines, as they are. The tree transformer gives such parameters packed types and substitutes
     * them in the method's body, which updates the types of the definitions there.
     */
    private def saveParamInfos(t: Tree): Unit =
      if ((paramInfos ne null) && t.exists { case d: DefDef => !d.vparamss.isEmpty && isDependent(d.symbol.info) case _ => false })
        t.foreach {
          case d: DefTree if (d.symbol ne null) && (d.symbol ne NoSymbol) =>
            paramInfos += ((d.symbol, infoState(d.symbol)))
            if (d.symbol.isModule) paramInfos += ((d.symbol.moduleClass, infoState(d.symbol.moduleClass)))
          case _ =>
        }
    var redoNs = 0L
    // census
    var wrapping = true
    var membersSeen, redoMembers = 0
    var redoRows = 0L
    val reasonsSeen = mutable.HashMap.empty[String, Int].withDefaultValue(0)
    var sites = new Array[Int](64); var siteRoots = new Array[Int](64); var nSites = 0
    var exportedRows = 0
    private[this] var memberRoot = 0
    private[this] var wraps, paramLists, flattened, defaults, typeTrees, shells, retyped = 0L
    def addEditStats(): Unit = {
      uStats.wraps += wraps; uStats.paramLists += paramLists; uStats.flattenedApplies += flattened; uStats.defaultsDropped += defaults
      uStats.typeTrees += typeTrees; uStats.shells += shells; uStats.retyped += retyped
    }

    // The undo log of in-place retyping.
    private[this] var logT = new Array[Tree](256)
    private[this] var logP = new Array[Type](256)
    private[this] var logN = 0
    private def setType(t: Tree, tp: Type): Unit = {
      if (logN == logT.length) { logT = java.util.Arrays.copyOf(logT, logN * 2); logP = java.util.Arrays.copyOf(logP, logN * 2) }
      logT(logN) = t; logP(logN) = t.tpe; logN += 1
      t.setType(tp)
    }
    def restoreFrom(n0: Int): Unit = {
      var k = logN - 1
      while (k >= n0) { logT(k).setType(logP(k)); logT(k) = null; logP(k) = null; k -= 1 }
      logN = n0
    }

    // The undo logs of lambda lifting on rows: symbols set on trees, and owners set on symbols.
    private[this] var symT = new Array[Tree](64)
    private[this] var symS = new Array[Symbol](64)
    private[this] var symN = 0
    private[this] var ownS = new Array[Symbol](64)
    private[this] var ownO = new Array[Symbol](64)
    private[this] var ownNew = new Array[Symbol](64)
    private[this] var ownN = 0
    private def setSymbol(t: Tree, sym: Symbol): Unit = {
      if (symN == symT.length) { symT = java.util.Arrays.copyOf(symT, symN * 2); symS = java.util.Arrays.copyOf(symS, symN * 2) }
      symT(symN) = t; symS(symN) = t.symbol; symN += 1
      t.setSymbol(sym)
    }
    private def setOwner(sym: Symbol, o: Symbol): Unit = {
      if (ownN == ownS.length) { ownS = java.util.Arrays.copyOf(ownS, ownN * 2); ownO = java.util.Arrays.copyOf(ownO, ownN * 2); ownNew = java.util.Arrays.copyOf(ownNew, ownN * 2) }
      ownS(ownN) = sym; ownO(ownN) = sym.owner; ownNew(ownN) = o; ownN += 1
      sym.owner = o
    }
    private def restoreSyms(n0: Int): Unit = {
      var k = symN - 1
      while (k >= n0) { symT(k).setSymbol(symS(k)); symT(k) = null; symS(k) = null; k -= 1 }
      symN = n0
    }
    private def restoreOwners(n0: Int): Unit = {
      var k = ownN - 1
      while (k >= n0) { ownS(k).owner = ownO(k); ownS(k) = null; ownO(k) = null; ownNew(k) = null; k -= 1 }
      ownN = n0
    }
    def restoreAll(): Unit = { restoreFrom(0); restoreSyms(0); restoreOwners(0) }
    /**
     * Under the check: the owners as they were before lambda lifting on rows, and as the flat uncurry left them, which
     * for a definition in a subtree the transformer redid inside a lifted lambda is a symbol the transformer made.
     */
    def ownersBefore(): Unit = {
      var k = 0; while (k < ownN) { ownNew(k) = ownS(k).owner; k += 1 }
      k = ownN - 1; while (k >= 0) { ownS(k).owner = ownO(k); k -= 1 }
    }
    def ownersAfter(): Unit = { var k = 0; while (k < ownN) { ownS(k).owner = ownNew(k); k += 1 } }
    private[this] val keepOwners = window.checkOn
    private def retype(t: Tree): Unit = {
      val tp = t.tpe
      if (tp ne null) { val r = mapType(tp); if (r ne tp) { setType(t, r); retyped += 1 } }
    }

    // The exporter's state, as the tree transformer has it at the node being written.
    private[this] var inMember = false
    private[this] var lift = false
    private[this] var changed = false
    private[this] var owner: Symbol = NoSymbol
    private[this] var reason: String = null
    /** Inside a class constructor, where the tree transformer's `inConstructorFlag` may be set: no subtree is redone alone. */
    private[this] var inCtor = false

    // Subtrees of the member being written that the tree transformer rewrites: each is written as a placeholder row and
    // replaced when the member is complete, so that a member redone after all has not been changed by the transformer.
    private[this] var nSub = 0
    private[this] var subRow = new Array[Int](16)
    private[this] var subTree = new Array[Tree](16)
    private[this] var subOwner = new Array[Symbol](16)
    private[this] var subLift = new Array[Boolean](16)
    private[this] var subWhy = new Array[String](16)
    private[this] var subStart = new Array[Int](16)
    private[this] val subBuf = new FlatBuf(256)

    /**
     * Whether `t`, which needs the tree transformer for `why`, is left to it alone: else the member is redone. A subtree
     * that holds a `return` is not, as a non-local return changes the method it returns from.
     */
    private def subtree(t0: Tree, why: String, isFun: Boolean): Boolean =
      if (census || !inMember || inCtor || isFun || hasReturn(t0)) { redo(why); false }
      else {
        // Inside a lambda being lifted, the transformer gets a copy with the lifting's replacements made.
        val t = if (nFrames > 0) liftedCopy(t0) else t0
        if (nSub == subRow.length) {
          val c = nSub * 2
          subRow = java.util.Arrays.copyOf(subRow, c); subTree = java.util.Arrays.copyOf(subTree, c)
          subOwner = java.util.Arrays.copyOf(subOwner, c); subLift = java.util.Arrays.copyOf(subLift, c)
          subWhy = java.util.Arrays.copyOf(subWhy, c); subStart = java.util.Arrays.copyOf(subStart, c + 1)
        }
        if (FlatUnCurry.lambdaCensus) lambdaShape(t, why)
        subRow(nSub) = b.leaf(OPAQUE, null, null, null, t); subTree(nSub) = t; subOwner(nSub) = owner; subLift(nSub) = lift; subWhy(nSub) = why
        nSub += 1
        changed = true
        true
      }

    private def lambdaShape(t: Tree, why: String): Unit = {
      import lStats.shapes
      def inner(body: Tree) = {
        var fns, byn, va, tries, defs, mods = 0
        val fsym = t.symbol
        body.foreach {
          case _: Function => fns += 1
          case a: Apply => checkArgs(a.fun.tpe) match { case "varargs" => va += 1 case null => case _ => byn += 1 }
          case _: Try => tries += 1
          case d: DefTree if (d.symbol ne null) && (d.symbol.owner eq fsym) => defs += 1
          case th: This if th.symbol.isModuleClass && th.symbol.isStatic => mods += 1
          case _ =>
        }
        if (fns > 0) shapes("with a nested lambda") += 1
        if (byn > 0) shapes("with a by-name call inside") += 1
        if (va > 0) shapes("with a varargs call inside") += 1
        if (tries > 0) shapes("with a try inside") += 1
        if (defs > 0) shapes("with definitions owned by the lambda") += 1
        if (mods > 0) shapes("with a this of a static object") += 1
      }
      t match {
        case f: Function =>
          shapes("lambda") += 1
          val sam = f.attachments.get[SAMFunction].isDefined
          if (sam) shapes("SAM") += 1
          if (f.vparams.isEmpty && isByNameRef(f.body.symbol) && !sam) shapes("eta of a by-name reference") += 1
          if (tr.flatMustExpand(f)) shapes("expanded to a class") += 1
          f.body match { case Apply(target, _) if target.symbol.isArtifact && target.symbol.name.containsName(nme.ANON_FUN_NAME) => shapes("already lifted") += 1 case _ => }
          if (f.symbol.owner.ownersIterator.exists(o => !o.hasPackageFlag && o.isModuleClass && o.isStatic)) shapes("inside a static object") += 1
          shapes(s"arity ${f.vparams.length}") += 1
          inner(f.body)
        case a: Apply =>
          a.args.foreach(x => if (x.exists(_.isInstanceOf[Function])) shapes(s"$why with a lambda argument") += 1)
        case _ =>
      }
    }

    private def hasReturn(t: Tree): Boolean = t match {
      case _: Ident | _: Select => false
      case _ => t.exists(_.isInstanceOf[Return])
    }

    private def clearSubtrees(): Unit = { java.util.Arrays.fill(subTree.asInstanceOf[Array[AnyRef]], 0, nSub, null); java.util.Arrays.fill(subOwner.asInstanceOf[Array[AnyRef]], 0, nSub, null); nSub = 0 }

    /** The placeholders of the member at row `n0` replaced by the subtrees the tree transformer makes, in the order the tree phase makes them. */
    private def redoSubtrees(n0: Int): Unit = {
      val t0 = System.nanoTime
      val sb = subBuf
      sb.reset()
      if (subStart.length <= nSub) subStart = java.util.Arrays.copyOf(subStart, nSub + 1)
      var k = 0
      while (k < nSub) {
        val t = subTree(k); val o = subOwner(k)
        saveParamInfos(t)
        val c0 = System.nanoTime
        // The owner is entered with the subtree as its tree: a context the transformer's typer makes needs one, as for a fresh name creator.
        val r = if (o ne tr.currentOwner) tr.atOwner(t, o)(tr.flatTransform(t, subLift(k))) else tr.flatTransform(t, subLift(k))
        val c1 = System.nanoTime
        val s0 = sb.n
        subStart(k) = s0
        try window.trees.exportTree(r, sb)
        catch { case _: Unsupported => sb.abandon(s0); sb.leaf(OPAQUE, null, null, null, r); uStats.opaque += 1 }
        if (FlatUnCurry.lambdaCensus) {
          lStats.ns(subWhy(k) + ": transformer") += c1 - c0; lStats.ns(subWhy(k) + ": export") += System.nanoTime - c1; lStats.rows(subWhy(k) + ": export") += sb.n - s0
        }
        classesInMembers += window.trees.classesInMembers
        uStats.subtrees += 1; uStats.subtreeReasons(subWhy(k)) += 1
        k += 1
      }
      subStart(nSub) = sb.n
      uStats.subtreeRows += sb.n
      val c2 = System.nanoTime
      val src = b.detach(n0)
      splice(src, 0, 0, n0)
      if (FlatUnCurry.lambdaCensus) { lStats.ns("splice") += System.nanoTime - c2; lStats.rows("splice") += b.n - n0 }
      clearSubtrees()
      sb.clear()
      redoNs += System.nanoTime - t0
    }

    /** Appends row `i` of `src`, the rows from `n0` on as they were written, with placeholders from the `k`th on replaced; returns the next placeholder's index. */
    private def splice(src: FlatBuf, i: Int, k: Int, n0: Int): Int = {
      val e = i + src.size(i)
      if (k >= nSub || subRow(k) - n0 >= e) { b.copy(src, i, e); k }
      else if (subRow(k) - n0 == i) { b.copy(subBuf, subStart(k), subStart(k + 1)); k + 1 }
      else {
        val j = b.row(src, i)
        var c = i + 1; var kk = k
        while (c < e) { kk = splice(src, c, kk, n0); c += src.size(c) }
        b.size(j) = b.n - j
        kk
      }
    }

    // Census only: the member is exported again after a redo would have been made, with the trees the tree transformer
    // rewrites written as they are, so the rows are a complete form.
    private[this] var lenient = false

    private def redo(why: String): Unit =
      if (!inMember) throw new Unsupported(why)
      else if (lenient) ()
      else { reason = why; throw RedoMember }

    private def fin(i: Int): Unit = {
      b.size(i) = b.n - i
      if (changed) b.flags(i) = (b.flags(i) | FlatBuf.DIRTY).toByte
    }

    def unitTree(t: Tree, buf: FlatBuf): Unit = {
      b = buf
      try exp(t) finally b = null
      exportedRows = buf.n
    }

    private def exps(ts: List[Tree]): Unit = { var l = ts; while (!l.isEmpty) { exp(l.head); l = l.tail } }

    /** The tree for `t`, a type tree, in uncurry's output: `t` if it is a `TypeTree`, else a new one. */
    private def typeTree(t: Tree): Unit = {
      val tt = TypeTree(mapType(t.tpe)) setPos t.pos
      b.leaf(TYPETREE, tt.symbol, tt.tpe, null, tt)
      changed = true; typeTrees += 1
    }

    /**
     * For a reference `t` to `sym` with type `tp`, as `applyUnary`: the result type of the application to `()` it
     * takes, or null. A reference that is the function of an application only has its type made a method type: the
     * application uncurry adds is merged into the one it is in.
     */
    private def unary(t: Tree, sym: Symbol, isFun: Boolean): Type = {
      if ((sym eq null) || !(sym.hasFlag(Flags.METHOD) || sym.hasFlag(Flags.MODULE) && !sym.isStatic)) return null
      val tp = t.tpe
      if ((tp eq null) || tp.isInstanceOf[PolyType]) return null
      val mt = tp match {
        case m: MethodType => m
        case _ => val m = MethodType(Nil, tp.resultType); setType(t, m); m
      }
      if (isFun || !mt.params.isEmpty) null else mt.resultType
    }

    /** A reference to a by-name parameter or parameter field, which uncurry applies; a method is never one. */
    private def isByNameRef(sym: Symbol): Boolean =
      (sym ne null) && !sym.hasFlag(Flags.METHOD | Flags.PACKAGE) && sym.isTerm && isByName(sym)

    private def wrap(restpe: Type, sym: Symbol, t: Tree): Int =
      if (restpe eq null) -1
      else if (!wrapping) {
        if (!inMember) return -1
        if (nSites == sites.length) { sites = java.util.Arrays.copyOf(sites, nSites * 2); siteRoots = java.util.Arrays.copyOf(siteRoots, nSites * 2) }
        sites(nSites) = b.n; siteRoots(nSites) = memberRoot; nSites += 1
        -1
      }
      else { wraps += 1; b.leaf(APPLY, sym, restpe, null, t.pos) }

    private def endWrap(w: Int): Unit = if (w >= 0) { changed = true; fin(w) }

    private def exp(t: Tree): Unit = exp0(t, isFun = false)

    // ---- Lambda lifting on rows ----
    //
    // The tree phase lifts a lambda's body into a method in place: `{ def $anonfun$m(x') = body'; (x) => $anonfun$m(x) }`,
    // where `body'` is the body with references to the lambda's parameters replaced by the method's, the definitions the
    // lambda owned moved to the method, and `this` of an enclosing static object replaced by a reference to the object.
    // Here scalac's transformer makes that block for the lambda with a stand-in body, which makes the method's symbol
    // and tree, and the exporter writes the real body in place of the stand-in, making the three replacements as it
    // walks it: one frame for each lambda being lifted, innermost last.

    private[this] val lambdasOnRows = FlatUnCurry.lambdasOnRows
    private[this] var nFrames = 0
    private[this] var frFrom = new Array[List[Symbol]](8)
    private[this] var frTo = new Array[List[Symbol]](8)
    private[this] var frOld = new Array[Symbol](8)
    private[this] var frNew = new Array[Symbol](8)
    private[this] var frModules = new Array[List[Symbol]](8)
    private[this] var frSubst = new Array[java.util.IdentityHashMap[Type, Type]](8)
    private[this] var frMoved = new Array[mutable.HashSet[Symbol]](8)
    private[this] var frTypes = new Array[mutable.ArrayBuffer[Type]](8)
    private[this] val thisSubst = mutable.HashMap.empty[Symbol, java.util.IdentityHashMap[Type, Type]]

    private def fallbackLambda(why: String): Nothing = throw new LambdaFallback(why)

    /** Whether lambda `f` was written lifted; else nothing is written. */
    private def liftLambda(f: Function, isFun: Boolean): Boolean = {
      if (census || lenient || !inMember || inCtor || isFun) return false
      def no(why: String) = { uStats.lambdaFallbacks(why) += 1; false }
      if (f.vparams.isEmpty && isByNameRef(f.body.symbol) && f.attachments.get[SAMFunction].isEmpty) return no("eta-expanded by-name reference")
      f.body match {
        case Apply(target, _) if target.symbol.isArtifact && target.symbol.name.containsName(nme.ANON_FUN_NAME) && target.symbol.isLocalToBlock => return no("already lifted")
        case _ =>
      }
      if (!f.body.pos.isDefined) return no("body without a position")
      if (isSelfSynchronized(f.body)) return no("synchronized body")
      if (tr.flatMustExpand(f)) return no("expanded to a class")
      val n0 = b.n; val l0 = logN; val s0 = symN; val o0 = ownN; val k0 = nSub; val fr0 = nFrames
      val saved = changed; val owner0 = owner; val lift0 = lift
      try {
        // The parameters' trees, as an enclosing lambda's replacements leave them.
        if (nFrames > 0) f.vparams.foreach(substWalk)
        val stub = Literal(Constant(())).setType(f.body.tpe)
        val f2 = Function(f.vparams, stub).copyAttrs(f)
        val r = if (owner ne tr.currentOwner) tr.atOwner(f, owner)(tr.flatTransform(f2, lift)) else tr.flatTransform(f2, lift)
        r match {
          case blk @ Block(List(dd: DefDef), fn: Function) if (dd.rhs eq stub) && (dd.vparamss.lengthCompare(1) == 0) =>
            val bi = b.leaf(BLOCK, null, blk.tpe, null, blk)
            val di = b.leaf(DEFDEF, dd.symbol, dd.tpe, dd.name, dd)
            window.trees.exportTree(dd.tpt, b)
            dd.vparamss.head.foreach(p => window.trees.exportTree(p, b))
            // The typer adapts the lifted method's body to its result type, as it did the stand-in: it skolemizes an
            // existential type, for one. The tree phase adapts the body with the parameters replaced.
            if (stub.tpe ne f.body.tpe) {
              if (f.body.tpe.substSym(f.vparams.map(_.symbol), dd.vparamss.head.map(_.symbol)) ne f.body.tpe) fallbackLambda("body type adapted")
              setType(f.body, stub.tpe)
            }
            val bodyRow = b.n
            pushFrame(f, dd)
            owner = dd.symbol; lift = false
            exp(f.body)
            popFrame()
            owner = owner0; lift = lift0
            b.size(di) = b.n - di; b.flags(di) = (b.flags(di) | FlatBuf.DIRTY).toByte
            window.trees.exportTree(fn, b)
            b.size(bi) = b.n - bi; b.flags(bi) = (b.flags(bi) | FlatBuf.DIRTY).toByte
            uStats.lambdas += 1; uStats.lambdaRows += b.n - bodyRow
            changed = true
            true
          case _ => fallbackLambda("other result")
        }
      } catch {
        case e: LambdaFallback =>
          b.abandon(n0); restoreFrom(l0); restoreSyms(s0); restoreOwners(o0)
          var k = nSub - 1; while (k >= k0) { subTree(k) = null; subOwner(k) = null; k -= 1 }; nSub = k0
          while (nFrames > fr0) popFrame()
          changed = saved; owner = owner0; lift = lift0
          uStats.lambdaFallbacks(e.why) += 1
          false
      }
    }

    private def pushFrame(f: Function, dd: DefDef): Unit = {
      if (nFrames == frFrom.length) {
        val c = nFrames * 2
        frFrom = java.util.Arrays.copyOf(frFrom, c); frTo = java.util.Arrays.copyOf(frTo, c); frOld = java.util.Arrays.copyOf(frOld, c)
        frNew = java.util.Arrays.copyOf(frNew, c); frModules = java.util.Arrays.copyOf(frModules, c); frSubst = java.util.Arrays.copyOf(frSubst, c)
        frMoved = java.util.Arrays.copyOf(frMoved, c); frTypes = java.util.Arrays.copyOf(frTypes, c)
      }
      val k = nFrames
      frFrom(k) = f.vparams.map(_.symbol); frTo(k) = dd.vparamss.head.map(_.symbol)
      frOld(k) = f.symbol; frNew(k) = dd.symbol
      // As `substThisForModule` in `mkMethodForFunctionBody`, innermost first.
      frModules(k) = dd.symbol.owner.ownersIterator.filter(x => !x.hasPackageFlag && x.isModuleClass && x.isStatic).toList
      frSubst(k) = null; frMoved(k) = null; frTypes(k) = null
      nFrames = k + 1
    }

    private def popFrame(): Unit = {
      val k = nFrames - 1
      // As `ChangeOwnerTraverser`: the caches of the types in the body that mention a definition moved to the method.
      if (frMoved(k) ne null) new InvalidateTypeCaches(frMoved(k)).invalidate(frTypes(k))
      frFrom(k) = null; frTo(k) = null; frOld(k) = null; frNew(k) = null; frModules(k) = null; frSubst(k) = null; frMoved(k) = null; frTypes(k) = null
      nFrames = k
    }

    /** A copy of `t`, a subtree of a lambda body being lifted, with the lifting frames' replacements made. */
    private def liftedCopy(t: Tree): Tree = {
      object replace extends Transformer {
        override def transform(x: Tree): Tree = {
          val y = inLifted(x)
          if ((y ne x) && x.isInstanceOf[This]) y else super.transform(y)
        }
      }
      replace.transform(duplicateAndKeepPositions(t))
    }

    /** The trees under `t`, not written, with the lifting frames' replacements made, as for a lambda's parameters. */
    private def substWalk(t: Tree): Unit = {
      if (inLifted(t) ne t) fallbackLambda("replaced tree in a parameter")
      t.children.foreach(substWalk)
    }

    /** Tree `t` of a lambda body being lifted, with each frame's replacements made in place, outermost frame first: the tree to write for it. */
    private def inLifted(t: Tree): Tree = {
      var r = t
      var k = 0
      while (k < nFrames) { r = inFrame(r, k); k += 1 }
      r
    }

    private def inFrame(t: Tree, k: Int): Tree = {
      // As `TreeSymSubstituter`
      if (t.hasSymbolField) {
        val sym = t.symbol
        if ((sym ne null) && (sym ne NoSymbol)) {
          var f = frFrom(k); var to = frTo(k)
          while (!f.isEmpty) { if (sym eq f.head) { setSymbol(t, to.head); f = Nil } else { f = f.tail; to = to.tail } }
          t match {
            case d: MemberDef =>
              def check(s: Symbol) = { val i = s.info; val i1 = substSym(i, k); if ((i1 ne i) && !(i1 =:= i)) fallbackLambda("definition whose type mentions a parameter") }
              check(d.symbol); if (d.symbol.isModule) check(d.symbol.moduleClass)
              if (!d.mods.annotations.isEmpty) fallbackLambda("annotated definition")
            case d: DefTree =>
              val i = d.symbol.info; val i1 = substSym(i, k); if ((i1 ne i) && !(i1 =:= i)) fallbackLambda("definition whose type mentions a parameter")
            case _ =>
          }
        }
      }
      val tp = t.tpe
      if (tp ne null) {
        val tp1 = substThisAll(substSym(tp, k), k)
        if (tp1 ne tp) setType(t, tp1)
        if (frTypes(k) eq null) frTypes(k) = new mutable.ArrayBuffer[Type](64)
        frTypes(k) += t.tpe
      }
      // As `ChangeOwnerTraverser`
      t match {
        case _: DefTree | _: Function =>
          val sym = t.symbol
          if ((sym ne null) && (sym ne NoSymbol) && (sym.owner eq frOld(k))) {
            if (frMoved(k) eq null) frMoved(k) = mutable.HashSet.empty
            setOwner(sym, frNew(k)); frMoved(k) += sym
            if (sym.isModule) { setOwner(sym.moduleClass, frNew(k)); frMoved(k) += sym.moduleClass }
          }
        case _ =>
      }
      // `TreeSymSubstituter` rebuilds a reference with its symbol's name.
      val t1 = t match {
        case r: Ident if (r.symbol ne NoSymbol) && (r.name ne r.symbol.name) => treeCopy.Ident(r, r.symbol.name)
        case r: Select if (r.symbol ne NoSymbol) && (r.name ne r.symbol.name) => treeCopy.Select(r, r.qualifier, r.symbol.name)
        case _ => t
      }
      // As `ThisSubstituter`
      t1 match {
        case th: This if frModules(k).contains(th.symbol) => gen.mkAttributedIdent(th.symbol.sourceModule)
        case _ => t1
      }
    }

    private def substSym(tp: Type, k: Int): Type = tp match {
      case r: TypeRef if plain(r) => tp
      case m: MethodType if plainMethod(m) => tp
      case _ =>
        var c = frSubst(k)
        if (c eq null) { c = new java.util.IdentityHashMap[Type, Type](16); frSubst(k) = c }
        val h = c.get(tp)
        if (h ne null) h
        else { val r = tp.substSym(frFrom(k), frTo(k)); c.put(tp, r); r }
    }

    private def substThisAll(tp: Type, k: Int): Type = {
      var r = tp
      var l = frModules(k)
      while (!l.isEmpty) {
        val clazz = l.head
        val c = thisSubst.getOrElseUpdate(clazz, new java.util.IdentityHashMap[Type, Type](64))
        val h = c.get(r)
        r = if (h ne null) h else { val x = r.substThis(clazz, gen.mkAttributedIdent(clazz.sourceModule).tpe); c.put(r, x); x }
        l = l.tail
      }
      r
    }

    private def exp0(t0: Tree, isFun: Boolean): Unit = {
      val b = this.b
      if (t0 eq EmptyTree) { b.leaf(EMPTY, null, null, null, t0); return }
      val t = if (nFrames > 0) inLifted(t0) else t0
      val saved = changed
      // A replaced tree makes its parent's row dirty, so the importer builds the parent anew.
      changed = t ne t0
      t match {
        case s: Select =>
          if (s.name.isTypeName) typeTree(s)
          else {
            val sym = s.symbol
            if (isByNameRef(sym) && subtree(s, "by-name parameter", isFun)) { changed = saved | changed; return }
            retype(s)
            val w = wrap(unary(s, sym, isFun), sym, s)
            val i = b.leaf(SELECT, sym, s.tpe, s.name, s)
            val q = s.qualifier
            // `try` inside a qualifier of a value class's member is lifted.
            if (!lift && !(q.isInstanceOf[Ident] || q.isInstanceOf[This]) && (q.tpe ne null) && q.tpe.typeSymbol.isDerivedValueClass) {
              lift = true; exp(q); lift = false
            } else exp(q)
            fin(i); endWrap(w)
          }
        case tt: TypeTree => retype(tt); b.leaf(TYPETREE, tt.symbol, tt.tpe, null, tt)
        case a: Apply => expApply(a, isFun)
        case r: Ident =>
          if (r.name.isTypeName) typeTree(r)
          else {
            val sym = r.symbol
            if (isByNameRef(sym) && subtree(r, "by-name parameter", isFun)) { changed = saved | changed; return }
            retype(r)
            val w = wrap(unary(r, sym, isFun), sym, r)
            b.leaf(IDENT, sym, r.tpe, r.name, r)
            endWrap(w)
          }
        case r: This => retype(r); b.leaf(THIS, r.symbol, r.tpe, null, r)
        case v: ValDef => expValDef(v, dropRhs = false)
        case d: DefDef => expDefDef(d)
        case l: Literal => retype(l); b.leaf(LITERAL, null, l.tpe, l.value, l)
        case k: Block => retype(k); val i = b.leaf(BLOCK, null, k.tpe, null, k); exps(k.stats); exp(k.expr); fin(i)
        case s: Super => retype(s); val i = b.leaf(SUPER, null, s.tpe, null, s); exp(s.qual); b.sym(i) = symOfChild(i, s); fin(i)
        case f: If => retype(f); val i = b.leaf(IF, null, f.tpe, null, f); exp(f.cond); exp(f.thenp); exp(f.elsep); fin(i)
        case a: TypeApply =>
          val sym = a.symbol
          retype(a)
          val w = wrap(unary(a, sym, isFun), sym, a)
          val i = b.leaf(TYPEAPPLY, null, a.tpe, null, a); exp(a.fun); b.sym(i) = symOfChild(i, a); exps(a.args); fin(i)
          endWrap(w)
        case a: Assign =>
          if (a.lhs.isInstanceOf[RefTree] || !subtree(a, "assignment to " + a.lhs.shortClass, isFun)) {
            retype(a)
            val i = b.leaf(ASSIGN, null, a.tpe, null, a)
            val l0 = lift; lift = true; exp(a.lhs); exp(a.rhs); lift = l0
            fin(i)
          }
        case n: New => retype(n); val i = b.leaf(NEW, null, n.tpe, null, n); exp(n.tpt); fin(i)
        case l: LabelDef => retype(l); val i = b.leaf(LABELDEF, l.symbol, l.tpe, l.name, l); exps(l.params); exp(l.rhs); fin(i)
        case y: Typed =>
          val seq = y.tpt match { case Ident(tpnme.WILDCARD_STAR) => true case _ => false }
          if (!seq || !subtree(y, "sequence argument", isFun)) { retype(y); val i = b.leaf(TYPED, null, y.tpe, null, y); exp(y.expr); exp(y.tpt); fin(i) }
        case c: ClassDef => expClass(c, c.symbol, c.mods, c.tparams, c.impl)
        case m: ModuleDef => expClass(m, m.symbol, m.mods, Nil, m.impl)
        case c: CaseDef => retype(c); val i = b.leaf(CASEDEF, null, c.tpe, null, c); exp(c.pat); exp(c.guard); exp(c.body); fin(i)
        case f: Function =>
          if (!(lambdasOnRows && liftLambda(f, isFun)) && !subtree(f, "function", isFun)) { retype(f); val i = b.leaf(FUNCTION, f.symbol, f.tpe, null, f); exps(f.vparams); exp(f.body); fin(i) }
        case r: Throw => retype(r); val i = b.leaf(THROW, null, r.tpe, null, r); exp(r.expr); fin(i)
        case m: Match => retype(m); val i = b.leaf(MATCH, null, m.tpe, null, m); exp(m.selector); exps(m.cases); fin(i)
        case p: PackageDef => expPackage(p)
        case r: Try =>
          if (!(lift && !r.catches.isEmpty) || !subtree(r, "try in expression position", isFun)) {
            retype(r); val i = b.leaf(TRY, null, r.tpe, null, r); exp(r.block); exps(r.catches); exp(r.finalizer); fin(i)
          }
        case a: ArrayValue => retype(a); val i = b.leaf(ARRAYVALUE, null, a.tpe, null, a); exp(a.elemtpt); exps(a.elems); fin(i)
        case d: Bind =>
          if (d.name.isTypeName) typeTree(d)
          else { retype(d); val i = b.leaf(BIND, d.symbol, d.tpe, d.name, d); exp(d.body); fin(i) }
        case a: Alternative => retype(a); val i = b.leaf(ALTERNATIVE, null, a.tpe, null, a); exps(a.trees); fin(i)
        case r: Return =>
          val o = owner
          if ((r.symbol ne o.enclMethod) || o.isLazy || o.isAnonymousFunction) redo("non-local return")
          retype(r); val i = b.leaf(RETURN, r.symbol, r.tpe, null, r); exp(r.expr); fin(i)
        case td: TypeDef =>
          if (inMember) { redo("type definition"); b.leaf(OPAQUE, null, null, null, td) }
          else {
            val r = tr.transform(td)
            if (r ne td) changed = true
            b.leaf(OPAQUE, null, null, null, r)
          }
        case _ =>
          if (t.isType) typeTree(t)
          else if (inMember) { redo("tree " + t.shortClass); b.leaf(OPAQUE, null, null, null, t) }
          else throw new Unsupported("tree " + t.shortClass)
      }
      changed = saved | changed
    }

    /** The symbol of an `Apply`, `TypeApply` or `Super` at row `i`: its first child's, which it forwards to. */
    private def symOfChild(i: Int, t: Tree): AnyRef = if (b.tag(i + 1) == OPAQUE) t.symbol else b.sym(i + 1)

    /** Whether a call of a method of type `ft` has an argument the tree transformer rewrites: varargs or by-name. */
    private def checkArgs(ft: Type): String = {
      // As `transformArgs`, from the types before uncurry's.
      val ps = if (ft eq null) Nil else ft.params
      if (!ps.isEmpty) {
        if (isVarArgsList(ps)) return "varargs"
        var l = ps
        while (!l.isEmpty) { if (l.head.info.typeSymbol eq ByNameParamClass) return "by-name argument"; l = l.tail }
      }
      null
    }

    /** An application, with the applications in its function flattened into it, as uncurry flattens curried calls. */
    private def expApply(a: Apply, isFun: Boolean): Unit = {
      // The argument lists, innermost first, when there is more than one.
      var argss: List[List[Tree]] = Nil
      var depth = 1
      var f: Tree = a.fun
      var why = checkArgs(f.tpe)
      while (f.isInstanceOf[Apply]) {
        val x = f.asInstanceOf[Apply]
        if (argss.isEmpty) argss = a.args :: Nil
        argss = x.args :: argss
        depth += 1
        if (why eq null) why = checkArgs(x.fun.tpe)
        f = x.fun
      }
      if ((why ne null) && subtree(a, why, isFun)) return
      retype(a)
      // The flattened application keeps the outer one's attributes and class (an `ApplyToImplicitArgs`), as the tree copier does.
      val i = b.leaf(APPLY, null, a.tpe, null, a)
      if (depth > 1) { changed = true; flattened += depth - 1 }
      val fsym = f.symbol
      val noReceiver = (fsym ne null) && (fsym.isLabel || (fsym eq currentRun.runDefinitions.Boolean_and) || (fsym eq currentRun.runDefinitions.Boolean_or))
      exp0(f, isFun = true)
      b.sym(i) = symOfChild(i, a)
      val l0 = lift
      if (!noReceiver) lift = true
      if (depth == 1) exps(a.args)
      else { var l = argss; while (!l.isEmpty) { exps(l.head); l = l.tail } }
      lift = l0
      fin(i)
    }

    private def newMods(mods: Modifiers): Modifiers = if (mods.annotations.isEmpty) mods else tr.transformModifiers(mods)

    private def expValDef(v: ValDef, dropRhs: Boolean): Unit = {
      // A parameter is written here, not by `exp0`.
      if (nFrames > 0 && dropRhs && (inLifted(v) ne v)) fallbackLambda("replaced parameter")
      if (v eq noSelfType) {
        val i = b.leaf(VALDEF, v.symbol, v.tpe, v.name, v); exp(v.tpt); exp(v.rhs); b.size(i) = b.n - i
        return
      }
      val sym = v.symbol
      if (sym eq NoSymbol) throw new Unsupported("ValDef without symbol")
      var orig: Tree = v
      if (!v.mods.annotations.isEmpty) {
        val fi = tr.enterFrame(v, sym)
        val m1 = try newMods(v.mods) finally tr.exitFrame(fi)
        if (m1 ne v.mods) { orig = copyValDef(v)(mods = m1).copyAttrs(v); changed = true; shells += 1 }
      }
      retype(v)
      val i = b.leaf(VALDEF, sym, v.tpe, v.name, orig)
      val o0 = owner; val l0 = lift
      owner = sym
      if (!sym.owner.isSourceMethod || v.mods.isLazy) lift = true
      exp(v.tpt)
      if (dropRhs && (v.rhs ne EmptyTree)) { b.leaf(EMPTY, null, null, null, EmptyTree); changed = true; defaults += 1 }
      else exp(v.rhs)
      owner = o0; lift = l0
      fin(i)
    }

    private def isSelfSynchronized(rhs: Tree) = rhs match {
      case Apply(fn @ TypeApply(Select(_, _), _), _) => fn.symbol == Object_synchronized
      case _ => false
    }

    private def expDefDef(d: DefDef): Unit = {
      val sym = d.symbol
      if (isSelfSynchronized(d.rhs)) redo("synchronized method")
      if (sym.hasAnnotation(VarargsClass)) redo("@varargs method")
      val vss = d.vparamss
      val one = !vss.isEmpty && vss.tail.isEmpty
      // As `dependentParamTypeErasure.isDependent`, for one parameter list too: a parameter type that mentions an
      // enclosing method's parameter, or a skolem the uncurried signature does not, takes a new type and a cast.
      if (!vss.isEmpty && isDependent(sym.info)) redo("dependent parameter types")
      if (vss.forall(_.isEmpty)) {
        val info = sym.info
        // Dealiased, as uncurry's info transform normalizes the result type the tree phase tests.
        (if (one) info.resultType else info.finalResultType).dealias match {
          case FoldableConstantType(_) => redo("constant result")
          case _ =>
        }
      }
      var orig: Tree = d
      val ctor = sym.isClassConstructor
      if (!d.tparams.isEmpty || (!ctor && !d.mods.annotations.isEmpty)) {
        val fi = tr.enterFrame(d, sym)
        try {
          val m1 = if (ctor) d.mods else newMods(d.mods)
          val tps1 = tr.transformTypeDefs(d.tparams)
          if ((m1 ne d.mods) || (tps1 ne d.tparams)) {
            orig = DefDef(m1, d.name, tps1, d.vparamss, d.tpt, d.rhs).copyAttrs(d); changed = true; shells += 1
          }
        } finally tr.exitFrame(fi)
      }
      retype(d)
      val i = b.leaf(DEFDEF, sym, d.tpe, d.name, orig)
      if (!one) { changed = true; paramLists += 1 }
      val o0 = owner; val l0 = lift; val c0 = inCtor
      owner = sym; lift = false; inCtor = ctor
      exp(d.tpt)
      var l = vss
      while (!l.isEmpty) {
        var ps = l.head
        while (!ps.isEmpty) { expValDef(ps.head, dropRhs = true); ps = ps.tail }
        l = l.tail
      }
      exp(d.rhs)
      owner = o0; lift = l0; inCtor = c0
      fin(i)
    }

    /** A class or object; its body is a member table unless it is inside a member. */
    private def expClass(c: ImplDef, sym: Symbol, mods: Modifiers, tparams: List[TypeDef], impl: Template): Unit = {
      if (inMember) classesInMembers += 1
      val clazz = if (c.isInstanceOf[ModuleDef]) sym.moduleClass else sym
      val fi = tr.enterFrame(c, clazz)
      try {
        var orig: Tree = c
        if (!tparams.isEmpty || !mods.annotations.isEmpty) {
          val m1 = newMods(mods)
          val tps1 = tr.transformTypeDefs(tparams)
          if ((m1 ne mods) || (tps1 ne tparams)) {
            orig = (c match {
              case cd: ClassDef => ClassDef(m1, cd.name, tps1, impl)
              case md: ModuleDef => ModuleDef(m1, md.name, impl)
            }).copyAttrs(c)
            changed = true; shells += 1
          }
        }
        retype(c)
        val i = b.leaf(CLASSDEF, sym, c.tpe, c.name, orig)
        val o0 = owner; owner = clazz
        expTemplate(impl)
        owner = o0
        fin(i)
      } finally tr.exitFrame(fi)
    }

    private def expTemplate(t: Template): Unit = {
      val fi = tr.enterFrame(t, tr.currentOwner)
      try {
        retype(t)
        val i = b.leaf(TEMPLATE, t.symbol, t.tpe, null, t)
        val c0 = inCtor; inCtor = false
        var np = 0; var l = t.parents
        while (!l.isEmpty) { exp(l.head); np += 1; l = l.tail }
        b.n1(i) = np
        exp(t.self)
        if (inMember) {
          // As `transformStats`: an expression in the body is owned by the template's local dummy.
          var l = t.body
          while (!l.isEmpty) {
            val st = l.head
            if (st.isTerm) { val o0 = owner; owner = t.symbol; exp(st); owner = o0 } else exp(st)
            l = l.tail
          }
        }
        else {
          val m = new Members(8); b.aux(i) = m
          stats(m, t.body, t.symbol)
          // Java varargs forwarders made by the tree transformer for redone members go first, as `postTransform` puts them.
          val added = tr.flatTemplateMembers(t)
          if (!added.isEmpty) {
            var k = 0
            added.foreach { d =>
              val s0 = store.n
              try window.trees.exportTree(d, store)
              catch { case _: Unsupported => store.abandon(s0); store.leaf(OPAQUE, null, null, null, d); uStats.opaque += 1 }
              m.insert(k, store, s0); k += 1
            }
            changed = true
          }
        }
        inCtor = c0
        fin(i)
      } finally tr.exitFrame(fi)
    }

    private def expPackage(p: PackageDef): Unit = {
      val fi = tr.enterFrame(p, p.symbol)
      try {
        val i = b.leaf(PACKAGEDEF, p.symbol, p.tpe, null, p)
        exp(p.pid)
        val m = new Members(4); b.aux(i) = m
        stats(m, p.stats, p.symbol)
        fin(i)
      } finally tr.exitFrame(fi)
    }

    /** The statements of a package or class outside any member: classes are walked as structure, the rest are members. */
    private def stats(m: Members, ts: List[Tree], exprOwner: Symbol): Unit = {
      var l = ts
      while (!l.isEmpty) {
        val s = l.head
        if (s.isInstanceOf[ClassDef] || s.isInstanceOf[ModuleDef] || s.isInstanceOf[PackageDef] || s.isInstanceOf[TypeDef]) { m.init(b, b.n); exp(s) }
        else member(m, s, exprOwner)
        l = l.tail
      }
    }

    private def member(m: Members, stat: Tree, exprOwner: Symbol): Unit = {
      val n0 = b.n; val l0 = logN
      m.init(b, n0)
      membersSeen += 1; uStats.members += (if (census) 0 else 1)
      val owner1 = if (stat.isTerm) exprOwner else tr.currentOwner
      val saved = changed
      inMember = true; lift = false; changed = false; reason = null; owner = owner1; memberRoot = n0
      val nSites0 = nSites
      val s0 = symN; val o0 = ownN
      try { exp(stat); if (nSub > 0) redoSubtrees(n0) }
      catch {
        case RedoMember =>
          b.abandon(n0); restoreFrom(l0); restoreSyms(s0); restoreOwners(o0); clearSubtrees(); while (nFrames > 0) popFrame()
          if (census) {
            nSites = nSites0
            lenient = true; lift = false; changed = false; owner = owner1
            try exp(stat) finally lenient = false
          }
          else redoMember(stat, exprOwner, owner1)
      } finally { inMember = false; changed = saved; owner = NoSymbol; inCtor = false }
      dropSyms(s0); if (!keepOwners) dropOwners(o0)
      if (census && (reason ne null)) {
        redoMembers += 1; redoRows += b.n - n0; reasonsSeen(reason) += 1
        nSites = nSites0 // the tree transformer redoes this member, so its sites are not edits
      }
      reason = null
    }

    private def dropSyms(n0: Int): Unit = { java.util.Arrays.fill(symT.asInstanceOf[Array[AnyRef]], n0, symN, null); java.util.Arrays.fill(symS.asInstanceOf[Array[AnyRef]], n0, symN, null); symN = n0 }
    private def dropOwners(n0: Int): Unit = {
      java.util.Arrays.fill(ownS.asInstanceOf[Array[AnyRef]], n0, ownN, null); java.util.Arrays.fill(ownO.asInstanceOf[Array[AnyRef]], n0, ownN, null)
      java.util.Arrays.fill(ownNew.asInstanceOf[Array[AnyRef]], n0, ownN, null); ownN = n0
    }

    private def redoMember(stat: Tree, exprOwner: Symbol, owner1: Symbol): Unit = {
      val t0 = System.nanoTime
      uStats.redone += 1; uStats.reasons(reason) += 1
      saveParamInfos(stat)
      val r = if (owner1 ne tr.currentOwner) tr.atOwner(stat, owner1)(tr.transform(stat)) else tr.transform(stat)
      val n0 = b.n
      try window.trees.exportTree(r, b)
      catch { case _: Unsupported => b.abandon(n0); b.leaf(OPAQUE, null, null, null, r); uStats.opaque += 1 }
      classesInMembers += window.trees.classesInMembers
      uStats.redoneRows += b.n - n0
      redoNs += System.nanoTime - t0
    }
  }
}

object FlatUnCurry {
  private def census = java.lang.Boolean.getBoolean("scalac.flat.uncurry.census")
  private def lambdaCensus = java.lang.Boolean.getBoolean("scalac.flat.uncurry.lambdas.census")
  /** `-Dscalac.flat.uncurry.lambdas=placeholder` leaves every lambda to scalac's transformer, as before lambda lifting on rows. */
  private def lambdasOnRows = System.getProperty("scalac.flat.uncurry.lambdas", "") != "placeholder"
}
