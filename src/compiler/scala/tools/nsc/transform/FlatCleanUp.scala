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
import scala.tools.nsc.flat.{Apply => FApply, ArrayValue => FArrayValue, Select => FSelect, TypeApply => FTypeApply, _}
import Tags._

/** Measurement only: cleanup as a mini-phase over flat trees (`-Yflat-cleanup`), for the cases that need no new symbols. */
trait FlatCleanUp { self: CleanUp =>
  import global._
  import definitions._

  private object flatTrees extends FlatTrees { val global: self.global.type = self.global }

  private[this] val ownIn = new FlatBuf(1 << 14)
  private[this] val ownStore = new FlatBuf(1 << 12)
  /** The unit's rows; under `-Yflat-window` its kept form's export. */
  private[this] var in = ownIn
  /** Chunks of the members a hook rewrote, for the current unit; under `-Yflat-window` the kept form's store. */
  private[this] var store = ownStore
  private[this] lazy val window: global.flatWindow.type = global.flatWindow
  private[this] var mini: CleanUpMini = null
  private[this] var driver: Driver = null

  private object flatStats {
    var flatUnits, sharedUnits, fallbackUnits, mismatches, rewrites, copiedMembers, fallbackMembers = 0
    var memberFallbackNs = 0L
    val memberReasons = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    var flatRows, fallbackRows = 0L
    var exportNs, scanNs, copyNs, importNs, treeNs, fallbackNs, phaseNs = 0L
    var copiedRows = 0L
    val reasons = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
  }

  // Member lookups in Definitions, made once: the mini-phase's guards run for every Apply.
  private lazy val flatGenericArrayApply = ArrayModule_genericApply
  private lazy val flatSymbolApply = Symbol_apply

  // Typed once: the new trees the flat cases stamp out.
  private lazy val nilRef: Tree = gen.mkNil
  private lazy val consNew: Apply = {
    typer.typed(New(ConsClass, dummy(ObjectTpe), dummy(NilModule.moduleClass.tpe))).asInstanceOf[Apply]
  }

  /** `-Yflat-cleanup` and `-Yflat-check`, or the system properties `scalac.flat.cleanup` and `scalac.flat.check` for test runners that do not pass options through. */
  protected def flatCleanupOn: Boolean = settings.YflatCleanup.value || java.lang.Boolean.getBoolean("scalac.flat.cleanup") || window.on
  protected def flatCheckOn: Boolean = settings.YflatCheck.value || java.lang.Boolean.getBoolean("scalac.flat.check")

  // Typed once per run and stamped out: calls of a static method, primitive conversions, classOf a primitive.
  private def dummy(tp: Type) = gen.mkAttributedIdent(rootMirror.RootClass.newValue(TermName("flat$")).setInfo(tp))
  private lazy val staticCalls = perRunCaches.newMap[(Symbol, Symbol), Apply]()
  private lazy val conversions = perRunCaches.newMap[(Symbol, Name), Apply]()
  private lazy val classOfs = perRunCaches.newMap[Symbol, Tree]()

  class FlatPhase(prev: scala.tools.nsc.Phase) extends Phase(prev) with FusedPhase {
    override def apply(unit: CompilationUnit): Unit = {
      val t0 = System.nanoTime
      if (flatCleanupOn) flatApply(unit, this) else { if (window.on) window.release(unit); newTransformer(unit).transformUnit(unit) }
      flatStats.phaseNs += System.nanoTime - t0
    }
    override def run(): Unit = window.runPhase(this)(super.run())
    def begin(): Unit = {
      if (flatCleanupOn) { mini = new CleanUpMini; driver = new Driver(mini); driver.fallback = memberFallback }
      classified = if (flatCleanupOn && window.flatThreads > 0) new java.util.IdentityHashMap else null
      par.units = 0; par.clean = 0; par.ns = 0
    }
    override def prepare(units: Array[Global#CompilationUnit]): Unit =
      if (classified ne null) classifyInParallel(units.asInstanceOf[Array[CompilationUnit]], window.flatThreads)
    def end(): Unit = {
      import flatStats._
      val parLine = if (classified eq null) Nil else List(f"flat threads: cleanup classified ${par.units} units on ${window.flatThreads} threads in ${par.ns / 1e6}%.2f ms; ${par.clean} members clean, ${driver.skippedMembers} scans skipped")
      classified = null
      mini = null; driver = null
      def ms(ns: Long) = f"${ns / 1e6}%.1f ms"
      val lines = new mutable.ListBuffer[String]
      lines += s"cleanup phase ${ms(phaseNs)}"
      if (flatCleanupOn) lines += s"flat cleanup: $flatUnits units ($flatRows rows, $rewrites rewrites, $sharedUnits units unchanged) flat, $fallbackUnits units ($fallbackRows rows) fell back; " +
        s"export ${ms(exportNs)}, scan in place ${ms(scanNs)}, copying scan of $copiedMembers members ($copiedRows rows) ${ms(copyNs)}, import ${ms(importNs)}, tree cleanup of fallback units ${ms(fallbackNs)}" +
        (if (flatCheckOn) s"; tree cleanup of the flat units ${ms(treeNs)}; $mismatches mismatches" else "")
      if (flatCleanupOn) lines += s"flat cleanup: $fallbackMembers members of flat units took the tree cleanup, ${ms(memberFallbackNs)}"
      reasons.toList.sortBy(-_._2).foreach { case (r, n) => lines += s"  fallback: $n x $r" }
      memberReasons.toList.sortBy(-_._2).foreach { case (r, n) => lines += s"  member fallback: $n x $r" }
      if (window.on && window.isLast(phaseName)) lines += window.report()
      lines ++= parLine
      window.log(lines.toList)
    }
  }

  /** Per unit with a kept form, the members its parallel classification found clean (`-Yflat-threads`), or null. */
  private[this] var classified: java.util.IdentityHashMap[CompilationUnit, java.util.IdentityHashMap[FlatBuf, java.util.BitSet]] = null
  private object par { var units, clean = 0; var ns = 0L }

  /**
   * Classifies the members of each of `units` with a kept form on `n` threads, each with its own mini-phase and driver
   * made here, before the phase's pass over them; the scan of the phase then skips the members found clean. A unit whose
   * classification throws is scanned whole.
   */
  private def classifyInParallel(units: Array[CompilationUnit], n: Int): Unit = {
    val forms = units.map(window.kept)
    val idx = units.indices.filter(i => (forms(i) ne null) && !units(i).isJava).toArray
    // The definitions the hooks read, and the info of `List` at this phase, forced here rather than on a worker.
    locally {
      val rd = currentRun.runDefinitions
      rd.isSeqApply(Ident(nme.EMPTY)); rd.isNil(NoSymbol); rd.isBox(NoSymbol)
      rd.PreDef_primitives2Primitives; rd.primitiveWrapArrayMethod; rd.wrapVarargsRefArrayMethod; rd.genericWrapVarargsRefArrayMethod
      SeqModuleAlias; NilModuleAlias; ListModuleAlias; Collection_SeqModule; ScalaPackageObject
    }
    val workers = new java.util.concurrent.ArrayBlockingQueue[(CleanUpMini, Driver)](n)
    for (_ <- 0 until n) { val m = new CleanUpMini; m.classifyOnly = true; workers.add((m, new Driver(m))) }
    val t0 = System.nanoTime
    val results = window.inParallel(idx.length, i => forms(idx(i)).buf.n.toLong) { i =>
      val (m, d) = workers.take()
      val clean = new java.util.IdentityHashMap[FlatBuf, java.util.BitSet]
      try {
        m.startUnit(units(idx(i)))
        d.classifyUnit(forms(idx(i)).buf, 0, clean)
      } catch {
        case e: VirtualMachineError => throw e
        case _: Throwable => clean.clear()
      } finally workers.put((m, d))
      clean
    }
    par.ns += System.nanoTime - t0
    var i = 0
    while (i < idx.length) {
      classified.put(units(idx(i)), results(i)); par.units += 1
      results(i).values.forEach(bs => par.clean += bs.cardinality)
      i += 1
    }
  }

  /** Whether the current unit's rows are a form kept across the window. */
  private[this] var inWindow = false

  private def flatApply(unit: CompilationUnit, ph: scala.tools.nsc.Phase): Unit = {
    inWindow = false
    import flatStats._
    val counters0 = freshCounters(unit)
    val firstId = global.getCurrentSymbolIdCount + 1
    val t0 = System.nanoTime
    var form: UnitForm = null
    var undo: window.Snapshot = null
    try {
      if (window.on) {
        form = window.formOf(unit); in = form.buf; store = form.store
        undo = new window.Snapshot(form)
        inWindow = true
      } else {
        in = ownIn; store = ownStore
        in.n = 0; store.n = 0
        flatTrees.exportTree(unit.body, in)
        if (!Driver.isStructural(in, 0)) throw new Unsupported("unit is not a package")
      }
      val t1 = System.nanoTime
      exportNs += t1 - t0
      // Members are scanned in place; only a member in which a hook replaces a node is copied.
      mini.startUnit(unit)
      val redoNs0 = driver.redoNs; val redoneRows0 = driver.redoneRows; val redone0 = driver.redoneMembers; val edits0 = driver.edits
      val fallbackNs0 = memberFallbackNs
      driver.skipClean = if (classified ne null) classified.get(unit) else null
      val changed = try driver.scanUnit(in, 0, store) finally driver.skipClean = null
      val t2 = System.nanoTime
      val redoNs = driver.redoNs - redoNs0
      scanNs += (t2 - t1) - redoNs - (memberFallbackNs - fallbackNs0); copyNs += redoNs
      copiedRows += driver.redoneRows - redoneRows0; copiedMembers += driver.redoneMembers - redone0; rewrites += driver.edits - edits0
      if (!changed) sharedUnits += 1
      val result =
        if (form ne null) { val r = window.finish(unit, form, ph); window.trees.dropTransientPositions(); importNs += System.nanoTime - t2; r }
        else if (!changed) unit.body
        else { val r = flatTrees.importTree(in, 0); flatTrees.dropTransientPositions(); importNs += System.nanoTime - t2; r }
      flatUnits += 1; flatRows += in.n
      if (flatCheckOn) {
        // The tree cleanup draws the same fresh names as the flat one did, and leaves the counters where it found them.
        val flatCounters = freshCounters(unit)
        setFreshCounters(unit, counters0)
        val t4 = System.nanoTime
        val expected = newTransformer(unit).transform(unit.body)
        treeNs += System.nanoTime - t4
        val d = new NewSymbolDiff(firstId).diff(result, expected) match {
          case null if freshCounters(unit) != flatCounters => s"fresh name counters ${freshCounters(unit)} vs $flatCounters"
          case d => d
        }
        if (d != null) { mismatches += 1; reporter.error(NoPosition, s"flat cleanup mismatch in ${unit.source}: $d") }
      }
      if (result ne null) unit.body = result
    } catch {
      case u: Unsupported =>
        fallbackUnits += 1; fallbackRows += in.n; reasons(u.reason) += 1
        if (verbose) reporter.echo(s"flat cleanup fallback in ${unit.source}: ${u.reason}")
        // Names the flat attempt drew are drawn again by the tree cleanup.
        setFreshCounters(unit, counters0)
        if (window.on) {
          if (undo ne null) undo.restore()
          window.release(unit)
        }
        val t = System.nanoTime
        newTransformer(unit).transformUnit(unit)
        fallbackNs += System.nanoTime - t
    }
  }

  /** Measurement only: the flat phase's parts without its timers, fallback or check, for `FlatCleanUpBenchmark` in test/benchmarks. Make and use at the cleanup phase. */
  private[nsc] final class FlatBench {
    private[this] val mini = new CleanUpMini
    val driver: Driver = new Driver(mini)
    def miniPhase: MiniPhase = mini
    def exportTree(tree: Tree, b: FlatBuf): Unit = flatTrees.exportTree(tree, b)
    def importTree(b: FlatBuf, i: Int): Tree = flatTrees.importTree(b, i)
    def diff(a: Tree, b: Tree): String = flatTrees.diff(a, b)
    def setUnit(unit: CompilationUnit): Unit = mini.unit = unit
    def newTreeCleanup(unit: CompilationUnit): AstTransformer = newTransformer(unit)
  }
  private[nsc] def newFlatBench(): FlatBench = new FlatBench
  private val verbose = System.getProperty("scalac.flat.verbose") != null

  /**
   * A member whose hooks throw `Unsupported` takes the tree cleanup alone: it is transformed as the tree cleanup would
   * transform it in its class, and the static members that adds go to the front of the class, in the order they were
   * added. A member of a nested class, or one that adds static initialisers, sends the unit to the tree cleanup.
   */
  private object memberFallback extends Driver.Fallback {
    def member(m: Members, k: Int, store: FlatBuf, t: Throwable): Int = t match {
      case u: Unsupported =>
        import flatStats._
        val templ = mini.templates.get(m)
        // Under the window a chunk an earlier phase rebuilt is imported first.
        val orig: AnyRef = if (inWindow) window.currentTree(m.buf(k), m.start(k)) else m.buf(k).orig(m.start(k))
        if (templ == null || !templ.symbol.owner.owner.isPackageClass || !orig.isInstanceOf[Tree]) return -1
        val t0 = System.nanoTime
        if (mini.memberCounters != null) setFreshCounters(mini.unit, mini.memberCounters)
        val (t1, statics, inits) = newTransformer(mini.unit).asInstanceOf[CleanUpTransformer].transformMember(templ, orig.asInstanceOf[Tree])
        if (inits.nonEmpty) throw new Unsupported("static initialiser")
        var at = store.n
        flatTrees.exportTree(t1, store)
        m.set(k, store, at)
        var front: Int = mini.staticsAdded.getOrDefault(m, 0)
        for (st <- statics) {
          at = store.n; flatTrees.exportTree(st, store)
          m.insert(front, store, at); front += 1
        }
        mini.staticsAdded.put(m, front)
        fallbackMembers += 1; memberReasons(u.reason) += 1
        if (verbose) reporter.echo(s"flat cleanup member fallback in ${mini.unit.source}: ${u.reason}")
        memberFallbackNs += System.nanoTime - t0
        k + statics.length
      case _ => -1
    }
  }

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

  /** As `FlatTrees.diff`, but a symbol created since `firstId` matches the one at the same place in the other tree. */
  private final class NewSymbolDiff(firstId: Int) {
    private[this] val map = mutable.HashMap.empty[Symbol, Symbol]
    private def isNew(s: Symbol) = s != null && s != NoSymbol && s.id >= firstId
    def sameSym(x: Symbol, y: Symbol): Boolean = (x eq y) || isNew(x) && isNew(y) && (map.get(x) match {
      case Some(z) => z eq y
      case None =>
        map(x) = y
        x.name == y.name && x.flags == y.flags && sameSym(x.owner, y.owner) && sameType(x.info, y.info) && x.pos == y.pos
    })
    def sameType(x: Type, y: Type): Boolean = (x eq y) || x != null && y != null && ((x =:= y) || ((x, y) match {
      case (ConstantType(c), ConstantType(d)) => sameConstant(c, d)
      case _ => false
    }))
    /** A type constant may hold a method type with fresh parameters (the reflective call's `dummyMethodType`). */
    def sameConstant(c: Constant, d: Constant): Boolean = c == d || c.tag == ClazzTag && d.tag == ClazzTag && sameType(c.typeValue, d.typeValue)
    def diff(a: Tree, b: Tree): String =
      if (a eq b) null
      else if (a.getClass ne b.getClass) s"${a.shortClass} vs ${b.shortClass}: $a vs $b"
      else if (!sameSym(a.symbol, b.symbol)) s"symbol of ${a.shortClass}: ${a.symbol} vs ${b.symbol} in $a"
      else if (!sameType(a.tpe, b.tpe)) s"type of ${a.shortClass}: ${a.tpe} vs ${b.tpe} in $a"
      else if (a.pos != b.pos) s"position of ${a.shortClass}: ${a.pos} vs ${b.pos} in $a"
      else {
        val same = (a, b) match {
          case (Literal(x), Literal(y)) => sameConstant(x, y)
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

  private final class CleanUpMini extends MiniPhase {
    var unit: CompilationUnit = null
    /**
     * Classification only (`-Yflat-threads`): the scan in place decides which members need a copy, on another thread,
     * so a hook neither types a stamp nor records an entry point, and a rewrite is reported before its body runs.
     */
    var classifyOnly = false
    private def classifyGuard(): Unit = if (classifyOnly) throw FlatBuf.NEEDS_COPY
    private def guarded(cond: => Boolean): Boolean = { classifyGuard(); cond }
    onEnter(APPLY, MATCH, CLASSDEF, TEMPLATE)
    onLeave(APPLY, CLASSDEF, APPLYDYNAMIC, LITERAL, MATCH)
    // A scan in place checks an Apply on entry (`scanApply`), so that it takes no entry on the stack of open nodes.
    onScan(Array(APPLY, MATCH, CLASSDEF, TEMPLATE), Array(CLASSDEF, APPLYDYNAMIC, LITERAL, MATCH))

    private[this] val rd = currentRun.runDefinitions
    private[this] val mainClass = settings.mainClass.valueSetByUser.map(_.toString)
    private[this] val arrayModuleClass = ArrayModule.moduleClass
    private[this] val genericArrayApply = flatGenericArrayApply
    private[this] val symbolApply = flatSymbolApply

    // What `enter` decided for each open Apply: the length of the List literal to rewrite, or -1.
    private[this] var marks = new Array[Int](64)
    private[this] var depth = 0
    /** The tree cleanup's `transformListApplyLimit` outside any List literal. */
    private[this] final val initialListLimit = 8
    private[this] var listLimit = initialListLimit
    private[this] var inner = -1

    private[this] val applyName = nme.apply
    /** The names of the selected functions whose applications `leaveApply` may rewrite. */
    private[this] val rewrittenNames: Array[Name] =
      (nme.apply :: nme.Nil :: (objectMethods.keySet ++ allPrimitiveMethodsToRewrite).toList).toArray
    /** Bit `h & 63` set for the hash `h` (a name's offset in the name table) of each of `rewrittenNames`. */
    private[this] val rewrittenBloom: Long = rewrittenNames.foldLeft(0L)((m, n) => m | 1L << n.hashCode)

    /** Whether `listLiteral(stripCast(_))` may match the application at row `i`: it is an `apply`, or under a cast, a TypeApply. */
    private def mayBeListLiteral(b: FlatBuf, i: Int): Boolean = {
      val t = b.tag(i + 1)
      t == TYPEAPPLY || t == SELECT && (b.aux(i + 1) eq applyName)
    }

    /**
     * Whether a case of `leaveApply` may match the application at row `i`: each has a function that is a TypeApply or
     * a Select with one of `rewrittenNames`. Nine applications in ten fail this without running an extractor.
     */
    private def mayRewrite(b: FlatBuf, i: Int): Boolean = {
      val f = i + 1
      val t = b.tag(f)
      t == TYPEAPPLY || t == SELECT && {
        val nm = b.aux(f).asInstanceOf[Name]
        (rewrittenBloom >>> nm.hashCode & 1L) != 0 && {
          val ns = rewrittenNames; var k = 0
          while (k < ns.length && (ns(k) ne nm)) k += 1
          k < ns.length
        }
      }
    }

    private def sym(n: Node)(implicit b: FlatBuf): Symbol = b.sym(n.i).asInstanceOf[Symbol]
    /** The tree a node was exported from, before this phase changed anything in it. */
    private def origTree(n: Node)(implicit b: FlatBuf): Tree = b.orig(n.i) match {
      case t: Tree => t
      case _ => throw new Unsupported("helper needs the tree of a new node")
    }
    private def tree(n: Node)(implicit b: FlatBuf): Tree = b.orig(n.i) match {
      case t: Tree if (b.flags(n.i) & FlatBuf.DIRTY) == 0 => t
      case _ => throw new Unsupported("helper needs a tree for a rewritten node")
    }

    private def stripCast(n: Node)(implicit b: FlatBuf): Node = n match {
      case FTypeApply(sel @ FSelect(x), _) if isCastSymbol(sym(sel))                  => stripCast(x)
      case FApply(FTypeApply(sel @ FSelect(x), _), Args0()) if isCastSymbol(sym(sel)) => stripCast(x)
      case _                                                                          => n
    }

    /** The elements of `List(a, b, c)` or `Seq(a, b, c)` at `n`, as the parent whose later children they are, or -1. */
    private def listLiteral(n: Node)(implicit b: FlatBuf): Int = n match {
      case FApply(appMeth @ FSelect(_), Args1(FApply(wrap, Args1(arr)))) if sym(wrap) eq rd.wrapVarargsRefArrayMethod =>
        stripCast(arr) match {
          case av @ FArrayValue(_, _) if rd.isSeqApply(tree(appMeth)) => av.i
          case _ => -1
        }
      case _ => -1
    }

    override def startMember(): Unit = {
      depth = 0; listLimit = initialListLimit; inner = -1; plans.clear(); switchDepth = 0; memberCounters = null
      while (classDepth > 0 && !structural(classDepth - 1)) classDepth -= 1
    }

    override def enter(in: FlatBuf, i: Int): Unit = (in.tag(i): @annotation.switch) match {
      case APPLY    => if (in.frozen) scanApply(in, i) else enterApply(in, i)
      case MATCH    => enterMatch(in, i)
      case CLASSDEF =>
        if (classDepth == classes.length) { classes = java.util.Arrays.copyOf(classes, classDepth * 2); structural = java.util.Arrays.copyOf(structural, classDepth * 2) }
        classes(classDepth) = in.sym(i).asInstanceOf[Symbol]; structural(classDepth) = Driver.isStructural(in, i); classDepth += 1
      case TEMPLATE =>
        in.aux(i) match { case m: Members => templates.put(m, in.orig(i).asInstanceOf[Template]) case _ => }
      case _ =>
    }

    // The enclosing classes, innermost last, and whether each has a member table.
    private[this] var classes = new Array[Symbol](8)
    private[this] var structural = new Array[Boolean](8)
    private[this] var classDepth = 0
    private def currentClass: Symbol = classes(classDepth - 1)
    def startUnit(u: CompilationUnit): Unit = { unit = u; classDepth = 0; templates.clear(); staticsAdded.clear() }
    /** The number of static members added to the front of each member table by falling back. */
    val staticsAdded = new java.util.IdentityHashMap[Members, Integer]
    /** The template of each member table, for falling back one member at a time. */
    val templates = new java.util.IdentityHashMap[Members, Template]
    /** Fresh-name counters before the current member drew a name, or null. */
    var memberCounters: Map[String, Long] = null

    // ---- String switches ----

    /** The names and owner of a String switch's labels, drawn before the switch's cases are transformed. */
    private final class SwitchPlan(val owner: Symbol, val defaultName: TermName, val endName: TermName, val caseNames: Array[TermName])
    /** Plans by row of the member's input, for the switch at that row and the switches nested in it. */
    private[this] val plans = new java.util.HashMap[Integer, SwitchPlan]
    private[this] var switches = new Array[SwitchPlan](8)
    private[this] var switchDepth = 0

    private def isStringSwitch(b: FlatBuf, m: Int): Boolean = {
      val tp = b.tpe(m + 1).asInstanceOf[Type].widen
      if (tp == IntTpe) false
      else if (tp == StringTpe) true
      else throw new Unsupported("switch on " + tp)
    }

    /** The strings of a case's pattern, or null for a pattern that is not strings, as `StringsPattern`. */
    private def strings(b: FlatBuf, p: Int): List[String] = b.tag(p) match {
      case LITERAL => b.aux(p).asInstanceOf[Constant].value match {
        case s: String => s :: Nil
        case null      => (null: String) :: Nil
        case _         => null
      }
      case ALTERNATIVE =>
        val lb = new mutable.ListBuffer[String]; var c = p + 1; val e = p + b.size(p)
        while (c < e) { val s = strings(b, c); if (s == null) return null; lb ++= s; c += b.size(c) }
        lb.toList
      case _ => null
    }
    private def isWildcard(b: FlatBuf, p: Int): Boolean = b.tag(p) match {
      case IDENT => b.aux(p) == nme.WILDCARD
      case BIND  => isWildcard(b, p + 1)
      case _     => false
    }

    /** A String switch's cases: rows of the CaseDefs and their strings, null for the default. */
    private final class SwitchCases(b: FlatBuf, m: Int) {
      val rows = new mutable.ArrayBuffer[Int]; val strs = new mutable.ArrayBuffer[List[String]]
      var default = -1
      locally {
        var c = m + 1 + b.size(m + 1); val e = m + b.size(m)
        while (c < e) {
          val pat = c + 1; val guard = pat + b.size(pat)
          if (b.tag(guard) != EMPTY) throw new Unsupported("String switch with a guard")
          val s = strings(b, pat)
          if (s != null) { rows += c; strs += s }
          else if (isWildcard(b, pat)) { if (default < 0) default = c }
          else throw new Unsupported("String switch case")
          c += b.size(c)
        }
        if (default < 0) throw new Unsupported("String switch without a default")
      }
      def body(c: Int): Int = { val g = c + 1 + b.size(c + 1); g + b.size(g) }
      /** (hash, case, string) in the order of the switch's cases: by hash, then in source order. */
      val byHash: List[(Int, Int, String)] = {
        val all = for ((ss, k) <- strs.iterator.zipWithIndex; s <- ss.iterator) yield (s.##, k, s)
        all.toList.sortBy(_._1)
      }
    }

    private def enterMatch(in: FlatBuf, i: Int): Unit = if (isStringSwitch(in, i)) {
      if (in.frozen) throw FlatBuf.NEEDS_COPY // names are drawn once, in the copying scan
      if (!plans.containsKey(i)) planSwitch(in, i)
      if (switchDepth == switches.length) switches = java.util.Arrays.copyOf(switches, switchDepth * 2)
      switches(switchDepth) = plans.get(i); switchDepth += 1
    }

    /**
     * Draws the label names for the switch at row `m` and for the switches nested in it, in the order the tree cleanup
     * draws them: it rewrites a switch before transforming the case bodies, and reaches the bodies in the order of the
     * rewritten tree.
     */
    private def planSwitch(b: FlatBuf, m: Int): Unit = {
      val x = m + 2
      val owner = b.tag(x) match {
        case IDENT if !b.sym(x).asInstanceOf[Symbol].owner.isClass => b.sym(x).asInstanceOf[Symbol].owner
        case _ => throw new Unsupported("String switch on a tree with tag " + b.tag(x))
      }
      val cs = new SwitchCases(b, m)
      if (memberCounters == null) memberCounters = freshCounters(unit)
      val defaultName = unit.freshTermName("defaultCase")
      val endName = unit.freshTermName("matchEnd")
      val caseNames = Array.fill(cs.rows.length)(unit.freshTermName("case"))
      plans.put(m, new SwitchPlan(owner, defaultName, endName, caseNames))
      def nested(body: Int): Unit = {
        var r = body; val e = body + b.size(body)
        while (r < e) {
          if (b.tag(r) == MATCH && isStringSwitch(b, r)) { planSwitch(b, r); r += b.size(r) } else r += 1
        }
      }
      for ((_, k, _) <- cs.byHash if cs.strs(k).lengthCompare(1) == 0) nested(cs.body(cs.rows(k)))
      for (k <- cs.rows.indices if cs.strs(k).lengthCompare(1) != 0) nested(cs.body(cs.rows(k)))
      nested(cs.body(cs.default))
    }

    /** `s match { case "a" => ... }`  ~>  a switch on `s.##` with jumps to labels, as `transformStringSwitch`. */
    private def stringSwitch(o: FlatBuf, i: Int): Unit = {
      switchDepth -= 1
      val plan = switches(switchDepth)
      val sw = o.orig(i).asInstanceOf[Tree]
      val swPos = sw.pos.focus
      val restpe = o.tpe(i).asInstanceOf[Type]
      val resUnit = restpe =:= UnitTpe
      val x = o.sym(i + 2).asInstanceOf[Symbol]
      val cases0 = new SwitchCases(o, i)
      def label(name: TermName) = plan.owner.newLabel(name, swPos).setFlag(treeInfo.SYNTH_CASE_FLAGS)
      val defaultCase = label(plan.defaultName).setInfo(MethodType(Nil, restpe))
      val matchEnd = label(plan.endName)
      matchEnd.setInfo(MethodType(if (resUnit) Nil else List(matchEnd.newSyntheticValueParam(restpe)), restpe))
      val jumps = plan.caseNames.map(label(_).setInfo(MethodType(Nil, restpe)))
      val patPos = cases0.rows.map(c => o.orig(c + 1).asInstanceOf[Tree].pos)

      val s = o.detach(i)
      val cs = new SwitchCases(s, 0)
      def ref(sym: Symbol): Unit = o.leaf(IDENT, sym, sym.tpe, sym.name, null)
      def call(qual: => Unit, m: Symbol, arg: => Unit, tpe: Type): Unit = {
        o.open(APPLY, null, tpe, null, null)
        o.open(SELECT, m, m.tpe, m.name, null); qual; o.close()
        arg
        o.close()
      }
      def lit(c: Constant, tpe: Type): Unit = o.leaf(LITERAL, null, tpe, c, null)
      def constant(v: Any): Unit = { val c = Constant(v); lit(c, ConstantType(c)) }
      def goto(lab: Symbol, pos: Position): Unit = { o.open(APPLY, null, restpe, null, pos); ref(lab); o.close() }
      def gotoEnd(body: Int): Unit =
        if (resUnit) { o.open(BLOCK, null, restpe, null, null); o.copySubtree(s, body); goto(matchEnd, null); o.close() }
        else { o.open(APPLY, null, restpe, null, null); ref(matchEnd); o.copySubtree(s, body); o.close() }

      o.open(BLOCK, null, restpe, null, sw.pos)
      o.open(MATCH, null, restpe, null, null)
      // if (x eq null) 0 else x.##
      o.open(IF, null, IntTpe, null, x.pos)
      call(ref(x), Object_eq, constant(null), BooleanTpe)
      constant(0)
      call(ref(x), Object_hashCode, (), IntTpe)
      o.close()
      val groups = cs.byHash.groupBy(_._1).toList.sortBy(_._1)
      for ((hash, elems) <- groups) {
        o.open(CASEDEF, null, restpe, null, null)
        constant(hash)
        o.leaf(EMPTY, null, null, null, EmptyTree)
        for ((_, k, str) <- elems) {
          o.open(IF, null, restpe, null, patPos(k))
          if (str == null) call(constant(null), Object_eq, ref(x), BooleanTpe)
          else call(constant(str), Object_equals, ref(x), BooleanTpe)
          if (cs.strs(k).lengthCompare(1) == 0) gotoEnd(cs.body(cs.rows(k))) else goto(jumps(k), null)
        }
        goto(defaultCase, swPos)
        elems.foreach(_ => o.close())
        o.close()
      }
      o.open(CASEDEF, null, restpe, null, null)
      o.leaf(IDENT, NoSymbol, IntTpe, nme.WILDCARD, null)
      o.leaf(EMPTY, null, null, null, EmptyTree)
      goto(defaultCase, null)
      o.close()
      o.close() // MATCH
      def labelDef(lab: Symbol)(rhs: => Unit): Unit = { o.open(LABELDEF, lab, restpe, lab.name, lab.pos); rhs; o.close() }
      for (k <- cs.rows.indices if cs.strs(k).lengthCompare(1) != 0) labelDef(jumps(k))(gotoEnd(cs.body(cs.rows(k))))
      labelDef(defaultCase)(gotoEnd(cs.body(cs.default)))
      labelDef(matchEnd) {
        matchEnd.info.params match {
          case p :: Nil => ref(p); ref(p)
          case _        => lit(Constant(()), UnitTpe)
        }
      }
      o.close() // BLOCK
    }

    /**
     * The scan in place's check of the Apply at row `i`, made on entry: it decides only whether the member needs a copy,
     * and nothing below the Apply changes before its `leave`. A List literal under the limit needs one, as the outermost
     * such literal is rewritten whatever is nested in it. The first exception may differ from `leave`'s order, which
     * matters not: any exception sends the member to the copying walk or to the fallback, which decide alike.
     */
    private def scanApply(in: FlatBuf, i: Int): Unit = {
      implicit val b: FlatBuf = in
      val n = new Node(i)
      if (mayBeListLiteral(in, i) && { val av = listLiteral(stripCast(n)); av >= 0 && new Rest(av).length < initialListLimit })
        throw FlatBuf.NEEDS_COPY
      if (mayRewrite(in, i)) leaveApply(in, n)
    }

    private def enterApply(in: FlatBuf, i: Int): Unit = {
      implicit val b: FlatBuf = in
      var mark = -1
      if (i == inner) inner = -1
      else if (mayBeListLiteral(b, i)) {
        val core = stripCast(new Node(i))
        val av = listLiteral(core)
        if (av >= 0) {
          val len = new Rest(av).length
          if (len < listLimit) { mark = len; listLimit -= len; if (core.i != i) inner = core.i }
        }
      }
      if (depth == marks.length) marks = java.util.Arrays.copyOf(marks, depth * 2)
      marks(depth) = mark; depth += 1
    }

    override def leave(o: FlatBuf, i: Int): Unit = {
      implicit val b: FlatBuf = o
      val n = new Node(i)
      (o.tag(i): @annotation.switch) match {
        case APPLY =>
          depth -= 1
          val mark = marks(depth)
          if (mark >= 0) { listLimit += mark; consList(o, n) } else if (mayRewrite(o, i)) leaveApply(o, n)
        case CLASSDEF =>
          classDepth -= 1
          if (!classifyOnly && genBCode.codeGen.CodeGenImpl.isJavaEntryPoint(sym(n), unit, mainClass)) entryPoints += sym(n)
        case APPLYDYNAMIC =>
          if (sym(n).owner.isRefinementClass) throw new Unsupported("reflective call")
        case LITERAL =>
          val c = o.aux(i).asInstanceOf[Constant]
          if (c.tag == ClazzTag && isPrimitiveValueClass(c.typeValue.typeSymbol)) classOfPrimitive(o, i, c.typeValue.typeSymbol)
        case MATCH =>
          if (isStringSwitch(o, i)) stringSwitch(o, i)
        case _ =>
      }
    }

    private def leaveApply(o: FlatBuf, tree0: Node)(implicit b: FlatBuf): Unit = tree0 match {
      // scala.Nil  ~>  a direct reference to the Nil module
      case FApply(sel @ FSelect(qual), Args0()) if (sel.name eq nme.Nil) && (qual.symbol eq ScalaPackageObject) =>
        classifyGuard()
        val pos = tree(tree0).pos
        o.detach(tree0.i)
        o.leaf(FRESH, NilModule, null, nilRef, pos)

      // Drop the TypeApply that erasure left around `synchronized`
      case FApply(FTypeApply(sync, _), args) if sync.symbol eq Object_synchronized =>
        classifyGuard()
        val base = tree0.i; val as = args.start - base; val ae = args.end - base; val f = sync.i - base
        val s = o.detach(base)
        o.reopen(s, 0); o.copySubtree(s, f); o.copy(s, as, ae); o.close()

      // Array(e0, wrapXArray(ArrayValue(e1, ...)))  ~>  ArrayValue(e0, e1, ...)
      case FApply(appMeth @ FSelect(q), Args2(elem0, FApply(wrap, Args1(rest @ FArrayValue(elemtpt, elems)))))
      if (sym(appMeth).owner eq arrayModuleClass) && {
        val tp = elemtpt.tpe.asInstanceOf[Type]
        // A member lookup (`wrapVarargsArrayMethod`) and an array type (`ArrayModule_apply`): not on another thread.
        guarded(sym(wrap) eq wrapVarargsArrayMethod(tp)) && (sym(appMeth) eq ArrayModule_apply(tp)) && treeInfo.isQualifierSafeToElide(tree(q))
      } =>
        classifyGuard()
        val base = tree0.i; val r = rest.i - base; val e0 = elem0.i - base; val es = elems.start - base; val ee = elems.end - base
        val s = o.detach(base)
        o.reopen(s, r); o.copySubtree(s, r + 1); o.copySubtree(s, e0); o.copy(s, es, ee); o.close()

      // Seq()  ~>  Nil
      // The tree cleanup positions an enclosing rewrite before this one, so the Nil keeps no position of its own.
      case FApply(fun @ FSelect(_), Args1(nil)) if rd.isNil(sym(nil)) && rd.isSeqApply(tree(fun)) =>
        classifyGuard()
        val pos = origTree(tree0).pos
        o.detach(tree0.i)
        o.leaf(FRESH, NilModule, null, nilRef, new TransientPos(pos))

      // Array.apply[T](wrapRefArray(xs), <materialized class tag>)  ~>  xs
      case FApply(appMeth @ FSelect(q), Args2(FApply(wrap, Args1(arg)), evidence))
      if (sym(appMeth) eq genericArrayApply) && treeInfo.isQualifierSafeToElide(tree(q)) &&
        ((sym(wrap) eq rd.wrapVarargsRefArrayMethod) || (sym(wrap) eq rd.genericWrapVarargsRefArrayMethod)) && (stripCast(arg) match {
          case FArrayValue(elemtpt, _) => val ts = elemtpt.tpe.asInstanceOf[Type].typeSymbol; !ts.isBottomClass && !ts.isPrimitiveValueClass
          case _ => false
        }) =>
        classifyGuard()
        val materialized = origTree(evidence).attachments.get[analyzer.MacroExpansionAttachment] match {
          case Some(att) => att.expandee.symbol.name == nme.materializeClassTag && origTree(tree0).isInstanceOf[ApplyToImplicitArgs]
          case _ => false
        }
        if (!materialized) throw new Unsupported("generic Array.apply with a class tag")
        val a = arg.i - tree0.i
        val s = o.detach(tree0.i)
        o.copySubtree(s, a)

      // Array.apply[T](wrapIntArray(ArrayValue(...)), _)  ~>  ArrayValue(...)
      case FApply(appMeth @ FSelect(q), Args2(FApply(wrap, Args1(arg)), _))
      if (sym(appMeth) eq genericArrayApply) && treeInfo.isQualifierSafeToElide(tree(q)) &&
        rd.primitiveWrapArrayMethod.contains(sym(wrap)) && stripCast(arg).tag == ARRAYVALUE =>
        classifyGuard()
        val av = stripCast(arg); val elemtpt = av.first
        val tp = origTree(elemtpt).tpe; val pos = origTree(elemtpt).pos
        val base = tree0.i; val es = new Rest(av.i).start - base; val ee = av.end - base
        val s = o.detach(base)
        o.open(ARRAYVALUE, null, arrayType(tp), null, pos); o.leaf(TYPETREE, null, tp, null, null); o.copy(s, es, ee); o.close()

      // Array.apply(elem, Nil)  ~>  ArrayValue(elem)
      case FApply(appMeth @ FSelect(q), Args2(elem, nil))
      if (sym(nil) eq NilModule) && (sym(appMeth).owner eq arrayModuleClass) && (nil.tag == IDENT || nil.tag == SELECT) && {
        val tp = origTree(elem).tpe
        guarded(sym(appMeth) eq ArrayModule_apply(tp.widen)) && treeInfo.isExprSafeToInline(tree(nil)) && treeInfo.isQualifierSafeToElide(tree(q))
      } =>
        classifyGuard()
        val tp = origTree(elem).tpe; val pos = origTree(elem).pos
        val e = elem.i - tree0.i
        val s = o.detach(tree0.i)
        o.open(ARRAYVALUE, null, arrayType(tp), null, pos); o.leaf(TYPETREE, null, tp, null, null); o.copySubtree(s, e); o.close()

      // Predef.double2Double(x).isNaN()  ~>  java.lang.Double.isNaN(x);  Predef.int2Integer(x).longValue()  ~>  x.toLong()
      case FApply(sel @ FSelect(FApply(boxing @ FSelect(qual), Args1(arg))), Args0())
      if rd.PreDef_primitives2Primitives.contains(sym(boxing)) && allPrimitiveMethodsToRewrite.contains(sel.name.asInstanceOf[Name]) &&
        treeInfo.isExprSafeToInline(tree(qual)) =>
        classifyGuard()
        val name = sel.name.asInstanceOf[Name]
        if (doubleAndFloatRedirectMethods.contains(name)) {
          val cls = if (sym(boxing) eq rd.Predef_double2Double) BoxedDoubleClass else BoxedFloatClass
          staticCall(o, tree0, arg, cls.companionModule.info.decl(doubleAndFloatRedirectMethods(name)))
        } else {
          val tp = origTree(arg).tpe.widen
          val conv = javaNumberConversions(name)
          val stamp = conversions.getOrElseUpdate((tp.typeSymbol, conv), typer.typed(Apply(Select(dummy(tp), conv), Nil)).asInstanceOf[Apply])
          val pos = origTree(tree0).pos
          val a = arg.i - tree0.i
          val s = o.detach(tree0.i)
          o.open(APPLY, null, stamp.tpe, null, pos)
          o.open(SELECT, stamp.fun.symbol, stamp.fun.tpe, conv, null); o.copySubtree(s, a); o.close()
          o.close()
        }

      // scala.Int.box(x).hashCode()  ~>  java.lang.Integer.hashCode(x)
      case FApply(sel @ FSelect(FApply(box @ FSelect(boxer), Args1(arg))), Args0())
      if objectMethods.contains(sel.name.asInstanceOf[Name]) && rd.isBox(sym(box)) && treeInfo.isExprSafeToInline(tree(boxer)) =>
        classifyGuard()
        val target = boxedClass(sym(boxer).companion)
        staticCall(o, tree0, arg, target.companionModule.info.decl(sel.name.asInstanceOf[Name]))

      // Symbol("a")  ~>  an invokedynamic call site for the symbol
      case FApply(fun @ FSelect(qual), Args1(arg))
      if (sym(fun) eq symbolApply) && arg.tag == LITERAL && arg.name.asInstanceOf[Constant].value.isInstanceOf[String] &&
        !currentClass.isTrait && treeInfo.isQualifierSafeToElide(tree(qual)) =>
        classifyGuard()
        val funPos = origTree(fun).pos; val orig = origTree(tree0)
        val a = arg.i - tree0.i
        val s = o.detach(tree0.i)
        o.open(APPLYDYNAMIC, null, null, null, new AttrsOf(orig))
        o.leaf(IDENT, SymbolLiteral_dummy, SymbolLiteral_dummy.info, SymbolLiteral_dummy.name, funPos)
        o.leaf(LITERAL, null, null, Constant(SymbolLiteral_bootstrap), null)
        o.copySubtree(s, a)
        o.close()
      case _ =>
    }

    /** Replaces the application at `tree0` by a call of the static `method` on `arg`, a child of it. */
    private def staticCall(o: FlatBuf, tree0: Node, arg: Node, method: Symbol)(implicit b: FlatBuf): Unit = {
      // `method` may be overloaded (`Integer.toString`), so the stamp is typed against the argument's type.
      val tp = origTree(arg).tpe.widen
      val stamp = staticCalls.getOrElseUpdate((method, tp.typeSymbol), typer.typed(gen.mkMethodCall(method, List(dummy(tp)))).asInstanceOf[Apply])
      val pos = origTree(tree0).pos
      val a = arg.i - tree0.i
      val s = o.detach(tree0.i)
      o.open(APPLY, null, stamp.tpe, null, pos); o.leaf(FRESH, null, null, stamp.fun, null); o.copySubtree(s, a); o.close()
    }

    /** `classOf[Int]`  ~>  `java.lang.Integer.TYPE` */
    private def classOfPrimitive(o: FlatBuf, i: Int, cls: Symbol): Unit = {
      classifyGuard()
      val stamp = classOfs.getOrElseUpdate(cls, typer.typed(
        if (cls == UnitClass) gen.mkAttributedRef(BoxedUnit_TYPE) else Select(gen.mkAttributedRef(boxedModule(cls)), nme.TYPE_)))
      val pos = origTree(new Node(i))(o).pos
      o.detach(i)
      o.leaf(FRESH, null, null, stamp, pos)
    }

    // List(a, b, c)  ~>  new ::(a, new ::(b, new ::(c, Nil)))
    private def consList(o: FlatBuf, tree0: Node)(implicit b: FlatBuf): Unit = {
      val base = tree0.i
      val elems = new Rest(listLiteral(stripCast(tree0)))
      val pos = tree(tree0).pos
      val end = elems.end - base
      var c = elems.start - base
      val s = o.detach(base)
      val sel = consNew.fun.asInstanceOf[Select]; val nw = sel.qualifier.asInstanceOf[New]
      var opened = 0
      while (c < end) {
        o.open(APPLY, null, consNew.tpe, null, if (opened == 0) pos else null)
        o.open(SELECT, sel.symbol, sel.tpe, sel.name, null)
        o.open(NEW, null, nw.tpe, null, null)
        o.leaf(TYPETREE, null, nw.tpt.tpe, null, null)
        o.close(); o.close()
        o.copySubtree(s, c)
        c += s.size(c); opened += 1
      }
      o.leaf(FRESH, NilModule, null, nilRef, if (opened == 0) pos else null)
      while (opened > 0) { o.close(); opened -= 1 }
    }
  }
}
