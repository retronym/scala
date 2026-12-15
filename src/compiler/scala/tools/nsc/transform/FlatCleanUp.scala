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

  private[this] val in = new FlatBuf(1 << 14)
  /** Chunks of the members a hook rewrote, for the current unit. */
  private[this] val store = new FlatBuf(1 << 12)
  private[this] var mini: CleanUpMini = null
  private[this] var driver: Driver = null

  private object flatStats {
    var flatUnits, sharedUnits, fallbackUnits, mismatches, rewrites, copiedMembers = 0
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
  protected def flatCleanupOn: Boolean = settings.YflatCleanup.value || java.lang.Boolean.getBoolean("scalac.flat.cleanup")
  protected def flatCheckOn: Boolean = settings.YflatCheck.value || java.lang.Boolean.getBoolean("scalac.flat.check")
  /** With a system property, statistics go to the file it names rather than the console, so test output is unchanged. */
  private val statsFile = System.getProperty("scalac.flat.log")

  // Typed once per run and stamped out: calls of a static method, primitive conversions, classOf a primitive.
  private def dummy(tp: Type) = gen.mkAttributedIdent(rootMirror.RootClass.newValue(TermName("flat$")).setInfo(tp))
  private lazy val staticCalls = perRunCaches.newMap[(Symbol, Symbol), Apply]()
  private lazy val conversions = perRunCaches.newMap[(Symbol, Name), Apply]()
  private lazy val classOfs = perRunCaches.newMap[Symbol, Tree]()

  class FlatPhase(prev: scala.tools.nsc.Phase) extends Phase(prev) {
    override def apply(unit: CompilationUnit): Unit = {
      val t0 = System.nanoTime
      if (flatCleanupOn) flatApply(unit) else newTransformer(unit).transformUnit(unit)
      flatStats.phaseNs += System.nanoTime - t0
    }
    override def run(): Unit = {
      if (flatCleanupOn) { mini = new CleanUpMini; driver = new Driver(mini) }
      super.run()
      import flatStats._
      mini = null; driver = null
      def ms(ns: Long) = f"${ns / 1e6}%.1f ms"
      val lines = new mutable.ListBuffer[String]
      lines += s"cleanup phase ${ms(phaseNs)}"
      if (flatCleanupOn) lines += s"flat cleanup: $flatUnits units ($flatRows rows, $rewrites rewrites, $sharedUnits units unchanged) flat, $fallbackUnits units ($fallbackRows rows) fell back; " +
        s"export ${ms(exportNs)}, scan in place ${ms(scanNs)}, copying scan of $copiedMembers members ($copiedRows rows) ${ms(copyNs)}, import ${ms(importNs)}, tree cleanup of fallback units ${ms(fallbackNs)}" +
        (if (flatCheckOn) s"; tree cleanup of the flat units ${ms(treeNs)}; $mismatches mismatches" else "")
      reasons.toList.sortBy(-_._2).foreach { case (r, n) => lines += s"  fallback: $n x $r" }
      if (statsFile == null) lines.foreach(reporter.echo(_))
      else {
        val w = new java.io.FileWriter(statsFile, true)
        try lines.foreach(l => w.write(s"${currentRun.units.map(_.source.path).take(1).mkString} | $l\n")) finally w.close()
      }
    }
  }

  private def flatApply(unit: CompilationUnit): Unit = {
    import flatStats._
    in.n = 0; store.n = 0
    val counters0 = freshCounters(unit)
    val firstId = global.getCurrentSymbolIdCount + 1
    val t0 = System.nanoTime
    try {
      flatTrees.exportTree(unit.body, in)
      if (!Driver.isStructural(in, 0)) throw new Unsupported("unit is not a package")
      val t1 = System.nanoTime
      exportNs += t1 - t0
      // Members are scanned in place; only a member in which a hook replaces a node is copied.
      mini.unit = unit
      val redoNs0 = driver.redoNs; val redoneRows0 = driver.redoneRows; val redone0 = driver.redoneMembers; val edits0 = driver.edits
      val changed = driver.scanUnit(in, 0, store)
      val t2 = System.nanoTime
      val redoNs = driver.redoNs - redoNs0
      scanNs += (t2 - t1) - redoNs; copyNs += redoNs
      copiedRows += driver.redoneRows - redoneRows0; copiedMembers += driver.redoneMembers - redone0; rewrites += driver.edits - edits0
      val result =
        if (!changed) { sharedUnits += 1; unit.body }
        else { val r = flatTrees.importTree(in, 0); importNs += System.nanoTime - t2; r }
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
      unit.body = result
    } catch {
      case u: Unsupported =>
        fallbackUnits += 1; fallbackRows += in.n; reasons(u.reason) += 1
        if (verbose) reporter.echo(s"flat cleanup fallback in ${unit.source}: ${u.reason}")
        // Names the flat attempt drew are drawn again by the tree cleanup.
        setFreshCounters(unit, counters0)
        val t = System.nanoTime
        newTransformer(unit).transformUnit(unit)
        fallbackNs += System.nanoTime - t
    }
  }

  private val verbose = System.getProperty("scalac.flat.verbose") != null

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
    def sameType(x: Type, y: Type): Boolean = (x eq y) || x != null && y != null && (x =:= y)
    def diff(a: Tree, b: Tree): String =
      if (a eq b) null
      else if (a.getClass ne b.getClass) s"${a.shortClass} vs ${b.shortClass}: $a vs $b"
      else if (!sameSym(a.symbol, b.symbol)) s"symbol of ${a.shortClass}: ${a.symbol} vs ${b.symbol} in $a"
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

  private final class CleanUpMini extends MiniPhase {
    var unit: CompilationUnit = null
    onEnter(APPLY, MATCH)
    onLeave(APPLY, CLASSDEF, APPLYDYNAMIC, LITERAL, MATCH)

    private[this] val rd = currentRun.runDefinitions
    private[this] val mainClass = settings.mainClass.valueSetByUser.map(_.toString)
    private[this] val arrayModuleClass = ArrayModule.moduleClass
    private[this] val genericArrayApply = flatGenericArrayApply
    private[this] val symbolApply = flatSymbolApply

    // What `enter` decided for each open Apply: the length of the List literal to rewrite, or -1.
    private[this] var marks = new Array[Int](64)
    private[this] var depth = 0
    private[this] var listLimit = 8
    private[this] var inner = -1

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

    override def startMember(): Unit = { depth = 0; listLimit = 8; inner = -1; plans.clear(); switchDepth = 0 }

    override def enter(in: FlatBuf, i: Int): Unit =
      if (in.tag(i) == MATCH) enterMatch(in, i) else enterApply(in, i)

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

    private def enterApply(in: FlatBuf, i: Int): Unit = {
      implicit val b: FlatBuf = in
      var mark = -1
      if (i == inner) inner = -1
      else {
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
          if (mark >= 0) { listLimit += mark; consList(o, n) } else leaveApply(o, n)
        case CLASSDEF =>
          if (genBCode.codeGen.CodeGenImpl.isJavaEntryPoint(sym(n), unit, mainClass)) entryPoints += sym(n)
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
        val pos = tree(tree0).pos
        o.detach(tree0.i)
        o.leaf(FRESH, NilModule, null, nilRef, pos)

      // Drop the TypeApply that erasure left around `synchronized`
      case FApply(FTypeApply(sync, _), args) if sync.symbol eq Object_synchronized =>
        val base = tree0.i; val as = args.start - base; val ae = args.end - base; val f = sync.i - base
        val s = o.detach(base)
        o.reopen(s, 0); o.copySubtree(s, f); o.copy(s, as, ae); o.close()

      // Array(e0, wrapXArray(ArrayValue(e1, ...)))  ~>  ArrayValue(e0, e1, ...)
      case FApply(appMeth @ FSelect(q), Args2(elem0, FApply(wrap, Args1(rest @ FArrayValue(elemtpt, elems)))))
      if (sym(appMeth).owner eq arrayModuleClass) && {
        val tp = elemtpt.tpe.asInstanceOf[Type]
        (sym(wrap) eq wrapVarargsArrayMethod(tp)) && (sym(appMeth) eq ArrayModule_apply(tp)) && treeInfo.isQualifierSafeToElide(tree(q))
      } =>
        val base = tree0.i; val r = rest.i - base; val e0 = elem0.i - base; val es = elems.start - base; val ee = elems.end - base
        val s = o.detach(base)
        o.reopen(s, r); o.copySubtree(s, r + 1); o.copySubtree(s, e0); o.copy(s, es, ee); o.close()

      // Seq()  ~>  Nil
      case FApply(fun @ FSelect(_), Args1(nil)) if rd.isNil(sym(nil)) && rd.isSeqApply(tree(fun)) =>
        o.detach(tree0.i)
        o.leaf(FRESH, NilModule, null, nilRef, null)

      // Array.apply[T](wrapRefArray(xs), <materialized class tag>)  ~>  xs
      case FApply(appMeth @ FSelect(q), Args2(FApply(wrap, Args1(arg)), evidence))
      if (sym(appMeth) eq genericArrayApply) && treeInfo.isQualifierSafeToElide(tree(q)) &&
        ((sym(wrap) eq rd.wrapVarargsRefArrayMethod) || (sym(wrap) eq rd.genericWrapVarargsRefArrayMethod)) && (stripCast(arg) match {
          case FArrayValue(elemtpt, _) => val ts = elemtpt.tpe.asInstanceOf[Type].typeSymbol; !ts.isBottomClass && !ts.isPrimitiveValueClass
          case _ => false
        }) =>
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
        val av = stripCast(arg); val elemtpt = av.first
        val tp = origTree(elemtpt).tpe; val pos = origTree(elemtpt).pos
        val base = tree0.i; val es = new Rest(av.i).start - base; val ee = av.end - base
        val s = o.detach(base)
        o.open(ARRAYVALUE, null, arrayType(tp), null, pos); o.leaf(TYPETREE, null, tp, null, null); o.copy(s, es, ee); o.close()

      // Array.apply(elem, Nil)  ~>  ArrayValue(elem)
      case FApply(appMeth @ FSelect(q), Args2(elem, nil))
      if (sym(nil) eq NilModule) && (sym(appMeth).owner eq arrayModuleClass) && (nil.tag == IDENT || nil.tag == SELECT) && {
        val tp = origTree(elem).tpe
        (sym(appMeth) eq ArrayModule_apply(tp.widen)) && treeInfo.isExprSafeToInline(tree(nil)) && treeInfo.isQualifierSafeToElide(tree(q))
      } =>
        val tp = origTree(elem).tpe; val pos = origTree(elem).pos
        val e = elem.i - tree0.i
        val s = o.detach(tree0.i)
        o.open(ARRAYVALUE, null, arrayType(tp), null, pos); o.leaf(TYPETREE, null, tp, null, null); o.copySubtree(s, e); o.close()

      // Predef.double2Double(x).isNaN()  ~>  java.lang.Double.isNaN(x);  Predef.int2Integer(x).longValue()  ~>  x.toLong()
      case FApply(sel @ FSelect(FApply(boxing @ FSelect(qual), Args1(arg))), Args0())
      if rd.PreDef_primitives2Primitives.contains(sym(boxing)) && allPrimitiveMethodsToRewrite.contains(sel.name.asInstanceOf[Name]) &&
        treeInfo.isExprSafeToInline(tree(qual)) =>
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
        val target = boxedClass(sym(boxer).companion)
        staticCall(o, tree0, arg, target.companionModule.info.decl(sel.name.asInstanceOf[Name]))

      // The case below needs a new member: the unit takes the tree cleanup.
      case FApply(fun, _) if sym(fun) eq symbolApply =>
        throw new Unsupported("Symbol literal")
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
