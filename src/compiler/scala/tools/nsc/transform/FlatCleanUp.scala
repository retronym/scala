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
    def dummy(tp: Type) = gen.mkAttributedIdent(rootMirror.RootClass.newValue(TermName("flat$")).setInfo(tp))
    typer.typed(New(ConsClass, dummy(ObjectTpe), dummy(NilModule.moduleClass.tpe))).asInstanceOf[Apply]
  }

  class FlatPhase(prev: scala.tools.nsc.Phase) extends Phase(prev) {
    override def apply(unit: CompilationUnit): Unit = {
      val t0 = System.nanoTime
      if (settings.YflatCleanup.value) flatApply(unit) else newTransformer(unit).transformUnit(unit)
      flatStats.phaseNs += System.nanoTime - t0
    }
    override def run(): Unit = {
      if (settings.YflatCleanup.value) { mini = new CleanUpMini; driver = new Driver(mini) }
      super.run()
      import flatStats._
      mini = null; driver = null
      def ms(ns: Long) = f"${ns / 1e6}%.1f ms"
      reporter.echo(s"cleanup phase ${ms(phaseNs)}")
      if (settings.YflatCleanup.value) reporter.echo(s"flat cleanup: $flatUnits units ($flatRows rows, $rewrites rewrites, $sharedUnits units unchanged) flat, $fallbackUnits units ($fallbackRows rows) fell back; " +
        s"export ${ms(exportNs)}, scan in place ${ms(scanNs)}, copying scan of $copiedMembers members ($copiedRows rows) ${ms(copyNs)}, import ${ms(importNs)}, tree cleanup of fallback units ${ms(fallbackNs)}" +
        (if (settings.YflatCheck.value) s"; tree cleanup of the flat units ${ms(treeNs)}; $mismatches mismatches" else ""))
      reasons.toList.sortBy(-_._2).foreach { case (r, n) => reporter.echo(s"  fallback: $n x $r") }
    }
  }

  private def flatApply(unit: CompilationUnit): Unit = {
    import flatStats._
    in.n = 0; store.n = 0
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
      if (settings.YflatCheck.value) {
        val t4 = System.nanoTime
        val expected = newTransformer(unit).transform(unit.body)
        treeNs += System.nanoTime - t4
        val d = flatTrees.diff(result, expected)
        if (d != null) { mismatches += 1; reporter.echo(s"flat cleanup mismatch in ${unit.source}: $d") }
      }
      unit.body = result
    } catch {
      case u: Unsupported =>
        fallbackUnits += 1; fallbackRows += in.n; reasons(u.reason) += 1
        val t = System.nanoTime
        newTransformer(unit).transformUnit(unit)
        fallbackNs += System.nanoTime - t
    }
  }

  /** Measurement only: the flat phase's parts without its timers, fallback or check, for `FlatCleanUpBenchmark` in test/benchmarks. Make and use at the cleanup phase. */
  private[nsc] final class FlatBench {
    private[this] val mini = new CleanUpMini
    val driver: Driver = new Driver(mini)
    def exportTree(tree: Tree, b: FlatBuf): Unit = flatTrees.exportTree(tree, b)
    def importTree(b: FlatBuf, i: Int): Tree = flatTrees.importTree(b, i)
    def diff(a: Tree, b: Tree): String = flatTrees.diff(a, b)
    def setUnit(unit: CompilationUnit): Unit = mini.unit = unit
    def newTreeCleanup(unit: CompilationUnit): AstTransformer = newTransformer(unit)
  }
  private[nsc] def newFlatBench(): FlatBench = new FlatBench

  private final class CleanUpMini extends MiniPhase {
    var unit: CompilationUnit = null
    onEnter(APPLY)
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

    override def startMember(): Unit = { depth = 0; listLimit = 8; inner = -1 }

    override def enter(in: FlatBuf, i: Int): Unit = {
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
          if (c.tag == ClazzTag && isPrimitiveValueClass(c.typeValue.typeSymbol)) throw new Unsupported("classOf a primitive")
        case MATCH =>
          if (n.first.tpe.asInstanceOf[Type].widen != IntTpe) throw new Unsupported("switch on a String")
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

      // The cases below need new symbols or scalac's tree helpers: the unit takes the tree cleanup.
      case FApply(fun @ FSelect(_), _) if sym(fun) eq genericArrayApply =>
        throw new Unsupported("generic Array.apply")
      case FApply(fun @ FSelect(_), Args2(_, nil)) if (sym(nil) eq NilModule) && (sym(fun).owner eq arrayModuleClass) =>
        throw new Unsupported("Array(elem, Nil)")
      case FApply(sel @ FSelect(FApply(box @ FSelect(_), _)), Args0())
      if rd.PreDef_primitives2Primitives.contains(sym(box)) || ((sel.name == nme.hashCode_ || sel.name == nme.toString_) && rd.isBox(sym(box))) =>
        throw new Unsupported("method on a boxed primitive")
      case FApply(fun, _) if sym(fun) eq symbolApply =>
        throw new Unsupported("Symbol literal")
      case _ =>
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
