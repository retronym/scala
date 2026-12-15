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
import symtab.Flags._

/**
 * Measurement only: mixin's tree stage as edits of flat member tables (`-Yflat-mixin`). The member stage stays on
 * symbols, and the new definitions are built by the tree phase's own code; each becomes a new chunk of its class's
 * table. A unit whose classes may refer to a field of a trait (early definitions, local traits) takes the tree phase.
 */
trait FlatMixin { self: Mixin =>
  import global._

  private object flatTrees extends FlatTrees { val global: self.global.type = self.global }

  private[this] val ownIn = new FlatBuf(1 << 14)
  /** The unit's rows, and where new chunks go: the same buffer, or under `-Yflat-window` the kept form's export and store. */
  private[this] var in, out = ownIn
  /** Under `-Yflat-window`: the unit's tables and the rows written in place, to undo the edits if the unit falls back. */
  private[this] var undo: global.flatWindow.Snapshot = null
  private[this] lazy val window: global.flatWindow.type = global.flatWindow

  private object flatStats {
    var flatUnits, fallbackUnits, mismatches, classes = 0
    var inserted, removed, replaced, lazyRedone, parentsSet, entriesRead = 0
    var forwardersAsRows = 0
    val forwardersBuilt = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
    var flatRows, fallbackRows, newRows = 0L
    var exportNs, memberStageNs, buildNs, editNs, importNs, treeNs, fallbackNs, phaseNs = 0L
    val reasons = mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
  }

  /** Measurement only: `scalac.flat.mixin.builtForwarders` builds every forwarder as the tree phase does. */
  private[this] val builtForwarders = java.lang.Boolean.getBoolean("scalac.flat.mixin.builtForwarders")

  /** Row starts of the forwarders of the class at hand written as rows, in the order `templateEdits` asked for them. */
  private[this] var made = new Array[Int](64)
  private[this] var madeCount = 0

  /**
   * The forwarder `sym` of `clazz` as rows in `out`, as the tree phase's `addDefDef` builds and types it:
   * `def f(x1, .., xn): R = super[T].f(x1, .., xn)` with the `Super` typed as the alias's owner. Returns a placeholder
   * for `templateEdits` to hold its place among the new definitions, or null to have the tree built.
   */
  private def forwarderRows(clazz: Symbol)(sym: Symbol): Tree = {
    import flatStats._
    def built(why: String): Tree = { forwardersBuilt(why) += 1; null }
    val alias = sym.alias
    if (alias.isStable) return built("stable alias")
    val paramss = sym.paramss
    if (paramss.isEmpty || !paramss.tail.isEmpty) return built("not one parameter list")
    val params = paramss.head
    val mods = Modifiers(sym.flags)
    if (sym.typeParams.nonEmpty) return built("type parameters")
    // After erasure `asSeenFrom` from a class other than `Array` is the identity, so a member type is the member's type.
    assert(phase.erasedTypes, phase)
    val resTpe = sym.tpeHK.finalResultType
    val superTpe = alias.owner.tpe
    val selTpe = alias.tpeHK
    val appTpe = selTpe match {
      case mt: MethodType if sameLength(mt.params, params) => mt.resultType
      case _ => return built("alias is not a method of that arity")
    }
    val o = out
    val at = o.n
    val pos = if (sym.pos == NoPosition) clazz.pos else sym.pos
    o.open(Tags.DEFDEF, sym, NoType, sym.name, new NewDef(mods, pos))
    o.leaf(Tags.TYPETREE, resTpe.typeSymbol, resTpe, null, sym.pos.focus)
    var ps = params
    while (!ps.isEmpty) {
      val p = ps.head
      val ptpe = p.tpe.finalResultType
      o.open(Tags.VALDEF, p, NoType, p.name, new NewDef(Modifiers(p.flags), p.pos))
      o.leaf(Tags.TYPETREE, ptpe.typeSymbol, ptpe, null, p.pos.focus)
      o.leaf(Tags.EMPTY, null, null, null, EmptyTree)
      o.close()
      ps = ps.tail
    }
    o.open(Tags.APPLY, alias, appTpe, null, null)
    o.open(Tags.SELECT, alias, selTpe, alias.name, null)
    o.open(Tags.SUPER, clazz, superTpe, null, null)
    o.leaf(Tags.THIS, clazz, clazz.thisType.underlying, clazz.name, null)
    o.close(); o.close()
    ps = params
    while (!ps.isEmpty) { val p = ps.head; o.leaf(Tags.IDENT, p, p.tpeHK, p.name, null); ps = ps.tail }
    o.close()
    o.close()
    if (madeCount == made.length) made = java.util.Arrays.copyOf(made, madeCount * 2)
    made(madeCount) = at; madeCount += 1
    forwardersAsRows += 1
    Ident(sym.name) setSymbol sym
  }

  /** Per run: whether a trait declares a parameter accessor or an early definition, which the tree phase rewrites references to. */
  private[this] val traitHasFieldLike = perRunCaches.newMap[Symbol, Boolean]()

  class FlatPhase(prev: scala.tools.nsc.Phase) extends Phase(prev) with FusedPhase {
    override def apply(unit: CompilationUnit): Unit = {
      val t0 = System.nanoTime
      flatApply(unit, this)
      flatStats.phaseNs += System.nanoTime - t0
    }
    override def run(): Unit = window.runPhase(this)(super.run())
    def begin(): Unit = ()
    def end(): Unit = {
      import flatStats._
      def ms(ns: Long) = f"${ns / 1e6}%.1f ms"
      val lines = mutable.ListBuffer(s"mixin phase ${ms(phaseNs)}")
      lines += (s"flat mixin: $flatUnits units ($flatRows rows, $classes classes) flat, $fallbackUnits units ($fallbackRows rows) fell back; " +
        s"$inserted definitions inserted ($newRows rows), $replaced replaced ($lazyRedone $$lzycompute), $removed removed, $parentsSet parent rows set, $entriesRead table entries read; " +
        s"export ${ms(exportNs)}, member stage ${ms(memberStageNs)}, definitions built ${ms(buildNs)}, table edits and chunk export ${ms(editNs)}, import ${ms(importNs)}, tree mixin of fallback units ${ms(fallbackNs)}" +
        (if (window.checkOn) s"; tree mixin of the flat units ${ms(treeNs)}; $mismatches mismatches" else ""))
      reasons.toList.sortBy(-_._2).foreach { case (r, n) => lines += s"  fallback: $n x $r" }
      lines += s"mixin new definitions: $forwardersAsRows forwarders written as rows, ${forwardersBuilt.values.sum} forwarders built" +
        forwardersBuilt.map { case (r, n) => s" ($n $r)" }.mkString
      locally { import mixinStats._; lines += s"mixin member stage: $genericClones forwarders from generic traits ($erasedInfos interface infos erased, $sameInfo with the trait's info), $unshadowed unshadowed, $fullChecks full checks, $competingSkipped competing checks skipped" }
      window.log(lines.toList)
    }
  }

  private def flatApply(unit: CompilationUnit, ph: scala.tools.nsc.Phase): Unit = {
    import flatStats._
    val t0 = System.nanoTime
    var form: UnitForm = null
    undo = null
    try {
      if (window.on) {
        form = window.formOf(unit); in = form.buf; out = form.store
        if (form.classesInMembers > 0) throw new Unsupported("class inside a member body")
      } else {
        in = ownIn; out = ownIn
        in.n = 0
        flatTrees.exportTree(unit.body, in)
        if (Members.of(in, 0) == null || in.tag(0) != Tags.PACKAGEDEF) throw new Unsupported("unit is not a package")
        if (flatTrees.classesInMembers > 0) throw new Unsupported("class inside a member body")
      }
      exportNs += System.nanoTime - t0
      val exportedRows = in.n; val exported = out.n
      val classRows = mutable.ArrayBuffer.empty[(Members, Int)]
      collectClasses(in, 0, classRows)
      window.census.measure("mixin: class guards")(classRows.foreach { case (pkg, k) => guard(pkg.buf(k), pkg.start(k)) })
      if (form ne null) undo = new window.Snapshot(form)
      val tr = new MixinTransformer(unit)
      window.census.measure("mixin: classes (member stage, definitions, edits)")(classRows.foreach { case (pkg, k) => flatClass(tr, pkg.buf(k), pkg.start(k)) })
      classes += classRows.length
      val t2 = System.nanoTime
      val result = if (form ne null) window.finish(unit, form, ph) else flatTrees.importTree(in, 0)
      importNs += System.nanoTime - t2
      flatUnits += 1; flatRows += exportedRows; newRows += out.n - exported
      if (window.checkOn) {
        val t4 = System.nanoTime
        val expected = newTransformer(unit).transform(unit.body)
        treeNs += System.nanoTime - t4
        val d = flatTrees.diff(result, expected)
        if (d != null) { mismatches += 1; reporter.echo(s"flat mixin mismatch in ${unit.source}: $d") }
      }
      if (result ne null) unit.body = result
    } catch {
      case u: Unsupported =>
        fallbackUnits += 1; fallbackRows += in.n; reasons(u.reason) += 1
        val t = System.nanoTime
        if (window.on) {
          if (undo ne null) undo.restore()
          window.release(unit)
        }
        newTransformer(unit).transformUnit(unit)
        fallbackNs += System.nanoTime - t
    }
  }

  /** The classes of the package at row `i` of `b` and of the packages in it, in tree order, as (table, index). */
  private def collectClasses(b: FlatBuf, i: Int, acc: mutable.ArrayBuffer[(Members, Int)]): Unit = {
    val pkg = Members.of(b, i)
    var k = 0
    while (k < pkg.count) {
      val mb = pkg.buf(k); val s = pkg.start(k)
      flatStats.entriesRead += 1
      mb.tag(s) match {
        case Tags.PACKAGEDEF => collectClasses(mb, s, acc)
        case Tags.CLASSDEF   => acc += ((pkg, k))
        case _               =>
      }
      k += 1
    }
  }

  /** Leaves the unit to the tree phase if a class in it, or a base class, may refer to a field of a trait. */
  private def guard(b: FlatBuf, s: Int): Unit = {
    val clazz = b.sym(s).asInstanceOf[Symbol]
    val m = Members.of(b, s)
    if (m == null) throw new Unsupported("class without a member table")
    var k = 0
    while (k < m.count) {
      val t = m.buf(k).tag(m.start(k))
      if (t == Tags.CLASSDEF) throw new Unsupported("nested class")
      if (t == Tags.VALDEF && clazz.isTrait) throw new Unsupported("field in a trait")
      k += 1
    }
    def fieldLike(c: Symbol): Boolean =
      c.isTrait && traitHasFieldLike.getOrElseUpdate(c, c.info.decls.exists(_.hasFlag(PARAMACCESSOR | PRESUPER)))
    if (clazz.baseClasses.exists(fieldLike)) throw new Unsupported("inherits a trait with a parameter accessor or early definition")
  }

  /** The class at row `s` of `b`: the tree phase's work on its template, as edits of its member table. */
  private def flatClass(tr: MixinTransformer, b: FlatBuf, s: Int): Unit = {
    import flatStats._
    val clazz = b.sym(s).asInstanceOf[Symbol]
    val tmpl = s + 1
    val templ = b.orig(tmpl).asInstanceOf[Template]
    val m = Members.of(b, s)
    // Under the window a chunk an earlier phase rebuilt is imported here, at its first read.
    def current(k: Int): Tree = {
      entriesRead += 1
      if (undo ne null) window.currentTree(m.buf(k), m.start(k)) else m.buf(k).orig(m.start(k)).asInstanceOf[Tree]
    }
    def stats: List[Tree] = List.tabulate(m.count)(current)
    def exportChunk(t: Tree): Int = { val at = out.n; flatTrees.exportTree(t, out); at }
    tr.atOwner(clazz) {
      val depth = tr.typersDepth
      try {
        val t0 = System.nanoTime
        tr.enterTemplate(templ, stats)
        val t1 = System.nanoTime
        memberStageNs += t1 - t0
        if (tr.nullsFields(clazz)) {
          var k = 0
          while (k < m.count) {
            current(k) match {
              case dd: DefDef if dd.symbol.name.endsWith(nme.LAZY_SLOW_SUFFIX) =>
                val r = tr.nullLazyFields(dd)
                if (r ne dd) { m.set(k, out, exportChunk(r)); lazyRedone += 1; replaced += 1 }
              case _ =>
            }
            k += 1
          }
        }
        exitingMixin {
          val t2 = System.nanoTime
          val ps = clazz.info.parents
          if (ps.length != b.n1(tmpl)) throw new Unsupported("parents change in number")
          var c = tmpl + 1
          ps.foreach { p =>
            if (b.tag(c) != Tags.TYPETREE) throw new Unsupported("parent is not a TypeTree")
            if (undo ne null) undo.row(b, c)
            b.tpe(c) = p; b.orig(c) = templ.pos; b.flags(c) = (b.flags(c) | FlatBuf.DIRTY).toByte
            parentsSet += 1
            c += 1
          }
          val old = stats
          madeCount = 0
          val (newDefs, aligned) = tr.templateEdits(clazz, old, if (builtForwarders) null else forwarderRows(clazz))
          val t3 = System.nanoTime
          buildNs += t3 - t2
          var k = m.count - 1
          var as = aligned.reverse; var os = old.reverse
          while (k >= 0) {
            val a = as.head; val o = os.head
            if (a eq null) { m.remove(k); removed += 1 }
            else if (a ne o) { m.set(k, out, exportChunk(a)); replaced += 1 }
            as = as.tail; os = os.tail; k -= 1
          }
          var j = 0; var r = 0
          newDefs.foreach { d =>
            // A placeholder stands for a forwarder already written as rows.
            val at = d match { case _: Ident => r += 1; made(r - 1) case _ => exportChunk(d) }
            m.insert(j, out, at); j += 1
          }
          inserted += j
          if (clazz.isTrait) markStaticImpls(newDefs ::: aligned.filter(_ ne null))
          editNs += System.nanoTime - t3
        }
      } finally tr.typersDepth = depth
    }
  }
}
