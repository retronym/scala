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

package scala.tools.nsc.flat

import scala.collection.mutable.ListBuffer
import scala.tools.nsc.Global
import scala.util.control.ControlThrowable
import Tags._

/** Thrown when a compilation unit holds something the flat window does not handle; the unit then takes scalac's own phase. */
final class Unsupported(val reason: String) extends ControlThrowable

/**
 * The `orig` of a row whose new tree has position `pos` only while its ancestors are imported, and none after
 * [[FlatTrees.dropTransientPositions]]: a rewrite the tree phase makes after positioning the tree around it.
 */
final class TransientPos(val pos: AnyRef)

/** The `orig` of a row built in place of `tree`: the new tree takes `tree`'s attributes, as a tree copier's would. */
final class AttrsOf(val tree: AnyRef)

/** The `orig` of a new `DEFDEF` or `VALDEF` row: the definition's modifiers, and the position `atPos` gives it, or null. */
final class NewDef(val mods: AnyRef, val pos: AnyRef)
/**
 * The `orig` of a row built in place of a tree scalac would build and position with `atPos(pos)`: the new tree also
 * carries `attachment`, such as the lambda factory attachment the back end reads.
 */
final class PosAttachment(val pos: AnyRef, val attachment: AnyRef)

/**
 * Called by the exporter with each tree before it writes the tree's row, numbered `row`: a phase that changes trees'
 * attributes in place, as posterasure retypes them, does so here, and the row is written once, already changed.
 */
abstract class ExportHook { def enter(tree: AnyRef, row: Int): Unit }

/** Conversion between scalac's trees and a [[FlatBuf]], for a window of flat phases between two tree phases. */
abstract class FlatTrees {
  val global: Global
  import global._

  /**
   * Appends `tree` to `b`. Each row keeps the tree it came from, so unchanged subtrees import as the same objects.
   * A template outside any member gets a [[Members]] table with one chunk per statement; the chunks start as the
   * statements' rows in `b`.
   */
  /** Classes the last `exportTree` found inside a member's chunk (a class in a method body), so in no member table. */
  var classesInMembers = 0

  /** Called on each tree the exports write while it is set; the caller sets and clears it around one export. */
  var exportHook: ExportHook = null

  def exportTree(tree: Tree, b: FlatBuf): Unit = {
    classesInMembers = 0
    xb = b; xInMember = false; xEmpty = EmptyTree; xHook = exportHook
    try exp(tree) finally { xb = null; xHook = null }
  }

  // The exporter's state, in fields rather than captured by closures. Its cases are in order of frequency (Pekko).
  private[this] var xb: FlatBuf = _
  private[this] var xInMember = false
  private[this] var xEmpty: Tree = _
  private[this] var xHook: ExportHook = _

  private[this] def exps(ts: List[Tree]): Unit = { var l = ts; while (!l.isEmpty) { exp(l.head); l = l.tail } }

  /** The symbol of an `Apply`, `TypeApply` or `Super` at row `i`: its first child's, which it forwards to. */
  private[this] def symOfChild(b: FlatBuf, i: Int, t: Tree): AnyRef = if (b.tag(i + 1) == OPAQUE) t.symbol else b.sym(i + 1)

  private[this] def exp(t: Tree): Unit = {
    val b = xb
    if (t eq xEmpty) { b.leaf(EMPTY, null, null, null, t); return }
    if (xHook ne null) xHook.enter(t, b.n)
    t match {
      case s: Select   => val i = b.leaf(SELECT, s.symbol, s.tpe, s.name, s); exp(s.qualifier); b.size(i) = b.n - i
      case _: TypeTree => b.leaf(TYPETREE, t.symbol, t.tpe, null, t)
      case a: Apply    =>
        val i = b.leaf(APPLY, null, a.tpe, null, a); exp(a.fun); b.sym(i) = symOfChild(b, i, a); exps(a.args); b.size(i) = b.n - i
      case r: Ident    => b.leaf(IDENT, r.symbol, r.tpe, r.name, r)
      case r: This     => b.leaf(THIS, r.symbol, r.tpe, null, r)
      case v: ValDef   => val i = b.leaf(VALDEF, v.symbol, v.tpe, v.name, v); exp(v.tpt); exp(v.rhs); b.size(i) = b.n - i
      case d: DefDef   =>
        val vparamss = d.vparamss
        if (vparamss.isEmpty || !vparamss.tail.isEmpty) throw new Unsupported("DefDef without exactly one parameter list")
        val i = b.leaf(DEFDEF, d.symbol, d.tpe, d.name, d); exp(d.tpt); exps(vparamss.head); exp(d.rhs); b.size(i) = b.n - i
      case l: Literal  => b.leaf(LITERAL, null, l.tpe, l.value, l)
      case k: Block    => val i = b.leaf(BLOCK, null, k.tpe, null, k); exps(k.stats); exp(k.expr); b.size(i) = b.n - i
      case s: Super    => val i = b.leaf(SUPER, null, s.tpe, null, s); exp(s.qual); b.sym(i) = symOfChild(b, i, s); b.size(i) = b.n - i
      case f: If       => val i = b.leaf(IF, null, f.tpe, null, f); exp(f.cond); exp(f.thenp); exp(f.elsep); b.size(i) = b.n - i
      case a: TypeApply =>
        val i = b.leaf(TYPEAPPLY, null, a.tpe, null, a); exp(a.fun); b.sym(i) = symOfChild(b, i, a); exps(a.args); b.size(i) = b.n - i
      case a: Assign   => val i = b.leaf(ASSIGN, null, a.tpe, null, a); exp(a.lhs); exp(a.rhs); b.size(i) = b.n - i
      case n: New      => val i = b.leaf(NEW, null, n.tpe, null, n); exp(n.tpt); b.size(i) = b.n - i
      case l: LabelDef => val i = b.leaf(LABELDEF, l.symbol, l.tpe, l.name, l); exps(l.params); exp(l.rhs); b.size(i) = b.n - i
      case y: Typed    => val i = b.leaf(TYPED, null, y.tpe, null, y); exp(y.expr); exp(y.tpt); b.size(i) = b.n - i
      case c: ClassDef =>
        if (xInMember) classesInMembers += 1
        val i = b.leaf(CLASSDEF, c.symbol, c.tpe, c.name, c); exp(c.impl); b.size(i) = b.n - i
      // Before fields: an object is a class row whose symbol is the module, until fields makes it its module class's.
      case m: ModuleDef =>
        if (xInMember) classesInMembers += 1
        val i = b.leaf(CLASSDEF, m.symbol, m.tpe, m.name, m); exp(m.impl); b.size(i) = b.n - i
      case m: Template => expTemplate(b, m)
      case c: CaseDef  => val i = b.leaf(CASEDEF, null, c.tpe, null, c); exp(c.pat); exp(c.guard); exp(c.body); b.size(i) = b.n - i
      case f: Function => val i = b.leaf(FUNCTION, f.symbol, f.tpe, null, f); exps(f.vparams); exp(f.body); b.size(i) = b.n - i
      case r: Throw    => val i = b.leaf(THROW, null, r.tpe, null, r); exp(r.expr); b.size(i) = b.n - i
      case m: Match    => val i = b.leaf(MATCH, null, m.tpe, null, m); exp(m.selector); exps(m.cases); b.size(i) = b.n - i
      case p: PackageDef =>
        // A package's statements are a member table, as a template's are.
        val i = b.leaf(PACKAGEDEF, p.symbol, p.tpe, null, p); exp(p.pid)
        val m = new Members(4); b.aux(i) = m
        var l = p.stats
        while (!l.isEmpty) { m.init(b, b.n); exp(l.head); l = l.tail }
        b.size(i) = b.n - i
      case r: Try      => val i = b.leaf(TRY, null, r.tpe, null, r); exp(r.block); exps(r.catches); exp(r.finalizer); b.size(i) = b.n - i
      case a: ArrayValue => val i = b.leaf(ARRAYVALUE, null, a.tpe, null, a); exp(a.elemtpt); exps(a.elems); b.size(i) = b.n - i
      case d: Bind     => val i = b.leaf(BIND, d.symbol, d.tpe, d.name, d); exp(d.body); b.size(i) = b.n - i
      case a: Alternative => val i = b.leaf(ALTERNATIVE, null, a.tpe, null, a); exps(a.trees); b.size(i) = b.n - i
      case r: Return   => val i = b.leaf(RETURN, r.symbol, r.tpe, null, r); exp(r.expr); b.size(i) = b.n - i
      case a: ApplyDynamic => val i = b.leaf(APPLYDYNAMIC, a.symbol, a.tpe, null, a); exp(a.qual); exps(a.args); b.size(i) = b.n - i
      // Before erasure: a type member or alias, carried through as it is.
      case _: TypeDef  => b.leaf(OPAQUE, null, null, null, t)
      case _ =>
        if (t.children.isEmpty) b.leaf(OPAQUE, null, null, null, t)
        else throw new Unsupported("tree " + t.shortClass)
    }
  }

  private[this] def expTemplate(b: FlatBuf, t: Template): Unit = {
    val i = b.leaf(TEMPLATE, t.symbol, t.tpe, null, t)
    var np = 0; var l = t.parents
    while (!l.isEmpty) { exp(l.head); np += 1; l = l.tail }
    b.n1(i) = np
    exp(t.self)
    if (xInMember) exps(t.body)
    else {
      val m = new Members(8); b.aux(i) = m
      l = t.body
      while (!l.isEmpty) {
        val s = l.head
        m.init(b, b.n)
        if (s.isInstanceOf[ClassDef] || s.isInstanceOf[ModuleDef]) exp(s) else { xInMember = true; exp(s); xInMember = false }
        l = l.tail
      }
    }
    b.size(i) = b.n - i
  }

  private[this] lazy val copier = newLazyTreeCopier

  /**
   * The tree for the subtree at row `i`. A row whose subtree is unchanged gives back the tree it was exported from.
   * Packages and classes with a member table are always rebuilt from their tables, and are the same tree objects when
   * no member changed.
   */
  def importTree(b: FlatBuf, i: Int): Tree = {
    val t = importTree0(b, i)
    if (adopting) { b.orig(i) = t; b.flags(i) = (b.flags(i) & ~FlatBuf.DIRTY).toByte }
    t
  }

  private[this] var adopting = false

  /**
   * As `importTree` for the member chunk at row `i`, and each of its rows takes the tree imported for it as the tree it
   * was exported from: the rows then read as a fresh export of the result, and a later import returns the same trees.
   */
  def adoptTree(b: FlatBuf, i: Int): Tree = {
    if (Driver.isStructural(b, i)) throw new IllegalArgumentException("not a member chunk: tag " + b.tag(i))
    adopting = true
    try importTree(b, i) finally adopting = false
  }

  private def importTree0(b: FlatBuf, i: Int): Tree = {
    if (b.tag(i) == REF) return importTree(b, b.n1(i))
    val o = b.orig(i)
    if ((b.flags(i) & FlatBuf.DIRTY) == 0 && o.isInstanceOf[Tree] && !Driver.isStructural(b, i) && !b.aux(i).isInstanceOf[Members]) return o.asInstanceOf[Tree]
    if (!o.isInstanceOf[Tree]) { val t = importNew(b, i); if (t ne null) return t }
    val end = i + b.size(i)
    def kids(from: Int, to: Int): List[Tree] = {
      val lb = new ListBuffer[Tree]; var c = from
      while (c < to) { lb += importTree(b, c); c += b.size(c) }
      lb.toList
    }
    def last: Int = { var c = i + 1; var l = c; while (c < end) { l = c; c += b.size(c) }; l }
    def child1 = importTree(b, i + 1)
    def after1 = i + 1 + b.size(i + 1)
    def fresh(t: Tree): Tree = {
      if (b.tpe(i) != null) t.setType(b.tpe(i).asInstanceOf[Type])
      o match { case pos: Position => atPos(pos)(t) case _ => t }
    }
    def unsupported = throw new IllegalStateException("flat import: no new tree for tag " + b.tag(i))
    (b.tag(i): @annotation.switch) match {
      case APPLY =>
        val fun = child1; val args = kids(after1, end)
        o match { case t: Apply => copier.Apply(t, fun, args) case _ => fresh(Apply(fun, args)) }
      case SELECT =>
        o match {
          case t: Select => copier.Select(t, child1, t.name)
          case _         => fresh(Select(child1, b.aux(i).asInstanceOf[Name]).setSymbol(b.sym(i).asInstanceOf[Symbol]))
        }
      case NEW =>
        o match { case t: New => copier.New(t, child1) case _ => fresh(New(child1)) }
      case TYPETREE   => fresh(TypeTree(b.tpe(i).asInstanceOf[Type]))
      case FRESH      => fresh(b.aux(i).asInstanceOf[Tree].duplicate)
      case ARRAYVALUE => val t = o.asInstanceOf[ArrayValue]; copier.ArrayValue(t, child1, kids(after1, end))
      case TYPEAPPLY  => val t = o.asInstanceOf[TypeApply]; copier.TypeApply(t, child1, kids(after1, end))
      case BLOCK      => val t = o.asInstanceOf[Block]; val l = last; copier.Block(t, kids(i + 1, l), importTree(b, l))
      case VALDEF     => val t = o.asInstanceOf[ValDef]; copier.ValDef(t, t.mods, t.name, child1, importTree(b, after1))
      case DEFDEF     =>
        val t = o.asInstanceOf[DefDef]; val l = last
        copier.DefDef(t, t.mods, t.name, t.tparams, kids(after1, l).asInstanceOf[List[ValDef]] :: Nil, child1, importTree(b, l))
      case ASSIGN     => val t = o.asInstanceOf[Assign]; copier.Assign(t, child1, importTree(b, after1))
      case IF         =>
        val t = o.asInstanceOf[If]; val c2 = after1
        copier.If(t, child1, importTree(b, c2), importTree(b, c2 + b.size(c2)))
      case TYPED      => val t = o.asInstanceOf[Typed]; copier.Typed(t, child1, importTree(b, after1))
      case SUPER      => val t = o.asInstanceOf[Super]; copier.Super(t, child1, t.mix)
      case MATCH      => val t = o.asInstanceOf[Match]; copier.Match(t, child1, kids(after1, end).asInstanceOf[List[CaseDef]])
      case CASEDEF    =>
        val t = o.asInstanceOf[CaseDef]; val c2 = after1
        copier.CaseDef(t, child1, importTree(b, c2), importTree(b, c2 + b.size(c2)))
      case TRY        =>
        val t = o.asInstanceOf[Try]; val l = last
        copier.Try(t, child1, kids(after1, l).asInstanceOf[List[CaseDef]], importTree(b, l))
      case THROW      => val t = o.asInstanceOf[Throw]; copier.Throw(t, child1)
      case RETURN     => val t = o.asInstanceOf[Return]; copier.Return(t, child1)
      case LABELDEF   =>
        val t = o.asInstanceOf[LabelDef]; val l = last
        copier.LabelDef(t, t.name, kids(i + 1, l).asInstanceOf[List[Ident]], importTree(b, l))
      case FUNCTION   =>
        val t = o.asInstanceOf[Function]; val l = last
        copier.Function(t, kids(i + 1, l).asInstanceOf[List[ValDef]], importTree(b, l))
      case APPLYDYNAMIC => val t = o.asInstanceOf[ApplyDynamic]; copier.ApplyDynamic(t, child1, kids(after1, end))
      case ALTERNATIVE  => val t = o.asInstanceOf[Alternative]; copier.Alternative(t, kids(i + 1, end))
      case BIND       => val t = o.asInstanceOf[Bind]; copier.Bind(t, t.name, child1)
      case CLASSDEF   =>
        o match {
          case t: ClassDef => copier.ClassDef(t, t.mods, t.name, t.tparams, child1.asInstanceOf[Template])
          case t: ModuleDef => copier.ModuleDef(t, t.mods, t.name, child1.asInstanceOf[Template])
          case _ => unsupported
        }
      case TEMPLATE   =>
        val t = o.asInstanceOf[Template]
        var c = i + 1; var k = b.n1(i); val ps = new ListBuffer[Tree]
        while (k > 0) { ps += importTree(b, c); c += b.size(c); k -= 1 }
        val self = importTree(b, c).asInstanceOf[ValDef]
        val body = b.aux(i) match {
          case m: Members =>
            val lb = new ListBuffer[Tree]; var k = 0
            while (k < m.count) { lb += importTree(m.buf(k), m.start(k)); k += 1 }
            lb.toList
          case _ => kids(c + b.size(c), end)
        }
        copier.Template(t, ps.toList, self, body)
      case PACKAGEDEF =>
        val t = o.asInstanceOf[PackageDef]
        val stats = b.aux(i) match {
          case m: Members =>
            val lb = new ListBuffer[Tree]; var k = 0
            while (k < m.count) { lb += importTree(m.buf(k), m.start(k)); k += 1 }
            lb.toList
          case _ => kids(after1, end)
        }
        copier.PackageDef(t, child1.asInstanceOf[RefTree], stats)
      case _          => unsupported
    }
  }

  /**
   * The tree for a row a mini-phase built rather than copied; null for a kind it does not build. Its `orig` is null, the position to give the new tree as
   * `atPos` would, or an [[AttrsOf]] naming the tree whose attributes it takes as a tree copier's would. The symbol and
   * type columns, when set, override either. Children are imported first, so an unpositioned descendant takes its
   * position from the nearest positioned ancestor, as in a tree built bottom-up and positioned with `atPos`.
   */
  def importNew(b: FlatBuf, i: Int): Tree = {
    val end = i + b.size(i)
    def kids(from: Int, to: Int): List[Tree] = {
      val lb = new ListBuffer[Tree]; var c = from
      while (c < to) { lb += importTree(b, c); c += b.size(c) }
      lb.toList
    }
    def last: Int = { var c = i + 1; var l = c; while (c < end) { l = c; c += b.size(c) }; l }
    def next(c: Int) = c + b.size(c)
    def child(c: Int) = importTree(b, c)
    val c1 = i + 1
    def name = b.aux(i) match { case n: Name => n case _ => b.sym(i).asInstanceOf[Symbol].name }
    val o = b.orig(i)
    val tag = b.tag(i)
    if ((tag == VALDEF || tag == DEFDEF) && !o.isInstanceOf[NewDef]) return null
    def mods = o.asInstanceOf[NewDef].mods.asInstanceOf[Modifiers]
    val t: Tree = (tag: @annotation.switch) match {
      case EMPTY        => return EmptyTree
      case APPLY        => Apply(child(c1), kids(next(c1), end))
      case SELECT       => Select(child(c1), name)
      case IDENT        => Ident(name)
      case THIS         => This(name.toTypeName)
      case ASSIGN       => Assign(child(c1), child(next(c1)))
      case LITERAL      => Literal(b.aux(i).asInstanceOf[Constant])
      case NEW          => New(child(c1))
      case TYPETREE     => TypeTree()
      case FRESH        => b.aux(i).asInstanceOf[Tree].duplicate
      case BLOCK        => val l = last; Block(kids(c1, l), child(l))
      case IF           => val c2 = next(c1); If(child(c1), child(c2), child(next(c2)))
      case MATCH        => Match(child(c1), kids(next(c1), end).asInstanceOf[List[CaseDef]])
      case CASEDEF      => val c2 = next(c1); CaseDef(child(c1), child(c2), child(next(c2)))
      case LABELDEF     => val l = last; LabelDef(name.toTermName, kids(c1, l).asInstanceOf[List[Ident]], child(l))
      case THROW        => Throw(child(c1))
      case TYPED        => Typed(child(c1), child(next(c1)))
      case ARRAYVALUE   => ArrayValue(child(c1), kids(next(c1), end))
      case APPLYDYNAMIC => ApplyDynamic(child(c1), kids(next(c1), end))
      case SUPER        => Super(child(c1), b.aux(i) match { case n: TypeName => n case _ => tpnme.EMPTY })
      case VALDEF       => val m = mods; ValDef(m, name.toTermName, child(c1), child(next(c1)))
      case DEFDEF       =>
        val m = mods; val l = last
        DefDef(m, name.toTermName, Nil, kids(next(c1), l).asInstanceOf[List[ValDef]] :: Nil, child(c1), child(l))
      case _            => return null
    }
    o match {
      case a: AttrsOf => t.copyAttrs(a.tree.asInstanceOf[Tree])
      case p: TransientPos => t.setPos(p.pos.asInstanceOf[Position]); transient += t
      case _ =>
    }
    if (b.sym(i) != null && t.hasSymbolField) t.setSymbol(b.sym(i).asInstanceOf[Symbol])
    if (b.tpe(i) != null) t.setType(b.tpe(i).asInstanceOf[Type])
    o match {
      case pos: Position => atPos(pos)(t)
      case d: NewDef if d.pos != null => atPos(d.pos.asInstanceOf[Position])(t)
      case a: PosAttachment =>
        atPos(a.pos.asInstanceOf[Position])(t)
        t.updateAttachment(a.attachment)(scala.reflect.ClassTag(a.attachment.getClass))
      case _ => t
    }
  }

  private[this] val transient = new ListBuffer[Tree]
  /** Clears the positions of the trees imported from rows with a [[TransientPos]]. */
  def dropTransientPositions(): Unit = { transient.foreach(_.setPos(NoPosition)); transient.clear() }

  /** Null when `a` and `b` are the same tree up to object identity of the nodes, or a description of the first difference. */
  def diff(a: Tree, b: Tree): String =
    if (a eq b) null
    else if (a.getClass ne b.getClass) s"${a.shortClass} vs ${b.shortClass}: $a vs $b"
    else if (a.symbol ne b.symbol) s"symbol of ${a.shortClass}: ${a.symbol} vs ${b.symbol} in $a"
    else if ((a.tpe ne b.tpe) && (a.tpe == null || b.tpe == null || !(a.tpe =:= b.tpe))) s"type of ${a.shortClass}: ${a.tpe} vs ${b.tpe} in $a"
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
