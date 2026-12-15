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

  def exportTree(tree: Tree, b: FlatBuf): Unit = {
    classesInMembers = 0
    var inMember = false
    def open(tag: Byte, t: Tree, aux: AnyRef = null): Unit = b.open(tag, t.symbol, t.tpe, aux, t)
    def leaf(tag: Byte, t: Tree, aux: AnyRef = null): Unit = b.leaf(tag, t.symbol, t.tpe, aux, t)
    def exps(ts: List[Tree]): Unit = { var l = ts; while (!l.isEmpty) { exp(l.head); l = l.tail } }
    def exp(t: Tree): Unit = t match {
      case EmptyTree                    => b.leaf(EMPTY, null, null, null, t)
      case Apply(fun, args)             => open(APPLY, t); exp(fun); exps(args); b.close()
      case Select(qual, name)           => open(SELECT, t, name); exp(qual); b.close()
      case Ident(name)                  => leaf(IDENT, t, name)
      case _: This                      => leaf(THIS, t)
      case Literal(value)               => leaf(LITERAL, t, value)
      case _: TypeTree                  => leaf(TYPETREE, t)
      case Block(stats, expr)           => open(BLOCK, t); exps(stats); exp(expr); b.close()
      case TypeApply(fun, args)         => open(TYPEAPPLY, t); exp(fun); exps(args); b.close()
      case ValDef(_, name, tpt, rhs)    => open(VALDEF, t, name); exp(tpt); exp(rhs); b.close()
      case DefDef(_, name, _, vparamss, tpt, rhs) =>
        if (vparamss.isEmpty || !vparamss.tail.isEmpty) throw new Unsupported("DefDef without exactly one parameter list")
        open(DEFDEF, t, name); exp(tpt); exps(vparamss.head); exp(rhs); b.close()
      case Assign(lhs, rhs)             => open(ASSIGN, t); exp(lhs); exp(rhs); b.close()
      case If(cond, thenp, elsep)       => open(IF, t); exp(cond); exp(thenp); exp(elsep); b.close()
      case New(tpt)                     => open(NEW, t); exp(tpt); b.close()
      case Typed(expr, tpt)             => open(TYPED, t); exp(expr); exp(tpt); b.close()
      case Super(qual, _)               => open(SUPER, t); exp(qual); b.close()
      case Match(selector, cases)       => open(MATCH, t); exp(selector); exps(cases); b.close()
      case CaseDef(pat, guard, body)    => open(CASEDEF, t); exp(pat); exp(guard); exp(body); b.close()
      case Try(block, catches, fin)     => open(TRY, t); exp(block); exps(catches); exp(fin); b.close()
      case Throw(expr)                  => open(THROW, t); exp(expr); b.close()
      case Return(expr)                 => open(RETURN, t); exp(expr); b.close()
      case LabelDef(name, params, rhs)  => open(LABELDEF, t, name); exps(params); exp(rhs); b.close()
      case ArrayValue(elemtpt, elems)   => open(ARRAYVALUE, t); exp(elemtpt); exps(elems); b.close()
      case Function(vparams, body)      => open(FUNCTION, t); exps(vparams); exp(body); b.close()
      case ApplyDynamic(qual, args)     => open(APPLYDYNAMIC, t); exp(qual); exps(args); b.close()
      case Alternative(trees)           => open(ALTERNATIVE, t); exps(trees); b.close()
      case Bind(name, body)             => open(BIND, t, name); exp(body); b.close()
      case ClassDef(_, name, _, impl)   => if (inMember) classesInMembers += 1; open(CLASSDEF, t, name); exp(impl); b.close()
      case Template(parents, self, body) =>
        open(TEMPLATE, t); val ti = b.n - 1; b.n1(ti) = parents.length; exps(parents); exp(self)
        if (inMember) exps(body)
        else {
          val m = new Members(body.length); b.aux(ti) = m
          var l = body
          while (!l.isEmpty) {
            val s = l.head
            m.init(b, b.n)
            if (s.isInstanceOf[ClassDef]) exp(s) else { inMember = true; exp(s); inMember = false }
            l = l.tail
          }
        }
        b.close()
      case PackageDef(pid, stats)       =>
        // A package's statements are a member table, as a template's are.
        open(PACKAGEDEF, t); val pi = b.n - 1; exp(pid)
        val m = new Members(stats.length); b.aux(pi) = m
        var l = stats
        while (!l.isEmpty) { m.init(b, b.n); exp(l.head); l = l.tail }
        b.close()
      case _ =>
        if (t.children.isEmpty) b.leaf(OPAQUE, null, null, null, t)
        else throw new Unsupported("tree " + t.shortClass)
    }
    exp(tree)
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
      case CLASSDEF   => val t = o.asInstanceOf[ClassDef]; copier.ClassDef(t, t.mods, t.name, t.tparams, child1.asInstanceOf[Template])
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
    val t: Tree = (b.tag(i): @annotation.switch) match {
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
      case _            => return null
    }
    val o = b.orig(i)
    o match {
      case a: AttrsOf => t.copyAttrs(a.tree.asInstanceOf[Tree])
      case p: TransientPos => t.setPos(p.pos.asInstanceOf[Position]); transient += t
      case _ =>
    }
    if (b.sym(i) != null && t.hasSymbolField) t.setSymbol(b.sym(i).asInstanceOf[Symbol])
    if (b.tpe(i) != null) t.setType(b.tpe(i).asInstanceOf[Type])
    o match { case pos: Position => atPos(pos)(t) case _ => t }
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
