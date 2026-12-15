package scala.tools.nsc.flat

import org.junit.Assert._
import org.junit.Test

import scala.collection.mutable.ListBuffer
import scala.tools.testkit.BytecodeTesting

import Tags._

class RefRowsTest {
  /** Records each hook call as `(enter?, tag, aux)`: rows move under references, so calls are compared by content. */
  private class Recorder extends MiniPhase {
    private val all = (0 until COUNT).map(_.toByte)
    onEnter(all: _*); onLeave(all: _*)
    val calls = new ListBuffer[(Boolean, Byte, AnyRef)]
    override def enter(in: FlatBuf, i: Int): Unit = { assertNotEquals(REF, in.tag(i)); calls += ((true, in.tag(i), in.aux(i))) }
    override def leave(out: FlatBuf, i: Int): Unit = { assertNotEquals(REF, out.tag(i)); calls += ((false, out.tag(i), out.aux(i))) }
  }

  private def calls(b: FlatBuf): List[(Boolean, Byte, AnyRef)] = { val r = new Recorder; new Driver(r).scan(b, 0, b.size(0)); r.calls.toList }

  /** The rows of the subtree at row 0 of `b` as `(tag, size, aux)`, references followed. */
  private def rows(b: FlatBuf): List[(Byte, Int, AnyRef)] = {
    val c = new FlatBuf(4); c.copySubtree(b, 0)
    assertEquals(0, c.refs)
    (0 until c.n).map(i => (c.tag(i), c.size(i), c.aux(i))).toList
  }

  private var names = 0
  private def name() = { names += 1; "n" + names }

  /** A random expression of depth at most `depth`, each row named, appended to `b`. */
  private def expr(b: FlatBuf, r: scala.util.Random, depth: Int): Unit = {
    val leaves = Array(IDENT, LITERAL, THIS, TYPETREE)
    val inner = Array(APPLY, SELECT, BLOCK, IF, TYPEAPPLY, ASSIGN)
    if (depth == 0 || r.nextInt(3) == 0) b.leaf(leaves(r.nextInt(leaves.length)), null, null, name(), null)
    else {
      b.open(inner(r.nextInt(inner.length)), null, null, name(), null)
      for (_ <- 0 to r.nextInt(4)) expr(b, r, depth - 1)
      b.close()
    }
  }

  private def member(seed: Int): FlatBuf = {
    val b = new FlatBuf(4)
    b.open(DEFDEF, null, null, name(), null); expr(b, new scala.util.Random(seed), 6); b.close()
    b
  }

  /** The live rows under row `i`, references followed, in pre-order. */
  private def live(b: FlatBuf, i: Int): List[Int] = {
    val d = b.deref(i)
    d :: { var c = d + 1; val l = ListBuffer[Int](); while (c < d + b.size(d)) { l ++= live(b, c); c += b.size(c) }; l.toList }
  }

  /** A node of a tree model built from rows, references followed. */
  private case class T(row: Int, tag: Byte, aux: AnyRef, kids: List[T]) {
    def rows: List[(Byte, Int, AnyRef)] = { val k = kids.flatMap(_.rows); (tag, 1 + k.length, aux) :: k }
    def replace(i: Int, k: Int): T = if (row == i) kids.find(_.row == k).get else copy(kids = kids.map(_.replace(i, k)))
  }
  private def model(b: FlatBuf, i: Int): T = {
    val d = b.deref(i)
    val kids = ListBuffer[T](); var c = d + 1
    while (c < d + b.size(d)) { kids += model(b, c); c += b.size(c) }
    T(d, b.tag(d), b.aux(d), kids.toList)
  }

  /**
   * Replacing nodes by references to one of their children, also inside earlier targets, gives the rows, scans and
   * copying walks of the tree with those nodes replaced by those children, and changes no size.
   */
  @Test def referToDescendant(): Unit = for (seed <- 0 until 40) {
    val b = member(seed)
    val r = new scala.util.Random(seed)
    val sizes = b.size.take(b.n).toList
    var expected = model(b, 0)
    for (_ <- 0 until 6) {
      val candidates = live(b, 0).filter(i => i != 0 && b.size(i) > 1)
      if (candidates.nonEmpty) {
        val i = candidates(r.nextInt(candidates.length))
        val kids = { var c = i + 1; val l = ListBuffer[Int](); while (c < i + b.size(i)) { l += c; c += b.size(c) }; l.toList }
        val k = kids(r.nextInt(kids.length))
        expected = expected.replace(i, b.deref(k))
        b.refer(0, i, k)
        assertEquals(REF, b.tag(i))
        assertTrue((b.flags(0) & FlatBuf.DIRTY) != 0 && (b.flags(0) & FlatBuf.REFS) != 0)
        assertEquals(expected.rows, rows(b))
      }
    }
    assertEquals("sizes do not change", sizes, b.size.take(b.n).toList)
    val flat = new FlatBuf(4); flat.copySubtree(b, 0)
    assertEquals(calls(flat), calls(b))
    val out = new FlatBuf(4); new Driver(new Recorder).run(b, 0, b.size(0), out)
    assertEquals(0, out.refs)
    assertEquals(flat.tag.take(flat.n).toList, out.tag.take(out.n).toList)
    assertEquals(flat.size.take(flat.n).toList, out.size.take(out.n).toList)
  }

  /**
   * A node built at the end takes children in place through reference leaves; a node inside that target is replaced
   * in turn (a reference inside a reference's target), and a node reached through a reference is replaced again.
   */
  @Test def referToNewSubtree(): Unit = {
    val b = new FlatBuf(4)
    b.open(DEFDEF, null, null, "m", null)
    b.open(APPLY, null, null, "app", null); b.leaf(IDENT, null, null, "f", null); b.leaf(IDENT, null, null, "x", null)
    b.open(SELECT, null, null, "sel", null); b.leaf(IDENT, null, null, "y", null); b.close()
    b.close(); b.close()
    val app = 1; val f = 2; val x = 3; val sel = 4; val y = 5
    val end = b.n
    // app becomes BLOCK(f, x, LITERAL lit, sel), its old children in place.
    val blk = b.open(BLOCK, null, null, "blk", null)
    b.refLeaf(f); b.refLeaf(x); b.leaf(LITERAL, null, null, "lit", null); b.refLeaf(sel)
    b.close()
    b.refer(0, app, blk)
    assertEquals(List[(Byte, Int, AnyRef)]((DEFDEF, 7, "m"), (BLOCK, 6, "blk"), (IDENT, 1, "f"), (IDENT, 1, "x"), (LITERAL, 1, "lit"), (SELECT, 2, "sel"), (IDENT, 1, "y")), rows(b))
    // A node of the target that is a reference to a row in place: `sel`, reached from blk, becomes `y`.
    b.refer(0, sel, y)
    assertEquals(List[(Byte, Int, AnyRef)]((DEFDEF, 6, "m"), (BLOCK, 5, "blk"), (IDENT, 1, "f"), (IDENT, 1, "x"), (LITERAL, 1, "lit"), (IDENT, 1, "y")), rows(b))
    // `x`, reached through blk's reference leaf, is replaced at its own row; the leaf now reaches it through a chain.
    val z = b.leaf(THIS, null, null, "z", null)
    b.refer(0, x, z)
    assertEquals(REF, b.tag(x)); assertEquals(z, b.deref(end + 2))
    assertEquals(List[(Byte, Int, AnyRef)]((DEFDEF, 6, "m"), (BLOCK, 5, "blk"), (IDENT, 1, "f"), (THIS, 1, "z"), (LITERAL, 1, "lit"), (IDENT, 1, "y")), rows(b))
    assertEquals("the extent does not change", 6, b.size(0))
    assertEquals("three leaves and three replacements", 6, b.refs)
    assertEquals(calls({ val c = new FlatBuf(4); c.copySubtree(b, 0); c }), calls(b))
    // A reference row is not a node, and cannot be replaced.
    assertThrows(classOf[IllegalArgumentException], () => b.refer(0, x, f))
  }

  /** The importer follows references: a replaced node imports as its target's tree, and the rest is reused. */
  @Test def importFollowsReferences(): Unit = {
    val compiler = BytecodeTesting.newCompiler()
    val g = compiler.global
    import g._
    val ft = new FlatTrees { val global: g.type = g }
    val x = Ident(TermName("x")); val y = Ident(TermName("y"))
    val inner = Typed(x, TypeTree())
    val tree = Apply(Ident(TermName("f")), List(inner, Apply(Select(y, TermName("g")), Nil)))
    val b = new FlatBuf(4)
    ft.exportTree(tree, b)
    assertSame(tree, ft.importTree(b, 0))
    // Typed(x, _) ~> x, in place.
    val typed = 2
    assertEquals(TYPED, b.tag(typed))
    b.refer(0, typed, typed + 1)
    val t1 = ft.importTree(b, 0).asInstanceOf[Apply]
    assertNotSame(tree, t1)
    assertSame(x, t1.args.head)
    assertSame(tree.args(1), t1.args(1))
    // A new subtree at the end, taking `y` in place: g(y) ~> h(y)
    val app = typed + b.size(typed)
    val h = b.open(APPLY, null, null, null, null)
    b.leaf(IDENT, null, null, TermName("h"), null); b.refLeaf(app + 2)
    b.close()
    b.refer(0, app, h)
    val t2 = ft.importTree(b, 0).asInstanceOf[Apply]
    assertSame(x, t2.args.head)
    t2.args(1) match { case Apply(Ident(n), List(a)) => assertEquals("h", n.toString); assertSame(y, a) case t => fail(t.toString) }
    // Adoption: the rows take the imported trees, so the next import is the same tree.
    val adopted = ft.adoptTree(b, 0)
    assertSame(adopted, ft.importTree(b, 0))
  }

  /** Compaction: a member with references copied into another buffer has none, and imports as the same tree. */
  @Test def compaction(): Unit = for (seed <- 0 until 20) {
    val b = member(seed + 100)
    val r = new scala.util.Random(seed)
    for (_ <- 0 until 4) {
      val cands = live(b, 0).filter(i => i != 0 && b.size(i) > 1)
      if (cands.nonEmpty) { val i = cands(r.nextInt(cands.length)); b.refer(0, i, i + 1) }
    }
    val c = new FlatBuf(4)
    c.leaf(EMPTY, null, null, null, null)
    c.copySubtree(b, 0)
    assertEquals(0, c.refs)
    assertTrue((1 until c.n).forall(i => c.tag(i) != REF && (c.flags(i) & FlatBuf.REFS) == 0))
    assertEquals(c.n - 1, c.size(1))
    // Pre-order sizes are consistent: each node's children fill it exactly.
    for (i <- 1 until c.n) { var k = i + 1; while (k < i + c.size(i)) k += c.size(k); assertEquals(i + c.size(i), k) }
    assertEquals(rows(b), rows({ val d = new FlatBuf(4); d.copySubtree(c, 1); d }))
  }
}
