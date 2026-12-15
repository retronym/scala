package scala.tools.nsc.flat

import org.junit.Assert._
import org.junit.Test

import Tags._

class LiftsTest {
  /**
   * {{{
   * package p {
   *   class A { def a = 1; class B { class C; def b = 2 }; class D }
   *   package q { class E { class F } }
   *   class G
   * }
   * }}}
   * with member tables for both packages and every class. Each class row's symbol is its name.
   */
  private def unit(): FlatBuf = {
    val b = new FlatBuf(4)
    var cur: Members = null
    def withTable(m: Members)(stats: => Unit): Unit = { val saved = cur; cur = m; stats; cur = saved }
    def pkg(name: String)(stats: => Unit): Unit = {
      val p = b.open(PACKAGEDEF, null, null, null, null); b.leaf(IDENT, null, null, name, null)
      val m = new Members(1); b.aux(p) = m
      withTable(m)(stats)
      b.close()
    }
    def member(body: => Unit): Unit = { if (cur != null) cur.init(b, b.n); body }
    def cls(name: String)(stats: => Unit): Unit = member {
      b.open(CLASSDEF, name, null, name, null)
      val t = b.open(TEMPLATE, null, null, null, null)
      b.leaf(EMPTY, null, null, null, null) // self
      val m = new Members(1); b.aux(t) = m
      withTable(m)(stats)
      b.close(); b.close()
    }
    def defn(name: String, v: Int): Unit = member { b.open(DEFDEF, null, null, name, null); b.leaf(LITERAL, null, null, v, null); b.close() }
    pkg("p") {
      cls("A") { defn("a", 1); cls("B") { cls("C")(()); defn("b", 2) }; cls("D")(()) }
      member { pkg("q") { cls("E") { cls("F")(()) } } }
      cls("G")(())
    }
    b
  }

  private def names(m: Members): List[AnyRef] = List.tabulate(m.count) { k =>
    val (b, s) = (m.buf(k), m.start(k))
    if (b.tag(s) == PACKAGEDEF) b.aux(s + 1) else b.aux(s) // a package's `aux` is its table; its name is its first child
  }
  private def table(b: FlatBuf, i: Int) = Members.of(b, i)
  private def snapshot(b: FlatBuf) = (b.n, b.tag.take(b.n).toList, b.size.take(b.n).toList, b.flags.take(b.n).toList, b.aux.take(b.n).toList)

  /** The table entry of member `name` of `m`, as (buffer, row). */
  private def find(m: Members, name: String): (FlatBuf, Int) =
    (0 until m.count).map(k => (m.buf(k), m.start(k))).find { case (mb, s) => mb.aux(s) == name }.get

  @Test def packageTable(): Unit = {
    val b = unit()
    val p = table(b, 0)
    assertNotNull(p)
    assertEquals(List("A", "q", "G"), names(p))
    val (qb, qs) = (p.buf(1), p.start(1))
    assertEquals(PACKAGEDEF, qb.tag(qs))
    assertEquals(List("E"), names(table(qb, qs)))
    assertNull(Members.of(b, 1)) // the package's name
  }

  @Test def liftsOuterBeforeInnerToTheirOwnPackage(): Unit = {
    val b = unit()
    val before = snapshot(b)
    val order = List.newBuilder[AnyRef]
    val l = new Lifts(s => order += s)
    l.flattenPackage(b, 0)

    val p = table(b, 0)
    assertEquals(List("A", "q", "G", "B", "C", "D"), names(p))
    val (ab, as) = find(p, "A"); assertEquals(List("a"), names(table(ab, as)))
    val (bb, bs) = find(p, "B"); assertEquals(List("b"), names(table(bb, bs)))
    val q = table(p.buf(1), p.start(1))
    assertEquals(List("E", "F"), names(q))
    val (eb, es) = find(q, "E"); assertEquals(0, table(eb, es).count)

    assertEquals(4, l.lifted)
    // Classes nested in another are reported after the classes nested in them.
    assertEquals(List("C", "B", "D", "F"), order.result())
    assertTrue(p.changed && q.changed)
    assertFalse(table(b, find(p, "G")._2).changed)
    // Only tables changed: no row was written.
    assertEquals(before, snapshot(b))
  }

  @Test def nothingToLift(): Unit = {
    val b = new FlatBuf(4)
    val p = b.open(PACKAGEDEF, null, null, null, null); b.leaf(IDENT, null, null, "p", null)
    val m = new Members(1); b.aux(p) = m
    m.init(b, b.n); b.open(CLASSDEF, "A", null, "A", null)
    val t = b.open(TEMPLATE, null, null, null, null); b.leaf(EMPTY, null, null, null, null)
    val am = new Members(1); b.aux(t) = am
    am.init(b, b.n); b.open(DEFDEF, null, null, "a", null); b.leaf(LITERAL, null, null, 1, null); b.close()
    b.close(); b.close(); b.close()
    val l = new Lifts(null)
    l.flattenPackage(b, 0)
    assertEquals(0, l.lifted); assertEquals(2, l.visited)
    assertFalse(m.changed); assertFalse(am.changed)
  }

  /** The driver follows a package's table, so a class added to it is scanned and one removed is not. */
  @Test def driverFollowsPackageTable(): Unit = {
    val b = unit()
    new Lifts(null).flattenPackage(b, 0)
    val seen = List.newBuilder[AnyRef]
    val d = new Driver(new MiniPhase {
      onLeave(DEFDEF)
      override def leave(o: FlatBuf, i: Int): Unit = seen += o.aux(i)
    })
    assertFalse(d.scanUnit(b, 0, new FlatBuf(4)))
    assertEquals(List("a", "b"), seen.result())
  }
}
