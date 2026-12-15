package scala.tools.nsc.flat

import org.junit.Assert._
import org.junit.Test

import Tags._

class MembersTest {
  /** `package p { class C { def a = f(1); def b = 2; val c = 3 } }`, with a member table for C. */
  private def unit(): (FlatBuf, Members) = {
    val b = new FlatBuf(4)
    b.open(PACKAGEDEF, null, null, null, null); b.leaf(IDENT, null, null, "p", null)
    b.open(CLASSDEF, null, null, "C", null)
    val t = b.open(TEMPLATE, null, null, null, null)
    b.leaf(EMPTY, null, null, null, null) // self
    val m = new Members(1); b.aux(t) = m
    m.init(b, b.n); b.open(DEFDEF, null, null, "a", null); b.open(APPLY, null, null, null, null)
    b.leaf(IDENT, null, null, "f", null); b.leaf(LITERAL, null, null, 1, null); b.close(); b.close()
    m.init(b, b.n); b.open(DEFDEF, null, null, "b", null); b.leaf(LITERAL, null, null, 2, null); b.close()
    m.init(b, b.n); b.open(VALDEF, null, null, "c", null); b.leaf(LITERAL, null, null, 3, null); b.close()
    b.close(); b.close(); b.close()
    (b, m)
  }

  private def names(m: Members): List[AnyRef] = List.tabulate(m.count)(k => m.buf(k).aux(m.start(k)))

  private def snapshot(b: FlatBuf) = (b.n, b.tag.take(b.n).toList, b.size.take(b.n).toList, b.flags.take(b.n).toList, b.aux.take(b.n).toList)

  @Test def editsLeaveChunksAlone(): Unit = {
    val (b, m) = unit()
    val before = snapshot(b)
    assertEquals(List("a", "b", "c"), names(m))
    assertFalse(m.changed)

    m.move(2, 0)
    assertEquals(List("c", "a", "b"), names(m))
    m.permute(Array(1, 2, 0))
    assertEquals(List("a", "b", "c"), names(m))

    val extra = new FlatBuf(2)
    extra.open(DEFDEF, null, null, "d", null); extra.leaf(LITERAL, null, null, 4, null); extra.close()
    m.insert(1, extra, 0)
    assertEquals(List("a", "d", "b", "c"), names(m))
    m.remove(2)
    assertEquals(List("a", "d", "c"), names(m))
    m.add(b, m.start(0))
    assertEquals(List("a", "d", "c", "a"), names(m))

    assertTrue(m.changed)
    assertEquals(before, snapshot(b))
  }

  /** Replaces `f(1)` by the literal 0. */
  private class Rewrite extends MiniPhase {
    onLeave(APPLY)
    var starts = 0
    override def startMember(): Unit = starts += 1
    override def leave(o: FlatBuf, i: Int): Unit = { o.detach(i); o.leaf(LITERAL, null, null, 0, null) }
  }

  @Test def onlyTheRewrittenMemberIsCopied(): Unit = {
    val (b, m) = unit()
    val before = snapshot(b)
    val starts = List.tabulate(m.count)(m.start)
    val p = new Rewrite
    val d = new Driver(p)
    val store = new FlatBuf(4)
    assertTrue(d.scanUnit(b, 0, store))

    assertEquals(before, snapshot(b))
    assertEquals(1, d.redoneMembers); assertEquals(4L, d.redoneRows); assertEquals(1, d.edits)
    assertEquals(4, p.starts) // three members, and the redo of the first
    assertSame(store, m.buf(0)); assertEquals(0, m.start(0))
    assertEquals(List(DEFDEF, LITERAL), store.tag.take(store.n).toList)
    assertEquals(0, store.aux(1))
    assertTrue((store.flags(0) & FlatBuf.DIRTY) != 0)
    assertSame(b, m.buf(1)); assertSame(b, m.buf(2))
    assertEquals(starts.tail, List(m.start(1), m.start(2)))

    // Nothing left to rewrite: a second scan copies nothing.
    assertFalse(d.scanUnit(b, 0, store))
    assertEquals(1, d.redoneMembers)
  }

  /** Deletes `val c`. */
  private class Delete extends MiniPhase {
    onLeave(VALDEF)
    override def leave(o: FlatBuf, i: Int): Unit = o.detach(i)
  }

  @Test def aRedoneMemberMayVanish(): Unit = {
    val (b, m) = unit()
    assertTrue(new Driver(new Delete).scanUnit(b, 0, new FlatBuf(4)))
    assertEquals(List("a", "b"), names(m))
  }
}
