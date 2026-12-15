package scala.tools.nsc.flat

import org.junit.Assert._
import org.junit.Test

import scala.collection.mutable.ListBuffer

import Tags._

class DriverTest {
  /** Records each call as `(enter?, row, tag)`. */
  private class Recorder(enterTags: Seq[Byte], leaveTags: Seq[Byte], scan: Option[(Seq[Byte], Seq[Byte])] = None) extends MiniPhase {
    onEnter(enterTags: _*); onLeave(leaveTags: _*)
    for ((e, l) <- scan) onScan(e.toArray, l.toArray)
    val calls = new ListBuffer[(Boolean, Int, Byte)]
    override def enter(in: FlatBuf, i: Int): Unit = calls += ((true, i, in.tag(i)))
    override def leave(out: FlatBuf, i: Int): Unit = calls += ((false, i, out.tag(i)))
  }

  private val all: Seq[Byte] = (0 until COUNT).map(_.toByte)

  /** Rows of a random expression of depth at most `depth`, appended to `b`. */
  private def expr(b: FlatBuf, r: scala.util.Random, depth: Int): Unit = {
    val leaves = Array(IDENT, LITERAL, THIS, TYPETREE, EMPTY)
    val inner = Array(APPLY, SELECT, BLOCK, IF, TYPEAPPLY, ASSIGN, MATCH, CASEDEF, TRY, ARRAYVALUE)
    if (depth == 0 || r.nextInt(3) == 0) b.leaf(leaves(r.nextInt(leaves.length)), null, null, null, null)
    else {
      b.open(inner(r.nextInt(inner.length)), null, null, null, null)
      for (_ <- 0 to r.nextInt(4)) expr(b, r, depth - 1)
      b.close()
    }
  }

  /** `package p { class C { <members> } }`, with a member table for C. */
  private def unit(seed: Int): FlatBuf = {
    val r = new scala.util.Random(seed)
    val b = new FlatBuf(4)
    b.open(PACKAGEDEF, null, null, null, null); b.leaf(IDENT, null, null, "p", null)
    b.open(CLASSDEF, null, null, "C", null)
    val t = b.open(TEMPLATE, null, null, null, null)
    b.leaf(EMPTY, null, null, null, null) // self
    val m = new Members(1); b.aux(t) = m
    for (k <- 0 until 20) {
      m.init(b, b.n)
      b.open(DEFDEF, null, null, "m" + k, null); expr(b, r, 1 + r.nextInt(7)); b.close()
    }
    b.close(); b.close(); b.close()
    b
  }

  private def partials: List[(Seq[Byte], Seq[Byte])] = List(
    (Nil, Nil),
    (Seq(APPLY), Nil),
    (Nil, Seq(LITERAL)),
    (Seq(APPLY, MATCH, CLASSDEF, TEMPLATE), Seq(APPLY, CLASSDEF, APPLYDYNAMIC, LITERAL, MATCH)),
    (Seq(IDENT, SELECT), Seq(BLOCK, IDENT)),
    (Seq(DEFDEF), Seq(DEFDEF, TRY)),
    (all, Seq(EMPTY)),
  )

  private def filtered(full: Recorder, e: Seq[Byte], l: Seq[Byte]) =
    full.calls.filter { case (enter, _, t) => if (enter) e.contains(t) else l.contains(t) }.toList

  /** A mini-phase sees exactly the rows of a full walk with the tags it declared, in the same order, alone or fused. */
  @Test def partialInterest(): Unit = for (seed <- 0 until 20; (e, l) <- partials) {
    val full = new Recorder(all, all)
    new Driver(full).scanUnit(unit(seed), 0, new FlatBuf(4))
    val expected = filtered(full, e, l)
    assertTrue(full.calls.nonEmpty)

    val alone = new Recorder(e, l)
    new Driver(alone).scanUnit(unit(seed), 0, new FlatBuf(4))
    assertEquals(s"seed $seed, $e / $l alone", expected, alone.calls.toList)

    val fusedFull = new Recorder(all, all); val fused = new Recorder(e, l); val other = new Recorder(Seq(SELECT, TRY), Seq(IF))
    new Driver(other, fused, fusedFull).scanUnit(unit(seed), 0, new FlatBuf(4))
    assertEquals(s"seed $seed, $e / $l fused", expected, fused.calls.toList)
    assertEquals(full.calls.toList, fusedFull.calls.toList)
    assertEquals(filtered(full, Seq(SELECT, TRY), Seq(IF)), other.calls.toList)
  }

  /** The copying walk calls the same hooks as the scan, rows of the output being those of the input when nothing changes. */
  @Test def copyingWalkAgrees(): Unit = for (seed <- 0 until 20; (e, l) <- partials) {
    val b = unit(seed)
    val scanned = new Recorder(e, l)
    new Driver(scanned).scan(b, 0, b.n)
    val copied = new Recorder(e, l)
    val out = new FlatBuf(4)
    new Driver(copied).run(b, 0, b.n, out)
    assertEquals(s"seed $seed, $e / $l", scanned.calls.toList, copied.calls.toList)
    assertEquals(b.tag.take(b.n).toList, out.tag.take(out.n).toList)
    assertEquals(b.size.take(b.n).toList, out.size.take(out.n).toList)
  }

  /** A scan in place calls the hooks for its own tags; the copying walk for those of `onEnter` and `onLeave`. */
  @Test def scanInterest(): Unit = for (seed <- 0 until 20) {
    val b = unit(seed)
    val full = new Recorder(all, all)
    new Driver(full).scan(b, 0, b.n)
    val (e, l) = (Seq(APPLY, MATCH), Seq(APPLY, LITERAL, BLOCK))
    val (se, sl) = (Seq(APPLY, IDENT), Seq(LITERAL))
    val scanned = new Recorder(e, l, Some((se, sl)))
    new Driver(scanned).scan(b, 0, b.n)
    assertEquals(filtered(full, se, sl), scanned.calls.toList)
    val copied = new Recorder(e, l, Some((se, sl)))
    new Driver(copied).run(b, 0, b.n, new FlatBuf(4))
    assertEquals(filtered(full, e, l), copied.calls.toList)
  }
}
