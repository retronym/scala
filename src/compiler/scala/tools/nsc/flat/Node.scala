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

import Tags._

/**
 * A row of the [[FlatBuf]] in implicit scope. A `Node` is a position, so it is stale once the buffer is edited. It may
 * be a reference row; the extractors match the node it stands for.
 */
final class Node(val i: Int) extends AnyVal {
  def tag(implicit b: FlatBuf): Byte = b.tag(i)
  def symbol(implicit b: FlatBuf): AnyRef = b.sym(i)
  def tpe(implicit b: FlatBuf): AnyRef = b.tpe(i)
  def name(implicit b: FlatBuf): AnyRef = b.aux(i)
  def orig(implicit b: FlatBuf): AnyRef = b.orig(i)
  def end(implicit b: FlatBuf): Int = i + b.size(i)
  def first: Node = new Node(i + 1)
}

/** The children of a node after its first: the arguments of an application, the elements of an array value. */
final class Rest(val parent: Int) extends AnyVal {
  def start(implicit b: FlatBuf): Int = parent + 1 + b.size(parent + 1)
  def end(implicit b: FlatBuf): Int = parent + b.size(parent)
  def isEmpty(implicit b: FlatBuf): Boolean = start == end
  def head(implicit b: FlatBuf): Node = new Node(start)
  def length(implicit b: FlatBuf): Int = { var c = start; val e = end; var k = 0; while (c < e) { c += b.size(c); k += 1 }; k }
}

/** Result of an extractor for a node with a first child and more: `(first, rest)`. */
final class FirstRest(val i: Int) extends AnyVal {
  def isEmpty: Boolean = i < 0
  def get: FirstRest = this
  def _1: Node = new Node(i + 1)
  def _2: Rest = new Rest(i)
}

/** Result of an extractor binding one node; empty when negative. */
final class OneNode(val i: Int) extends AnyVal {
  def isEmpty: Boolean = i < 0
  def get: Node = new Node(i)
}

/** Result of an extractor binding two sibling nodes, the second packed in the high half. */
final class TwoNodes(val bits: Long) extends AnyVal {
  def isEmpty: Boolean = bits < 0
  def get: TwoNodes = this
  def _1: Node = new Node(bits.toInt)
  def _2: Node = new Node((bits >>> 32).toInt)
}

object Apply {
  def unapply(n: Node)(implicit b: FlatBuf): FirstRest = { val i = b.deref(n.i); new FirstRest(if (b.tag(i) == APPLY) i else -1) }
}
object TypeApply {
  def unapply(n: Node)(implicit b: FlatBuf): FirstRest = { val i = b.deref(n.i); new FirstRest(if (b.tag(i) == TYPEAPPLY) i else -1) }
}
object ArrayValue {
  def unapply(n: Node)(implicit b: FlatBuf): FirstRest = { val i = b.deref(n.i); new FirstRest(if (b.tag(i) == ARRAYVALUE) i else -1) }
}
object Select {
  def unapply(n: Node)(implicit b: FlatBuf): OneNode = { val i = b.deref(n.i); new OneNode(if (b.tag(i) == SELECT) i + 1 else -1) }
}
/** No further children. */
object Args0 {
  def unapply(r: Rest)(implicit b: FlatBuf): Boolean = r.isEmpty
}
/** Exactly one further child. */
object Args1 {
  def unapply(r: Rest)(implicit b: FlatBuf): OneNode = {
    val s = r.start; val e = r.end
    new OneNode(if (s < e && s + b.size(s) == e) s else -1)
  }
}
/** Exactly two further children. */
object Args2 {
  def unapply(r: Rest)(implicit b: FlatBuf): TwoNodes = {
    val s = r.start; val e = r.end
    if (s < e) { val t = s + b.size(s); if (t < e && t + b.size(t) == e) return new TwoNodes(s.toLong | (t.toLong << 32)) }
    new TwoNodes(-1L)
  }
}
