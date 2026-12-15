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

package scala.tools.nsc.flat;

import java.util.Arrays;

/**
 * The member table of a class: one chunk per template statement, in order. A chunk is a whole subtree at row `start(k)`
 * of `buf(k)`. The table, not the rows after the template's header, is the authority for the class body, so members are
 * added, removed, replaced and reordered here without touching the rows of any chunk.
 *
 * A table hangs off its TEMPLATE row in the `aux` column. A member that is a CLASSDEF is a nested class with a table of
 * its own; any other member is a chunk that a scan treats as one unit of copying.
 */
public final class Members {
  private FlatBuf[] buf;
  private int[] start;
  private int n;
  /** Set by any edit, so the importer knows to rebuild the template. */
  public boolean changed;

  public Members(int capacity) { buf = new FlatBuf[Math.max(capacity, 1)]; start = new int[Math.max(capacity, 1)]; }

  /** The table of the PACKAGEDEF, or of the template of the CLASSDEF, at row `i` of `b`; null if it has none. */
  public static Members of(FlatBuf b, int i) {
    byte t = b.tag[i];
    Object a = t == Tags.PACKAGEDEF ? b.aux[i] : t == Tags.CLASSDEF ? b.aux[i + 1] : null;
    return a instanceof Members ? (Members) a : null;
  }

  public int count() { return n; }
  public FlatBuf buf(int k) { check(k); return buf[k]; }
  public int start(int k) { check(k); return start[k]; }

  /** Appends a member without marking the table changed: the exporter's initial fill. */
  public void init(FlatBuf b, int s) { insert0(n, b, s); }

  public void add(FlatBuf b, int s) { insert(n, b, s); }

  /** Inserts the chunk at row `s` of `b` so that it becomes member `k`. */
  public void insert(int k, FlatBuf b, int s) {
    if (k < 0 || k > n) throw new IndexOutOfBoundsException(k + " of " + n);
    insert0(k, b, s);
    changed = true;
  }

  public void set(int k, FlatBuf b, int s) { check(k); buf[k] = b; start[k] = s; changed = true; }

  public void remove(int k) {
    check(k);
    System.arraycopy(buf, k + 1, buf, k, n - k - 1); System.arraycopy(start, k + 1, start, k, n - k - 1);
    buf[--n] = null;
    changed = true;
  }

  /** Moves member `from` so that it becomes member `to`, shifting the members between them by one. */
  public void move(int from, int to) {
    check(from); check(to);
    if (from == to) return;
    FlatBuf b = buf[from]; int s = start[from];
    if (from < to) { System.arraycopy(buf, from + 1, buf, from, to - from); System.arraycopy(start, from + 1, start, from, to - from); }
    else { System.arraycopy(buf, to, buf, to + 1, from - to); System.arraycopy(start, to, start, to + 1, from - to); }
    buf[to] = b; start[to] = s;
    changed = true;
  }

  /** Reorders the members so that member `k` is the old member `order[k]`; `order` must be a permutation. */
  public void permute(int[] order) {
    if (order.length != n) throw new IllegalArgumentException("permutation of " + order.length + " for " + n + " members");
    FlatBuf[] b = new FlatBuf[buf.length]; int[] s = new int[start.length];
    boolean[] seen = new boolean[n];
    for (int k = 0; k < n; k++) {
      int o = order[k];
      if (seen[o]) throw new IllegalArgumentException("not a permutation: " + Arrays.toString(order));
      seen[o] = true; b[k] = buf[o]; s[k] = start[o];
    }
    buf = b; start = s;
    changed = true;
  }

  /**
   * Keeps the members `order[0]`, ..., `order[len - 1]`, in that order, and drops the others: a reorder and removals in
   * one step. The indices must be distinct.
   */
  public void select(int[] order, int len) {
    if (len > n) throw new IllegalArgumentException("selection of " + len + " from " + n + " members");
    FlatBuf[] b = new FlatBuf[buf.length]; int[] s = new int[start.length];
    boolean[] seen = new boolean[n];
    for (int k = 0; k < len; k++) {
      int o = order[k];
      if (o < 0 || o >= n || seen[o]) throw new IllegalArgumentException("not a selection: " + Arrays.toString(Arrays.copyOf(order, len)));
      seen[o] = true; b[k] = buf[o]; s[k] = start[o];
    }
    buf = b; start = s; n = len;
    changed = true;
  }

  /** A copy of this table, to {@link #restore} it from. */
  public Members copy() {
    Members c = new Members(n);
    System.arraycopy(buf, 0, c.buf, 0, n); System.arraycopy(start, 0, c.start, 0, n);
    c.n = n; c.changed = changed;
    return c;
  }

  /** Makes this table what `c`, a {@link #copy} of it, was. */
  public void restore(Members c) {
    buf = Arrays.copyOf(c.buf, Math.max(c.n, 1)); start = Arrays.copyOf(c.start, Math.max(c.n, 1));
    n = c.n; changed = c.changed;
  }

  private void insert0(int k, FlatBuf b, int s) {
    if (n == buf.length) { buf = Arrays.copyOf(buf, n * 2); start = Arrays.copyOf(start, n * 2); }
    System.arraycopy(buf, k, buf, k + 1, n - k); System.arraycopy(start, k, start, k + 1, n - k);
    buf[k] = b; start[k] = s; n++;
  }

  private void check(int k) { if (k < 0 || k >= n) throw new IndexOutOfBoundsException(k + " of " + n); }
}
