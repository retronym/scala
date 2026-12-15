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
 * Trees as parallel arrays indexed by pre-order number. A node's first child is the next row and its next sibling is
 * `size` rows on, so a subtree is the contiguous rows `[i, i + size[i])`.
 */
public final class FlatBuf {
  /** Set on a row when anything in its subtree differs from the tree it was exported from. */
  public static final byte DIRTY = 1;

  public byte[] tag;
  public int[] size;
  public byte[] flags;
  /** A per-kind count: the number of parents of a TEMPLATE. */
  public int[] n1;
  public Object[] sym, tpe;
  /** A per-kind payload: the name of a reference or definition, the constant of a LITERAL, the tree of a FRESH. */
  public Object[] aux;
  /** The tree a row was exported from, or the position for a row that roots new trees, or null. */
  public Object[] orig;
  public int n;
  /** Counts rebuilds, so a driver can tell whether a subtree changed. */
  public int edits;

  /** While set, `detach` throws {@link #NEEDS_COPY}: the buffer is being scanned in place. */
  public boolean frozen;
  public static final RuntimeException NEEDS_COPY = new RuntimeException("flat buffer needs a copy", null, false, false) {};

  private int[] open = new int[64];
  private int depth;
  private FlatBuf scratch;

  public FlatBuf(int capacity) {
    tag = new byte[capacity]; size = new int[capacity]; flags = new byte[capacity]; n1 = new int[capacity];
    sym = new Object[capacity]; tpe = new Object[capacity]; aux = new Object[capacity]; orig = new Object[capacity];
  }

  public void clear() { Arrays.fill(sym, 0, n, null); Arrays.fill(tpe, 0, n, null); Arrays.fill(aux, 0, n, null); Arrays.fill(orig, 0, n, null); n = 0; depth = 0; edits = 0; }

  /**
   * Empties the buffer without dropping the references in rows past the new end, which `clear` does: for a buffer
   * reused many times whose contents stay reachable anyway, with `clear` when it is done with.
   */
  public void reset() { n = 0; depth = 0; edits = 0; }

  private void grow(int min) {
    int c = Math.max(min, tag.length * 2);
    tag = Arrays.copyOf(tag, c); size = Arrays.copyOf(size, c); flags = Arrays.copyOf(flags, c); n1 = Arrays.copyOf(n1, c);
    sym = Arrays.copyOf(sym, c); tpe = Arrays.copyOf(tpe, c); aux = Arrays.copyOf(aux, c); orig = Arrays.copyOf(orig, c);
  }

  /** Appends a row with no children yet; they are whatever is appended before the matching `close`. */
  public int open(byte t, Object s, Object tp, Object a, Object o) {
    int i = leaf(t, s, tp, a, o);
    if (depth == open.length) open = Arrays.copyOf(open, depth * 2);
    open[depth++] = i;
    return i;
  }

  public void close() { int i = open[--depth]; size[i] = n - i; }

  public int leaf(byte t, Object s, Object tp, Object a, Object o) {
    int i = n;
    if (i == tag.length) grow(i + 1);
    tag[i] = t; size[i] = 1; flags[i] = 0; n1[i] = 0; sym[i] = s; tpe[i] = tp; aux[i] = a; orig[i] = o;
    n = i + 1;
    return i;
  }

  /** Appends row `i` of `src` without its children. */
  public int row(FlatBuf src, int i) {
    int j = n;
    if (j == tag.length) grow(j + 1);
    tag[j] = src.tag[i]; size[j] = 1; flags[j] = src.flags[i]; n1[j] = src.n1[i];
    sym[j] = src.sym[i]; tpe[j] = src.tpe[i]; aux[j] = src.aux[i]; orig[j] = src.orig[i];
    n = j + 1;
    return j;
  }

  /** Appends row `i` of `src`, marked changed, as an open node. */
  public int reopen(FlatBuf src, int i) {
    int j = row(src, i);
    flags[j] |= DIRTY;
    if (depth == open.length) open = Arrays.copyOf(open, depth * 2);
    open[depth++] = j;
    return j;
  }

  /** Appends rows `[from, to)` of `src`: one or more whole subtrees. */
  public void copy(FlatBuf src, int from, int to) {
    int len = to - from, j = n;
    if (j + len > tag.length) grow(j + len);
    System.arraycopy(src.tag, from, tag, j, len); System.arraycopy(src.size, from, size, j, len);
    System.arraycopy(src.flags, from, flags, j, len); System.arraycopy(src.n1, from, n1, j, len);
    System.arraycopy(src.sym, from, sym, j, len); System.arraycopy(src.tpe, from, tpe, j, len);
    System.arraycopy(src.aux, from, aux, j, len); System.arraycopy(src.orig, from, orig, j, len);
    n = j + len;
  }

  public void copySubtree(FlatBuf src, int i) { copy(src, i, i + src.size[i]); }

  /** Removes row `i`, which must be the root of the last subtree and have exactly one child: the child takes its place. */
  public void unwrap(int i) {
    int c = i + 1;
    if (c >= n || c + size[c] != n || size[i] != n - i) throw new IllegalStateException("unwrap: row " + i + " is not the last subtree with one child");
    int len = n - c;
    System.arraycopy(tag, c, tag, i, len); System.arraycopy(size, c, size, i, len); System.arraycopy(flags, c, flags, i, len);
    System.arraycopy(n1, c, n1, i, len); System.arraycopy(sym, c, sym, i, len); System.arraycopy(tpe, c, tpe, i, len);
    System.arraycopy(aux, c, aux, i, len); System.arraycopy(orig, c, orig, i, len);
    n--;
    sym[n] = null; tpe[n] = null; aux[n] = null; orig[n] = null;
    edits++;
  }

  /** Drops rows from `n0` on and any open nodes: the state after an abandoned rewrite that began with none open. */
  public void abandon(int n0) {
    if (n0 < n) { Arrays.fill(sym, n0, n, null); Arrays.fill(tpe, n0, n, null); Arrays.fill(aux, n0, n, null); Arrays.fill(orig, n0, n, null); }
    n = n0; depth = 0;
  }

  /** Moves rows `[from, n)` to the end of `dst` and drops them here. */
  public void moveTail(int from, FlatBuf dst) {
    dst.copy(this, from, n);
    java.util.Arrays.fill(sym, from, n, null); java.util.Arrays.fill(tpe, from, n, null);
    java.util.Arrays.fill(aux, from, n, null); java.util.Arrays.fill(orig, from, n, null);
    n = from;
  }

  /**
   * Moves the subtree at `i`, which must be the last rows of this buffer, to a scratch buffer and returns it. Row `k`
   * of the subtree is row `k - i` of the result. The caller then appends the replacement.
   */
  public FlatBuf detach(int i) {
    if (frozen) throw NEEDS_COPY;
    if (scratch == null) scratch = new FlatBuf(Math.max(64, n - i));
    FlatBuf s = scratch;
    s.n = 0;
    s.copy(this, i, n);
    n = i;
    edits++;
    return s;
  }
}
