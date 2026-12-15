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

import static scala.tools.nsc.flat.Tags.*;

/**
 * Runs the mini-phases' hooks over a compilation unit, one member at a time. Each member is scanned in place; a member
 * in which a hook replaces a node is redone through a scratch buffer sized for one member, and the result replaces the
 * member's chunk in its class's {@link Members} table. Other members are neither copied nor marked changed.
 */
public final class Driver {
  private final MiniPhase[] phases;
  private final boolean[] enters = new boolean[Tags.COUNT], leaves = new boolean[Tags.COUNT];
  private int[] outAt = new int[64], endAt = new int[64], editsAt = new int[64];
  private final FlatBuf scratch = new FlatBuf(1 << 10);
  private FlatBuf store;

  /**
   * Replaces member `k` of `m` when a hook throws `t` while scanning or redoing it, appending any new chunks to `store`.
   * Returns the index of the last member it became, or -1 to let `t` propagate.
   */
  public interface Fallback { int member(Members m, int k, FlatBuf store, Throwable t); }
  /** Members whose hooks throw are handed to this, if set. */
  public Fallback fallback;
  /** Since the driver was created: members replaced by {@link #fallback}. */
  public int fallbackMembers;

  /** Since the driver was created: members redone through the scratch buffer, their input rows, edits made, and time. */
  public int redoneMembers, edits;
  public long redoneRows, redoNs;

  public Driver(MiniPhase... phases) {
    this.phases = phases;
    for (MiniPhase p : phases)
      for (int t = 0; t < Tags.COUNT; t++) { enters[t] |= p.enters[t]; leaves[t] |= p.leaves[t]; }
  }

  /** A PACKAGEDEF, or a CLASSDEF whose template has a member table: rows the driver walks itself rather than scans. */
  public static boolean isStructural(FlatBuf b, int i) {
    byte t = b.tag[i];
    return t == PACKAGEDEF || (t == CLASSDEF && b.aux[i + 1] instanceof Members);
  }

  /**
   * Runs the hooks over the tree at row `root` of `in`, following member tables. Redone members are appended to
   * `store`, which must not be `in`. Returns whether any member table changed.
   */
  public boolean scanUnit(FlatBuf in, int root, FlatBuf store) {
    this.store = store;
    int before = redoneMembers, fallbacksBefore = fallbackMembers;
    if (isStructural(in, root)) structural(in, root);
    else throw new IllegalArgumentException("not a package or class with a member table: tag " + in.tag[root]);
    return redoneMembers != before || fallbackMembers != fallbacksBefore;
  }

  private boolean inPlaceOnly;
  private int wouldRedo;

  /**
   * Measurement only: as {@link #scanUnit}, but a member in which a hook replaces a node is left as it is, so neither
   * `in` nor its member tables change. Returns the number of members that `scanUnit` would redo.
   */
  public int scanUnitInPlace(FlatBuf in, int root) {
    inPlaceOnly = true; wouldRedo = 0;
    try { scanUnit(in, root, null); }
    finally { inPlaceOnly = false; }
    return wouldRedo;
  }

  private void structural(FlatBuf b, int i) {
    hooksInPlace(b, i, true);
    if (b.tag[i] == PACKAGEDEF && b.aux[i] instanceof Members) {
      fixed(b, i + 1);
      Members m = (Members) b.aux[i];
      for (int k = 0; k < m.count(); k++) {
        FlatBuf mb = m.buf(k); int s = m.start(k);
        if (isStructural(mb, s)) structural(mb, s);
        else k = member(m, k);
      }
    } else if (b.tag[i] == PACKAGEDEF) {
      int end = i + b.size[i], c = i + 1;
      fixed(b, c); c += b.size[c];
      while (c < end) { if (isStructural(b, c)) structural(b, c); else fixed(b, c); c += b.size[c]; }
    } else {
      int tmpl = i + 1, c = tmpl + 1;
      hooksInPlace(b, tmpl, true);
      for (int k = b.n1[tmpl]; k > 0; k--) { fixed(b, c); c += b.size[c]; }
      fixed(b, c);
      Members m = (Members) b.aux[tmpl];
      for (int k = 0; k < m.count(); k++) {
        FlatBuf mb = m.buf(k); int s = m.start(k);
        if (isStructural(mb, s)) structural(mb, s);
        else k = member(m, k);
      }
      hooksInPlace(b, tmpl, false);
    }
    hooksInPlace(b, i, false);
  }

  /** Scans member `k` of `m`, or hands it to {@link #fallback}. Returns the index of the last member it became. */
  private int member(Members m, int k) {
    if (fallback == null) return member0(m, k);
    try { return member0(m, k); }
    catch (Throwable t) {
      int last = fallback.member(m, k, store, t);
      if (last < 0) throw t;
      fallbackMembers++;
      return last;
    }
  }

  /** Scans member `k` of `m`, redoing it if a hook rewrites. Returns the index of the last member it became. */
  private int member0(Members m, int k) {
    FlatBuf b = m.buf(k); int s = m.start(k), e = s + b.size[s];
    for (MiniPhase p : phases) p.startMember();
    try { scan(b, s, e); return k; }
    catch (RuntimeException ex) { if (ex != FlatBuf.NEEDS_COPY) throw ex; }
    if (inPlaceOnly) { wouldRedo++; return k; }

    long t0 = System.nanoTime();
    FlatBuf out = scratch;
    out.n = 0; out.edits = 0;
    for (MiniPhase p : phases) p.startMember();
    run(b, s, e, out);
    int at = store.n;
    store.copy(out, 0, out.n);
    // The redone member is zero or more subtrees.
    int last = k;
    if (out.n > 0 && out.size[0] == out.n) m.set(k, store, at);
    else {
      m.remove(k);
      for (int c = 0; c < out.n; c += out.size[c]) m.insert(last++, store, at + c);
      last--;
    }
    redoneMembers++; redoneRows += e - s; edits += out.edits;
    redoNs += System.nanoTime() - t0;
    return last;
  }

  /** Scans rows outside any member, which no hook may rewrite. */
  private void fixed(FlatBuf b, int i) {
    try { scan(b, i, i + b.size[i]); }
    catch (RuntimeException ex) {
      if (ex == FlatBuf.NEEDS_COPY) throw new IllegalStateException("a hook rewrote a node outside a member, tag " + b.tag[i]);
      throw ex;
    }
  }

  private void hooksInPlace(FlatBuf b, int i, boolean enter) {
    byte t = b.tag[i];
    if (enter ? !enters[t] : !leaves[t]) return;
    b.frozen = true;
    try {
      for (MiniPhase p : phases)
        if (enter ? p.enters[t] : p.leaves[t]) { if (enter) p.enter(b, i); else p.leave(b, i); }
    } catch (RuntimeException ex) {
      if (ex == FlatBuf.NEEDS_COPY) throw new IllegalStateException("a hook rewrote a class or package row, tag " + t);
      throw ex;
    } finally { b.frozen = false; }
  }

  /** Copies the subtrees in rows `[from, to)` of `in` to the end of `out`, calling the hooks on the way. */
  public void run(FlatBuf in, int from, int to, FlatBuf out) {
    final byte[] tag = in.tag;
    final int[] size = in.size;
    int sp = 0;
    for (int i = from; i < to; i++) {
      while (sp > 0 && endAt[sp - 1] == i) close(out, --sp);
      byte t = tag[i];
      if (enters[t]) for (MiniPhase p : phases) if (p.enters[t]) p.enter(in, i);
      if (size[i] == 1 && !leaves[t]) out.row(in, i);
      else {
        if (sp == outAt.length) grow(sp);
        outAt[sp] = out.row(in, i); endAt[sp] = i + size[i]; editsAt[sp] = out.edits;
        sp++;
      }
    }
    while (sp > 0) close(out, --sp);
  }

  /**
   * Calls the hooks over rows `[from, to)` of `in` without copying them. The first hook that replaces a node gets
   * {@link FlatBuf#NEEDS_COPY} from `detach`, which propagates to the caller.
   */
  public void scan(FlatBuf in, int from, int to) {
    final byte[] tag = in.tag;
    final int[] size = in.size;
    int sp = 0;
    in.frozen = true;
    try {
      for (int i = from; i < to; i++) {
        while (sp > 0 && endAt[sp - 1] == i) { int o = outAt[--sp]; for (MiniPhase p : phases) if (p.leaves[tag[o]]) p.leave(in, o); }
        byte t = tag[i];
        if (enters[t]) for (MiniPhase p : phases) if (p.enters[t]) p.enter(in, i);
        if (leaves[t]) {
          if (sp == outAt.length) grow(sp);
          outAt[sp] = i; endAt[sp] = i + size[i];
          sp++;
        }
      }
      while (sp > 0) { int o = outAt[--sp]; for (MiniPhase p : phases) if (p.leaves[tag[o]]) p.leave(in, o); }
    } finally { in.frozen = false; }
  }

  private void grow(int sp) { outAt = Arrays.copyOf(outAt, sp * 2); endAt = Arrays.copyOf(endAt, sp * 2); editsAt = Arrays.copyOf(editsAt, sp * 2); }

  private void close(FlatBuf out, int sp) {
    int o = outAt[sp];
    out.size[o] = out.n - o;
    byte t = out.tag[o];
    if (leaves[t])
      for (MiniPhase p : phases)
        if (p.leaves[out.tag[o]]) { p.leave(out, o); out.size[o] = out.n - o; }
    if (out.edits != editsAt[sp]) out.flags[o] |= FlatBuf.DIRTY;
  }
}
