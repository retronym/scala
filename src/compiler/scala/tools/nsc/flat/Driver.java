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
  /** The phase, when there is one: called without a loop over the phases. */
  private final MiniPhase only;
  /** Bit `t` set when some phase has an `enter` (`leave`) hook for tag `t`, in a copying walk and in a scan in place. */
  private final int enterMask, leaveMask, scanEnterMask, scanLeaveMask;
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
    this.only = phases.length == 1 ? phases[0] : null;
    int e = 0, l = 0, se = 0, sl = 0;
    for (MiniPhase p : phases) { e |= p.enterMask(); l |= p.leaveMask(); se |= p.scanEnterMask(); sl |= p.scanLeaveMask(); }
    enterMask = e; leaveMask = l; scanEnterMask = se; scanLeaveMask = sl;
  }

  private static boolean has(int mask, int t) { return (mask >>> t & 1) != 0; }

  /** Calls the `enter` hooks for row `i` with tag `t`, which some phase wants. */
  private void enter(FlatBuf in, int i, int t, boolean scanning) {
    if (only != null) { only.enter(in, i); return; }
    for (MiniPhase p : phases) if (has(scanning ? p.scanEnterMask() : p.enterMask(), t)) p.enter(in, i);
  }

  /** Calls the `leave` hooks for row `i` with tag `t`, which some phase wants. */
  private void leave(FlatBuf b, int i, int t, boolean scanning) {
    if (only != null) { only.leave(b, i); return; }
    for (MiniPhase p : phases) if (has(scanning ? p.scanLeaveMask() : p.leaveMask(), t)) p.leave(b, i);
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

  /** While classifying: the start rows, per buffer, of the members whose hooks neither rewrite nor throw. */
  private java.util.IdentityHashMap<FlatBuf, java.util.BitSet> classifying;
  /** Members a classification found clean, whose scan {@link #scanUnit} skips; null to scan all. */
  public java.util.IdentityHashMap<FlatBuf, java.util.BitSet> skipClean;
  public int skippedMembers;

  /**
   * Measurement only: scans the members of the tree at row `root` in place, as {@link #scanUnit} does, and records in
   * `clean` each member whose hooks neither rewrite nor throw. Changes neither `in` nor its member tables. A member with a
   * rewrite or an exception is left for {@link #scanUnit}.
   */
  public void classifyUnit(FlatBuf in, int root, java.util.IdentityHashMap<FlatBuf, java.util.BitSet> clean) {
    classifying = clean; inPlaceOnly = true;
    try { if (isStructural(in, root)) structural(in, root); }
    finally { classifying = null; inPlaceOnly = false; }
  }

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
    if (classifying != null || skipClean != null) {
      FlatBuf b = m.buf(k); int s = m.start(k);
      if (classifying != null) {
        for (MiniPhase p : phases) p.startMember();
        try {
          scan(b, s, s + b.size[s]);
          classifying.computeIfAbsent(b, x -> new java.util.BitSet()).set(s);
        } catch (Throwable ex) {
          // A rewrite or an exception (`Unsupported`, a control throwable): left for the scan.
          if (ex instanceof Error) throw (Error) ex;
        }
        return k;
      }
      java.util.BitSet bs = skipClean.get(b);
      if (bs != null && bs.get(s)) { skippedMembers++; return k; }
    }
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
    if (!has(enter ? scanEnterMask : scanLeaveMask, t)) return;
    b.frozen = true;
    try {
      if (enter) enter(b, i, t, true); else leave(b, i, t, true);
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
      if (has(enterMask, t)) enter(in, i, t, false);
      if (size[i] == 1 && !has(leaveMask, t)) out.row(in, i);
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
   *
   * Only rows whose tag some hook wants are visited, found 64 rows at a time from a bit mask built from `tag` without
   * branches, so that mispredicted branches come at those rows only; only a node with a `leave` hook and children
   * takes an entry on the stack of open nodes.
   */
  public void scan(FlatBuf in, int from, int to) {
    final byte[] tag = in.tag;
    final int[] size = in.size;
    final int enterMask = scanEnterMask, leaveMask = scanLeaveMask, anyMask = enterMask | leaveMask;
    if (anyMask == 0) return;
    int sp = 0;
    in.frozen = true;
    try {
      for (int base = from; base < to; base += 64) {
        long bits = rowsIn(tag, anyMask, base, Math.min(to, base + 64));
        while (bits != 0) {
          int i = base + Long.numberOfTrailingZeros(bits);
          bits &= bits - 1;
          // A leave is due before any hook of a later row, so it waits for the next row that has one.
          while (sp > 0 && endAt[sp - 1] <= i) { int o = outAt[--sp]; leave(in, o, tag[o], true); }
          int t = tag[i];
          if (has(enterMask, t)) enter(in, i, t, true);
          if (has(leaveMask, t)) {
            int s = size[i];
            if (s == 1) leave(in, i, t, true);
            else {
              if (sp == outAt.length) grow(sp);
              outAt[sp] = i; endAt[sp] = i + s;
              sp++;
            }
          }
        }
      }
      while (sp > 0) { int o = outAt[--sp]; leave(in, o, tag[o], true); }
    } finally { in.frozen = false; }
  }

  /** Bit `k` set when row `from + k` has a tag in `mask`, for rows `[from, to)`, at most 64 of them. */
  public static long rowsIn(byte[] tag, int mask, int from, int to) {
    long bits = 0;
    for (int k = from; k < to; k++) bits |= (long) (mask >>> tag[k] & 1) << (k - from);
    return bits;
  }

  private void grow(int sp) { outAt = Arrays.copyOf(outAt, sp * 2); endAt = Arrays.copyOf(endAt, sp * 2); editsAt = Arrays.copyOf(editsAt, sp * 2); }

  private void close(FlatBuf out, int sp) {
    int o = outAt[sp];
    out.size[o] = out.n - o;
    byte t = out.tag[o];
    if (has(leaveMask, t))
      for (MiniPhase p : phases)
        if (has(p.leaveMask(), out.tag[o])) { p.leave(out, o); out.size[o] = out.n - o; }
    if (out.edits != editsAt[sp]) out.flags[o] |= FlatBuf.DIRTY;
  }
}
