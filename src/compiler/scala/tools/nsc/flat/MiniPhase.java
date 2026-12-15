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

/** One phase's part of a fused scan: hooks for the node kinds it declares. */
public abstract class MiniPhase {
  /** Bit `t` set for each tag `t` whose rows the hook is called for; the driver passes over the other rows. */
  private long enterMask, leaveMask, scanEnterMask = -1, scanLeaveMask = -1;
  static { if (Tags.REF >= 64) throw new AssertionError("tags do not fit a long mask"); }

  protected final void onEnter(byte... tags) { enterMask |= mask(tags); }
  protected final void onLeave(byte... tags) { leaveMask |= mask(tags); }
  /**
   * The tags whose hooks a scan in place calls, in place of those given to `onEnter` and `onLeave`. A scan in place
   * only decides whether a member needs a copy, which may need fewer calls; the hooks tell it by `FlatBuf.frozen`.
   */
  protected final void onScan(byte[] enters, byte[] leaves) { scanEnterMask = mask(enters); scanLeaveMask = mask(leaves); }

  private static long mask(byte[] tags) {
    long m = 0;
    for (byte t : tags) { if (t < 0 || t >= Tags.COUNT) throw new IllegalArgumentException("not a node kind: " + t); m |= 1L << t; }
    return m;
  }

  public final long enterMask() { return enterMask; }
  public final long leaveMask() { return leaveMask; }
  public final long scanEnterMask() { return scanEnterMask == -1 ? enterMask : scanEnterMask; }
  public final long scanLeaveMask() { return scanLeaveMask == -1 ? leaveMask : scanLeaveMask; }

  /**
   * Called before each member's scan, and again before the member is redone after a hook rewrote a node in it. State
   * that spans nodes must be reset here to its value between members.
   */
  public void startMember() {}

  /**
   * Called before row `i` of the input and its children are copied to the output. Row `i` is never a reference row:
   * the driver calls the hooks on its target. A child read by offset may be one; `in.deref(c)` is the node it stands for.
   */
  public void enter(FlatBuf in, int i) {}

  /**
   * Called when the node at row `i` of the output is complete: its children have been through every mini-phase, and
   * it is the last subtree in the buffer, so it can be replaced by detaching it and appending. For a package or a class
   * with a member table it is called after all members, with only the header's rows in the buffer, and may not replace.
   */
  public void leave(FlatBuf out, int i) {}
}
