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

/** Copies an input buffer to an output buffer in one forward scan, calling the mini-phases' hooks on the way. */
public final class Driver {
  private final MiniPhase[] phases;
  private final boolean[] enters = new boolean[Tags.COUNT], leaves = new boolean[Tags.COUNT];
  private int[] outAt = new int[64], endAt = new int[64], editsAt = new int[64];

  public Driver(MiniPhase... phases) {
    this.phases = phases;
    for (MiniPhase p : phases)
      for (int t = 0; t < Tags.COUNT; t++) { enters[t] |= p.enters[t]; leaves[t] |= p.leaves[t]; }
  }

  public void run(FlatBuf in, FlatBuf out) {
    final int n = in.n;
    final byte[] tag = in.tag;
    final int[] size = in.size;
    int sp = 0;
    for (int i = 0; i < n; i++) {
      while (sp > 0 && endAt[sp - 1] == i) close(out, --sp);
      byte t = tag[i];
      if (enters[t]) for (MiniPhase p : phases) if (p.enters[t]) p.enter(in, i);
      if (size[i] == 1 && !leaves[t]) out.row(in, i);
      else {
        if (sp == outAt.length) { outAt = Arrays.copyOf(outAt, sp * 2); endAt = Arrays.copyOf(endAt, sp * 2); editsAt = Arrays.copyOf(editsAt, sp * 2); }
        outAt[sp] = out.row(in, i); endAt[sp] = i + size[i]; editsAt[sp] = out.edits;
        sp++;
      }
    }
    while (sp > 0) close(out, --sp);
  }

  /**
   * Calls the hooks over `in` without copying it, for input that most often needs no change. The first hook that
   * replaces a node gets {@link FlatBuf#NEEDS_COPY} from `detach`; the caller then starts again with `run`.
   */
  public void scan(FlatBuf in) {
    final int n = in.n;
    final byte[] tag = in.tag;
    final int[] size = in.size;
    int sp = 0;
    in.frozen = true;
    try {
      for (int i = 0; i < n; i++) {
        while (sp > 0 && endAt[sp - 1] == i) { int o = outAt[--sp]; for (MiniPhase p : phases) if (p.leaves[tag[o]]) p.leave(in, o); }
        byte t = tag[i];
        if (enters[t]) for (MiniPhase p : phases) if (p.enters[t]) p.enter(in, i);
        if (leaves[t]) {
          if (sp == outAt.length) { outAt = Arrays.copyOf(outAt, sp * 2); endAt = Arrays.copyOf(endAt, sp * 2); editsAt = Arrays.copyOf(editsAt, sp * 2); }
          outAt[sp] = i; endAt[sp] = i + size[i];
          sp++;
        }
      }
      while (sp > 0) { int o = outAt[--sp]; for (MiniPhase p : phases) if (p.leaves[tag[o]]) p.leave(in, o); }
    } finally { in.frozen = false; }
  }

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
