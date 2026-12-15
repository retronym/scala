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
  final boolean[] enters = new boolean[Tags.COUNT], leaves = new boolean[Tags.COUNT];

  protected final void onEnter(byte... tags) { for (byte t : tags) enters[t] = true; }
  protected final void onLeave(byte... tags) { for (byte t : tags) leaves[t] = true; }

  /**
   * Called before each member's scan, and again before the member is redone after a hook rewrote a node in it. State
   * that spans nodes must be reset here to its value between members.
   */
  public void startMember() {}

  /** Called before row `i` of the input and its children are copied to the output. */
  public void enter(FlatBuf in, int i) {}

  /**
   * Called when the node at row `i` of the output is complete: its children have been through every mini-phase, and
   * it is the last subtree in the buffer, so it can be replaced by detaching it and appending. For a package or a class
   * with a member table it is called after all members, with only the header's rows in the buffer, and may not replace.
   */
  public void leave(FlatBuf out, int i) {}
}
