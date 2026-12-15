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

import java.util.function.Consumer;

import static scala.tools.nsc.flat.Tags.*;

/**
 * Flatten's tree work as edits of member tables: every class that is a member of a class moves to the end of the
 * table of the package holding its top-level class, an outer class before the classes nested in it. Reads the tag of
 * each member's first row and nothing else of any chunk; writes no rows.
 */
public final class Lifts {
  /** Since creation: classes moved, and table entries whose first row was read. */
  public int lifted, visited;

  /** Called with the symbol of each moved class, after the classes nested in it. */
  private final Consumer<Object> onLift;

  public Lifts(Consumer<Object> onLift) { this.onLift = onLift; }

  /** Lifts the classes nested in the top-level classes of the package at row `i` of `b` and of the packages in it. */
  public void flattenPackage(FlatBuf b, int i) {
    Members pkg = Members.of(b, i);
    if (pkg == null) throw new IllegalArgumentException("package without a member table at row " + i);
    int own = pkg.count();
    for (int k = 0; k < own; k++) {
      FlatBuf mb = pkg.buf(k); int s = pkg.start(k);
      visited++;
      byte t = mb.tag[s];
      if (t == PACKAGEDEF) flattenPackage(mb, s);
      else if (t == CLASSDEF) liftFrom(table(mb, s), pkg);
    }
  }

  /** Moves the classes in `from`, and those nested in them, to the end of `to`, in pre-order. */
  private void liftFrom(Members from, Members to) {
    int k = 0;
    while (k < from.count()) {
      FlatBuf mb = from.buf(k); int s = from.start(k);
      visited++;
      if (mb.tag[s] == CLASSDEF) {
        from.remove(k);
        to.add(mb, s);
        lifted++;
        liftFrom(table(mb, s), to);
        if (onLift != null) onLift.accept(mb.sym[s]);
      } else k++;
    }
  }

  private static Members table(FlatBuf b, int s) {
    Members m = Members.of(b, s);
    if (m == null) throw new IllegalStateException("class without a member table");
    return m;
  }
}
