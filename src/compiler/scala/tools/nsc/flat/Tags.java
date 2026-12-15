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

/** Node kinds of a {@link FlatBuf}: the trees that reach the phases after erasure. */
public final class Tags {
  private Tags() {}
  public static final byte EMPTY = 0, PACKAGEDEF = 1, CLASSDEF = 2, TEMPLATE = 3, DEFDEF = 4, VALDEF = 5, BLOCK = 6,
      APPLY = 7, TYPEAPPLY = 8, SELECT = 9, IDENT = 10, THIS = 11, SUPER = 12, LITERAL = 13, NEW = 14, TYPED = 15,
      ASSIGN = 16, IF = 17, MATCH = 18, CASEDEF = 19, TRY = 20, THROW = 21, RETURN = 22, LABELDEF = 23,
      ARRAYVALUE = 24, FUNCTION = 25, APPLYDYNAMIC = 26, ALTERNATIVE = 27, BIND = 28, TYPETREE = 29,
      /** A leaf the window does not look inside: its `orig` tree is carried through. */
      OPAQUE = 30,
      /** A leaf standing for a fresh copy of the typed tree in `aux`. */
      FRESH = 31;
  /** The number of node kinds, which hooks may ask for. */
  public static final int COUNT = 32;
  /**
   * Not a node kind: a reference row, which stands for the subtree at row `n1` of the same buffer. Its `size` is the
   * extent of the subtree it replaced, whose other rows are dead unless a reference names them. Hooks never see a
   * reference row, only its target; see {@link FlatBuf#refer}.
   */
  public static final byte REF = 32;
}
