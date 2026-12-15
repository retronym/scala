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

package scala.reflect.internal.util;

/**
 * Measurement only (system property `scalac.flat.count`): counts of operations on state shared by all compilation units,
 * for a census of what the flat window's passes touch. Plain counters: meaningful on one thread.
 */
public final class SharedStateCounters {
  public static final boolean ON = Boolean.getBoolean("scalac.flat.count");

  public static final int
    SYM_NEW = 0, SET_INFO = 1, FLAG_WRITE = 2, OWNER_WRITE = 3, NAME_WRITE = 4, SCOPE_ENTER = 5, SCOPE_UNLINK = 6,
    INFO_TRANSFORM = 7, COMPLETE = 8, UNIQUE = 9, BASE_TYPES = 10, NAME_LOOKUP = 11, PHASE_WRITE = 12, AT_POS = 13,
    DUPLICATE = 14, FRESH_NAME = 15, AS_SEEN_FROM = 16, FIND_MEMBER = 17, TYPE_CACHE = 18, N = 19;

  public static final String[] NAMES = {
    "symbols created", "setInfo", "flag writes", "owner writes", "name writes", "scope enters", "scope unlinks",
    "info transforms run", "lazy completions", "uniques lookups", "base type seq/classes computed", "name table lookups",
    "phase writes", "atPos", "tree duplicates", "fresh names", "asSeenFrom", "findMember", "symbol/type cache fills"
  };

  private static final long[] c = new long[N];

  public static void inc(int k) {
    if (ON) c[k]++;
    if (TRACE && Thread.currentThread().getName().startsWith("scalac-flat-worker")) trace(k);
  }

  /** System property `scalac.flat.traceWorkers`: the stacks at which threads of the flat window's pool touch shared state, printed at exit. */
  public static final boolean TRACE = Boolean.getBoolean("scalac.flat.traceWorkers");
  private static final java.util.concurrent.ConcurrentHashMap<String, java.util.concurrent.atomic.AtomicLong> traces = new java.util.concurrent.ConcurrentHashMap<>();
  static {
    if (TRACE) Runtime.getRuntime().addShutdownHook(new Thread(() -> {
      traces.entrySet().stream().sorted((x, y) -> Long.compare(y.getValue().get(), x.getValue().get())).limit(40)
        .forEach(e -> System.err.println("worker " + e.getValue().get() + " x " + e.getKey()));
    }));
  }
  private static void trace(int k) {
    StringBuilder sb = new StringBuilder(NAMES[k]);
    int n = 0;
    for (StackTraceElement f : new Throwable().getStackTrace()) {
      String cn = f.getClassName();
      if (cn.startsWith("scala.reflect.internal.util.SharedStateCounters")) continue;
      if (cn.startsWith("scala.tools") || cn.startsWith("scala.reflect")) { sb.append("\n    ").append(cn).append('.').append(f.getMethodName()).append(':').append(f.getLineNumber()); if (++n == 60) break; }
    }
    traces.computeIfAbsent(sb.toString(), x -> new java.util.concurrent.atomic.AtomicLong()).incrementAndGet();
  }

  public static long[] snapshot() { return c.clone(); }
}
