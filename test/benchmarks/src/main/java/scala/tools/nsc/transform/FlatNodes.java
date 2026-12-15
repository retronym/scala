package scala.tools.nsc.transform;

import org.openjdk.jmh.annotations.AuxCounters;
import org.openjdk.jmh.annotations.Level;
import org.openjdk.jmh.annotations.Scope;
import org.openjdk.jmh.annotations.Setup;
import org.openjdk.jmh.annotations.State;

/**
 * The nodes an op of {@code FlatCleanUpBenchmark} covers, as a JMH secondary result. In avgt mode JMH reports it as
 * time per node: ms/node at the benchmark's time unit, so ns/node is that times 10^6.
 */
@State(Scope.Thread)
@AuxCounters(AuxCounters.Type.OPERATIONS)
public class FlatNodes {
  public long nodes;

  @Setup(Level.Iteration)
  public void reset() { nodes = 0; }
}
