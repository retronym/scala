package scala.tools.nsc.transform

import java.io.File
import java.nio.file.{Files, Paths}
import java.util.concurrent.TimeUnit

import org.openjdk.jmh.annotations._
import org.openjdk.jmh.infra.Blackhole

import scala.jdk.CollectionConverters._
import scala.reflect.io.VirtualDirectory
import scala.tools.nsc.{Global, Settings}
import scala.tools.nsc.flat.{Driver, FlatBuf, Members, MiniPhase, Unsupported}
import scala.tools.nsc.reporters.StoreReporter
import scala.util.control.ControlThrowable

/**
 * The flat cleanup's parts and the tree cleanup, over the units of a real compile stopped at cleanup (doc/flat-pipeline/BENCHMARK.md).
 *
 * `sources` is a file listing the sources, one per line (scalac's `@file`), or a directory of them (a perflab lab corpus),
 * and `classpath` the corpus's dependencies, a directory standing for the jars in it; when empty they are read from `-Dflatbench.sources` and `-Dflatbench.classpath`.
 */
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.MILLISECONDS)
@Fork(value = 1, jvmArgsAppend = Array("-Xms4G", "-Xmx4G", "-Xss4M"))
@Warmup(iterations = 10)
@Measurement(iterations = 5)
@State(Scope.Benchmark)
class FlatCleanUpBenchmark {
  @Param(Array("")) var sources: String = _
  @Param(Array("")) var classpath: String = _
  /** `natural`: units in compile order, the heap as the compile left it. `gcShuffled`: two full GCs, units in a seeded random order. */
  @Param(Array("natural", "gcShuffled")) var layout: String = _

  var c: FlatCorpus = _

  @Setup(Level.Trial) def setup(): Unit = {
    def orProp(v: String, key: String) = if (v.nonEmpty) v else sys.props.getOrElse(key, sys.error(s"set -p ${key.stripPrefix("flatbench.")}=... or -D$key"))
    c = new FlatCorpus(orProp(sources, "flatbench.sources"), orProp(classpath, "flatbench.classpath"))
    c.arrange(layout)
    c.report()
  }

  @Benchmark def export(n: FlatNodes): Int = { n.nodes += c.rows; c.exportAll() }
  @Benchmark def scanInPlace(n: FlatNodes): Int = { n.nodes += c.rows; c.scanInPlace(c.bench.driver) }
  @Benchmark def scanNoHooks(n: FlatNodes): Int = { n.nodes += c.rows; c.scanInPlace(c.noHooks) }
  @Benchmark def scanEmptyHooks(n: FlatNodes): Int = { n.nodes += c.rows; c.scanInPlace(c.emptyHooks) }
  @Benchmark def rewrite(s: FlatRewriteState, n: FlatNodes): Int = { n.nodes += c.rows; c.rewrite(s.store) }
  @Benchmark def importTrees(s: FlatImportState, n: FlatNodes, bh: Blackhole): Unit = { n.nodes += s.rows; c.importChanged(s.changed, bh) }
  @Benchmark def treeCleanup(n: FlatNodes, bh: Blackhole): Unit = { n.nodes += c.rows; c.treeCleanup(bh) }
  @Benchmark def treeWalkNoop(n: FlatNodes): Long = { n.nodes += c.rows; c.treeWalk() }
}

/** For `rewrite`: a chunk store emptied, and the member tables put back as exported, before each op. */
@State(Scope.Benchmark)
class FlatRewriteState {
  val store = new FlatBuf(1 << 16)
  private var c: FlatCorpus = _
  @Setup(Level.Trial) def setup(b: FlatCleanUpBenchmark): Unit = c = b.c
  @Setup(Level.Invocation) def reset(): Unit = { store.n = 0; c.restore() }
  @TearDown(Level.Trial) def tearDown(): Unit = c.restore()
}

/** For `importTrees`: the member tables after one rewrite, kept for the trial. */
@State(Scope.Benchmark)
class FlatImportState {
  val store = new FlatBuf(1 << 16)
  var changed: Array[Int] = _
  var rows = 0L
  private var c: FlatCorpus = _
  @Setup(Level.Trial) def setup(b: FlatCleanUpBenchmark): Unit = {
    c = b.c
    c.restore(); c.rewrite(store)
    changed = c.changedUnits
    rows = changed.iterator.map(i => c.bufs(i).n.toLong).sum
  }
  @TearDown(Level.Trial) def tearDown(): Unit = c.restore()
}

/**
 * A compile of the sources stopped at cleanup, before it runs, with the phase set to cleanup, and the units the flat
 * cleanup handles exported, each into a buffer of its own.
 */
final class FlatCorpus(sourcesFile: String, classpath: String) {
  private object Stop extends ControlThrowable

  val reporter = new StoreReporter(new Settings)
  val global: Global = {
    val s = new Settings(msg => throw new IllegalArgumentException(msg))
    s.usejavacp.value = true
    s.classpath.value = classpath.split(File.pathSeparator).iterator.filter(_.nonEmpty).flatMap { e =>
      val f = new File(e)
      if (f.isDirectory) f.listFiles.iterator.filter(_.getName.endsWith(".jar")).map(_.getPath).toList.sorted else List(e)
    }.mkString(File.pathSeparator)
    s.processArguments(List("-nowarn"), processAll = true)
    s.outputDirs.setSingleOutput(new VirtualDirectory("flatbench-out", None))
    new Global(s, reporter)
  }
  import global._

  private val files = {
    val p = Paths.get(sourcesFile.stripPrefix("@"))
    if (Files.isDirectory(p)) Files.walk(p, java.nio.file.FileVisitOption.FOLLOW_LINKS).iterator.asScala.map(_.toString).filter(f => f.endsWith(".scala") || f.endsWith(".java")).toList.sorted
    else Files.readAllLines(p).asScala.map(_.trim).filter(_.nonEmpty).toList
  }
  private val run: Run = new Run {
    override def advancePhase(): Unit = { super.advancePhase(); if (globalPhase.name == "cleanup") throw Stop }
  }
  try run.compile(files) catch { case Stop => }
  if (reporter.hasErrors) sys.error(reporter.infos.filter(_.severity == reporter.ERROR).take(10).mkString("compile failed:\n", "\n", ""))
  if (globalPhase.name != "cleanup") sys.error(s"compile stopped at ${globalPhase.name}, not cleanup")
  // As in the cleanup phase: Phase.run reads symbols and types at the phase being run.
  global.phase = globalPhase

  val bench = cleanup.newFlatBench()
  val noHooks = new Driver(new MiniPhase {})
  /** Hooks that do nothing, for the tags cleanup's hooks handle: the cost of dispatch alone. */
  val emptyHooks = new Driver(EmptyHooks)
  object EmptyHooks extends MiniPhase {
    private def tags(mask: Int) = (0 until 32).filter(t => (mask >>> t & 1) != 0).map(_.toByte)
    private val m = bench.miniPhase
    onEnter(tags(m.enterMask): _*); onLeave(tags(m.leaveMask): _*); onScan(tags(m.scanEnterMask).toArray, tags(m.scanLeaveMask).toArray)
    var calls = 0
    override def enter(in: FlatBuf, i: Int): Unit = calls += 1
    override def leave(out: FlatBuf, i: Int): Unit = calls += 1
  }

  private val scalaUnits = run.units.filterNot(_.isJava).toArray
  var units: Array[CompilationUnit] = _
  var bufs: Array[FlatBuf] = _
  /** Every member table of each unit, with its chunks as exported. */
  private var tables: Array[Array[(Members, Array[FlatBuf], Array[Int])]] = _
  val fallbacks = collection.mutable.LinkedHashMap.empty[String, Int].withDefaultValue(0)
  var fallbackRows = 0L

  locally {
    val us = Array.newBuilder[CompilationUnit]; val bs = Array.newBuilder[FlatBuf]
    val tmp = new FlatBuf(1 << 16); val tmpStore = new FlatBuf(1 << 12)
    for (unit <- scalaUnits) {
      tmp.n = 0; tmpStore.n = 0
      try {
        // The flat phase decides a unit's fate in its rewriting scan, redo included.
        inUnit(unit) { bench.exportTree(unit.body, tmp); if (!Driver.isStructural(tmp, 0)) throw new Unsupported("unit is not a package"); bench.driver.scanUnit(tmp, 0, tmpStore) }
        val b = new FlatBuf(tmp.n)
        bench.exportTree(unit.body, b)
        us += unit; bs += b
      } catch { case u: Unsupported => fallbacks(u.reason) += 1; fallbackRows += tmp.n }
    }
    units = us.result(); bufs = bs.result()
    tables = bufs.map(b => snapshot(b))
  }

  val rows: Long = bufs.iterator.map(_.n.toLong).sum

  private def snapshot(b: FlatBuf): Array[(Members, Array[FlatBuf], Array[Int])] = {
    val out = Array.newBuilder[(Members, Array[FlatBuf], Array[Int])]
    def walk(b: FlatBuf, i: Int): Unit =
      if (b.tag(i) == scala.tools.nsc.flat.Tags.PACKAGEDEF) {
        val end = i + b.size(i); var c = i + 1
        while (c < end) { walk(b, c); c += b.size(c) }
      } else if (Driver.isStructural(b, i)) {
        val m = b.aux(i + 1).asInstanceOf[Members]
        out += ((m, Array.tabulate(m.count)(m.buf), Array.tabulate(m.count)(m.start)))
        for (k <- 0 until m.count) walk(m.buf(k), m.start(k))
      }
    walk(b, 0)
    out.result()
  }

  /** Puts back every member table a rewrite changed. */
  def restore(): Unit = {
    var u = 0
    while (u < tables.length) {
      val ts = tables(u); var t = 0
      while (t < ts.length) {
        val (m, bs, ss) = ts(t)
        if (m.changed) {
          while (m.count > 0) m.remove(m.count - 1)
          var k = 0; while (k < bs.length) { m.init(bs(k), ss(k)); k += 1 }
          m.changed = false
        }
        t += 1
      }
      u += 1
    }
  }

  def arrange(layout: String): Unit = layout match {
    case "natural" =>
    case "gcShuffled" =>
      val order = new scala.util.Random(42).shuffle((0 until units.length).toList).toArray
      units = order.map(units); bufs = order.map(bufs); tables = order.map(tables)
      System.gc(); System.gc()
    case _ => sys.error(s"layout: natural or gcShuffled, not $layout")
  }

  private def inUnit[A](unit: CompilationUnit)(op: => A): A = {
    bench.setUnit(unit)
    val saved = currentRun.currentUnit
    currentRun.currentUnit = unit
    try op finally currentRun.currentUnit = saved
  }

  // The benchmarks' ops.

  private[this] val exportBuf = new FlatBuf(1 << 16)
  def exportAll(): Int = {
    var sum = 0; var u = 0
    while (u < units.length) { exportBuf.n = 0; bench.exportTree(units(u).body, exportBuf); sum += exportBuf.n; u += 1 }
    sum
  }

  def scanInPlace(d: Driver): Int = {
    var redo = 0; var u = 0
    while (u < units.length) { val b = bufs(u); redo += inUnit(units(u))(d.scanUnitInPlace(b, 0)); u += 1 }
    redo
  }

  /** The edits made: what `scanUnit` adds to the driver's count. */
  def rewrite(store: FlatBuf): Int = {
    val d = bench.driver; val e0 = d.edits; var u = 0
    while (u < units.length) { val b = bufs(u); inUnit(units(u))(d.scanUnit(b, 0, store)); u += 1 }
    d.edits - e0
  }

  /** The units whose member tables a rewrite changed. */
  def changedUnits: Array[Int] = units.indices.filter(u => tables(u).exists(_._1.changed)).toArray

  def importChanged(changed: Array[Int], bh: Blackhole): Unit = {
    var k = 0
    while (k < changed.length) { val u = changed(k); bh.consume(bench.importTree(bufs(u), 0)); k += 1 }
  }

  def treeCleanup(bh: Blackhole): Unit = {
    var u = 0
    while (u < units.length) { val unit = units(u); bh.consume(inUnit(unit)(bench.newTreeCleanup(unit).transform(unit.body))); u += 1 }
  }

  private final class Count extends Traverser { var n = 0L; override def traverse(t: Tree): Unit = { n += 1; super.traverse(t) } }
  def treeWalk(): Long = {
    val c = new Count; var u = 0
    while (u < units.length) { c.traverse(units(u).body); u += 1 }
    c.n
  }

  def report(): Unit = {
    val rt = Runtime.getRuntime
    System.gc()
    println(f"[flatbench] ${scalaUnits.length} Scala units; ${units.length} flat ($rows rows, ${treeWalk()} tree nodes), " +
      f"${scalaUnits.length - units.length} fall back ($fallbackRows rows): ${fallbacks.toList.sortBy(-_._2).mkString(", ")}; " +
      f"live heap after setup ${(rt.totalMemory - rt.freeMemory) / 1e9}%.2f GB")
    val hist = new Array[Long](32)
    for (b <- bufs; i <- 0 until b.n) hist(b.tag(i)) += 1
    val calls0 = EmptyHooks.calls; scanInPlace(emptyHooks)
    println(f"[flatbench] rows by tag: ${hist.zipWithIndex.filter(_._1 > 0).sortBy(-_._1).map { case (n, t) => f"$t:${100.0 * n / rows}%.1f%%" }.mkString(" ")}; " +
      f"hook calls per row of a scan in place for cleanup's tags ${(EmptyHooks.calls - calls0).toDouble / rows}%.3f")
  }

  // Repeatability checks (FlatCleanUpCheck).

  /** A fingerprint of a unit's trees: every node's identity, and its symbol's and type's. */
  def fingerprint(): (Long, Long) = {
    var n = 0L; var h = 0L
    val t = new Traverser {
      override def traverse(t: Tree): Unit = {
        n += 1
        h = h * 31 + System.identityHashCode(t); h = h * 31 + System.identityHashCode(t.symbol); h = h * 31 + System.identityHashCode(t.tpe)
        super.traverse(t)
      }
    }
    units.foreach(u => t.traverse(u.body))
    (n, h)
  }

  /** The members of every class the flat units define, as the cleanup phase sees them: a symbol an op enters shows here. */
  def declsCount(): Int = {
    var n = 0
    units.foreach(_.body.foreach { case cd: ClassDef => n += cd.symbol.info.decls.size case _ => })
    n
  }

  /** The units whose tree cleanup creates symbols. */
  def treeCleanupSymbolUnits(): Set[Int] = units.indices.filter { u =>
    val s0 = nextSymbolId(); inUnit(units(u))(bench.newTreeCleanup(units(u)).transform(units(u).body)); nextSymbolId() - s0 - 1 > 0
  }.toSet

  /** The id the next symbol will get: how many symbols an op creates. */
  def nextSymbolId(): Int = NoSymbol.newTermSymbol(TermName("flatbench$probe")).id

  /** The node count of each unit's tree cleanup result, and of nodes not in the unit's own trees. */
  def treeCleanupCounts(): (Long, Long) = {
    var all = 0L; var fresh = 0L
    for (unit <- units) {
      val orig = java.util.Collections.newSetFromMap(new java.util.IdentityHashMap[Tree, java.lang.Boolean])
      unit.body.foreach(orig.add(_))
      val r = inUnit(unit)(bench.newTreeCleanup(unit).transform(unit.body))
      r.foreach { t => all += 1; if (!orig.contains(t)) fresh += 1 }
    }
    (all, fresh)
  }

  /** Null, or the first unit whose flat cleanup result (`changed` imported, other units as they are) differs from the tree cleanup's. */
  def oracle(changed: Set[Int]): String = {
    for (u <- units.indices) {
      val unit = units(u)
      val flat = if (changed(u)) bench.importTree(bufs(u), 0) else unit.body
      val tree = inUnit(unit)(bench.newTreeCleanup(unit).transform(unit.body))
      val d = bench.diff(flat, tree)
      if (d != null) return s"${unit.source}: $d"
    }
    null
  }
}

/** Runs each op three times and checks that it does the same work each time: `bench/Jmh/runMain scala.tools.nsc.transform.FlatCleanUpCheck <sources> <classpath>`. */
object FlatCleanUpCheck {
  def main(args: Array[String]): Unit = {
    val c = new FlatCorpus(args(0), args(1))
    c.report()
    def check[A](what: String)(op: => A): Unit = {
      val rs = List.fill(3) {
        val s0 = c.nextSymbolId(); val f0 = c.fingerprint(); val d0 = c.declsCount()
        val r = op
        (r, c.nextSymbolId() - s0 - 1, c.fingerprint() == f0 && c.declsCount() == d0)
      }
      // Same result and same number of new symbols each time, input trees and class members untouched.
      val ok = rs.map(r => (r._1, r._2)).distinct.size == 1 && rs.forall(_._3)
      println(s"[flatbench check] ${if (ok) "ok  " else "FAIL"} $what: results ${rs.map(_._1).mkString(" / ")}; symbols created ${rs.map(_._2).mkString(" / ")}; trees and members unchanged ${rs.map(_._3).mkString(" / ")}")
    }
    val store = new FlatBuf(1 << 16)
    check("export (rows)")(c.exportAll())
    check("scanInPlace (members that would be redone)")(c.scanInPlace(c.bench.driver))
    check("scanNoHooks")(c.scanInPlace(c.noHooks))
    check("rewrite (edits, units changed, store rows)") { store.n = 0; c.restore(); val e = c.rewrite(store); (e, c.changedUnits.length, store.n) }
    val changed = c.changedUnits
    check("importTrees (nodes of the imported trees)") {
      var n = 0L; for (u <- changed) c.bench.importTree(c.bufs(u), 0).foreach(_ => n += 1); n
    }
    check("treeCleanup (result nodes, nodes not in the input)")(c.treeCleanupCounts())
    check("treeWalkNoop (nodes)")(c.treeWalk())
    val symUnits = c.treeCleanupSymbolUnits()
    println(s"[flatbench check] tree cleanup creates symbols in ${symUnits.size} units, ${(symUnits -- changed).size} of them not rewritten by the flat cleanup")
    val d = c.oracle(changed.toSet)
    println(s"[flatbench check] ${if (d == null) "ok  " else "FAIL"} flat cleanup result equals tree cleanup result in every flat unit${if (d == null) "" else ": " + d}")
    c.restore()
  }
}

/**
 * The scans of `FlatCleanUpBenchmark` timed in one JVM, round-robin, so that drift in the machine's load hits each alike.
 * Prints each scan's median and lower quartile in ns per row. Arguments: sources, classpath, rounds.
 */
object FlatScanCompare {
  def main(args: Array[String]): Unit = {
    val c = new FlatCorpus(args(0), args(1))
    c.report()
    val rounds = if (args.length > 2) args(2).toInt else 15
    val configs = List("scanNoHooks" -> c.noHooks, "scanEmptyHooks" -> c.emptyHooks, "scanInPlace" -> c.bench.driver)
    val times = configs.map(_ => collection.mutable.ArrayBuffer.empty[Double])
    val ops = 10
    for (r <- 0 until rounds; ((_, d), k) <- configs.zipWithIndex) {
      val t0 = System.nanoTime
      var j = 0; var res = 0; while (j < ops) { res = c.scanInPlace(d); j += 1 }
      if (r == 0) println(s"${configs(k)._1}: ${res} members would be redone")
      if (r >= 3) times(k) += (System.nanoTime - t0).toDouble / ops / c.rows
    }
    for (((name, _), ts) <- configs.zip(times)) {
      val s = ts.sorted
      println(f"$name%-16s median ${s(s.length / 2)}%.2f  p25 ${s(s.length / 4)}%.2f ns/row")
    }
  }
}
