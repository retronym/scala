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
  @Benchmark def exportRef(n: FlatNodes): Int = { n.nodes += c.rows; c.exportAllRef() }
  @Benchmark def exportHeaders(n: FlatNodes): Int = { n.nodes += c.rows; c.exportAllHeaders() }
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
final class FlatCorpus(sourcesFile: String, classpath: String, stopAt: String = "cleanup") {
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
    override def advancePhase(): Unit = { super.advancePhase(); if (globalPhase.name == stopAt) throw Stop }
  }
  try run.compile(files) catch { case Stop => }
  if (reporter.hasErrors) sys.error(reporter.infos.filter(_.severity == reporter.ERROR).take(10).mkString("compile failed:\n", "\n", ""))
  if (globalPhase.name != stopAt) sys.error(s"compile stopped at ${globalPhase.name}, not $stopAt")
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
        inUnit(unit) {
          bench.exportTree(unit.body, tmp)
          if (!Driver.isStructural(tmp, 0)) throw new Unsupported("unit is not a package")
          if (stopAt == "cleanup") bench.driver.scanUnit(tmp, 0, tmpStore)
        }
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

  def exportAllRef(): Int = {
    var sum = 0; var u = 0
    while (u < units.length) { exportBuf.n = 0; exportRef(units(u).body, exportBuf); sum += exportBuf.n; u += 1 }
    sum
  }

  /**
   * What an export that leaves member bodies for later would cost: packages, classes and templates as `exportTree`
   * writes them, and each other member as one row standing for its tree.
   */
  def exportHeaders(tree: Tree, b: FlatBuf): Unit = {
    import scala.tools.nsc.flat.Tags._
    def table(i: Int, ts: List[Tree]): Unit = {
      val m = new Members(8); b.aux(i) = m
      var l = ts
      while (!l.isEmpty) {
        val s = l.head; m.init(b, b.n)
        s match {
          case _: ClassDef | _: PackageDef => hdr(s)
          case d: MemberDef => b.leaf(OPAQUE, d.symbol, d.tpe, d.name, d)
          case _ => b.leaf(OPAQUE, null, s.tpe, null, s)
        }
        l = l.tail
      }
    }
    def hdr(t: Tree): Unit = t match {
      case p: PackageDef =>
        val i = b.leaf(PACKAGEDEF, p.symbol, p.tpe, null, p); bench.exportTree(p.pid, b); table(i, p.stats); b.size(i) = b.n - i
      case c: ClassDef =>
        val i = b.leaf(CLASSDEF, c.symbol, c.tpe, c.name, c); val m = c.impl
        val ti = b.leaf(TEMPLATE, m.symbol, m.tpe, null, m)
        var l = m.parents; while (!l.isEmpty) { bench.exportTree(l.head, b); b.n1(ti) += 1; l = l.tail }
        bench.exportTree(m.self, b); table(ti, m.body)
        b.size(ti) = b.n - ti; b.size(i) = b.n - i
    }
    hdr(tree)
  }

  def exportAllHeaders(): Int = {
    var sum = 0; var u = 0
    while (u < units.length) { exportBuf.n = 0; exportHeaders(units(u).body, exportBuf); sum += exportBuf.n; u += 1 }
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

  /**
   * Where the exported rows are (FlatCensus): class and package headers, and member chunks by kind, with the members
   * that contain a nested method, class or function; and the tree classes by count.
   */
  def census(): String = {
    import scala.tools.nsc.flat.Tags._
    val sb = new StringBuilder
    var header, ctor, defs, defSigs, vals, other, nested, nestedMembers, members = 0L
    def chunk(b: FlatBuf, i: Int): Unit = {
      val sz = b.size(i); val end = i + sz
      members += 1
      b.tag(i) match {
        case DEFDEF =>
          if (b.aux(i) == nme.CONSTRUCTOR) ctor += sz
          else {
            defs += sz
            var c = i + 1; var l = c; while (c < end) { l = c; c += b.size(c) }
            defSigs += l - i
          }
        case VALDEF => vals += sz
        case _ => other += sz
      }
      var c = i + 1; var has = false
      while (c < end && !has) { val t = b.tag(c); has = t == DEFDEF || t == CLASSDEF || t == FUNCTION; c += 1 }
      if (has) { nested += sz; nestedMembers += 1 }
    }
    def walk(b: FlatBuf, i: Int): Unit = {
      val m = Members.of(b, i)
      if (m != null) for (k <- 0 until m.count) {
        val mb = m.buf(k); val s = m.start(k)
        if (mb.tag(s) == CLASSDEF && Members.of(mb, s) != null) walk(mb, s) else chunk(mb, s)
      }
    }
    for (b <- bufs) walk(b, 0)
    header = rows - ctor - defs - vals - other
    def pc(x: Long) = f"$x%,d (${100.0 * x / rows}%.1f%%)"
    sb ++= s"rows ${pc(rows)}; class/package headers ${pc(header)}; $members member chunks: constructors ${pc(ctor)}, " +
      s"other methods ${pc(defs)} (signatures without body ${pc(defSigs)}), vals ${pc(vals)}, other statements ${pc(other)}; " +
      s"$nestedMembers members with a nested method, class or function ${pc(nested)}\n"
    val tags = new Array[Long](COUNT)
    for (b <- bufs; i <- 0 until b.n) tags(b.tag(i)) += 1
    val names = classOf[scala.tools.nsc.flat.Tags].getFields.filter(_.getType == java.lang.Byte.TYPE).map(f => f.getByte(null).toInt -> f.getName).toMap
    sb ++= tags.indices.filter(tags(_) > 0).sortBy(-tags(_)).map(t => f"${names.getOrElse(t, t.toString)} ${100.0 * tags(t) / rows}%.1f%%").mkString("tags: ", ", ", "\n")
    val cls = collection.mutable.HashMap.empty[String, Long].withDefaultValue(0L)
    units.foreach(_.body.foreach(t => cls(t.getClass.getSimpleName) += 1))
    val nodes = cls.values.sum
    sb ++= cls.toList.sortBy(-_._2).map { case (c, n) => f"$c ${100.0 * n / nodes}%.1f%%" }.mkString("tree classes: ", ", ", "\n")
    sb.toString
  }

  /** The exporter as first written, a plain match over the tree classes: the reference the fast one must agree with. */
  def exportRef(tree: Tree, b: FlatBuf): Unit = {
    import scala.tools.nsc.flat.Tags._
    var inMember = false
    def open(tag: Byte, t: Tree, aux: AnyRef = null): Unit = b.open(tag, t.symbol, t.tpe, aux, t)
    def leaf(tag: Byte, t: Tree, aux: AnyRef = null): Unit = b.leaf(tag, t.symbol, t.tpe, aux, t)
    def exps(ts: List[Tree]): Unit = ts.foreach(exp)
    def table(i: Int, ts: List[Tree], members: Boolean): Unit = {
      val m = new Members(ts.length); b.aux(i) = m
      ts.foreach { s => m.init(b, b.n); if (s.isInstanceOf[ClassDef] || !members) exp(s) else { inMember = true; exp(s); inMember = false } }
    }
    def exp(t: Tree): Unit = t match {
      case EmptyTree                    => b.leaf(EMPTY, null, null, null, t)
      case Apply(fun, args)             => open(APPLY, t); exp(fun); exps(args); b.close()
      case Select(qual, name)           => open(SELECT, t, name); exp(qual); b.close()
      case Ident(name)                  => leaf(IDENT, t, name)
      case _: This                      => leaf(THIS, t)
      case Literal(value)               => leaf(LITERAL, t, value)
      case _: TypeTree                  => leaf(TYPETREE, t)
      case Block(stats, expr)           => open(BLOCK, t); exps(stats); exp(expr); b.close()
      case TypeApply(fun, args)         => open(TYPEAPPLY, t); exp(fun); exps(args); b.close()
      case ValDef(_, name, tpt, rhs)    => open(VALDEF, t, name); exp(tpt); exp(rhs); b.close()
      case DefDef(_, name, _, vparamss, tpt, rhs) =>
        if (vparamss.isEmpty || !vparamss.tail.isEmpty) throw new Unsupported("DefDef without exactly one parameter list")
        open(DEFDEF, t, name); exp(tpt); exps(vparamss.head); exp(rhs); b.close()
      case Assign(lhs, rhs)             => open(ASSIGN, t); exp(lhs); exp(rhs); b.close()
      case If(cond, thenp, elsep)       => open(IF, t); exp(cond); exp(thenp); exp(elsep); b.close()
      case New(tpt)                     => open(NEW, t); exp(tpt); b.close()
      case Typed(expr, tpt)             => open(TYPED, t); exp(expr); exp(tpt); b.close()
      case Super(qual, _)               => open(SUPER, t); exp(qual); b.close()
      case Match(selector, cases)       => open(MATCH, t); exp(selector); exps(cases); b.close()
      case CaseDef(pat, guard, body)    => open(CASEDEF, t); exp(pat); exp(guard); exp(body); b.close()
      case Try(block, catches, fin)     => open(TRY, t); exp(block); exps(catches); exp(fin); b.close()
      case Throw(expr)                  => open(THROW, t); exp(expr); b.close()
      case Return(expr)                 => open(RETURN, t); exp(expr); b.close()
      case LabelDef(name, params, rhs)  => open(LABELDEF, t, name); exps(params); exp(rhs); b.close()
      case ArrayValue(elemtpt, elems)   => open(ARRAYVALUE, t); exp(elemtpt); exps(elems); b.close()
      case Function(vparams, body)      => open(FUNCTION, t); exps(vparams); exp(body); b.close()
      case ApplyDynamic(qual, args)     => open(APPLYDYNAMIC, t); exp(qual); exps(args); b.close()
      case Alternative(trees)           => open(ALTERNATIVE, t); exps(trees); b.close()
      case Bind(name, body)             => open(BIND, t, name); exp(body); b.close()
      case ClassDef(_, name, _, impl)   => open(CLASSDEF, t, name); exp(impl); b.close()
      case Template(parents, self, body) =>
        open(TEMPLATE, t); val ti = b.n - 1; b.n1(ti) = parents.length; exps(parents); exp(self)
        if (inMember) exps(body) else table(ti, body, members = true)
        b.close()
      case PackageDef(pid, stats)       => open(PACKAGEDEF, t); val pi = b.n - 1; exp(pid); table(pi, stats, members = false); b.close()
      case _ =>
        if (t.children.isEmpty) b.leaf(OPAQUE, null, null, null, t)
        else throw new Unsupported("tree " + t.shortClass)
    }
    exp(tree)
  }

  /** Null, or the first unit whose export differs from [[exportRef]]'s in any column or member table. */
  def exportMatchesRef(): String = {
    val a = new FlatBuf(1 << 16); val r = new FlatBuf(1 << 16)
    def tables(b: FlatBuf): List[List[(FlatBuf, Int)]] = (0 until b.n).toList.flatMap { i =>
      b.aux(i) match { case m: Members => List((0 until m.count).toList.map(k => (m.buf(k), m.start(k)))) case _ => Nil }
    }
    for (u <- units) {
      a.n = 0; r.n = 0
      bench.exportTree(u.body, a); exportRef(u.body, r)
      if (a.n != r.n) return s"${u.source}: ${a.n} rows vs ${r.n}"
      for (i <- 0 until a.n) {
        val same = a.tag(i) == r.tag(i) && a.size(i) == r.size(i) && a.flags(i) == r.flags(i) && a.n1(i) == r.n1(i) &&
          (a.sym(i) eq r.sym(i)) && (a.tpe(i) eq r.tpe(i)) && (a.orig(i) eq r.orig(i)) &&
          ((a.aux(i) eq r.aux(i)) || a.aux(i).isInstanceOf[Members] && r.aux(i).isInstanceOf[Members])
        if (!same) return s"${u.source}: row $i (tag ${a.tag(i)} vs ${r.tag(i)}) differs"
      }
      val ta = tables(a).map(_.map { case (b, s) => (b eq a, s) }); val tr = tables(r).map(_.map { case (b, s) => (b eq r, s) })
      if (ta != tr) return s"${u.source}: member tables differ"
    }
    null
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

/**
 * Export against the reference exporter and a no-op tree walk, interleaved op by op so that a busy machine's drift
 * falls on all three alike: `bench/Jmh/runMain scala.tools.nsc.transform.FlatExportAB <sources> <classpath> [rounds]`.
 * Reports each op's median and the median per round of its ratio to the tree walk.
 */
object FlatExportAB {
  def main(args: Array[String]): Unit = {
    val c = new FlatCorpus(args(0), args(1))
    val rounds = if (args.length > 2) args(2).toInt else 300
    val ops = Vector[(String, () => Any)]("export" -> (() => c.exportAll()), "exportRef" -> (() => c.exportAllRef()), "exportHeaders" -> (() => c.exportAllHeaders()), "treeWalkNoop" -> (() => c.treeWalk()))
    def time(op: () => Any): Long = { val t0 = System.nanoTime; op(); System.nanoTime - t0 }
    val warm = System.nanoTime + 20000000000L
    while (System.nanoTime < warm) ops.foreach(o => time(o._2))
    val rnd = new scala.util.Random(1)
    val ts = Array.ofDim[Long](ops.length, rounds)
    for (r <- 0 until rounds; k <- rnd.shuffle(ops.indices.toList)) ts(k)(r) = time(ops(k)._2)
    def median(xs: Seq[Double]) = { val s = xs.sorted; s(s.length / 2) }
    val walk = ops.indexWhere(_._1 == "treeWalkNoop")
    for (k <- ops.indices) {
      val ms = median(ts(k).toSeq.map(_ / 1e6))
      val ratio = median((0 until rounds).map(r => ts(k)(r).toDouble / ts(walk)(r)))
      println(f"[flatexport] ${ops(k)._1}%-14s median $ms%6.2f ms  ${ms * 1e6 / c.rows}%5.2f ns/row  ratio to treeWalkNoop $ratio%.3f")
    }
  }
}

/** Where the rows are at the start of each flat phase: `bench/Jmh/runMain scala.tools.nsc.transform.FlatCensus <sources> <classpath> [phase...]`. */
object FlatCensus {
  def main(args: Array[String]): Unit = {
    val phases = if (args.length > 2) args.drop(2).toList else List("lambdalift", "constructors", "flatten", "mixin", "cleanup")
    for (p <- phases) {
      val c = new FlatCorpus(args(0), args(1), p)
      println(s"[flatcensus] before $p (${c.units.length} units): " + c.census())
    }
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
    val e = c.exportMatchesRef()
    println(s"[flatbench check] ${if (e == null) "ok  " else "FAIL"} export equals the reference exporter's in every column and member table${if (e == null) "" else ": " + e}")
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
