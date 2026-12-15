package scala.tools.nsc.flat

import org.junit.Assert._
import org.junit.Test

import scala.tools.testkit.BytecodeTesting

class FlatWindowPreTest {
  // Shapes that fields, tailcalls and explicitouter rewrite, and some they leave alone.
  val code =
    """import scala.annotation.tailrec
      |trait T { val tv: Int = 1; var tw: String = "w"; lazy val tl = tv + 1; def ta: Int; object TO { def x = tv } }
      |class C(val n: Int) extends T {
      |  final val K = 3
      |  val v = n * 2
      |  var w = 0
      |  lazy val l = { w += 1; v + w }
      |  def ta = K
      |  private val p = 7
      |  protected def prot = p
      |  object Inner { val q = v + p }
      |  class D(val m: Int) {
      |    def sum = n + m + p + prot
      |    class E { def all = n + m + sum; def isD(x: Any) = x match { case d: D => d.m case _ => 0 } }
      |    def mk = new E
      |  }
      |  def mkD(i: Int) = new D(i)
      |  final def count(i: Int, acc: Int): Int = if (i == 0) acc else count(i - 1, acc + 1)
      |  def local(i: Int): Int = { lazy val z = i * 2; object LO { val y = z + 1 }; @tailrec def go(j: Int, a: Int): Int = if (j == 0) a else go(j - 1, a + LO.y); go(i, 0) }
      |  def anon = new Runnable { def run(): Unit = println(n + v) }
      |  def lambda = (x: Int) => x + n + p
      |  def cast(x: Any) = x.asInstanceOf[D]
      |}
      |object O { val c = new C(1); lazy val d = c.mkD(2); def three = d.sum; private[this] val q = 2; class P { def r = q } }
      |abstract class A { val a: Int; def get = a }
      |class B extends A { val a = 4 }
      |""".stripMargin

  def compile(flags: String) = {
    val compiler = BytecodeTesting.newCompiler(extraArgs = flags)
    compiler.compileToBytes(code, allowMessage = _.severity.toString != "ERROR")
      .sortBy(_._1).map { case (n, bs) => (n, bs.toList) }
  }

  @Test def sameBytecodeWithoutSpecialization(): Unit = {
    val tree = compile("-no-specialization")
    for (f <- List("", "-Yflat-check", "-Yflat-phase-major", "-Yflat-phase-major -Yflat-check", "-Yflat-window7", "-Yflat-window7 -Yflat-check", "-Yflat-window7 -Yflat-phase-major -Yflat-check"))
      assertEquals(f, tree, compile(s"-no-specialization -Yflat-window-pre $f"))
  }

  /** With specialization, the window ends before specialize and explicitouter takes the tree phase. */
  @Test def sameBytecodeWithSpecialization(): Unit = {
    val tree = compile("")
    for (f <- List("", "-Yflat-check", "-Yflat-phase-major"))
      assertEquals(f, tree, compile(s"-Yflat-window-pre $f"))
  }
}
