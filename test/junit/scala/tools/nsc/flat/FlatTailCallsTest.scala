package scala.tools.nsc.flat

import org.junit.Assert._
import org.junit.Test

import scala.tools.testkit.BytecodeTesting

class FlatTailCallsTest {
  /** Methods that tailcalls rewrites, and members it must leave alone, compile as with the tree phase and match it under the check. */
  @Test def sameBytecode(): Unit = {
    val code =
      """import scala.annotation.tailrec
        |class C[A](val n: Int) {
        |  type T = List[A]
        |  final def count(i: Int, acc: Int): Int = if (i == 0) acc else count(i - 1, acc + 1)
        |  private def find(xs: T, a: A): Boolean = xs match { case Nil => false case h :: t => h == a || find(t, a) }
        |  final def other(c: C[A], i: Int): Int = if (i <= 0) c.n else c.other(this, i - 1)
        |  def open(i: Int): Int = if (i == 0) 0 else open(i - 1)
        |  final def notTail(i: Int): Int = if (i == 0) 0 else 1 + notTail(i - 1)
        |  final def poly[B](b: B, i: Int): B = if (i == 0) b else poly[B](b, i - 1)
        |  final def guarded(i: Int): Int = try { if (i == 0) 0 else guarded(i - 1) } catch { case _: Exception => guarded(0) }
        |  def local(i: Int): Int = { @tailrec def go(j: Int, acc: Int): Int = if (j == 0) acc else go(j - 1, acc + j); go(i, 0) }
        |  def nested(i: Int): Int = { def outer(j: Int): Int = { def inner(k: Int): Int = if (k == 0) j else inner(k - 1); if (j == 0) inner(3) else outer(j - 1) }; outer(i) }
        |  def inLambda(i: Int) = (x: Int) => { def loop(k: Int): Int = if (k == 0) x else loop(k - 1); loop(i) }
        |  def plain(i: Int) = i + n
        |  val v = { def f(k: Int): Int = if (k == 0) 1 else f(k - 1); f(n) }
        |}
        |object O { @tailrec def gcd(a: Int, b: Int): Int = if (b == 0) a else gcd(b, a % b); def three = gcd(9, 6) }
        |""".stripMargin
    def compile(flags: String) = {
      val compiler = BytecodeTesting.newCompiler(extraArgs = flags)
      compiler.compileToBytes(code, allowMessage = _.severity.toString != "ERROR")
        .sortBy(_._1).map { case (n, bs) => (n, bs.toList) }
    }
    val tree = compile("")
    assertEquals(tree, compile("-Yflat-tailcalls -Yflat-check"))
    assertEquals(tree, compile("-Yflat-tailcalls"))
  }
}
