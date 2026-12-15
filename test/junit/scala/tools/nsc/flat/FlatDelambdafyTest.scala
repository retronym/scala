package scala.tools.nsc.flat

import org.junit.Assert._
import org.junit.Test

import scala.tools.testkit.BytecodeTesting

class FlatDelambdafyTest {
  /** Classes that exercise each part of the flat delambdafy compile as with the tree phase, and match it under the check. */
  @Test def sameBytecode(): Unit = {
    val code =
      """class V(val i: Int) extends AnyVal
        |trait S { def apply(x: Int): String }
        |trait T { private var w = 0; def f = () => { w += 1; (y: Int) => w + y } }
        |class O(n: Int) extends T {
        |  final class I { def x = 1 }
        |  def mk = new I
        |  def localCls = { class K(x: Int) { def this() = this(1); def y = x }; new K().y + new K(2).y }
        |  def anon = new Runnable { def run() = () }
        |  def boxed: Int => Unit = (x: Int) => println(x)
        |  def outerCall = { def g(b: Int) = { def h(c: Int) = c + n; h(b) }; () => g(1) }
        |  def captures = (x: Int) => x + n + this.hashCode
        |  def nested = (x: Int) => (y: Int) => x + y + n
        |  def free(s: String) = (x: Int) => s.length + x
        |  def value: V => Int = v => v.i + n
        |  def sam: S = x => x.toString + n
        |  def local(a: Int) = { def sq(b: Int) = b * b; sq(a) }
        |  def localThis(a: Int) = { def plus(b: Int) = b + n; plus(a) }
        |  def inLocal(a: Int) = { def g(b: Int) = List(b).map(_ + a); g(1) }
        |  def sync = synchronized { () => n }
        |}
        |object M { val g = (s: String) => s * 2; def h = Option(1).map(_ + 1) }
        |""".stripMargin
    def compile(flags: String) = {
      val compiler = BytecodeTesting.newCompiler(extraArgs = flags)
      compiler.compileToBytes(code, allowMessage = _.severity.toString != "ERROR")
        .sortBy(_._1).map { case (n, bs) => (n, bs.toList) }
    }
    val tree = compile("")
    assertEquals(tree, compile("-Yflat-delambdafy -Yflat-check"))
    assertEquals(tree, compile("-Yflat-delambdafy"))
  }
}
