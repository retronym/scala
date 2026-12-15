package scala.tools.nsc.flat

import org.junit.Assert._
import org.junit.Test

import scala.tools.testkit.BytecodeTesting

class FlatMixinTest {
  /** Classes that get forwarders of each kind, super accessors and nulled lazy fields compile as with the tree phase. */
  @Test def sameBytecode(): Unit = {
    val code =
      """trait A { def a(x: Int): Int = x; def b = "b"; def over(x: Int) = 1; def over(x: String) = 2; def unit(): Unit = () }
        |trait G[T] { def g(t: T): T = t; def h: Int = 1; def poly[U](u: U, t: T): U = u; lazy val lz = 3; def arr(xs: Array[T]): Int = xs.length }
        |trait S extends A { override def a(x: Int) = super.a(x) + 1 }
        |abstract class Base { def b: String }
        |class C extends Base with S with G[String] { override def h = 2 }
        |class D extends C with G[String]
        |class E[T] extends G[T] with A
        |object O extends G[Int] with S
        |trait SelfT { self: A => override def b = "self" }
        |class F extends A with SelfT
        |trait Sh[A] { def sh[B](b: B): A = null.asInstanceOf[A] }
        |class ShC[B] extends Sh[B]
        |class L { private val big = new Array[Int](10); lazy val x = big.length; lazy val y = x.toString }
        |""".stripMargin
    def compile(flags: String) = {
      val compiler = BytecodeTesting.newCompiler(extraArgs = flags)
      compiler.compileToBytes(code, allowMessage = i => i.severity.toString != "ERROR" && !i.msg.contains("mismatch in"))
        .sortBy(_._1).map { case (n, bs) => (n, bs.toList) }
    }
    val tree = compile("")
    assertEquals(tree, compile("-Yflat-mixin -Yflat-check"))
    assertEquals(tree, compile("-Yflat-window -Yflat-check"))
    assertEquals(tree, compile("-Yflat-window"))
  }
}
