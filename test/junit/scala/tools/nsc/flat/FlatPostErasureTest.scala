package scala.tools.nsc.flat

import org.junit.Assert._
import org.junit.Test

import scala.tools.testkit.BytecodeTesting

class FlatPostErasureTest {
  private def compile(code: String, flags: String) = {
    val compiler = BytecodeTesting.newCompiler(extraArgs = flags)
    compiler.compileToBytes(code, allowMessage = _.severity.toString != "ERROR").sortBy(_._1).map { case (n, bs) => (n, bs.toList) }
  }

  private def same(code: String): Unit = {
    val tree = compile(code, "")
    for (flags <- List("-Yflat-posterasure -Yflat-check", "-Yflat-posterasure", "-Yflat-window7 -Yflat-check", "-Yflat-window7"))
      assertEquals(flags, tree, compile(code, flags))
  }

  /** Every rewrite of the phase, nested in each other, in a lambda, a nested class and a local class. */
  @Test def valueClassRewrites(): Unit = same(
    """class Meter(val underlying: Double) extends AnyVal {
      |  def +(m: Meter): Meter = new Meter(underlying + m.underlying)
      |  def same(m: Meter): Boolean = this == m
      |}
      |class Wrap[A](val a: A) extends AnyVal
      |object A {
      |  def unbox(d: Double): Double = new Meter(d).underlying
      |  def nested(d: Double): Double = new Meter(new Meter(d).underlying).underlying
      |  def compare(a: Double, b: Double): Boolean = new Meter(a) == new Meter(b) && new Meter(a) != new Meter(b)
      |  def generic(s: String): String = new Wrap(s).a
      |  def sum(xs: List[Meter]): Meter = xs.foldLeft(new Meter(0))(_ + _)
      |  def cast(x: AnyRef): String = x.asInstanceOf[String].asInstanceOf[String]
      |  def lambda(d: Double): () => Double = () => (new Meter(d) + new Meter(1)).underlying
      |  class Inner { def m(x: Meter) = x.underlying; def l = { class Local { def k(x: Meter) = new Meter(x.underlying) == x }; new Local } }
      |  def opt(m: Option[Meter]): Double = m.map(_.underlying).getOrElse(0d)
      |}
      |""".stripMargin)
}
