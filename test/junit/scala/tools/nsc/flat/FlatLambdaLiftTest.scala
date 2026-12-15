package scala.tools.nsc.flat

import org.junit.Assert._
import org.junit.Test

import scala.tools.testkit.BytecodeTesting

class FlatLambdaLiftTest {
  /** A block whose expression is a local method, as specialization leaves one, loses that expression to the lift. */
  @Test def liftedBlockExpression(): Unit = {
    val code =
      """object A {
        |  def toObjectArray(src: AnyRef): Array[Object] = {
        |    def copy[@specialized T <: AnyVal](src: Array[T]): Array[Object] = { val dest = new Array[Object](src.length); dest }
        |    (src: @unchecked) match {
        |      case x: Array[AnyRef] => x
        |      case x: Array[Int] => copy(x)
        |      case null => throw new NullPointerException
        |    }
        |  }
        |}
        |""".stripMargin
    def compile(flags: String) = {
      val compiler = BytecodeTesting.newCompiler(extraArgs = flags)
      compiler.compileToBytes(code, allowMessage = _.severity.toString != "ERROR").sortBy(_._1).map { case (n, bs) => (n, bs.toList) }
    }
    val tree = compile("")
    assertEquals(tree, compile("-Yflat-lambdalift -Yflat-check"))
    assertEquals(tree, compile("-Yflat-lambdalift"))
    assertEquals(tree, compile("-Yflat-window6 -Yflat-check"))
    assertEquals(tree, compile("-Yflat-window6"))
  }
}
