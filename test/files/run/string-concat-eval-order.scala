//> using jvm 9+

import scala.tools.partest.DirectTest
import scala.reflect.internal.util.ScalaClassLoader

// An operand of a string concatenation is converted to a string before the next operand is
// evaluated, whether the concatenation is compiled to `StringBuilder` calls or to an
// `invokedynamic` of `StringConcatFactory` (`-release 9` and up).
//
// `tick()` advances a counter that every mutable operand prints, so a correct line counts up
// from 0, and a line that converts its operands too late repeats the final count.
object Test extends DirectTest {
  // more argument slots than one `makeConcatWithConstants` call accepts (200)
  val manyOperands = (0 to 100).map(_ => "cell").mkString(" + tick() + ")

  def code = s"""
    class Cell { override def toString = Main.count.toString }
    final class VC(val cell: Cell) extends AnyVal { override def toString = cell.toString }
    class Thrower { override def toString: String = throw new RuntimeException("toString") }

    object Main {
      var count = 0
      val sb = new java.lang.StringBuilder
      def tick(): String = { count += 1; sb.setLength(0); sb.append(count); "," }
      def show(label: String)(concat: => String): Unit = {
        count = 0; sb.setLength(0); sb.append(count)
        println(label + ": " + concat)
      }

      def main(args: Array[String]): Unit = {
        val cell = new Cell
        val any: Any = cell
        val vc = new VC(cell)
        val cs: CharSequence = sb

        show("Cell")(""  + cell + tick() + cell + tick() + cell)
        show("Any")(""   + any  + tick() + any  + tick() + any)
        show("VC")(""    + vc   + tick() + vc   + tick() + vc)
        show("StringBuilder")("" + sb + tick() + sb + tick() + sb)
        show("CharSequence")(""  + cs + tick() + cs + tick() + cs)
        show("interpolator")(s"$$cell$${tick()}$$cell$${tick()}$$cell")
        show("201 operands")("" + $manyOperands)

        // operands that cannot change once loaded
        var s = "0"
        val one: Integer = 1
        val nul: Null = null
        show("String var")("" + s + { s = "1"; "," } + s)
        show("primitives, boxes, null")("" + 0 + "," + one + "," + 2L + "," + '3' + "," + nul)

        // a failing conversion prevents the evaluation of the operands after it
        show("Thrower") {
          try "" + new Thrower + tick()
          catch { case e: RuntimeException => "threw, ticks = " + count }
        }
      }
    }
  """

  override def show(): Unit =
    for (release <- List("8", "9")) {
      println(s"-release $release")
      val out = (testOutput / s"release-$release").createDirectory()
      assert(compile("-release", release, "-d", out.path))
      ScalaClassLoader.fromURLs(Seq(out.toURL), getClass.getClassLoader).run("Main", Nil)
    }
}
