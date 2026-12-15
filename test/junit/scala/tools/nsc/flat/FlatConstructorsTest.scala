package scala.tools.nsc.flat

import org.junit.Assert._
import org.junit.Test

import scala.tools.testkit.BytecodeTesting

import Tags._

class FlatConstructorsTest {
  @Test def membersSelect(): Unit = {
    val b = new FlatBuf(4)
    val m = new Members(1)
    for (name <- List("a", "b", "c", "d")) { m.init(b, b.n); b.leaf(DEFDEF, null, null, name, null) }
    m.select(Array(3, 0, 2), 3)
    assertEquals(List("d", "a", "c"), List.tabulate(m.count)(k => m.buf(k).aux(m.start(k))))
    assertTrue(m.changed)
    assertThrows[IllegalArgumentException](m.select(Array(0, 0), 2))
    assertThrows[IllegalArgumentException](m.select(Array(0, 1, 2, 3), 4))
  }

  private def assertThrows[T <: Throwable](body: => Unit)(implicit ct: reflect.ClassTag[T]): Unit =
    try { body; fail(s"expected ${ct.runtimeClass.getName}") } catch { case t: Throwable if ct.runtimeClass.isInstance(t) => }

  /** `if (x eq null) throw null else { this.f = x; () }`, in rows that have no original trees. */
  @Test def importNewRows(): Unit = {
    val g = BytecodeTesting.newCompiler().global
    import g._, definitions._
    new Run
    val ft = new FlatTrees { val global: g.type = g }
    val c = rootMirror.RootClass.newClass(TypeName("C"))
    val f = c.newValue(TermName("f")).setInfo(ObjectTpe)
    val x = NoSymbol.newValueParameter(TermName("x")).setInfo(ObjectTpe)
    val pos = scala.reflect.internal.util.Position.offset(scala.reflect.internal.util.NoSourceFile, 7)
    val b = new FlatBuf(4)
    b.open(IF, null, UnitTpe, null, pos)
    b.open(APPLY, null, BooleanTpe, null, null)
    b.open(SELECT, Object_eq, ObjectTpe.memberType(Object_eq), Object_eq.name, null); b.leaf(IDENT, x, ObjectTpe, null, null); b.close()
    b.leaf(LITERAL, null, ConstantType(Constant(null)), Constant(null), null)
    b.close()
    b.open(THROW, null, NothingTpe, null, null); b.leaf(LITERAL, null, ThrowableTpe, Constant(null), null); b.close()
    b.open(BLOCK, null, UnitTpe, null, null)
    b.open(ASSIGN, null, UnitTpe, null, null)
    b.open(SELECT, f, ObjectTpe, f.name, null); b.leaf(THIS, c, c.thisType, null, null); b.close()
    b.leaf(IDENT, x, ObjectTpe, null, null)
    b.close()
    b.leaf(LITERAL, null, UnitTpe, Constant(()), null)
    b.close()
    b.close()
    b.leaf(EMPTY, null, null, null, null)

    val t = ft.importTree(b, 0)
    t match {
      case If(Apply(Select(cx @ Ident(_), _), List(Literal(Constant(null)))), Throw(Literal(Constant(null))), Block(List(Assign(Select(th: This, _), Ident(_))), Literal(Constant(())))) =>
        assertSame(x, cx.symbol); assertSame(c, th.symbol)
      case _ => fail(showRaw(t))
    }
    assertTrue(t.forAll(s => s.pos == pos))
    assertTrue(t.forAll(s => s.tpe ne null))
    assertEquals(UnitTpe, t.tpe)
    assertSame(EmptyTree, ft.importTree(b, b.size(0)))
    // Kinds that importTree builds itself, and rows with an original tree, are not importNew's.
    assertNull(ft.importNew(b, 1))
  }

  /** Classes that exercise each part of the flat constructors, and some that fall back, compile as with the tree phase. */
  @Test def sameBytecode(): Unit = {
    val code =
      """class P(val a: Int, b: String, var c: Long) {
        |  val d = b.length + a
        |  println(d)
        |  def e = c
        |  class Inner(i: Int) { val j = i + a; def k = P.this }
        |  final class Final { def m = 1 }
        |}
        |trait T { val t = 1; var u = "u"; println(t) }
        |class Q(x: Int) extends P(x, "q", 2L) with T { @volatile var v = x }
        |object App1 extends App { val z = 1 }
        |class Early extends { val e = 1 } with T
        |class Spec[@specialized(Int) A](val a: A) { val b = a }
        |class Rets(s: String) { val f = (y: Int) => s.length + y; val g = try s.toInt catch { case _: Exception => 0 } }
        |""".stripMargin
    def compile(flags: String) = {
      val compiler = BytecodeTesting.newCompiler(extraArgs = flags)
      compiler.compileToBytes(code, allowMessage = i => i.severity.toString != "ERROR" && !i.msg.contains("mismatch in"))
        .sortBy(_._1).map { case (n, bs) => (n, bs.toList) }
    }
    val tree = compile("")
    assertEquals(tree, compile("-Yflat-constructors -Yflat-check"))
    assertEquals(tree, compile("-Yflat-constructors"))
  }
}
