package scala.tools.nsc.flat

import org.junit.Assert._
import org.junit.Test

import scala.tools.testkit.BytecodeTesting

/** Uncurry on rows, as the first phase of `-Yflat-window-pre`: the same bytecode as the tree phase for each kind of rewrite, with the node-by-node check. */
class FlatUnCurryTest {
  def compile(code: String, flags: String, java: List[(String, String)] = Nil) = {
    val compiler = BytecodeTesting.newCompiler(extraArgs = flags)
    compiler.compileToBytes(code, java, allowMessage = _.severity.toString != "ERROR")
      .sortBy(_._1).map { case (n, bs) => (n, bs.toList) }
  }

  def same(code: String, java: List[(String, String)] = Nil): Unit =
    for (spec <- List("-no-specialization", "")) {
      val tree = compile(code, spec, java)
      for (f <- List("", "-Yflat-check", "-Yflat-window7 -Yflat-check", "-Yflat-window7 -Yflat-phase-major -Yflat-check", "-Yflat-window-pre-from:fields -Yflat-check"))
        assertEquals(s"$spec $f", tree, compile(code, s"$spec -Yflat-window-pre $f", java))
    }

  @Test def curriedApplication(): Unit = same(
    """class C {
      |  def add(a: Int)(b: Int)(c: Int) = a + b + c
      |  def use = add(1)(2)(3) + add(4)(5)(6)
      |  def poly[T](t: T)(f: T => Int) = f(t)
      |  def usePoly = poly("x")(_.length)
      |}
      |""".stripMargin)

  @Test def byNameArgument(): Unit = same(
    """class C {
      |  def lzy(x: => Int) = x + x
      |  def twice(n: Int)(x: => String) = x * n
      |  var k = 0
      |  def use = lzy { k += 1; k } + twice(2)("a").length
      |  def forward(y: => Int) = lzy(y)
      |}
      |""".stripMargin)

  @Test def byNameParameterField(): Unit = same(
    """class C(thunk: => Int) { def get = thunk + 1 }
      |class D(t: => String) { lazy val v = t; def again = t }
      |""".stripMargin)

  @Test def varargs(): Unit = same(
    """class C {
      |  def sum(xs: Int*) = xs.sum
      |  def use = sum() + sum(1) + sum(1, 2, 3) + sum(List(4, 5): _*)
      |  def gen[T](ts: T*) = ts.length
      |  def useGen = gen("a", "b") + gen[Int]()
      |  def java = String.format("%s %s", "a", "b")
      |  @annotation.varargs def jv(xs: String*) = xs.mkString
      |}
      |""".stripMargin)

  @Test def defaultArgument(): Unit = same(
    """class C {
      |  def f(a: Int = 1, b: String = "b")(c: Int = a + 1) = a + b + c
      |  def use = f()() + f(b = "x")(3)
      |}
      |class D(val x: Int = 4, y: String = "y") { def g(z: Int = x) = z }
      |""".stripMargin)

  @Test def nullaryCall(): Unit = same(
    """class C {
      |  def n = 1
      |  def e() = 2
      |  object M { def m = 3 }
      |  def use = n + e() + e + M.m + this.n
      |  final val K = 5
      |  def k: Int = 6
      |  def poly[T]: List[T] = Nil
      |  def usePoly = poly[Int].length
      |}
      |""".stripMargin)

  @Test def localMethod(): Unit = same(
    """class C {
      |  def outer(i: Int) = {
      |    def inner(j: Int)(k: Int) = i + j + k
      |    def nullary = inner(1)(2)
      |    lazy val z = nullary * 2
      |    object L { def l = z }
      |    inner(3)(4) + nullary + L.l
      |  }
      |}
      |""".stripMargin)

  @Test def lambda(): Unit = same(
    """class C {
      |  val f = (x: Int) => x + 1
      |  def g(xs: List[Int]) = xs.map(_ * 2).filter(x => x > f(x)).foldLeft(0)(_ + _)
      |  def nested = (a: Int) => (b: Int) => a + b
      |  def sam: Runnable = () => println("r")
      |  class Inner(h: Int => Int) { def this() = this(x => x * 3) }
      |}
      |""".stripMargin)

  @Test def tryInArgumentPosition(): Unit = same(
    """class C {
      |  def f(a: Int, b: Int) = a + b
      |  def use(s: String) = f(1, try s.toInt catch { case _: NumberFormatException => 0 })
      |  def fin(s: String) = f(2, try s.length finally println("x"))
      |  def lam = (s: String) => f(3, try s.toInt catch { case _: Exception => -1 })
      |}
      |""".stripMargin)

  @Test def nonLocalReturn(): Unit = same(
    """class C {
      |  def find(xs: List[Int]): Int = { xs.foreach(x => if (x > 2) return x); -1 }
      |  def local(xs: List[Int]): Int = { def g(y: Int): Int = { if (y > 0) return y; 0 }; xs.map(g).sum }
      |  def byName(b: Boolean): Int = { Option(1).getOrElse(return 2) }
      |}
      |""".stripMargin)

  /** Local curried methods with dependent parameter types, redone whole, as in pos/t9442. */
  @Test def dependentParameterTypes(): Unit = same(
    """trait Ctx { trait Tree }
      |trait Lst[+A] { def zip[A1 >: A, B](that: Lst[B]): Nothing }
      |class C[@specialized(Int) T] {
      |  def moo(t: T) = {
      |    def foo1(c: Ctx)(l: Lst[c.Tree]) = l zip l
      |    def foo2(c: Ctx)(l: Lst[c.Tree]*) = l(0) zip l(1)
      |    def foo3(c: Ctx)(l: => Lst[c.Tree]) = l zip l
      |    ???
      |  }
      |}
      |""".stripMargin)

  /** A Java varargs call in a template expression's lambda: its array's class tag is found by a typer the redone subtree gets, as in pos/t2413. */
  @Test def javaVarargsClassTag(): Unit = same(
    """import pack.TestJava
      |class Foo extends TestJava {
      |  for (a <- 1 to 4; anotherVal = repeatParam("1", "2", "3")) yield anotherVal
      |}
      |""".stripMargin,
    List(("package pack; public class TestJava { protected String repeatParam(String ... items) { return \"nothing\"; } }", "TestJava.java")))

  /** One parameter list whose type mentions an enclosing method's parameter: the tree phase gives it a new type and a cast, as in run/t7375b. */
  @Test def dependentSingleParameterList(): Unit = same(
    """import scala.reflect.macros.blackbox.Context
      |object Macros {
      |  def impl(c: Context) = {
      |    import c.universe._
      |    def test[T: c.TypeTag] = c.typeOf[T]
      |    List(test[Int], test[String])
      |  }
      |}
      |""".stripMargin)

  /** A method whose result type is a constant type behind an alias gets a literal body, as in run/t10768. */
  @Test def constantResultBehindAlias(): Unit = same(
    """object A {
      |  type Id[T] = T
      |  def foo(x: Int): Id[x.type] = x
      |  val res0 = foo(1)
      |  def use = res0 + 1
      |}
      |object B { def p = A.res0; def q() = A.res0 }
      |""".stripMargin)

  /** Lambdas whose bodies are lifted on rows: parameters swapped for the lifted method's, definitions moved to it, `this` of a static object replaced. */
  @Test def lambdaShapes(): Unit = same(
    """object O {
      |  def arities(xs: List[Int]) = xs.map(x => x + 1).foldLeft(0)((a, b) => a + b) + (() => 3).apply()
      |  def self(xs: List[Int]) = xs.map(x => x + this.hashCode + O.hashCode)
      |  def owned(xs: List[Int]) = xs.filter { y => val z = y * 2; def g(q: Int) = q + z; lazy val l = g(y); l > 3 }
      |  def nested(xss: List[List[Int]]) = xss.map(ys => ys.map(y => ys.size + y).map(z => (w: Int) => z + w))
      |  def generic[A](xs: List[A]) = xs.map((a: A) => (a, a)).map { case (p, q) => p == q }
      |  def objects(xs: List[Int]) = xs.map { x => object L { val v = x }; class K { def k = x }; L.v + new K().k }
      |  def matches(xs: List[Option[Int]]) = xs.collect { case Some(x) if x > 0 => x }
      |  def tries(xs: List[String]) = xs.map(s => try s.toInt catch { case _: NumberFormatException => 0 })
      |}
      |class C(k: Int) {
      |  var count = 0
      |  def outer(xs: List[Int]) = xs.map(x => x + k).foreach(x => count += x)
      |  def sam: Runnable = () => println(k)
      |  def specialized: Int => Int = i => i * k
      |  def inner = { object Inner { val v = 1 }; (i: Int) => Inner.v + i }
      |  def placeholders(xs: List[Int]) = xs.map(x => Option(x).getOrElse(k)).map(x => List(x, k))
      |  def nonLocal(xs: List[Int]): Int = { xs.foreach(x => if (x > k) return x); 0 }
      |}
      |trait T { def ts = List(1).map(_ + 1) }
      |""".stripMargin)

  /** Lambdas lifted on rows holding what scalac's transformer still rewrites: by-name and varargs arguments, by-name references, a lifted try, and lambdas it expands or unwraps. */
  @Test def lambdaPlaceholdersInside(): Unit = same(
    """object O {
      |  def lzy(x: => Int) = x
      |  def all(xs: Int*) = xs.sum
      |  def byName(xs: List[Int]) = xs.map { x => val y = x + 1; lzy { val z = y + x; z + this.hashCode } }
      |  def varargs(xs: List[Int]) = xs.map(x => all(x, x + 1, O.hashCode))
      |  def nestedByName(xs: List[Int]) = xs.map(x => lzy(xs.map(y => lzy(x + y)).sum))
      |  def ref(t: => Int) = List(1).map(x => () => t).map(f => lzy(f()))
      |  def tries(xs: List[String]) = xs.map(s => s.length + (try s.toInt catch { case _: NumberFormatException => 0 }))
      |  def sam(xs: List[Int]) = xs.map { x => val r: Runnable = () => println(x); r }
      |  def seq(xs: List[Int]) = xs.map(x => all(xs.map(_ + x): _*))
      |}
      |class C(k: Int) {
      |  def lzy(x: => Int) = x
      |  def inner(xs: List[Int]) = xs.map { x => object L { def v = lzy(x + k) }; class K { def w = lzy(x) }; L.v + new K().w }
      |  def defs(xs: List[Int]) = xs.map { x => def d(i: Int) = i + x; lzy(d(k)) }
      |  def eta(t: => String) = List(1).map(_ => t)
      |}
      |""".stripMargin)
}
