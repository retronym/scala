// A local trait and a class that mixes it in both capture the same local.
// LambdaLift used to give the class's proxy field the same name as the field
// Mixin adds for the trait's captured value, so the class had a duplicate field.
//
// Each result names the method body that ran and the captured values it read:
// `T.t(k)` is the body of `T.t` reading the captured `k`. A proxy that was never
// initialized shows up as `null`.

import scala.language.reflectiveCalls

object Test {
  def capturedVal(k: String) = {
    trait T { def m(x: String): String; def t = s"T.t($k)" }
    val a: T = new T { def m(x: String) = s"anon.m($x, $k)" }
    (a.m("x"), a.t)
  }

  def capturedVar(k0: String) = {
    var k = k0
    var s = "s"
    trait T { def m(x: String): String; def bump() = { k += "+"; s += "!" }; def t = s"T.t($k, $s)" }
    val a: T = new T { def m(x: String) = { k += x; s += "?"; s"anon.m($k, $s)" } }
    a.bump()
    (a.m("x"), a.t, s"capturedVar($k, $s)")
  }

  def capturedLazyByNameAndDef(k: String, n: => String) = {
    lazy val l = s"l($k)"
    def d = s"d($k, $l)"
    trait T { def m(x: String): String; def t = s"T.t($l, $d, $n)" }
    val a: T = new T { def m(x: String) = s"anon.m($x, $l, $d, $n)" }
    (a.m("x"), a.t)
  }

  def twoCaptured(k: String, j: String) = {
    trait T { def m(x: String): String; def t = s"T.t($k, $j)" }
    val a: T = new T { def m(x: String) = s"anon.m($x, $k, $j)" }
    (a.m("x"), a.t)
  }

  def nestedTraits(k: String) = {
    trait T1 { def t1 = s"T1.t1($k)" }
    trait T2 extends T1 { def t2 = s"T2.t2($k)" }
    trait T3 { def t3 = s"T3.t3($k)" }
    val a = new T2 with T3 { def m = s"anon.m($k, $t1, $t2, $t3)" }
    a.m
  }

  def namedClass(k: String) = {
    trait T { def t = s"T.t($k)" }
    class C(x: String) extends T { def m = s"C.m($x, $k, $t)" }
    class D extends C("x") with T { def n = s"D.n($k, $m)" }
    (new C("x").m, new D().n)
  }

  def abstractClassWithTrait(k: String) = {
    trait T { def t = s"T.t($k)" }
    abstract class A extends T { def am = s"A.am($k)" }
    val a = new A { def m = s"anon.m($k, $am, $t)" }
    a.m
  }

  def samLiteral(k: String) = {
    trait T { def m(x: String): String; def t = s"T.t($k)" }
    val a: T = (x: String) => s"sam.m($x, $k)"
    (a.m("x"), a.t)
  }

  def extendedTwice(k: String) = {
    trait T { def t = s"T.t($k)" }
    val a = new T { def m = s"anon1.m($k, $t)" }
    val b = new T { def m = s"anon2.m($k, $t)" }
    (a.m, b.m)
  }

  def generic[A](k: A, f: A => String) = {
    trait T { def kk: A = k; def t = s"T.t($k)" }
    val a = new T { def m = s"anon.m(${f(k)}, ${f(kk)}, $t)" }
    a.m
  }

  // scala/bug#10036
  def localObject(k: String) = {
    trait T { def t = s"T.t($k)" }
    object O extends T { def m = s"O.m($k, $t)" }
    O.m
  }

  // scala/bug#5252
  def caseClass(k0: String) = {
    var k = k0
    trait T { def bump() = { k += "+"; s"T.bump($k)" } }
    case class C(parent: T) extends T { def m = s"C.m($k, ${bump()}, $k)" }
    C(null).copy().m
  }

  def onlyInTrait(k: String) = {
    trait T { def t = s"T.t($k)" }
    val a = new T { def m = s"anon.m($t)" }
    a.m
  }

  def onlyInClass(k: String) = {
    trait T { def m: String }
    val a = new T { def m = s"anon.m($k)" }
    a.m
  }

  def serialized(k: String) = {
    trait T extends Serializable { def t = s"T.t($k)" }
    val a = new T { def m = s"anon.m($k, $t)" }
    val bos = new java.io.ByteArrayOutputStream
    val oos = new java.io.ObjectOutputStream(bos)
    oos.writeObject(a)
    oos.close()
    val ois = new java.io.ObjectInputStream(new java.io.ByteArrayInputStream(bos.toByteArray))
    val b = ois.readObject().asInstanceOf[T { def m: String }]
    (a.m, b.m)
  }

  def overrideCapturing(k: String) = {
    trait T { def t = s"T.t($k)" }
    class C extends T { override def t = s"C.t($k)" }
    val a: T = new C
    a.t
  }

  def overrideViaAbstractMember(k: String) = {
    trait T { def t = s"T.t($k)"; def other: String }
    class C extends T { override def t = other; def other = s"C.other($k)" }
    val a: T = new C
    a.t
  }

  def check(got: Any, expected: Any): Unit =
    assert(got == expected, s"got $got, expected $expected")

  def main(args: Array[String]): Unit = {
    check(capturedVal("k"), ("anon.m(x, k)", "T.t(k)"))
    check(capturedVar("k"), ("anon.m(k+x, s!?)", "T.t(k+x, s!?)", "capturedVar(k+x, s!?)"))
    check(capturedLazyByNameAndDef("k", "n"), ("anon.m(x, l(k), d(k, l(k)), n)", "T.t(l(k), d(k, l(k)), n)"))
    check(twoCaptured("k", "j"), ("anon.m(x, k, j)", "T.t(k, j)"))
    check(nestedTraits("k"), "anon.m(k, T1.t1(k), T2.t2(k), T3.t3(k))")
    check(namedClass("k"), ("C.m(x, k, T.t(k))", "D.n(k, C.m(x, k, T.t(k)))"))
    check(abstractClassWithTrait("k"), "anon.m(k, A.am(k), T.t(k))")
    check(samLiteral("k"), ("sam.m(x, k)", "T.t(k)"))
    check(extendedTwice("k"), ("anon1.m(k, T.t(k))", "anon2.m(k, T.t(k))"))
    check(generic[String]("k", _.toUpperCase), "anon.m(K, K, T.t(k))")
    check(localObject("k"), "O.m(k, T.t(k))")
    check(caseClass("k"), "C.m(k, T.bump(k+), k+)")
    check(onlyInTrait("k"), "anon.m(T.t(k))")
    check(onlyInClass("k"), "anon.m(k)")
    check(serialized("k"), ("anon.m(k, T.t(k))", "anon.m(k, T.t(k))"))
    check(overrideCapturing("k"), "C.t(k)")
    check(overrideViaAbstractMember("k"), "C.other(k)")
  }
}
