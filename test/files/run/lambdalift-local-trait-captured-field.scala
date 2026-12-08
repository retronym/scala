// A local trait and a class that mixes it in both capture the same local.
// LambdaLift used to give the class's proxy field the same name as the field
// Mixin adds for the trait's captured value, so the class had a duplicate field.
//
// Each result names the method body that ran and the captured values it read:
// `T.t(k)` is the body of `T.t` reading the captured `k`. A proxy that was never
// initialized shows up as `null`.

import scala.language.reflectiveCalls

object Test {
  def checkCapturedVal(k: String) = {
    trait T { def m(x: String): String; def t = s"T.t($k)" }
    val a: T = new T { def m(x: String) = s"anon.m($x, $k)" }
    check((a.m("x"), a.t), ("anon.m(x, k)", "T.t(k)"))
  }

  def checkCapturedVar(k0: String) = {
    var k = k0
    var s = "s"
    trait T { def m(x: String): String; def bump() = { k += "+"; s += "!" }; def t = s"T.t($k, $s)" }
    val a: T = new T { def m(x: String) = { k += x; s += "?"; s"anon.m($k, $s)" } }
    a.bump()
    check((a.m("x"), a.t, s"capturedVar($k, $s)"), ("anon.m(k+x, s!?)", "T.t(k+x, s!?)", "capturedVar(k+x, s!?)"))
  }

  def checkCapturedLazyByNameAndDef(k: String, n: => String) = {
    lazy val l = s"l($k)"
    def d = s"d($k, $l)"
    trait T { def m(x: String): String; def t = s"T.t($l, $d, $n)" }
    val a: T = new T { def m(x: String) = s"anon.m($x, $l, $d, $n)" }
    check((a.m("x"), a.t), ("anon.m(x, l(k), d(k, l(k)), n)", "T.t(l(k), d(k, l(k)), n)"))
  }

  def checkTwoCaptured(k: String, j: String) = {
    trait T { def m(x: String): String; def t = s"T.t($k, $j)" }
    val a: T = new T { def m(x: String) = s"anon.m($x, $k, $j)" }
    check((a.m("x"), a.t), ("anon.m(x, k, j)", "T.t(k, j)"))
  }

  def checkNestedTraits(k: String) = {
    trait T1 { def t1 = s"T1.t1($k)" }
    trait T2 extends T1 { def t2 = s"T2.t2($k)" }
    trait T3 { def t3 = s"T3.t3($k)" }
    val a = new T2 with T3 { def m = s"anon.m($k, $t1, $t2, $t3)" }
    check(a.m, "anon.m(k, T1.t1(k), T2.t2(k), T3.t3(k))")
  }

  def checkNamedClass(k: String) = {
    trait T { def t = s"T.t($k)" }
    class C(x: String) extends T { def m = s"C.m($x, $k, $t)" }
    class D extends C("x") with T { def n = s"D.n($k, $m)" }
    check((new C("x").m, new D().n), ("C.m(x, k, T.t(k))", "D.n(k, C.m(x, k, T.t(k)))"))
  }

  def checkAbstractClassWithTrait(k: String) = {
    trait T { def t = s"T.t($k)" }
    abstract class A extends T { def am = s"A.am($k)" }
    val a = new A { def m = s"anon.m($k, $am, $t)" }
    check(a.m, "anon.m(k, A.am(k), T.t(k))")
  }

  def checkSamLiteral(k: String) = {
    trait T { def m(x: String): String; def t = s"T.t($k)" }
    val a: T = (x: String) => s"sam.m($x, $k)"
    check((a.m("x"), a.t), ("sam.m(x, k)", "T.t(k)"))
  }

  def checkExtendedTwice(k: String) = {
    trait T { def t = s"T.t($k)" }
    val a = new T { def m = s"anon1.m($k, $t)" }
    val b = new T { def m = s"anon2.m($k, $t)" }
    check((a.m, b.m), ("anon1.m(k, T.t(k))", "anon2.m(k, T.t(k))"))
  }

  def checkGeneric[A](k: A, f: A => String) = {
    trait T { def kk: A = k; def t = s"T.t($k)" }
    val a = new T { def m = s"anon.m(${f(k)}, ${f(kk)}, $t)" }
    check(a.m, "anon.m(K, K, T.t(k))")
  }

  // scala/bug#10036
  def checkLocalObject(k: String) = {
    trait T { def t = s"T.t($k)" }
    object O extends T { def m = s"O.m($k, $t)" }
    check(O.m, "O.m(k, T.t(k))")
  }

  // scala/bug#5252
  def checkCaseClass(k0: String) = {
    var k = k0
    trait T { def bump() = { k += "+"; s"T.bump($k)" } }
    case class C(parent: T) extends T { def m = s"C.m($k, ${bump()}, $k)" }
    check(C(null).copy().m, "C.m(k, T.bump(k+), k+)")
  }

  def checkOnlyInTrait(k: String) = {
    trait T { def t = s"T.t($k)" }
    val a = new T { def m = s"anon.m($t)" }
    check(a.m, "anon.m(T.t(k))")
  }

  def checkOnlyInClass(k: String) = {
    trait T { def m: String }
    val a = new T { def m = s"anon.m($k)" }
    check(a.m, "anon.m(k)")
  }

  def checkSerialized(k: String) = {
    trait T extends Serializable { def t = s"T.t($k)" }
    val a = new T { def m = s"anon.m($k, $t)" }
    val bos = new java.io.ByteArrayOutputStream
    val oos = new java.io.ObjectOutputStream(bos)
    oos.writeObject(a)
    oos.close()
    val ois = new java.io.ObjectInputStream(new java.io.ByteArrayInputStream(bos.toByteArray))
    val b = ois.readObject().asInstanceOf[T { def m: String }]
    check((a.m, b.m), ("anon.m(k, T.t(k))", "anon.m(k, T.t(k))"))
  }

  def checkOverrideCapturing(k: String) = {
    trait T { def t = s"T.t($k)" }
    class C extends T { override def t = s"C.t($k)" }
    val a: T = new C
    check(a.t, "C.t(k)")
  }

  def checkOverrideViaAbstractMember(k: String) = {
    trait T { def t = s"T.t($k)"; def other: String }
    class C extends T { override def t = other; def other = s"C.other($k)" }
    val a: T = new C
    check(a.t, "C.other(k)")
  }

  def check(got: Any, expected: Any): Unit =
    assert(got == expected, s"got $got, expected $expected")

  def main(args: Array[String]): Unit = {
    checkCapturedVal("k")
    checkCapturedVar("k")
    checkCapturedLazyByNameAndDef("k", "n")
    checkTwoCaptured("k", "j")
    checkNestedTraits("k")
    checkNamedClass("k")
    checkAbstractClassWithTrait("k")
    checkSamLiteral("k")
    checkExtendedTwice("k")
    checkGeneric[String]("k", _.toUpperCase)
    checkLocalObject("k")
    checkCaseClass("k")
    checkOnlyInTrait("k")
    checkOnlyInClass("k")
    checkSerialized("k")
    checkOverrideCapturing("k")
    checkOverrideViaAbstractMember("k")
  }
}
