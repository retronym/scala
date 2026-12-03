//> using options -Xasync

import scala.tools.testkit.async.Async._
import scala.concurrent.{ExecutionContext, Future}

object Test {
  def f(i: Int)(implicit ec: ExecutionContext): Future[Int] = Future(i)

  // Flagged: locals defined in a loop body that contains an await, referred to from a closure.
  def valInFunction(implicit ec: ExecutionContext) = async {
    val fs = collection.mutable.ListBuffer[() => Int]()
    var i = 0
    while (i < 3) {
      val x = i * 10
      await(f(i))
      fs += (() => x)
      i += 1
    }
    fs.map(_())
  }
  def valInByNameArg(implicit ec: ExecutionContext) = async {
    val fs = collection.mutable.ListBuffer[Future[Int]]()
    var i = 0
    while (i < 3) {
      val x = i * 10
      fs += Future(x)
      await(f(i))
      i += x * 0 + 1
    }
    fs.toList
  }
  def varInFunction(implicit ec: ExecutionContext) = async {
    val fs = collection.mutable.ListBuffer[() => Int]()
    var i = 0
    while (i < 3) {
      var x = i
      await(f(i))
      fs += (() => { x += 1; x })
      i += 1
    }
    fs.map(_())
  }
  def valInLocalClass(implicit ec: ExecutionContext) = async {
    val cs = collection.mutable.ListBuffer[AnyRef]()
    var i = 0
    while (i < 3) {
      val x = i * 10
      await(f(i))
      class C { override def toString = x.toString }
      cs += new C
      i += 1
    }
    cs.toList
  }
  def valInLocalObject(implicit ec: ExecutionContext) = async {
    val cs = collection.mutable.ListBuffer[AnyRef]()
    var i = 0
    while (i < 3) {
      val x = i * 10
      await(f(i))
      object O { override def toString = x.toString }
      cs += O
      i += 1
    }
    cs.toList
  }
  def valInLocalMethod(implicit ec: ExecutionContext) = async {
    val fs = collection.mutable.ListBuffer[() => Int]()
    var i = 0
    while (i < 3) {
      val x = i * 10
      await(f(i))
      def m = x
      fs += (() => m)
      i += 1
    }
    fs.map(_())
  }

  def lazyValAndObjectInFunction(implicit ec: ExecutionContext) = async {
    val fs = collection.mutable.ListBuffer[() => Any]()
    var i = 0
    while (i < 3) {
      lazy val l = i * 10
      object O { val n = i }
      await(f(i))
      fs += (() => l)
      fs += (() => O)
      i += 1
    }
    fs.map(_())
  }

  // Not flagged: `x` is defined after the last await of the iteration and only used in that state, so it stays a local.
  def valAfterAwait(implicit ec: ExecutionContext) = async {
    val fs = collection.mutable.ListBuffer[() => Int]()
    var i = 0
    while (i < 3) {
      val x = await(f(i))
      fs += (() => x)
      i += 1
    }
    fs.map(_())
  }

  // Not flagged: the same shapes outside a loop.
  def noLoop(implicit ec: ExecutionContext) = async {
    val x = await(f(1))
    var y = 2
    await(f(2))
    class C { override def toString = (x + y).toString }
    object O { override def toString = x.toString }
    def m = x
    lazy val l = x
    List(() => l, () => x, () => { y += 1; y }, () => m, () => new C, () => O)
  }

  // Not flagged: a var declared before the loop is shared by all iterations either way.
  def varBeforeLoop(implicit ec: ExecutionContext) = async {
    val fs = collection.mutable.ListBuffer[() => Int]()
    var x = 0
    var i = 0
    while (i < 3) {
      x = await(f(i))
      fs += (() => x)
      i += 1
    }
    fs.map(_())
  }

  // Not flagged: a loop with no await.
  def loopWithoutAwait(implicit ec: ExecutionContext) = async {
    val fs = collection.mutable.ListBuffer[() => Int]()
    val n = await(f(3))
    var i = 0
    while (i < n) {
      val x = i
      var y = i
      class C { override def toString = x.toString }
      def m = x
      lazy val l = x
      object O { val n = x }
      fs += (() => x + y + m + l + O.n)
      fs += (() => new C().hashCode)
      i += 1
    }
    fs.map(_())
  }
}
