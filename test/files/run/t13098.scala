//> using jvm 17+

// `Random.between` draws the same values as the JDK's bounded `nextDouble(origin, bound)`
// and `nextFloat(origin, bound)`, which arrived in JDK 17 and so can't be called directly.
object Test {
  val seeds = new java.util.Random(13098)

  def edgeDoubles = List(Double.MaxValue, Double.MinPositiveValue, 1.0, 1e308, Math.nextDown(Double.MaxValue)).flatMap(d => List(d, -d)) :+ 0.0
  def randomDouble(): Double = {
    val d = java.lang.Double.longBitsToDouble(seeds.nextLong())
    if (d.isNaN || d.isInfinite) randomDouble() else d
  }
  def edgeFloats = List(Float.MaxValue, Float.MinPositiveValue, 1.0f, 1e38f, Math.nextDown(Float.MaxValue)).flatMap(f => List(f, -f)) :+ 0.0f
  def randomFloat(): Float = {
    val f = java.lang.Float.intBitsToFloat(seeds.nextInt())
    if (f.isNaN || f.isInfinite) randomFloat() else f
  }

  def check[A](lo: A, hi: A)(sc: scala.util.Random => A, jdk: java.util.Random => A): Unit = {
    val seed = seeds.nextLong()
    val s = new scala.util.Random(seed)
    val j = new java.util.Random(seed)
    for (i <- 1 to 100) {
      val (a, b) = (sc(s), jdk(j))
      assert(a == b, s"between($lo, $hi), seed $seed, draw $i: $a != $b")
    }
  }

  def main(args: Array[String]): Unit = {
    val doubles = edgeDoubles ++ List.fill(150)(randomDouble()) ++ List.fill(50)((seeds.nextDouble() * 2 - 1) * Double.MaxValue)
    for (lo <- doubles; hi <- doubles if lo < hi)
      check(lo, hi)(_.between(lo, hi), _.nextDouble(lo, hi))
    val floats = edgeFloats ++ List.fill(150)(randomFloat()) ++ List.fill(50)((seeds.nextFloat() * 2 - 1) * Float.MaxValue)
    for (lo <- floats; hi <- floats if lo < hi)
      check(lo, hi)(_.between(lo, hi), _.nextFloat(lo, hi))
  }
}
