//> using options -Werror
//> using jvm 12+

import java.lang.constant.{Constable, ConstantDesc}

// Boxed numbers, characters and booleans implement `Constable`, the numeric ones `ConstantDesc` too.
object Test {
  def num(c: Constable)       = 5 == c     // no warn
  def desc(c: ConstantDesc)   = 5L == c    // no warn
  def char(c: Constable)      = 'a' == c   // no warn
  def bool(c: Constable)      = true == c  // no warn
  def numRev(c: Constable)    = c == 5     // no warn
  def unit(c: Constable)      = () == c    // warn, BoxedUnit is not Constable
}
