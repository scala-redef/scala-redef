package external

import redef.math.Arithmetic
import redef.typeclass.{FixedWidthInt, Ring, Saturating}

object ShiftVisibility:
  def fixed[A: FixedWidthInt](x: A): A = x // E006
  def generic[A: Saturating](x: A): A = x <<| 1 // E008
  def owner(x: Int): Int = FixedWidthInt.intRing.<<|(x)(1) // E173
  def instance(x: Int): Int = Ring.intRing.<<|(x)(1) // E173
  def concrete(x: Int): Int = Arithmetic.<<|(x)(1) // E173

  def bound[A: redef.typeclass.Bitwise](x: A): A = x // E173
  def companion = redef.typeclass.Bitwise[Int] // E173
  def rotation(x: Byte): Byte = Ring.byteRing.rotateLeft(x)(1) // E173
  def shift(x: Short): Short = Saturating.shortRing.shiftRightSigned(x)(1) // E173
  def bits(x: Int): Int = FixedWidthInt.intRing.bitNot(x) // E173
  def count(x: Long): Int = Ring.longRing.leadingOnes(x) // E173

  import Ring.given
  def imported(x: Int): Int = x.rotateLeft(1) // E008
