package external

import redef.math.Arithmetic
import redef.typeclass.{FixedWidthInt, Ring}

object ShiftVisibility:
  def generic[A: FixedWidthInt](x: A): A = x <<| 1 // E008
  def owner(x: Int): Int = FixedWidthInt.intRing.<<|(x)(1) // E173
  def instance(x: Int): Int = Ring.intRing.<<|(x)(1) // E173
  def concrete(x: Int): Int = Arithmetic.<<|(x)(1) // E173
