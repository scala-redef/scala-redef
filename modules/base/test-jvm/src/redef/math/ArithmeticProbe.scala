package redef.math

import redef.typeclass.FixedWidthInt

/** Separately compiled callers for the Mill task `redef.base.jvm.checkArithmetic`. */
object ArithmeticProbe:
  private inline def sat[A: FixedWidthInt](x: A, y: A): A = x +| y
  private inline def wrap[A: FixedWidthInt](x: A, y: A): A = ((x +% y) *% x) -% y.wrappingNegate

  def byteLiteral: Byte = sat[Byte](127, 1)
  def longLiteral: Long = sat[Long](Long.MaxValue, 1L)
  def shortSum(x: Short, y: Short): Short = sat(x, y)
  def intWrap(x: Int, y: Int): Int = wrap(x, y)
  def longWrap(x: Long, y: Long): Long = wrap(x, y)

  def importedIntWrap(x: Int, y: Int): Int =
    import redef.typeclass.Semiring.given
    wrap(x, y)
