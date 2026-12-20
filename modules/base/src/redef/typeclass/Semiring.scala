package redef.typeclass

import scala.caps.Pure

import redef.math.Arithmetic


/** Pure addition and multiplication with distinct identities. Multiplication distributes over addition. */
trait Semiring extends Pure:

  type Self

  def zero: Self
  def one: Self
  def plus(x: Self, y: Self): Self
  def times(x: Self, y: Self): Self

object Semiring:

  def apply[A: Semiring as s]: A is Semiring = s

  given intRing: FixedWidthInt:
    type Self = Int

    inline def bits: Int = 32
    inline def minValue: Int = Int.MinValue
    inline def maxValue: Int = Int.MaxValue
    inline def zero: Int = 0
    inline def one: Int = 1
    inline def plus(x: Int, y: Int): Int = x + y
    inline def times(x: Int, y: Int): Int = x * y
    inline def negate(x: Int): Int = -x
    override inline def minus(x: Int, y: Int): Int = x - y

    extension (x: Int)
      inline def +|(y: Int): Int = Arithmetic.+|(x)(y)
      inline def -|(y: Int): Int = Arithmetic.-|(x)(y)
      inline def *|(y: Int): Int = Arithmetic.*|(x)(y)
      inline def <<|(k: Int): Int = Arithmetic.<<|(x)(k)

  given longRing: FixedWidthInt:
    type Self = Long

    inline def bits: Int = 64
    inline def minValue: Long = Long.MinValue
    inline def maxValue: Long = Long.MaxValue
    inline def zero: Long = 0L
    inline def one: Long = 1L
    inline def plus(x: Long, y: Long): Long = x + y
    inline def times(x: Long, y: Long): Long = x * y
    inline def negate(x: Long): Long = -x
    override inline def minus(x: Long, y: Long): Long = x - y

    extension (x: Long)
      inline def +|(y: Long): Long = Arithmetic.+|(x)(y)
      inline def -|(y: Long): Long = Arithmetic.-|(x)(y)
      inline def *|(y: Long): Long = Arithmetic.*|(x)(y)
      inline def <<|(k: Int): Long = Arithmetic.<<|(x)(k)

  given bigIntRing: BigInt is Ring = Ring.fromNumeric[BigInt]

end Semiring


/** A semiring with additive inverses. */
trait Ring extends Semiring:

  def negate(x: Self): Self

  def minus(x: Self, y: Self): Self = plus(x, negate(y))

object Ring:

  def apply[A: Ring as r]: A is Ring = r

  /**
   * Opt in only when the arithmetic obeys the ring laws.
   */
  def fromNumeric[A](using n: Numeric[A]): A is Ring =
    new Ring {
      type Self = A

      def zero: A = n.zero
      def one: A = n.one
      def plus(x: A, y: A): A = n.plus(x, y)
      def times(x: A, y: A): A = n.times(x, y)
      def negate(x: A): A = n.negate(x)
    }

end Ring


/** Ring operations reduce the result modulo a fixed modulus. */
trait Wrapping extends Ring:

  extension (x: Self)
    inline def +%(y: Self): Self = plus(x, y)
    inline def -%(y: Self): Self = minus(x, y)
    inline def wrappingNegate: Self = negate(x)
    inline def *%(y: Self): Self = times(x, y)

end Wrapping


/**
 * Clamp each exact integer result to the domain's bounds.
 * Addition need not be associative.
 */
trait Saturating extends Pure:

  type Self

  extension (x: Self)
    def +|(y: Self): Self
    def -|(y: Self): Self
    def *|(y: Self): Self
    /** Multiply by 2^k and clamp. Nonpositive counts leave x unchanged. */
    def <<|(k: Int): Self

object Saturating:

  export Semiring.{intRing, longRing}

end Saturating

/** Signed integers that wrap modulo 2^bits and saturate to the same signed range. */
trait FixedWidthInt extends Wrapping, Saturating:

  def bits: Int
  def minValue: Self
  def maxValue: Self

object FixedWidthInt:

  def apply[A: FixedWidthInt as f]: A is FixedWidthInt = f

end FixedWidthInt
