package redef.typeclass

import scala.caps.Pure

import redef.math.Arithmetic


/**
 * Addition forms a commutative monoid with identity `zero`.
 * Multiplication forms a monoid with identity `one`, distributes over addition,
 * and gives `zero` when either operand is `zero`.
 */
trait Semiring extends Pure:

  type Self

  def zero: Self
  def one: Self
  def plus(x: Self, y: Self): Self
  def times(x: Self, y: Self): Self

object Semiring:

  def apply[A: Semiring as sr]: A is Semiring = sr

  export Ring.given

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

  given bigIntRing: BigInt is Ring = fromNumeric[BigInt]

  export Wrapping.given

end Ring


/** Ring operations reduce the result modulo a fixed modulus. */
trait Wrapping extends Ring:

  extension (x: Self)
    inline def wrappingNegate: Self = negate(x)
    inline def +%(y: Self): Self = plus(x, y)
    inline def -%(y: Self): Self = minus(x, y)
    inline def *%(y: Self): Self = times(x, y)

object Wrapping:

  // Direct exports of the instance objects add accessor calls to inlined arithmetic.
  inline given byteRing: FixedWidthInt.byteRing.type = FixedWidthInt.byteRing
  inline given shortRing: FixedWidthInt.shortRing.type = FixedWidthInt.shortRing
  inline given intRing: FixedWidthInt.intRing.type = FixedWidthInt.intRing
  inline given longRing: FixedWidthInt.longRing.type = FixedWidthInt.longRing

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

object Saturating:

  export Wrapping.{given FixedWidthInt}

end Saturating


private[redef] trait FixedWidthInt extends Wrapping, Saturating:

  def bits: Int
  def minValue: Self
  def maxValue: Self

  extension (x: Self)
    private[redef] def <<|(k: Int): Self =
      var result = x
      // Every nonzero signed value reaches a bound within bits - 1 doublings.
      var remaining = k.min(bits - 1)
      while remaining > 0 do
        result = result +| result
        remaining -= 1
      result

object FixedWidthInt:

  def apply[A: FixedWidthInt as f]: A is FixedWidthInt = f

  given byteRing: FixedWidthInt:
    type Self = Byte

    inline def bits: Int = 8
    inline def minValue: Byte = Byte.MinValue
    inline def maxValue: Byte = Byte.MaxValue

    inline def zero: Byte = 0
    inline def one: Byte = 1

    inline def plus(x: Byte, y: Byte): Byte = Arithmetic.+%(x)(y)
    inline def times(x: Byte, y: Byte): Byte = Arithmetic.*%(x)(y)
    inline def negate(x: Byte): Byte = Arithmetic.wrappingNegate(x)
    override inline def minus(x: Byte, y: Byte): Byte = Arithmetic.-%(x)(y)

    extension (x: Byte)
      inline def +|(y: Byte): Byte = Arithmetic.+|(x)(y)
      inline def -|(y: Byte): Byte = Arithmetic.-|(x)(y)
      inline def *|(y: Byte): Byte = Arithmetic.*|(x)(y)
      private[redef] override inline def <<|(k: Int): Byte = Arithmetic.<<|(x)(k)

  given shortRing: FixedWidthInt:
    type Self = Short

    inline def bits: Int = 16
    inline def minValue: Short = Short.MinValue
    inline def maxValue: Short = Short.MaxValue

    inline def zero: Short = 0
    inline def one: Short = 1

    inline def plus(x: Short, y: Short): Short = Arithmetic.+%(x)(y)
    inline def times(x: Short, y: Short): Short = Arithmetic.*%(x)(y)
    inline def negate(x: Short): Short = Arithmetic.wrappingNegate(x)
    override inline def minus(x: Short, y: Short): Short = Arithmetic.-%(x)(y)

    extension (x: Short)
      inline def +|(y: Short): Short = Arithmetic.+|(x)(y)
      inline def -|(y: Short): Short = Arithmetic.-|(x)(y)
      inline def *|(y: Short): Short = Arithmetic.*|(x)(y)
      private[redef] override inline def <<|(k: Int): Short = Arithmetic.<<|(x)(k)

  given intRing: FixedWidthInt:
    type Self = Int

    inline def bits: Int = 32
    inline def minValue: Int = Int.MinValue
    inline def maxValue: Int = Int.MaxValue

    inline def zero: Int = 0
    inline def one: Int = 1

    inline def plus(x: Int, y: Int): Int = Arithmetic.+%(x)(y)
    inline def times(x: Int, y: Int): Int = Arithmetic.*%(x)(y)
    inline def negate(x: Int): Int = Arithmetic.wrappingNegate(x)
    override inline def minus(x: Int, y: Int): Int = Arithmetic.-%(x)(y)

    extension (x: Int)
      inline def +|(y: Int): Int = Arithmetic.+|(x)(y)
      inline def -|(y: Int): Int = Arithmetic.-|(x)(y)
      inline def *|(y: Int): Int = Arithmetic.*|(x)(y)
      private[redef] override inline def <<|(k: Int): Int = Arithmetic.<<|(x)(k)

  given longRing: FixedWidthInt:
    type Self = Long

    inline def bits: Int = 64
    inline def minValue: Long = Long.MinValue
    inline def maxValue: Long = Long.MaxValue

    inline def zero: Long = 0L
    inline def one: Long = 1L

    inline def plus(x: Long, y: Long): Long = Arithmetic.+%(x)(y)
    inline def times(x: Long, y: Long): Long = Arithmetic.*%(x)(y)
    inline def negate(x: Long): Long = Arithmetic.wrappingNegate(x)
    override inline def minus(x: Long, y: Long): Long = Arithmetic.-%(x)(y)

    extension (x: Long)
      inline def +|(y: Long): Long = Arithmetic.+|(x)(y)
      inline def -|(y: Long): Long = Arithmetic.-|(x)(y)
      inline def *|(y: Long): Long = Arithmetic.*|(x)(y)
      private[redef] override inline def <<|(k: Int): Long = Arithmetic.<<|(x)(k)

end FixedWidthInt
