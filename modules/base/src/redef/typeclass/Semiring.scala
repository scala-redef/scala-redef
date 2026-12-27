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


