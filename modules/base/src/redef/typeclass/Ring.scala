package redef.typeclass

/** Pure addition and multiplication with distinct identities. Multiplication distributes over addition. */
trait Semiring extends scala.caps.Pure:
  type Self
  def zero: Self
  def one: Self
  def plus(x: Self, y: Self): Self
  def times(x: Self, y: Self): Self

object Semiring:
  def apply[A: Semiring as s]: A is Semiring = s

  given intRing: Int is Ring = Ring.fromNumeric[Int]
  given longRing: Long is Ring = Ring.fromNumeric[Long]
  given bigIntRing: BigInt is Ring = Ring.fromNumeric[BigInt]

/** A semiring with additive inverses. */
trait Ring extends Semiring:
  def negate(x: Self): Self
  def minus(x: Self, y: Self): Self = plus(x, negate(y))

object Ring:
  def apply[A: Ring as r]: A is Ring = r

  /** Opt in only when the arithmetic obeys the ring laws. Floating-point addition does not. */
  def fromNumeric[A](using n: Numeric[A]): A is Ring = new Ring:
    type Self = A
    def zero: A = n.zero
    def one: A = n.one
    def plus(x: A, y: A): A = n.plus(x, y)
    def times(x: A, y: A): A = n.times(x, y)
    def negate(x: A): A = n.negate(x)
