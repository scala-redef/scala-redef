package redef.typeclass

/** A semigroup with a two-sided identity. Instances can capture the same capabilities as Semigroup. */
trait Monoid extends Semigroup:
  def empty: Self

  def combineAll(xs: IterableOnce[Self]^): Self = combineAllOption(xs).getOrElse(empty)

  /** Like Iterator.fill, nonpositive counts produce the identity. */
  def combineN(x: Self, n: Int): Self =
    combineAll(Iterator.fill(n)(x))


object Monoid:
  def apply[A: Monoid as m]: A is Monoid = m

  def instance[A](identity: A)(f: (A, A) -> A): A is Monoid = new Monoid:
    type Self = A
    def empty: A = identity
    def combine(x: A, y: A): A = f(x, y)
