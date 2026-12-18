package redef.base.typeclass

import scala.collection.immutable.Seq

/**
 * An associative binary operation on type `A`.
 *
 * **Satisfies: Semigroup**
 * - Associativity: `combine(combine(x, y), z) == combine(x, combine(y, z))`
 */
trait Semigroup[A]:
  def combine(x: A, y: A): A

sealed trait LowPrioritySemigroupInstances:
  given seqSemigroup: [A] => Semigroup[Seq[A]] = _ ++ _

object Semigroup extends LowPrioritySemigroupInstances:

  def apply[A](using s: Semigroup[A]): Semigroup[A] = s

  def instance[A](f: (A, A) -> A): Semigroup[A] = (x, y) => f(x, y)

  extension [A](x: A)(using s: Semigroup[A])
    /** Alias for [[Semigroup.combine]]. */
    inline def |+|(y: A): A = s.combine(x, y)

  given listSemigroup: [A] => Semigroup[List[A]] = _ ++ _

  given vectorSemigroup: [A] => Semigroup[Vector[A]] = _ ++ _

  given setSemigroup: [A] => Semigroup[Set[A]] = _ ++ _

  given stringSemigroup: Semigroup[String] = _ + _

  given unitSemigroup: Semigroup[Unit] = (_, _) => ()

end Semigroup
