package redef.typeclass

import scala.util.hashing.Hashing

export scala.math.{Equiv as Eq, Ordering as Order}

/** Equal values must hash alike. Keep the standard type parameter so both APIs accept this instance. */
trait Hash[A] extends Eq[A] with Hashing[A]

object Hash:
  def apply[A](using h: Hash[A]): Hash[A] = h

  /** Scala's universal equality and `##` form a matching pair. */
  given universal: [A] => CanEqual[A, A] => Hash[A] = instance(Eq.universal[A], Hashing.default[A])

  /** Supply the pair explicitly: an arbitrary Equiv need not agree with the default hash. */
  def instance[A](equality: Eq[A], hashing: Hashing[A]): Hash[A] = new Hash[A]:
    def equiv(x: A, y: A): Boolean = equality.equiv(x, y)
    def hash(x: A): Int = hashing.hash(x)
