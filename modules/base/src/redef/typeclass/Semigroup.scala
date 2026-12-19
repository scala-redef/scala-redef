package redef.base.typeclass

import scala.collection.immutable.Seq
import scala.collection.mutable

/**
 * An associative binary operation on type `A`.
 *
 * **Satisfies: Semigroup**
 * - Associativity: `combine(combine(x, y), z) == combine(x, combine(y, z))`
 *
 * Instances for collection-like types (`List`, `Vector`, `Seq`, `Set`, `String`) also
 * override [[newBuilder]] so multi-step accumulation (`Result.traverse`, `Result.sequence`,
 * `Result.accumulate`) runs in O(n) instead of repeated O(n²) left-associated `++`.
 */
trait Semigroup[A]:
  def combine(x: A, y: A): A

  /**
   * Creates an incremental associative accumulator seeded with the first element `first`.
   *
   * Default implementation delegates to [[combine]]; collection instances override this
   * with a linear-time mutable builder.
   */
  def newBuilder(first: A): Semigroup.Builder[A]^{this} =
    new Semigroup.DefaultBuilder[A](first, this)

  /**
   * Combines a non-empty sequence of values in order.
   *
   * **Satisfies: Associativity (`combineAllOption(xs)` agrees with left-to-right `combine`)**
   */
  def combineAllOption(xs: IterableOnce[A]^): Option[A] =
    val it = xs.iterator
    if !it.hasNext then None
    else
      val b = newBuilder(it.next())
      while it.hasNext do b.addOne(it.next())
      Some(b.result())

sealed trait LowPrioritySemigroupInstances:
  given seqSemigroup: [A] => Semigroup[Seq[A]] = new Semigroup[Seq[A]]:
    def combine(x: Seq[A], y: Seq[A]): Seq[A] = x ++ y
    override def newBuilder(first: Seq[A]): Semigroup.Builder[Seq[A]] =
      new Semigroup.Builder[Seq[A]]:
        private val buf = Seq.newBuilder[A] ++= first
        def addOne(a: Seq[A]): Unit = buf ++= a
        def result(): Seq[A] = buf.result()

object Semigroup extends LowPrioritySemigroupInstances:

  /**
   * Incremental non-empty accumulator for a [[Semigroup]].
   * Always initialized with at least one element so [[result]] never requires a Monoid identity.
   */
  trait Builder[A]:
    def addOne(a: A): Unit
    def result(): A

  private[typeclass] final class DefaultBuilder[A](first: A, sg: Semigroup[A]^) extends Builder[A]:
    private var acc: A = first
    def addOne(a: A): Unit = acc = sg.combine(acc, a)
    def result(): A = acc

  def apply[A](using s: Semigroup[A]): Semigroup[A] = s

  def instance[A](f: (A, A) -> A): Semigroup[A] = (x, y) => f(x, y)

  extension [A](x: A)(using s: Semigroup[A])
    /** Alias for [[Semigroup.combine]]. */
    inline def |+|(y: A): A = s.combine(x, y)

  given listSemigroup: [A] => Semigroup[List[A]] = new Semigroup[List[A]] {
    def combine(x: List[A], y: List[A]): List[A] = x ++ y

    override def newBuilder(first: List[A]): Builder[List[A]] =
      new Builder[List[A]]:
        private val buf = List.newBuilder[A] ++= first
        def addOne(a: List[A]): Unit = buf ++= a
        def result(): List[A] = buf.result()
  }

  given vectorSemigroup: [A] => Semigroup[Vector[A]] = new Semigroup[Vector[A]]:
    def combine(x: Vector[A], y: Vector[A]): Vector[A] = x ++ y

    override def newBuilder(first: Vector[A]): Builder[Vector[A]] =
      new Builder[Vector[A]]:
        private val buf = Vector.newBuilder[A] ++= first
        def addOne(a: Vector[A]): Unit = buf ++= a
        def result(): Vector[A] = buf.result()

  given setSemigroup: [A] => Semigroup[Set[A]] = new Semigroup[Set[A]]:
    def combine(x: Set[A], y: Set[A]): Set[A] = x ++ y
    override def newBuilder(first: Set[A]): Builder[Set[A]] =
      new Builder[Set[A]]:
        private val buf = Set.newBuilder[A] ++= first
        def addOne(a: Set[A]): Unit = buf ++= a
        def result(): Set[A] = buf.result()

  given stringSemigroup: Semigroup[String] = new Semigroup[String]:
    def combine(x: String, y: String): String = x + y
    override def newBuilder(first: String): Builder[String] =
      new Builder[String]:
        private val sb = new java.lang.StringBuilder(first)
        def addOne(a: String): Unit = sb.append(a)
        def result(): String = sb.toString

  given unitSemigroup: Semigroup[Unit] = (_, _) => ()

end Semigroup
