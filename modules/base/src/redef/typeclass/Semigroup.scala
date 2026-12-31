package redef.typeclass

import scala.collection.mutable
import scala.caps.unsafe
import scala.reflect.ClassTag

/**
 * An associative binary operation on `Self`.
 *
 * **Satisfies: Semigroup**
 * - Associativity: `combine(combine(x, y), z) == combine(x, combine(y, z))`
 *
 * Instances for collection-like types (`List`, `Vector`, `IArray`, `Seq`, `Set`, `String`) also
 * override [[newBuilder]] so multi-step accumulation (`Result.traverse`, `Result.sequence`,
 * `Result.accumulate`) runs in O(n) instead of repeated O(n²) left-associated `++`.
 */
trait Semigroup:
  self =>

  type Self

  def combine(x: Self, y: Self): Self

  /**
   * Creates an incremental associative accumulator seeded with the first element `first`.
   *
   * Default implementation delegates to [[combine]]; collection instances override this
   * with a linear-time mutable builder.
   */
  def newBuilder(first: Self): Semigroup.Builder[Self]^{self} =
    new Semigroup.Builder[Self] {
      @unsafe.untrackedCaptures
      private var acc: Self = first

      def addOne(a: Self): Unit = acc = combine(acc, a)

      def result(): Self = acc
    }

object Semigroup extends LowPrioritySemigroupInstances:

  /**
   * Incremental non-empty accumulator for a [[Semigroup]].
   * Always initialized with at least one element so [[result]] never requires a Monoid identity.
   */
  trait Builder[A]:
    def addOne(a: A): Unit
    def result(): A

  def apply[A: Semigroup as sg]: A is Semigroup = sg

  def instance[A](f: (A, A) -> A): A is Semigroup = (x, y) => f(x, y)

  extension [A: Semigroup](x: A)
    /**
     * Alias for [[Semigroup.combine]].
     *
     * Requires an implicit [[Semigroup]] instance for the type `A`.
     */
    inline def |+|(y: A): A = A.combine(x, y)

  inline given stringMonoid: Monoid.stringMonoid.type = Monoid.stringMonoid
  inline given unitMonoid: Monoid.unitMonoid.type = Monoid.unitMonoid
  inline given nullMonoid: Monoid.nullMonoid.type = Monoid.nullMonoid
  export Monoid.{listMonoid, vectorMonoid, iarrayMonoid, setMonoid}

end Semigroup

sealed trait LowPriorityMonoidInstances:

  given seqMonoid: [A] => Seq[A] is Monoid:
    def empty: Seq[A] = Seq.empty
    def combine(x: Seq[A], y: Seq[A]): Seq[A] = x ++ y
    override def newBuilder(first: Seq[A]): Semigroup.Builder[Seq[A]] =
      new Semigroup.Builder[Seq[A]]:
        private val buf = Seq.newBuilder[A] ++= first
        def addOne(a: Seq[A]): Unit = buf ++= a
        def result(): Seq[A] = buf.result()


sealed trait LowPrioritySemigroupInstances:
  export Monoid.seqMonoid

/**
 * A semigroup with a two-sided identity.
 * Instances can capture the same capabilities as Semigroup.
 */
trait Monoid extends Semigroup:

  def empty: Self

  /** Combines values in order in one pass, returning [[empty]] for empty input. */
  def combineAll(xs: IterableOnce[Self]^): Self =
    val it = xs.iterator
    if !it.hasNext then
      empty
    else
      val b = newBuilder(it.next())
      while it.hasNext do b.addOne(it.next())
      b.result()

  def combineN(x: Self, n: Int): Self =
    combineAll(Iterator.fill(n)(x))

object Monoid extends LowPriorityMonoidInstances:

  import Semigroup.Builder

  def apply[A: Monoid as m]: A is Monoid = m

  def instance[A](identity: A)(f: (A, A) -> A): A is Monoid =
    new Monoid:
      type Self = A
      def empty: A = identity
      def combine(x: A, y: A): A = f(x, y)

  given listMonoid: [A] => List[A] is Monoid:
    def empty: List[A] = Nil
    def combine(x: List[A], y: List[A]): List[A] = x ++ y

    override def newBuilder(first: List[A]): Builder[List[A]] =
      new Builder[List[A]]:
        private val buf = List.newBuilder[A] ++= first
        def addOne(a: List[A]): Unit = buf ++= a
        def result(): List[A] = buf.result()

  given vectorMonoid: [A] => Vector[A] is Monoid:
    def empty: Vector[A] = Vector.empty
    def combine(x: Vector[A], y: Vector[A]): Vector[A] = x ++ y

    override def newBuilder(first: Vector[A]): Builder[Vector[A]] =
      new Builder[Vector[A]]:
        private val buf: mutable.Builder[A, Vector[A]] = Vector.newBuilder[A] ++= first
        def addOne(a: Vector[A]): Unit = buf ++= a
        def result(): Vector[A] = buf.result()

  given iarrayMonoid: [A: ClassTag] => IArray[A] is Monoid:
    import unsafe.unsafeAssumePure
    // Only the fresh backing array is tracked. No mutable alias escapes these operations.
    def empty: IArray[A] = IArray.empty[A].unsafeAssumePure
    def combine(x: IArray[A], y: IArray[A]): IArray[A] = (x ++ y).unsafeAssumePure

    override def newBuilder(first: IArray[A]): Builder[IArray[A]] =
      new Builder[IArray[A]]:
        private val buf: mutable.ArrayBuffer[A] = mutable.ArrayBuffer.empty[A] ++= first.iterator
        def addOne(a: IArray[A]): Unit = buf ++= a.iterator
        def result(): IArray[A] = IArray.from(buf).unsafeAssumePure

  given setMonoid: [A] => Set[A] is Monoid:
    def empty: Set[A] = Set.empty
    def combine(x: Set[A], y: Set[A]): Set[A] = x ++ y
    override def newBuilder(first: Set[A]): Builder[Set[A]] =
      new Builder[Set[A]]:
        private val buf = Set.newBuilder[A] ++= first
        def addOne(a: Set[A]): Unit = buf ++= a
        def result(): Set[A] = buf.result()

  given stringMonoid: String is Monoid:
    def empty: String = ""
    def combine(x: String, y: String): String = x + y
    override def newBuilder(first: String): Builder[String] =
      new Builder[String]:
        private val sb = new java.lang.StringBuilder(first)
        def addOne(a: String): Unit = sb.append(a)
        def result(): String = sb.toString

  given unitMonoid: Unit is Monoid:
    def empty: Unit = ()
    def combine(x: Unit, y: Unit): Unit = ()

  given nullMonoid: Null is Monoid:
    def empty: Null = null
    def combine(x: Null, y: Null): Null = null

end Monoid
