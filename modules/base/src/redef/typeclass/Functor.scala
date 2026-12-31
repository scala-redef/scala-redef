package redef.typeclass

import scala.caps.Pure

import redef.data.{Maybe, Result}

/**
 * Mapping may retain both the input and the callback.
 *
 * The instance itself is pure.
 */
trait Mappable extends Pure:

  type Self[A]

  extension [A](fa: Self[A]^)
    def map[B](f: A => B): Self[B]^{fa, f}

object Mappable:

  given iteratorMappable: Iterator is Mappable:
    extension [A](fa: Iterator[A]^)
      def map[B](f: A => B): Iterator[B]^{fa, f} = fa.map(f)

  // The generic Result instance already covers Maybe[A] = Result[A, Null].
  export Functor.resultFunctor
  export Filterable.{listFilterable, optionFilterable}

end Mappable


/** Strict mapping finishes every callback before returning. */
trait Functor extends Mappable:

  extension [A](fa: Self[A]^)
    override def map[B](f: A => B): Self[B]

object Functor:

  given resultFunctor: [E] => ([A] =>> Result[A, E]) is Functor:
    extension [A](fa: Result[A, E]^) def map[B](f: A => B): Result[B, E] = fa.map(f)

end Functor


/** Strict mapping that can also discard elements without changing their order. */
trait Filterable extends Functor:

  extension [A](fa: Self[A]^)
    def filter(p: A => Boolean): Self[A]

end Filterable

object Filterable:

  given listFilterable: List is Filterable {
    extension [A](fa: List[A])

      def map[B](f: A => B): List[B] = fa.map(f)

      def filter(p: A => Boolean): List[A] = fa.filter(p)
  }

  given optionFilterable: Option is Filterable {
    extension [A](fa: Option[A]^)

      def map[B](f: A => B): Option[B] = fa.map(f)

      def filter(p: A => Boolean): Option[A] = fa.filter(p)
  }

  given maybeFilterable: Maybe is Filterable {
    extension [A](fa: Maybe[A]^)

      def map[B](f: A => B): Maybe[B] = fa.map(f)

      def filter(p: A => Boolean): Maybe[A] = Maybe.filter(fa)(p)
  }

end Filterable


/** Pair corresponding positions, stopping at the shorter input. */
trait Zip extends Pure:

  type Self[A]

  extension [A](fa: Self[A])
    def zip[B](fb: Self[B]): Self[(A, B)]

object Zip:

  given listZip: List is Zip {
    extension [A](fa: List[A])
      def zip[B](fb: List[B]): List[(A, B)] = fa.zip(fb)
  }

  given optionZip: Option is Zip {
    extension [A](fa: Option[A])
      def zip[B](fb: Option[B]): Option[(A, B)] = fa.zip(fb)
  }

  given maybeZip: Maybe is Zip {
    extension [A](fa: Maybe[A])
      def zip[B](fb: Maybe[B]): Maybe[(A, B)] =
        fa.andThen(a => fb.map(b => (a, b)))
  }

end Zip


/** Strictly map both type positions in declaration order. */
trait Bifunctor extends Pure:

  type Self[A, B]

  extension [A, B](fab: Self[A, B])
    def bimap[C, D](f: A => C, g: B => D): Self[C, D]

object Bifunctor:

  given resultBifunctor: Result is Bifunctor {
    extension [A, B](fab: Result[A, B])
      def bimap[C, D](f: A => C, g: B => D): Result[C, D] = fab.bimap(f, g)
  }

  given eitherBifunctor: Either is Bifunctor {
    extension [A, B](fab: Either[A, B])
      def bimap[C, D](f: A => C, g: B => D): Either[C, D] = fab match
        case Left(a)  => Left(f(a))
        case Right(b) => Right(g(b))
  }

end Bifunctor
