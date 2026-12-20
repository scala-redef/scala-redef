package redef.typeclass

import redef.data.{Optional, Result}

/** Mapping may retain both the input and the callback. The instance itself is pure. */
trait LazyFunctor extends scala.caps.Pure:
  type Self[A]
  extension [A](fa: Self[A]^) def map[B](f: A => B): Self[B]^{fa, f}

/** Strict mapping finishes every callback before returning. */
trait Functor extends LazyFunctor:
  extension [A](fa: Self[A]^) override def map[B](f: A => B): Self[B]

/** Strict mapping that can also discard elements without changing their order. */
trait Filterable extends Functor:
  extension [A](fa: Self[A]^) def filter(p: A => Boolean): Self[A]

// Keep the strongest instance in the parent companion so all three bounds find it.
object LazyFunctor:
  given iteratorFunctor: Iterator is LazyFunctor:
    extension [A](fa: Iterator[A]^) def map[B](f: A => B): Iterator[B]^{fa, f} = fa.map(f)

  given listFilterable: List is Filterable:
    extension [A](fa: List[A])
      def map[B](f: A => B): List[B] = fa.map(f)
      def filter(p: A => Boolean): List[A] = fa.filter(p)

  given optionFilterable: Option is Filterable:
    extension [A](fa: Option[A]^)
      def map[B](f: A => B): Option[B] = fa.map(f)
      def filter(p: A => Boolean): Option[A] = fa.filter(p)

  given optionalFilterable: Optional is Filterable:
    extension [A](fa: Optional[A]^)
      def map[B](f: A => B): Optional[B] = fa match
        case null => null
        case some => Optional.map(some)(f)
      def filter(p: A => Boolean): Optional[A] = fa match
        case null => null
        case some => Optional.filter(some)(p)

  given resultFunctor: [E] => ([A] =>> Result[A, E]) is Functor:
    extension [A](fa: Result[A, E]^) def map[B](f: A => B): Result[B, E] = fa.map(f)

/** Pair corresponding positions, stopping at the shorter input. */
trait Zip extends scala.caps.Pure:
  type Self[A]
  extension [A](fa: Self[A]) def zip[B](fb: Self[B]): Self[(A, B)]

object Zip:
  given listZip: List is Zip:
    extension [A](fa: List[A]) def zip[B](fb: List[B]): List[(A, B)] = fa.zip(fb)

  given optionZip: Option is Zip:
    extension [A](fa: Option[A]) def zip[B](fb: Option[B]): Option[(A, B)] = fa.zip(fb)

  given optionalZip: Optional is Zip:
    extension [A](fa: Optional[A]) def zip[B](fb: Optional[B]): Optional[(A, B)] = Optional.zip(fa)(fb)

/** Strictly map both type positions in declaration order. */
trait Bifunctor extends scala.caps.Pure:
  type Self[A, B]
  extension [A, B](fab: Self[A, B]) def bimap[C, D](f: A => C, g: B => D): Self[C, D]

object Bifunctor:
  given resultBifunctor: Result is Bifunctor:
    extension [A, B](fab: Result[A, B])
      def bimap[C, D](f: A => C, g: B => D): Result[C, D] = fab.bimap(f, g)

  given eitherBifunctor: Either is Bifunctor:
    extension [A, B](fab: Either[A, B])
      def bimap[C, D](f: A => C, g: B => D): Either[C, D] = fab match
        case Left(a)  => Left(f(a))
        case Right(b) => Right(g(b))
