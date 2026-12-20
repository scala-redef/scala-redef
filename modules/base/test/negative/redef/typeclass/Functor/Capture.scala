package redef.negative

import redef.typeclass.*

object FunctorCapture:
  def deferred[F[_]: LazyFunctor](xs: F[Int]^)(f: Int => Int): F[Int]^{xs, f} = xs.map(f)

  def forget(using r: Raise[String]): Iterator[Int] =
    deferred(Iterator(1))(_ => r.raise("later")) // E007

  given Iterator is Functor:
    extension [A](xs: Iterator[A]^) def map[B](f: A => B): Iterator[B] = xs.map(f) // E007
