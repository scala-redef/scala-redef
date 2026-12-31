package redef

import org.scalacheck.{Prop, Properties}
import org.scalacheck.Prop.forAll
import redef.data.{Err, Maybe, Ok, Result}
import redef.typeclass.*

object FunctorProperties extends Properties("Functor"):
  private def strict[F[_]: Functor, A, B](xs: F[A])(f: A => B): F[B] = xs.map(f)

  property("Functor identity and composition, Filterable composition and Zip alignment") = forAll:
    (xs: List[Int], ys: List[String], o: Option[Int]) =>
      def laws[F[_]: {Filterable, Zip}](a: F[Int], b: F[String], paired: F[(Int, String)])(using
          CanEqual[F[Int], F[Int]], CanEqual[F[String], F[String]], CanEqual[F[(Int, String)], F[(Int, String)]]
      ): Boolean =
        strict(a)(identity) == a && strict(strict(a)(_ + 1))(_.toString) == strict(a)(x => (x + 1).toString) &&
        a.filter(_ > 0).filter(_ % 2 == 0) == a.filter(x => x > 0 && x % 2 == 0) && a.zip(b) == paired
      def optional[A](x: Option[A]): Maybe[A] = x.fold(Maybe.empty[A])(Ok(_))
      val right = ys.headOption
      laws(xs, ys, xs.zip(ys)) && laws(o, right, o.zip(right)) &&
      laws[Maybe](optional(o), optional(right), optional(o.zip(right)))

  property("Mappable defers Iterator callbacks and preserves order") = Prop:
    def mapped[F[_]: Mappable](xs: F[Int]^)(f: Int => Int): F[Int]^{xs, f} = xs.map(f)
    var calls = 0
    val it = mapped(Iterator(1, 3))(n => { calls += 1; n + 1 })
    calls == 0 && it.next() == 2 && calls == 1 && it.toList == List(4) && calls == 2 &&
    mapped(List(1, 3))(_ + 1) == List(2, 4) && mapped(Option(1))(_ + 1) == Some(2) &&
    mapped[Maybe](Ok(1))(_ + 1) == Ok(2) &&
    mapped[[A] =>> Result[A, String]](Err("bad"))(_ + 1) == Err("bad")

  property("Bifunctor respects declaration order and Result maps only successes") = forAll:
    (x: Either[Int, String]) =>
      def both[F[_, _]: Bifunctor](v: F[Int, String]): F[Long, Int] = v.bimap(_.toLong, _.length)
      type R[A] = Result[A, String]
      val r: R[Int] = Result.fromEither(x.swap)
      val expected = x.fold(n => Left(n.toLong), s => Right(s.length))
      both(x) == expected && both(r).toEither == expected.swap &&
      strict[R, Int, Long](r)(_.toLong).toEither == x.swap.map(_.toLong)
