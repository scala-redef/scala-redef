package redef

import org.scalacheck.{Prop, Properties}
import redef.data.{Err, Ok}
import redef.typeclass.*

object RaiseProperties extends Properties("Raise"):
  private def strict[F[_]: Functor, A, B](xs: F[A])(f: A => B): F[B] = xs.map(f)

  property("Raise stops strict mapping at the first error or collects every error in order") = Prop:
    def parse(s: String)(using Raise[String]): Int = s.toIntOption.getOrElse(Raise.raise(s))
    val xs = List("1", "bad", "3", "later")
    def parsed(using Raise[String]): List[Int] = strict(xs)(parse)
    Raise.result(parsed) == Err("bad") && Raise.either(parsed) == Left("bad") &&
    Raise.option(parsed).isEmpty && Raise.result(parse("42")) == Ok(42) &&
    Raise.accumulate(xs)(parse) == Left(List("bad", "later")) &&
    Raise.accumulate(List("3", "1"))(parse) == Right(List(3, 1))
