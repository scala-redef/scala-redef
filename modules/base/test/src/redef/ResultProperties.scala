package redef

import org.scalacheck.Prop.forAll
import org.scalacheck.Properties
import redef.data.*
import redef.data.Result.*

object ResultProperties extends Properties("Result"):
  private type R = Result[Boolean, Boolean]
  private val bits = List(false, true)
  private def pure(x: Boolean): R = Ok(x)
  private val values: List[R] = bits.map(pure) ++ bits.map(Err(_))
  private def tables[A](outputs: List[A]): List[Boolean => A] =
    for a <- outputs; b <- outputs yield (x: Boolean) => if x then b else a
  private val maps = tables(bits)
  private val binds = tables(values)

  property("bifunctor identities, composition and interchange") = values.forall:
    r =>
      r.map(identity) == r && r.recover(identity) == r && maps.forall: f =>
        maps.forall: g =>
          r.map(f).map(g) == r.map(f.andThen(g)) &&
            r.recover(f).recover(g) == r.recover(f.andThen(g)) &&
            r.map(f).recover(g) == r.recover(g).map(f)

  property("monad identities and map coherence") =
    bits.forall(x => binds.forall(f => pure(x).flatMap(f) == f(x))) &&
      values.forall(r =>
        r.flatMap(pure) == r && maps.forall(f =>
          r.map(f) == r.flatMap(f.andThen(pure))
        )
      )

  property("associativity, flatten and dual join") = values.forall: r =>
    binds.forall: f =>
      val nested = r.map(f)
      nested.flatten == r.flatMap(f) && nested.joinOk == r.flatMap(f) &&
      r.recover(f).joinFailure == r.recoverWith(f) && binds.forall: g =>
        r.flatMap(f).flatMap(g) == r.flatMap(x => f(x).flatMap(g)) &&
          r.recoverWith(f).recoverWith(g) == r.recoverWith(x =>
            f(x).recoverWith(g)
          ) &&
          r.transform(f, g) == r.fold(f, g)

  property("Either round trip, projections and eliminators") = forAll:
    (ref: Either[String, Int], x: Int, p: Int => Boolean) =>
      val r: Result[Int, String] = Result.from(ref)
      var seen = List.empty[Int]
      r.foreach(v => seen = v :: seen)
      r.toEither == ref && r.swap.toEither == ref.swap && r.swap.swap == r &&
      r.isOk == ref.isRight && r.isFailure == ref.isLeft &&
      r.fold(_.toString, identity) == ref.fold(identity, _.toString) &&
      r.toOption == ref.toOption && r.ok == ref.toOption && r.failure == ref.swap.toOption &&
      r.toSeq == ref.toSeq && seen == ref.toOption.toList && r.getOrElse(
        x
      ) == ref.getOrElse(x) &&
      r.exists(p) == ref.exists(p) && r.forall(p) == ref.forall(p) && r
        .contains(x) == ref.contains(x) &&
      r.filterOrElse(p, "rejected").toEither == ref.filterOrElse(p, "rejected")

  property("constructors, merge and alternatives") = forAll:
    (x: Int, y: Int, b: Boolean) =>
      val r = Result.cond(b, x, y)
      val alt = Ok(y).withFailure[Int]
      val unit: Result[Unit, Unit] = Result.from(b)
      Ok(x).intoOk == x && Err(y).intoFailure == y && unit == (if b then Ok.unit
                                                               else Err.unit) &&
      r == (if b then Result.ok(x) else Result.failure(y)) && r.merge == (if b
                                                                          then x
                                                                          else
                                                                            y
      ) &&
      r.orElse(alt) == (if b then r else alt) && r.or(alt) == r.orElse(alt)

  property("defaults run only on the selected branch") =
    var calls = 0
    def next(): Int = { calls += 1; calls }
    val ok = Result.cond(true, next(), next())
    val err = Result.cond(false, next(), next())
    ok == Ok(1) && err == Err(2) && ok.getOrElse(next()) == 1 &&
    ok.orElse(Err(next())) == ok && !err.contains(next()) &&
    err.filterOrElse(_ => false, next()) == err && ok.filterOrElse(
      _ => true,
      next()
    ) == ok &&
    ok.map(Some(_)).flatten(next()) == ok && err
      .map(Some(_))
      .flatten(next()) == err &&
    ok.map(_ => Option.empty[Int]).flatten(next()) == Err(3) &&
    err.getOrElse(next()) == 4 && ok.filterOrElse(_ => false, next()) == Err(
      5
    ) && calls == 5
