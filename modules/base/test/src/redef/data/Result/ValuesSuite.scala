package redef.testing

import scala.language.implicitConversions
import scala.util.TupledFunction
import redef.data.{Err, Ok, Result}
import redef.data.Result.*
import redef.data.Result.Conversions.*
import utest.*

// Adapted from steps/src/test/scala/steps/result/{Result,FromStd}.scala (Apache-2.0).
object ResultValuesSuite extends utest.TestSuite:
  private val ok: Result[Int, String] = Ok(1)
  private val err: Result[Int, String] = Err("bad")

  val tests = Tests:
    test("withOk and withErr widen or replace only the selected branch"):
      var calls = 0
      def replacement(): Int = { calls += 1; 42 }
      assert((ok.withOk[AnyVal] eq ok), (err.withErr[AnyRef] eq err))
      assert((err.withOk(replacement()) eq err), (ok.withErr(replacement()) eq ok), calls == 0)
      assert(ok.withOk(replacement()) == Ok(42), err.withErr(replacement()) == Err(42), calls == 2)

    test("disambiguators"):
      assert(ok.isOk, !err.isOk, !ok.isErr, err.isErr)
      // Steps' isErrOr and isOkAnd are aliases for forall and exists.
      assert(ok.forall(_ == 1), !ok.forall(_ == 2), err.forall(_ == 1))
      assert(ok.exists(_ == 1), !ok.exists(_ == 2), !err.exists(_ == 1))

      var tapped = 0
      def tapper[A](value: A): Unit = tapped += 1
      assert(ok.tap(tapper) == ok, tapped == 1)
      assert(err.tap(tapper) == err, tapped == 1)
      assert(ok.tapErr(tapper) == ok, tapped == 1)
      assert(err.tapErr(tapper) == err, tapped == 2)
      assert(ok.getOrElse { tapped += 1; 2 } == 1, tapped == 2)
      assert(err.getOrElse { tapped += 1; 2 } == 2, tapped == 3)
      given CanEqual[Int | Null, Int | Null] = CanEqual.derived
      assert(ok.orNull == 1, err.orNull == null)

    test("transformers"):
      assert(ok.flatMap(v => Ok(v + 1)) == Ok(2))
      assert(ok.flatMap(_ => Err("pew")) == Err("pew"))
      assert(err.flatMap(v => Ok(v + 1)) == err)
      assert(ok.handleErr(_ => err) == ok, err.handleErr(_ => ok) == ok)

      val sum = for
        a <- ok
        b <- ok
      yield a + b
      assert(sum == Ok(2))
      val failed = for
        a <- ok
        b <- err
        c <- ok
      yield a + b + c
      assert(failed == err)

      assert(Ok(Ok(3)).flatten == Ok(3))
      assert(Ok(Err("bad")).flatten == err, Err("bad").flatten == err)
      assert(ok.map(_ + 1) == Ok(2), err.map(_ + 1) == err)
      assert(ok.mapErr(_ + "!") == ok, err.mapErr(_ + "!") == Err("bad!"))

    test("combinators"):
      var tapped = 0
      def other: Result[Int, String] =
        tapped += 1
        Err("other")

      assert(ok.zip(err) == Err("bad"), err.zip(ok) == Err("bad"), ok.zip(ok) == Ok((1, 1)))
      assert(err.zip(other) == Err("bad"), tapped == 0)
      assert(ok.zip(other) == Err("other"), tapped == 1)

      tapped = 0
      assert(ok.andTrace(err) == Err(Right("bad")))
      assert(err.andTrace(ok) == Err(Left("bad")))
      assert(ok.andTrace(ok) == Ok((1, 1)))
      assert(err.andTrace(other) == Err(Left("bad")), tapped == 0)
      assert(ok.andTrace(other) == Err(Right("other")), tapped == 1)

      val empty: Result[EmptyTuple, Nothing] = Ok(EmptyTuple)
      val errors: Result[EmptyTuple, List[String]] = Err(List("other"))
      assert((ok cons empty) == Ok(1 *: EmptyTuple))
      assert((err cons empty) == Err(List("bad")))
      assert((ok cons errors) == Err(List("other")))
      assert((err cons errors) == Err(List("bad", "other")))
      val pair = ok *: ok *: empty
      val oneError = err *: ok *: empty
      val twoErrors = err *: err *: empty
      assert(pair == Ok((1, 1)), oneError == Err(List("bad")))
      assert(twoErrors == Err(List("bad", "bad")))

      tapped = 0
      assert(ok.orElse(err) == ok, err.orElse(ok) == ok, err.orElse(err) == err)
      assert(ok.orElse { tapped += 1; err } == ok, tapped == 0)
      assert(err.orElse(other) == Err("other"), tapped == 1)

    test("TupledFunction preserves argument order after tuple validation"):
      val text: Result[String, String] = Ok("ab")
      val count: Result[Int, String] = Ok(3)
      val empty: Result[EmptyTuple, Nothing] = Ok(EmptyTuple)
      val tf = summon[
        TupledFunction[(String, Int) -> String, ((String, Int)) -> String]
      ]
      val repeat = tf.tupled((s, n) => s * n)
      assert((text *: count *: empty).map(repeat) == Ok("ababab"))
      assert((text *: err *: empty).map(repeat) == Err(List("bad")))
      assert(tf.untupled(repeat)("xy", 2) == "xyxy")

    test("conversions"):
      assert(ok.toOption == Some(1), err.toOption == None)
      assert(ok.errOption == None, err.errOption == Some("bad"))
      assert(ok.toEither == Right(1), err.toEither == Left("bad"))
      assert(ok.toSeq == Seq(1), err.toSeq == Seq.empty)

    test("cond"):
      assert(
        Result.cond(true, 1, "bad") == ok,
        Result.cond(false, 1, "bad") == err
      )
      var tapped = 0
      assert(Result.cond(true, 1, { tapped += 1; "bad" }) == ok)
      assert(Result.cond(false, { tapped += 1; 1 }, "bad") == err)
      assert(tapped == 0)

    test("iterable"):
      assert(ok.iterator.toSeq == ok.toSeq, err.iterator.toSeq == err.toSeq)
      assert(ok.knownSize == 1, err.knownSize == 0)

    test("okOr"):
      assert(Some(1).okOr("bad") == ok, Option.empty[Int].okOr("bad") == err)
      var tapped = 0
      assert(Some(1).okOr { tapped += 1; "bad" } == ok, tapped == 0)

    test("Result.from on Either"):
      assert(Result.from(Right(1): Either[String, Int]) == ok)
      assert(Result.from(Left("bad"): Either[String, Int]) == err)

    test("FromScala conversions"):
      import FromScala.given
      val right: Result[Int, String] = Right(1): Either[String, Int]
      val left: Result[Int, String] = Left("bad"): Either[String, Int]
      assert(right == ok, left == err)
