package redef.testing

import scala.language.implicitConversions
import scala.util.{Failure, Success, Try as ScalaTry, TupledFunction}
import redef.data.{Err, Ok, Result, Try as RedefTry}
import redef.data.Result.*
import redef.data.Result.Conversions.*
import utest.*

// Adapted from steps/src/test/scala/steps/result/{Result,FromStd}.scala (Apache-2.0).
object ResultValuesSuite extends utest.TestSuite:
  private val ok: Result[Int, String] = Ok(1)
  private val err: Result[Int, String] = Err("bad")

  val tests = Tests:
    test("disambiguators"):
      import Result.unsafe.*
      assert(ok.isOk, !err.isOk, !ok.isErr, err.isErr)
      // Steps' isErrOr and isOkAnd are aliases for forall and exists.
      assert(ok.forall(_ == 1), !ok.forall(_ == 2), err.forall(_ == 1))
      assert(ok.exists(_ == 1), !ok.exists(_ == 2), !err.exists(_ == 1))
      assert(ok.get == 1, err.getErr == "bad")
      assert(ScalaTry(err.get).isFailure, ScalaTry(ok.getErr).isFailure)

      var tapped = 0
      def tapper[A](value: A): Unit = tapped += 1
      assert(ok.tap(tapper) == ok, tapped == 1)
      assert(err.tap(tapper) == err, tapped == 1)
      assert(ok.tapErr(tapper) == ok, tapped == 1)
      assert(err.tapErr(tapper) == err, tapped == 2)
      assert(ok.getOrElse { tapped += 1; 2 } == 1, tapped == 2)
      assert(err.getOrElse { tapped += 1; 2 } == 2, tapped == 3)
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

      assert(ok.and(err) == err, err.and(ok) == err, ok.and(ok) == Ok((1, 1)))
      assert(err.and(other) == err, tapped == 0)
      assert(ok.and(other) == Err("other"), tapped == 1)

      tapped = 0
      assert(ok.andTrace(err) == Err(Right("bad")))
      assert(err.andTrace(ok) == Err(Left("bad")))
      assert(ok.andTrace(ok) == Ok((1, 1)))
      assert(err.andTrace(other) == Err(Left("bad")), tapped == 0)
      assert(ok.andTrace(other) == Err(Right("other")), tapped == 1)

      assert(err.zip(ok) == Err(List("bad")), ok.zip(err) == Err(List("bad")))
      assert(ok.zip(Ok(2)) == Ok((1, 2)))
      assert(err.zip(Err("other")) == Err(List("bad", "other")))

      val empty: Result[EmptyTuple, Nothing] = Ok(EmptyTuple)
      val errors: Result[EmptyTuple, List[String]] = Err(List("other"))
      assert((ok cons empty) == Ok(1 *: EmptyTuple))
      assert((err cons empty) == Err(List("bad")))
      assert((ok cons errors) == errors)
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
      import RedefTry.given
      assert(ok.toOption == Some(1), err.toOption == None)
      assert(ok.errOption == None, err.errOption == Some("bad"))
      assert(ok.toEither == Right(1), err.toEither == Left("bad"))
      assert(ok.toSeq == Seq(1), err.toSeq == Seq.empty)
      val exc = new Exception("bleh")
      assert(
        Ok(1).to[ScalaTry[Int]].get == 1,
        Err(exc).to[ScalaTry[Int]] == Failure(exc)
      )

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

    test("Result.from on Try"):
      import RedefTry.given
      val exc = new Exception("bleh")
      assert(Result.from(Success(1)) == ok)
      assert(Result.from(Failure(exc): ScalaTry[Int]) == Err(exc))

    test("FromScala conversions"):
      import FromScala.given
      import RedefTry.FromScalaTry.given
      val right: Result[Int, String] = Right(1): Either[String, Int]
      val left: Result[Int, String] = Left("bad"): Either[String, Int]
      assert(right == ok, left == err)
      val exc = new Exception("bleh")
      val success: Result[Int, Throwable] = Success(1): ScalaTry[Int]
      val failure: Result[Int, Throwable] = Failure(exc): ScalaTry[Int]
      assert(success == ok, failure == Err(exc))

    test("FromOption conversion"):
      import RedefTry.FromOption.given
      val some: Result[Int, NoSuchElementException] = Some(1)
      val none: Result[Int, NoSuchElementException] = None
      assert(some == ok, none.isErr)
