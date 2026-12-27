package redef.testing

import scala.language.implicitConversions
import scala.util.{Failure, Success, Try as ScalaTry}
import redef.data.{Err, Ok, Result, Try}
import utest.*

object TrySuite extends TestSuite:
  private case object NoLog extends Exception
  private val ok = Ok(1)

  val tests = Tests:
    test("constructors"):
      val ex = new Exception("bleh")
      val failure = scala.util.Failure(ex)
      assert(Try.catchException { case e => e }(1) == Ok(1))
      assert(Try.catchException { case e: Exception =>
        e
      }(failure.get).errOption.exists(_ eq ex))
      assert(Try(Try.catchException { case NoLog =>
        1
      }(failure.get)).errOption.exists(_ eq ex))

    test("catching"):
      val ex = new Exception("bleh")
      assert(Try(1) == Ok(1), Try(scala.util.Failure(ex).get).errOption.exists(_ eq ex))
      val fatal = new InterruptedException("fatal")
      try
        Try(scala.util.Failure(fatal).get)
        sys.error("expected interruption")
      catch case actual: InterruptedException => assert(actual eq fatal)

    test("captures non-fatal exceptions"):
      val result: Try[Int] = Try(1 / 0)
      assert(result.isErr)

    test("conversions"):
      import Try.given
      val exc = new Exception("bleh")
      assert(
        Ok(1).to[ScalaTry[Int]].get == 1,
        Err(exc).to[ScalaTry[Int]].failed.get eq exc
      )

    test("Result.from on Try"):
      import Try.given
      val exc = new Exception("bleh")
      assert(Result.from(Success(1)) == ok)
      assert(Result.from(Failure(exc): ScalaTry[Int]).errOption.exists(_ eq exc))

    test("FromScala conversions"):
      import Try.FromScalaTry.given
      val exc = new Exception("bleh")
      val success: Result[Int, Throwable] = Success(1): ScalaTry[Int]
      val failure: Result[Int, Throwable] = Failure(exc): ScalaTry[Int]
      assert(success == ok, failure.errOption.exists(_ eq exc))

    test("FromOption conversion"):
      import Try.FromOption.given
      val some: Result[Int, NoSuchElementException] = Some(1)
      val none: Result[Int, NoSuchElementException] = None
      assert(some == ok, none.isErr)
