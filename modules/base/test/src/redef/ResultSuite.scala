package redef.testing

import redef.data.Result.{Ok, Err}
import redef.data.{Result, Present}

import utest.{Tests, TestSuite}

object ResultSuite extends TestSuite:
  val tests = Tests:
    test("maps successful results"):
      val result: Result[Int, String] = Ok(2)
      assert(result.map(_ + 1) == Ok(3))

    test("preserves failed results"):
      val result: Result[Int, String] = Err("boom")
      assert(result.map(_ + 1) == Err("boom"))

    test("maps present optional values"):
      val mapped = Optional(2).map(_ + 1)
      val empty = Optional[String](null)
      assert(mapped == Present(3))
      assert(empty.isEmpty)

    test("captures non-fatal exceptions"):
      val result: Try[Int] = Try(1 / 0)
      assert(result.isFailure)

object UtestMain:
  def main(args: Array[String]): Unit =
    val results = TestRunner.runAndPrint(ResultSuite.tests, "ResultSuite")
    val (_, _, failures) =
      TestRunner.renderResults(Seq("ResultSuite" -> results))
    if failures > 0 then sys.exit(1)
