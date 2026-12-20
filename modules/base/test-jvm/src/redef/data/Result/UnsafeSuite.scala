package redef.testing

import scala.util.Try as ScalaTry
import redef.data.{Err, Ok, Result}
import utest.*

object ResultUnsafeSuite extends TestSuite:
  private val ok = Ok(1)
  private val err: Result[Int, String] = Err("bad")

  val tests = Tests:
    test("disambiguators"):
      import redef.data.unsafe.*
      assert(ok.get == 1, err.getErr == "bad")
      assert(ScalaTry(err.get).isFailure, ScalaTry(ok.getErr).isFailure)
