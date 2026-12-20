package redef.testing

import redef.data.experimental.{Optional, Present}
import scala.compiletime.testing.typeChecks
import utest.*

object ExperimentalOptionalUnsafeSuite extends TestSuite:
  val tests = Tests:
    test("get requires an explicit import"):
      assert(!typeChecks("val o: Optional[Int] = null; o.get"))

    test("get distinguishes present and empty"):
      import redef.data.experimental.unsafe.*
      val present: Optional[Int] = Present(42)
      val empty: Optional[Int] = null
      assert(present.get == 42)
      assert(scala.util.Try(empty.get).failed.get.isInstanceOf[NoSuchElementException])
