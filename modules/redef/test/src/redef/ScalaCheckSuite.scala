import utest.*

object ScalaCheckSuite extends TestSuite:
  val tests = Tests:
    test("base laws"):
      ScalaCheckMain.main(Array.empty)
