import utest.*

object ScalaCheckSuite extends TestSuite:
  val tests = Tests:
    test("base laws"):
      AllProperties.check(AllProperties.shared)
