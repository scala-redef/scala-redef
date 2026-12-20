import utest.*

object JvmScalaCheckSuite extends TestSuite:
  val tests = Tests:
    test("JVM laws"):
      AllProperties.check(JvmProperties.suites)
