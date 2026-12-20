package redef.testing

import utest.*

object UtestMain:
  def main(args: Array[String]): Unit =
    val suites = Seq(
      "TrySuite" -> TrySuite.tests,
      "OptionalSuite" -> OptionalSuite.tests,
      "ExperimentalOptionalUnsafeSuite" -> ExperimentalOptionalUnsafeSuite.tests,
      "ResultUnsafeSuite" -> ResultUnsafeSuite.tests,
      "ResultCaptureSuite" -> ResultCaptureSuite.tests,
      "ResultTraversalSuite" -> ResultTraversalSuite.tests,
      "ResultDirectSuite" -> ResultDirectSuite.tests,
      "ResultWideningSuite" -> ResultWideningSuite.tests,
      "ResultSuite" -> ResultSuite.tests,
      "ResultValuesSuite" -> ResultValuesSuite.tests,
      "ResultControlSuite" -> ResultControlSuite.tests
    )
    val results = suites.map((name, tests) => name -> TestRunner.runAndPrint(tests, name))
    val (_, _, failures) = TestRunner.renderResults(results)
    if failures > 0 then sys.exit(1)
