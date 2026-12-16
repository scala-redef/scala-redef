import org.scalacheck.Test
import redef.{
  OptionalProperties,
  ResultProperties,
  SafeTryProperties,
  TryProperties
}

object ScalaCheckMain:
  def main(args: Array[String]): Unit =
    val suites = List(
      ResultProperties,
      OptionalProperties,
      TryProperties,
      SafeTryProperties,
      MathProperties
    )
    val results =
      suites.flatMap(Test.checkProperties(Test.Parameters.default, _))
    val failures = results.filterNot(_._2.passed)
    require(failures.isEmpty, failures.mkString("\n"))
    println(s"${results.size} ScalaCheck properties passed")
