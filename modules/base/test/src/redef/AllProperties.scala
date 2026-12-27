import org.scalacheck.{Properties, Test}
import redef.*

object AllProperties:
  val shared = List(
    MaybeProperties, OptionalProperties, ResultProperties, LogarithmsProperties,
    BitwiseProperties, FunctorProperties, HashProperties, MonoidProperties,
    RaiseProperties, RingProperties, SemigroupProperties
  )

  def check(suites: List[Properties]): Unit =
    val results =
      suites.flatMap(Test.checkProperties(Test.Parameters.default, _))
    val failures = results.filterNot(_._2.passed)
    require(failures.isEmpty, failures.mkString("\n"))
    println(s"${results.size} ScalaCheck properties passed")
