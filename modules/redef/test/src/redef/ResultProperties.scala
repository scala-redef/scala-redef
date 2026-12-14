package redef

import org.scalacheck.Prop.forAll
import org.scalacheck.{Properties, Test}
import redef.data.*
import redef.data.Result.*

object ResultProperties extends Properties("Result"):
  property("map identity") = forAll: (value: Int) =>
    val result: Result[Int, String] = Ok(value)
    result.map(identity) == result

  property("map preserves errors") = forAll: (error: String) =>
    val result: Result[Int, String] = Err(error)
    result.map(_ + 1) == result

object ScalaCheckMain:
  def main(args: Array[String]): Unit =
    val failures = Test
      .checkProperties(Test.Parameters.default, ResultProperties)
      .filterNot(_._2.passed)
    failures.foreach(println)
    if failures.nonEmpty then sys.exit(1)
