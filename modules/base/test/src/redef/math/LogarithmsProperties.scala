import org.scalacheck.{Gen, Properties}
import org.scalacheck.Prop.forAll

object LogarithmsProperties extends Properties("Logarithms"):
  import Logarithms.*

  property("safe logarithm domain") = List(
    Double.NegativeInfinity,
    -1.0,
    -0.0,
    0.0,
    Double.NaN
  ).forall(Logarithm.safe(_).isEmpty) &&
    List(Double.MinPositiveValue, 1.0, Double.MaxValue, Double.PositiveInfinity)
      .forall(Logarithm.safe(_).isDefined)

  // Keep both the product and sum finite and normal across the entire generator.
  private val positive = Gen.choose(-150.0, 150.0).map(e => math.pow(10.0, e))
  private def close(actual: Double, expected: Double): Boolean =
    math.abs(actual - expected) <= 1e-12 * expected

  property("logarithm round trip") = forAll(positive): x =>
    Logarithm.safe(x).exists(l => l == Logarithm(x) && close(l.toDouble, x))
  property("logarithm addition") = forAll(positive, positive): (x, y) =>
    close((Logarithm(x) + Logarithm(y)).toDouble, x + y)
  property("logarithm multiplication") = forAll(positive, positive): (x, y) =>
    close((Logarithm(x) * Logarithm(y)).toDouble, x * y)
