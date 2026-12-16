import scala.language.experimental.saferExceptions

import org.scalacheck.{Gen, Prop, Properties}
import org.scalacheck.Prop.forAll
import redef.data.{Err, Ok, Result, SafeTry}
import redef.math.{OverflowException, SafeArithmetic, given}

object MathProperties extends Properties("Math"):
  // Abstract operands select the checked extensions, not the built-in primitive operators.
  private def arithmetic[T <: Matchable](x: T, y: T, fits: BigInt => Boolean)(
      using
      numeric: Numeric[T],
      ops: SafeArithmetic[T, OverflowException]
  ): Prop =
    import ops.*
    def big(value: T): BigInt = BigInt(numeric.toLong(value))
    val a = big(x)
    val b = big(y)

    // BigInt division truncates toward zero. Adjust only non-integral negative quotients.
    val quotient = Option.when(b != 0):
      val (q, r) = a /% b
      if r != 0 && a.signum != b.signum then q - 1 else q
    val remainder = quotient.map(q => a - q * b)

    def exact(expected: Option[BigInt])(
        operation: => T throws OverflowException
    ): Boolean =
      try expected.filter(fits).contains(big(operation))
      catch case _: OverflowException => expected.forall(n => !fits(n))

    def safe(
        expected: Option[BigInt],
        result: SafeTry[T, OverflowException]
    ): Boolean =
      (result.toResult: Result[T, Exception]) match
        case Ok(value) => expected.filter(fits).contains(big(value))
        case Err(_: OverflowException) => expected.forall(n => !fits(n))
        case Err(_)                    => false

    def check(name: String, expected: Option[BigInt])(
        method: => T throws OverflowException,
        operator: => T throws OverflowException,
        attempt: SafeTry[T, OverflowException]
    ): Prop =
      Prop(
        exact(expected)(method) && exact(expected)(operator) && safe(
          expected,
          attempt
        )
      ) :| s"$x $name $y"

    val negated = Some(-a)
    val absolute = Some(a.abs)
    Prop.all(
      Prop(
        exact(negated)(negateExact(x)) && exact(negated)(-x)
      ) :| s"negate $x",
      Prop(exact(absolute)(x.abs) && safe(absolute, x.absTry)) :| s"abs $x",
      check("+", Some(a + b))(addExact(x, y), x + y, x +? y),
      check("-", Some(a - b))(subtractExact(x, y), x - y, x -? y),
      check("*", Some(a * b))(multiplyExact(x, y), x * y, x *? y),
      check("/", quotient)(floorDivExact(x, y), x / y, x /? y),
      check("%", remainder)(floorModExact(x, y), x % y, x %? y)
    )

  private val ints = List(
    Int.MinValue,
    Int.MinValue + 1,
    -46341,
    -3,
    -2,
    -1,
    0,
    1,
    2,
    3,
    46340,
    46341,
    Int.MaxValue - 1,
    Int.MaxValue
  )
  private val longs = ints.map(_.toLong) ++ List(
    Long.MinValue,
    Long.MinValue + 1,
    -3037000500L,
    3037000499L,
    3037000500L,
    Long.MaxValue - 1,
    Long.MaxValue
  )

  property("Int boundary matrix") =
    Prop.all((for x <- ints; y <- ints yield arithmetic(x, y, _.isValidInt))*)
  property("Long boundary matrix") = Prop.all((for x <- longs; y <- longs
  yield arithmetic(x, y, _.isValidLong))*)
  property("Int arithmetic") =
    forAll((x: Int, y: Int) => arithmetic(x, y, _.isValidInt))
  property("Long arithmetic") =
    forAll((x: Long, y: Long) => arithmetic(x, y, _.isValidLong))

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
