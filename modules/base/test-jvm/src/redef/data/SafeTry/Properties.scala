package redef

import scala.compiletime.testing.typeChecks
import scala.language.experimental.saferExceptions
import scala.reflect.TypeTest
import org.scalacheck.Properties
import org.scalacheck.Prop.forAll
import redef.data.{Err, Ok, SafeTry}

object SafeTryProperties extends Properties("SafeTry"):
  final class First extends Exception
  final class Second extends Exception
  private val first = new First
  private val second = new Second

  private def checked(n: Int): Int throws First =
    if n < 0 then throw first else n

  private def attempt[E <: Exception](op: => Int throws E)(using TypeTest[Exception, E]) =
    SafeTry[Int, E](op)

  property("inference preserves the checked error and evaluates once") = forAll: (n: Int) =>
    var calls = 0
    val inferred = SafeTry { calls += 1; checked(n) }
    val precise: SafeTry[Int, First] = inferred
    val widened: SafeTry[Any, Exception] = precise
    calls == 1 && widened.toResult == (if n < 0 then Err(first) else Ok(n))

  property("generic forwarding respects both members of a checked union") =
    type Errors = First | Second
    attempt[Errors](checked(-1)).toResult == Err(first) &&
    attempt[Errors](throw second).toResult == Err(second) &&
    attempt[Errors](checked(1)).toResult == Ok(1)

  property("an outer handler keeps its own capability") =
    try
      attempt[First](throw second)
      false
    catch case e: Second => e eq second

  property("a returned closure can use the computed value") =
    val r = SafeTry[() -> Int, First] {
      val n = checked(42)
      () => n
    }
    r.toResult match
      case Ok(f)  => f() == 42
      case Err(_) => false

  property("only the selected capability is in scope") =
    typeChecks("SafeTry[Int, First](checked(1))") &&
    !typeChecks("SafeTry[Int, Second](checked(1))") &&
    !typeChecks("SafeTry[Any, First](() => checked(1))") &&
    !typeChecks("val r: SafeTry[Int, First] = SafeTry[Int, Exception](checked(1))")

  private val error = new IllegalArgumentException("failure")
  property("SafeTry captures only the declared exception class") =
    val success = SafeTry[Int, IllegalArgumentException](42)
    val failure = SafeTry[Int, IllegalArgumentException](throw error)
    val other = new IllegalStateException
    val escaped = try
      SafeTry[Int, IllegalArgumentException](throw other)
      false
    catch case e: IllegalStateException => e eq other
    escaped && success.toResult == Ok(42) && failure.toResult == Err(error) &&
    success == SafeTry.ok[Int, IllegalArgumentException](42) &&
    failure == SafeTry.failure[Int, IllegalArgumentException](error)

  property("SafeTry distinguishes a union from its common supertype") =
    type Errors = IllegalArgumentException | ArithmeticException
    val second = new ArithmeticException
    val other = new IllegalStateException
    val escaped = try
      SafeTry[Int, Errors](throw other)
      false
    catch case e: IllegalStateException => e eq other
    escaped && SafeTry[Int, Errors](throw error).toResult == Err(error) &&
    SafeTry[Int, Errors](throw second).toResult == Err(second)
