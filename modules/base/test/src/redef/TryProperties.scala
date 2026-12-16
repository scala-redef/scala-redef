package redef

import scala.compiletime.testing.typeChecks
import org.scalacheck.Properties
import org.scalacheck.Prop.forAll
import redef.data.*
import redef.data.Result.*
import redef.data.Try.*

object TryProperties extends Properties("Try"):
  private val error = new IllegalArgumentException("failure")
  private val failedValue: Try[Int] = Err(error)

  property("single evaluation, get and standard Try round trip") = forAll: (x: Int, fail: Boolean) =>
    var calls = 0
    val r = Try { calls += 1; if fail then throw error else x }
    val ref = r.to[scala.util.Try[Int]]
    val back: Try[Int] = Result.from(ref)
    val observed = try r.get == x && !fail catch case e: Throwable => fail && (e eq error)
    calls == 1 && observed && back == r && ref == (if fail then scala.util.Failure(error) else scala.util.Success(x))

  property("failed always produces a Throwable") = forAll: (x: Int) =>
    failedValue.failed == Ok(error) && Try(x).failed.failure.exists(_.isInstanceOf[UnsupportedOperationException])

  property("filter and collect evaluate guards once") = forAll: (x: Int, accept: Boolean) =>
    var calls = 0
    val r = Try(x)
    val filtered = r.filter(_ => accept)
    val collected = r.collect { case n if { calls += 1; accept } => n.toString }
    calls == 1 && (if accept then filtered == r && collected == Ok(x.toString)
      else List(filtered, collected).forall(_.failure.exists(_.isInstanceOf[NoSuchElementException])))

  property("non-fatal callbacks become failures and errors short circuit") =
    val r = Try(1)
    r.filter(_ => throw error) == failedValue && r.collect { case _ => throw error } == failedValue &&
    failedValue.filter(_ => sys.error("unexpected")) == failedValue &&
    failedValue.collect { case _ => sys.error("unexpected") } == failedValue

  property("chained guards are lazy and short circuit") = forAll: (x: Int, accept: Boolean) =>
    var calls = 0
    val view = Try(x).withFilter(_ => accept).withFilter { _ => calls += 1; true }
    val initial = calls
    val mapped = view.map(_ + 1)
    val bound = view.flatMap(n => Try(n + 1))
    var seen = List.empty[Int]
    view.foreach(n => seen = n :: seen)
    initial == 0 && (if accept then calls == 3 && mapped == Ok(x + 1) && bound == mapped && seen == List(x)
      else calls == 0 && mapped.isFailure && bound.isFailure && seen.isEmpty)

  property("control exceptions escape") =
    val stop = new scala.util.control.ControlThrowable {}
    try
      Try(throw stop)
      false
    catch case e: scala.util.control.ControlThrowable => e eq stop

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

  property("ill-typed projections and opaque forgeries are rejected") =
    typeChecks("import redef.data.*; val r: Result[Any, Throwable] = Ok(1)") &&
    !typeChecks("import redef.data.*; val r: Try[Int] = Err(42)") &&
    !typeChecks("import redef.data.*; val r: SafeTry[Int, Exception] = Ok(1)") &&
    !typeChecks("import redef.data.*; val r: Optional[Int] = 1") &&
    !typeChecks("import redef.data.*; import Result.*; val r: Result[Int, String] = Ok(1); r.flatten[Int, String]")
