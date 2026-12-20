package redef

import scala.compiletime.testing.typeChecks
import org.scalacheck.Properties
import org.scalacheck.Prop.forAll
import redef.data.*
import redef.data.Result.*
import redef.data.Try.{*, given}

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
    failedValue.failed == Ok(error) && Try(x).failed.errOption.exists(_.isInstanceOf[UnsupportedOperationException])

  property("filter and collect evaluate guards once") = forAll: (x: Int, accept: Boolean) =>
    val calls = List.newBuilder[Int]
    val r = Try(x)
    val filtered = r.filter(_ => accept)
    val collected = r.collect { case n if { calls += n; accept } => n.toString }
    calls.result() == List(x) && (if accept then filtered == r && collected == Ok(x.toString)
      else List(filtered, collected).forall(_.errOption.exists(_.isInstanceOf[NoSuchElementException])))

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
      else calls == 0 && mapped.isErr && bound.isErr && seen.isEmpty)

  property("control exceptions escape") =
    val stop = new scala.util.control.ControlThrowable {}
    try
      Try(throw stop)
      false
    catch case e: scala.util.control.ControlThrowable => e eq stop

  property("Try requires a throwable error") =
    typeChecks("import redef.data.*; val r: Result[Any, Throwable] = Ok(1)") &&
    !typeChecks("import redef.data.*; val r: Try[Int] = Err(42)")
