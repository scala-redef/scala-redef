package redef.testing

import scala.Conversion.into
import redef.data.{Err, FromResult, Maybe, Ok, Result, ToResult}
import utest.*

object ResultTestSuite extends TestSuite:
  val tests = Tests:
    test("widening the error channel never projects a named error to absence"):
      val failed: Result[Int, String] = Err("reason")
      val widened: Result[Int, String | Null] = failed
      val missing: Maybe[Int] = Err(null)
      assert(
        failed.to[Result[Int, String]] eq failed,
        failed.to[Result[Int, String | Null]] eq failed,
        widened.to[Result[Int, String | Null]] eq failed,
        failed.to[Result[AnyVal, Any]] eq failed,
        missing.to[Maybe[Int]] eq missing,
        missing.to[Option[Int]].isEmpty,
        Ok(1).to[Option[Int]].contains(1),
        failed.to[Maybe[Int]].isEmpty,
        failed.to[Option[Int]].isEmpty,
        failed.to[Seq[Int]].isEmpty
      )

    test("custom Result adapters work at into parameters and explicit conversions"):
      case class Code(n: Int) derives CanEqual
      given ToResult[Int, String, Code] = c => Result.cond(c.n >= 0, c.n, "negative")
      given FromResult[Int, String, Code] = _.fold(Code(_), _ => Code(-1))
      def read(c: into[Code]): Code = c
      val success = Result.from(Code(7))
      val failure = Result.from(Code(-2))
      assert(success == Ok(7), failure == Err("negative"))
      assert(read(success) == Code(7), failure.to[Code] == Code(-1))

    test("Result conforms directly to IterableOnce[T] and preserves LUB in heterogeneous lists"):
      val ok: Result[Int, String] = Result.ok(7)
      val err: Result[Int, String] = Result.err("nope")
      val str: Result[String, String] = Result.ok("hi")
      val okIter: IterableOnce[Int] = ok
      val errIter: IterableOnce[Int] = err
      val collected = List(ok, err, Result.ok(9)).flatMap(identity)
      val hetero = List(ok, str, err)
      val same: Result[Int, Int] = Result.ok(5)
      assert(
        okIter.knownSize == 1,
        errIter.knownSize == 0,
        okIter.iterator.toList == List(7),
        errIter.iterator.isEmpty,
        collected == List(7, 9),
        hetero.count(_.isOk) == 2,
        hetero.flatMap(_.errOption) == List("nope"),
        same.merge == 5
      )

    test("maps successful results"):
      val result: Result[Int, String] = Ok(2)
      assert(result.map(_ + 1) == Ok(3))

    test("preserves failed results"):
      val result: Result[Int, String] = Err("boom")
      assert(result.map(_ + 1) == Err("boom"))

    test("reuses the error box when the success type changes"):
      val result: Result[Option[Int], String] = Err("boom")
      val original = result.asInstanceOf[AnyRef]
      val mapped = result.map(_.isDefined)
      val chained = result.flatMap[String, Any](_ => Ok("unused"))
      val flattened = result.flatten[Int, String]("missing")
      assert(mapped.asInstanceOf[AnyRef] eq original)
      assert(chained.asInstanceOf[AnyRef] eq original)
      assert(flattened.asInstanceOf[AnyRef] eq original)

    test("reuses the success box when the error type changes"):
      val result: Result[Int, Result[Int, String]] = Ok(1000)
      val original = result.asInstanceOf[AnyRef]
      val mapped = result.mapErr(_ => false)
      val chained = result.handleErr[Any, Boolean](_ => Err(false))
      val joined = result.joinErr[Int, String]
      assert(mapped.asInstanceOf[AnyRef] eq original)
      assert(chained.asInstanceOf[AnyRef] eq original)
      assert(joined.asInstanceOf[AnyRef] eq original)

    test("map and mapErr allocate fresh wrappers with value equality"):
      final case class Value(n: Int) derives CanEqual
      val value = Value(1)
      val replacement = Value(1)
      val good: Result[Value, Value] = Ok(value)
      val bad: Result[Value, Value] = Err(value)
      assert(good.map(identity) == good)
      assert(bad.mapErr(identity) == bad)
      assert(good.map(_ => replacement).fold(_ eq replacement, _ => false))
      assert(bad.mapErr(_ => replacement).fold(_ => false, _ eq replacement))
