package redef.testing

import redef.data.{Err, Ok, Result}
import utest.*

object ResultDirectSuite extends TestSuite:
  val tests = Tests:
    test("direct style fail-fast with Result { a.ok + b.ok } without extra imports"):
      val a: Result[Int, String] = Result.ok(20)
      val b: Result[Int, String] = Result.ok(22)
      val bad: Result[Int, String] = Result.err("boom")
      val sum: Result[Int, String] = Result { a.ok + b.ok }
      val failed: Result[Int, String] = Result { a.ok + bad.ok + b.ok }
      val checked: Result[Unit, String] = Result.task { Result.ok(()).check }
      val raised: Result[Int, String] = Result { Result.raise("early") }
      assert(sum == Ok(42), failed == Err("boom"), checked == Ok.unit, raised == Err("early"))

    test("unfold uses its own handler even with a local function of the same type"):
      val failed: Result[Int, String] = Err("bad")
      val unwrapped = Result.unfold[Int, String, Int](_ + 1, _.length):
        given (String => Int) = _ => 99
        failed.ok
      val raised = Result.unfold[Int, String, Int](_ + 1, _.length):
        given (String => Int) = _ => 99
        Result.unfold.raise("stop")
      assert(unwrapped == 3, raised == 4)

    test("nested unfold exits the nearest scope that accepts the error"):
      val failed: Result[Int, String] = Err("outer")
      val outer = Result.unfold[Int, String, Int](_ + 1, _ => -7):
        val inner = Result.unfold[Int, Double, Int](_ + 2, _ => -8):
          failed.ok
        inner + 5
      val local = Result.unfold[Int, String, Int](_ + 1, _ => -7):
        val inner = Result.unfold[Int, String, Int](_ + 2, _ => -8):
          failed.ok
        inner + 5
      assert(outer == -7, local == -2)

    test("unfold runs the selected handler once after the body's finally block"):
      def run(input: Result[Int, String]): List[String] =
        val events = List.newBuilder[String]
        Result.unfold[Int, String, Unit](n => events += s"ok:$n", e => events += s"err:$e"):
          try input.ok + 1
          finally events += "closed"
        events.result()
      assert(run(Ok(2)) == List("closed", "ok:3"), run(Err("bad")) == List("closed", "err:bad"))

    test("direct style accumulating with Result.accumulate without extra imports"):
      import redef.typeclass.Semigroup.given
      val okA: Result[Int, List[String]] = Result.ok(20)
      val okB: Result[Int, List[String]] = Result.ok(22)
      val errA: Result[Int, List[String]] = Result.err(List("bad a"))
      val errB: Result[Int, List[String]] = Result.err(List("bad b"))

      val sum: Result[Int, List[String]] = Result.accumulate:
        val x = okA.acc
        val y = okB.acc
        assert(x.toOption == Some(20), y.toOption == Some(22))
        x.ok + y.ok
      assert(sum == Ok(42))

      val both: Result[Int, List[String]] = Result.accumulate:
        val x = errA.acc
        val y = errB.acc
        assert(x.toOption == None, y.toOption == None)
        x.ok + y.ok
      assert(both == Err(List("bad a", "bad b")))

      // Explicit `.accErr` lifts bare errors via Factory into List / Vector / Set, while `record` / `ensure` take exact `E`.
      val mixed: Result[String, List[String]] = Result.accumulate:
        val a = (Result.err("e1"): Result[Int, String]).accErr
        val b = (Result.ok(10): Result[Int, String]).accErr
        val c = (Result.err("e2"): Result[Int, String]).accErr
        Result.accumulate.ensure(false, List("e3"))
        s"${a.ok}-${b.ok}-${c.ok}"
      assert(mixed == Err(List("e1", "e2", "e3")))

      val vecLifted = Result.accumulate[Int, Vector[String]]:
        val a = (Result.err("v1"): Result[Int, String]).accErr
        val b = (Result.err(Vector("v2", "v3")): Result[Int, Vector[String]]).acc
        Result.accumulate.record(Vector("v4"))
        a.ok + b.ok
      assert(vecLifted == Err(Vector("v1", "v2", "v3", "v4")))

      val setLifted: Result[Int, Set[String]] = Result.accumulate:
        val a = (Result.err("s1"): Result[Int, String]).accErr
        val b = (Result.err("s2"): Result[Int, String]).accErr
        a.ok + b.ok
      assert(setLifted == Err(Set("s1", "s2")))

      // Explicit `toErr(factory)` works with any Factory including Vector, Set, ArraySeq, and Map.
      val kv: Result[Int, (String, String)] = Result.err("age" -> "negative")
      assert(
        (Result.err("x"): Result[Int, String]).toErr(Vector) == Err(Vector("x")),
        kv.toErr(Map) == Err(Map("age" -> "negative"))
      )

      // Errors recorded without unwrapping an Acc still fail the block.
      val recordedOnly: Result[Int, List[String]] = Result.accumulate:
        Result.accumulate.ensure(false, List("late"))
        99
      assert(recordedOnly == Err(List("late")))

    test("accErr counts registrations in order and the first failed read stops the block"):
      import redef.typeclass.Semigroup.given
      val bad: Result[Int, String] = Err("a")
      var visited = false
      val result = Result.accumulate[Int, List[String]]:
        Result.accumulate.ensure[List[String]](true, sys.error("unused error"))
        val first = bad.accErr
        Result.accumulate.record(List("b"))
        bad.accErr
        Result.accumulate.record(List("c"))
        val value = first.ok
        visited = true
        bad.accErr.ok + value
      assert(!visited, result == Err(List("a", "b", "a", "c")))

    test("a handle checkpoints its owner even inside another block with the same error type"):
      import redef.typeclass.Semigroup.given
      type Errors = List[String]
      val bad: Result[Int, Errors] = Err(List("outer"))
      val good: Result[Int, Errors] = Ok(7)
      var continued = false
      val result = Result.accumulate[Int, Errors]:
        val h = bad.acc
        val wrapped = Ok(h).withErr[Errors].acc
        assert(wrapped.toOption.isDefined)
        val inner = Result.accumulate[Int, Errors]:
          val local = good.acc
          val read = () => local.ok
          assert(read() == 7)
          h.ok + 1
        continued = true
        inner.getOrElse(0)
      assert(!continued, result == bad)

    test("a successful handle preserves null and checkpoints later failures"):
      import redef.typeclass.Semigroup.given
      var continued = false
      val result = Result.accumulate[Null, List[String]]:
        val h = (Ok(null): Result[Null, List[String]]).acc
        Result.accumulate.record(List("later"))
        assert(h.toOption == Some(null))
        val value = h.ok
        continued = true
        value
      assert(!continued, result.errOption == Some(List("later")))
