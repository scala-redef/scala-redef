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

      val vecLifted: Result[Int, Vector[String]] = Result.accumulate:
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

      var reachedAfterCheckpoint = false
      val stopped: Result[Int, List[String]] = Result.accumulate:
        Result.accumulate.record(List("first"))
        Result.accumulate.record(List("second"))
        Result.accumulate.checkpoint
        reachedAfterCheckpoint = true
        1
      assert(!reachedAfterCheckpoint, stopped == Err(List("first", "second")))

      // Errors recorded without unwrapping an Acc still fail the block.
      val recordedOnly: Result[Int, List[String]] = Result.accumulate:
        Result.accumulate.ensure(false, List("late"))
        99
      assert(recordedOnly == Err(List("late")))
