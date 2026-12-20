package redef.testing

import redef.data.{Err, Ok, Optional, Present, Result, Try}
import utest.*
import scala.caps.{SharedCapability, Stateful}

object ResultSuite extends TestSuite:
  private sealed trait Domain
  private case object Parse extends Domain
  private case object Lookup extends Domain
  private case object Other extends Domain

  val tests = Tests:
    test("infer widened supertype on base ops and exact union on *Union ops"):
      val source: Result[Int, Parse.type] = Ok(1)
      val failed: Result[Int, Parse.type] = Err(Parse)
      val next: Result[Int, Lookup.type] = Err(Lookup)
      val nested: Result[Result[Int, Lookup.type], Parse.type] = Ok(next)
      val missing: Result[Option[Int], Parse.type] = Ok(None)

      // Base ops widen to the common supertype (Domain) without an expected type.
      val widenedChained = source.andThen(_ => next)
      val widenedViaFor = for x <- source; y <- next yield x + y
      val widenedEnsure = source.ensure(Lookup)(_ < 0)
      val widenedEnsureOr = source.ensureOr(_ => Lookup)(_ < 0)
      val widenedFiltered = source.filterOrElse(_ < 0, Lookup)
      val widenedJoined = nested.joinOk
      val widenedFlat = nested.flatten
      val widenedRequired = missing.flatten(Lookup)
      val widenedAnd = failed.and(next)
      val widenedPair = failed.zip(next)
      val widenedList: List[Result[Int, Domain]] = List(
        widenedChained,
        widenedViaFor,
        widenedEnsure,
        widenedEnsureOr,
        widenedFiltered,
        widenedJoined,
        widenedFlat,
        widenedRequired
      )

      // *Union ops preserve exact reachable union errors without an expected type.
      val chained = source.andThenUnion(_ => next)
      val bound = source.flatMapUnion(_ => next)
      val ensured = source.ensureUnion(Lookup)(_ < 0)
      val ensuredOr = source.ensureOrUnion(_ => Lookup)(_ < 0)
      val filtered = source.filterOrElseUnion(_ < 0, Lookup)
      val joined = nested.joinOkUnion
      val flat = nested.flattenUnion
      val required = missing.flattenUnion(Lookup)
      val anded = failed.andUnion(next)
      val pair = failed.zipUnion(next)
      val replaced = failed.orElse(next)
      val recovered = failed.orElse(Ok(2))
      type Both = Parse.type | Lookup.type
      val results: List[Result[Int, Both]] =
        List(chained, bound, ensured, ensuredOr, filtered, joined, flat, required)
      val paired: Result[(Int, Int), Both] = anded
      val errors: Result[(Int, Int), List[Both]] = pair
      val fallback: Result[Int, Lookup.type] = replaced
      val pure: Result[Int, Nothing] = recovered
      assert(
        widenedList.forall(_ == next),
        widenedAnd == Err(Parse),
        widenedPair == Err(List(Parse, Lookup)),
        results.forall(_ == next),
        paired == Err(Parse),
        errors == Err(List(Parse, Lookup)),
        fallback == next,
        pure == Ok(2)
      )

    test("traverseAll visits each input once, preserves shape, and keeps duplicate errors on sequences"):
      var calls = 0
      val iterResult = Result.traverseAll(Iterator(1, -2, 3, -4, -2)): n =>
        calls += 1
        if n < 0 then Err(n) else Ok(n)
      val vecResult: Result[Vector[Int], Vector[Int]] =
        Result.traverseAll(Vector(1, -2, 3, -4, -2))(n => if n < 0 then Err(n) else Ok(n))
      val setResult: Result[Set[Int], Set[Int]] =
        Result.traverseAll(Set(1, -2, -4))(n => if n < 0 then Err(n) else Ok(n))
      assert(
        calls == 5,
        iterResult == Err(List(-2, -4, -2)),
        vecResult == Err(Vector(-2, -4, -2)),
        setResult == Err(Set(-2, -4))
      )

    test("accumulating traverse, product and ap combine errors with Semigroup"):
      import redef.typeclass.Semigroup.given
      val a: Result[Int, List[String]] = Err(List("a"))
      val b: Result[Int, List[String]] = Err(List("b"))
      assert(a.product(b) == Err(List("a", "b")))
      assert(a.findOk(b) == Err(List("a", "b")))
      assert(a.findOk(Ok(1)) == Ok(1))
      assert(Result.sequence(List(a, Ok(2), b)) == Err(List("a", "b")))

    test("sequence uses the caller's Semigroup for three or more errors"):
      import redef.typeclass.Semigroup
      given String is Semigroup = Semigroup.instance[String](_ + ":" + _)
      val inputs: List[Result[Int, String]] = List(Err("a"), Ok(1), Err("b"), Err("c"), Err("d"))
      assert(Result.sequence(inputs) == Err("a:b:c:d"))

    test("traverse, sequence, and traverseAll preserve collection shapes for Seq, List, Vector, Set, ArraySeq, and LazyList"):
      import redef.typeclass.Semigroup.given
      import scala.collection.immutable.{ArraySeq, Seq}
      val vec: Result[Vector[Int], List[String]] = Result.traverse(Vector(1, 2, 3))(n => Ok(n + 1))
      val seq: Result[Seq[Int], List[String]] = Result.traverse(Seq(1, 2, 3))(n => Ok(n + 1))
      val set: Result[Set[Int], List[String]] = Result.traverse(Set(1, 2))(n => Ok(n + 1))
      val arr: Result[ArraySeq[Int], List[String]] =
        Result.traverse(ArraySeq(1, 2, 3))(n => Ok(n + 1))
      val lazyL: Result[LazyList[Int], List[String]] =
        Result.traverse(LazyList(1, 2))(n => Ok(n + 1))
      val seqVec: Result[Vector[Int], List[String]] =
        Result.sequence(Vector(Result.ok[Int, List[String]](1), Ok(2)))
      val allVecOk: Result[Vector[Int], Vector[String]] =
        Result.traverseAll(Vector(1, 2))(n => Ok(n * 2))
      val allVecErr: Result[Vector[Int], Vector[String]] =
        Result.traverseAll(Vector(1, -2, -3))(n => if n < 0 then Err(s"bad:$n") else Ok(n))
      val allSeqErr: Result[Seq[Int], Seq[String]] =
        Result.traverseAll(Seq(-1, 2, -3))(n => if n < 0 then Err(s"bad:$n") else Ok(n))
      assert(
        vec == Ok(Vector(2, 3, 4)),
        seq == Ok(Seq(2, 3, 4)),
        set == Ok(Set(2, 3)),
        arr == Ok(ArraySeq(2, 3, 4)),
        lazyL == Ok(LazyList(2, 3)),
        seqVec == Ok(Vector(1, 2)),
        allVecOk == Ok(Vector(2, 4)),
        allVecErr == Err(Vector("bad:-2", "bad:-3")),
        allSeqErr == Err(Seq("bad:-1", "bad:-3"))
      )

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

    test("capture checking allows impure callbacks and capturing iterables"):
      import redef.typeclass.Semigroup.given
      class Counter extends SharedCapability, Stateful:
        var count = 0
        update def bump(): Int =
          count += 1
          count
      def run(using c: Counter): Result[List[Int], List[String]] =
        val capIter: Iterator[Int]^{c} = Iterator.fill(3)(c.bump())
        val traversed = Result.traverse(capIter)(n => Result.ok[Int, List[String]](n))
        val capIter2: Iterator[Int]^{c} = Iterator.fill(2)(c.bump())
        val allTraversed = Result.traverseAll(capIter2)(n => Ok(n))
        val capIter3: Iterator[Result[Int, List[String]]]^{c} =
          Iterator.fill(2)(Ok(c.bump()))
        val sequenced = Result.sequence(capIter3)
        for
          a <- traversed
          b <- allTraversed
          d <- sequenced
        yield a ++ b ++ d
      val counter = new Counter
      assert(run(using counter) == Ok((1 to 7).toList), counter.count == 7)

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
      final case class Value(n: Int)
      val value = Value(1)
      val replacement = Value(1)
      val good: Result[Value, Value] = Ok(value)
      val bad: Result[Value, Value] = Err(value)
      assert(good.map(identity) == good)
      assert(bad.mapErr(identity) == bad)
      assert(good.map(_ => replacement).fold(_ eq replacement, _ => false))
      assert(bad.mapErr(_ => replacement).fold(_ => false, _ eq replacement))

    test("maps present optional values"):
      val mapped = Optional(2).map(_ + 1)
      val empty = Optional[String](null)
      assert(mapped == Present(3))
      assert(empty.isEmpty)

    test("optional map reuses a product only for the same reference"):
      final case class Item(id: Int)
      val item = Item(1)
      val replacement = Item(1)
      val p = Present(item)
      var calls = 0
      val same = p.map[AnyRef](x => { calls += 1; x })
      val changed = p.map(_ => replacement)
      assert(calls == 1, same.asInstanceOf[AnyRef] eq p, changed.get eq replacement)

    test("captures non-fatal exceptions"):
      val result: Try[Int] = Try(1 / 0)
      assert(result.isErr)

object UtestMain:
  def main(args: Array[String]): Unit =
    val suites = Seq(
      "ResultSuite" -> ResultSuite.tests,
      "ResultValuesSuite" -> ResultValuesSuite.tests,
      "ResultControlSuite" -> ResultControlSuite.tests
    )
    val results = suites.map((name, tests) => name -> TestRunner.runAndPrint(tests, name))
    val (_, _, failures) = TestRunner.renderResults(results)
    if failures > 0 then sys.exit(1)
