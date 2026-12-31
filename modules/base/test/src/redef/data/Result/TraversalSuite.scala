package redef.testing

import redef.data.{Err, Ok, Result}
import utest.*
import scala.caps.{SharedCapability, Stateful}

object ResultTraversalSuite extends TestSuite:
  val tests = Tests:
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

    test("ap puts the function error first and product, combine and sequence use input order"):
      import redef.typeclass.Semigroup.given
      val a: Result[String, List[String]] = Err(List("a"))
      val b: Result[String, List[String]] = Err(List("b"))
      val f: Result[String => Int, List[String]] = Err(List("function"))
      val left: Result[String, List[String]] = Ok("left")
      val right: Result[String, List[String]] = Ok("right")
      assert(a.ap(f) == Err(List("function", "a")))
      assert(a.product(b) == Err(List("a", "b")))
      assert(left.combine(right) == Ok("leftright"))
      assert(a.combine(b) == Err(List("a", "b")))
      assert(a.findOk(b) == Err(List("a", "b")))
      assert(a.findOk(left) == left)
      assert(Result.sequence(List(a, right, b)) == Err(List("a", "b")))

    test("a null error payload participates in both pair and builder accumulation"):
      import redef.typeclass.Semigroup
      type Error = String | Null
      given Error is Semigroup = Semigroup.instance[Error]((x, y) => s"$x:$y")
      val inputs: List[Result[Int, Error]] = List(Err("a"), Ok(1), Err(null), Err("b"), Err("c"))
      assert(Result.sequence(inputs.take(3)).errOption.contains("a:null"))
      assert(Result.sequence(inputs).errOption.contains("a:null:b:c"))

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
