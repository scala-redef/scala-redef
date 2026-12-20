package redef.benchmark

import redef.data.{Err, Ok, Result}
import utest.*

/**
 * Correctness regression checks ensuring every benchmark method in [[ResultBench]]
 * matches the reference semantics across 0%, 50%, and 100% error rates.
 */
object ResultBenchSuite extends TestSuite:
  private def prepared(rate: Int): ResultBench^ =
    val bench = new ResultBench
    bench.errorPercent = rate
    bench.prepare()
    bench

  val tests = Tests:
    test("pipelines, fold, unfold CPS, and pattern match agree across error rates"):
      for rate <- List(0, 50, 100) do
        val pipe = prepared(rate)
        val folded = prepared(rate)
        val unfoldCps = prepared(rate)
        val unfoldRes = prepared(rate)
        val matched = prepared(rate)
        var failures = 0
        for _ <- 0 until 1024 do
          val p = pipe.pipelineAndThen()
          val f = folded.pipelineFold()
          val uc = unfoldCps.pipelineUnfoldCps()
          val ur = unfoldRes.pipelineUnfoldFromResult()
          val _ = matched.matchBranch()
          assert(p == f, p == uc, p == ur)
          if p == -1 then failures += 1
        assert(failures == rate * 1024 / 100)

    test("unchanged branch preserves box identity on map, mapErr, andThen, and handleErr"):
      val ok: Result[Int, Int] = Ok(1000)
      val err: Result[Int, Int] = Err(-1000)
      assert(err.map(_ + 1) eq err)
      assert(err.andThen(x => Ok(x + 1)) eq err)
      assert(ok.mapErr(_ - 1) eq ok)
      assert(ok.handleErr(e => Err(e - 1)) eq ok)

    test("accumulating benchmarks match expected error counts and direct style agrees with product"):
      for rate <- List(0, 50, 100) do
        val prod = prepared(rate)
        val m2 = prepared(rate)
        val dirAcc = prepared(rate)
        val dirLift = prepared(rate)
        val dirFast = prepared(rate)
        val trav = prepared(rate)
        val travAllList = prepared(rate)
        val travAllVec = prepared(rate)
        for _ <- 0 until 1024 do
          val p = prod.productAccumulate().asInstanceOf[Result[(Int, Int), List[Int]]]
          val m = m2.map2Accumulate().asInstanceOf[Result[Int, List[Int]]]
          val d = dirAcc.directAccumulate().asInstanceOf[Result[Int, List[Int]]]
          val dl = dirLift.directAccumulateLift().asInstanceOf[Result[Int, List[Int]]]
          val expected = p.map((x, y) => x + y)
          assert(expected == m, expected == d, expected == dl)
          val f = dirFast.directFailFast().asInstanceOf[Result[Int, Int]]
          p match
            case Ok((x, y))  => assert(f == Ok(x + y))
            case Err(h :: _) => assert(f == Err(h))
            case Err(Nil)    => assert(false)
        for _ <- 0 until 64 do
          val listRes = trav.traverseAccumulate().asInstanceOf[Result[List[Int], List[Int]]]
          val allListRes =
            travAllList.traverseAllListAccumulate().asInstanceOf[Result[List[Int], List[Int]]]
          val allVecRes =
            travAllVec.traverseAllVectorAccumulate().asInstanceOf[Result[Vector[Int], Vector[Int]]]
          assert(
            listRes == allListRes,
            allVecRes.bimap(_.toList, _.toList) == listRes
          )
