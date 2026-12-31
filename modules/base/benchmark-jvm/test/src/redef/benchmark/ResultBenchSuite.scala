package redef.benchmark

import redef.data.{Err, Maybe, Ok, Result}
import utest.*

/** Run a full input cycle for each error rate, including the rare-error profile. */
object ResultBenchSuite extends TestSuite:
  private val rates = List(0, 1, 50, 100)

  private def prepared(rate: Int): ResultBench^ =
    val bench = new ResultBench
    bench.errorPercent = rate
    bench.prepare()
    bench

  val tests = Tests:
    test("pipelines, fold, unfold CPS, and pattern match agree across error rates"):
      for rate <- rates do
        val pipe = prepared(rate)
        val folded = prepared(rate)
        val foldedRes = prepared(rate)
        val unfoldCps = prepared(rate)
        val unfoldRes = prepared(rate)
        val matched = prepared(rate)
        var failures = 0
        for _ <- 0 until 1024 do
          val p = pipe.pipelineAndThen()
          val f = folded.pipelineFold()
          val fr = foldedRes.pipelineFoldFromResult()
          val uc = unfoldCps.pipelineUnfoldCps()
          val ur = unfoldRes.pipelineUnfoldFromResult()
          val branch = matched.matchBranch()
          val expected = if branch < 0 then -1 else branch * 2
          assert(p == expected, f == expected, fr == expected, uc == expected, ur == expected)
          if p == -1 then failures += 1
        assert(failures == rate * 1024 / 100)

    test("unchanged branch preserves box identity on map, mapErr, andThen, and handleErr"):
      val ok: Result[Int, Int] = Ok(1000)
      val err: Result[Int, Int] = Err(-1000)
      assert(err.map(_ + 1) eq err)
      assert(err.andThen(x => Ok(x + 1)) eq err)
      assert(ok.mapErr(_ - 1) eq ok)
      assert(ok.handleErr(e => Err(e - 1)) eq ok)

    test("pair benchmarks return the sum, first failure, or all failures in input order"):
      for rate <- rates do
        val prod = prepared(rate)
        val m2 = prepared(rate)
        val dirAcc = prepared(rate)
        val dirLift = prepared(rate)
        val dirFast = prepared(rate)
        val chained = prepared(rate)
        val dirMaybe = prepared(rate)
        val dirTask = prepared(rate)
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
          val c = chained.andThenFailFast().asInstanceOf[Result[Int, Int]]
          val opt = dirMaybe.directMaybe().asInstanceOf[Maybe[Int]]
          val task = dirTask.directTask().asInstanceOf[Result[Unit, Int]]
          assert(c == f)
          p match
            case Ok((x, y))  => assert(f == Ok(x + y), opt == Ok(x + y), task eq Ok.unit)
            case Err(h :: _) => assert(f == Err(h), opt == Maybe.empty[Int], task == Err(h))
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
