package redef.benchmark

import java.util.concurrent.TimeUnit
import org.openjdk.jmh.annotations.*
import redef.typeclass.Semigroup.given
import redef.data.{Err, Maybe, Ok, Result, maybe}

/**
 * Regression JMH benchmarks for `redef.data.Result` and `Maybe`.
 *
 * Measures construction, pattern matching, functor/bifunctor transforms,
 * error-accumulating applicative operations (`product`, `ap`, `traverse`),
 * sequential chaining (`andThen`), fold elimination, and direct-style scopes.
 */
@State(Scope.Thread)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.NANOSECONDS)
@Fork(value = 2, jvmArgsAppend = Array("-Xms512m", "-Xmx512m"))
@Warmup(iterations = 4, time = 250, timeUnit = TimeUnit.MILLISECONDS)
@Measurement(iterations = 5, time = 300, timeUnit = TimeUnit.MILLISECONDS)
class ResultBench extends scala.caps.Stateful:
  @Param(Array("0", "50", "100"))
  var errorPercent: Int = 0

  private val inputs = new Array[Int](1024)
  private val results = new Array[Result[Int, Int]](inputs.length)
  private val maybes = new Array[Maybe[Int]](inputs.length)
  private val tasks = new Array[Result[Unit, Int]](inputs.length)
  private val listResults = new Array[Result[Int, List[Int]]](inputs.length)
  private val batch = new Array[List[Int]](64)
  private val vectorBatch = new Array[Vector[Int]](64)
  private var cursor = 0

  private update def next(): Int =
    val index = cursor
    cursor = (index + 1) & (inputs.length - 1)
    index

  private def makeResult(n: Int): Result[Int, Int] =
    if n < 0 then Err(n) else Ok(n)

  private def makeListResult(n: Int): Result[Int, List[Int]] =
    if n < 0 then Err(n :: Nil) else Ok(n)

  @Setup update def prepare(): Unit =
    val random = new java.util.Random(42)
    for i <- inputs.indices do
      val n = 1000 + i
      inputs(i) = if i < inputs.length * errorPercent / 100 then -n else n
      val j = random.nextInt(i + 1)
      val tmp = inputs(j)
      inputs(j) = inputs(i)
      inputs(i) = tmp

    for i <- inputs.indices do
      results(i) = makeResult(inputs(i))
      maybes(i) = results(i).toMaybe
      tasks(i) = results(i).andThen(_ => Ok.unit)
      listResults(i) = makeListResult(inputs(i))

    for i <- batch.indices do
      val start = i * 16
      val slice = inputs.slice(start, start + 16)
      batch(i) = slice.toList
      vectorBatch(i) = slice.toVector

  // Escaping construction & pattern match
  @Benchmark update def construct(): Any = makeResult(inputs(next()))

  @Benchmark update def matchBranch(): Int = results(next()) match
    case Ok(n)  => n + 1
    case Err(e) => e - 1

  // Functor / Bifunctor / Recovery on prebuilt inputs
  @Benchmark update def mapOk(): Any = results(next()).map(_ + 1)

  @Benchmark update def mapErr(): Any = results(next()).mapErr(_ - 1)

  @Benchmark update def bimap(): Any = results(next()).bimap(_ + 1, _ - 1)

  @Benchmark update def andThenStep(): Any = results(next()).andThen(x => Ok(x + 1))

  @Benchmark update def handleErrStep(): Any = results(next()).handleErr(e => Err(e - 1))

  // Local pipelines (primitive return allows HotSpot escape analysis)
  @Benchmark update def pipelineAndThen(): Int =
    makeResult(inputs(next())).map(_ + 1).andThen(x => Ok(x * 2)).getOrElse(-1)

  @Benchmark update def pipelineFold(): Int =
    makeResult(inputs(next())).fold(x => (x + 1) * 2, _ => -1)

  @Benchmark update def pipelineFoldFromResult(): Int =
    results(next()).fold(x => (x + 1) * 2, _ => -1)

  @Benchmark update def pipelineUnfoldCps(): Int =
    val n = inputs(next())
    Result.unfold[Int, Int, Int](x => x, _ => -1):
      val x = if n < 0 then Result.unfold.raise(n) else n
      (x + 1) * 2

  @Benchmark update def pipelineUnfoldFromResult(): Int =
    val r = results(next())
    Result.unfold[Int, Int, Int](x => x, _ => -1):
      val x = r.ok
      (x + 1) * 2

  @Benchmark update def chainAndThen(): Any =
    makeResult(inputs(next())).map(_ + 1).andThen(x => Ok(x * 2))

  // Error-accumulating Applicative operations
  @Benchmark update def productAccumulate(): Any =
    val i = next()
    listResults(i).product(listResults((i + 1) & (inputs.length - 1)))

  @Benchmark update def map2Accumulate(): Any =
    val i = next()
    listResults(i).map2(listResults((i + 1) & (inputs.length - 1)))(_ + _)

  @Benchmark update def traverseAccumulate(): Any =
    val b = batch(next() & (batch.length - 1))
    Result.traverse(b)(makeListResult)

  @Benchmark update def traverseAllListAccumulate(): Any =
    val b = batch(next() & (batch.length - 1))
    Result.traverseAll(b)(makeResult)

  @Benchmark update def traverseAllVectorAccumulate(): Any =
    val b = vectorBatch(next() & (vectorBatch.length - 1))
    Result.traverseAll(b)(makeResult)

  // Load both prebuilt operands before entering the scope or the andThen control.
  @Benchmark update def andThenFailFast(): Any =
    val i = next()
    val a = results(i)
    val b = results((i + 1) & (inputs.length - 1))
    a.andThen(x => b.map(y => x + y))

  @Benchmark update def directFailFast(): Any =
    val i = next()
    val a = results(i)
    val b = results((i + 1) & (inputs.length - 1))
    Result[Int, Int] { a.ok + b.ok }

  @Benchmark update def directMaybe(): Any =
    val i = next()
    val a = maybes(i)
    val b = maybes((i + 1) & (inputs.length - 1))
    maybe[Int] { a.ok + b.ok }

  @Benchmark update def directTask(): Any =
    val i = next()
    val a = tasks(i)
    val b = tasks((i + 1) & (inputs.length - 1))
    Result.task[Int]:
      a.check
      b.check

  @Benchmark update def directAccumulate(): Any =
    val i = next()
    val a = listResults(i)
    val b = listResults((i + 1) & (inputs.length - 1))
    Result.accumulate[Int, List[Int]]:
      val x = a.acc
      val y = b.acc
      x.ok + y.ok

  @Benchmark update def directAccumulateLift(): Any =
    val i = next()
    val a = results(i)
    val b = results((i + 1) & (inputs.length - 1))
    Result.accumulate[Int, List[Int]]:
      val x = a.accErr
      val y = b.accErr
      x.ok + y.ok
