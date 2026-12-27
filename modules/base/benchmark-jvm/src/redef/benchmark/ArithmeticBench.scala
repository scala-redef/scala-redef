package redef.benchmark

import java.util.concurrent.TimeUnit
import org.openjdk.jmh.annotations.*
import redef.math.Arithmetic.*
import redef.typeclass.FixedWidthInt

/** Each invocation advances one pair. Negation reads only the first operand. */
@State(Scope.Thread)
@BenchmarkMode(Array(Mode.AverageTime))
@OutputTimeUnit(TimeUnit.NANOSECONDS)
@Fork(2)
@Warmup(iterations = 4, time = 250, timeUnit = TimeUnit.MILLISECONDS)
@Measurement(iterations = 5, time = 300, timeUnit = TimeUnit.MILLISECONDS)
class ArithmeticBench extends scala.caps.Stateful:
  private[benchmark] val pairCount = 2048
  private val operands = new Array[Long](pairCount * 2)
  private val distances = new Array[Int](pairCount)
  private var cursor = 0

  @Setup update def prepare(): Unit =
    val rng = new java.util.Random(42)
    for i <- operands.indices do
      operands(i) = if (i & 2) == 0 then rng.nextInt(15) - 7L else rng.nextLong()

    // Uniform random Int counts almost never exercise a shift within the word.
    val counts = Array(-1, 0, 1, 2, 3, 6, 7, 8, 14, 15, 16, 30, 31, 32, 62, 63, 64, Int.MaxValue)
    for i <- distances.indices do distances(i) = counts(rng.nextInt(counts.length))

  final def inputs(i: Int): Long = operands(i)
  final def shifts(pair: Int): Int = distances(pair)

  // A private method would need an inline access bridge that loses the `update` modifier.
  final update def next(): Int =
    cursor = (cursor + 2) & (operands.length - 1)
    cursor

  private inline update def bytes(inline op: (Byte, Byte) => Byte): Byte =
    val i = next()
    op(inputs(i).toByte, inputs(i + 1).toByte)

  private inline update def shorts(inline op: (Short, Short) => Short): Short =
    val i = next()
    op(inputs(i).toShort, inputs(i + 1).toShort)

  private inline update def ints(inline op: (Int, Int) => Int): Int =
    val i = next()
    op(inputs(i).toInt, inputs(i + 1).toInt)

  private inline update def longs(inline op: (Long, Long) => Long): Long =
    val i = next()
    op(inputs(i), inputs(i + 1))

  private inline update def shift[A](inline op: (Long, Int) => A): A =
    val i = next()
    op(inputs(i), shifts(i / 2))

  private inline def mixed[A: FixedWidthInt](x: A, y: A): A = (x +% y) -| y
  private def genericMixed[A: FixedWidthInt](x: A, y: A): A = mixed(x, y)

  // Keep a separate control for the erased call boundary that HotSpot can otherwise inline away.
  @CompilerControl(CompilerControl.Mode.DONT_INLINE)
  private def noInlineMixed[A: FixedWidthInt](x: A, y: A): A = mixed(x, y)

  @Benchmark update def polymorphicMixed(data: DispatchInputs^): Any =
    val pair = data(next() / 2)
    genericMixed(pair.x, pair.y)(using pair.ring)

  @Benchmark update def byteNativeAdd(): Byte = bytes((x, y) => (x + y).toByte)
  @Benchmark update def byteWrapAdd(): Byte = bytes(_ +% _)
  @Benchmark update def byteSatAdd(): Byte = bytes(_ +| _)
  @Benchmark update def byteNativeSub(): Byte = bytes((x, y) => (x - y).toByte)
  @Benchmark update def byteWrapSub(): Byte = bytes(_ -% _)
  @Benchmark update def byteSatSub(): Byte = bytes(_ -| _)
  @Benchmark update def byteNativeMul(): Byte = bytes((x, y) => (x * y).toByte)
  @Benchmark update def byteWrapMul(): Byte = bytes(_ *% _)
  @Benchmark update def byteSatMul(): Byte = bytes(_ *| _)
  @Benchmark update def byteNativeNeg(): Byte = (-inputs(next()).toByte).toByte
  @Benchmark update def byteWrapNeg(): Byte = inputs(next()).toByte.wrappingNegate
  @Benchmark update def byteNativeShift(): Byte = shift((x, k) => (x.toByte << k).toByte)
  @Benchmark update def byteSatShift(): Byte = shift((x, k) => x.toByte <<| k)
  @Benchmark update def byteDirectMixed(): Byte = bytes((x, y) => (x +% y) -| y)
  @Benchmark update def byteMixed(): Byte = bytes(mixed[Byte])
  @Benchmark update def byteGenericMixed(): Byte = bytes(genericMixed[Byte])
  @Benchmark update def byteNoInlineMixed(): Byte = bytes(noInlineMixed[Byte])

  @Benchmark update def shortNativeAdd(): Short = shorts((x, y) => (x + y).toShort)
  @Benchmark update def shortWrapAdd(): Short = shorts(_ +% _)
  @Benchmark update def shortSatAdd(): Short = shorts(_ +| _)
  @Benchmark update def shortNativeSub(): Short = shorts((x, y) => (x - y).toShort)
  @Benchmark update def shortWrapSub(): Short = shorts(_ -% _)
  @Benchmark update def shortSatSub(): Short = shorts(_ -| _)
  @Benchmark update def shortNativeMul(): Short = shorts((x, y) => (x * y).toShort)
  @Benchmark update def shortWrapMul(): Short = shorts(_ *% _)
  @Benchmark update def shortSatMul(): Short = shorts(_ *| _)
  @Benchmark update def shortNativeNeg(): Short = (-inputs(next()).toShort).toShort
  @Benchmark update def shortWrapNeg(): Short = inputs(next()).toShort.wrappingNegate
  @Benchmark update def shortNativeShift(): Short = shift((x, k) => (x.toShort << k).toShort)
  @Benchmark update def shortSatShift(): Short = shift((x, k) => x.toShort <<| k)
  @Benchmark update def shortDirectMixed(): Short = shorts((x, y) => (x +% y) -| y)
  @Benchmark update def shortMixed(): Short = shorts(mixed[Short])
  @Benchmark update def shortGenericMixed(): Short = shorts(genericMixed[Short])
  @Benchmark update def shortNoInlineMixed(): Short = shorts(noInlineMixed[Short])

  @Benchmark update def intNativeAdd(): Int = ints(_ + _)
  @Benchmark update def intWrapAdd(): Int = ints(_ +% _)
  @Benchmark update def intSatAdd(): Int = ints(_ +| _)
  @Benchmark update def intNativeSub(): Int = ints(_ - _)
  @Benchmark update def intWrapSub(): Int = ints(_ -% _)
  @Benchmark update def intSatSub(): Int = ints(_ -| _)
  @Benchmark update def intNativeMul(): Int = ints(_ * _)
  @Benchmark update def intWrapMul(): Int = ints(_ *% _)
  @Benchmark update def intSatMul(): Int = ints(_ *| _)
  @Benchmark update def intNativeNeg(): Int = -inputs(next()).toInt
  @Benchmark update def intWrapNeg(): Int = inputs(next()).toInt.wrappingNegate
  @Benchmark update def intNativeShift(): Int = shift((x, k) => x.toInt << k)
  @Benchmark update def intSatShift(): Int = shift((x, k) => x.toInt <<| k)
  @Benchmark update def intDirectMixed(): Int = ints((x, y) => (x +% y) -| y)
  @Benchmark update def intMixed(): Int = ints(mixed[Int])
  @Benchmark update def intGenericMixed(): Int = ints(genericMixed[Int])
  @Benchmark update def intNoInlineMixed(): Int = ints(noInlineMixed[Int])

  @Benchmark update def longNativeAdd(): Long = longs(_ + _)
  @Benchmark update def longWrapAdd(): Long = longs(_ +% _)
  @Benchmark update def longSatAdd(): Long = longs(_ +| _)
  @Benchmark update def longNativeSub(): Long = longs(_ - _)
  @Benchmark update def longWrapSub(): Long = longs(_ -% _)
  @Benchmark update def longSatSub(): Long = longs(_ -| _)
  @Benchmark update def longNativeMul(): Long = longs(_ * _)
  @Benchmark update def longWrapMul(): Long = longs(_ *% _)
  @Benchmark update def longSatMul(): Long = longs(_ *| _)
  @Benchmark update def longNativeNeg(): Long = -inputs(next())
  @Benchmark update def longWrapNeg(): Long = inputs(next()).wrappingNegate
  @Benchmark update def longNativeShift(): Long = shift(_ << _)
  @Benchmark update def longSatShift(): Long = shift(_ <<| _)
  @Benchmark update def longDirectMixed(): Long = longs((x, y) => (x +% y) -| y)
  @Benchmark update def longMixed(): Long = longs(mixed[Long])
  @Benchmark update def longGenericMixed(): Long = longs(genericMixed[Long])
  @Benchmark update def longNoInlineMixed(): Long = longs(noInlineMixed[Long])

// Keep the operands tied to their witness without a width switch in the timed path.
private[benchmark] final class DispatchPair(val ring: FixedWidthInt)(val x: ring.Self, val y: ring.Self)

@State(Scope.Thread)
class DispatchInputs extends scala.caps.Stateful:
  @Param(Array("1", "2", "3", "4"))
  var receivers: Int = 1
  @Param(Array("false", "true"))
  var cached: Boolean = false

  private var pairs = Array.empty[DispatchPair]
  private[benchmark] def apply(i: Int): DispatchPair = pairs(i)

  @Setup update def prepare(bench: ArithmeticBench^): Unit =
    def operand(i: Int): Long =
      val n = bench.inputs(i)
      if cached then n % 8 else n

    pairs = new Array[DispatchPair](bench.pairCount)
    val random = new scala.util.Random(43)
    // Balance the small and full-width halves separately so every receiver sees both.
    val tags = (0 until bench.pairCount / 2).map(_ % receivers)
    for parity <- 0 to 1 do
      val order = random.shuffle(tags)
      for j <- order.indices do
        val i = 2 * j + parity
        val x = operand(2 * i)
        val y = operand(2 * i + 1)
        pairs(i) = order(j) match
          case 0 => new DispatchPair(FixedWidthInt[Int])(x.toInt, y.toInt)
          case 1 => new DispatchPair(FixedWidthInt[Long])(x, y)
          case 2 => new DispatchPair(FixedWidthInt[Short])(x.toShort, y.toShort)
          case 3 => new DispatchPair(FixedWidthInt[Byte])(x.toByte, y.toByte)
