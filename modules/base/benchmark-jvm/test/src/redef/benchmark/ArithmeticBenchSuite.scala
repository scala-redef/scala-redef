package redef.benchmark

import utest.*

object ArithmeticBenchSuite extends TestSuite:
  private def wrap(n: BigInt, bits: Int): BigInt =
    val half = BigInt(1) << (bits - 1)
    (n + half).mod(half * 2) - half

  private def clamp(n: BigInt, bits: Int): BigInt =
    val half = BigInt(1) << (bits - 1)
    n.max(-half).min(half - 1)

  private def mixedResult(x: BigInt, y: BigInt, bits: Int): BigInt =
    clamp(wrap(x + y, bits) - y, bits)

  val tests = Tests:
    test("each single-width benchmark agrees with exact arithmetic over a full input cycle"):
      type Trial = ArithmeticBench^ -> Long
      type Reference = (BigInt, BigInt, Int, Int) -> BigInt

      def check(expected: Reference)(byte: Trial, short: Trial, int: Trial, long: Trial): Unit =
        def run(bits: Int, call: Trial): Unit =
          val b = new ArithmeticBench
          b.prepare()
          // Each method advances before reading, so the last invocation reads pair zero.
          for step <- 1 to b.pairCount do
            val pair = step % b.pairCount
            val x = wrap(BigInt(b.inputs(2 * pair)), bits)
            val y = wrap(BigInt(b.inputs(2 * pair + 1)), bits)
            val want = expected(x, y, b.shifts(pair), bits).toLong
            val got = call(b)
            assert(got == want)
        run(8, byte)
        run(16, short)
        run(32, int)
        run(64, long)

      val add: Reference = (x, y, _, w) => wrap(x + y, w)
      val sub: Reference = (x, y, _, w) => wrap(x - y, w)
      val mul: Reference = (x, y, _, w) => wrap(x * y, w)
      val neg: Reference = (x, _, _, w) => wrap(-x, w)
      val mixed: Reference = (x, y, _, w) => mixedResult(x, y, w)

      check(add)(_.byteNativeAdd(), _.shortNativeAdd(), _.intNativeAdd(), _.longNativeAdd())
      check(add)(_.byteWrapAdd(), _.shortWrapAdd(), _.intWrapAdd(), _.longWrapAdd())
      check(sub)(_.byteNativeSub(), _.shortNativeSub(), _.intNativeSub(), _.longNativeSub())
      check(sub)(_.byteWrapSub(), _.shortWrapSub(), _.intWrapSub(), _.longWrapSub())
      check(mul)(_.byteNativeMul(), _.shortNativeMul(), _.intNativeMul(), _.longNativeMul())
      check(mul)(_.byteWrapMul(), _.shortWrapMul(), _.intWrapMul(), _.longWrapMul())
      check(neg)(_.byteNativeNeg(), _.shortNativeNeg(), _.intNativeNeg(), _.longNativeNeg())
      check(neg)(_.byteWrapNeg(), _.shortWrapNeg(), _.intWrapNeg(), _.longWrapNeg())
      check((x, y, _, w) => clamp(x + y, w))(_.byteSatAdd(), _.shortSatAdd(), _.intSatAdd(), _.longSatAdd())
      check((x, y, _, w) => clamp(x - y, w))(_.byteSatSub(), _.shortSatSub(), _.intSatSub(), _.longSatSub())
      check((x, y, _, w) => clamp(x * y, w))(_.byteSatMul(), _.shortSatMul(), _.intSatMul(), _.longSatMul())
      check((x, _, k, w) => wrap(x << (k & (if w == 64 then 63 else 31)), w))(
        _.byteNativeShift(), _.shortNativeShift(), _.intNativeShift(), _.longNativeShift()
      )
      check((x, _, k, w) => clamp(x << k.max(0).min(w), w))(
        _.byteSatShift(), _.shortSatShift(), _.intSatShift(), _.longSatShift()
      )
      check(mixed)(_.byteDirectMixed(), _.shortDirectMixed(), _.intDirectMixed(), _.longDirectMixed())
      check(mixed)(_.byteMixed(), _.shortMixed(), _.intMixed(), _.longMixed())
      check(mixed)(_.byteGenericMixed(), _.shortGenericMixed(), _.intGenericMixed(), _.longGenericMixed())
      check(mixed)(_.byteNoInlineMixed(), _.shortNoInlineMixed(), _.intNoInlineMixed(), _.longNoInlineMixed())

    test("shared dispatch preserves result widths and balances both halves of the input cycle"):
      val widths = List(32, 64, 16, 8)
      for n <- 1 to widths.size; cached <- List(false, true) do
        val b = new ArithmeticBench
        b.prepare()
        val data = new DispatchInputs
        data.receivers = n
        data.cached = cached
        data.prepare(b)
        val counts = Array.ofDim[Int](2, n)
        for step <- 1 to b.pairCount do
          val i = step % b.pairCount
          val bits = data(i).ring.bits
          def operand(index: Int): BigInt =
            val x = b.inputs(index)
            wrap(BigInt(if cached then x % 8 else x), bits)
          val want = mixedResult(operand(2 * i), operand(2 * i + 1), bits).toLong
          val got = b.polymorphicMixed(data).asInstanceOf[Number]
          assert(got.longValue == want, got.getClass eq data(i).x.getClass)
          counts(i % 2)(widths.indexOf(bits)) += 1
        for parity <- 0 to 1 do
          val half = counts(parity)
          assert(half.max - half.min <= 1)
