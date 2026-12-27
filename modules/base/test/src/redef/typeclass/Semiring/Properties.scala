package redef

import org.scalacheck.Properties
import org.scalacheck.Prop.forAll
import redef.typeclass.*

object RingProperties extends Properties("Ring"):
  property("Semiring identities, distributivity and Ring inverses") = forAll:
    (x: Long, y: Long, z: Long) =>
      def laws[A: Ring](a: A, b: A, c: A)(using CanEqual[A, A]): Boolean =
        A.plus(a, A.zero) == a && A.times(A.one, a) == a && A.times(a, A.zero) == A.zero &&
        A.plus(a, b) == A.plus(b, a) && A.plus(A.plus(a, b), c) == A.plus(a, A.plus(b, c)) &&
        A.times(A.times(a, b), c) == A.times(a, A.times(b, c)) &&
        A.times(a, A.plus(b, c)) == A.plus(A.times(a, b), A.times(a, c)) &&
        A.plus(a, A.negate(a)) == A.zero && A.minus(A.plus(a, b), b) == a
      laws(x.toByte, y.toByte, z.toByte) && laws(x.toShort, y.toShort, z.toShort) &&
      laws(x, y, z) && laws(x.toInt, y.toInt, z.toInt) && laws(BigInt(x), BigInt(y), BigInt(z)) &&
      Semiring[Long].times(x, y) == x * y && Ring[Long].minus(x, y) == x - y

  private def arithmetic[A: FixedWidthInt](x: A, y: A, k: Int, exact: A => BigInt): Boolean =
    val a = exact(x)
    val b = exact(y)
    val half = BigInt(1) << (A.bits - 1)
    val min = -half
    val max = half - 1
    def wrap(n: BigInt) = (n - min).mod(max - min + 1) + min
    def clamp(n: BigInt) = n.max(min).min(max)
    val shift = k.max(0).min(A.bits)
    exact(A.minValue) == min && exact(A.maxValue) == max &&
    exact(x +% y) == wrap(a + b) && exact(x -% y) == wrap(a - b) &&
    exact(x.wrappingNegate) == wrap(-a) && exact(x *% y) == wrap(a * b) &&
    exact(x +| y) == clamp(a + b) && exact(x -| y) == clamp(a - b) &&
    exact(x *| y) == clamp(a * b) && exact(x <<| k) == clamp(a << shift)

  property("FixedWidthInt agrees with exact arithmetic followed by reduction or clamping") = forAll:
    (x: Long, y: Long, k: Int) =>
      arithmetic[Byte](x.toByte, y.toByte, k, n => BigInt(n.toInt)) &&
      arithmetic[Short](x.toShort, y.toShort, k, n => BigInt(n.toInt)) &&
      arithmetic[Int](x.toInt, y.toInt, k, BigInt(_)) && arithmetic[Long](x, y, k, BigInt(_))

  property("narrow operators return the receiver width at each step") =
    import redef.math.Arithmetic.*
    val b = Byte.MaxValue +% 1
    val s = Short.MaxValue +% 1
    val byteResult: Byte = b -| 1
    val shortResult: Short = s -| 1
    val widened: Int = Byte.MaxValue +% 1
    widened == -128 && (Byte.MaxValue.toInt +% 1) == 128 &&
    (Short.MaxValue +| 1) == 32767 && (Short.MaxValue.toInt +| 1) == 32768 &&
    byteResult == -128 && shortResult == -32768 &&
    Byte.MinValue.wrappingNegate == -128 && Short.MinValue.wrappingNegate == -32768 &&
    (Byte.MaxValue *% 2) == -2 && (Short.MaxValue *% 2) == -2 &&
    (Byte.MaxValue *| 2) == 127 && (Short.MaxValue *| 2) == 32767

  property("signed limits, product thresholds and unmasked shift distances") =
    val bytes = List(-128, -12, -1, 0, 1, 11, 12, 127).map(_.toByte)
    val shorts = List(-32768, -182, -1, 0, 1, 181, 182, 32767).map(_.toShort)
    val ints = List(Int.MinValue, -46341, -1, 0, 1, 46340, 46341, Int.MaxValue)
    val longs = List(Long.MinValue, -3037000500L, -1L, 0L, 1L, 3037000499L, 3037000500L, Long.MaxValue)
    val shifts = List(Int.MinValue, -1, 0, 1, 6, 7, 8, 14, 15, 16, 30, 31, 32, 62, 63, 64, Int.MaxValue)
    shifts.forall: k =>
      bytes.forall(x => bytes.forall(y => arithmetic[Byte](x, y, k, n => BigInt(n.toInt)))) &&
      shorts.forall(x => shorts.forall(y => arithmetic[Short](x, y, k, n => BigInt(n.toInt)))) &&
      ints.forall(x => ints.forall(y => arithmetic[Int](x, y, k, BigInt(_)))) &&
      longs.forall(x => longs.forall(y => arithmetic[Long](x, y, k, BigInt(_))))

  property("custom FixedWidthInt instances need no saturating shift implementation") =
    val primitive = FixedWidthInt[Byte]
    val custom = new FixedWidthInt:
      type Self = Byte
      export primitive.{bits, minValue, maxValue, zero, one, plus, times, negate, +|, -|, *|}
      export primitive.{bitNot, bitAnd, bitOr, bitXor, shiftLeft, shiftRightUnsigned, shiftRightSigned}
      export primitive.{rotateLeft, rotateRight, countOnes, leadingZeros, trailingZeros}

    custom.<<|(3)(-1) == 3 && custom.<<|(1)(6) == 64 && custom.<<|(1)(7) == 127 &&
    custom.<<|(-1)(Int.MaxValue) == -128 && custom.<<|(0)(Int.MaxValue) == 0

  property("each parent resolves the same FixedWidthInt instance") =
    def shared[A: {Semiring as sr, Ring as r, Wrapping as w, Saturating as s, Bitwise as b, FixedWidthInt as f}](
        owner: A is FixedWidthInt, bits: Int
    ): Boolean =
      owner.bits == bits && (sr eq owner) && (r eq owner) && (w eq owner) &&
      (s eq owner) && (b eq owner) && (f eq owner)

    shared[Byte](FixedWidthInt.byteRing, 8) && shared[Short](FixedWidthInt.shortRing, 16) &&
    shared[Int](FixedWidthInt.intRing, 32) && shared[Long](FixedWidthInt.longRing, 64) &&
    (Semiring.byteRing eq FixedWidthInt.byteRing) && (Ring.shortRing eq FixedWidthInt.shortRing) &&
    (Wrapping.intRing eq FixedWidthInt.intRing) && (Saturating.longRing eq FixedWidthInt.longRing)

  property("individual policies compose") =
    inline def wrap[A: Wrapping](x: A): A = x.wrappingNegate
    inline def sat[A: Saturating](x: A, y: A): A = x +| y
    inline def mixed[A: {Wrapping, Saturating}](x: A, y: A): A = (x +% y) -| y
    wrap(Int.MinValue) == Int.MinValue && sat(Long.MaxValue, 1L) == Long.MaxValue &&
    mixed(Int.MaxValue, 1) == Int.MinValue

  property("a single policy does not grant the other, and BigInt remains unbounded") =
    import scala.compiletime.testing.typeChecks
    (Semiring[BigInt] eq Ring.bigIntRing) && !typeChecks("summon[BigInt is FixedWidthInt]") &&
    !typeChecks("summon[BigInt is Wrapping]") && !typeChecks("summon[BigInt is Saturating]") &&
    !typeChecks("summon[BigInt is Bitwise]") && !typeChecks("def bad[A: Bitwise](x: A): A = x <<| 1") &&
    !typeChecks("def bad[A: Bitwise](x: A): A = A.plus(x, x)") &&
    !typeChecks("def bad[A: Wrapping](x: A): A = x +| x") &&
    !typeChecks("def bad[A: Saturating](x: A): A = x +% x") &&
    !typeChecks("def bad[A: Saturating](x: A): A = x <<| 1")

  property("concrete syntax preserves each intermediate result") =
    import redef.math.Arithmetic.*
    val m = Int.MaxValue
    ((m +| 1) -| 1) == m - 1 && ((m +% 1) -% 1) == m &&
    (Long.MinValue *| -1L) == Long.MaxValue && (Long.MinValue *% -1L) == Long.MinValue &&
    (1L <<| 64) == Long.MaxValue && 7.wrappingNegate == -7 && Long.MinValue.wrappingNegate == Long.MinValue
