package redef

import org.scalacheck.Properties
import org.scalacheck.Prop.forAll
import redef.typeclass.*

object RingProperties extends Properties("Ring"):
  property("Semiring identities, distributivity and Ring inverses") = forAll:
    (x: Long, y: Long, z: Long) =>
      def laws[A: Ring](a: A, b: A, c: A): Boolean =
        A.plus(a, A.zero) == a && A.times(A.one, a) == a && A.times(a, A.zero) == A.zero &&
        A.plus(a, b) == A.plus(b, a) && A.plus(A.plus(a, b), c) == A.plus(a, A.plus(b, c)) &&
        A.times(A.times(a, b), c) == A.times(a, A.times(b, c)) &&
        A.times(a, A.plus(b, c)) == A.plus(A.times(a, b), A.times(a, c)) &&
        A.plus(a, A.negate(a)) == A.zero && A.minus(A.plus(a, b), b) == a
      laws(x, y, z) && laws(x.toInt, y.toInt, z.toInt) && laws(BigInt(x), BigInt(y), BigInt(z)) &&
      Semiring[Long].times(x, y) == x * y && Ring[Long].minus(x, y) == x - y

  private def arithmetic[A: FixedWidthInt](x: A, y: A, k: Int, exact: A => BigInt): Boolean =
    val a = exact(x)
    val b = exact(y)
    val min = exact(A.minValue)
    val max = exact(A.maxValue)
    def wrap(n: BigInt) = (n - min).mod(max - min + 1) + min
    def clamp(n: BigInt) = n.max(min).min(max)
    val shift = k.max(0).min(A.bits)
    exact(x +% y) == wrap(a + b) && exact(x -% y) == wrap(a - b) &&
    exact(x.wrappingNegate) == wrap(-a) && exact(x *% y) == wrap(a * b) &&
    exact(x +| y) == clamp(a + b) && exact(x -| y) == clamp(a - b) &&
    exact(x *| y) == clamp(a * b) && exact(x <<| k) == clamp(a << shift)

  property("FixedWidthInt agrees with exact arithmetic followed by reduction or clamping") = forAll:
    (x: Long, y: Long, k: Int) =>
      arithmetic[Int](x.toInt, y.toInt, k, BigInt(_)) && arithmetic[Long](x, y, k, BigInt(_))

  property("signed limits, product thresholds and unmasked shift distances") =
    val ints = List(Int.MinValue, -46341, -1, 0, 1, 46340, 46341, Int.MaxValue)
    val longs = List(Long.MinValue, -3037000500L, -1L, 0L, 1L, 3037000499L, 3037000500L, Long.MaxValue)
    val shifts = List(Int.MinValue, -1, 0, 1, 30, 31, 32, 62, 63, 64, Int.MaxValue)
    shifts.forall: k =>
      ints.forall(x => ints.forall(y => arithmetic[Int](x, y, k, BigInt(_)))) &&
      longs.forall(x => longs.forall(y => arithmetic[Long](x, y, k, BigInt(_))))

  property("individual policies compose and share the primitive ring") =
    inline def wrap[A: Wrapping](x: A): A = x.wrappingNegate
    inline def sat[A: Saturating](x: A, y: A): A = x +| y
    inline def mixed[A: {Wrapping, Saturating}](x: A, y: A): A = (x +% y) -| y
    (Ring[Int] eq summon[Int is Saturating]) && (FixedWidthInt[Long] eq summon[Long is Wrapping]) &&
    FixedWidthInt[Int].bits == 32 && FixedWidthInt[Long].bits == 64 &&
    wrap(Int.MinValue) == Int.MinValue && sat(Long.MaxValue, 1L) == Long.MaxValue &&
    mixed(Int.MaxValue, 1) == Int.MinValue

  property("a single policy does not grant the other, and BigInt remains unbounded") =
    import scala.compiletime.testing.typeChecks
    typeChecks("summon[BigInt is Ring]") && !typeChecks("summon[BigInt is Wrapping]") &&
    !typeChecks("summon[BigInt is Saturating]") &&
    !typeChecks("def bad[A: Wrapping](x: A): A = x +| x") &&
    !typeChecks("def bad[A: Saturating](x: A): A = x +% x")

  property("concrete syntax preserves each intermediate result") =
    import redef.math.Arithmetic.*
    val m = Int.MaxValue
    ((m +| 1) -| 1) == m - 1 && ((m +% 1) -% 1) == m &&
    (Long.MinValue *| -1L) == Long.MaxValue && (Long.MinValue *% -1L) == Long.MinValue &&
    (1L <<| 64) == Long.MaxValue && 7.wrappingNegate == -7 && Long.MinValue.wrappingNegate == Long.MinValue
