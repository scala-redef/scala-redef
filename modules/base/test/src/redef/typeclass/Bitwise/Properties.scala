package redef

import org.scalacheck.Properties
import org.scalacheck.Prop.forAll
import redef.typeclass.{Bitwise, Saturating}

object BitwiseProperties extends Properties("Bitwise"):
  private def word[A: Bitwise](x: A, y: A, k: Int, width: Int, signed: A => BigInt): Boolean =
    val modulus = BigInt(1) << width
    def raw(value: A) = signed(value).mod(modulus)
    val a = raw(x)
    val b = raw(y)
    val shift = k.max(0).min(width)
    val rotation = Math.floorMod(k, width)
    // The extra high bit keeps all leading zeros when converting to binary.
    val digits = (modulus + a).toString(2).tail
    val reversed = digits.reverse

    A.bits == width && raw(A.zeroBits) == 0 && raw(A.allOnes) == modulus - 1 &&
    raw(x.bitNot) == modulus - 1 - a && raw(x.bitAnd(y)) == (a & b) &&
    raw(x.bitOr(y)) == (a | b) && raw(x.bitXor(y)) == (a ^ b) &&
    raw(x.shiftLeft(k)) == (a << shift).mod(modulus) && raw(x.shiftRightUnsigned(k)) == (a >> shift) &&
    signed(x.shiftRightSigned(k)) == (signed(x) >> shift) &&
    raw(x.rotateLeft(k)) == BigInt(digits.drop(rotation) + digits.take(rotation), 2) &&
    raw(x.rotateRight(k)) == BigInt(digits.takeRight(rotation) + digits.dropRight(rotation), 2) &&
    x.countOnes == digits.count(_ == '1') && x.countZeros == digits.count(_ == '0') &&
    x.leadingZeros == digits.takeWhile(_ == '0').length && x.trailingZeros == reversed.takeWhile(_ == '0').length &&
    x.leadingOnes == digits.takeWhile(_ == '1').length && x.trailingOnes == reversed.takeWhile(_ == '1').length

  property("Boolean operations, shifts, rotations and counts agree with exact-width words") = forAll:
    (x: Long, y: Long, k: Int) =>
      word[Byte](x.toByte, y.toByte, k, 8, n => BigInt(n.toInt)) &&
      word[Short](x.toShort, y.toShort, k, 16, n => BigInt(n.toInt)) &&
      word[Int](x.toInt, y.toInt, k, 32, BigInt(_)) && word[Long](x, y, k, 64, BigInt(_))

  property("all bytes and signed limits distinguish shifts from rotations at width boundaries") =
    def boundaries[A: Bitwise](width: Int, xs: Seq[A], y: A, signed: A => BigInt): Boolean =
      val distances = List(
        Int.MinValue, -width - 1, -1, 0, 1, 3, width - 1, width, width + 1, 32, 64, Int.MaxValue
      ).distinct
      xs.forall(x => distances.forall(k => word(x, y, k, width, signed)))

    boundaries[Byte](8, (-128 to 127).map(_.toByte), 0x55, n => BigInt(n.toInt)) &&
    boundaries[Short](16, List(Short.MinValue, -1, 0, 1, Short.MaxValue), 0x5555, n => BigInt(n.toInt)) &&
    boundaries[Int](32, List(Int.MinValue, -1, 0, 1, Int.MaxValue), 0x55555555, BigInt(_)) &&
    boundaries[Long](64, List(Long.MinValue, -1L, 0L, 1L, Long.MaxValue), 0x5555555555555555L, BigInt(_))

  property("concrete and composed operations keep intermediate results narrow") =
    import Bitwise.given
    inline def rotateAndAdd[A: {Bitwise, Saturating}](x: A, y: A): A = x.rotateLeft(1) +| y
    val x = 0x81.toByte
    val shifted: Byte = x.shiftLeft(1)
    val rotated: Byte = x.rotateLeft(1)
    shifted == 2 && rotated == 3 && Bitwise[Byte].shiftRightUnsigned(x)(1) == 64 &&
    rotateAndAdd[Byte](x, 125) == Byte.MaxValue
