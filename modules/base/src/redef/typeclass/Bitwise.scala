package redef.typeclass

import scala.annotation.publicInBinary
import scala.caps.Pure

import redef.math.Arithmetic

/**
 * A word of `bits` positions, independent of arithmetic. Operations preserve the width.
 * Nonpositive shifts do nothing. At or beyond the width only a signed right shift
 * can leave set bits: it copies the original high bit. Rotations reduce the distance
 * modulo the width, so negative distances reverse direction.
 */
private[redef] trait Bitwise extends Pure:

  type Self

  def bits: Int

  // Public ring aliases expose the concrete instances. Keep these methods package-private,
  // but let inline callers use them directly instead of generating boxing accessors.
  @publicInBinary private[redef] def zeroBits: Self
  private[redef] inline def allOnes: Self = zeroBits.bitNot

  extension (x: Self)
    @publicInBinary private[redef] def bitNot: Self
    @publicInBinary private[redef] def bitAnd(y: Self): Self
    @publicInBinary private[redef] def bitOr(y: Self): Self
    @publicInBinary private[redef] def bitXor(y: Self): Self

    @publicInBinary private[redef] def shiftLeft(k: Int): Self
    @publicInBinary private[redef] def shiftRightUnsigned(k: Int): Self
    @publicInBinary private[redef] def shiftRightSigned(k: Int): Self
    @publicInBinary private[redef] def rotateLeft(k: Int): Self
    @publicInBinary private[redef] def rotateRight(k: Int): Self

    @publicInBinary private[redef] def countOnes: Int
    @publicInBinary private[redef] def leadingZeros: Int
    @publicInBinary private[redef] def trailingZeros: Int
    private[redef] inline def countZeros: Int = bits - x.countOnes
    private[redef] inline def leadingOnes: Int = x.bitNot.leadingZeros
    private[redef] inline def trailingOnes: Int = x.bitNot.trailingZeros

end Bitwise

private[redef] object Bitwise:

  transparent inline def apply[A: Bitwise as b]: A is Bitwise = b

  export Wrapping.{given FixedWidthInt}

end Bitwise


private[redef] trait FixedWidthInt extends Wrapping, Saturating, Bitwise:

  @publicInBinary private[redef] inline def zeroBits: Self = zero
  def minValue: Self
  def maxValue: Self

  extension (x: Self)
    private[redef] def <<|(k: Int): Self =
      var result = x
      // Every nonzero signed value reaches a bound within bits - 1 doublings.
      var remaining = k.min(bits - 1)
      while remaining > 0 do
        result = result +| result
        remaining -= 1
      result

object FixedWidthInt:

  def apply[A: FixedWidthInt as f]: A is FixedWidthInt = f

  given byteRing: FixedWidthInt:
    type Self = Byte

    inline def bits: Int = 8
    inline def minValue: Byte = Byte.MinValue
    inline def maxValue: Byte = Byte.MaxValue

    inline def zero: Byte = 0
    inline def one: Byte = 1

    inline def plus(x: Byte, y: Byte): Byte = Arithmetic.+%(x)(y)
    inline def times(x: Byte, y: Byte): Byte = Arithmetic.*%(x)(y)
    inline def negate(x: Byte): Byte = Arithmetic.wrappingNegate(x)
    override inline def minus(x: Byte, y: Byte): Byte = Arithmetic.-%(x)(y)

    extension (x: Byte)
      inline def +|(y: Byte): Byte = Arithmetic.+|(x)(y)
      inline def -|(y: Byte): Byte = Arithmetic.-|(x)(y)
      inline def *|(y: Byte): Byte = Arithmetic.*|(x)(y)
      private[redef] override inline def <<|(k: Int): Byte = Arithmetic.<<|(x)(k)

      @publicInBinary private[redef] inline def bitNot: Byte = (~x).toByte
      @publicInBinary private[redef] inline def bitAnd(y: Byte): Byte = (x & y).toByte
      @publicInBinary private[redef] inline def bitOr(y: Byte): Byte = (x | y).toByte
      @publicInBinary private[redef] inline def bitXor(y: Byte): Byte = (x ^ y).toByte

      @publicInBinary private[redef] inline def shiftLeft(k: Int): Byte =
        logicalShift(x, k, bits, zero)((x << k).toByte)
      @publicInBinary private[redef] inline def shiftRightUnsigned(k: Int): Byte =
        logicalShift(x, k, bits, zero)(((x & 0xff) >>> k).toByte)
      @publicInBinary private[redef] inline def shiftRightSigned(k: Int): Byte =
        (x >> signedDistance(k, bits)).toByte
      @publicInBinary private[redef] inline def rotateLeft(k: Int): Byte =
        rotateNarrow(x.toInt, k & (bits - 1), bits).toByte
      @publicInBinary private[redef] inline def rotateRight(k: Int): Byte = x.rotateLeft(-k)

      @publicInBinary private[redef] inline def countOnes: Int = Integer.bitCount(x & 0xff)
      @publicInBinary private[redef] inline def leadingZeros: Int =
        Integer.numberOfLeadingZeros(x & 0xff) - (Integer.SIZE - bits)
      // Set a bit just past the word so zero has exactly `bits` trailing zeros.
      @publicInBinary private[redef] inline def trailingZeros: Int = Integer.numberOfTrailingZeros(x | (1 << bits))

  given shortRing: FixedWidthInt:
    type Self = Short

    inline def bits: Int = 16
    inline def minValue: Short = Short.MinValue
    inline def maxValue: Short = Short.MaxValue

    inline def zero: Short = 0
    inline def one: Short = 1

    inline def plus(x: Short, y: Short): Short = Arithmetic.+%(x)(y)
    inline def times(x: Short, y: Short): Short = Arithmetic.*%(x)(y)
    inline def negate(x: Short): Short = Arithmetic.wrappingNegate(x)
    override inline def minus(x: Short, y: Short): Short = Arithmetic.-%(x)(y)

    extension (x: Short)
      inline def +|(y: Short): Short = Arithmetic.+|(x)(y)
      inline def -|(y: Short): Short = Arithmetic.-|(x)(y)
      inline def *|(y: Short): Short = Arithmetic.*|(x)(y)
      private[redef] override inline def <<|(k: Int): Short = Arithmetic.<<|(x)(k)

      @publicInBinary private[redef] inline def bitNot: Short = (~x).toShort
      @publicInBinary private[redef] inline def bitAnd(y: Short): Short = (x & y).toShort
      @publicInBinary private[redef] inline def bitOr(y: Short): Short = (x | y).toShort
      @publicInBinary private[redef] inline def bitXor(y: Short): Short = (x ^ y).toShort

      @publicInBinary private[redef] inline def shiftLeft(k: Int): Short =
        logicalShift(x, k, bits, zero)((x << k).toShort)
      @publicInBinary private[redef] inline def shiftRightUnsigned(k: Int): Short =
        logicalShift(x, k, bits, zero)(((x & 0xffff) >>> k).toShort)
      @publicInBinary private[redef] inline def shiftRightSigned(k: Int): Short =
        (x >> signedDistance(k, bits)).toShort
      @publicInBinary private[redef] inline def rotateLeft(k: Int): Short =
        rotateNarrow(x.toInt, k & (bits - 1), bits).toShort
      @publicInBinary private[redef] inline def rotateRight(k: Int): Short = x.rotateLeft(-k)

      @publicInBinary private[redef] inline def countOnes: Int = Integer.bitCount(x & 0xffff)
      @publicInBinary private[redef] inline def leadingZeros: Int =
        Integer.numberOfLeadingZeros(x & 0xffff) - (Integer.SIZE - bits)
      @publicInBinary private[redef] inline def trailingZeros: Int = Integer.numberOfTrailingZeros(x | (1 << bits))

  given intRing: FixedWidthInt:
    type Self = Int

    inline def bits: Int = 32
    inline def minValue: Int = Int.MinValue
    inline def maxValue: Int = Int.MaxValue

    inline def zero: Int = 0
    inline def one: Int = 1

    inline def plus(x: Int, y: Int): Int = Arithmetic.+%(x)(y)
    inline def times(x: Int, y: Int): Int = Arithmetic.*%(x)(y)
    inline def negate(x: Int): Int = Arithmetic.wrappingNegate(x)
    override inline def minus(x: Int, y: Int): Int = Arithmetic.-%(x)(y)

    extension (x: Int)
      inline def +|(y: Int): Int = Arithmetic.+|(x)(y)
      inline def -|(y: Int): Int = Arithmetic.-|(x)(y)
      inline def *|(y: Int): Int = Arithmetic.*|(x)(y)
      private[redef] override inline def <<|(k: Int): Int = Arithmetic.<<|(x)(k)

      @publicInBinary private[redef] inline def bitNot: Int = ~x
      @publicInBinary private[redef] inline def bitAnd(y: Int): Int = x & y
      @publicInBinary private[redef] inline def bitOr(y: Int): Int = x | y
      @publicInBinary private[redef] inline def bitXor(y: Int): Int = x ^ y

      @publicInBinary private[redef] inline def shiftLeft(k: Int): Int = logicalShift(x, k, bits, zero)(x << k)
      @publicInBinary private[redef] inline def shiftRightUnsigned(k: Int): Int = logicalShift(x, k, bits, zero)(x >>> k)
      @publicInBinary private[redef] inline def shiftRightSigned(k: Int): Int = x >> signedDistance(k, bits)
      @publicInBinary private[redef] inline def rotateLeft(k: Int): Int = Integer.rotateLeft(x, k)
      @publicInBinary private[redef] inline def rotateRight(k: Int): Int = Integer.rotateRight(x, k)

      @publicInBinary private[redef] inline def countOnes: Int = Integer.bitCount(x)
      @publicInBinary private[redef] inline def leadingZeros: Int = Integer.numberOfLeadingZeros(x)
      @publicInBinary private[redef] inline def trailingZeros: Int = Integer.numberOfTrailingZeros(x)

  given longRing: FixedWidthInt:
    type Self = Long

    inline def bits: Int = 64
    inline def minValue: Long = Long.MinValue
    inline def maxValue: Long = Long.MaxValue

    inline def zero: Long = 0L
    inline def one: Long = 1L

    inline def plus(x: Long, y: Long): Long = Arithmetic.+%(x)(y)
    inline def times(x: Long, y: Long): Long = Arithmetic.*%(x)(y)
    inline def negate(x: Long): Long = Arithmetic.wrappingNegate(x)
    override inline def minus(x: Long, y: Long): Long = Arithmetic.-%(x)(y)

    extension (x: Long)
      inline def +|(y: Long): Long = Arithmetic.+|(x)(y)
      inline def -|(y: Long): Long = Arithmetic.-|(x)(y)
      inline def *|(y: Long): Long = Arithmetic.*|(x)(y)
      private[redef] override inline def <<|(k: Int): Long = Arithmetic.<<|(x)(k)

      @publicInBinary private[redef] inline def bitNot: Long = ~x
      @publicInBinary private[redef] inline def bitAnd(y: Long): Long = x & y
      @publicInBinary private[redef] inline def bitOr(y: Long): Long = x | y
      @publicInBinary private[redef] inline def bitXor(y: Long): Long = x ^ y

      @publicInBinary private[redef] inline def shiftLeft(k: Int): Long = logicalShift(x, k, bits, zero)(x << k)
      @publicInBinary private[redef] inline def shiftRightUnsigned(k: Int): Long = logicalShift(x, k, bits, zero)(x >>> k)
      @publicInBinary private[redef] inline def shiftRightSigned(k: Int): Long = x >> signedDistance(k, bits)
      @publicInBinary private[redef] inline def rotateLeft(k: Int): Long = java.lang.Long.rotateLeft(x, k)
      @publicInBinary private[redef] inline def rotateRight(k: Int): Long = java.lang.Long.rotateRight(x, k)

      @publicInBinary private[redef] inline def countOnes: Int = java.lang.Long.bitCount(x)
      @publicInBinary private[redef] inline def leadingZeros: Int = java.lang.Long.numberOfLeadingZeros(x)
      @publicInBinary private[redef] inline def trailingZeros: Int = java.lang.Long.numberOfTrailingZeros(x)

  // Guard the distance before the platform masks it to five or six bits.
  private inline def logicalShift[A](x: A, k: Int, width: Int, zero: A)(inline shifted: A): A =
    if k <= 0 then x else if k >= width then zero else shifted

  private inline def signedDistance(k: Int, width: Int): Int =
    if k <= 0 then 0 else if k >= width then width - 1 else k

  private inline def rotateNarrow(inline x: Int, distance: Int, width: Int): Int =
    (x << distance) | ((x & ((1 << width) - 1)) >>> (width - distance))

end FixedWidthInt
