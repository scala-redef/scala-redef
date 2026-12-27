package redef.math

/**
 * Explicit wrapping (`%`) and saturating (`|`) arithmetic for signed integers.
 * Use operands of the same width. Byte and Short results retain that width
 * after every operation.
 */
object Arithmetic:

  extension (x: Byte)
    inline def wrappingNegate: Byte = (-x).toByte

    inline def +%(y: Byte): Byte = (x + y).toByte

    inline def -%(y: Byte): Byte = (x - y).toByte

    inline def *%(y: Byte): Byte = (x * y).toByte

    inline def +|(y: Byte): Byte = clampByte(x + y)

    inline def -|(y: Byte): Byte = clampByte(x - y)

    inline def *|(y: Byte): Byte = clampByte(x * y)

    private[redef] inline def <<|(k: Int): Byte = clampByte(shift(x.toInt, k, 7))

  extension (x: Short)
    inline def wrappingNegate: Short = (-x).toShort

    inline def +%(y: Short): Short = (x + y).toShort

    inline def -%(y: Short): Short = (x - y).toShort

    inline def *%(y: Short): Short = (x * y).toShort

    inline def +|(y: Short): Short = clampShort(x + y)

    inline def -|(y: Short): Short = clampShort(x - y)

    inline def *|(y: Short): Short = clampShort(x * y)

    private[redef] inline def <<|(k: Int): Short = clampShort(shift(x.toInt, k, 15))

  extension (x: Int)
    inline def wrappingNegate: Int =
      -x

    inline def +%(y: Int): Int =
      x + y

    inline def -%(y: Int): Int =
      x - y

    inline def *%(y: Int): Int =
      x * y

    inline def +|(y: Int): Int =
      clamp(x.toLong + y)

    inline def -|(y: Int): Int =
      clamp(x.toLong - y)

    inline def *|(y: Int): Int =
      clamp(x.toLong * y)

    private[redef] inline def <<|(k: Int): Int =
      if k <= 0
      then x
      else clamp(x.toLong << (if k >= 31 then 31 else k))

  extension (x: Long)
    inline def wrappingNegate: Long =
      -x

    inline def +%(y: Long): Long =
      x + y

    inline def -%(y: Long): Long =
      x - y

    inline def *%(y: Long): Long =
      x * y

    inline def +|(y: Long): Long =
      sum(x, y, x + y)

    inline def -|(y: Long): Long =
      difference(x, y, x - y)

    inline def *|(y: Long): Long =
      if y == 0 then
        0L
      else if y == -1 then
        if x == Long.MinValue then Long.MaxValue else -x
      else
        product(x, y, x * y)

    private[redef] inline def <<|(k: Int): Long =
      if k <= 0 || x == 0 then
        x
      else if (k >= 63 || x > (Long.MaxValue >> k) || x < (Long.MinValue >> k)) then
        bound(x)
      else
        x << k

  private inline def shift(x: Int, k: Int, signBit: Int): Int =
    if k <= 0 then x else x << (if k >= signBit then signBit else k)

  private inline def clampByte(n: Int): Byte =
    if n > Byte.MaxValue then
      Byte.MaxValue
    else if n < Byte.MinValue then
      Byte.MinValue
    else
      n.toByte

  private inline def clampShort(n: Int): Short =
    if n > Short.MaxValue then
      Short.MaxValue
    else if n < Short.MinValue then
      Short.MinValue
    else
      n.toShort

  private inline def clamp(n: Long): Int =
    if n > Int.MaxValue then
      Int.MaxValue
    else if n < Int.MinValue then
      Int.MinValue
    else
      n.toInt

  private inline def bound(sign: Long): Long =
    if sign < 0 then Long.MinValue else Long.MaxValue

  private inline def sum(x: Long, y: Long, r: Long): Long =
    if ((x ^ r) & (y ^ r)) < 0 then bound(x) else r

  private inline def difference(x: Long, y: Long, r: Long): Long =
    if ((x ^ y) & (x ^ r)) < 0 then bound(x) else r

  private inline def product(x: Long, y: Long, r: Long): Long =
    if r / y == x then r else bound(x ^ y)
