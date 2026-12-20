package redef.math

/**
 * Explicit wrapping (`%`) and saturating (`|`) arithmetic for signed integers.
 */
object Arithmetic:

  extension (x: Int)
    inline def +%(y: Int): Int =
      x + y

    inline def -%(y: Int): Int =
      x - y

    inline def wrappingNegate: Int =
      -x

    inline def *%(y: Int): Int =
      x * y

    inline def +|(y: Int): Int =
      clamp(x.toLong + y)

    inline def -|(y: Int): Int =
      clamp(x.toLong - y)

    inline def *|(y: Int): Int =
      clamp(x.toLong * y)

    inline def <<|(k: Int): Int =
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

    inline def <<|(k: Int): Long =
      if k <= 0 || x == 0 then
        x
      else if (
        k >= 63 || x > (Long.MaxValue >> k) || x < (Long.MinValue >> k)
      ) then
        bound(x)
      else
        x << k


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
