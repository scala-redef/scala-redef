package redef.math

import scala.annotation.{experimental, targetName}
import scala.language.experimental.saferExceptions
import scala.math.Numeric
import scala.reflect.TypeTest

import _root_.redef.data.SafeTry

class OverflowException extends Exception

trait SafeArithmetic[T <: Matchable, E <: OverflowException](using Numeric[T], TypeTest[Exception, E]) {
  def negateExact(x: T): T throws E
  def addExact(x: T, y: T): T throws E
  def subtractExact(x: T, y: T): T throws E
  def multiplyExact(x: T, y: T): T throws E
  def floorDivExact(x: T, y: T): T throws E
  def floorModExact(x: T, y: T): T throws E

  extension (x: T) {
    def unary_- : T throws E = negateExact(x)

    def +(y: T): T throws E = addExact(x, y)

    @experimental @targetName("tryAdd")
    def +?(y: T): SafeTry[T, E] = SafeTry(addExact(x, y))

    def -(y: T): T throws E = subtractExact(x, y)

    @experimental @targetName("trySubtract")
    def -?(y: T): SafeTry[T, E] = SafeTry(subtractExact(x, y))

    def *(y: T): T throws E = multiplyExact(x, y)

    @experimental @targetName("tryMultiply")
    def *?(y: T): SafeTry[T, E] = SafeTry(multiplyExact(x, y))

    def /(y: T): T throws E = floorDivExact(x, y)

    @experimental @targetName("tryDivide")
    def /?(y: T): SafeTry[T, E] = SafeTry(floorDivExact(x, y))

    def %(y: T): T throws E = floorModExact(x, y)

    @experimental @targetName("tryMod")
    def %?(y: T): SafeTry[T, E] = SafeTry(floorModExact(x, y))

    def abs: T throws E =
      if Numeric[T].lt(x, Numeric[T].zero) then negateExact(x) else x

    @experimental def absTry: SafeTry[T, E] = SafeTry(abs)
  }
}

// Both overflow and division by zero use the declared error channel.
private def checked[T](operation: => T): T throws OverflowException =
  try operation
  catch case _: ArithmeticException => throw new OverflowException

given SafeArithmetic[Int, OverflowException](using Numeric[Int]):
  def negateExact(x: Int): Int throws OverflowException = checked(math.negateExact(x))
  def addExact(x: Int, y: Int): Int throws OverflowException = checked(math.addExact(x, y))
  def subtractExact(x: Int, y: Int): Int throws OverflowException = checked(math.subtractExact(x, y))
  def multiplyExact(x: Int, y: Int): Int throws OverflowException = checked(math.multiplyExact(x, y))
  def floorDivExact(x: Int, y: Int): Int throws OverflowException =
    if y == -1 then negateExact(x) else checked(math.floorDiv(x, y))
  def floorModExact(x: Int, y: Int): Int throws OverflowException = checked(math.floorMod(x, y))

given SafeArithmetic[Long, OverflowException](using Numeric[Long]):
  def negateExact(x: Long): Long throws OverflowException = checked(math.negateExact(x))
  def addExact(x: Long, y: Long): Long throws OverflowException = checked(math.addExact(x, y))
  def subtractExact(x: Long, y: Long): Long throws OverflowException = checked(math.subtractExact(x, y))
  def multiplyExact(x: Long, y: Long): Long throws OverflowException = checked(math.multiplyExact(x, y))
  def floorDivExact(x: Long, y: Long): Long throws OverflowException =
    if y == -1L then negateExact(x) else checked(math.floorDiv(x, y))
  def floorModExact(x: Long, y: Long): Long throws OverflowException = checked(math.floorMod(x, y))
