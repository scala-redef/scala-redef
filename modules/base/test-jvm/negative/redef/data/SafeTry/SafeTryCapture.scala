package redef.negative

import redef.data.SafeTry
import scala.language.experimental.saferExceptions

object SafeTryCapture:
  class Failure extends Exception
  def checked: Int throws Failure = throw new Failure

  val direct = SafeTry[Matchable, Failure](() => checked) // E007
  val pure = SafeTry[() -> Int, Failure](() => checked) // E007
  val nested = SafeTry[Option[() => Int], Failure](Some(() => checked)) // E007
  val inferred = SafeTry(() => checked) // E007
