package redef.negative

import redef.data.SafeTry
import scala.language.experimental.saferExceptions

object SafeTryErasure:
  class Box[A](val value: A) extends RuntimeException

  def missingEvidence[E <: Exception](op: => Int throws E) =
    SafeTry[Int, E](op) // E092

  val wrongPayload = SafeTry[Int, Box[Int]](throw new Box("wrong")) // E092
