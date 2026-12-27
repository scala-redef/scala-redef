package redef.negative

import redef.data.{Err, Maybe, Optional, Result}

object OptionalConstruction:
  val forged: Optional[Int] = 1 // E007
  val raw: Maybe[Int] = null // E007
  val failed: Maybe[Int] = Err("missing") // E007
  def uncheckedResult(r: Result[Int, String]): Optional[Int] = r // E007
  def nested(m: Optional[Int]): Optional[Optional[Int]] = m // E007
  def unchecked(m: Optional[String]) = m.value // E008
  def outsideScope(m: Optional[Int]) = m.? // E008
  def outsideResult(r: Result[Int, Null]) = r.? // E008
