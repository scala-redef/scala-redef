package redef.negative

import redef.data.Optional

object OptionalConstruction:
  val forged: Optional[Int] = 1 // E007
  def unchecked(m: Optional[String]) = m.value // E008
  def outsideScope(m: Optional[Int]) = m.? // E008
