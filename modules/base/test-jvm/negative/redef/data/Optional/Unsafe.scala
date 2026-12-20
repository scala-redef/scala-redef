package redef.negative

import redef.data.*
import redef.data.Optional.*

object OptionalUnsafe:
  def value(o: Optional[Int]) = o.get // E008
  def attempt(o: Optional[Int]) = o.toTry // E008
