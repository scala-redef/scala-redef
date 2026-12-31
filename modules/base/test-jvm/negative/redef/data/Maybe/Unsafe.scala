package redef.negative

import redef.data.*
import redef.data.Maybe.*

object MaybeUnsafe:
  def value(o: Maybe[Int]) = o.get // E008
  def attempt(o: Maybe[Int]) = o.toTry // E008
