package redef.negative

import redef.data.*
import redef.data.Result.*

object ResultUnsafe:
  def success(r: Result[Int, String]) = r.get // E008
  def failure(r: Result[Int, String]) = r.getErr // E008
