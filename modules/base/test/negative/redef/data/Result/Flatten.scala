package redef.negative

import redef.data.*
import redef.data.Result.*

object ResultFlatten:
  val plain: Result[Int, String] = Ok(1)
  val invalid = plain.flatten[Int, String] // E172
