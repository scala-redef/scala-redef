package redef.negative

import redef.data.*

object SafeTryConstruction:
  val forged: SafeTry[Int, Exception] = Ok(1) // E007
