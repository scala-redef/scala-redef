package redef.negative

import scala.language.strictEquality
import redef.data.Optional

object OptionalStrictEquality:
  def wrongOptional(a: Optional[Int], b: Optional[String]) = a == b // E172
  def wrongElement(a: Optional[Int]) = a.contains("1") // E172
