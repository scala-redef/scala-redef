package redef.negative

import scala.language.strictEquality
import redef.data.Result

object ResultStrictEquality:
  def wrongValue(a: Result[Int, String], b: Result[String, String]) = a == b // E172
  def wrongError(a: Result[Int, String], b: Result[Int, Int]) = a == b // E172
  def wrongElement(a: Result[Int, String]) = a.contains("1") // E172
