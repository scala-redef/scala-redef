package redef.negative

import scala.language.strictEquality
import redef.data.Maybe

object MaybeStrictEquality:
  def wrongMaybe(a: Maybe[Int], b: Maybe[String]) = a == b // E172
  def wrongElement(a: Maybe[Int]) = a.contains("1") // E172
  def raw(a: Maybe[Int]) = a == 1 // E172
  def reversed(a: Maybe[Int]) = 1 == a // E172
