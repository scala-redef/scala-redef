package redef.negative

import redef.data.{Err, Maybe, Result}

object MaybeConstruction:
  val forged: Maybe[Int] = 1 // E007
  val raw: Maybe[Int] = null // E007
  val failed: Maybe[Int] = Err("missing") // E007
  val plain: Maybe[Int] = Some(1) // E007
  val plainResult: Result[Int, String] = Right(1) // E007
  def plainOption(m: Maybe[Int]): Option[Int] = m // E007
  def discardError(r: Result[Int, String]) = Maybe.from(r) // E007
  def uncheckedResult(r: Result[Int, String]): Maybe[Int] = r // E007
  def nested(m: Maybe[Int]): Maybe[Maybe[Int]] = m // E007
  def unchecked(m: Maybe[String]) = m.value // E008
  def outsideScope(m: Maybe[Int]) = m.ok // E008
