package redef.negative

import redef.typeclass.Semigroup.given
import redef.data.{Err, Maybe, Ok, Result, maybe}

object ResultCapture:
  def escapeMaybe(m: Maybe[Int]): Maybe[() -> Int] =
    maybe[() -> Int]: () => m.ok // E007

  val escapeLabel: Result[() -> Int, String] =
    val bad: Result[Int, String] = Err("x")
    Result[() -> Int, String]: () => bad.ok // E007

  // A regular function can capture local state, but not an exit from a closed block.
  def saveExits(r: Result[Int, String], m: Maybe[Int]): Int =
    var saved: () => Int = () => 0
    Result[Int, String]:
      saved = () => r.ok // E223
      1
    maybe[Int]:
      saved = () => m.ok // E223
      2
    Result.task[String]:
      saved = () => Result.raise("late") // E223
    Result.unfold[Int, String, Int](identity, _ => -1):
      saved = () => r.ok // E223
      3
    saved()

  def escapeGuard(m: Maybe[Int]) =
    maybe[Maybe.WithFilter[Int]^]:
      m.withFilter(_ => m.ok > 0) // E007

  val escapeAcc: Result[() -> Int, List[String]] =
    val bad: Result[Int, List[String]] = Err(List("x"))
    Result.accumulate[() -> Int, List[String]]:
      val h = bad.acc
      () => h.ok // E007

  // Ordinary callbacks allow captures, but cannot outlive the accumulator's boundary.
  def saveCallback(bad: Result[Int, List[String]]): Int =
    var saved: () => Int = () => 0
    Result.accumulate[Int, List[String]]:
      val h = bad.acc
      saved = () => h.ok // E223
      1
    saved()

  def returnCallback(good: Result[Int, List[String]]) =
    Result.accumulate[() => Int, List[String]]:
      val h = good.acc
      () => h.ok // E223

  val escapeUnfold: () -> Int =
    val bad: Result[Int, String] = Err("x")
    Result.unfold[() -> Int, String, () -> Int](identity, _ => () => -1):
      () => bad.ok // E007
