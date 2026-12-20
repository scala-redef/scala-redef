package redef.negative

import redef.typeclass.Semigroup.given
import redef.data.{Err, Ok, Result}

object ResultCapture:
  val escapeLabel: Result[() -> Int, String] =
    val bad: Result[Int, String] = Err("x")
    Result[() -> Int, String]: () => bad.ok // E007

  val escapeAcc: Result[() -> Int, List[String]] =
    val bad: Result[Int, List[String]] = Err(List("x"))
    Result.accumulate[() -> Int, List[String]]: // E007
      val h = bad.acc
      () => h.ok // E007

  val escapeUnfold: () -> Int =
    val bad: Result[Int, String] = Err("x")
    Result.unfold[() -> Int, String, () -> Int](identity, _ => () => -1):
      () => bad.ok // E007
