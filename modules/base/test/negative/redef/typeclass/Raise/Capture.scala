package redef.negative

import redef.typeclass.Raise

object RaiseCapture:
  def leak: Either[String, () -> Int] = Raise.either[String, () -> Int]:
    () => Raise.raise("escape") // E007
