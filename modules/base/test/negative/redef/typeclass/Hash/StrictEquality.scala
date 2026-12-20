package redef.negative

import scala.language.strictEquality
import redef.typeclass.Hash

object HashStrictEquality:
  final class NoEquality
  val invalidHash = Hash[NoEquality] // E172
