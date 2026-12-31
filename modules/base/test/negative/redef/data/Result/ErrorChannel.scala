package redef.negative

import scala.Conversion.into
import redef.data.{Maybe, Result}

object ResultErrorChannel:
  def accept(value: into[Option[Int]]): Option[Int] = value
  def implicitProjection(r: Result[Int, String]) = accept(r) // E007
  def changeError(r: Result[Int, String]) = r.to[Result[Int, Int | Null]] // E172

  object Imported:
    import redef.data.FromResult.given
    def discard(r: Result[Int, String]) = accept(r) // E007
    def asMissing(r: Result[Int, String]) = Maybe.from(r) // E007
    def unrelated(r: Result[Int, String]) = Result.from[Int, Int | Null](r) // E007

  // The return type is Int, but the handler accepts only String errors.
  def wrongError(r: Result[Int, Int]) =
    Result.unfold[Int, String, Int](identity, _ => -1)(r.ok) // E008
  def wrongRaise() =
    Result.unfold[Int, String, Int](identity, _ => -1)(Result.unfold.raise(1)) // E172
