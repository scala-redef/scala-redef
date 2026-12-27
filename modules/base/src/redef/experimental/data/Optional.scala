package redef.data.experimental

import redef.data.{Err, Ok, Result}
import scala.annotation.experimental

/** Share the success encoding without exposing a subtype relation to Result. */
@experimental
opaque type Present[+A] <: AnyRef = Result[A, Nothing]

@experimental
type Optional[+A] = Present[A] | Null

@experimental
object Present:
  inline given CanEqual[Optional[Any], Null] = CanEqual.derived
  inline given CanEqual[Null, Optional[Any]] = CanEqual.derived

  def apply[A](value: A): Present[A] = Ok(value)

  // Accept the whole union so Scala infers A before narrowing the selector.
  def unapply[A](m: Optional[A]): View[A] = new View(m)
  final class View[+A] private[Present] (private val m: Optional[A]) extends AnyVal:
    def isEmpty: Boolean = m == null
    def get: A = m.nn.value

  extension [A](p: Present[A])
    /** Total after matching null first under explicit nulls. */
    def value: A = p.merge

  extension [A](m: Optional[A])
    def isEmpty: Boolean = m == null
    def isDefined: Boolean = m != null

    def fold[B](ifEmpty: => B)(f: A => B): B = m match
      case null => ifEmpty
      case p    => f(p.value)

    def map[B](f: A => B): Optional[B] = m match
      case null => null
      case p    => Present(f(p.value))

    def flatMap[B](f: A => Optional[B]): Optional[B] = fold[Optional[B]](null)(f)
    def flatten[B](using ev: A <:< Optional[B]): Optional[B] = flatMap(ev)
    def getOrElse[B >: A](fallback: => B): B = if m == null then fallback else m.value
    def filter(p: A => Boolean): Optional[A] = if m == null || p(m.value) then m else null
    def orElse[B >: A](fallback: => Optional[B]): Optional[B] = if isEmpty then fallback else m

    def toResult: Result[A, Null] = m match
      case null => Err(null)
      case p    => p

    def toStable: redef.data.Optional[A] = fold[redef.data.Optional[A]](null)(a => redef.data.Present(a))

@experimental
object Optional:
  def empty[A]: Optional[A] = null

  /** Normalize nullable inputs. Use Present(value) to preserve a present null. */
  def apply[A](value: A | Null): Optional[A] =
    inline given CanEqual[A | Null, Null] = CanEqual.derived
    if value == null then empty else Present(value)

  inline def when[A](cond: Boolean)(value: => A): Optional[A] =
    if cond then Present[A](value) else empty[A]
