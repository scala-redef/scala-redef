package redef.data

import scala.Conversion.into
import scala.annotation.experimental
import scala.util.boundary

/** The boxed optional fragment of SIP-84. Match `Ok(a)` for presence and `Err(_)`
 * for absence. `Ok(null)` and `Ok(Err(null))` each preserve a present outer layer.
 */
type Maybe[+A] = Result[A, Null]

type ToMaybe[+A, -V] = ToResult[A, Null, V]
type FromMaybe[-A, V] = FromResult[A, Null, V]

object Maybe:
  private final val absent: Maybe[Nothing] = Err(null)

  /** Adapt an `Option` or another `ToMaybe` source. Unlike `apply`, preserve present nulls. */
  inline def from[A](value: into[Maybe[A]]): Maybe[A] = value

  /** Normalize nullable input. Use `Ok(value)` to preserve a null payload. */
  def apply[A](value: A | Null): Maybe[A] =
    inline given CanEqual[A | Null, Null] = CanEqual.derived
    if value == null then empty else Ok(value)

  def empty[A]: Maybe[A] = absent

  inline def when[A](cond: Boolean)(inline value: A): Maybe[A] =
    if cond then Ok(value) else empty

  inline def unless[A](cond: Boolean)(inline value: A): Maybe[A] =
    when(!cond)(value)

  def option2Iterable[A](m: Maybe[A]): Iterable[A] = m.toList

  /** A guard runs once per use of the view, and only on a present value. */
  final class WithFilter[A] private[Maybe] (opt: Maybe[A], p: A => Boolean):
    def map[B](f: A => B): Maybe[B] = opt.filter(p).map(f)

    @experimental
    def flatMap[B, E >: Null](f: A => Result[B, E]): Result[B, E] = opt.filter(p).flatMap(f)

    def foreach[B](f: A => B): Unit = opt.filter(p).foreach(f)

    def withFilter(q: A => Boolean): WithFilter[A]^{this, q} =
      new WithFilter(opt, a => p(a) && q(a))

  extension [A](opt: Maybe[A])
    inline def isEmpty: Boolean = opt.isErr
    inline def isDefined: Boolean = opt.isOk
    inline def nonEmpty: Boolean = opt.isOk

    inline def fold[B](ifEmpty: => B)(f: A => B): B = opt.fold(f, _ => ifEmpty)

    def filter(p: A => Boolean): Maybe[A] = opt.ensure(null)(p)
    def filterNot(p: A => Boolean): Maybe[A] = opt.filter(a => !p(a))
    def withFilter(p: A => Boolean): WithFilter[A]^{p} = new WithFilter(opt, p)

    def collect[B](pf: PartialFunction[A, B]^): Maybe[B] =
      opt.andThen(a => pf.andThen(Ok(_)).applyOrElse(a, _ => empty[B]))

    def unzip[B, C](using pair: A <:< (B, C)): (Maybe[B], Maybe[C]) = opt match
      case Ok(a) =>
        val (b, c) = pair(a)
        (Ok(b), Ok(c))
      case Err(_) => (empty, empty)

    def toList: List[A] = opt.fold(List(_), _ => Nil)
    inline def toResult: Result[A, Null] = opt

extension [A](opt: Option[A])
  def toMaybe: Maybe[A] = opt.fold(Maybe.empty[A])(Ok(_))

/**
 * The first empty `.ok` exits the scope. A normal null result is present.
 * Use `a.andThen(next)` for one dependent step. Use `a.map2(b)(f)` if both inputs must run.
 */
def maybe[A](body: (boundary.Label[Maybe[A]], Result.EvalOps) ?=> A): Maybe[A] =
  Result[A, Null](body)
