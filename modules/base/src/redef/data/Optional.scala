package redef.data

import scala.util.boundary


opaque type Present[+A] <: AnyRef = AnyRef

object Present:

  private final case class Valid(inner: Valid | Null)

  private val presentNull = Valid(null)


  def apply[A](value: A): Present[A] = value.asInstanceOf[AnyRef | Null] match
    case null       => presentNull
    case tag: Valid => Valid(tag)
    case other      => other

  extension [A](p: Present[A])
    def value: A = p match
      case tag: Valid => tag.inner.asInstanceOf[A]
      case other      => other.asInstanceOf[A]


  def unapply[A](m: Optional[A]): View[A] =
    new View(m)

  final class View[+A] private[Present] (private val m: Optional[A]) extends AnyVal:
    def isEmpty: Boolean = m == null

    def get: A = m.nn.value

  export Optional.{apply as _, empty as _, when as _, unless as _, option2Iterable as _, given, *}

end Present

/**
 * The optional fragment of SIP-84 on Scala with explicit nulls.
 *
 * Write `Optional[A]` for `A?`, `Present(a)` for `Ok(a)` and `null` for absence.
 * `Optional(a)` normalizes nullable input. `Present(a)` preserves even a null payload.
 * Use `maybe { x.? + y.? }` for direct style or a guarded `for` comprehension.
 *
 * Stock Scala cannot supply postfix syntax, automatic adaptation, specialized erasure
 * or compiler support for optional extractors.Match on a typed optional, never `Any`.
 * For exhaustivity use `case null` then `case p => p.value`, or use `fold`.
 * `withErr` and `mapErr` return the separate, allocated `Result[A, E]` type.
 *
 * References pass through unchanged, so equality and hashing cannot distinguish
 * ordinary payloads from their optional layers.
 *
 * JVM primitives still box. Only nesting a present null marker needs a new wrapper.
 * This is not a `Product`.
 */
type Optional[+A] = Present[A] | Null

object Optional:

  given [A, B] => CanEqual[A, B] => CanEqual[Optional[A], Optional[B]] = CanEqual.derived
  given left: [A, B] => CanEqual[A, B] => CanEqual[Optional[A], B] = CanEqual.derived
  given right: [A, B] => CanEqual[A, B] => CanEqual[A, Optional[B]] = CanEqual.derived

  def apply[A](value: A | Null): Optional[A] =
      if value == null then null else Present(value)

  inline def empty[A]: Optional[A] =
    null

  inline def when[A](cond: Boolean)(inline value: A): Optional[A] =
    if cond then Present(value) else null

  inline def unless[A](cond: Boolean)(inline value: A): Optional[A] =
    when(!cond)(value)

  def option2Iterable[A](m: Optional[A]): Iterable[A] =
    m.toList

  extension [A](opt: Optional[A])
    inline def isEmpty: Boolean =
      opt == null

    inline def isDefined: Boolean =
      opt != null

    inline def nonEmpty: Boolean =
      opt != null

    inline def fold[B](ifEmpty: => B)(f: A => B): B =
      if opt == null then ifEmpty else f(opt.value)

    inline def getOrElse[B >: A](default: => B): B =
      if opt == null then default else opt.value

    inline def orElse[B >: A](alternative: => Optional[B]): Optional[B] =
      if opt == null then alternative else opt

    inline def orNull: A | Null =
      if opt == null then null else opt.value

    inline def map[B](inline f: A => B): Optional[B] =
      if opt == null then null else Present(f(opt.value))

    inline def flatMap[B](inline f: A => Optional[B]): Optional[B] =
      if opt == null then null else f(opt.value)

    def flatten[B](using ev: A <:< Optional[B]): Optional[B] =
      opt.flatMap(ev)

    inline def foreach[U](inline f: A => U): Unit =
      if opt != null then f(opt.value)

    inline def filter(inline p: A => Boolean): Optional[A] =
      if opt == null || p(opt.value) then opt else null

    inline def filterNot(inline p: A => Boolean): Optional[A] =
      if opt != null && p(opt.value) then null else opt

    inline def withFilter(inline p: A => Boolean): Optional[A] =
      opt.filter(p)

    inline def exists(inline p: A => Boolean): Boolean =
      opt != null && p(opt.value)

    inline def forall(inline p: A => Boolean): Boolean =
      opt == null || p(opt.value)

    def contains[B >: A](elem: B): Boolean =
      opt != null && opt.value == elem

    def collect[B](pf: PartialFunction[A, B]^): Optional[B] =
      if opt == null
      then null
      else pf.andThen(Present(_)).applyOrElse(m.value, _ => null)

    def zip[B](that: Optional[B]): Optional[(A, B)] =
      if opt == null || that == null
      then null
      else Present((opt.value, that.value))

    def unzip[B, C](using pair: A <:< (B, C)): (Optional[B], Optional[C]) =
      if opt == null
      then (null, null)
      else
        val (b, c) = pair(opt.value)
        (Present(b), Present(c))

    def unzip3[B, C, D](
      using triple: A <:< (B, C, D)
    ): (Optional[B], Optional[C], Optional[D]) =
      if opt == null
      then
        (null, null, null)
      else
        val (b, c, d) = triple(opt.value)
        (Present(b), Present(c), Present(d))

    def toList: List[A] =
      if opt == null then Nil else List(opt.value)

    def toOption: Option[A] =
      if opt == null then None else Some(opt.value)

    def toEither: Either[Null, A] =
      if opt == null then Left(null) else Right(opt.value)

    def withErr[E](e: E): Result[A, E] =
      if opt == null then Err(e) else Ok(opt.value)

    def mapErr[E](f: Null => E): Result[A, E] =
      if opt == null then Err(f(null)) else Ok(opt.value)

    def toResult: Result[A, Null] =
      opt.withErr(null)

    inline def ?(using boundary.Label[Null]): A =
      if opt == null then boundary.break(null) else opt.value

end Optional


extension [A](opt: Option[A])
  def toMaybe: Optional[A] = opt match
    case Some(a) => Present(a)
    case None    => null


/**
 * The first empty `.?` exits the scope. A normal null result is present.
 */
inline def maybe[A](inline body: boundary.Label[Null] ?=> A): Optional[A] =
  boundary[Optional[A]](Present(body))
