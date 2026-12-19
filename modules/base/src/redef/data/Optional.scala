package redef.data

import java.util.Objects
import scala.CanEqual
import scala.annotation.experimental
import scala.collection.Iterable
import scala.collection.immutable.{List, Nil}

private[data] def samePayload(x: Any, y: Any): Boolean =
  Objects.equals(x.asInstanceOf[AnyRef | Null], y.asInstanceOf[AnyRef | Null])

/** A distinct product even after widening the payload or the optional to Any. */
final case class Present[+A](value: A):
  // Boxed equality is reflexive for NaN and distinguishes the two zeros.
  override def equals(other: Any): Boolean = other.asInstanceOf[Matchable] match
    case that: Present[?] => samePayload(value, that.value)
    case _                => false

  override def hashCode(): Int = 31 + Objects.hashCode(value.asInstanceOf[AnyRef | Null])

/** Null is empty. Use Present to store a null payload without losing a layer. */
type Optional[+A] = Present[A] | Null

object Present:
  private val presentNull = new Present[Null](null)
  private val yes = new Present(true)
  private val no = new Present(false)

  def apply(value: Boolean): Present[Boolean] = if value then yes else no

  def apply[A](value: A): Present[A] =
    // The cached immutable product contains exactly the supplied value.
    if value == null then presentNull.asInstanceOf[Present[A]]
    else new Present(value)

  // A transparent union looks up extensions on its alternatives.
  export Optional.{apply as _, empty as _, when as _, unless as _, option2Iterable as _, given, *}

object Optional:

  extension [A](self: Optional[A])

    /**
     * Returns true if the option is $null, false otherwise.
     *
     * This is equivalent to:
     *
     * ```scala
     * optional match {
     *   case Present(_) => false
     *   case null       => true
     * }
     * ```
     */
    final inline def isEmpty: Boolean =
      self match
        case null => true
        case _    => false

    /**
     * Returns true if the option is an instance of $some, false otherwise.
     *
     * This is equivalent to:
     *
     * ```scala
     * optional match {
     *   case Present(_) => true
     *   case null       => false
     * }
     * ```
     */
    final inline def isDefined: Boolean =
      !isEmpty

    /**
     * Returns the option's value.
     *
     * This is equivalent to:
     *
     * ```scala
     * optional match {
     *   case Present(x) => x
     *   case null       => throw new NoSuchElementException
     * }
     * ```
     *
     * @note
     *   The option must be nonempty.
     * @throws NoSuchElementException
     *   if the option is empty.
     */
    def get: A = self match
      case null => throw new NoSuchElementException("Null.get")
      case p    => p.value

    /**
     * Returns the option's value if the option is nonempty, otherwise return
     * the result of evaluating `default`.
     *
     * This is equivalent to:
     *
     * ```scala
     * option match {
     *   case Present(x) => x
     *   case null       => default
     * }
     * ```
     *
     * @param default
     *   the default expression.
     */
    final inline def getOrElse[B >: A](default: => B): B =
      self match
        case null => default
        case p    => p.value

    /**
     * Returns the option's value if it is nonempty, or `null` if it is empty.
     *
     * Although the use of null is discouraged, code written to use $option must
     * often interface with code that expects and returns nulls.
     *
     * This is equivalent to:
     *
     * ```scala
     * optional match {
     *   case Present(x) => x
     *   case null       => null
     * }
     * ```
     *
     * @example
     *
     * ```scala
     * val initialText: Optional[String] = getInitialText
     * val textField = new JComponent(initialText.orNull, 20)
     * ```
     */
    final inline def orNull[A1 >: A](using ev: Null <:< A1): A1 =
      self.getOrElse(ev(null))

    /**
     * Returns a $some containing the result of applying $f to this $option's
     * value if this $option is nonempty. Otherwise return $null.
     *
     * This is equivalent to:
     *
     * ```scala
     * optional match {
     *   case Present(x) => Present(f(x))
     *   case null       => null
     * }
     * ```
     *
     * @note
     *   This is similar to `flatMap` except here, $f does not need to wrap its
     *   result in an $option.
     *
     * @param f
     *   the function to apply
     * @see
     *   flatMap
     * @see
     *   foreach
     */
    // Keep the reference comparison generic: inlining reboxes primitive inputs and outputs.
    final def map[B](f: A => B): Optional[B] =
      self match
        case null => null
        case p =>
          val before = p.value
          val after = f(before)
          // Equality alone would discard distinct but equal replacements.
          if before.asInstanceOf[AnyRef] eq after.asInstanceOf[AnyRef] then p.asInstanceOf[Present[B]]
          else Present(after)

    /**
     * Returns the result of applying $f to this $option's value if the $option
     * is nonempty. Otherwise, evaluates expression `ifEmpty`.
     *
     * This is equivalent to:
     *
     * ```scala
     * optional match {
     *   case Present(x) => f(x)
     *   case null       => ifEmpty
     * }
     * ```
     *
     * This is also equivalent to:
     *
     * ```scala
     * option.map(f).getOrElse(ifEmpty)
     * ```
     *
     * @param ifEmpty
     *   the expression to evaluate if empty.
     * @param f
     *   the function to apply if nonempty.
     */
    final inline def fold[B](ifEmpty: => B)(f: A => B): B =
      self match
        case null => ifEmpty
        case p    => f(p.value)

    /**
     * Returns the result of applying $f to this $option's value if this $option
     * is nonempty. Returns $null if this $option is empty. Slightly different
     * from `map` in that $f is expected to return an $option (which could be
     * $null).
     *
     * This is equivalent to:
     *
     * ```scala
     * optional match {
     *   case Present(x) => f(x)
     *   case null       => null
     * }
     * ```
     *
     * @param f
     *   the function to apply
     * @see
     *   map
     * @see
     *   foreach
     */
    final inline def flatMap[B](f: A => Optional[B]): Optional[B] =
      self match
        case null => null
        case p    => f(p.value)

    /**
     * Returns the nested $option value if it is nonempty. Otherwise, return
     * $null.
     *
     * This is equivalent to:
     *
     * ```scala
     * optional match {
     *   case Present(Present(b)) => Present(b)
     *   case _                   => null
     * }
     * ```
     *
     * @example
     *
     * ```scala
     * Present(Present("something")).flatten
     * ```
     *
     * @param ev
     *   an implicit conversion that asserts that the value is also an $option.
     * @see
     *   flatMap
     */
    def flatten[B](using ev: A <:< Optional[B]): Optional[B] =
      if isEmpty then null else ev(self.get)

    /**
     * Returns this $option if it is nonempty **and** applying the predicate $p
     * to this $option's value returns true. Otherwise, return $null.
     *
     * This is equivalent to:
     *
     * ```scala
     * option match {
     *   case Present(x) if p(x) => Present(x)
     *   case _                  => null
     * }
     * ```
     *
     * @param p
     *   the predicate used for testing.
     */
    final inline def filter(p: A => Boolean): Optional[A] =
      if isEmpty || p(self.get) then self else null

    /**
     * Returns this $option if it is nonempty **and** applying the predicate $p
     * to this $option's value returns false. Otherwise, return $null.
     *
     * This is equivalent to:
     *
     * ```scala
     * optional match {
     *   case Present(x) if !p(x) => Present(x)
     *   case _                   => null
     * }
     * ```
     *
     * @param p
     *   the predicate used for testing.
     */
    final inline def filterNot(p: A => Boolean): Optional[A] =
      if isEmpty || !p(self.get) then self else null

    /**
     * Returns false if the option is $null, true otherwise.
     *
     * This is equivalent to:
     *
     * ```scala
     * optional match {
     *   case Present(_) => true
     *   case null       => false
     * }
     * ```
     *
     * @note
     *   Implemented here to avoid the implicit conversion to Iterable.
     */
    final inline def nonEmpty: Boolean =
      isDefined

    /**
     * Tests whether the option contains a given value as an element.
     *
     * This is equivalent to:
     *
     * ```scala
     * optional match {
     *   case Present(x) => x == elem
     *   case null       => false
     * }
     * ```
     *
     * @example
     *
     * ```scala
     * // Returns true because Present instance contains string "something" which equals "something".
     * Present("something") contains "something"
     *
     * // Returns false because "something" != "anything".
     * Present("something") contains "anything"
     *
     * // Returns false when method called on null.
     * null contains "anything"
     * ```
     *
     * @param elem
     *   the element to test.
     * @return
     *   `true` if the option has an element equal to `elem` under the same
     *   null-safe boxed equality as `Present`, `false` otherwise.
     */
    final def contains[A1 >: A](elem: A1): Boolean =
      !isEmpty && samePayload(self.get, elem)

    /**
     * Returns true if this option is nonempty **and** the predicate $p returns
     * true when applied to this $option's value. Otherwise, returns false.
     *
     * This is equivalent to:
     *
     * ```scala
     * optional match {
     *   case Present(x) => p(x)
     *   case null       => false
     * }
     * ```
     *
     * @param p
     *   the predicate to test
     */
    final inline def exists(p: A => Boolean): Boolean =
      !isEmpty && p(self.get)

    /**
     * Returns true if this option is empty **or** the predicate $p returns true
     * when applied to this $option's value.
     *
     * This is equivalent to:
     *
     * ```scala
     * optional match {
     *   case Present(x) => p(x)
     *   case null       => true
     * }
     * ```
     *
     * @param p
     *   the predicate to test
     */
    final inline def forall(p: A => Boolean): Boolean =
      isEmpty || p(self.get)

    /**
     * Applies the given procedure $f to the option's value, if it is nonempty.
     * Otherwise, do nothing.
     *
     * This is equivalent to:
     *
     * ```scala
     * optional match {
     *   case Present(x) => f(x)
     *   case null       => ()
     * }
     * ```
     *
     * @param f
     *   the procedure to apply.
     * @see
     *   map
     * @see
     *   flatMap
     */
    final inline def foreach[U](f: A => U): Unit =
      if !isEmpty then f(self.get)

    /**
     * Returns a $some containing the result of applying `pf` to this $option's
     * contained value, **if** this option is nonempty **and** `pf` is defined
     * for that value. Returns $null otherwise.
     *
     * @example
     *
     * ```scala
     * // Returns Present(HTTP) because the partial function covers the case.
     * Present("http") collect { case "http" => "HTTP" }
     *
     * // Returns null because the partial function doesn't cover the case.
     * Present("ftp") collect { case "http" => "HTTP" }
     *
     * // Returns null because the option is empty. There is no value to pass to the partial function.
     * null collect { case value => value }
     * ```
     *
     * @param pf
     *   the partial function.
     * @return
     *   the result of applying `pf` to this $option's value (if possible), or
     *   $null.
     */
    final inline def collect[B](pf: PartialFunction[A, B]^): Optional[B] =
      if isEmpty then null
      else
        pf.lift(self.get) match
          case Some(value) => Present(value)
          case None        => null

    /**
     * Returns this $option if it is nonempty, otherwise return the result of
     * evaluating `alternative`.
     *
     * This is equivalent to:
     *
     * ```scala
     * optional match {
     *   case Present(x) => Present(x)
     *   case null       => alternative
     * }
     * ```
     *
     * @param alternative
     *   the alternative expression.
     */
    final inline def orElse[B >: A](alternative: => Optional[B]): Optional[B] =
      if isEmpty then alternative else self

    /**
     * Returns a $some formed from this option and another option by combining
     * the corresponding elements in a pair. If either of the two options is
     * empty, $null is returned.
     *
     * This is equivalent to:
     *
     * ```scala
     * (option1, option2) match {
     *   case (Present(x), Present(y)) => Present((x, y))
     *   case _                        => null
     * }
     * ```
     *
     * @example
     *
     * ```scala
     * // Returns Present(("foo", "bar")) because both options are nonempty.
     * Present("foo") zip Present("bar")
     *
     * // Returns null because `that` option is empty.
     * Present("foo") zip null
     *
     * // Returns null because `this` option is empty.
     * null zip Present("bar")
     * ```
     *
     * @param that
     *   the options which is going to be zipped
     */
    final def zip[A1 >: A, B](that: Optional[B]): Optional[(A1, B)] =
      if isEmpty || that.isEmpty then null else Present((self.get, that.get))

    /**
     * Converts an Optional of a pair into an Optional of the first element and
     * an Optional of the second element.
     *
     * This is equivalent to:
     *
     * ```scala
     * optional match {
     *   case Present((x, y)) => (Present(x), Present(y))
     *   case _               => (null, null)
     * }
     * ```
     *
     * @tparam A1
     *   the type of the first half of the element pair
     * @tparam A2
     *   the type of the second half of the element pair
     * @param asPair
     *   an implicit conversion which asserts that the element type of this
     *   Optional is a pair.
     * @return
     *   a pair of Options, containing, respectively, the first and second half
     *   of the element pair of this Optional.
     */
    final def unzip[A1, A2](using
        asPair: A <:< (A1, A2)
    ): (Optional[A1], Optional[A2]) =
      if isEmpty
      then //
        (null, null)
      else
        val e = asPair(self.get)
        (Present(e._1), Present(e._2))

    /**
     * Converts an Optional of a triple into three Options, one containing the
     * element from each position of the triple.
     *
     * This is equivalent to:
     *
     * ```scala
     * optional match {
     *   case Present((x, y, z)) => (Present(x), Present(y), Present(z))
     *   case _                  => (null, null, null)
     * }
     * ```
     *
     * @tparam A1
     *   the type of the first of three elements in the triple
     * @tparam A2
     *   the type of the second of three elements in the triple
     * @tparam A3
     *   the type of the third of three elements in the triple
     * @param asTriple
     *   an implicit conversion which asserts that the element type of this
     *   Optional is a triple.
     * @return
     *   a triple of Options, containing, respectively, the first, second, and
     *   third elements from the element triple of this Optional.
     */
    final def unzip3[A1, A2, A3](using
        asTriple: A <:< (A1, A2, A3)
    ): (Optional[A1], Optional[A2], Optional[A3]) =
      if isEmpty
      then //
        (null, null, null)
      else
        val e = asTriple(self.get)
        (Present(e._1), Present(e._2), Present(e._3))

    /**
     * Returns a singleton list containing the $option's value if it is
     * nonempty, or the empty list if the $option is empty.
     *
     * This is equivalent to:
     *
     * ```scala
     * optional match {
     *   case Present(x) => List(x)
     *   case null       => Nil
     * }
     * ```
     */
    def toList: List[A] =
      if isEmpty then List() else ::(self.get, Nil)

    def toResult: Result[A, Unit] =
      if isEmpty
      then Err(())
      else Ok(self.get)

    /** Empty creates a fresh exception, so this conversion does not commute
     * with `map` under result equality. Use `toResult` for a stable error.
     */
    @experimental
    def toTry: Try[A] =
      if isEmpty
      then Err(new NoSuchElementException("null.get"))
      else Ok(self.get)

  given [A, B] => CanEqual[A, B] => CanEqual[Optional[A], Optional[B]] =
    CanEqual.derived

  /** Keep conversion explicit so Iterable.map cannot shadow Optional.map. */
  def option2Iterable[A](xo: Optional[A]): Iterable[A] = xo.toList

  def apply(x: Boolean): Present[Boolean] = Present(x)

  /** Creates `Present(x)` if `x` is not null, and null otherwise. */
  // Keep the erased argument: inlining can box an Int for each use of x.
  def apply[A](x: A | Null): Optional[A] =
    if x == null then null else new Present(x)

  /** Returns the empty optional. */
  inline def empty[A]: Optional[A] = null

  /** Evaluates and wraps `a` only when `cond` is true. */
  inline def when[A](cond: Boolean)(a: => A): Optional[A] =
    if cond then Present[A](a) else null

  /** Evaluates and wraps `a` only when `cond` is false. */
  inline def unless[A](cond: Boolean)(a: => A): Optional[A] =
    when[A](!cond)(a)

end Optional
