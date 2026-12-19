package redef.data

import scala.annotation.experimental
import scala.util.control.NonFatal

/**
 * The `Try` type represents a computation that may fail during evaluation by
 * raising an exception. It holds either a successfully computed value or the
 * exception that was thrown. This is similar to the [[redef.data.Result]] type,
 * but with different semantics.
 *
 * A `Try[T]` is either an [[Ok]][T] or an [[Err]][Throwable].
 *
 * For example, consider a computation that performs division on user-defined
 * input. `Try` can reduce or eliminate the need for explicit exception handling
 * in all of the places where an exception might be thrown.
 *
 * Example:
 *
 * {{{
 *   import scala.io.StdIn
 *   import redef.data.{Try, Ok, Err}
 *
 *   def divide: Try[Int] = {
 *     val dividend = Try(StdIn.readLine("Enter an Int that you'd like to divide:\n").toInt)
 *     val divisor = Try(StdIn.readLine("Enter an Int that you'd like to divide by:\n").toInt)
 *     val problem = dividend.flatMap(x => divisor.map(y => x/y))
 *     problem match {
 *       case Ok(v) =>
 *         println("Result of " + dividend.get + "/"+ divisor.get +" is: " + v)
 *         Ok(v)
 *       case Err(e) =>
 *         println("You must've divided by zero or entered something that's not an Int. Try again!")
 *         println("Info from the exception: " + e.getMessage)
 *         divide
 *     }
 *   }
 *
 * }}}
 *
 * `Try.apply` and the experimental `filter` and `collect` capture non-fatal
 * exceptions. Rejected filters and guards create fresh exceptions, so combining
 * predicates can change equality. Combining partial functions can also change
 * the reported value. `Try` is a type alias. `Result.map` and `Result.flatMap`
 * propagate existing errors but do not catch exceptions. Use `flatMap(x =>
 * Try(f(x)))` if `f` can throw.
 */
type Try[+T] = Result[T, Throwable]

object Try:

  import Result.*

  extension [T](result: Try[T]) {

    /**
     * Returns the value from this `Ok` or throws the exception if this is a
     * `Failure`.
     */
    def get: T = result match {
      case Ok(value)      => value
      case Err(exception) => throw exception
    }

    /**
     * Inverts this `Try`. If this is a `Failure`, returns its exception wrapped
     * in a `Ok`. If this is a `Ok`, returns a `Failure` containing an
     * `UnsupportedOperationException`.
     */
    def failed: Try[Throwable] = result match
      case Err(e) => Ok(e)
      case Ok(_)  => Err(new UnsupportedOperationException("Success.failed"))

    /**
     * Applies the given partial function to the value from this `Ok` or returns
     * this if this is a `Failure`.
     */
    @experimental
    def collect[U](pf: PartialFunction[T, U]): Try[U] = result match {
      case Err(exception) => Err(exception)
      case Ok(value) =>
        try
          pf.lift(value) match
            case Some(v) => Ok(v)
            case None =>
              Err(
                new NoSuchElementException(
                  "Partial function not defined for " + value
                )
              )
        catch case NonFatal(e) => Err(e)
    }

    /**
     * Converts this to a `Failure` if the predicate is not satisfied.
     */
    @experimental
    def filter(p: T => Boolean): Try[T] = result match {
      case Err(exception) => result
      case Ok(value) =>
        try
          if p(value)
          then result
          else
            Err(
              new NoSuchElementException(
                s"Predicate does not hold for ${value}"
              )
            )
        catch case NonFatal(exc) => Err(exc)
    }

    /**
     * Creates a non-strict filter, which eventually converts this to a
     * `Failure` if the predicate is not satisfied.
     *
     * Note: unlike filter, withFilter does not create a new Try. Instead, it
     * restricts the domain of subsequent `map`, `flatMap`, `foreach`, and
     * `withFilter` operations.
     *
     * As Try is a one-element collection, this may be a bit overkill, but it's
     * consistent with withFilter on Option and the other collections.
     *
     * @param p
     *   the predicate used to test elements.
     * @return
     *   an object of class `WithFilter`, which supports `map`, `flatMap`,
     *   `foreach`, and `withFilter` operations. All these operations apply to
     *   those elements of this Try which satisfy the predicate `p`.
     */
    @experimental
    def withFilter(pred: T => Boolean): WithFilter[T]^{pred} =
      WithFilter(result, pred)

    // /**
    //  * Applies the given function `f` if this is a `Failure`, otherwise returns
    //  * this if this is a `Ok`. This is like `flatMap` for the exception.
    //  */
    // def recoverWith[U >: T](
    //     pf: PartialFunction[Throwable, Try[U]]
    // ): Try[U] =
    //   result match {
    //     case Ok(_) => result
    //     case Failure(exception) =>
    //       try
    //         if pf.isDefinedAt(exception)
    //         then
    //           val v = pf(exception)
    //           if v.isInstanceOf[Failure[?]]
    //           then v.asInstanceOf[Try[U]]
    //           else Ok(v.asInstanceOf[U])
    //         else result
    //       catch case NonFatal(e) => Failure(e)
    //   }

    // /**
    //  * Applies the given function `f` if this is a `Failure`, otherwise returns
    //  * this if this is a `Ok`. This is like map for the exception.
    //  */
    // def recover[U >: T](pf: PartialFunction[Throwable, U]): Try[U] =
    //   result match {
    //     case Ok(_) => result
    //     case Failure(exc) =>
    //       try
    //         if pf.isDefinedAt(exc)
    //         then Ok(pf(exc))
    //         else result
    //       catch case NonFatal(e) => Failure(e)
    //   }

  }

  /**
   * Constructs a `Try` using the by-name parameter as a result value.
   *
   * The evaluation of `r` is attempted once.
   *
   * Any non-fatal exception is caught and results in a `Failure` that holds the
   * exception.
   *
   * @param r
   *   the result value to compute
   * @return
   *   the result of evaluating the value, as a `Ok` or `Failure`
   */
  def apply[T](r: => T): Try[T] =
    try
      val r1 = r
      Ok(r1)
    catch case NonFatal(e) => Err(e)

  /** Evaluates `body`, catching exceptions accepted by `handler` as errors. */
  @experimental
  def catchException[T, E](handler: PartialFunction[Throwable, E]^)(body: => T): Result[T, E] =
    try Ok(body)
    catch case ex: Throwable => Err(handler.applyOrElse(ex, throw _))

  /** Converts `Result[T, Throwable]` into `scala.util.Try[T]`. */
  given scuTryFromResult: [T] => FromResult[T, Throwable, scala.util.Try[T]] =
    case Ok(t)  => scala.util.Success(t)
    case Err(e) => scala.util.Failure(e)

  /** Converts `scala.util.Try[T]` into `Result[T, Throwable]`. */
  given scuTryToResult: [T] => ToResult[T, Throwable, scala.util.Try[T]] =
    case scala.util.Success(v) => Ok(v)
    case scala.util.Failure(e) => Err(e)

  /** Opt-in implicit conversion from `scala.util.Try` to `Try` (`Result[T, Throwable]`). */
  object FromScalaTry:
    given [T] => Conversion[scala.util.Try[T], Try[T]] = Result.from(_)(using scuTryToResult)

  /**
   * Each `None` creates a distinct `NoSuchElementException`. Use `Result.fromOption` / `okOr`
   * with a fixed error when conversion must commute with `map` under result equality.
   */
  @experimental
  object FromOption:
    import Result.Conversions.okOr
    given [T] => Conversion[Option[T], Result[T, NoSuchElementException]] =
      _.okOr(new NoSuchElementException())

end Try

/**
 * a whole WithFilter class for Try to honor the "doesn't create a new
 * collection" contract even though it seems unlikely to matter much in a
 * collection with max size 1.
 */
@experimental
final class WithFilter[T] private[data] (res: Try[T], p: T => Boolean) {
  import Result.*
  import Try.*

  def map[U](f: T => U): Try[U] = res.filter(p).map(f)

  def flatMap[U](f: T => Try[U]): Try[U] = res.filter(p).flatMap(f)

  def foreach[U](f: T => U): Unit = res.filter(p).foreach(f)

  def withFilter(q: T => Boolean): WithFilter[T]^{this, q} =
    new WithFilter(res, x => p(x) && q(x))
}
