package redef.data

import scala.annotation.experimental
import scala.language.experimental.saferExceptions
import scala.reflect.TypeTest

/** Experimental: capture checking cannot prevent every escape through `Any`. */
@experimental
opaque type SafeTry[+T, +E <: Exception] = Result[T, E]

@experimental
object SafeTry:
  extension [T, E <: Exception](attempt: SafeTry[T, E])
    def toResult: Result[T, E] = attempt

  /**
   * Evaluates `r` once. Only exceptions matching `E` become errors. Generic
   * callers must forward `TypeTest[Exception, E]` from the call site. Treat
   * unchecked type tests (E092) as errors to avoid matching an erased `E`.
   * `Matchable` rules out direct widening to `Any`, but cannot protect external
   * writes.
   */
  def apply[T <: Matchable, E <: Exception](r: => T throws E)(using
      matches: TypeTest[Exception, E]
  ): SafeTry[T, E] =
    try
      val r1 = r
      Ok(r1)
    catch
      case ex: Exception =>
        ex match
          case matches(e) => Err(e)
          case other      =>
            // A Java callback can throw an undeclared exception. Never label it E.
            import scala.unsafeExceptions.canThrowAny
            throw other

  def ok[T, E <: Exception](value: T): SafeTry[T, E] = Ok(value)
  def failure[T, E <: Exception](err: E): SafeTry[T, E] = Err(err)
