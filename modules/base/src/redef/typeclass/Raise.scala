package redef.typeclass

import scala.caps.Control

import redef.data.Result


/** A scoped control capability. Raising an error exits the nearest supplied handler. */
trait Raise[-E] extends Control:

  def raise(error: E): Nothing

object Raise:

  inline def raise[E](error: E)(using r: Raise[E]): Nothing =
    r.raise(error)

  def result[E, A](body: Raise[E] ?=> A): Result[A, E] =
    Result[A, E]:
      val handler = new Raise[E]:
        def raise(error: E): Nothing = Result.raise(error)
      body(using handler)

  def either[E, A](body: Raise[E] ?=> A): Either[E, A] =
    result[E, A](body).toEither

  def option[A](body: Raise[Any] ?=> A): Option[A] =
    result[Any, A](body).toOption

  /**
   * Gives each element its own handler so later checks still run after `raise`.
   * For a single input, returning `Err(e)` gives `Right(List(Err(e)))`.
   * Calling `raise(e)` gives `Left(List(e))`.
   * If `check` already returns a `Result`, use `Result.traverseAll(xs)(check).toEither`
   * to collect its errors without a handler per element.
   */
  def accumulate[E, A, B](xs: List[A])(f: A => Raise[E] ?=> B): Either[List[E], List[B]] =
    Result.traverseAll(xs)(a => result[E, B](f(a))).toEither

end Raise
