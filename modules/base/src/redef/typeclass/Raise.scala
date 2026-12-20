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

  /** Give each element its own exit point so later elements still run after an error. */
  def accumulate[E, A, B](xs: List[A])(f: A => Raise[E] ?=> B): Either[List[E], List[B]] =
    Result.traverseAll(xs)(a => result[E, B](f(a))).toEither

end Raise
