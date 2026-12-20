package redef.data

case class Just[+A](value: A) extends AnyVal derives CanEqual

opaque type Maybe[+A] >: (Just[A] | Nothing) = Just[A] | Nothing

object Maybe:
  given [A, B] => CanEqual[A, B] => CanEqual[Maybe[A], Maybe[B]] = CanEqual.derived
