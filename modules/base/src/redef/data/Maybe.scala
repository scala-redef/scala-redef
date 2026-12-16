package redef.data

case class Just[+A](value: A) extends AnyVal

opaque type Maybe[+A] >: (Just[A] | Nothing) = Just[A] | Nothing
