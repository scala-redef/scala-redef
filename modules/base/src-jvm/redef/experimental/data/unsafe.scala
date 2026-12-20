package redef.data.experimental

import scala.annotation.experimental

@experimental
object unsafe:
  extension [A](m: Optional[A])
    def get: A = m match
      case null => throw new NoSuchElementException("empty Optional")
      case p    => p.value
