package redef.data

import scala.annotation.experimental

/** JVM-only partial projections. Import `redef.data.unsafe.*` at the call site. */
object unsafe:
  extension [T, E](result: Result[T, E])
    @experimental
    def get: T = result match
      case Ok(t)  => t
      case Err(_) => throw new NoSuchElementException("Err.get")

    @experimental
    def getErr: E = result match
      case Err(e) => e
      case Ok(_)  => throw new NoSuchElementException("Ok.getErr")

  extension [A](self: Maybe[A])
    /** Empty creates a fresh exception, so this conversion does not commute
     * with `map` under result equality. Use `toResult` for a stable error.
     */
    @experimental
    def toTry: Try[A] = self.withErr(new NoSuchElementException("empty Maybe"))
