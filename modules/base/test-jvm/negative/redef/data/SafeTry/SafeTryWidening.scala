package redef.negative

import redef.data.{Ok, SafeTry}
import scala.language.experimental.saferExceptions

object SafeTryWidening:
  class Failure extends Exception
  def checked: Int throws Failure = throw new Failure

  val hidden = SafeTry[Option[Any], Failure](Some(() => checked))
  val recovered = hidden.toResult match
    case Ok(Some(f: Function0[?])) => f() // E165
    case _ => ()
