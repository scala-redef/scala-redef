package redef

import org.scalacheck.Properties
import org.scalacheck.Prop.forAll
import redef.data.{Just, Maybe}

object MaybeProperties extends Properties("Maybe"):
  property("Just preserves its value when widened to Maybe") = forAll: (s: String) =>
    val just = Just(s)
    val widened: Just[Any] = just
    val value: Maybe[String] = just
    val maybe: Maybe[Any] = value
    s.equals(widened.value) && Just(s).equals(maybe)
