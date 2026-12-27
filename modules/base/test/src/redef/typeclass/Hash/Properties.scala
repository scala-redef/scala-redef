package redef

import org.scalacheck.{Prop, Properties}
import org.scalacheck.Prop.forAll
import redef.data.{Err, Ok, Optional, Present, Result}
import redef.typeclass.*
import scala.util.hashing.Hashing

object HashProperties extends Properties("Hash"):
  property("strict equality follows payload evidence without requiring a custom Eq") = Prop:
    import scala.language.strictEquality
    import redef.data.{Just, Maybe}
    import Result.Conversions.BoxedEquality.*
    val r: Result[Int, String] = Ok(1)
    val m: Maybe[Int] = Just(1)
    val o: Optional[Int] = Present(1)
    val other: Result[Int, String] = Err("bad")
    r != other && r.boxedKey != other.boxedKey && m == (Just(1): Maybe[Int]) &&
    o != Optional.empty[Int] && Present(1) != Present(2) && Just(1) != Just(2) &&
    r.contains(1L) && o.contains(1L) &&
    !Hash[Result[Int, String]].equiv(r, other)

  property("Hash defaults to Scala equality and ## across numeric representations") = forAll: (x: Int) =>
    given CanEqual[Int | Long, Int | Long] = CanEqual.derived
    val h = Hash[Int | Long]
    h.equiv(x, x.toLong) && h.hash(x) == x.## && h.hash(x.toLong) == h.hash(x)

  property("Hash shares equality with Equiv and hashing with Hashing") = forAll: (s: String) =>
    val byLength: Order[String] = Order.by(_.length)
    given Hash[String] = Hash.instance(byLength, _.length)
    val eq: Eq[String] = Hash[String]
    val hash: Hashing[String] = Hash[String]
    eq.equiv(s, s.reverse) && hash.hash(s) == hash.hash(s.reverse) && !eq.equiv(s, s + "a")
