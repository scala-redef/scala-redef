package redef

import org.scalacheck.Properties
import org.scalacheck.Prop.forAll
import redef.data.*
import redef.data.unsafe.*

object OptionalJvmProperties extends Properties("Optional JVM"):
  property("get, toResult and toTry distinguish empty from present") = forAll: (x: Int) =>
    val m = Optional(x)
    val absent = Optional.empty[Int]
    val threw = try
      absent.get
      false
    catch case _: NoSuchElementException => true
    val failed = absent.toTry match
      case Err(_: NoSuchElementException) => true
      case _                             => false
    threw && failed && absent.toResult == Err(null) && m.get == x &&
    m.toResult == Ok(x).withErr[Null] && m.toTry == Ok(x)
