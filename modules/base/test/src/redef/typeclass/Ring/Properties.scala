package redef

import org.scalacheck.Properties
import org.scalacheck.Prop.forAll
import redef.typeclass.*

object RingProperties extends Properties("Ring"):
  property("Semiring identities, distributivity and Ring inverses") = forAll:
    (x: Long, y: Long, z: Long) =>
      def laws[A: Ring](a: A, b: A, c: A): Boolean =
        A.plus(a, A.zero) == a && A.times(A.one, a) == a && A.times(a, A.zero) == A.zero &&
        A.plus(a, b) == A.plus(b, a) && A.plus(A.plus(a, b), c) == A.plus(a, A.plus(b, c)) &&
        A.times(A.times(a, b), c) == A.times(a, A.times(b, c)) &&
        A.times(a, A.plus(b, c)) == A.plus(A.times(a, b), A.times(a, c)) &&
        A.plus(a, A.negate(a)) == A.zero && A.minus(A.plus(a, b), b) == a
      laws(x, y, z) && laws(x.toInt, y.toInt, z.toInt) && laws(BigInt(x), BigInt(y), BigInt(z)) &&
      Semiring[Long].times(x, y) == x * y && Ring[Long].minus(x, y) == x - y
