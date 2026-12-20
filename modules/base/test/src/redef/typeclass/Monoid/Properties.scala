package redef

import org.scalacheck.Properties
import org.scalacheck.Prop.forAll
import redef.typeclass.*

object MonoidProperties extends Properties("Monoid"):
  property("Monoid identities, repetition and single-pass combination") = forAll:
    (xs: List[Int], s: String) =>
      def laws[A: Monoid](x: A): Boolean =
        A.combine(x, A.empty) == x && A.combine(A.empty, x) == x &&
        A.combineAll(Iterator.empty) == A.empty && A.combineN(x, 0) == A.empty && A.combineN(x, -1) == A.empty &&
        A.combineAll(Iterator(x, x, x)) == A.combine(A.combine(x, x), x)
      laws(xs) && laws(xs.toVector) && laws[Seq[Int]](xs) && laws(xs.toSet) && laws(s) && laws(()) &&
      Monoid[String].combineN(s, 3) == s + s + s && Monoid.instance(1)(_ * _).combineN(3, 4) == 81
