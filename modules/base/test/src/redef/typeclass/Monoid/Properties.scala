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

  property("IArray concatenation preserves order and has an empty identity") = forAll:
    (xs: List[Int], ys: List[Int], zs: List[Int]) =>
      import scala.caps.unsafe.unsafeAssumePure
      val m = Monoid[IArray[Int]]
      val sg = Semigroup[IArray[Int]]
      val x = IArray.from(xs).unsafeAssumePure
      val y = IArray.from(ys).unsafeAssumePure
      val z = IArray.from(zs).unsafeAssumePure
      val expected = xs ++ ys ++ zs
      m.combine(m.empty, x).toList == xs && m.combine(x, m.empty).toList == xs &&
      m.combineAll(Iterator.empty).isEmpty &&
      sg.combine(sg.combine(x, y), z).toList == expected && sg.combine(x, sg.combine(y, z)).toList == expected &&
      sg.combineAllOption(Iterator(x, y, z)).exists(_.toList == expected) &&
      Monoid[IArray[String]].combineN(IArray("a", "b").unsafeAssumePure, 2).toList == List("a", "b", "a", "b")
