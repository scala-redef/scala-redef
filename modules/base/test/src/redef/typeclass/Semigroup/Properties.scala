package redef

import org.scalacheck.Prop.forAll
import org.scalacheck.Properties
import redef.typeclass.Semigroup
import redef.typeclass.Semigroup.given

object SemigroupProperties extends Properties("Semigroup"):
  property("Semigroup built-in instances satisfy associativity and Builder agrees with combine") = forAll:
    (
        xs: List[Int],
        ys: List[Int],
        zs: List[Int],
        s1: String,
        s2: String,
        s3: String,
        a: Set[Int],
        b: Set[Int],
        c: Set[Int]
    ) =>
      import Semigroup.|+|
      def associative[A: Semigroup](x: A, y: A, z: A): Boolean =
        val left = (x |+| y) |+| z
        left == (x |+| (y |+| z)) &&
        A.combineAllOption(List(x, y, z)) == Some(left) &&
        A.combineAllOption(Nil).isEmpty

      given Int is Semigroup = Semigroup.instance[Int](_ + _)
      associative(xs, ys, zs) &&
      associative(xs.toVector, ys.toVector, zs.toVector) &&
      associative[Seq[Int]](xs, ys, zs) &&
      associative(s1, s2, s3) &&
      associative(a, b, c) &&
      associative((), (), ()) &&
      Semigroup[Int].combineAllOption(List(1, 2, 3)) == Some(6)
