package redef

import org.scalacheck.Prop.forAll
import org.scalacheck.Properties

import redef.typeclass.{Semigroup, Monoid}


private final class Box[+A](val value: A):
  def append[B >: A: Semigroup](other: Box[B]): Box[B] = new Box(B.combine(value, other.value))
  def concat[B >: A: Monoid](other: Box[B]): Box[B] = new Box(B.combine(value, other.value))

object SemigroupProperties extends Properties("Semigroup"):
  property("nested Semigroup calls infer List rather than Seq") =
    val result = new Box(List(1)).append(new Box(List(2)).append(new Box(List(3))))
    val values: List[Int] = result.value
    values == List(1, 2, 3)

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
      def associative[A: Semigroup](x: A, y: A, z: A)(using CanEqual[A, A]): Boolean =
        val left = (x |+| y) |+| z
        val builder = A.newBuilder(x)
        builder.addOne(y)
        builder.addOne(z)
        left == (x |+| (y |+| z)) && builder.result() == left

      given Int is Semigroup = Semigroup.instance[Int](_ + _)
      associative(xs, ys, zs) &&
      associative(xs.toVector, ys.toVector, zs.toVector) &&
      associative[Seq[Int]](xs, ys, zs) &&
      associative(s1, s2, s3) &&
      associative(a, b, c) &&
      associative((), (), ()) &&
      associative[Null](null, null, null) &&
      associative(1, 2, 3)

object MonoidProperties extends Properties("Monoid"):
  property("nested Monoid calls infer List rather than Seq") =
    val result = new Box(List(1)).concat(new Box(List(2)).concat(new Box(List(3))))
    val values: List[Int] = result.value
    values == List(1, 2, 3)

  property("Monoid identities, repetition and single-pass combination") = forAll:
    (xs: List[Int], s: String) =>
      def laws[A: Monoid](x: A)(using CanEqual[A, A]): Boolean =
        A.combine(x, A.empty) == x && A.combine(A.empty, x) == x &&
        A.combineAll(Iterator.empty) == A.empty && A.combineN(x, 0) == A.empty && A.combineN(x, -1) == A.empty &&
        A.combineAll(Iterator(x, x, x)) == A.combine(A.combine(x, x), x)
      laws(xs) && laws(xs.toVector) && laws[Seq[Int]](xs) && laws(xs.toSet) && laws(s) && laws(()) && laws[Null](null) &&
      Monoid[String].combineN(s, 3) == s + s + s && Monoid.instance(1)(_ * _).combineN(3, 4) == 81

  property("combineAll distinguishes empty input from a null result") =
    given CanEqual[String | Null, String | Null] = CanEqual.derived
    val m = Monoid.instance[String | Null]("")((x, y) => if x == null || y == null then null else x + y)
    m.combineAll(Iterator.empty) == "" && m.combineAll(Iterator(null)) == null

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
      m.combineAll(Iterator(x, y, z)).toList == expected &&
      Monoid[IArray[String]].combineN(IArray("a", "b").unsafeAssumePure, 2).toList == List("a", "b", "a", "b")
