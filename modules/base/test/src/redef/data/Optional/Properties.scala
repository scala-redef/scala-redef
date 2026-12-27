package redef

import org.scalacheck.{Prop, Properties}
import org.scalacheck.Prop.forAll
import redef.data.{Err, Ok, Optional, Present, toMaybe}
import redef.data.Optional.*

object OptionalProperties extends Properties("Optional"):
  private val domain = List(false, true)
  private def pure(x: Boolean): Optional[Boolean] = Present(x)
  private val laws = new BooleanMonadProperties[Optional[Boolean]](
    Optional.empty[Boolean] :: domain.map(pure), pure, _.map(_), _.flatMap(_)
  )
  include(laws.monad.all)

  property("filters compose and conversion to Result commutes with map") = Prop:
    laws.values.forall: m =>
      laws.maps.forall: p =>
        m.map(p).toResult == m.toResult.map(p) && laws.maps.forall: q =>
          val both = (x: Boolean) => p(x) && q(x)
          m.filter(p).filter(q) == m.filter(both) &&
            m.collect { case x if p(x) => q(x) } == m.filter(p).map(q)

  property("zip agrees with bind and orElse has an empty identity and associates") = Prop:
    val empty = Optional.empty[Boolean]
    laws.values.forall: a =>
      a.orElse(empty) == a && empty.orElse(a) == a && laws.values.forall: b =>
        a.zip(b) == a.flatMap(x => b.map(y => (x, y))) && laws.values.forall: c =>
          a.orElse(b).orElse(c) == a.orElse(b.orElse(c))

  private def optional[A](ref: Option[A]): Optional[A] = ref.toMaybe

  property("observations and defaults agree with Option") = forAll:
    (ref: Option[Int], fallback: Int) =>
      val m = optional(ref)
      val visited = List.newBuilder[Int]
      m.foreach(visited.addOne)
      var evaluations = 0
      val contains = m.contains { evaluations += 1; fallback }
      m.toOption == ref && m.isEmpty == ref.isEmpty && m.nonEmpty == ref.nonEmpty &&
      m.isDefined == ref.isDefined && ref.forall(x => m.toResult == Ok(x).withErr[Null] && m.contains(x)) &&
      evaluations == 1 && contains == ref.contains(fallback) &&
      m.getOrElse(fallback) == ref.getOrElse(fallback) &&
      m.fold(fallback)(_ + 1) == ref.fold(fallback)(_ + 1) &&
      visited.result() == ref.toList && m.toList == ref.toList &&
      Optional.option2Iterable(m).toList == ref.toList

  property("transformations agree with Option") = forAll:
    (ref: Option[Int], f: Int => String, p: Int => Boolean) =>
      val m = optional(ref)
      val pf: PartialFunction[Int, String]^{p, f} = { case x if p(x) => f(x) }
      val select = (x: Int) => Optional.when(p(x))(f(x))
      m.map(f) == optional(ref.map(f)) &&
      m.flatMap(select) == optional(ref.flatMap(x => Option.when(p(x))(f(x)))) &&
      m.collect(pf) == optional(ref.collect(pf)) &&
      m.filter(p) == optional(ref.filter(p)) && m.filterNot(p) == optional(ref.filterNot(p)) &&
      m.exists(p) == ref.exists(p) && m.forall(p) == ref.forall(p)

  property("alternatives, pairs and triples agree with Option") = forAll:
    (ref: Option[Int], other: Option[Int], s: String) =>
      val m = optional(ref)
      val pair = ref.zip(other)
      val triple = ref.map(x => (x, s, x.toLong + 1))
      val (a, b) = pair.unzip

      m.orElse(optional(other)) == optional(ref.orElse(other)) &&
      m.zip(optional(other)) == optional(pair) &&
      optional(pair).unzip == (optional(a), optional(b)) &&
      m.map(x => (x, s, x.toLong + 1)).toOption == triple

  property("flatten agrees with Option") = forAll: (ref: Option[Option[Int]]) =>
    optional(ref.map(x => optional(x))).flatten == optional(ref.flatten)

  property("constructors and orNull agree with Option") = forAll: (ref: Option[String]) =>
    given CanEqual[String | Null, String | Null] = CanEqual.derived
    val m = Optional[String](ref.orNull)
    m == optional(ref) && m.orNull == ref.orNull

  property("strict equality accepts the payload in either position") = forAll: (x: Int) =>
    import scala.language.strictEquality
    val m = Optional(x)
    x == m && m == x && x != Optional.empty[Int]

  property("conversions distinguish empty from present") = forAll: (x: Int) =>
    val m = Optional(x)
    val absent = Optional.empty[Int]
    absent.withErr("missing") == Err("missing") &&
    absent.mapErr(_ => 42) == Err(42) && m.mapErr(_ => sys.error("unexpected error")) == Ok(x) &&
    absent.toResult == Err(null) && m.toResult == Ok(x).withErr[Null] &&
    absent.toEither == Left(null) && m.toEither == Right[Null, Int](x) && m.toOption == Some(x)

  property("only apply collapses a null payload") = Prop:
    given CanEqual[String | Null, String | Null] = CanEqual.derived
    val payload: String | Null = null
    val wrapped: Optional[String | Null] = Present(payload)
    Some(payload).toMaybe.toOption == Some(null) && wrapped.toEither == Right(null) &&
    Optional[String](null).isEmpty && wrapped.isDefined && wrapped.contains(null) &&
    wrapped.getOrElse("fallback") == null && Optional.when(true)(payload) == wrapped &&
    Optional(1).map(_ => payload) == wrapped &&
    Optional(1).collect { case 1 => payload } == wrapped

  property("the extractor preserves the payload type and one layer at a time") = Prop:
    def read[A](x: Optional[A]): Option[A] = x match
      case Present(a) => Some(a)
      case _          => None
    val absent = Optional.empty[String]
    val nested: Optional[Optional[String]] = Present(absent)
    val widened: Any = nested
    val outer: Optional[Any] = Present(widened)
    read(absent).isEmpty && read(nested) == Some(absent) && nested.flatten.isEmpty &&
    read(outer).contains(widened) && read(Present(null)) == Some(null) &&
    read(Present(())) == Some(()) && read(Present(-0.0)).exists(x => 1.0 / x == Double.NegativeInfinity)

  property("ordinary optional layers share the payload key after widening") = Prop:
    val one: Optional[Any] = Present("x")
    val two: Optional[Any] = Present(Present("x"))
    Set[Any]("x", one, two).size == 1 && one.toResult.equals(two.toResult)

  property("Present reflects equality and preserves distinct nullable layers") = Prop:
    val same = Equiv.universal[Any]
    val xs = List[Any](null, "x", Present(null), Present("x"), Present(Present(null)))
    val ms: List[Optional[Any]] = Optional.empty[Any] :: xs.map(Present(_))
    ms.toSet.size == xs.toSet.size + 1 && ms.forall(m => same.equiv(m.flatMap(x => Present(x)), m)) &&
    xs.forall: a =>
      xs.forall: b =>
        val x = Present(a)
        val y = Present(b)
        same.equiv(x, y) == same.equiv(a, b) && (!same.equiv(x, y) || x.## == y.##)

  property("floating point payloads keep their values under Scala equality") = Prop:
    val pos = Optional(0.0)
    val neg = pos.map(_ => -0.0)
    pos == neg && pos.contains(-0.0) && neg.exists(x => 1.0 / x == Double.NegativeInfinity) &&
    Optional(Double.NaN).exists(_.isNaN)

  property("integer folds observe every boundary and evaluate arguments once") = Prop:
    val inputs = List(Int.MinValue, -1, 0, 1, Int.MaxValue).map(Optional(_)) :+ Optional.empty[Int]
    inputs.forall: m =>
      var factories, calls, defaults = 0
      def make(): Int ->{calls} Long =
        factories += 1
        x => { calls += 1; x.toLong * 2 }
      val result = m.fold({ defaults += 1; -3L })(make())
      factories == 1 && (m match
        case Present(x) => result == x.toLong + x && calls == 1 && defaults == 0
        case _          => result == -3L && calls == 0 && defaults == 1)

  property("by-name branches run exactly once when selected") = Prop:
    domain.forall: select =>
      var calls = 0
      def next(): Int =
        calls += 1
        calls
      val m = Optional.when(select)(next())
      val n = Optional.unless(select)(next())
      calls == 1 && m == optional(Option.when(select)(1)) &&
      n == optional(Option.unless(select)(1)) &&
      m.getOrElse(next()) == (if select then 1 else 2) &&
      m.fold(next())(identity) == (if select then 1 else 3) &&
      m.orElse(Optional(next())).contains(if select then 1 else 4) &&
      calls == (if select then 1 else 4)

  property("empty skips callbacks") = Prop:
    val m = Optional.empty[Int]
    def fail(): Nothing = sys.error("unexpected callback")
    m.foreach(_ => fail())
    m.map(_ => fail()).isEmpty && m.flatMap[Int](_ => fail()).isEmpty &&
    m.filter(_ => fail()).isEmpty && m.filterNot(_ => fail()).isEmpty &&
    m.collect { case _ => fail() }.isEmpty && m.fold(1)(_ => fail()) == 1 &&
    !m.exists(_ => fail()) && m.forall(_ => fail())
