package redef

import org.scalacheck.{Prop, Properties}
import org.scalacheck.Prop.forAll
import redef.data.{Err, Just, Maybe, Ok, Optional, Present}
import redef.data.Optional.*

object OptionalProperties extends Properties("Optional"):
  private val domain = List(false, true)
  private def pure(x: Boolean): Optional[Boolean] = Present(x)
  private val values = Optional.empty[Boolean] :: domain.map(pure)

  // Every Boolean function is determined by its two outputs.
  private def functions[A](outputs: List[A]): List[Boolean => A] =
    for
      onFalse <- outputs
      onTrue <- outputs
    yield (x: Boolean) => if x then onTrue else onFalse

  private val maps = functions(domain)
  private val binds = functions(values)

  property("functor identity") = Prop(values.forall(m => m.map(identity) == m))

  property("functor composition") = Prop:
    values.forall: m =>
      maps.forall: f =>
        maps.forall(g => m.map(f).map(g) == m.map(f.andThen(g)))

  property("monad left identity") = Prop:
    domain.forall(x => binds.forall(f => pure(x).flatMap(f) == f(x)))

  property("monad right identity") = Prop(values.forall(m => m.flatMap(pure) == m))

  property("monad associativity") = Prop:
    values.forall: m =>
      binds.forall: f =>
        binds.forall(g => m.flatMap(f).flatMap(g) == m.flatMap(x => f(x).flatMap(g)))

  private def optional[A](ref: Option[A]): Optional[A] = ref match
    case Some(x) => Present(x)
    case None    => null

  property("observations and defaults agree with Option") = forAll:
    (ref: Option[Int], fallback: Int) =>
      val m = optional(ref)
      var visited = List.empty[Int]
      m.foreach(x => visited = x :: visited)
      m.isEmpty == ref.isEmpty && m.nonEmpty == ref.nonEmpty &&
      m.isDefined == ref.isDefined && ref.forall(x => m.get == x && m.contains(x)) &&
      m.contains(fallback) == ref.contains(fallback) &&
      m.getOrElse(fallback) == ref.getOrElse(fallback) &&
      m.fold(fallback)(_ + 1) == ref.fold(fallback)(_ + 1) &&
      visited == ref.toList && m.toList == ref.toList &&
      Optional.option2Iterable(m).toList == ref.toList

  property("transformations agree with Option") = forAll:
    (ref: Option[Int], f: Int => String, p: Int => Boolean) =>
      val m = optional(ref)
      val pf: PartialFunction[Int, String] = { case x if p(x) => f(x) }
      m.map(f) == optional(ref.map(f)) &&
      m.flatMap(x => Optional.when(p(x))(f(x))) == optional(ref.flatMap(x => Option.when(p(x))(f(x)))) &&
      m.collect(pf) == optional(ref.collect(pf)) &&
      m.filter(p) == optional(ref.filter(p)) && m.filterNot(p) == optional(ref.filterNot(p)) &&
      m.exists(p) == ref.exists(p) && m.forall(p) == ref.forall(p)

  property("alternatives, pairs and triples agree with Option") = forAll:
    (ref: Option[Int], other: Option[Int], s: String) =>
      val m = optional(ref)
      val pair = ref.zip(other)
      val triple = ref.map(x => (x, s, x.toLong + 1))
      val (a, b) = pair.unzip
      val (x, y, z) = triple.unzip3
      m.orElse(optional(other)) == optional(ref.orElse(other)) &&
      m.zip(optional(other)) == optional(pair) &&
      optional(pair).unzip == (optional(a), optional(b)) &&
      optional(triple).unzip3 == (optional(x), optional(y), optional(z))

  property("flatten agrees with Option") = forAll: (ref: Option[Option[Int]]) =>
    optional(ref.map(x => optional(x))).flatten == optional(ref.flatten)

  property("constructors and orNull agree with Option") = forAll: (ref: Option[String]) =>
    val m = Optional[String](ref.orNull)
    m == optional(ref) && m.orNull == ref.orNull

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
    threw && failed && absent.toResult == Err(()) && m.get == x &&
    m.toResult == Ok(x) && m.toTry == Ok(x)

  property("only apply collapses a null payload") = Prop:
    val wrapped: Optional[String] = Present[String](null)
    Optional[String](null).isEmpty && wrapped.isDefined && wrapped.contains(null) &&
    wrapped.getOrElse("fallback") == null && Optional.when(true)(null: String) == wrapped &&
    Optional(1).map(_ => null: String) == wrapped &&
    Optional(1).collect { case 1 => null: String } == wrapped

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
      m.orElse(Optional(next())).get == (if select then 1 else 4) &&
      calls == (if select then 1 else 4)

  property("empty skips callbacks") = Prop:
    val m = Optional.empty[Int]
    def fail(): Nothing = sys.error("unexpected callback")
    m.foreach(_ => fail())
    m.map(_ => fail()).isEmpty && m.flatMap[Int](_ => fail()).isEmpty &&
    m.filter(_ => fail()).isEmpty && m.filterNot(_ => fail()).isEmpty &&
    m.collect { case _ => fail() }.isEmpty && m.fold(1)(_ => fail()) == 1 &&
    !m.exists(_ => fail()) && m.forall(_ => fail())

  property("Just preserves its value when widened to Maybe") = forAll: (s: String) =>
    val just = Just(s)
    val widened: Just[Any] = just
    val value: Maybe[String] = just
    val maybe: Maybe[Any] = value
    widened.value == s && maybe == Just(s)
