package redef

import org.scalacheck.{Prop, Properties}
import org.scalacheck.Prop.forAll
import redef.data.{Err, Maybe, Ok, Result, maybe, toMaybe}

object MaybeProperties extends Properties("Maybe"):
  private val domain = List(false, true)
  private def pure(x: Boolean): Maybe[Boolean] = Ok(x)
  private val laws = new BooleanMonadProperties[Maybe[Boolean]](
    Maybe.empty[Boolean] :: domain.map(pure), pure, _.map(_), _.flatMap(_)
  )
  include(laws.monad.all)

  property("Maybe is Result with a Null error, including nullable payloads") = Prop:
    given CanEqual[Boolean | Null, Boolean | Null] = CanEqual.derived
    type A = Boolean | Null
    val payloads: List[A] = List(false, true, null)
    summon[Maybe[A] =:= Result[A, Null]]
    val opts: List[Maybe[A]] = Maybe.empty[A] :: payloads.map(Ok(_))
    val results: List[Result[A, Null]] = opts
    results.map(_.toOption) == (None :: payloads.map(Some(_))) &&
      results.forall(r => (r.toResult eq r) && r.toMaybe == r)

  property("independent checks combine absences without dropping present nulls") = Prop:
    type A = Boolean | Null
    given CanEqual[A, A] = CanEqual.derived
    val inputs: List[Maybe[A]] = List(Maybe.empty, Ok(false), Ok(true), Ok(null))
    inputs.forall: a =>
      val pair: Maybe[A => (A, A)] = a.map(x => y => (x, y))
      inputs.forall: b =>
        val expected = a.toOption.zip(b.toOption)
        a.product(b).toOption == expected && b.ap(pair).toOption == expected &&
          a.map2(b)((x, y) => (x, y)).toOption == expected && a.findOk(b) == a.orElse(b) &&
          Result.sequence(List(a, b, a)).toOption == expected.map((x, y) => List(x, y, x))

  property("optional observations agree with the two enum cases") = Prop:
    laws.values.forall: m =>
      m.isEmpty == m.isErr && m.isDefined == m.isOk &&
      m.fold(-1)(b => if b then 1 else 0) == m.fold(b => if b then 1 else 0, _ => -1) &&
      m.withErr("missing").toEither == m.toOption.toRight("missing") &&
      laws.maps.forall(p => m.filter(p).toOption == m.toOption.filter(p))

  property("Boolean bind, fallback and direct style agree with Option") = Prop:
    laws.values.forall: m =>
      laws.binds.forall(f => m.andThen(f).toOption == m.toOption.flatMap(x => f(x).toOption)) &&
      laws.values.forall: n =>
        val pair = maybe { (m.ok, n.ok) }
        val direct = Result[(Boolean, Boolean), Null] { (m.ok, n.ok) }
        m.orElse(n).toOption == m.toOption.orElse(n.toOption) &&
        pair == direct && direct == m.zip(n) && pair.toOption == m.toOption.zip(n.toOption)

  property("filters compose and conversion to Option commutes with map") = Prop:
    laws.values.forall: m =>
      laws.maps.forall: p =>
        m.map(p).toOption == m.toOption.map(p) && laws.maps.forall: q =>
          val both = (x: Boolean) => p(x) && q(x)
          m.filter(p).filter(q) == m.filter(both) &&
            m.collect { case x if p(x) => q(x) } == m.filter(p).map(q)

  property("zip agrees with bind and orElse has an empty identity and associates") = Prop:
    val empty = Maybe.empty[Boolean]
    laws.values.forall: a =>
      a.orElse(empty) == a && empty.orElse(a) == a && laws.values.forall: b =>
        a.zip(b) == a.flatMap(x => b.map(y => (x, y))) && laws.values.forall: c =>
          a.orElse(b).orElse(c) == a.orElse(b.orElse(c))

  private def optional[A](ref: Option[A]): Maybe[A] = ref.toMaybe

  property("observations and defaults agree with Option") = forAll:
    (ref: Option[Int], fallback: Int) =>
      val m = optional(ref)
      val visited = List.newBuilder[Int]
      m.foreach(visited.addOne)
      var evaluations = 0
      val contains = m.contains { evaluations += 1; fallback }
      m.toOption == ref && m.isEmpty == ref.isEmpty && m.nonEmpty == ref.nonEmpty &&
      m.isDefined == ref.isDefined && ref.forall(x => m.toResult == Ok(x).withErr[Null] && m.contains(x)) &&
      evaluations == ref.size && contains == ref.contains(fallback) &&
      m.getOrElse(fallback) == ref.getOrElse(fallback) &&
      m.fold(fallback)(_ + 1) == ref.fold(fallback)(_ + 1) &&
      visited.result() == ref.toList && m.toList == ref.toList &&
      Maybe.option2Iterable(m).toList == ref.toList

  property("transformations agree with Option") = forAll:
    (ref: Option[Int], f: Int => String, p: Int => Boolean) =>
      val m = optional(ref)
      val pf: PartialFunction[Int, String]^{p, f} = { case x if p(x) => f(x) }
      val select = (x: Int) => Maybe.when(p(x))(f(x))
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

  property("nested values round-trip before flattening") = forAll: (ref: Option[Option[Int]]) =>
    val nested = ref.map(_.toMaybe).toMaybe
    nested.map(_.toOption).toOption == ref && nested.flatten == ref.flatten.toMaybe

  property("constructors and orNull agree with Option") = forAll: (ref: Option[String]) =>
    given CanEqual[String | Null, String | Null] = CanEqual.derived
    val m = Maybe[String](ref.orNull)
    m == optional(ref) && m.orNull == ref.orNull

  property("conversions distinguish empty from present") = forAll: (x: Int) =>
    val m = Maybe(x)
    val absent = Maybe.empty[Int]
    absent.withErr("missing") == Err("missing") &&
    absent.mapErr(_ => 42) == Err(42) && m.mapErr(_ => sys.error("unexpected error")) == Ok(x) &&
    absent.toResult == Err(null) && m.toResult == Ok(x).withErr[Null] &&
    absent.toEither == Left(null) && m.toEither == Right[Null, Int](x) && m.toOption == Some(x)

  property("Result and Maybe reuse Ok without collapsing nullable or nested successes") = Prop:
    def read[A](m: Maybe[A]): Option[A] = m match
      case Ok(a) => Some(a)
      case Err(_) => None
    val missing: Maybe[Int] = Err(null)
    val nested: Maybe[Maybe[Int]] = Ok(missing)
    val success: Result[Maybe[Int], Null] = Result.from(nested)
    val failed: Result[Int, String] = Err("missing")
    val nullable: Result[String | Null, String] = Ok(null)
    (success eq nested) && (success.toMaybe eq success) &&
    (Maybe.from(nested) eq nested) && Maybe.from(Some(missing)) == nested &&
    (nested.withErr(sys.error("unexpected error")) eq success) &&
    read(success.to[Maybe[Maybe[Int]]]) == Some(missing) &&
    nullable.toMaybe.toOption.contains(null) && failed.toMaybe.isEmpty &&
    missing.toResult.toMaybe.isEmpty && nested.toResult.toMaybe == nested

  property("only apply collapses a null payload") = Prop:
    given CanEqual[String | Null, String | Null] = CanEqual.derived
    def accept(value: scala.Conversion.into[Option[String | Null]]): Option[String | Null] = value
    val payload: String | Null = null
    val wrapped: Maybe[String | Null] = Ok(payload)
    accept(Maybe.from(Some(payload))) == Some(null) && accept(Maybe.from(None)) == None &&
    Some(payload).toMaybe.toOption == Some(null) && wrapped.toEither == Right(null) &&
    Maybe[String](null).isEmpty && wrapped.isDefined && wrapped.contains(null) &&
    wrapped.getOrElse("fallback") == null && Maybe.when(true)(payload) == wrapped &&
    Maybe(1).map(_ => payload) == wrapped &&
    Maybe(1).collect { case 1 => payload } == wrapped

  property("the extractor preserves the payload type and one layer at a time") = Prop:
    def read[A](x: Maybe[A]): Option[A] = x match
      case Ok(a) => Some(a)
      case Err(_)     => None
    val absent = Maybe.empty[String]
    val nested: Maybe[Maybe[String]] = Ok(absent)
    val widened: Any = nested
    val outer: Maybe[Any] = Ok(widened)
    read(absent).isEmpty && read(nested) == Some(absent) && nested.flatten.isEmpty &&
    read(outer).contains(widened) && read(Ok(null)) == Some(null) &&
    read(Ok(())) == Some(()) && read(Ok(-0.0)).exists(x => 1.0 / x == Double.NegativeInfinity)

  property("ordinary optional layers remain distinct keys after widening") = Prop:
    val one: Maybe[Any] = Ok("x")
    val two: Maybe[Any] = Ok(Ok("x"))
    Set[Any]("x", one, two).size == 3 && !one.toResult.equals(two.toResult)

  property("Ok reflects equality and preserves distinct nullable layers") = Prop:
    val same = Equiv.universal[Any]
    val xs = List[Any](null, "x", Ok(null), Ok("x"), Ok(Ok(null)))
    val ms: List[Maybe[Any]] = Maybe.empty[Any] :: xs.map(Ok(_))
    ms.toSet.size == xs.toSet.size + 1 && ms.forall(m => same.equiv(m.flatMap(x => Ok(x)), m)) &&
    xs.forall: a =>
      xs.forall: b =>
        val x = Ok(a)
        val y = Ok(b)
        same.equiv(x, y) == same.equiv(a, b) && (!same.equiv(x, y) || x.## == y.##)

  property("floating point payloads keep their values under Scala equality") = Prop:
    val pos = Maybe(0.0)
    val neg = pos.map(_ => -0.0)
    pos == neg && pos.contains(-0.0) && neg.exists(x => 1.0 / x == Double.NegativeInfinity) &&
    Maybe(Double.NaN).exists(_.isNaN)

  property("integer folds observe every boundary and evaluate arguments once") = Prop:
    val inputs = List(Int.MinValue, -1, 0, 1, Int.MaxValue).map(Maybe(_)) :+ Maybe.empty[Int]
    inputs.forall: m =>
      var factories, calls, defaults = 0
      def make(): Int ->{calls} Long =
        factories += 1
        x => { calls += 1; x.toLong * 2 }
      val result = m.fold({ defaults += 1; -3L })(make())
      factories == 1 && (m match
        case Ok(x) => result == x.toLong + x && calls == 1 && defaults == 0
        case Err(_)     => result == -3L && calls == 0 && defaults == 1)

  property("by-name branches run exactly once when selected") = Prop:
    domain.forall: select =>
      var calls = 0
      def next(): Int =
        calls += 1
        calls
      val m = Maybe.when(select)(next())
      val n = Maybe.unless(select)(next())
      calls == 1 && m == optional(Option.when(select)(1)) &&
      n == optional(Option.unless(select)(1)) &&
      m.getOrElse(next()) == (if select then 1 else 2) &&
      m.fold(next())(identity) == (if select then 1 else 3) &&
      m.orElse(Maybe(next())).contains(if select then 1 else 4) &&
      m.zip(Maybe(next())).toOption == Option.when(select)((1, 2)) &&
      calls == (if select then 2 else 4)

  property("empty skips callbacks") = Prop:
    val m = Maybe.empty[Int]
    def fail(): Nothing = sys.error("unexpected callback")
    m.foreach(_ => fail())
    m.fold(_ => fail(), _ => true) && Maybe(1).toResult.withErr(fail()).isOk &&
    m.map(_ => fail()).isEmpty && m.flatMap[Int, Null](_ => fail()).isEmpty &&
    m.filter(_ => fail()).isEmpty && m.filterNot(_ => fail()).isEmpty &&
    m.collect { case _ => fail() }.isEmpty && m.fold(1)(_ => fail()) == 1 &&
    !m.exists(_ => fail()) && m.forall(_ => fail())
