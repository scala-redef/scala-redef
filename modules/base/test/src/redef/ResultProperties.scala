package redef

import org.scalacheck.Prop.forAll
import org.scalacheck.Properties
import redef.base.typeclass.Semigroup
import redef.base.typeclass.Semigroup.given
import redef.data.*
import redef.data.Result.*

object ResultProperties extends Properties("Result"):
  private type R = Result[Boolean, Boolean]
  private val bits = List(false, true)
  private def pure(x: Boolean): R = Ok(x)
  private val laws = new BooleanMonadProperties[R](
    bits.map(pure) ++ bits.map(Err(_)),
    pure,
    _.map(_),
    _.flatMap(_)
  )
  import laws.{binds, maps, values}
  include(laws.monad.all)

  property("Applicative laws for error-accumulating ap and product") = forAll:
    (a: Result[Int, List[String]], b: Result[Int, List[String]], c: Result[Int, List[String]]) =>
      val f: Int -> Int = _ + 1
      val g: Int -> Int = _ * 2
      val compose: (Int -> Int) -> (Int -> Int) -> Int -> Int = f1 => g1 => x => f1(g1(x))
      val ff: Result[Int -> Int, List[String]] = if a.isOk then Ok(f) else Err(List("ff"))
      val fg: Result[Int -> Int, List[String]] = if b.isOk then Ok(g) else Err(List("fg"))

      // Identity, homomorphism, interchange, composition
      val apId = a.ap(Ok(identity[Int])) == a
      val apHom = (Ok(3): Result[Int, List[String]]).ap(Ok(f)) == Ok(f(3))
      val apInter = (Ok(3): Result[Int, List[String]]).ap(ff) ==
        ff.ap(Ok((fn: Int -> Int) => fn(3)))
      val apComp = a.ap(fg.ap(ff.map(compose))) == a.ap(fg).ap(ff)

      // Product associativity and coherence with ap
      val prodAssoc =
        a.product(b).product(c).map { case ((x, y), z) => (x, (y, z)) } == a.product(b.product(c))
      val prodCoherent = a.product(b) == b.ap(a.map(x => y => (x, y)))
      apId && apHom && apInter && apComp && prodAssoc && prodCoherent

  property("combine and findOk satisfy Semigroup / SemigroupK associativity") = forAll:
    (a: Result[String, List[Int]], b: Result[String, List[Int]], c: Result[String, List[Int]]) =>
      a.combine(b).combine(c) == a.combine(b.combine(c)) &&
      a.findOk(b).findOk(c) == a.findOk(b.findOk(c))

  property("fallback associates and traced products preserve the first failing position") =
    values.forall: a =>
      values.forall: b =>
        values.forall: c =>
          val left = a
            .andTrace(b)
            .andTrace(c)
            .map { case ((x, y), z) => (x, (y, z)) }
            .mapErr[Either[Boolean, Either[Boolean, Boolean]]] {
              case Left(Left(e))  => Left(e)
              case Left(Right(e)) => Right(Left(e))
              case Right(e)       => Right(Right(e))
            }
          a.orElse(b).orElse(c) == a.orElse(b.orElse(c)) && left == a.andTrace(b.andTrace(c))

  property("a fixed rejection error permits filter fusion and natural Option conversion") =
    import Result.Conversions.okOr
    values.forall: r =>
      maps.forall: p =>
        val opt = r.toOption
        opt.map(p).okOr(false) == opt.okOr(false).map(p) &&
        Result.fromOption(opt.map(p), false) == Result.fromOption(opt, false).map(p) &&
        maps.forall: q =>
          r.filterOrElse(p, false).filterOrElse(q, false) == r.filterOrElse(
            x => p(x) && q(x),
            false
          ) &&
          r.ensure(false)(p).ensure(false)(q) == r.ensure(false)(x => p(x) && q(x))

  property("associativity across three distinct error channels") = forAll:
    (a: Either[String, Int], f: Int => Either[Boolean, Long], g: Long => Either[Byte, String]) =>
      val r: Result[Int, String] = Result.from(a)
      def first(n: Int): Result[Long, Boolean] = Result.from(f(n))
      def second(n: Long): Result[String, Byte] = Result.from(g(n))
      val left = r.andThenUnion(first).andThenUnion(second)
      val right = r.andThenUnion(n => first(n).andThenUnion(second))
      val expected: Either[String | Boolean | Byte, String] = a.flatMap(f).flatMap(g)
      left.toEither == expected && right.toEither == expected

  property("zip accumulates like traverseList while and stops at the first error") =
    values.forall: a =>
      values.forall: b =>
        val pair = List(a, b)
        a.zip(b).map((x, y) => List(x, y)) == Result.traverseList(pair)(identity) &&
        a.toErrList.product(b.toErrList).map((x, y) => List(x, y)) == Result.traverseList(pair)(
          identity
        ) &&
        a.and(b).map((x, y) => List(x, y)) == Result.sequenceFailFast(pair)

  property("accumulating traverse preserves ordered errors across chunk boundaries") = forAll:
    (xs: List[Int], ys: List[Int]) =>
      def run(ns: List[Int]) =
        Result.traverse(ns)(n => if n < 0 then Result.errList(n) else Ok(n))
      val combined = (run(xs), run(ys)) match
        case (Ok(a), Ok(b))   => Ok(a ++ b)
        case (Err(a), Err(b)) => Err(a ++ b)
        case (Err(a), _)      => Err(a)
        case (_, Err(b))      => Err(b)
      run(xs ++ ys) == combined &&
      run(xs) == Result.traverseList(xs)(n => if n < 0 then Err(n) else Ok(n))

  property("collection operations agree with ordered partitions") = forAll: (xs: List[Int]) =>
    def classify(n: Int): Result[Int, Int] = if n < 0 then Err(n) else Ok(n + 1)
    def classifyList(n: Int): Result[Int, List[Int]] = if n < 0 then Err(List(n)) else Ok(n + 1)
    val errors = xs.filter(_ < 0)
    val successes = Ok(xs.map(_ + 1))
    val first = errors.headOption.fold[Result[List[Int], Int]](successes)(Err(_))
    val all = if errors.isEmpty then successes else Err(errors)
    Result.traverseFailFast(xs.iterator)(classify) == first &&
    Result.sequenceFailFast(xs.map(classify)) == first &&
    Result.traverse(xs.iterator)(classifyList) == all &&
    Result.sequence(xs.map(classifyList)) == all &&
    Result.traverseList(xs.iterator)(classify) == all

  property("lifted equivalence preserves branches and obeys the equivalence laws") =
    given Equiv[String] = Equiv.by(_.length)
    val rel = Result.equiv[String, Int]
    val samples: List[Result[String, Int]] = List(Ok("x"), Ok("y"), Ok("z"), Ok("ab"), Err(1), Err(2))
    def same(x: Result[String, Int], y: Result[String, Int]) = rel.equiv(x, y)
    same(Ok("x"), Ok("y")) && Ok("x") != Ok("y") && !same(Ok("x"), Err(1)) &&
    !same(Err(1), Err(2)) && !same(Ok("x"), Ok("ab")) && samples.forall: x =>
      same(x, x) && samples.forall: y =>
        same(x, y) == same(y, x) && samples.forall: z =>
          !same(x, y) || !same(y, z) || same(x, z)

  property("Semigroup built-in instances satisfy associativity") = forAll:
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
      val v1 = xs.toVector
      val v2 = ys.toVector
      val v3 = zs.toVector
      val q1: Seq[Int] = xs
      val q2: Seq[Int] = ys
      val q3: Seq[Int] = zs
      ((xs |+| ys) |+| zs) == (xs |+| (ys |+| zs)) &&
      ((v1 |+| v2) |+| v3) == (v1 |+| (v2 |+| v3)) &&
      ((q1 |+| q2) |+| q3) == (q1 |+| (q2 |+| q3)) &&
      ((s1 |+| s2) |+| s3) == (s1 |+| (s2 |+| s3)) &&
      ((a |+| b) |+| c) == (a |+| (b |+| c)) &&
      ((() |+| ()) |+| ()) == (() |+| (() |+| ())) &&
      Semigroup.instance[Int](_ + _).combine(1, 2) == 3

  property("Naturality of toOption, errOption, toSeq, toErrList and toEither") = forAll:
    (ref: Either[String, Int], f: Int => Long, g: String => Int) =>
      val r: Result[Int, String] = Result.fromEither(ref)
      r.map(f).toOption == r.toOption.map(f) &&
      r.mapErr(g).errOption == r.errOption.map(g) &&
      r.map(f).toSeq == r.toSeq.map(f) &&
      r.map(f).toErrList == r.toErrList.map(f) &&
      r.map(f).toEither == r.toEither.map(f) &&
      r.mapErr(g).toEither == r.toEither.left.map(g) &&
      r.swap.mapErr(f) == r.map(f).swap

  property("Coproduct universal property for fold, getOrElse, valueOr, merge and transform") = forAll:
    (ref: Either[String, Int], d: Int) =>
      val r: Result[Int, String] = Result.fromEither(ref)
      val same: Result[Int, Int] = r.mapErr(_.length)
      r.fold(Ok(_), Err(_)) == r &&
      r.getOrElse(d) == r.fold(identity, _ => d) &&
      r.valueOr(_.length) == r.fold(identity, _.length) &&
      same.merge == same.fold(identity, identity) &&
      r.transform(n => Ok(n + 1), s => Err(s.length)) == r.fold(n => Ok(n + 1), s => Err(s.length))

  property("Union variants agree with base ops in value while preserving union types") = forAll:
    (a: Result[Int, String], b: Result[Long, Boolean], p: Int => Boolean) =>
      val nested: Result[Result[Long, Boolean], String] = a.map(_ => b)
      val optNested: Result[Option[Int], String] = a.map(n => if p(n) then Some(n) else None)
      a.andThenUnion(_ => b) == a.andThen[Long, String | Boolean](_ => b) &&
      a.flatMapUnion(_ => b) == a.flatMap[Long, String | Boolean](_ => b) &&
      a.ensureUnion(false)(p) == a.ensure[String | Boolean](false)(p) &&
      a.ensureOrUnion(_ => false)(p) == a.ensureOr[String | Boolean](_ => false)(p) &&
      a.filterOrElseUnion(p, false) == a.filterOrElse[String | Boolean](p, false) &&
      nested.flattenUnion == nested.flatten[Long, String | Boolean] &&
      nested.joinOkUnion == nested.joinOk[Long, String | Boolean] &&
      optNested.flattenUnion(false) == optNested.flatten[Int, String | Boolean](false) &&
      a.andUnion(b) == a.and[Long, String | Boolean](b) &&
      a.zipUnion(b) == a.zip[Long, String | Boolean](b)

  property("Result.accumulate agrees with Applicative product and traverse") = forAll:
    (a: Result[Int, List[String]], b: Result[Int, List[String]], c: Result[Int, List[String]]) =>
      val viaProduct = a.product(b).product(c).map { case ((x, y), z) => x + y + z }
      val viaAccumulate: Result[Int, List[String]] = Result.accumulate:
        val x = a.acc
        val y = b.acc
        val z = c.acc
        x.ok + y.ok + z.ok
      viaAccumulate == viaProduct &&
      Result.accumulate[Int, List[String]] {
        val h = a.acc
        assert(h.toOption == a.toOption)
        h.ok
      } == a

  property("opt-in BoxedEquality agrees with boxed payload equality and hash lookup") =
    import Result.Conversions.BoxedEquality.{*, given}
    val payloads = List[Any](
      null,
      Double.NaN,
      Double.NaN,
      0.0,
      -0.0,
      1,
      1.0,
      1L,
      'a',
      97,
      16777216,
      16777216f,
      16777217,
      Ok(Double.NaN),
      Err(null)
    )
    val constructors = List[Any => Result[Any, Any]](x => Ok(x), x => Err(x))
    constructors.forall: make =>
      payloads.forall: a =>
        val x = make(a).boxedKey
        val keys = scala.collection.immutable.HashSet(x)
        payloads.forall: b =>
          val y = make(b).boxedKey
          val same = java.util.Objects.equals(a.asInstanceOf[AnyRef], b.asInstanceOf[AnyRef])
          (x == y) == same && x.equals(y) == same && keys.contains(y) == same &&
          (!same || x.hashCode == y.hashCode) && !x.equals(a) &&
          !Ok(a).boxedKey.equals(Err(b).boxedKey) &&
          (Ok(a): Result[Any, Any]).containsBoxed(b) == same &&
          boxedEquiv.equiv(make(a), make(b)) == same

  property("hash keys retain the constructor and nesting depth after widening") =
    val keys = scala.collection.immutable.HashSet[Any](
      "x",
      Ok("x"),
      Err("x"),
      Present("x"),
      Ok(Ok("x")),
      Err(Err("x")),
      Present(Present("x"))
    )
    keys.size == 7 && keys.contains(Ok(Ok("x"))) && keys.contains(Err(Err("x")))

  property("bifunctor identities, composition, bimap and interchange") = values.forall: r =>
    r.mapErr(identity) == r && r.bimap(identity, identity) == r && maps.forall: f =>
      maps.forall: g =>
        r.mapErr(f).mapErr(g) == r.mapErr(f.andThen(g)) &&
        r.map(f).mapErr(g) == r.mapErr(g).map(f) &&
        r.bimap(f, g) == r.map(f).mapErr(g)

  property("transform allows arbitrary output types") = forAll: (e: Either[String, Int]) =>
    val r: Result[Int, String] = Result.fromEither(e)
    val transformed: Result[Boolean, Long] = r.transform(n => Ok(n > 0), s => Err(s.length.toLong))
    transformed == r.fold(n => Ok(n > 0), s => Err(s.length.toLong))

  property("flatten, dual join and recovery associativity") = values.forall: r =>
    binds.forall: f =>
      val nested = r.map(f)
      nested.flatten == r.andThen(f) && nested.joinOk == r.andThen(f) &&
      r.mapErr(f).joinErr == r.handleErr(f) && binds.forall: g =>
        r.handleErr(f).handleErr(g) == r.handleErr(x => f(x).handleErr(g)) &&
        r.transform(f, g) == r.fold(f, g)

  property("Either round trip, withEither, projections and eliminators") = forAll:
    (ref: Either[String, Int], x: Int, p: Int => Boolean) =>
      val r: Result[Int, String] = Result.from(ref)
      var seen = List.empty[Int]
      r.foreach(v => seen = v :: seen)
      r.toEither == ref && Result.fromEither(ref) == r &&
      r.withEither(_.map(_ + 1)) == r.map(_ + 1) &&
      r.swap.toEither == ref.swap && r.swap.swap == r &&
      r.isOk == ref.isRight && r.isErr == ref.isLeft &&
      r.fold(_.toString, identity) == ref.fold(identity, _.toString) &&
      r.valueOr(_.length) == ref.fold(_.length, identity) &&
      r.foldLeft(10)(_ + _) == ref.fold(_ => 10, 10 + _) &&
      r.toOption == ref.toOption && r.errOption == ref.swap.toOption &&
      r.toSeq == ref.toSeq && seen == ref.toOption.toList &&
      r.getOrElse(x) == ref.getOrElse(x) &&
      r.exists(p) == ref.exists(p) && r.forall(p) == ref.forall(p) &&
      r.contains(x) == ref.contains(x) &&
      r.filterOrElse(p, "rejected").toEither == ref.filterOrElse(p, "rejected") &&
      r.ensureOr(n => s"bad:$n")(p).toEither == (ref match
        case Right(n) if !p(n) => Left(s"bad:$n")
        case other             => other
      )

  property("constructors, merge and alternatives") = forAll: (x: Int, y: Int, b: Boolean) =>
    val r = Result.cond(b, x, y)
    val alt = Ok(y).withErr[Int]
    val unit: Result[Unit, Unit] = Result.from(b)
    Ok(x).intoOk == x && Err(y).intoErr == y &&
    unit == (if b then Ok.unit else Err.unit) &&
    r == (if b then Result.ok(x) else Result.err(y)) &&
    r.merge == (if b then x else y) &&
    r.orElse(alt) == (if b then r else alt) &&
    r.or(alt) == r.orElse(alt)

  property("defaults run only on the selected branch") =
    var calls = 0
    def next(): Int =
      calls += 1
      calls
    val ok = Result.cond(true, next(), next())
    val err = Result.cond(false, next(), next())
    ok == Ok(1) && err == Err(2) && ok.getOrElse(next()) == 1 &&
    ok.orElse(Err(next())) == ok && !err.contains(next()) &&
    err.filterOrElse(_ => false, next()) == err &&
    ok.filterOrElse(_ => true, next()) == ok &&
    ok.map(Some(_)).flatten(next()) == ok &&
    err.map(Some(_)).flatten(next()) == err &&
    ok.map(_ => Option.empty[Int]).flatten(next()) == Err(3) &&
    err.getOrElse(next()) == 4 &&
    ok.filterOrElse(_ => false, next()) == Err(5) &&
    calls == 5

  private given [T, E] => (
      arbT: org.scalacheck.Arbitrary[T],
      arbE: org.scalacheck.Arbitrary[E]
  ) => org.scalacheck.Arbitrary[Result[T, E]] =
    org.scalacheck.Arbitrary(
      org.scalacheck.Gen.oneOf(
        arbT.arbitrary.map(Ok(_)),
        arbE.arbitrary.map(Err(_))
      )
    )
