package redef.data

import java.util.Objects
import redef.base.typeclass.Semigroup
import scala.annotation.{experimental, implicitNotFound, publicInBinary}
import scala.collection.{Factory, mutable}
import scala.collection.immutable.Seq
import scala.caps
import scala.util.boundary

/**
 * Error-accumulating result type: a sealed disjoint union of [[Result.Ok Ok]] (success of type `T`)
 * and [[Result.Err Err]] (error of type `E`).
 *
 * Because `Ok[+T] extends Result[T, Nothing]` and `Err[+E] extends Result[Nothing, E]`:
 * - All value operations are members (or companion extensions) on `Result` and require
 *   **no `import Result.*`**.
 * - Heterogeneous collections such as `List(rInt, rStr)` preserve `Result` as their
 *   least upper bound (`List[Result[Int | String, E]]`) instead of widening to `IterableOnce`.
 * - `Result[+T, +E]` extends `IterableOnce[T]` directly.
 *
 * ## Category-Theoretic Model
 *
 * For a fixed error type `E`, `Result[+T, +E]` is the coproduct `T + E` equipped with:
 * - **Bifunctor**: [[Result.map]], [[Result.mapErr]], [[Result.bimap]], [[Result.swap]]
 * - **Coproduct eliminator**: [[Result.fold]], [[Result.merge]], [[Result.transform]]
 * - **Applicative / ApplicativeError** (when `E` has a [[redef.base.typeclass.Semigroup]]):
 *   [[Result.ok]], [[Result.ap]], [[Result.product]], [[Result.combine]], [[Result.findOk]],
 *   [[Result.traverse]], [[Result.sequence]]
 * - **Dual Error Monad / SemigroupK**: [[Result.handleErr]], [[Result.joinErr]], [[Result.orElse]]
 * - **Foldable (0..1) / `IterableOnce[T]`**: `iterator`, `knownSize`, [[Result.exists]],
 *   [[Result.forall]], [[Result.contains]], [[Result.foldLeft]], [[Result.toOption]], [[Result.toSeq]]
 *
 * Because `Result` models **error accumulation** (like Haskell `Validation` and Cats `Validated`),
 * fail-fast monadic bind (`flatMap`) conflicts with the Applicative `product` / `ap` coherence law
 * and is marked `@experimental`.
 *
 * ## Direct Style: Fail-Fast vs Accumulating
 *
 * Two direct-style scopes are provided with **no extra imports** required:
 * - **Fail-fast** (`Result { a.ok + b.ok }`):
 *   short-circuits immediately on the first `Err` (matches `Either` / [[Result.andThen]]).
 * - **Error-accumulating** (`Result.accumulate { val x = a.acc; val y = b.acc; x.ok + y.ok }`):
 *   evaluates independent checks and combines all errors via [[redef.base.typeclass.Semigroup]].
 *
 * For sequential fail-fast chaining outside direct style, use [[Result.andThen]] or convert
 * to `scala.Either` via [[Result.toEither]] / [[Result.withEither]].
 *
 * ## Example
 *
 * ```scala
 * import redef.data.Result
 *
 * enum ParseError:
 *   case InvalidHeaderLength, UnsupportedVersion
 *
 * enum MajorVersion:
 *   case V1, V2
 *
 * def parseMajorVersion(header: List[Int]): Result[MajorVersion, ParseError] =
 *   header.headOption match
 *     case None    => Result.err(ParseError.InvalidHeaderLength)
 *     case Some(1) => Result.ok(MajorVersion.V1)
 *     case Some(2) => Result.ok(MajorVersion.V2)
 *     case _       => Result.err(ParseError.UnsupportedVersion)
 *
 * val version = parseMajorVersion(List(1, 2, 3, 4))
 * val summary = version.fold(
 *   v => s"working with version: $v",
 *   e => s"error parsing header: $e"
 * )
 * // summary == "working with version: V1"
 * ```
 *
 * ## Accumulating Multiple Errors
 *
 * ```scala
 * import redef.data.Result
 * import redef.base.typeclass.Semigroup.given
 *
 * val name: Result[String, List[String]] = Result.err(List("empty name"))
 * val age: Result[Int, List[String]]     = Result.err(List("negative age"))
 *
 * // Applicative style (no `import Result.*` needed):
 * val combined: Result[(String, Int), List[String]] = name.product(age)
 * // combined == Err(List("empty name", "negative age"))
 *
 * // Unboxed binary Applicative combine (no intermediate Tuple2 / Ok):
 * val formatted: Result[String, List[String]] = name.map2(age)((n, a) => s"$n:$a")
 * // formatted == Err(List("empty name", "negative age"))
 *
 * // Lifting bare errors explicitly via `toErr(factory)` or `.accErr` in direct style:
 * val bareName: Result[String, String] = Result.err("empty name")
 * val bareAge: Result[Int, String]     = Result.err("negative age")
 * val viaToErr: Result[(String, Int), Vector[String]] =
 *   bareName.toErr(Vector).product(bareAge.toErr(Vector))
 * val summary: Result[String, Vector[String]] = Result.accumulate:
 *   val n = bareName.accErr
 *   val a = bareAge.accErr
 *   s"${n.ok}:${a.ok}"
 * // summary == Err(Vector("empty name", "negative age"))
 * ```
 */
enum Result[+T, +E] extends IterableOnce[T]:
  self =>

  /**
   * Represents a successful [[Result]] carrying a value of type `T`.
   *
   * - satisfies Cat law: Coproduct left injection (`inl`), Foldable (0..1)
   */
  case Ok[+T](value: T) extends Result[T, Nothing]

  /**
   * Represents a failed [[Result]] carrying an error of type `E`.
   *
   * - satisfies Cat law: Coproduct right injection (`inr`), Foldable (0..1)
   */
  case Err[+E](err: E) extends Result[Nothing, E]

  /**
   * Returns a single-element iterator on `Ok`, or an empty iterator on `Err`.
   *
   * - satisfies Cat law: Foldable (0..1)
   */
  def iterator: Iterator[T] = self match
    case Ok(value) => Iterator.single(value)
    case Err(_)    => Iterator.empty

  /**
   * Returns `1` for `Ok` and `0` for `Err`.
   *
   * - satisfies Cat law: Foldable (0..1)
   */
  override def knownSize: Int = self match
    case Ok(_)  => 1
    case Err(_) => 0

  /** Returns `true` if this `Result` is `Ok`, `false` otherwise. */
  inline def isOk: Boolean = self.isInstanceOf[Ok[?]]

  /** Returns `true` if this `Result` is `Err`, `false` otherwise. */
  inline def isErr: Boolean = self.isInstanceOf[Err[?]]

  /**
   * Returns `true` if this is `Ok(t)` and `p(t)` holds, `false` otherwise.
   *
   * - satisfies Cat law: Foldable (0..1)
   */
  inline def exists(inline p: T => Boolean): Boolean = self match
    case o: Ok[T] => p(o.value)
    case _        => false

  /**
   * Returns `true` if this is `Err`, or if this is `Ok(t)` and `p(t)` holds.
   *
   * - satisfies Cat law: Foldable (0..1)
   */
  inline def forall(inline p: T => Boolean): Boolean = self match
    case o: Ok[T] => p(o.value)
    case _        => true

  /**
   * Returns `true` if this is `Ok(t)` and `t == x` under standard Scala equality.
   *
   * For boxed payload equality (e.g. reflexive `NaN`, distinct `-0.0`/`+0.0`), import
   * [[Result.Conversions.BoxedEquality]] or use [[Result.equiv]].
   *
   * - satisfies Cat law: Foldable (0..1)
   */
  inline def contains[U >: T](inline x: U): Boolean = self match
    case o: Ok[T] => o.value == x
    case _        => false

  /**
   * Left-associative fold over the `Ok` value (`f(init, t)` on `Ok(t)`, `init` on `Err`).
   *
   * - satisfies Cat law: Foldable (0..1)
   */
  inline def foldLeft[B](init: B)(inline f: (B, T) => B): B = self match
    case o: Ok[T] => f(init, o.value)
    case _        => init

  /**
   * Applies `f` to the `Ok` value for its side effect, or does nothing on `Err`.
   */
  inline def foreach[U](inline f: T => U): Unit = self match
    case o: Ok[T] => f(o.value); ()
    case _        => ()

  /**
   * Evaluates `f` for side effects on `Ok` and returns `this` unchanged.
   *
   * Marked `@experimental`: impure observation breaks equational reasoning under
   * side-effecting `f`.
   */
  @experimental
  inline def tap[U](inline f: T => U): Result[T, E] =
    val r = self
    r match
      case o: Ok[T] => f(o.value)
      case _        => ()
    r

  /**
   * Evaluates `f` for side effects on `Err` and returns `this` unchanged.
   *
   * Marked `@experimental`: impure observation breaks equational reasoning under
   * side-effecting `f`.
   */
  @experimental
  inline def tapErr[U](inline f: E => U): Result[T, E] =
    val r = self
    r match
      case e: Err[E] => f(e.err)
      case _         => ()
    r

  /**
   * Transforms the `Ok` value with `f`, leaving `Err` unchanged.
   *
   * - satisfies Cat law: Functor / Bifunctor (first argument)
   * - Identity: `r.map(identity) == r`
   * - Composition: `r.map(f).map(g) == r.map(f.andThen(g))`
   * - Bifunctor interchange: `r.map(f).mapErr(g) == r.mapErr(g).map(f)`
   */
  inline def map[U](inline f: T => U): Result[U, E] = self match
    case o: Ok[T] => new Ok(f(o.value))
    case e        => e.asInstanceOf[Result[U, E]]

  /**
   * Transforms the `Err` value with `rf`, leaving `Ok` unchanged.
   *
   * - satisfies Cat law: Bifunctor (second argument)
   * - Identity: `r.mapErr(identity) == r`
   * - Composition: `r.mapErr(f).mapErr(g) == r.mapErr(f.andThen(g))`
   * - Bifunctor interchange: `r.map(f).mapErr(g) == r.mapErr(g).map(f)`
   */
  inline def mapErr[F](inline rf: E => F): Result[T, F] = self match
    case e: Err[E] => new Err(rf(e.err))
    case o         => o.asInstanceOf[Result[T, F]]

  /**
   * Transforms both branches: applies `fok` to `Ok` or `ferr` to `Err`.
   *
   * - satisfies Cat law: Bifunctor
   * - Identity: `r.bimap(identity, identity) == r`
   * - Composition: `r.bimap(f1, g1).bimap(f2, g2) == r.bimap(f1.andThen(f2), g1.andThen(g2))`
   * - Coherence: `r.bimap(f, g) == r.map(f).mapErr(g)`
   */
  inline def bimap[U, F](inline fok: T => U, inline ferr: E => F): Result[U, F] =
    self match
      case o: Ok[T] => new Ok(fok(o.value))
      case e        => new Err(ferr(e.asInstanceOf[Err[E]].err))

  /**
   * Lifts an `Err(e)` into a singleton collection built by `factory` while keeping `Ok`
   * unchanged. Mirrors Scala's `IterableOnce.to(factory)` (e.g. `r.toErr(List)`,
   * `r.toErr(Vector)`, `r.toErr(Seq)`, `r.toErr(Set)`, `r.toErr(ArraySeq)`, `r.toErr(Map)`).
   *
   * - satisfies Cat law: Natural transformation (`Result[_, E] ~> Result[_, C]`)
   * - `r.map(f).toErr(factory) == r.toErr(factory).map(f)`
   */
  inline def toErr[C](factory: Factory[E, C]): Result[T, C] = self match
    case e: Err[E] =>
      val b = factory.newBuilder
      b += e.err
      new Err(b.result())
    case o => o.asInstanceOf[Result[T, C]]

  /**
   * Applies a wrapped function `ff` to this `Result`, accumulating errors via
   * [[redef.base.typeclass.Semigroup]] when both sides are `Err`.
   *
   * - satisfies Cat law: Applicative `ap`
   * - Identity: `r.ap(Ok(identity)) == r`
   * - Homomorphism: `Ok(x).ap(Ok(f)) == Ok(f(x))`
   * - Interchange: `Ok(x).ap(ff) == ff.ap(Ok(f => f(x)))`
   * - Composition: `r.ap(u.ap(v.map(f => g => x => f(g(x))))) == r.ap(u).ap(v)`
   */
  inline def ap[U, F >: E](ff: Result[T => U, F])(using F: Semigroup[F]): Result[U, F] =
    self match
      case o1: Ok[T] =>
        ff match
          case o2: Ok[T => U] => new Ok(o2.value(o1.value))
          case e2             => e2.asInstanceOf[Result[U, F]]
      case e1 =>
        ff match
          case e2: Err[F] => new Err(F.combine(e2.err, e1.asInstanceOf[Err[E]].err))
          case _          => e1.asInstanceOf[Result[U, F]]

  /**
   * Pairs two independent `Result`s, accumulating both errors via
   * [[redef.base.typeclass.Semigroup]] in left-to-right order when both fail.
   *
   * - satisfies Cat law: Semigroupal / Applicative `product`
   * - Associativity (up to tuple reassociation):
   *   `a.product(b).product(c).map { case ((x, y), z) => (x, (y, z)) } == a.product(b.product(c))`
   * - Coherence with `ap`: `a.product(b) == b.ap(a.map(t => u => (t, u)))`
   */
  def product[U, F >: E](other: Result[U, F])(using F: Semigroup[F]): Result[(T, U), F] =
    self match
      case o1: Ok[T] =>
        other match
          case o2: Ok[U] => new Ok((o1.value, o2.value))
          case e2        => e2.asInstanceOf[Result[(T, U), F]]
      case e1 =>
        other match
          case e2: Err[F] => new Err(F.combine(e1.asInstanceOf[Err[E]].err, e2.err))
          case _          => e1.asInstanceOf[Result[(T, U), F]]

  /**
   * Combines two independent `Result`s with `f`, accumulating both errors via
   * [[redef.base.typeclass.Semigroup]] in left-to-right order when both fail.
   *
   * Inlined at the call site to avoid allocating an intermediate `Tuple2` and `Ok` compared
   * to `a.product(b).map(f)` and to eliminate `Function2` closure overhead.
   *
   * - satisfies Cat law: Applicative `map2` (`a.map2(b)(f) == a.product(b).map(f)`)
   */
  inline def map2[U, V, F >: E](other: Result[U, F])(inline f: (T, U) => V)(using
      F: Semigroup[F]
  ): Result[V, F] =
    self match
      case o1: Ok[T] =>
        other match
          case o2: Ok[U] => new Ok(f(o1.value, o2.value))
          case e2        => e2.asInstanceOf[Result[V, F]]
      case e1 =>
        other match
          case e2: Err[F] => new Err(F.combine(e1.asInstanceOf[Err[E]].err, e2.err))
          case _          => e1.asInstanceOf[Result[V, F]]

  /**
   * Combines two `Result`s using [[redef.base.typeclass.Semigroup]] on both the
   * success and error channels.
   *
   * - satisfies Cat law: Semigroup
   * - Associativity: `a.combine(b).combine(c) == a.combine(b.combine(c))`
   */
  inline def combine[U >: T, F >: E](other: Result[U, F])(using
      U: Semigroup[U],
      F: Semigroup[F]
  ): Result[U, F] =
    self match
      case o1: Ok[T] =>
        other match
          case o2: Ok[U] => new Ok(U.combine(o1.value, o2.value))
          case e2        => e2.asInstanceOf[Result[U, F]]
      case e1 =>
        other match
          case e2: Err[F] => new Err(F.combine(e1.asInstanceOf[Err[E]].err, e2.err))
          case _          => e1.asInstanceOf[Result[U, F]]

  /**
   * Returns this `Result` if `Ok`, otherwise returns `other` if `Ok`, or combines both
   * errors via [[redef.base.typeclass.Semigroup]].
   *
   * Analogous to Cats `Validated.findValid`.
   *
   * - satisfies Cat law: SemigroupK (`combineK`)
   * - Associativity: `a.findOk(b).findOk(c) == a.findOk(b.findOk(c))`
   */
  inline def findOk[U >: T, F >: E](inline other: Result[U, F])(using
      F: Semigroup[F]
  ): Result[U, F] =
    self match
      case o: Ok[T] => o
      case e1 =>
        other match
          case o: Ok[U] => o
          case e2       => new Err(F.combine(e1.asInstanceOf[Err[E]].err, e2.asInstanceOf[Err[F]].err))

  /**
   * Sequentially chains a dependent step on `Ok`, keeping an existing `Err` without
   * calling `f`. Widens the error channel to a common supertype `F >: E`.
   *
   * Analogous to Cats `Validated.andThen`. Intentionally named `andThen` rather than
   * `flatMap` because fail-fast chaining does not satisfy Monad–Applicative coherence
   * with the error-accumulating [[product]] / [[ap]]. Use [[andThenUnion]] to infer an
   * exact union `E | F` without an expected type.
   */
  inline def andThen[U, F >: E](inline f: T => Result[U, F]): Result[U, F] =
    self match
      case o: Ok[T] => f(o.value)
      case e        => e.asInstanceOf[Result[U, F]]

  /**
   * Like [[andThen]], but returns an exact union error type `E | F` without widening
   * to a common supertype.
   */
  inline def andThenUnion[U, F](inline f: T => Result[U, F]): Result[U, E | F] =
    self match
      case o: Ok[T] => f(o.value)
      case e        => e.asInstanceOf[Result[U, E | F]]

  /**
   * Monadic bind alias for [[andThen]]. Widens the error channel to `F >: E`.
   *
   * Marked `@experimental`: `Result` is an error-accumulating Applicative (like Cats
   * `Validated` and Haskell `Validation`), so a fail-fast `flatMap` violates
   * Monad–Applicative coherence (`ap` != derived from `flatMap`). Prefer [[andThen]],
   * [[toEither]] / [[withEither]], or direct style (`Result { ... }`).
   */
  @experimental
  def flatMap[U, F >: E](f: T => Result[U, F]): Result[U, F] = andThen(f)

  /**
   * Like [[flatMap]], but returns an exact union error type `E | F`.
   *
   * Marked `@experimental`: fail-fast bind conflicts with the accumulating Applicative.
   */
  @experimental
  def flatMapUnion[U, F](f: T => Result[U, F]): Result[U, E | F] = andThenUnion(f)

  /**
   * Rejects an `Ok` value when predicate `p` returns `false`, evaluating `onErr` lazily.
   * Widens the error channel to `F >: E`; use [[ensureUnion]] for an exact `E | F` union.
   *
   * Analogous to Cats `Validated.ensure`.
   *
   * - satisfies Cat law: Filter fusion (for a fixed pure `onErr`)
   * - `r.ensure(e)(p).ensure(e)(q) == r.ensure(e)(x => p(x) && q(x))`
   */
  inline def ensure[F >: E](inline onErr: F)(inline p: T => Boolean): Result[T, F] =
    self match
      case o: Ok[T] if !p(o.value) => new Err(onErr)
      case other                   => other

  /**
   * Like [[ensure]], but returns an exact union error type `E | F`.
   *
   * - satisfies Cat law: Filter fusion (for a fixed pure `onErr`)
   */
  inline def ensureUnion[F](inline onErr: F)(inline p: T => Boolean): Result[T, E | F] =
    self match
      case o: Ok[T] if !p(o.value) => new Err(onErr)
      case other                   => other

  /**
   * Rejects an `Ok` value when predicate `p` returns `false`, computing the error from
   * the rejected value. Widens the error channel to `F >: E`; use [[ensureOrUnion]] for
   * an exact `E | F` union.
   *
   * Analogous to Cats `Validated.ensureOr`.
   */
  inline def ensureOr[F >: E](inline onErr: T => F)(inline p: T => Boolean): Result[T, F] =
    self match
      case o: Ok[T] if !p(o.value) => new Err(onErr(o.value))
      case other                   => other

  /**
   * Like [[ensureOr]], but returns an exact union error type `E | F`.
   */
  inline def ensureOrUnion[F](inline onErr: T => F)(inline p: T => Boolean): Result[T, E | F] =
    self match
      case o: Ok[T] if !p(o.value) => new Err(onErr(o.value))
      case other                   => other

  /**
   * Evaluates `default` only when predicate `p` rejects an `Ok` value.
   * Widens the error channel to `F >: E`; use [[filterOrElseUnion]] for an exact `E | F` union.
   *
   * - satisfies Cat law: Filter fusion (for a fixed pure `default`)
   * - `r.filterOrElse(p, e).filterOrElse(q, e) == r.filterOrElse(x => p(x) && q(x), e)`
   */
  inline def filterOrElse[F >: E](inline p: T => Boolean, inline default: F): Result[T, F] =
    ensure(default)(p)

  /**
   * Like [[filterOrElse]], but returns an exact union error type `E | F`.
   *
   * - satisfies Cat law: Filter fusion (for a fixed pure `default`)
   */
  inline def filterOrElseUnion[F](inline p: T => Boolean, inline default: F): Result[T, E | F] =
    ensureUnion(default)(p)

  /**
   * Flattens `Result[Result[U, F], E]` into `Result[U, F]` (`F >: E`).
   *
   * Marked `@experimental`: monadic `join` pairs with fail-fast `flatMap` rather than
   * the error-accumulating Applicative.
   */
  @experimental
  inline def flatten[U, F >: E](using
      @implicitNotFound("${T} is not a Result[${U}, ${F}]")
      ev: T <:< Result[U, F]
  ): Result[U, F] = andThen(ev)

  /**
   * Flattens `Result[Result[U, F], E]` into `Result[U, E | F]`.
   *
   * Marked `@experimental`: monadic `join` pairs with fail-fast `flatMap`.
   */
  @experimental
  inline def flattenUnion[U, F](using
      @implicitNotFound("${T} is not a Result[${U}, ${F}]")
      ev: T <:< Result[U, F]
  ): Result[U, E | F] = andThenUnion(ev)

  /**
   * Flattens `Result[Option[U], E]` into `Result[U, F]` (`F >: E`) using a lazy error for `None`.
   *
   * Marked `@experimental`: sequential flattening pairs with fail-fast bind.
   */
  @experimental
  inline def flatten[U, F >: E](inline defaultErr: F)(using
      @implicitNotFound("${T} is not an Option[${U}]")
      ev: T <:< Option[U]
  ): Result[U, F] = self match
    case o: Ok[T] =>
      ev(o.value) match
        case Some(u) => new Ok(u)
        case None    => new Err(defaultErr)
    case e => e.asInstanceOf[Result[U, F]]

  /**
   * Flattens `Result[Option[U], E]` into `Result[U, E | F]` using a lazy error for `None`.
   *
   * Marked `@experimental`: sequential flattening pairs with fail-fast bind.
   */
  @experimental
  inline def flattenUnion[U, F](inline defaultErr: F)(using
      @implicitNotFound("${T} is not an Option[${U}]")
      ev: T <:< Option[U]
  ): Result[U, E | F] = self match
    case o: Ok[T] =>
      ev(o.value) match
        case Some(u) => new Ok(u)
        case None    => new Err(defaultErr)
    case e => e.asInstanceOf[Result[U, E | F]]

  /**
   * Applies `fok` if this is `Ok` or `ferr` if this is `Err`, returning the resulting `Result`.
   *
   * - satisfies Cat law: Coproduct eliminator (`transform(fok, ferr) == fold(fok, ferr)`)
   */
  inline def transform[U, F](
      inline fok: T => Result[U, F],
      inline ferr: E => Result[U, F]
  ): Result[U, F] = self match
    case o: Ok[T] => fok(o.value)
    case e        => ferr(e.asInstanceOf[Err[E]].err)

  /**
   * Inverts `Ok` and `Err`.
   *
   * - satisfies Cat law: Coproduct symmetry (involution)
   * - `r.swap.swap == r`
   * - `r.map(f).swap == r.swap.mapErr(f)`
   */
  inline def swap: Result[E, T] = self match
    case o: Ok[T] => new Err(o.value)
    case e        => new Ok(e.asInstanceOf[Err[E]].err)

  /**
   * Applies `rf` to an `Err` value and returns its result, keeping an existing `Ok`.
   *
   * - satisfies Cat law: ApplicativeError `handleErrorWith` / Dual Error Monad bind
   * - Left identity: `Err(e).handleErr(f) == f(e)`
   * - Right identity: `r.handleErr(Err(_)) == r`
   * - Associativity: `r.handleErr(f).handleErr(g) == r.handleErr(e => f(e).handleErr(g))`
   */
  inline def handleErr[U >: T, F](inline rf: E => Result[U, F]): Result[U, F] =
    self match
      case e: Err[E] => rf(e.err)
      case o         => o.asInstanceOf[Result[U, F]]

  /**
   * Flattens a nested `Ok` result (`joinOk` is analogous to `Either.joinRight`),
   * widening the error channel to `F >: E`.
   *
   * Marked `@experimental`: pairs with fail-fast `flatMap` / `flatten`.
   */
  @experimental
  inline def joinOk[U, F >: E](using
      @implicitNotFound("${T} is not a Result[${U}, ${F}]")
      ev: T <:< Result[U, F]
  ): Result[U, F] = andThen(ev)

  /**
   * Like [[joinOk]], but returns an exact union error type `E | F`.
   *
   * Marked `@experimental`: pairs with fail-fast `flatMap` / `flatten`.
   */
  @experimental
  inline def joinOkUnion[U, F](using
      @implicitNotFound("${T} is not a Result[${U}, ${F}]")
      ev: T <:< Result[U, F]
  ): Result[U, E | F] = andThenUnion(ev)

  /**
   * Flattens a nested `Err` result (`joinErr` is analogous to `Either.joinLeft`).
   *
   * - satisfies Cat law: Dual Error Monad `join` (`r.mapErr(f).joinErr == r.handleErr(f)`)
   */
  inline def joinErr[U >: T, F](using
      @implicitNotFound("${E} is not a Result[${U}, ${F}]")
      ev: E <:< Result[U, F]
  ): Result[U, F] = handleErr(ev)

  /**
   * Returns this `Result` if `Ok`, or evaluates and returns `default` if `Err`.
   *
   * - satisfies Cat law: Associative fallback (SemigroupK discarding left error)
   * - Associativity: `a.orElse(b).orElse(c) == a.orElse(b.orElse(c))`
   */
  inline def orElse[U >: T, F](inline default: Result[U, F]): Result[U, F] =
    self match
      case o: Ok[T] => o
      case _        => default

  /**
   * Redundant fallback with widened error bound `F >: E`. Prefer [[orElse]].
   */
  @experimental
  inline def or[U >: T, F >: E](inline default: Result[U, F]): Result[U, F] =
    self match
      case o: Ok[T] => o
      case _        => default

  /**
   * Fail-fast pair: stops at the first error without evaluating `other` on `Err`.
   * Widens the error channel to `F >: E`; use [[andUnion]] for an exact `E | F` union.
   *
   * Marked `@experimental` because fail-fast pairing conflicts with the accumulating
   * Applicative [[product]].
   */
  @experimental
  def and[U, F >: E](other: => Result[U, F]): Result[(T, U), F] =
    self match
      case o1: Ok[T] =>
        other match
          case o2: Ok[U] => new Ok((o1.value, o2.value))
          case e2        => e2.asInstanceOf[Result[(T, U), F]]
      case e1 => e1.asInstanceOf[Result[(T, U), F]]

  /**
   * Like [[and]], but returns an exact union error type `E | F`.
   *
   * Marked `@experimental` because fail-fast pairing conflicts with the accumulating
   * Applicative [[product]].
   */
  @experimental
  def andUnion[U, F](other: => Result[U, F]): Result[(T, U), E | F] =
    self match
      case o1: Ok[T] =>
        other match
          case o2: Ok[U] => new Ok((o1.value, o2.value))
          case e2        => e2.asInstanceOf[Result[(T, U), E | F]]
      case e1 => e1.asInstanceOf[Result[(T, U), E | F]]

  /**
   * Fail-fast pair that records which side failed as `Left(e)` or `Right(f)`.
   *
   * - satisfies Cat law: Associative traced fail-fast product (up to tuple & `Either` reassociation)
   *
   * Marked `@experimental` because fail-fast pairing conflicts with the accumulating
   * Applicative [[product]].
   */
  @experimental
  def andTrace[U, F](other: => Result[U, F]): Result[(T, U), Either[E, F]] =
    self match
      case e: Err[E] => new Err(Left(e.err))
      case o1 =>
        other match
          case e: Err[F] => new Err(Right(e.err))
          case o2        => new Ok((o1.asInstanceOf[Ok[T]].value, o2.asInstanceOf[Ok[U]].value))

  /**
   * Collects both errors in input order into `List[F]` (`F >: E`).
   *
   * Marked `@experimental`: repeated calls nest lists (`List(List(a, b), c)` vs
   * `List(a, List(b, c))`), so this is not an associative Applicative product.
   * Use [[product]], [[map2]], or [[Result.accumulate]] with a [[redef.base.typeclass.Semigroup]]
   * instead.
   */
  @experimental
  def zip[U, F >: E](other: Result[U, F]): Result[(T, U), List[F]] =
    self match
      case o1: Ok[T] =>
        other match
          case o2: Ok[U] => new Ok((o1.value, o2.value))
          case e2        => new Err(e2.asInstanceOf[Err[F]].err :: Nil)
      case e1 =>
        val err1 = e1.asInstanceOf[Err[E]].err
        other match
          case e2: Err[F] => new Err(err1 :: e2.err :: Nil)
          case _          => new Err(err1 :: Nil)

  /**
   * Like [[zip]], but returns an exact union error list `List[E | F]`.
   *
   * Marked `@experimental`: repeated calls nest lists and do not form an associative
   * Applicative product.
   */
  @experimental
  def zipUnion[U, F](other: Result[U, F]): Result[(T, U), List[E | F]] =
    self match
      case o1: Ok[T] =>
        other match
          case o2: Ok[U] => new Ok((o1.value, o2.value))
          case e2        => new Err(e2.asInstanceOf[Err[F]].err :: Nil)
      case e1 =>
        val err1: E | F = e1.asInstanceOf[Err[E]].err
        other match
          case e2: Err[F] => new Err(err1 :: e2.err :: Nil)
          case _          => new Err(err1 :: Nil)

  /**
   * Non-associative error-accumulating tuple cons requiring a `List[F]` tail.
   *
   * Marked `@experimental`: prefer [[product]] with a [[redef.base.typeclass.Semigroup]].
   */
  @experimental
  infix def cons[Ts <: Tuple, F >: E](
      tail: Result[Ts, List[F]]
  ): Result[T *: Ts, List[F]] =
    self match
      case o1: Ok[T] =>
        tail match
          case o2: Ok[Ts] => new Ok(o1.value *: o2.value)
          case e2         => e2.asInstanceOf[Result[T *: Ts, List[F]]]
      case e1 =>
        val err1 = e1.asInstanceOf[Err[E]].err
        tail match
          case e2: Err[List[F]] => new Err(err1 :: e2.err)
          case _                => new Err(err1 :: Nil)

  /**
   * Returns the `Ok` value or evaluates `default` on `Err`.
   *
   * Inlined at the call site to avoid `Function0` allocation and primitive return boxing.
   *
   * - satisfies Cat law: Coproduct eliminator (`getOrElse(d) == fold(identity, _ => d)`)
   */
  inline def getOrElse[U >: T](inline default: U): U = self match
    case o: Ok[T] => o.value
    case _        => default

  /**
   * Returns the `Ok` value, or computes a fallback from the `Err` value.
   *
   * Analogous to Cats `Validated.valueOr`.
   *
   * - satisfies Cat law: Coproduct eliminator (`valueOr(f) == fold(identity, f)`)
   */
  inline def valueOr[U >: T](inline f: E => U): U = self match
    case o: Ok[T] => o.value
    case e        => f(e.asInstanceOf[Err[E]].err)

  /**
   * Eliminates `Result[T, E]` by applying `fok` to `Ok` or `ferr` to `Err`.
   *
   * Inlined at the call site to avoid `Function1` dispatch and primitive return boxing.
   *
   * - satisfies Cat law: Coproduct eliminator (universal property of `T + E`)
   * - `Ok(t).fold(fok, ferr) == fok(t)`
   * - `Err(e).fold(fok, ferr) == ferr(e)`
   * - `r.fold(Ok(_), Err(_)) == r`
   */
  inline def fold[O](inline fok: T => O, inline ferr: E => O): O = self match
    case o: Ok[T] => fok(o.value)
    case e        => ferr(e.asInstanceOf[Err[E]].err)

  /**
   * Unwraps `Ok`, or returns `null` on `Err`.
   *
   * Marked `@experimental`: conflates `Ok(null)` with `Err(_)`, so it does not preserve
   * coproduct injections.
   */
  @experimental
  inline def orNull: T | Null = getOrElse(null)

  /** Converts this `Result` to `V` via a [[FromResult]] instance. */
  inline def to[V](using fromResult: FromResult[T, E, V]): V = fromResult(self)

  /**
   * Projects `Ok(t)` to `Some(t)` and `Err(_)` to `None`.
   *
   * - satisfies Cat law: Natural transformation (`Result[_, E] ~> Option`)
   * - `r.map(f).toOption == r.toOption.map(f)`
   */
  inline def toOption: Option[T] = self match
    case o: Ok[T] => Some(o.value)
    case _        => None

  /**
   * Projects `Err(e)` to `Some(e)` and `Ok(_)` to `None`.
   *
   * - satisfies Cat law: Natural transformation (`Result[T, _] ~> Option`)
   * - `r.mapErr(f).errOption == r.errOption.map(f)`
   */
  inline def errOption: Option[E] = self match
    case e: Err[E] => Some(e.err)
    case _         => None

  /**
   * Converts `Result[T, E]` to `scala.Either[E, T]` for fail-fast monadic workflows.
   *
   * - satisfies Cat law: Natural isomorphism with `Either[E, T]`
   * - `Result.fromEither(r.toEither) == r`
   * - `r.map(f).toEither == r.toEither.map(f)`
   * - `r.mapErr(g).toEither == r.toEither.left.map(g)`
   */
  inline def toEither: Either[E, T] = self match
    case o: Ok[T] => Right(o.value)
    case e        => Left(e.asInstanceOf[Err[E]].err)

  /**
   * Converts to `Either[E, T]`, applies a fail-fast computation `f`, and converts back to `Result`.
   *
   * Analogous to Cats `Validated.withEither`.
   *
   * ```scala
   * import redef.data.Result
   *
   * val r: Result[Int, String] = Result.ok(10)
   * val next: Result[Int, String] = r.withEither: e =>
   *   for
   *     x <- e
   *     y <- Right(x + 5)
   *   yield y
   * // next == Ok(15)
   * ```
   */
  inline def withEither[U, F](inline f: Either[E, T] => Either[F, U]): Result[U, F] =
    Result.fromEither(f(toEither))

  /**
   * Projects `Ok(t)` to `Seq(t)` and `Err(_)` to `Seq.empty`.
   *
   * - satisfies Cat law: Natural transformation (`Result[_, E] ~> Seq`)
   * - `r.map(f).toSeq == r.toSeq.map(f)`
   */
  inline def toSeq: Seq[T] = self match
    case o: Ok[T] => Seq(o.value)
    case _        => Seq.empty





object Result:

  object Ok:
    /** Shared `Ok(())` value for unit-returning results. */
    final val unit: Result[Unit, Nothing] = Result.Ok(())

  object Err:
    /** Shared `Err(())` value for unit-error results. */
    final val unit: Result[Nothing, Unit] = Result.Err(())

  extension [T](ok: Ok[T])
    /** Unwraps the contained `Ok` value. */
    inline def intoOk: T = ok.value

    /** Widens this `Ok[T]` to `Result[T, E]`. */
    inline def withErr[E]: Result[T, E] = ok

  extension [E](err: Err[E])
    /** Unwraps the contained `Err` value. */
    inline def intoErr: E = err.err

    /** Widens this `Err[E]` to `Result[T, E]`. */
    inline def withOk[T]: Result[T, E] = err

  /**
   * Lifts a value into `Ok`.
   *
   * - satisfies Cat law: Applicative `pure`
   */
  inline def ok[T, E](value: T): Result[T, E] = new Ok(value)

  /**
   * Lifts an error into `Err`.
   *
   * - satisfies Cat law: ApplicativeError `raiseError`
   */
  inline def err[T, E](err: E): Result[T, E] = new Err(err)

  /**
   * Combines two independent `Result`s with `f`, accumulating both errors via
   * [[redef.base.typeclass.Semigroup]] in left-to-right order without allocating an
   * intermediate `Tuple2` or `Ok`.
   *
   * - satisfies Cat law: Applicative `map2` (`Result.map2(a, b)(f) == a.product(b).map(f)`)
   */
  inline def map2[A, B, R, E](a: Result[A, E], b: Result[B, E])(inline f: (A, B) => R)(using
      E: Semigroup[E]
  ): Result[R, E] =
    a.map2(b)(f)

  /**
   * Constructs a `Result` from a boolean condition, evaluating only the selected branch.
   *
   * ```scala
   * import redef.data.Result
   *
   * Result.cond(true, 1, "bad")  // Ok(1)
   * Result.cond(false, 1, "bad") // Err("bad")
   * ```
   */
  inline def cond[T, E](
      test: Boolean,
      inline ok: T,
      inline err: E
  ): Result[T, E] = if test then new Ok(ok) else new Err(err)

  /**
   * Converts a value of type `V` into `Result[T, E]` using a [[ToResult]] instance.
   *
   * - satisfies Cat law: Natural transformation (for lawful [[ToResult]] instances such as `Either`)
   */
  inline def from[T, E, V](v: V)(using toResult: ToResult[T, E, V]): Result[T, E] =
    toResult(v)

  /**
   * Converts a standard `Either[E, T]` into `Result[T, E]`.
   *
   * - satisfies Cat law: Natural isomorphism with `Either[E, T]`
   * - `Result.fromEither(r.toEither) == r`
   * - `Result.fromEither(e).toEither == e`
   */
  inline def fromEither[T, E](either: Either[E, T]): Result[T, E] = either match
    case Right(t) => new Ok(t)
    case Left(e)  => new Err(e)

  /**
   * Converts an `Option[T]` into `Result[T, E]`, evaluating `ifNone` only when `None`.
   *
   * - satisfies Cat law: Natural transformation (for a fixed pure `ifNone`)
   * - `Result.fromOption(opt.map(f), e) == Result.fromOption(opt, e).map(f)`
   */
  inline def fromOption[T, E](option: Option[T], inline ifNone: E): Result[T, E] = option match
    case Some(t) => new Ok(t)
    case None    => new Err(ifNone)

  /**
   * Stateless syntax witness passed implicitly into [[Result.apply]] and [[Result.task]].
   *
   * Because `.ok`, `.bind`, and `.check` are member extensions on `EvalOps`, callers can
   * write `Result { a.ok + b.ok }` with **no extra imports**, while keeping the raw
   * `boundary.Label[Result[T, E]]` directly in scope so `@tailrec` via `Result.break`
   * works with zero wrapper allocation and full capture-checking protection.
   */
  final class EvalOps private[Result] () extends caps.Pure:
    extension [A, E](inline result: Result[A, E])
      /** Unwraps `Ok(value)` or exits the enclosing `Result` scope on `Err` (fail-fast). */
      inline def ok(using label: boundary.Label[Err[E]]): A = result match
        case o: Ok[A]  => o.value
        case e: Err[E] => boundary.break(e)

      /** Alias for [[ok]] in fail-fast direct-style scopes. */
      inline def bind(using label: boundary.Label[Err[E]]): A = result.ok

    extension [E](inline result: Result[Unit, E])
      /** Continues on `Ok(())` or exits the enclosing `Result.task` scope on `Err` (fail-fast). */
      inline def check(using label: boundary.Label[Err[E]]): Unit = result match
        case e: Err[E] => boundary.break(e)
        case _         => ()

  private val evalOpsInstance: EvalOps = new EvalOps()
  @publicInBinary
  private[Result] def evalOps: EvalOps = evalOpsInstance

  /**
   * Stateless syntax witness passed implicitly into [[Result.unfold]].
   *
   * Enables zero-allocation unboxed CPS elimination of direct-style `Result` pipelines:
   * both `onOk` and `onErr` run directly on unboxed primitives without allocating an
   * intermediate `Ok` / `Err` wrapper at the end of the pipeline.
   */
  final class UnfoldOps private[Result] () extends caps.Pure:
    extension [A, E](inline result: Result[A, E])
      /** Unwraps `Ok(value)` or exits the enclosing `Result.unfold` scope via `onErr`. */
      inline def ok[R](using label: boundary.Label[R], onErr: E => R): A = result match
        case o: Ok[A]  => o.value
        case e: Err[E] => boundary.break(onErr(e.err))

    /** Immediately exits the enclosing `Result.unfold` scope via `onErr(error)`. */
    inline def raise[E, R](inline error: E)(using
        label: boundary.Label[R],
        onErr: E => R
    ): Nothing =
      boundary.break(onErr(error))

  private val unfoldOpsInstance: UnfoldOps = new UnfoldOps()
  @publicInBinary
  private[Result] def unfoldOps: UnfoldOps = unfoldOpsInstance

  /**
   * Unboxed CPS eliminator for fail-fast direct-style computations.
   *
   * Runs `body` inside `boundary[R]`: on normal completion applies `onOk` directly to
   * the unboxed `T`; on `r.ok` hitting `Err(e)` or `Result.unfold.raise(e)`, jumps
   * directly to `onErr(e)` without allocating any intermediate `Ok` or `Err` wrapper.
   *
   * **Satisfies: Coproduct eliminator (`Result.unfold(f, g)(body) == Result(body).fold(f, g)`)**
   *
   * ```scala
   * import redef.data.Result
   *
   * def compute(n: Int): Int =
   *   Result.unfold[Int, Int, Int](x => x, _ => -1):
   *     val x = if n < 0 then Result.unfold.raise(n) else n
   *     (x + 1) * 2
   * ```
   */
  object unfold:
    inline def apply[T, E, R](
        inline onOk: T => R,
        onErr: E => R
    )(inline body: (boundary.Label[R], E => R, UnfoldOps) ?=> T): R =
      boundary[R]: label ?=>
        onOk(body(using label, onErr, unfoldOps))

    /** Immediately exits the enclosing `Result.unfold` scope via `onErr(error)`. */
    inline def raise[E, R](inline error: E)(using
        label: boundary.Label[R],
        onErr: E => R
    ): Nothing =
      boundary.break(onErr(error))

  /**
   * Direct-style **fail-fast** scope: short-circuits on the first `Err`.
   *
   * No extra import is needed: the contextual [[EvalOps]] automatically provides `.ok`,
   * `.bind`, and `.check`, while the raw `boundary.Label[Result[T, E]]` remains directly
   * in scope for capture checking and `@tailrec` via `Result.break` or `boundary.break`.
   * For error-accumulating direct style, use [[Result.accumulate]].
   *
   * ```scala
   * import redef.data.Result
   *
   * val a: Result[Int, String] = Result.ok(1)
   * val b: Result[Int, String] = Result.ok(2)
   * val sum: Result[Int, String] = Result { a.ok + b.ok }
   * // sum == Ok(3)
   * ```
   */
  inline def apply[T, E](
      inline body: (boundary.Label[Result[T, E]], EvalOps) ?=> T
  ): Result[T, E] =
    boundary[Result[T, E]]: label ?=>
      Ok(body(using label, evalOps))

  /**
   * Direct-style **fail-fast** scope for `Unit`-returning computations, returning the
   * shared [[Ok.unit]] on success.
   */
  inline def task[E](
      inline body: (boundary.Label[Result[Unit, E]], EvalOps) ?=> Unit
  ): Result[Unit, E] =
    boundary[Result[Unit, E]]: label ?=>
      body(using label, evalOps)
      Ok.unit

  /** Immediately exits the enclosing `Result` scope with `Err(error)` (fail-fast). */
  inline def raise[E](using label: boundary.Label[Err[E]])(inline error: E): Nothing =
    boundary.break(new Err(error))

  /**
   * Immediately exits the enclosing `Result` scope with a complete `Result` (fail-fast).
   *
   * Because `result` is an `inline` parameter and `label` is a direct `boundary.Label`,
   * `Result.break(recursiveCall(...))` stays in tail position and is accepted by `@tailrec`.
   */
  inline def break[T, E](using label: boundary.Label[Result[T, E]])(
      inline result: Result[T, E]
  ): Nothing =
    boundary.break(result)

  /** Immediately exits the enclosing `Result` scope with an existing `Err` (fail-fast). */
  inline def breakErr[E](using label: boundary.Label[Err[E]])(inline err: Err[E]): Nothing =
    boundary.break(err)

  /**
   * Direct-style **fail-fast** control flow helpers valid inside [[Result.apply]] and
   * [[Result.task]].
   *
   * `.ok`, `.bind`, and `.check` already work without importing `Result.eval.*`.
   * Import `Result.eval.*` only if you want unqualified `raise`, `break`, or `breakErr`
   * without importing `Result.*`.
   */
  object eval:
    /** Immediately exits the enclosing `Result` scope with `Err(error)`. */
    inline def raise[E](using label: boundary.Label[Err[E]])(inline error: E): Nothing =
      boundary.break(new Err(error))

    /**
     * Immediately exits the enclosing `Result` scope with a complete `Result`.
     *
     * Because `result` is an `inline` parameter, `break(recursiveCall(...))` stays in
     * tail position and is accepted by `@tailrec`.
     */
    inline def break[T, E](using label: boundary.Label[Result[T, E]])(
        inline result: Result[T, E]
    ): Nothing =
      boundary.break(result)

    /** Immediately exits the enclosing `Result` scope with an existing `Err`. */
    inline def breakErr[E](using label: boundary.Label[Err[E]])(inline err: Err[E]): Nothing =
      boundary.break(err)

  /**
   * Direct-style **error-accumulating** scope and operations.
   *
   * No extra import is needed: the contextual [[accumulate.Accumulator]] automatically
   * provides `.acc` (for `Result[A, E]`, reusing existing `Err` boxes) and `.accErr` (for
   * lifting a single bare error `E0` via `scala.collection.Factory[E0, E]`, e.g. into `List`,
   * `Vector`, `Seq`, `Set`, `ArraySeq`). Combines all errors via
   * [[redef.base.typeclass.Semigroup]], and exits with the combined `Err` when unwrapping an
   * [[accumulate.Acc]] handle via `.ok`, calling [[accumulate.checkpoint]], or finishing the
   * scope.
   *
   * ```scala
   * import redef.data.Result
   * import redef.base.typeclass.Semigroup.given
   *
   * val a: Result[Int, String] = Result.err("bad a")
   * val b: Result[Int, String] = Result.err("bad b")
   * val sum: Result[Int, Vector[String]] = Result.accumulate:
   *   val x = a.accErr
   *   val y = b.accErr
   *   x.ok + y.ok
   * // sum == Err(Vector("bad a", "bad b"))
   * ```
   */
  object accumulate:

    @publicInBinary private[Result] object Missing

    /**
     * Unboxed deferred handle produced by `.acc` or `.accErr` inside a `Result.accumulate`
     * scope (erases to raw payload or internal sentinel, avoiding `Acc` and `Some` wrappers).
     *
     * Calling `.ok` checkpoints the enclosing accumulator and exits with all accumulated
     * errors if any check failed.
     */
    opaque type Acc[+A] = Any

    object Acc:
      @publicInBinary private[Result] inline def some[A](inline a: A): Acc[A] = a
      @publicInBinary private[Result] val none: Acc[Nothing] = Missing

      extension [A](self: Acc[A])
        /** Returns `Some(a)` if this individual check succeeded, `None` otherwise. */
        inline def toOption: Option[A] =
          if self.asInstanceOf[AnyRef] eq Missing then None
          else Some(self.asInstanceOf[A])

        /**
         * Checkpoints the enclosing [[Accumulator]] and returns the value `A`.
         * If any error has been accumulated in the scope, exits with the combined `Err`.
         */
        inline def ok[E](using
            inline acc: Accumulator[E],
            inline label: boundary.Label[Err[E]]
        ): A =
          if acc.hasErrors then boundary.break(acc.buildErr)
          self.asInstanceOf[A]

    /**
     * Scoped error-accumulation capability provided by [[accumulate.apply]].
     *
     * Extends `caps.SharedCapability` so capture checking prevents closures capturing the
     * accumulator from escaping its enclosing `Result.accumulate` block. Uses a lazy
     * [[redef.base.typeclass.Semigroup.Builder]] on the third error so 0/1/2-error paths do
     * not allocate a builder, and multi-error paths stay O(n).
     *
     * Member extensions `.acc` and `.accErr` are resolved automatically inside the scope with
     * **no extra imports**.
     */
    final class Accumulator[E] @publicInBinary private[Result] (
        private val semigroup: Semigroup[E]
    ) extends caps.SharedCapability:
      private var state: Int = 0 // 0 = empty, 1 = single Err, 2 = two errors (deferred combine), 3 = builder active
      private var firstErr: Err[E] | Null = null
      private var secondErr: Any = null
      private var builder: Semigroup.Builder[E] | Null = null

      /** Records an error into this accumulator without exiting immediately. */
      def record(e: E): Unit =
        val s = state
        if s == 0 then
          state = 1
          firstErr = new Err(e)
        else if s == 1 then
          state = 2
          secondErr = e
        else if s == 2 then
          val b = semigroup.newBuilder(firstErr.nn.err)
          b.addOne(secondErr.asInstanceOf[E])
          b.addOne(e)
          builder = b
          firstErr = null
          secondErr = null
          state = 3
        else
          builder.nn.addOne(e)

      @publicInBinary
      private[Result] def recordExisting(err: Err[E]): Unit =
        val s = state
        if s == 0 then
          state = 1
          firstErr = err
        else if s == 1 then
          state = 2
          secondErr = err.err
        else if s == 2 then
          val b = semigroup.newBuilder(firstErr.nn.err)
          b.addOne(secondErr.asInstanceOf[E])
          b.addOne(err.err)
          builder = b
          firstErr = null
          secondErr = null
          state = 3
        else
          builder.nn.addOne(err.err)

      /** Records `error` (evaluated lazily) when `test` is `false`, without exiting immediately. */
      inline def ensure(test: Boolean, inline error: E): Unit =
        if !test then record(error)

      @publicInBinary
      private[Result] def hasErrors: Boolean = state != 0

      @publicInBinary
      private[Result] def buildErr: Err[E] =
        val s = state
        if s == 1 then firstErr.nn
        else if s == 2 then new Err(semigroup.combine(firstErr.nn.err, secondErr.asInstanceOf[E]))
        else new Err(builder.nn.result())

      /** Exits the enclosing `Result.accumulate` scope with all errors recorded so far, if any. */
      inline def checkpoint()(using inline label: boundary.Label[Err[E]]): Unit =
        if hasErrors then boundary.break(buildErr)

      extension [A](inline result: Result[A, E])
        /**
         * Evaluates `result`: if `Err(e)`, records `e` into this accumulator (reusing the
         * existing `Err` box) without exiting; returns an unboxed [[Acc]] handle whose `.ok`
         * checkpoints and unwraps.
         */
        inline def acc: Acc[A] = result match
          case o: Ok[A] => Acc.some(o.value)
          case e: Err[E] =>
            recordExisting(e)
            Acc.none

      extension [A, E0](inline result: Result[A, E0])
        /**
         * Evaluates `result`: if `Err(e)`, lifts the single error `e` into `E` via
         * `scala.collection.Factory[E0, E]` (e.g. `List`, `Vector`, `Seq`, `Set`, `ArraySeq`)
         * and records it into this accumulator without exiting.
         */
        inline def accErr(using factory: Factory[E0, E]): Acc[A] = result match
          case o: Ok[A] => Acc.some(o.value)
          case e: Err[E0] =>
            val b = factory.newBuilder
            b += e.err
            record(b.result())
            Acc.none

    /**
     * Runs `body` in an error-accumulating direct-style scope backed by `Semigroup[E]`.
     *
     * Because the raw `boundary.Label` is kept in scope directly rather than stored in a
     * heap object, Scala 3 rewrites local exits into direct jumps (`goto` / `areturn`)
     * instead of allocating and throwing `boundary.Break` exceptions.
     *
     * If any error was recorded during `body` (even without calling `.ok`), returns the
     * combined `Err`; otherwise returns `Ok(result)`.
     */
    inline def apply[T, E](
        inline body: (boundary.Label[Result[T, E]], Accumulator[E]) ?=> T
    )(using E: Semigroup[E]): Result[T, E] =
      boundary[Result[T, E]]: label ?=>
        val acc = new Accumulator[E](E)
        val result = body(using label, acc)
        if acc.hasErrors then acc.buildErr else Ok(result)

    /** Records an error into the enclosing [[Accumulator]] without exiting immediately. */
    def record[E](error: E)(using acc: Accumulator[E]): Unit =
      acc.record(error)

    /** Records `error` (evaluated lazily) when `test` is `false`, without exiting immediately. */
    inline def ensure[E](test: Boolean, inline error: E)(using acc: Accumulator[E]): Unit =
      acc.ensure(test, error)

    /** Exits the enclosing `Result.accumulate` scope with all errors recorded so far, if any. */
    inline def checkpoint[E](using
        inline acc: Accumulator[E],
        inline label: boundary.Label[Err[E]]
    ): Unit =
      if acc.hasErrors then boundary.break(acc.buildErr)

  /**
   * Lifts two `Equiv` instances onto `Result[T, E]` without changing standard equality or hashing.
   *
   * - satisfies Cat law: Equivalence relation (reflexive, symmetric, transitive)
   * when both `okEquiv` and `errEquiv` are equivalence relations.
   */
  def equiv[T, E](using okEquiv: Equiv[T], errEquiv: Equiv[E]): Equiv[Result[T, E]] =
    (left, right) => (left, right) match
      case (Ok(a), Ok(b))   => okEquiv.equiv(a, b)
      case (Err(a), Err(b)) => errEquiv.equiv(a, b)
      case _                => false

  /**
   * Internal type class selecting the output collection builder for [[Result.traverse]],
   * [[Result.sequence]], and [[Result.traverseAll]].
   *
   * Preserves the input collection shape for any `Iterable` with a standard
   * `scala.collection.Factory` (`List`, `Vector`, `Seq`, `IndexedSeq`, `ArraySeq`, `Set`,
   * `LazyList`, etc.), and materializes single-pass `Iterator` / `IterableOnce` inputs into
   * `List[T]`.
   *
   * Unlike `scala.collection.BuildFrom`, `newBuilder` takes only a `sizeHint: Int` and never
   * holds a reference to the input collection, so it works with capability-capturing inputs
   * (`CC[A]^`) under Capture Checking.
   */
  protected[redef] trait TraverseBuilder[CC[_], T] extends scala.caps.Pure:
    type Out
    def newBuilder(sizeHint: Int): mutable.Builder[T, Out]

  protected[redef] sealed trait LowPriorityTraverseBuilder:
    private val fallbackInstance: TraverseBuilder[IterableOnce, Any] =
      new TraverseBuilder[IterableOnce, Any]:
        type Out = List[Any]
        def newBuilder(sizeHint: Int): mutable.Builder[Any, List[Any]] = List.newBuilder[Any]

    /** Fallback for single-pass `Iterator` / `IterableOnce` inputs: materializes into `List[T]`. */
    given iterableOnceFallback: [CC[X] <: IterableOnce[X], T] => TraverseBuilder.Aux[CC, T, List[T]] =
      fallbackInstance.asInstanceOf[TraverseBuilder.Aux[CC, T, List[T]]]

  protected[redef] object TraverseBuilder extends LowPriorityTraverseBuilder:
    type Aux[CC[_], T, O] = TraverseBuilder[CC, T] { type Out = O }

    private val listInstance: Aux[List, Any, List[Any]] =
      new TraverseBuilder[List, Any]:
        type Out = List[Any]
        def newBuilder(sizeHint: Int): mutable.Builder[Any, List[Any]] = List.newBuilder[Any]

    private val vectorInstance: Aux[Vector, Any, Vector[Any]] =
      new TraverseBuilder[Vector, Any]:
        type Out = Vector[Any]
        def newBuilder(sizeHint: Int): mutable.Builder[Any, Vector[Any]] = Vector.newBuilder[Any]

    private val seqInstance: Aux[Seq, Any, Seq[Any]] =
      new TraverseBuilder[Seq, Any]:
        type Out = Seq[Any]
        def newBuilder(sizeHint: Int): mutable.Builder[Any, Seq[Any]] = Seq.newBuilder[Any]

    given listBuilder: [T] => Aux[List, T, List[T]] =
      listInstance.asInstanceOf[Aux[List, T, List[T]]]

    given vectorBuilder: [T] => Aux[Vector, T, Vector[T]] =
      vectorInstance.asInstanceOf[Aux[Vector, T, Vector[T]]]

    given seqBuilder: [T] => Aux[Seq, T, Seq[T]] =
      seqInstance.asInstanceOf[Aux[Seq, T, Seq[T]]]

    /** Preserves the shape of any `Iterable` collection that provides a standard `Factory`. */
    given iterableFactory: [CC[X] <: Iterable[X], T] => (
        fac: Factory[T, CC[T]]
    ) => Aux[CC, T, CC[T]] =
      new TraverseBuilder[CC, T]:
        type Out = CC[T]
        def newBuilder(sizeHint: Int): mutable.Builder[T, CC[T]] =
          val b = fac.newBuilder
          if sizeHint >= 0 then b.sizeHint(sizeHint)
          b

  /**
   * Traverses `inputs` once in order, accumulating all errors via [[redef.base.typeclass.Semigroup]]
   * or returning `Ok(values)` when every step succeeds.
   *
   * Preserves the input collection shape for any `Iterable` with a `scala.collection.Factory`
   * (e.g. `List`, `Vector`, `Seq`, `Set`, `ArraySeq`, `LazyList`), and materializes single-pass
   * `Iterator` / `IterableOnce` inputs into `List`. Accepts capability-capturing iterables
   * (`CC[A]^`) since `inputs` is consumed strictly within this call.
   *
   * - satisfies Cat law: Applicative Traverse (accumulating)
   * - Identity: `traverse(xs)(Ok(_)) == Ok(xs)` (for shape-preserving `Iterable` inputs)
   * - Chunk homomorphism: combining `traverse(xs)(f)` and `traverse(ys)(f)` with `++` on successes
   *   and `Semigroup[E].combine` on errors equals `traverse(xs ++ ys)(f)`.
   */
  def traverse[CC[X] <: IterableOnce[X], A, T, E](inputs: CC[A]^)(f: A => Result[T, E])(using
      B: TraverseBuilder[CC, T],
      E: Semigroup[E]
  ): Result[B.Out, E] =
    val values = B.newBuilder(inputs.knownSize)
    var errState = 0 // 0 = no error, 1 = single Err reused, 2 = two errors, 3 = builder active
    var firstErr: Err[E] | Null = null
    var secondErr: Any = null
    var errBuilder: Semigroup.Builder[E] | Null = null
    val it = inputs.iterator
    while it.hasNext do
      f(it.next()) match
        case o: Ok[T] =>
          if errState == 0 then values += o.value
        case e: Err[E] =>
          if errState == 0 then
            values.clear()
            firstErr = e
            errState = 1
          else if errState == 1 then
            secondErr = e.err
            errState = 2
          else if errState == 2 then
            val b = E.newBuilder(firstErr.nn.err)
            b.addOne(secondErr.asInstanceOf[E])
            b.addOne(e.err)
            errBuilder = b
            firstErr = null
            secondErr = null
            errState = 3
          else
            errBuilder.nn.addOne(e.err)
    if errState == 0 then Ok(values.result())
    else if errState == 1 then firstErr.nn
    else if errState == 2 then new Err(E.combine(firstErr.nn.err, secondErr.asInstanceOf[E]))
    else new Err(errBuilder.nn.result())

  /**
   * Sequences a collection of `Result`s, accumulating all errors via [[redef.base.typeclass.Semigroup]]
   * and preserving the collection shape for `Iterable` inputs.
   *
   * - satisfies Cat law: Applicative Traverse (`sequence == traverse(_)(identity)`)
   */
  def sequence[CC[X] <: IterableOnce[X], T, E](inputs: CC[Result[T, E]]^)(using
      B: TraverseBuilder[CC, T],
      E: Semigroup[E]
  ): Result[B.Out, E] =
    traverse(inputs)(identity)

  /**
   * Traverses `inputs` once in order, preserving the collection shape for both successes and
   * accumulated errors via [[TraverseBuilder]] (without requiring a `Semigroup` instance).
   *
   * For `Iterable` inputs with a standard `scala.collection.Factory`, `List[A]` yields
   * `Result[List[T], List[E]]`, `Vector[A]` yields `Result[Vector[T], Vector[E]]`, `Seq[A]`
   * yields `Result[Seq[T], Seq[E]]`, and `Set[A]` yields `Result[Set[T], Set[E]]`. Single-pass
   * `Iterator` / `IterableOnce` inputs materialize into `Result[List[T], List[E]]`.
   *
   * - satisfies Cat law: Applicative Traverse (over the target collection's free Semigroup)
   * - Identity: `traverseAll(xs)(Ok(_)) == Ok(xs)` (for shape-preserving `Iterable` inputs)
   * - Chunk homomorphism: for sequence collections (`List`, `Vector`, `Seq`), combining
   *   `traverseAll(xs)(f)` and `traverseAll(ys)(f)` with `++` on both branches equals
   *   `traverseAll(xs ++ ys)(f)`.
   */
  def traverseAll[CC[X] <: IterableOnce[X], A, T, E](inputs: CC[A]^)(f: A => Result[T, E])(using
      BT: TraverseBuilder[CC, T],
      BE: TraverseBuilder[CC, E]
  ): Result[BT.Out, BE.Out] =
    val values = BT.newBuilder(inputs.knownSize)
    val errors = BE.newBuilder(-1)
    var failed = false
    val it = inputs.iterator
    while it.hasNext do
      f(it.next()) match
        case o: Ok[T] => if !failed then values += o.value
        case e: Err[E] =>
          if !failed then
            failed = true
            values.clear()
          errors += e.err
    if failed then Err(errors.result()) else Ok(values.result())

  // Companion extensions: resolved automatically without `import Result.*`.
  extension [T, E, Ts <: Tuple, F >: E](result: Result[T, E])
    /**
     * Right-associative operator alias for [[Result.cons]].
     *
     * Remains an extension method because a right-associative class member would swap
     * receiver and argument roles. Resolved automatically via `Result`'s companion.
     */
    @experimental
    infix def *:(tail: Result[Ts, List[F]]): Result[T *: Ts, List[F]] =
      result.cons(tail)

  extension [A](r: Result[A, A])
    /**
     * Extracts the payload when both branches have the same type `A`.
     * Resolved automatically via `Result`'s companion without `import Result.*`.
     *
     * - satisfies Cat law: Coproduct eliminator (codiagonal `∇: A + A -> A`, `r.merge == r.fold(identity, identity)`)
     */
    inline def merge: A = r match
      case o: Ok[A] => o.value
      case e        => e.asInstanceOf[Err[A]].err

  /**
   * Throwing projections kept out of `Result` and its companion extension scope so callers
   * must opt in explicitly (`import Result.unsafe.*`).
   * Marked `@experimental` because partial accessors violate totality.
   */
  object unsafe:
    extension [T, E](result: Result[T, E])
      @experimental
      def get: T = result match
        case Ok(t)  => t
        case Err(_) => throw new NoSuchElementException("Err.get")

      @experimental
      def getErr: E = result match
        case Err(e) => e
        case Ok(_)  => throw new NoSuchElementException("Ok.getErr")

  /** Opt-in conversions and boxed payload equality wrappers. */
  object Conversions:

    extension [T](option: Option[T])
      /**
       * Converts `Option[T]` to `Result[T, E]`, evaluating `error` only on `None`.
       *
       * - satisfies Cat law: Natural transformation (for a fixed pure `error`)
       * - `opt.map(f).okOr(e) == opt.okOr(e).map(f)`
       */
      inline def okOr[E](inline error: E): Result[T, E] = Result.fromOption(option, error)

    /** Opt-in implicit conversion from `scala.Either` to `Result`. */
    object FromScala:
      given [E, T] => Conversion[Either[E, T], Result[T, E]] = Result.fromEither(_)

    /** Opt-in implicit lift from `T` to `Result[T, Nothing]`. */
    object Lift:
      given [T] => Conversion[T, Result[T, Nothing]] = Ok(_)

    /**
     * Opt-in boxed payload equality and hashing for `Result` (and `Ok` / `Err`).
     *
     * Uses `java.util.Objects.equals` / `Objects.hashCode` on boxed payloads so that:
     * - `Double.NaN` and `Float.NaN` are reflexive (`Boxed(Ok(Double.NaN)) == Boxed(Ok(Double.NaN))`)
     * - `+0.0` and `-0.0` remain distinct
     * - Widened numeric types (e.g. `1`, `1L`, `1.0`) preserve transitive hash-table keys
     */
    object BoxedEquality:

      def samePayload(x: Any, y: Any): Boolean =
        Objects.equals(x.asInstanceOf[AnyRef | Null], y.asInstanceOf[AnyRef | Null])

      final class BoxedResult[+T, +E](val result: Result[T, E]):
        override def equals(other: Any): Boolean = other.asInstanceOf[Matchable] match
          case that: BoxedResult[?, ?] =>
            (result, that.result) match
              case (Ok(a), Ok(b))   => samePayload(a, b)
              case (Err(a), Err(b)) => samePayload(a, b)
              case _                => false
          case _ => false

        override def hashCode(): Int = result match
          case Ok(v)  => 31 + Objects.hashCode(v.asInstanceOf[AnyRef | Null])
          case Err(e) => 62 + Objects.hashCode(e.asInstanceOf[AnyRef | Null])

        override def toString: String = result.toString

      given [T, E] => Conversion[Result[T, E], BoxedResult[T, E]] = new BoxedResult(_)

      given boxedEquiv: [T, E] => Equiv[Result[T, E]] =
        (left, right) =>
          (left, right) match
            case (Ok(a), Ok(b))   => samePayload(a, b)
            case (Err(a), Err(b)) => samePayload(a, b)
            case _                => false

      extension [T, E](result: Result[T, E])
        /** Wraps this `Result` with boxed payload `equals` and `hashCode`. */
        def boxedKey: BoxedResult[T, E] = new BoxedResult(result)

        /** Checks whether this is `Ok(t)` with boxed payload equality to `x`. */
        def containsBoxed[U >: T](x: => U): Boolean = result match
          case Ok(t) => samePayload(t, x)
          case _     => false

end Result

export Result.{Ok, Err}

/**
 * Type class converting a `Result[T, E]` to a value of type `V`.
 *
 * Used by [[Result.to]].
 */
trait FromResult[-T, -E, +V]:
  def apply(result: Result[T, E]): V

object FromResult:

  /**
   * Converts `Result[T, E]` into `Option[T]`.
   *
   * - satisfies Cat law: Natural transformation (`Result[_, E] ~> Option`)
   */
  given optionFromResult: [T, E] => FromResult[T, E, Option[T]] =
    case Ok(t)  => Some(t)
    case Err(_) => None

  /**
   * Converts `Result[T, E]` into `Either[E, T]`.
   *
   * - satisfies Cat law: Natural isomorphism
   */
  given eitherFromResult: [T, E] => FromResult[T, E, Either[E, T]] =
    case Ok(t)  => Right(t)
    case Err(e) => Left(e)

  /**
   * Converts `Result[T, E]` into `Seq[T]`.
   *
   * - satisfies Cat law: Natural transformation (`Result[_, E] ~> Seq`)
   */
  given seqFromResult: [T, E] => FromResult[T, E, Seq[T]] =
    case Ok(t)  => Seq(t)
    case Err(_) => Seq.empty

end FromResult

/**
 * Type class converting a value of type `V` into `Result[T, E]`.
 *
 * Used by [[Result.from]].
 */
trait ToResult[+T, +E, -V]:
  def apply(value: V): Result[T, E]

object ToResult:

  /**
   * Converts `Either[E, T]` into `Result[T, E]`.
   *
   * - satisfies Cat law: Natural isomorphism
   */
  given eitherToResult: [T, E] => ToResult[T, E, Either[E, T]] =
    case Right(ok) => Ok(ok)
    case Left(e)   => Err(e)

  /**
   * Converts `Boolean` into `Result[Unit, Unit]` (`true` -> `Ok(())`, `false` -> `Err(())`).
   *
   * - satisfies Cat law: Bijection between `Boolean` and `Unit + Unit`
   */
  given booleanToResult: ToResult[Unit, Unit, Boolean] =
    case true  => Ok.unit
    case false => Err.unit

end ToResult

