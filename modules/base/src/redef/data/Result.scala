package redef.data

import java.util.Objects
import redef.base.typeclass.Semigroup
import scala.annotation.{experimental, implicitNotFound, publicInBinary}
import scala.collection.immutable.Seq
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
 * val name: Result[String, List[String]] = Result.errList("empty name")
 * val age: Result[Int, List[String]]     = Result.errList("negative age")
 *
 * // Applicative style (no `import Result.*` needed):
 * val combined: Result[(String, Int), List[String]] = name.product(age)
 * // combined == Err(List("empty name", "negative age"))
 *
 * // Direct accumulating style (no extra import needed):
 * val summary: Result[String, List[String]] = Result.accumulate:
 *   val n = name.acc
 *   val a = age.acc
 *   s"${n.ok}:${a.ok}"
 * // summary == Err(List("empty name", "negative age"))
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
  def isOk: Boolean = self match
    case Ok(_)  => true
    case Err(_) => false

  /** Returns `true` if this `Result` is `Err`, `false` otherwise. */
  def isErr: Boolean = self match
    case Ok(_)  => false
    case Err(_) => true

  /**
   * Returns `true` if this is `Ok(t)` and `p(t)` holds, `false` otherwise.
   *
   * - satisfies Cat law: Foldable (0..1)
   */
  def exists(p: T => Boolean): Boolean = self match
    case Ok(t) => p(t)
    case _     => false

  /**
   * Returns `true` if this is `Err`, or if this is `Ok(t)` and `p(t)` holds.
   *
   * - satisfies Cat law: Foldable (0..1)
   */
  def forall(p: T => Boolean): Boolean = self match
    case Ok(t) => p(t)
    case _     => true

  /**
   * Returns `true` if this is `Ok(t)` and `t == x` under standard Scala equality.
   *
   * For boxed payload equality (e.g. reflexive `NaN`, distinct `-0.0`/`+0.0`), import
   * [[Result.Conversions.BoxedEquality]] or use [[Result.equiv]].
   *
   * - satisfies Cat law: Foldable (0..1)
   */
  def contains[U >: T](x: => U): Boolean = self match
    case Ok(t) => t == x
    case _     => false

  /**
   * Left-associative fold over the `Ok` value (`f(init, t)` on `Ok(t)`, `init` on `Err`).
   *
   * - satisfies Cat law: Foldable (0..1)
   */
  def foldLeft[B](init: B)(f: (B, T) => B): B = self match
    case Ok(t)  => f(init, t)
    case Err(_) => init

  /**
   * Applies `f` to the `Ok` value for its side effect, or does nothing on `Err`.
   */
  def foreach[U](f: T => U): Unit = self match
    case Ok(t)  => f(t)
    case Err(_) => ()

  /**
   * Evaluates `f` for side effects on `Ok` and returns `this` unchanged.
   *
   * Marked `@experimental`: impure observation breaks equational reasoning under
   * side-effecting `f`.
   */
  @experimental
  def tap[U](f: T => U): Result[T, E] =
    foreach(f)
    self

  /**
   * Evaluates `f` for side effects on `Err` and returns `this` unchanged.
   *
   * Marked `@experimental`: impure observation breaks equational reasoning under
   * side-effecting `f`.
   */
  @experimental
  def tapErr[U](f: E => U): Result[T, E] =
    self match
      case Err(e) => f(e)
      case Ok(_)  => ()
    self

  /**
   * Transforms the `Ok` value with `f`, leaving `Err` unchanged.
   *
   * - satisfies Cat law: Functor / Bifunctor (first argument)
   * - Identity: `r.map(identity) == r`
   * - Composition: `r.map(f).map(g) == r.map(f.andThen(g))`
   * - Bifunctor interchange: `r.map(f).mapErr(g) == r.mapErr(g).map(f)`
   */
  def map[U](f: T => U): Result[U, E] = self match
    case Ok(t)       => Ok(f(t))
    case err: Err[E] => err

  /**
   * Transforms the `Err` value with `rf`, leaving `Ok` unchanged.
   *
   * - satisfies Cat law: Bifunctor (second argument)
   * - Identity: `r.mapErr(identity) == r`
   * - Composition: `r.mapErr(f).mapErr(g) == r.mapErr(f.andThen(g))`
   * - Bifunctor interchange: `r.map(f).mapErr(g) == r.mapErr(g).map(f)`
   */
  def mapErr[F](rf: E => F): Result[T, F] = self match
    case ok: Ok[T] => ok
    case Err(e)    => Err(rf(e))

  /**
   * Transforms both branches: applies `fok` to `Ok` or `ferr` to `Err`.
   *
   * - satisfies Cat law: Bifunctor
   * - Identity: `r.bimap(identity, identity) == r`
   * - Composition: `r.bimap(f1, g1).bimap(f2, g2) == r.bimap(f1.andThen(f2), g1.andThen(g2))`
   * - Coherence: `r.bimap(f, g) == r.map(f).mapErr(g)`
   */
  def bimap[U, F](fok: T => U, ferr: E => F): Result[U, F] = self match
    case Ok(t)  => Ok(fok(t))
    case Err(e) => Err(ferr(e))

  /**
   * Lifts an `Err(e)` into `Err(List(e))` while keeping `Ok` unchanged.
   * Useful before accumulating errors with `Semigroup[List[E]]`.
   *
   * - satisfies Cat law: Natural transformation (`Result[_, E] ~> Result[_, List[E]]`)
   */
  def toErrList: Result[T, List[E]] = self match
    case ok: Ok[T] => ok
    case Err(e)    => Err(List(e))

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
  def ap[U, F >: E](ff: Result[T => U, F])(using F: Semigroup[F]): Result[U, F] =
    (self, ff) match
      case (Ok(t), Ok(f))     => Ok(f(t))
      case (Err(e1), Err(e2)) => Err(F.combine(e2, e1))
      case (e: Err[E], _)     => e
      case (_, e: Err[F])     => e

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
    (self, other) match
      case (Ok(t), Ok(u))     => Ok((t, u))
      case (Err(e1), Err(e2)) => Err(F.combine(e1, e2))
      case (e: Err[E], _)     => e
      case (_, e: Err[F])     => e

  /**
   * Combines two `Result`s using [[redef.base.typeclass.Semigroup]] on both the
   * success and error channels.
   *
   * - satisfies Cat law: Semigroup
   * - Associativity: `a.combine(b).combine(c) == a.combine(b.combine(c))`
   */
  def combine[U >: T, F >: E](other: Result[U, F])(using
      U: Semigroup[U],
      F: Semigroup[F]
  ): Result[U, F] =
    (self, other) match
      case (Ok(a), Ok(b))     => Ok(U.combine(a, b))
      case (Err(e1), Err(e2)) => Err(F.combine(e1, e2))
      case (e: Err[E], _)     => e
      case (_, e: Err[F])     => e

  /**
   * Returns this `Result` if `Ok`, otherwise returns `other` if `Ok`, or combines both
   * errors via [[redef.base.typeclass.Semigroup]].
   *
   * Analogous to Cats `Validated.findValid`.
   *
   * - satisfies Cat law: SemigroupK (`combineK`)
   * - Associativity: `a.findOk(b).findOk(c) == a.findOk(b.findOk(c))`
   */
  def findOk[U >: T, F >: E](other: => Result[U, F])(using F: Semigroup[F]): Result[U, F] =
    self match
      case ok: Ok[T] => ok
      case Err(e1) =>
        other match
          case ok: Ok[U] => ok
          case Err(e2)   => Err(F.combine(e1, e2))

  /**
   * Sequentially chains a dependent step on `Ok`, keeping an existing `Err` without
   * calling `f`. Widens the error channel to a common supertype `F >: E`.
   *
   * Analogous to Cats `Validated.andThen`. Intentionally named `andThen` rather than
   * `flatMap` because fail-fast chaining does not satisfy Monad–Applicative coherence
   * with the error-accumulating [[product]] / [[ap]]. Use [[andThenUnion]] to infer an
   * exact union `E | F` without an expected type.
   */
  def andThen[U, F >: E](f: T => Result[U, F]): Result[U, F] = self match
    case Ok(t)       => f(t)
    case err: Err[E] => err

  /**
   * Like [[andThen]], but returns an exact union error type `E | F` without widening
   * to a common supertype.
   */
  def andThenUnion[U, F](f: T => Result[U, F]): Result[U, E | F] = self match
    case Ok(t)       => f(t)
    case err: Err[E] => err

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
  def ensure[F >: E](onErr: => F)(p: T => Boolean): Result[T, F] =
    self match
      case Ok(t) if !p(t) => Err(onErr)
      case _              => self

  /**
   * Like [[ensure]], but returns an exact union error type `E | F`.
   *
   * - satisfies Cat law: Filter fusion (for a fixed pure `onErr`)
   */
  def ensureUnion[F](onErr: => F)(p: T => Boolean): Result[T, E | F] =
    self match
      case Ok(t) if !p(t) => Err(onErr)
      case _              => self

  /**
   * Rejects an `Ok` value when predicate `p` returns `false`, computing the error from
   * the rejected value. Widens the error channel to `F >: E`; use [[ensureOrUnion]] for
   * an exact `E | F` union.
   *
   * Analogous to Cats `Validated.ensureOr`.
   */
  def ensureOr[F >: E](onErr: T => F)(p: T => Boolean): Result[T, F] =
    self match
      case Ok(t) if !p(t) => Err(onErr(t))
      case _              => self

  /**
   * Like [[ensureOr]], but returns an exact union error type `E | F`.
   */
  def ensureOrUnion[F](onErr: T => F)(p: T => Boolean): Result[T, E | F] =
    self match
      case Ok(t) if !p(t) => Err(onErr(t))
      case _              => self

  /**
   * Evaluates `default` only when predicate `p` rejects an `Ok` value.
   * Widens the error channel to `F >: E`; use [[filterOrElseUnion]] for an exact `E | F` union.
   *
   * - satisfies Cat law: Filter fusion (for a fixed pure `default`)
   * - `r.filterOrElse(p, e).filterOrElse(q, e) == r.filterOrElse(x => p(x) && q(x), e)`
   */
  def filterOrElse[F >: E](p: T => Boolean, default: => F): Result[T, F] =
    ensure(default)(p)

  /**
   * Like [[filterOrElse]], but returns an exact union error type `E | F`.
   *
   * - satisfies Cat law: Filter fusion (for a fixed pure `default`)
   */
  def filterOrElseUnion[F](p: T => Boolean, default: => F): Result[T, E | F] =
    ensureUnion(default)(p)

  /**
   * Flattens `Result[Result[U, F], E]` into `Result[U, F]` (`F >: E`).
   *
   * Marked `@experimental`: monadic `join` pairs with fail-fast `flatMap` rather than
   * the error-accumulating Applicative.
   */
  @experimental
  def flatten[U, F >: E](using
      @implicitNotFound("${T} is not a Result[${U}, ${F}]")
      ev: T <:< Result[U, F]
  ): Result[U, F] = andThen(ev)

  /**
   * Flattens `Result[Result[U, F], E]` into `Result[U, E | F]`.
   *
   * Marked `@experimental`: monadic `join` pairs with fail-fast `flatMap`.
   */
  @experimental
  def flattenUnion[U, F](using
      @implicitNotFound("${T} is not a Result[${U}, ${F}]")
      ev: T <:< Result[U, F]
  ): Result[U, E | F] = andThenUnion(ev)

  /**
   * Flattens `Result[Option[U], E]` into `Result[U, F]` (`F >: E`) using a lazy error for `None`.
   *
   * Marked `@experimental`: sequential flattening pairs with fail-fast bind.
   */
  @experimental
  def flatten[U, F >: E](defaultErr: => F)(using
      @implicitNotFound("${T} is not an Option[${U}]")
      ev: T <:< Option[U]
  ): Result[U, F] = self match
    case Ok(ok) =>
      ev(ok) match
        case Some(u) => Ok(u)
        case None    => Err(defaultErr)
    case err: Err[E] => err

  /**
   * Flattens `Result[Option[U], E]` into `Result[U, E | F]` using a lazy error for `None`.
   *
   * Marked `@experimental`: sequential flattening pairs with fail-fast bind.
   */
  @experimental
  def flattenUnion[U, F](defaultErr: => F)(using
      @implicitNotFound("${T} is not an Option[${U}]")
      ev: T <:< Option[U]
  ): Result[U, E | F] = self match
    case Ok(ok) =>
      ev(ok) match
        case Some(u) => Ok(u)
        case None    => Err(defaultErr)
    case err: Err[E] => err

  /**
   * Applies `fok` if this is `Ok` or `ferr` if this is `Err`, returning the resulting `Result`.
   *
   * - satisfies Cat law: Coproduct eliminator (`transform(fok, ferr) == fold(fok, ferr)`)
   */
  def transform[U, F](
      fok: T => Result[U, F],
      ferr: E => Result[U, F]
  ): Result[U, F] = self match
    case Ok(t)  => fok(t)
    case Err(e) => ferr(e)

  /**
   * Inverts `Ok` and `Err`.
   *
   * - satisfies Cat law: Coproduct symmetry (involution)
   * - `r.swap.swap == r`
   * - `r.map(f).swap == r.swap.mapErr(f)`
   */
  def swap: Result[E, T] = self match
    case Ok(t)  => Err(t)
    case Err(e) => Ok(e)

  /**
   * Applies `rf` to an `Err` value and returns its result, keeping an existing `Ok`.
   *
   * - satisfies Cat law: ApplicativeError `handleErrorWith` / Dual Error Monad bind
   * - Left identity: `Err(e).handleErr(f) == f(e)`
   * - Right identity: `r.handleErr(Err(_)) == r`
   * - Associativity: `r.handleErr(f).handleErr(g) == r.handleErr(e => f(e).handleErr(g))`
   */
  def handleErr[U >: T, F](rf: E => Result[U, F]): Result[U, F] =
    self match
      case ok: Ok[T] => ok
      case Err(e)    => rf(e)

  /**
   * Flattens a nested `Ok` result (`joinOk` is analogous to `Either.joinRight`),
   * widening the error channel to `F >: E`.
   *
   * Marked `@experimental`: pairs with fail-fast `flatMap` / `flatten`.
   */
  @experimental
  def joinOk[U, F >: E](using
      @implicitNotFound("${T} is not a Result[${U}, ${F}]")
      ev: T <:< Result[U, F]
  ): Result[U, F] = andThen(ev)

  /**
   * Like [[joinOk]], but returns an exact union error type `E | F`.
   *
   * Marked `@experimental`: pairs with fail-fast `flatMap` / `flatten`.
   */
  @experimental
  def joinOkUnion[U, F](using
      @implicitNotFound("${T} is not a Result[${U}, ${F}]")
      ev: T <:< Result[U, F]
  ): Result[U, E | F] = andThenUnion(ev)

  /**
   * Flattens a nested `Err` result (`joinErr` is analogous to `Either.joinLeft`).
   *
   * - satisfies Cat law: Dual Error Monad `join` (`r.mapErr(f).joinErr == r.handleErr(f)`)
   */
  def joinErr[U >: T, F](using
      @implicitNotFound("${E} is not a Result[${U}, ${F}]")
      ev: E <:< Result[U, F]
  ): Result[U, F] = handleErr(ev)

  /**
   * Returns this `Result` if `Ok`, or evaluates and returns `default` if `Err`.
   *
   * - satisfies Cat law: Associative fallback (SemigroupK discarding left error)
   * - Associativity: `a.orElse(b).orElse(c) == a.orElse(b.orElse(c))`
   */
  def orElse[U >: T, F](default: => Result[U, F]): Result[U, F] =
    self match
      case ok: Ok[T] => ok
      case Err(_)    => default

  /**
   * Redundant fallback with widened error bound `F >: E`. Prefer [[orElse]].
   */
  @experimental
  def or[U >: T, F >: E](default: => Result[U, F]): Result[U, F] =
    self match
      case Err(_) => default
      case _      => self

  /**
   * Fail-fast pair: stops at the first error without evaluating `other` on `Err`.
   * Widens the error channel to `F >: E`; use [[andUnion]] for an exact `E | F` union.
   *
   * Marked `@experimental` because fail-fast pairing conflicts with the accumulating
   * Applicative [[product]].
   */
  @experimental
  def and[U, F >: E](other: => Result[U, F]): Result[(T, U), F] =
    andThen(t => other.map(u => (t, u)))

  /**
   * Like [[and]], but returns an exact union error type `E | F`.
   *
   * Marked `@experimental` because fail-fast pairing conflicts with the accumulating
   * Applicative [[product]].
   */
  @experimental
  def andUnion[U, F](other: => Result[U, F]): Result[(T, U), E | F] =
    andThenUnion(t => other.map(u => (t, u)))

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
      case Err(e) => Err(Left(e))
      case Ok(t) =>
        other match
          case Err(f) => Err(Right(f))
          case Ok(u)  => Ok((t, u))

  /**
   * Collects both errors in input order into `List[F]` (`F >: E`).
   *
   * Marked `@experimental`: repeated calls nest lists (`List(List(a, b), c)` vs
   * `List(a, List(b, c))`), so this is not an associative Applicative product.
   * Use [[product]] with a [[redef.base.typeclass.Semigroup]] or [[toErrList]] instead.
   */
  @experimental
  def zip[U, F >: E](other: Result[U, F]): Result[(T, U), List[F]] =
    (self, other) match
      case (Ok(t), Ok(u))   => Ok((t, u))
      case (Err(e), Err(f)) => Err(List(e, f))
      case (Err(e), _)      => Err(List(e))
      case (_, Err(f))      => Err(List(f))

  /**
   * Like [[zip]], but returns an exact union error list `List[E | F]`.
   *
   * Marked `@experimental`: repeated calls nest lists and do not form an associative
   * Applicative product.
   */
  @experimental
  def zipUnion[U, F](other: Result[U, F]): Result[(T, U), List[E | F]] =
    (self, other) match
      case (Ok(t), Ok(u))   => Ok((t, u))
      case (Err(e), Err(f)) => Err(List(e, f))
      case (Err(e), _)      => Err(List(e))
      case (_, Err(f))      => Err(List(f))

  /**
   * Non-associative error-accumulating tuple cons requiring a `List[F]` tail.
   *
   * Marked `@experimental`: prefer [[product]] with a [[redef.base.typeclass.Semigroup]].
   */
  @experimental
  infix def cons[Ts <: Tuple, F >: E](tail: Result[Ts, List[F]]): Result[T *: Ts, List[F]] =
    (self, tail) match
      case (Ok(t), Ok(ts))   => Ok(t *: ts)
      case (Err(e), Err(es)) => Err(e :: es)
      case (Err(e), Ok(_))   => Err(List(e))
      case (Ok(_), Err(es))  => Err(es)

  /**
   * Returns the `Ok` value or evaluates `default` on `Err`.
   *
   * - satisfies Cat law: Coproduct eliminator (`getOrElse(d) == fold(identity, _ => d)`)
   */
  def getOrElse[U >: T](default: => U): U = self match
    case Ok(t)  => t
    case Err(_) => default

  /**
   * Returns the `Ok` value, or computes a fallback from the `Err` value.
   *
   * Analogous to Cats `Validated.valueOr`.
   *
   * - satisfies Cat law: Coproduct eliminator (`valueOr(f) == fold(identity, f)`)
   */
  def valueOr[U >: T](f: E => U): U = self match
    case Ok(t)  => t
    case Err(e) => f(e)

  /**
   * Eliminates `Result[T, E]` by applying `fok` to `Ok` or `ferr` to `Err`.
   *
   * - satisfies Cat law: Coproduct eliminator (universal property of `T + E`)
   * - `Ok(t).fold(fok, ferr) == fok(t)`
   * - `Err(e).fold(fok, ferr) == ferr(e)`
   * - `r.fold(Ok(_), Err(_)) == r`
   */
  def fold[O](fok: T => O, ferr: E => O): O = self match
    case Ok(t)  => fok(t)
    case Err(e) => ferr(e)

  /**
   * Unwraps `Ok`, or returns `null` on `Err`.
   *
   * Marked `@experimental`: conflates `Ok(null)` with `Err(_)`, so it does not preserve
   * coproduct injections.
   */
  @experimental
  def orNull: T | Null = getOrElse(null)

  /** Converts this `Result` to `V` via a [[FromResult]] instance. */
  def to[V](using fromResult: FromResult[T, E, V]): V = fromResult(self)

  /**
   * Projects `Ok(t)` to `Some(t)` and `Err(_)` to `None`.
   *
   * - satisfies Cat law: Natural transformation (`Result[_, E] ~> Option`)
   * - `r.map(f).toOption == r.toOption.map(f)`
   */
  def toOption: Option[T] =
    to[Option[T]](using FromResult.optionFromResult[T, E])

  /**
   * Projects `Err(e)` to `Some(e)` and `Ok(_)` to `None`.
   *
   * - satisfies Cat law: Natural transformation (`Result[T, _] ~> Option`)
   * - `r.mapErr(f).errOption == r.errOption.map(f)`
   */
  def errOption: Option[E] = self match
    case Ok(_)  => None
    case Err(e) => Some(e)

  /**
   * Converts `Result[T, E]` to `scala.Either[E, T]` for fail-fast monadic workflows.
   *
   * - satisfies Cat law: Natural isomorphism with `Either[E, T]`
   * - `Result.fromEither(r.toEither) == r`
   * - `r.map(f).toEither == r.toEither.map(f)`
   * - `r.mapErr(g).toEither == r.toEither.left.map(g)`
   */
  def toEither: Either[E, T] =
    to[Either[E, T]](using FromResult.eitherFromResult[T, E])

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
  def withEither[U, F](f: Either[E, T] => Either[F, U]): Result[U, F] =
    Result.fromEither(f(toEither))

  /**
   * Projects `Ok(t)` to `Seq(t)` and `Err(_)` to `Seq.empty`.
   *
   * - satisfies Cat law: Natural transformation (`Result[_, E] ~> Seq`)
   * - `r.map(f).toSeq == r.toSeq.map(f)`
   */
  def toSeq: Seq[T] = to[Seq[T]](using FromResult.seqFromResult[T, E])





object Result:

  object Ok:
    /** Shared `Ok(())` value for unit-returning results. */
    final val unit: Result[Unit, Nothing] = Result.Ok(())

  object Err:
    /** Shared `Err(())` value for unit-error results. */
    final val unit: Result[Nothing, Unit] = Result.Err(())

  extension [T](ok: Ok[T])
    /** Unwraps the contained `Ok` value. */
    def intoOk: T = ok.value

    /** Widens this `Ok[T]` to `Result[T, E]`. */
    def withErr[E]: Result[T, E] = ok

  extension [E](err: Err[E])
    /** Unwraps the contained `Err` value. */
    def intoErr: E = err.err

    /** Widens this `Err[E]` to `Result[T, E]`. */
    def withOk[T]: Result[T, E] = err

  /**
   * Lifts a value into `Ok`.
   *
   * - satisfies Cat law: Applicative `pure`
   */
  def ok[T, E](value: T): Result[T, E] = Ok(value)

  /**
   * Lifts an error into `Err`.
   *
   * - satisfies Cat law: ApplicativeError `raiseError`
   */
  def err[T, E](err: E): Result[T, E] = Err(err)

  /**
   * Lifts an error into a singleton `List[E]` for accumulating combinations.
   *
   * ```scala
   * import redef.data.Result
   *
   * val r: Result[Int, List[String]] = Result.errList("missing")
   * // r == Err(List("missing"))
   * ```
   */
  def errList[T, E](err: E): Result[T, List[E]] = Err(List(err))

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
  def cond[T, E](
      test: Boolean,
      ok: => T,
      err: => E
  ): Result[T, E] = if test then Ok(ok) else Err(err)

  /**
   * Converts a value of type `V` into `Result[T, E]` using a [[ToResult]] instance.
   *
   * - satisfies Cat law: Natural transformation (for lawful [[ToResult]] instances such as `Either`)
   */
  def from[T, E, V](v: V)(using toResult: ToResult[T, E, V]): Result[T, E] =
    toResult(v)

  /**
   * Converts a standard `Either[E, T]` into `Result[T, E]`.
   *
   * - satisfies Cat law: Natural isomorphism with `Either[E, T]`
   * - `Result.fromEither(r.toEither) == r`
   * - `Result.fromEither(e).toEither == e`
   */
  def fromEither[T, E](either: Either[E, T]): Result[T, E] = either match
    case Right(t) => Ok(t)
    case Left(e)  => Err(e)

  /**
   * Converts an `Option[T]` into `Result[T, E]`, evaluating `ifNone` only when `None`.
   *
   * - satisfies Cat law: Natural transformation (for a fixed pure `ifNone`)
   * - `Result.fromOption(opt.map(f), e) == Result.fromOption(opt, e).map(f)`
   */
  def fromOption[T, E](option: Option[T], ifNone: => E): Result[T, E] = option match
    case Some(t) => Ok(t)
    case None    => Err(ifNone)

  /**
   * Stateless syntax witness passed implicitly into [[Result.apply]] and [[Result.task]].
   *
   * Because `.ok`, `.bind`, and `.check` are member extensions on `EvalOps`, callers can
   * write `Result { a.ok + b.ok }` with **no extra imports**, while keeping the raw
   * `boundary.Label[Result[T, E]]` directly in scope so `@tailrec` via `Result.break`
   * works with zero wrapper allocation and full capture-checking protection.
   */
  final class EvalOps private[Result] () extends scala.caps.Pure:
    extension [A, E](inline result: Result[A, E])
      /** Unwraps `Ok(value)` or exits the enclosing `Result` scope on `Err` (fail-fast). */
      inline def ok(using label: boundary.Label[Err[E]]): A = result match
        case Ok(value)   => value
        case err: Err[E] => boundary.break(err)

      /** Alias for [[ok]] in fail-fast direct-style scopes. */
      inline def bind(using label: boundary.Label[Err[E]]): A = result.ok

    extension [E](inline result: Result[Unit, E])
      /** Continues on `Ok(())` or exits the enclosing `Result.task` scope on `Err` (fail-fast). */
      inline def check(using label: boundary.Label[Err[E]]): Unit = result match
        case err: Err[E] => boundary.break(err)
        case _           => ()

  private val evalOpsInstance: EvalOps = new EvalOps()
  @publicInBinary
  private[Result] def evalOps: EvalOps = evalOpsInstance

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
   * provides `.acc` and `.accList`. Evaluates independent checks, combines all errors via
   * [[redef.base.typeclass.Semigroup]], and exits with the combined `Err` when unwrapping
   * an [[accumulate.Acc]] handle via `.ok`, calling [[accumulate.checkpoint]], or finishing
   * the scope.
   *
   * ```scala
   * import redef.data.Result
   * import redef.base.typeclass.Semigroup.given
   *
   * val a: Result[Int, List[String]] = Result.errList("bad a")
   * val b: Result[Int, List[String]] = Result.errList("bad b")
   * val sum: Result[Int, List[String]] = Result.accumulate:
   *   val x = a.acc
   *   val y = b.acc
   *   x.ok + y.ok
   * // sum == Err(List("bad a", "bad b"))
   * ```
   */
  object accumulate:

    /**
     * Scoped error-accumulation capability provided by [[accumulate.apply]].
     *
     * Extends `caps.SharedCapability` and holds a `boundary.Label` so capture checking
     * prevents closures capturing the accumulator from escaping its enclosing
     * `Result.accumulate` block. Member extensions `.acc` and `.accList` are resolved
     * automatically inside the scope with **no extra imports**.
     */
    final class Accumulator[E] @publicInBinary private[Result] (
        private val label: boundary.Label[Err[E]],
        private val semigroup: Semigroup[E]
    ) extends scala.caps.SharedCapability:
      private var accumulated: Err[E] | Null = null

      /** Records an error into this accumulator without exiting immediately. */
      def record(e: E): Unit =
        val current = accumulated
        if current == null then accumulated = new Err(e)
        else accumulated = new Err(semigroup.combine(current.err, e))

      /** Records `error` (evaluated lazily) when `test` is `false`, without exiting immediately. */
      def ensure(test: Boolean, error: => E): Unit =
        if !test then record(error)

      @publicInBinary
      private[Result] def currentErr: Err[E] | Null = accumulated

      private[Result] def hasErrors: Boolean = accumulated != null

      /** Exits the enclosing `Result.accumulate` scope with all errors recorded so far, if any. */
      def checkpoint(): Unit =
        val current = accumulated
        if current != null then boundary.break(current)(using label)

      extension [A](result: Result[A, E])
        /**
         * Evaluates `result`: if `Err(e)`, records `e` into this accumulator without exiting;
         * returns a deferred [[Acc]] handle whose `.ok` checkpoints and unwraps.
         */
        def acc: Acc[A] = result match
          case Ok(a) => new Acc(Some(a))
          case Err(e) =>
            record(e)
            new Acc(None)

      extension [A, E0](result: Result[A, E0])(using ev: List[E0] <:< E)
        /**
         * Lifts a single error `E0` into `List(e)` and records it into this accumulator
         * when `List[E0] <:< E`.
         */
        def accList: Acc[A] = result match
          case Ok(a) => new Acc(Some(a))
          case Err(e) =>
            record(ev(List(e)))
            new Acc(None)

    /**
     * Deferred value produced by `.acc` or `.accList` inside a `Result.accumulate` scope.
     *
     * Calling `.ok` checkpoints the enclosing accumulator and exits with all accumulated
     * errors if any check failed.
     */
    final class Acc[+A] private[Result] (private val value: Option[A]):
      /** Returns `Some(a)` if this individual check succeeded, `None` otherwise. */
      def toOption: Option[A] = value

      /**
       * Checkpoints the enclosing [[Accumulator]] and returns the value `A`.
       * If any error has been accumulated in the scope, exits with the combined `Err`.
       */
      def ok(using acc: Accumulator[?]): A =
        acc.checkpoint()
        value.get

    /**
     * Runs `body` in an error-accumulating direct-style scope backed by `Semigroup[E]`.
     *
     * If any error was recorded during `body` (even without calling `.ok`), returns the
     * combined `Err`; otherwise returns `Ok(result)`.
     */
    inline def apply[T, E](
        inline body: Accumulator[E] ?=> T
    )(using E: Semigroup[E]): Result[T, E] =
      boundary[Result[T, E]]: label ?=>
        val acc = new Accumulator[E](label, E)
        val result = body(using acc)
        val errs = acc.currentErr
        if errs != null then errs else Ok(result)

    /** Records an error into the enclosing [[Accumulator]] without exiting immediately. */
    def record[E](error: E)(using acc: Accumulator[E]): Unit =
      acc.record(error)

    /** Records `error` (evaluated lazily) when `test` is `false`, without exiting immediately. */
    def ensure[E](test: Boolean, error: => E)(using acc: Accumulator[E]): Unit =
      acc.ensure(test, error)

    /** Exits the enclosing `Result.accumulate` scope with all errors recorded so far, if any. */
    def checkpoint[E](using acc: Accumulator[E]): Unit =
      acc.checkpoint()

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
   * Traverses `inputs` once in order, accumulating all errors via [[redef.base.typeclass.Semigroup]]
   * or returning `Ok(values)` when every step succeeds.
   *
   * Accepts capability-capturing iterables (`IterableOnce[A]^`) since `inputs` is consumed
   * strictly within this call.
   *
   * - satisfies Cat law: Applicative Traverse (accumulating)
   * - Identity: `traverse(xs)(Ok(_)) == Ok(xs.toList)`
   * - Chunk homomorphism: combining `traverse(xs)(f)` and `traverse(ys)(f)` with `++` on successes
   *   and `Semigroup[E].combine` on errors equals `traverse(xs ++ ys)(f)`.
   */
  def traverse[A, T, E](inputs: IterableOnce[A]^)(f: A => Result[T, E])(using
      E: Semigroup[E]
  ): Result[List[T], E] =
    val values = List.newBuilder[T]
    var errAcc: Err[E] | Null = null
    val it = inputs.iterator
    while it.hasNext do
      f(it.next()) match
        case Ok(value) =>
          if errAcc == null then values += value
        case e: Err[E] =>
          if errAcc == null then
            values.clear()
            errAcc = e
          else
            errAcc = new Err(E.combine(errAcc.err, e.err))
    if errAcc == null then Ok(values.result()) else errAcc

  /**
   * Sequences a collection of `Result`s, accumulating all errors via [[redef.base.typeclass.Semigroup]].
   *
   * - satisfies Cat law: Applicative Traverse (`sequence == traverse(_)(identity)`)
   */
  def sequence[T, E](inputs: IterableOnce[Result[T, E]]^)(using
      E: Semigroup[E]
  ): Result[List[T], E] =
    traverse(inputs)(identity)

  /**
   * Traverses `inputs` once in order and accumulates every error into `List[E]`.
   *
   * Equivalent to `traverse(inputs)(a => f(a).toErrList)` with `Semigroup[List[E]]`.
   *
   * - satisfies Cat law: Applicative Traverse (over `Semigroup[List[E]]`)
   */
  def traverseList[A, T, E](inputs: IterableOnce[A]^)(f: A => Result[T, E]): Result[List[T], List[E]] =
    val values = List.newBuilder[T]
    val errors = scala.collection.mutable.ListBuffer.empty[E]
    val it = inputs.iterator
    while it.hasNext do
      f(it.next()) match
        case Ok(value) => if errors.isEmpty then values += value
        case Err(e) =>
          if errors.isEmpty then values.clear()
          errors += e
    if errors.isEmpty then Ok(values.result()) else Err(errors.toList)

  /**
   * Fail-fast traversal: visits `inputs` once in order and stops at the first `Err`.
   *
   * Marked `@experimental` because fail-fast traversal conflicts with `Result`'s
   * accumulating Applicative model; convert to `Either` when fail-fast semantics is desired.
   */
  @experimental
  def traverseFailFast[A, T, E](inputs: IterableOnce[A]^)(f: A => Result[T, E]): Result[List[T], E] =
    val values = List.newBuilder[T]
    val it = inputs.iterator
    while it.hasNext do
      f(it.next()) match
        case Ok(value)   => values += value
        case err: Err[E] => return err
    Ok(values.result())

  /**
   * Fail-fast sequence: stops at the first `Err`.
   *
   * Marked `@experimental` because fail-fast sequencing conflicts with `Result`'s
   * accumulating Applicative model.
   */
  @experimental
  def sequenceFailFast[T, E](inputs: IterableOnce[Result[T, E]]^): Result[List[T], E] =
    traverseFailFast(inputs)(identity)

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
    def merge: A = r match
      case Ok(v)  => v
      case Err(v) => v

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
      def okOr[E](error: => E): Result[T, E] = Result.fromOption(option, error)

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

