package redef.data

import java.util.Objects
import scala.Conversion.into
import scala.annotation.{experimental, implicitNotFound}
import scala.collection.{Factory, IterableFactory, mutable}
import scala.collection.immutable.Seq
import scala.caps
import scala.util.{NotGiven, boundary}

import redef.typeclass.Semigroup

/**
 * A sealed disjoint union of [[Result.Ok Ok]] (success of type `T`)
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
 * - **Accumulating Applicative** (when `E` has a [[redef.typeclass.Semigroup]]):
 *   [[Result.ok]], [[Result.ap]], [[Result.product]], [[Result.map2]], [[Result.traverse]], [[Result.sequence]]
 * - **Semigroup** on both channels: [[Result.combine]]
 * - **Error recovery**: [[Result.handleErr]], [[Result.joinErr]], [[Result.orElse]].
 *   [[Result.findOk]] combines two failures with the error semigroup.
 * - **Foldable (0..1) / `IterableOnce[T]`**: `iterator`, `knownSize`, [[Result.exists]],
 *   [[Result.forall]], [[Result.contains]], [[Result.foldLeft]], [[Result.toOption]], [[Result.toSeq]]
 *
 * Fail-fast bind satisfies the monad laws in isolation. Its derived product stops at
 * the first error, while [[Result.product]] and [[Result.ap]] combine both errors.
 * The monadic aliases, joins and fail-fast pairs are therefore `@experimental`.
 *
 * ## Choosing an operation
 *
 * - For two independent checks, `a.map2(b)(f)` evaluates both and calls `f` only on two successes.
 *   Use `a.product(b)` if you want the pair itself.
 * - For a dependent step, `a.andThen(next)` skips `next` on failure. Use `Result { ... }`
 *   for a longer block that exits on the first failed `.ok`.
 * - For a collection, [[Result.traverseAll]] collects individual errors. [[Result.traverse]]
 *   and [[Result.sequence]] combine errors with a `Semigroup`.
 * - Use the experimental [[Result.accumulate]] block to register checks conditionally
 *   or inspect individual checks before deciding whether to continue.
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
 * ## Keep independent errors separate
 *
 * `map2` passes both errors to `Semigroup.combine` in input order. The default `String`
 * instance concatenates messages. Use `toErr(List)` on each input to keep both messages:
 *
 * ```scala
 * import redef.data.Result
 *
 * val name: Result[String, String] = Result.err("empty name")
 * val age: Result[Int, String] = Result.err("negative age")
 * val formatted = name.toErr(List).map2(age.toErr(List))((n, a) => s"$n:$a")
 * // Err(List("empty name", "negative age"))
 * ```
 *
 * If both checks already return `List[String]` errors, use `name.map2(age)(f)` directly.
 * This avoids an intermediate pair and needs no accumulator or scoped exit.
 */
enum Result[+T, +E] extends IterableOnce[T] derives CanEqual:
  self =>

  /**
   * Represents a successful [[Result]] carrying a value of type `T`.
   *
   * @law: Coproduct left injection (`inl`), Foldable (0..1)
   */
  case Ok[+T](value: T) extends Result[T, Nothing]

  /**
   * Represents a failed [[Result]] carrying an error of type `E`.
   *
   * @law: Coproduct right injection (`inr`), Foldable (0..1)
   */
  case Err[+E](err: E) extends Result[Nothing, E]

  /**
   * Returns a single-element iterator on `Ok`, or an empty iterator on `Err`.
   *
   * @law: Foldable (0..1)
   */
  def iterator: Iterator[T] = self match
    case Ok(value) => Iterator.single(value)
    case Err(_)    => Iterator.empty

  /**
   * Returns `1` for `Ok` and `0` for `Err`.
   *
   * @law: Foldable (0..1)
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
   * @law: Foldable (0..1)
   */
  inline def exists(inline p: T => Boolean): Boolean = self match
    case o: Ok[T] => p(o.value)
    case _        => false

  /**
   * Returns `true` if this is `Err`, or if this is `Ok(t)` and `p(t)` holds.
   *
   * @law: Foldable (0..1)
   */
  inline def forall(inline p: T => Boolean): Boolean = self match
    case o: Ok[T] => p(o.value)
    case _        => true

  /**
   * Returns `true` if this is `Ok(t)` and `t == x` under standard Scala equality.
   * The two payload types must be comparable, even if this is an `Err`.
   *
   * For boxed payload equality (e.g. reflexive `NaN`, distinct `-0.0`/`+0.0`), import
   * [[Result.Conversions.BoxedEquality]] or use [[Result.equiv]].
   *
   * @law: Foldable (0..1)
   */
  inline def contains[U](inline x: U)(using inline ev: CanEqual[T, U]): Boolean = self match
    case o: Ok[T] => o.value == x
    case _        => false

  /**
   * Left-associative fold over the `Ok` value (`f(init, t)` on `Ok(t)`, `init` on `Err`).
   *
   * @law: Foldable (0..1)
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
   * @law: Functor / Bifunctor (first argument)
   * - Identity: `r.map(identity) == r`
   * - Composition: `r.map(f).map(g) == r.map(f.andThen(g))`
   * - Bifunctor interchange: `r.map(f).mapErr(g) == r.mapErr(g).map(f)`
   */
  inline def map[U](inline f: T => U): Result[U, E] = self match
    case o: Ok[T]  => new Ok(f(o.value))
    case e: Err[E] => e

  /**
   * Transforms the `Err` value with `rf`, leaving `Ok` unchanged.
   *
   * @law: Bifunctor (second argument)
   * - Identity: `r.mapErr(identity) == r`
   * - Composition: `r.mapErr(f).mapErr(g) == r.mapErr(f.andThen(g))`
   * - Bifunctor interchange: `r.map(f).mapErr(g) == r.mapErr(g).map(f)`
   */
  inline def mapErr[F](inline rf: E => F): Result[T, F] = self match
    case e: Err[E] => new Err(rf(e.err))
    case o: Ok[T]  => o

  /** Widen the success type without changing the value. */
  inline def withOk[U >: T]: Result[U, E] = self

  /** Replace a success, evaluating the replacement only on success. */
  inline def withOk[U](inline value: U): Result[U, E] = map(_ => value)

  /** Widen the error type without changing the value. */
  inline def withErr[F >: E]: Result[T, F] = self

  /** Replace an error, evaluating the replacement only on failure. */
  inline def withErr[F](inline e: F): Result[T, F] = mapErr(_ => e)

  /**
   * Transforms both branches: applies `fok` to `Ok` or `ferr` to `Err`.
   *
   * @law: Bifunctor
   * - Identity: `r.bimap(identity, identity) == r`
   * - Composition: `r.bimap(f1, g1).bimap(f2, g2) == r.bimap(f1.andThen(f2), g1.andThen(g2))`
   * - Coherence: `r.bimap(f, g) == r.map(f).mapErr(g)`
   */
  inline def bimap[U, F](inline fok: T => U, inline ferr: E => F): Result[U, F] =
    self match
      case o: Ok[T]  => new Ok(fok(o.value))
      case e: Err[E] => new Err(ferr(e.err))

  /**
   * Lifts an `Err(e)` into a singleton collection built by `factory` while keeping `Ok`
   * unchanged. Mirrors Scala's `IterableOnce.to(factory)` (e.g. `r.toErr(List)`,
   * `r.toErr(Vector)`, `r.toErr(Seq)`, `r.toErr(Set)`, `r.toErr(ArraySeq)`, `r.toErr(Map)`).
   *
   * @law: Natural transformation (`Result[_, E] ~> Result[_, C]`)
   * - `r.map(f).toErr(factory) == r.toErr(factory).map(f)`
   */
  inline def toErr[C](factory: Factory[E, C]): Result[T, C] = mapErr: e =>
    val b = factory.newBuilder
    b += e
    b.result()

  /**
   * Preserves singleton unions in `E`. `toErr(List)` uses `List` directly, even if a local
   * `Factory[E, List[E]]` exists. Use `toErr(factory)` to honor that factory.
   */
  def toErr[CC[+_]](factory: IterableFactory[CC]): Result[T, CC[E]] = mapErr(e => factory(e))

  /**
   * Applies a wrapped function `ff` to this `Result`, accumulating errors via
   * [[redef.typeclass.Semigroup]] in function-then-argument order when both fail.
   *
   * @law: Applicative `ap`
   * - Identity: `r.ap(Ok(identity)) == r`
   * - Homomorphism: `Ok(x).ap(Ok(f)) == Ok(f(x))`
   * - Interchange: `Ok(x).ap(ff) == ff.ap(Ok(f => f(x)))`
   * - Composition: `r.ap(u.ap(v.map(f => g => x => f(g(x))))) == r.ap(u).ap(v)`
   */
  inline def ap[U, F >: E: Semigroup](ff: Result[T => U, F]): Result[U, F] =
    ff.map2(self)((f, value) => f(value))

  /**
   * Pairs two independent `Result`s, accumulating both errors via
   * [[redef.typeclass.Semigroup]] in left-to-right order when both fail.
   * If you only need the pair to call a function, use `a.map2(b)(f)` instead.
   *
   * @law: Semigroupal / Applicative `product`
   * - Associativity (up to tuple reassociation):
   *   `a.product(b).product(c).map { case ((x, y), z) => (x, (y, z)) } == a.product(b.product(c))`
   * - Coherence with `ap`: `a.product(b) == b.ap(a.map(t => u => (t, u)))`
   */
  def product[U, F >: E: Semigroup](other: Result[U, F]): Result[(T, U), F] =
    map2(other)((a, b) => (a, b))

  /**
   * Evaluates `other` even on `Err`. Calls `f` only when both inputs succeed.
   * Returns a single failure unchanged or combines two errors with
   * [[redef.typeclass.Semigroup]] in left-to-right order.
   *
   * Use `a.toErr(List).map2(b.toErr(List))(f)` to collect individual errors in a list.
   * Use `a.andThen(next)` when the second check must wait for the first to succeed.
   *
   * @law: Applicative `a.map2(b)(f) == a.product(b).map(f.tupled)` for pure `f`.
   *   `map2` skips the intermediate `Tuple2` and its `Ok` wrapper.
   */
  inline def map2[U, V, F >: E: Semigroup](other: Result[U, F])(inline f: (T, U) => V): Result[V, F] =
    self match
      case o1: Ok[T] =>
        other match
          case o2: Ok[U]  => new Ok(f(o1.value, o2.value))
          case e2: Err[F] => e2
      case e1: Err[E] =>
        other match
          case e2: Err[F] => new Err(F.combine(e1.err, e2.err))
          case _: Ok[U]   => e1

  /**
   * Combines two `Result`s using [[redef.typeclass.Semigroup]] on both the
   * success and error channels.
   *
   * @law: Semigroup
   * - Associativity: `a.combine(b).combine(c) == a.combine(b.combine(c))`
   */
  inline def combine[U >: T: Semigroup, F >: E: Semigroup](other: Result[U, F]): Result[U, F] =
    map2(other)((a, b) => U.combine(a, b))

  /**
   * Tries `other` only if this result failed. If both fail, `findOk` combines both errors
   * via [[redef.typeclass.Semigroup]]. Use `orElse` to keep only the second error.
   *
   * Analogous to Cats `Validated.findValid`.
   *
   * @law: SemigroupK (`combineK`)
   * - Associativity: `a.findOk(b).findOk(c) == a.findOk(b.findOk(c))`
   */
  inline def findOk[U >: T, F >: E: Semigroup](inline other: Result[U, F]): Result[U, F] =
    self match
      case o: Ok[T]   => o
      case e1: Err[E] =>
        other match
          case o: Ok[U]   => o
          case e2: Err[F] => new Err(F.combine(e1.err, e2.err))

  /**
   * Sequentially chains a dependent step on `Ok`, keeping an existing `Err` without
   * calling `f`. Widens the error channel to a common supertype `F >: E`.
   *
   * Use [[andThenUnion]] to infer an exact union `E | F` without an expected type.
   */
  inline def andThen[U, F >: E](inline f: T => Result[U, F]): Result[U, F] =
    self match
      case o: Ok[T]  => f(o.value)
      case e: Err[E] => e

  /**
   * Like [[andThen]], but returns an exact union error type `E | F` without widening
   * to a common supertype.
   *
   * With Scala 3.10 capture checking, a later `transform` or `handleErr` can reject
   * a callback that returns the same singleton errors. Name the union first, for example
   * `type Both = Parse.type | Lookup.type`, then give the intermediate result type `Result[Int, Both]`.
   */
  inline def andThenUnion[U, F](inline f: T => Result[U, F]): Result[U, E | F] =
    self match
      case o: Ok[T]  => f(o.value)
      case e: Err[E] => e

  /**
   * Monadic bind alias for [[andThen]]. Widens the error channel to `F >: E`.
   */
  @experimental
  def flatMap[U, F >: E](f: T => Result[U, F]): Result[U, F] = andThen(f)

  /**
   * Like [[flatMap]], but returns an exact union error type `E | F`.
   */
  @experimental
  def flatMapUnion[U, F](f: T => Result[U, F]): Result[U, E | F] = andThenUnion(f)

  /**
   * Rejects an `Ok` value when predicate `p` returns `false`, evaluating `onErr` lazily.
   * Widens the error channel to `F >: E`; use [[ensureUnion]] for an exact `E | F` union.
   *
   * Analogous to Cats `Validated.ensure`.
   *
   * @law: Filter fusion (for a fixed pure `onErr`)
   * - `r.ensure(e)(p).ensure(e)(q) == r.ensure(e)(x => p(x) && q(x))`
   */
  inline def ensure[F >: E](inline onErr: F)(inline p: T => Boolean): Result[T, F] =
    self match
      case o: Ok[T] if !p(o.value) => new Err(onErr)
      case other                   => other

  /**
   * Like [[ensure]], but returns an exact union error type `E | F`.
   *
   * @law: Filter fusion (for a fixed pure `onErr`)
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
   * @law: Filter fusion (for a fixed pure `default`)
   * - `r.filterOrElse(p, e).filterOrElse(q, e) == r.filterOrElse(x => p(x) && q(x), e)`
   */
  inline def filterOrElse[F >: E](inline p: T => Boolean, inline default: F): Result[T, F] =
    ensure(default)(p)

  /**
   * Like [[filterOrElse]], but returns an exact union error type `E | F`.
   *
   * @law: Filter fusion (for a fixed pure `default`)
   */
  inline def filterOrElseUnion[F](inline p: T => Boolean, inline default: F): Result[T, E | F] =
    ensureUnion(default)(p)

  /**
   * Flattens `Result[Result[U, F], E]` into `Result[U, F]` (`F >: E`).
   */
  @experimental
  inline def flatten[U, F >: E](using
      @implicitNotFound("${T} is not a Result[${U}, ${F}]")
      ev: T <:< Result[U, F]
  ): Result[U, F] = andThen(ev)

  /**
   * Flattens `Result[Option[U], E]` into `Result[U, F]` (`F >: E`) using a lazy error for `None`.
   */
  @experimental
  inline def flatten[U, F >: E](inline defaultErr: F)(using
      @implicitNotFound("${T} is not an Option[${U}]")
      ev: T <:< Option[U]
  ): Result[U, F] = andThen(t => Result.fromOption(ev(t), defaultErr))

  /**
   * Flattens `Result[Result[U, F], E]` into `Result[U, E | F]`.
   */
  @experimental
  inline def flattenUnion[U, F](using
      @implicitNotFound("${T} is not a Result[${U}, ${F}]")
      ev: T <:< Result[U, F]
  ): Result[U, E | F] = andThenUnion(ev)

  /**
   * Flattens `Result[Option[U], E]` into `Result[U, E | F]` using a lazy error for `None`.
   */
  @experimental
  inline def flattenUnion[U, F](inline defaultErr: F)(using
      @implicitNotFound("${T} is not an Option[${U}]")
      ev: T <:< Option[U]
  ): Result[U, E | F] = andThenUnion(t => Result.fromOption(ev(t), defaultErr))

  /**
   * Applies `fok` if this is `Ok` or `ferr` if this is `Err`, returning the resulting `Result`.
   *
   * @law: Coproduct eliminator (`transform(fok, ferr) == fold(fok, ferr)`)
   */
  inline def transform[U, F](
      inline fok: T => Result[U, F],
      inline ferr: E => Result[U, F]
  ): Result[U, F] = fold(fok, ferr)

  /**
   * Inverts `Ok` and `Err`.
   *
   * @law: Coproduct symmetry (involution)
   * - `r.swap.swap == r`
   * - `r.map(f).swap == r.swap.mapErr(f)`
   */
  inline def swap: Result[E, T] = self match
    case o: Ok[T]  => new Err(o.value)
    case e: Err[E] => new Ok(e.err)

  /**
   * Applies `rf` to an `Err` value and returns its result, keeping an existing `Ok`.
   *
   * @law: ApplicativeError `handleErrorWith` / Dual Error Monad bind
   * - Left identity: `Err(e).handleErr(f) == f(e)`
   * - Right identity: `r.handleErr(Err(_)) == r`
   * - Associativity: `r.handleErr(f).handleErr(g) == r.handleErr(e => f(e).handleErr(g))`
   */
  inline def handleErr[U >: T, F](inline rf: E => Result[U, F]): Result[U, F] =
    self match
      case e: Err[E] => rf(e.err)
      case o: Ok[T]  => o

  /**
   * Flattens a nested `Ok` result (`joinOk` is analogous to `Either.joinRight`),
   * widening the error channel to `F >: E`.
   */
  @experimental
  inline def joinOk[U, F >: E](using
      @implicitNotFound("${T} is not a Result[${U}, ${F}]")
      ev: T <:< Result[U, F]
  ): Result[U, F] = andThen(ev)

  /**
   * Like [[joinOk]], but returns an exact union error type `E | F`.
   */
  @experimental
  inline def joinOkUnion[U, F](using
      @implicitNotFound("${T} is not a Result[${U}, ${F}]")
      ev: T <:< Result[U, F]
  ): Result[U, E | F] = andThenUnion(ev)

  /**
   * Flattens a nested `Err` result (`joinErr` is analogous to `Either.joinLeft`).
   *
   * @law: Dual Error Monad `join` (`r.mapErr(f).joinErr == r.handleErr(f)`)
   */
  inline def joinErr[U >: T, F](using
      @implicitNotFound("${E} is not a Result[${U}, ${F}]")
      ev: E <:< Result[U, F]
  ): Result[U, F] = handleErr(ev)

  /**
   * Returns this `Result` if `Ok`, or evaluates and returns `default` if `Err`.
   *
   * @law: Associative fallback (SemigroupK discarding left error)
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
   * Widens the error channel to `F >: E`; use [[zipUnion]] for an exact `E | F` union.
   * Use `a.toErr(List).product(b.toErr(List))` to collect both errors in input order.
   */
  @experimental
  def zip[U, F >: E](other: => Result[U, F]): Result[(T, U), F] =
    andThen(t => other.map(u => (t, u)))

  /**
   * Like [[zip]], but returns an exact union error type `E | F`.
   */
  @experimental
  def zipUnion[U, F](other: => Result[U, F]): Result[(T, U), E | F] =
    zip[U, E | F](other)

  /**
   * Fail-fast pair that records which side failed as `Left(e)` or `Right(f)`.
   *
   * @law: Associative traced fail-fast product (up to tuple & `Either` reassociation)
   */
  @experimental
  def andTrace[U, F](other: => Result[U, F]): Result[(T, U), Either[E, F]] =
    self match
      case e: Err[E] => new Err(Left(e.err))
      case o1: Ok[T] =>
        other match
          case e: Err[F] => new Err(Right(e.err))
          case o2: Ok[U] => new Ok((o1.value, o2.value))

  /**
   * Non-associative error-accumulating tuple cons requiring a `List[F]` tail.
   *
   * Marked `@experimental`: prefer [[product]] with a [[redef.typeclass.Semigroup]].
   */
  @experimental
  infix def cons[Ts <: Tuple, F >: E](
      tail: Result[Ts, List[F]]
  ): Result[T *: Ts, List[F]] =
    self match
      case o: Ok[T] => tail.map(o.value *: _)
      case e1: Err[E] =>
        tail match
          case e2: Err[List[F]] => new Err(e1.err :: e2.err)
          case _: Ok[Ts]        => new Err(e1.err :: Nil)

  /**
   * Returns the `Ok` value or evaluates `default` on `Err`.
   *
   * Inlined at the call site to avoid `Function0` allocation and primitive return boxing.
   *
   * @law: Coproduct eliminator (`getOrElse(d) == fold(identity, _ => d)`)
   */
  inline def getOrElse[U >: T](inline default: U): U = self match
    case o: Ok[T] => o.value
    case _        => default

  /**
   * Returns the `Ok` value, or computes a fallback from the `Err` value.
   *
   * Analogous to Cats `Validated.valueOr`.
   *
   * @law: Coproduct eliminator (`getOr(f) == fold(identity, f)`)
   */
  inline def getOr[U >: T](inline f: E => U): U = fold(t => t, f)

  /**
   * Eliminates `Result[T, E]` by applying `fok` to `Ok` or `ferr` to `Err`.
   *
   * Inlined at the call site to avoid `Function1` dispatch and primitive return boxing.
   *
   * @law: Coproduct eliminator (universal property of `T + E`)
   * - `Ok(t).fold(fok, ferr) == fok(t)`
   * - `Err(e).fold(fok, ferr) == ferr(e)`
   * - `r.fold(Ok(_), Err(_)) == r`
   */
  inline def fold[O](inline fok: T => O, inline ferr: E => O): O = self match
    case o: Ok[T]  => fok(o.value)
    case e: Err[E] => ferr(e.err)

  /**
   * Unwraps `Ok`, or returns `null` on `Err`.
   *
   * Marked `@experimental`: conflates `Ok(null)` with `Err(_)`, so it does not preserve
   * coproduct injections.
   */
  @experimental
  inline def orNull: T | Null = getOrElse(null)

  /** Converts to the exact target `V`. Only explicit projections can discard a named error. */
  inline def to[V](using projection: FromResult.Projection[Result[T, E], V]): V = projection(self)

  /**
   * Projects `Ok(t)` to `Some(t)` and `Err(_)` to `None`.
   *
   * @law: Natural transformation (`Result[_, E] ~> Option`)
   * - `r.map(f).toOption == r.toOption.map(f)`
   */
  inline def toOption: Option[T] = self match
    case o: Ok[T] => Some(o.value)
    case _        => None

  /** Keep the success box and discard any error, including its reason. */
  def toMaybe: Maybe[T] = self match
    case o: Ok[T]  => o
    case _: Err[E] => Maybe.empty

  /**
   * Projects `Err(e)` to `Some(e)` and `Ok(_)` to `None`.
   *
   * @law: Natural transformation (`Result[T, _] ~> Option`)
   * - `r.mapErr(f).errOption == r.errOption.map(f)`
   */
  inline def errOption: Option[E] = self match
    case e: Err[E] => Some(e.err)
    case _         => None

  /**
   * Converts `Result[T, E]` to `scala.Either[E, T]` for fail-fast monadic workflows.
   *
   * @law: Natural isomorphism with `Either[E, T]`
   * - `Result.fromEither(r.toEither) == r`
   * - `r.map(f).toEither == r.toEither.map(f)`
   * - `r.mapErr(g).toEither == r.toEither.left.map(g)`
   */
  inline def toEither: Either[E, T] = self match
    case o: Ok[T]  => Right(o.value)
    case e: Err[E] => Left(e.err)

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
   * @law: Natural transformation (`Result[_, E] ~> Seq`)
   * - `r.map(f).toSeq == r.toSeq.map(f)`
   */
  inline def toSeq: Seq[T] = self match
    case o: Ok[T] => Seq(o.value)
    case _        => Seq.empty

object Result:
  export Maybe.{isEmpty, isDefined, nonEmpty, fold, filter, filterNot, withFilter, collect, unzip, toList, toResult}

  // Only lossless adapters participate in `into` lookup by default.
  given eitherToResult: [T, E] => ToResult[T, E, Either[E, T]] = Result.fromEither(_)
  given eitherFromResult: [T, E] => FromResult[T, E, Either[E, T]] = _.toEither
  given optionToMaybe: [T] => ToMaybe[T, Option[T]] = _.toMaybe
  given optionFromMaybe: [T] => FromMaybe[T, Option[T]] = _.toOption
  given booleanToResult: ToResult[Unit, Unit, Boolean] =
    case true  => Ok.unit
    case false => Err.unit

  // A bare Ok has error type Nothing. Both operands can widen to the Null channel.
  given [A, B] => CanEqual[A, B] => CanEqual[Maybe[A], Maybe[B]] = CanEqual.derived

  object Ok:
    /** Shared `Ok(())` value for unit-returning results. */
    final val unit: Result[Unit, Nothing] = Result.Ok(())

  object Err:
    /** Shared `Err(())` value for unit-error results. */
    final val unit: Result[Nothing, Unit] = Result.Err(())

  extension [T](ok: Ok[T])
    /** Unwraps the contained `Ok` value. */
    inline def intoOk: T = ok.value

  extension [E](err: Err[E])
    /** Unwraps the contained `Err` value. */
    inline def intoErr: E = err.err

  /**
   * Lifts a value into `Ok`.
   *
   * @law: Applicative `pure`
   */
  inline def ok[T, E](value: T): Result[T, E] = new Ok(value)

  /**
   * Lifts an error into `Err`.
   *
   * @law: ApplicativeError `raiseError`
   */
  inline def err[T, E](err: E): Result[T, E] = new Err(err)

  /**
   * Equivalent to `a.map2(b)(f)`. Evaluates both inputs and calls `f` only on two successes.
   *
   * Two failures combine via [[redef.typeclass.Semigroup]] in left-to-right order.
   *
   * For two independent checks with individual errors, use `Result.map2(a.toErr(List), b.toErr(List))(f)`
   * instead of opening an accumulation scope just to read both values.
   *
   * @law: Applicative `map2` (`Result.map2(a, b)(f) == a.product(b).map(f)`)
   */
  inline def map2[A, B, R, E: Semigroup](a: Result[A, E], b: Result[B, E])(inline f: (A, B) => R): Result[R, E] =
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

  /** Accepts a result unchanged or adapts a source such as `Either` at this parameter only. */
  inline def from[T, E](value: into[Result[T, E]]): Result[T, E] = value

  /**
   * Converts a standard `Either[E, T]` into `Result[T, E]`.
   *
   * @law: Natural isomorphism with `Either[E, T]`
   * - `Result.fromEither(r.toEither) == r`
   * - `Result.fromEither(e).toEither == e`
   */
  inline def fromEither[T, E](either: Either[E, T]): Result[T, E] = either match
    case Right(t) => new Ok(t)
    case Left(e)  => new Err(e)

  /**
   * Converts an `Option[T]` into `Result[T, E]`, evaluating `ifNone` only when `None`.
   *
   * @law: Natural transformation (for a fixed pure `ifNone`)
   * - `Result.fromOption(opt.map(f), e) == Result.fromOption(opt, e).map(f)`
   */
  inline def fromOption[T, E](option: Option[T], inline ifNone: E): Result[T, E] = option match
    case Some(t) => new Ok(t)
    case None    => new Err(ifNone)

  // Import-free syntax for fail-fast scopes. Only the label carries permission to exit.
  //
  // Callers can write `Result { a.ok + b.ok }` with **no extra imports**, while keeping the raw
  // `boundary.Label[Result[T, E]]` directly in scope so `@tailrec` via `Result.break`
  // works with zero wrapper allocation and full capture-checking protection.
  /**
   * Stateless syntax witness passed implicitly into [[Result.apply]] and [[Result.task]].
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

  private val evalOps = new EvalOps()


  // Stateless syntax witness passed implicitly into [[Result.unfold]].
  //
  // Enables zero-allocation unboxed CPS elimination of direct-style `Result` pipelines:
  // both `onOk` and `onErr` run directly on unboxed primitives without allocating an
  // intermediate `Ok` / `Err` wrapper at the end of the pipeline.
  /**
   * Runs the selected handler after `body` and its `finally` blocks finish.
   * If you already have a result `r`, use `r.fold(onOk, onErr)` instead of opening a scope for `r.ok`.
   * Success needs no intermediate `Ok`. On failure, `.ok` exits with the existing `Err`.
   * The label selects the error type. The handler never participates in implicit search.
   *
   * Unboxed CPS eliminator (`UnfoldOps`)
   *
   * @law: Coproduct eliminator (`Result.unfold(f, g)(body) == Result(body).fold(f, g)`)**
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
    def apply[T, E, R](
        onOk: T => R,
        onErr: E => R
    )(body: (boundary.Label[Err[E]], EvalOps) ?=> T): R =
      val error = boundary[Err[E]]: label ?=>
        return onOk(body(using label, evalOps))
      onErr(error.err)

    /** Exit the nearest compatible fail-fast scope with `Err(error)`. */
    inline def raise[E](inline error: E)(using label: boundary.Label[Err[E]]): Nothing =
      Result.raise(error)

  /**
   * Direct-style **fail-fast** scope: short-circuits on the first `Err`.
   *
   * [[EvalOps]] supplies `.ok`, `.bind`, and `.check` without imports. Keep callbacks
   * that use these exits inside the block. Enable capture checking in callers. The
   * non-inline body lets Scala reject saved callbacks. Put `@tailrec` loops inside it.
   *
   * For a single dependent step, use `a.andThen(next)`. To combine errors from two
   * independent checks, use `a.map2(b)(f)` instead of reading `.ok` in this block.
   *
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
  def apply[T, E](
      body: (boundary.Label[Result[T, E]], EvalOps) ?=> T
  ): Result[T, E] =
    boundary[Result[T, E]]: label ?=>
      Ok(body(using label, evalOps))

  /**
   * Direct-style **fail-fast** scope for `Unit`-returning computations, returning the
   * shared [[Ok.unit]] on success.
   *
   * For two steps that return `Result[Unit, E]`, `first.andThen(_ => second())`
   * skips `second()` on failure without opening a scope.
   */
  def task[E](
      body: (boundary.Label[Result[Unit, E]], EvalOps) ?=> Unit
  ): Result[Unit, E] =
    boundary[Result[Unit, E]]: label ?=>
      body(using label, evalOps)
      Ok.unit

  /** Immediately exits the enclosing `Result` scope with `Err(error)` (fail-fast). */
  inline def raise[E](using label: boundary.Label[Err[E]])(inline error: E): Nothing =
    boundary.break(new Err(error))

  /** Immediately exits the enclosing `Result` scope with a complete `Result` (fail-fast). */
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

    /** Immediately exits the enclosing `Result` scope with a complete `Result`. */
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
   * For two checks that always run before you read either value, prefer `a.map2(b)(f)`.
   * For individual errors, `a.toErr(List).map2(b.toErr(List))(f)` collects them in a list.
   * To preserve a custom factory, use `a.toErr(factory).map2(b.toErr(factory))(f)` with
   * the same [[redef.typeclass.Semigroup]] as the block.
   *
   * Keep the block for conditional checks and intermediate reads. Its [[accumulate.Accumulator]]
   * supplies `.acc` for an existing error type `E` and `.accErr` to lift one error via
   * `scala.collection.Factory[E0, E]`. Both register checks in execution order.
   * A handle's `.toOption` inspects just that check. If any check failed, `.ok` exits
   * with all errors so far and skips later checks. The block also checks for errors at the end.
   *
   * Enable `-language:experimental.captureChecking` in the calling project. Keep handles
   * and callbacks that use them inside the block. Without capture checking, a saved
   * callback can call `.ok` after its boundary has closed and throw an uncaught
   * `scala.util.boundary.Break`. There is no runtime lifetime check.
   *
   * Here, a missing name does not prevent the consent check when the age is known:
   *
   * ```scala
   * import redef.data.Result
   *
   * @scala.annotation.experimental
   * def register(name: Result[String, String], age: Result[Int, String], consent: Boolean) =
   *   Result.accumulate[(String, Int), List[String]]:
   *     val n = name.accErr
   *     val a = age.accErr
   *     if a.toOption.exists(_ < 18) then
   *       Result.accumulate.ensure(consent, List("missing consent"))
   *     (n.ok, a.ok)
   * // register(Result.err("missing name"), Result.ok(16), false)
   * // Err(List("missing name", "missing consent"))
   * ```
   */
  @experimental
  object accumulate:

    /**
     * Scoped error-accumulation capability provided by [[accumulate.apply]].
     *
     * Owns the exit label and starts a [[redef.typeclass.Semigroup.Builder]] on the third error.
     *
     * Member extensions `.acc` and `.accErr` are resolved automatically inside the scope with
     * **no extra imports**.
     */
    final class Accumulator[E] private[accumulate] (
        private val label: boundary.Label[Err[E]],
        private val semigroup: E is Semigroup
    ) extends caps.Stateful:
      self: Accumulator[E]^ =>

      /** A deferred check owned by this accumulator. Reuses the checked `Result`. */
      opaque type Acc[+A] = Result[A, E]

      extension [A](handle: Acc[A])
        /** Observes this check alone, even if other checks failed. */
        def toOption: Option[A] = handle.toOption

        /** Checkpoints the originating block, even when read inside another block. */
        def ok: A =
          checkpoint()
          handle match
            case Ok(value) => value
            case e: Err[E] => boundary.break(e)(using label)

      private var state: Int = 0 // 0 = empty, 1 = single Err, 2 = two errors (deferred combine), 3 = builder active
      private var firstErr: Err[E] | Null = null
      private var secondErr: Err[E] | Null = null
      private var builder: Semigroup.Builder[E] | Null = null

      /** Records an error into this accumulator without exiting immediately. */
      update def record(e: E): Unit = recordExisting(new Err(e))

      private update def recordExisting(err: Err[E]): Unit =
        val s = state
        if s == 0 then
          state = 1
          firstErr = err
        else if s == 1 then
          state = 2
          secondErr = err
        else if s == 2 then
          val b = semigroup.newBuilder(firstErr.nn.err)
          b.addOne(secondErr.nn.err)
          b.addOne(err.err)
          builder = b
          firstErr = null
          secondErr = null
          state = 3
        else
          builder.nn.addOne(err.err)

      /** Records `error` (evaluated lazily) when `test` is `false`, without exiting immediately. */
      update def ensure(test: Boolean, error: => E): Unit =
        if !test then record(error)

      /** Exits the enclosing `Result.accumulate` scope with all errors recorded so far, if any. */
      private[accumulate] def checkpoint(): Unit =
        if state != 0 then
          val failure =
            if state == 1 then firstErr.nn
            else if state == 2 then new Err(semigroup.combine(firstErr.nn.err, secondErr.nn.err))
            else new Err(builder.nn.result())
          boundary.break(failure)(using label)

      extension [A](result: Result[A, E])
        /** Records a failure once without exiting. */
        update def acc: Acc[A] =
          result match
            case e: Err[E] => recordExisting(e)
            case Ok(_) => ()
          result

      extension [A, E0](result: Result[A, E0])
        /**
         * Equivalent to `result.toErr(factory).acc`. Register independent checks before reading `.ok`.
         * If `a` fails, `a.accErr.ok + b.accErr.ok` skips the registration of `b`.
         * Use `a.toErr(factory).map2(b.toErr(factory))(_ + _)` to include both errors.
         */
        update def accErr(using factory: Factory[E0, E]): Acc[A] = result.toErr(factory).acc

    /**
     * Runs `body` in an error-accumulating direct-style scope backed by `E is Semigroup`.
     *
     * Keep both `apply` and `body` non-inline so capture checking can reject escaping callbacks.
     *
     * If any error was recorded during `body` (even without calling `.ok`), returns the
     * combined `Err`; otherwise returns `Ok(result)`.
     */
    def apply[T, E: Semigroup as sg](
        body: Accumulator[E]^ ?=> T
    ): Result[T, E] =
      boundary[Result[T, E]]: label ?=>
        val acc: Accumulator[E]^ = new Accumulator[E](label, sg)
        val result = body(using acc)
        acc.checkpoint()
        Ok(result)

    /** Records an error into the enclosing [[Accumulator]] without exiting immediately. */
    def record[E](error: E)(using acc: Accumulator[E]^): Unit =
      acc.record(error)

    /** Records `error` (evaluated lazily) when `test` is `false`, without exiting immediately. */
    def ensure[E](test: Boolean, error: => E)(using acc: Accumulator[E]^): Unit =
      acc.ensure(test, error)

  /**
   * Lifts two `Equiv` instances onto `Result[T, E]` without changing standard equality or hashing.
   *
   * @law: Equivalence relation (reflexive, symmetric, transitive)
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
  protected[redef] trait TraverseBuilder[CC[_], T] extends caps.Pure:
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
   * Traverses `inputs` once in order, accumulating all errors via [[redef.typeclass.Semigroup]]
   * or returning `Ok(values)` when every step succeeds.
   *
   * Prefer `traverse` to a left fold with `map2` over many checks. The built-in `List`
   * builder avoids copying the growing error list at each step. For individual errors,
   * [[Result.traverseAll]] collects them directly without a singleton list per failure.
   *
   * Preserves the input collection shape for any `Iterable` with a `scala.collection.Factory`
   * (e.g. `List`, `Vector`, `Seq`, `Set`, `ArraySeq`, `LazyList`), and materializes single-pass
   * `Iterator` / `IterableOnce` inputs into `List`. Accepts capability-capturing iterables
   * (`CC[A]^`) since `inputs` is consumed strictly within this call.
   *
   * @law: Applicative Traverse (accumulating)
   * - For ordered sequences, this is an accumulating applicative traversal.
   * - Identity: `traverse(xs)(Ok(_)) == Ok(xs)` (for shape-preserving `Iterable` inputs)
   * - Chunk homomorphism: For sequences, combining `traverse(xs)(f)` and `traverse(ys)(f)` with `++` on successes
   *   and `sg.combine` on errors equals `traverse(xs ++ ys)(f)`. Set union can remove inputs.
   */
  def traverse[CC[X] <: IterableOnce[X], A, T, E](inputs: CC[A]^)(f: A => Result[T, E])(using
      B: TraverseBuilder[CC, T],
      sg: E is Semigroup
  ): Result[B.Out, E] =
    val values = B.newBuilder(inputs.knownSize)
    var errState = 0 // 0 = no error, 1 = single Err reused, 2 = two errors, 3 = builder active
    var firstErr: Err[E] | Null = null
    var secondErr: Err[E] | Null = null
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
            secondErr = e
            errState = 2
          else if errState == 2 then
            val b = sg.newBuilder(firstErr.nn.err)
            b.addOne(secondErr.nn.err)
            b.addOne(e.err)
            errBuilder = b
            firstErr = null
            secondErr = null
            errState = 3
          else
            errBuilder.nn.addOne(e.err)
    if errState == 0 then Ok(values.result())
    else if errState == 1 then firstErr.nn
    else if errState == 2 then new Err(sg.combine(firstErr.nn.err, secondErr.nn.err))
    else new Err(errBuilder.nn.result())

  /**
   * Sequences a collection of `Result`s, accumulating all errors via [[redef.typeclass.Semigroup]]
   * and preserving the collection shape for `Iterable` inputs.
   *
   * For a list of inputs, `Result.traverse(xs)(check)` avoids the intermediate list
   * in `Result.sequence(xs.map(check))`.
   *
   * @law: Applicative Traverse (`sequence == traverse(_)(identity)`)
   */
  def sequence[CC[X] <: IterableOnce[X], T, E](inputs: CC[Result[T, E]]^)(using
      B: TraverseBuilder[CC, T],
      sg: E is Semigroup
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
   * - Sequences keep duplicate errors in encounter order. A set keeps only distinct errors.
   *
   * @law: Applicative Traverse (over the target collection's free Semigroup)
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
     * @law: Coproduct eliminator (codiagonal `∇: A + A -> A`, `r.merge == r.fold(identity, identity)`)
     */
    inline def merge: A = r.fold(a => a, e => e)

  /** Opt-in conversions and boxed payload equality wrappers. */
  object Conversions:

    extension [T](option: Option[T])
      /**
       * Converts `Option[T]` to `Result[T, E]`, evaluating `error` only on `None`.
       *
       * @law: Natural transformation (for a fixed pure `error`)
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
     *
     * - `Double.NaN` and `Float.NaN` are reflexive (`Boxed(Ok(Double.NaN)) == Boxed(Ok(Double.NaN))`)
     * - `+0.0` and `-0.0` remain distinct
     * - Widened numeric types (e.g. `1`, `1L`, `1.0`) preserve transitive hash-table keys
     */
    object BoxedEquality:

      def samePayload(x: Any, y: Any): Boolean =
        Objects.equals(x.asInstanceOf[AnyRef | Null], y.asInstanceOf[AnyRef | Null])

      final class BoxedResult[+T, +E](val result: Result[T, E]) derives CanEqual:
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

/** An adapter for both [[Result.to]] and parameters of type `into[V]`. */
trait FromResult[-T, -E, V]
    extends Conversion[Result[T, E], into[V]], FromResult.Projection[Result[T, E], V]:
  override def apply(result: Result[T, E]): V

object FromResult:

  /**
   * Explicit `.to[V]` does not require an implicit conversion. Keep `V` invariant so a
   * projection to `Maybe[T]` cannot erase an error when widening to `Result[T, E | Null]`.
   */
  trait Projection[-R <: Result[?, ?], V]:
    def apply(result: R): V

  given widenResult: [T, E] => Projection[Result[T, E], Result[T, E]] = r => r

  // For a Maybe, widening and the lossless Option adapter already cover these targets.
  given maybeFromResult: [T, E] => NotGiven[E <:< Null] => Projection[Result[T, E], Maybe[T]] = _.toMaybe

  /**
   * Converts `Result[T, E]` into `Option[T]`.
   *
   * @law: Natural transformation (`Result[_, E] ~> Option`)
   */
  given optionFromResult: [T, E] => NotGiven[E <:< Null] => Projection[Result[T, E], Option[T]] = _.toOption

  /**
   * Converts `Result[T, E]` into `Seq[T]`.
   *
   * @law: Natural transformation (`Result[_, E] ~> Seq`)
   */
  given seqFromResult: [T, E] => Projection[Result[T, E], Seq[T]] = _.toSeq

end FromResult

/**
 * Type class converting a value of type `V` into `Result[T, E]`.
 *
 * Used by [[Result.from]].
 */
trait ToResult[+T, +E, -V] extends Conversion[V, into[Result[T, E]]]:
  override def apply(value: V): Result[T, E]
