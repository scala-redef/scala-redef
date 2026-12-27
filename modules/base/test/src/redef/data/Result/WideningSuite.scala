package redef.testing

import redef.data.{Err, Ok, Result}
import utest.*

object ResultWideningSuite extends TestSuite:
  private sealed trait Domain derives CanEqual
  private case object Parse extends Domain
  private case object Lookup extends Domain

  val tests = Tests:
    test("infer widened supertype on base ops and exact union on *Union ops"):
      val source: Result[Int, Parse.type] = Ok(1)
      val failed: Result[Int, Parse.type] = Err(Parse)
      val next: Result[Int, Lookup.type] = Err(Lookup)
      val nested: Result[Result[Int, Lookup.type], Parse.type] = Ok(next)
      val missing: Result[Option[Int], Parse.type] = Ok(None)

      // Base ops widen to the common supertype (Domain) without an expected type.
      val widenedChained = source.andThen(_ => next)
      val widenedViaFor = for x <- source; y <- next yield x + y
      val widenedEnsure = source.ensure(Lookup)(_ < 0)
      val widenedEnsureOr = source.ensureOr(_ => Lookup)(_ < 0)
      val widenedFiltered = source.filterOrElse(_ < 0, Lookup)
      val widenedJoined = nested.joinOk
      val widenedFlat = nested.flatten
      val widenedRequired = missing.flatten(Lookup)
      val widenedAnd = failed.and(next)
      val widenedPair = failed.zip(next)
      val widenedList: List[Result[Int, Domain]] = List(
        widenedChained,
        widenedViaFor,
        widenedEnsure,
        widenedEnsureOr,
        widenedFiltered,
        widenedJoined,
        widenedFlat,
        widenedRequired
      )

      // *Union ops preserve exact reachable union errors without an expected type.
      val chained = source.andThenUnion(_ => next)
      val chainedAgain = chained.andThenUnion(_ => Ok(2))
      val bound = source.flatMapUnion(_ => next)
      val ensured = source.ensureUnion(Lookup)(_ < 0)
      val ensuredOr = source.ensureOrUnion(_ => Lookup)(_ < 0)
      val filtered = source.filterOrElseUnion(_ < 0, Lookup)
      val joined = nested.joinOkUnion
      val flat = nested.flattenUnion
      val required = missing.flattenUnion(Lookup)
      val anded = failed.andUnion(next)
      val pair = failed.zipUnion(next)
      val replaced = failed.orElse(next)
      val recovered = failed.orElse(Ok(2))
      type Both = Parse.type | Lookup.type
      val mixed: Result[Int, Both] = chained.andThen(_ => Ok(2))
      val results: List[Result[Int, Both]] =
        List(chained, chainedAgain, mixed, bound, ensured, ensuredOr, filtered, joined, flat, required)
      val paired: Result[(Int, Int), Both] = anded
      val errors: Result[(Int, Int), List[Both]] = pair
      val fallback: Result[Int, Lookup.type] = replaced
      val pure: Result[Int, Nothing] = recovered
      assert(
        widenedList.forall(_ == next),
        widenedAnd == Err(Parse),
        widenedPair == Err(List(Parse, Lookup)),
        results.forall(_ == next),
        paired == Err(Parse),
        errors == Err(List(Parse, Lookup)),
        fallback == next,
        pure == Ok(2)
      )
