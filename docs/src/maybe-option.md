# Choosing between `Maybe` and `scala.Option`

`Maybe[A]` is `Result[A, Null]`. Assignments in either direction need no conversion.
Use `Ok` for presence and `Err(null)` for absence.

## Comparison

| State | `Maybe` | `scala.Option` |
| --- | --- | --- |
| Empty | `Maybe.empty` | `None` |
| Present | `Ok(x)` | `Some(x)` |
| Present null | `Ok(null)` | `Some(null)` |
| Normalize nullable input | `Maybe(x)` | `Option(x)` |

```scala
import redef.data.{Maybe, Ok}

val missing: Maybe[Int] = Maybe.empty
val nested: Maybe[Maybe[Int]] = Ok(missing)
assert(nested.map(_.toOption).toOption == Some(None))
```

Recompile callers. Replace `Optional` with `Maybe`, `Just` and `Present` with `Ok`, and `.?` with `.ok`.
Replace bare `null` with `Maybe.empty` and `case null`
with `case Err(_)`. Use `m.contains(x)` instead of `m == x`
to compare a payload under strict equality.

## How `Maybe` uses null

`Maybe` has two actual states:

```scala
type Maybe[+A] = Result[A, Null]
```

Compile with `-Yexplicit-nulls`. `Maybe.empty[A]` returns a shared `Err(null)`. `Maybe(value)` drops a null argument. `Ok(value)` and `map` preserve a null payload.

```scala
import redef.data.Maybe

def normalize(raw: String | Null): Maybe[String] =
  Maybe(raw)

val label = normalize("  admin ")
  .map(_.trim)
  .filter(_.nonEmpty)
  .getOrElse("anonymous")
```

`Maybe` inherits `IterableOnce` from `Result`. Its iterator yields zero or one element.

Prefer `Maybe(value)` over direct `Ok(value)` at a nullable boundary.
The factory normalizes null to the empty state. Direct construction skips that
policy, and its payload type can itself admit `Null`. Avoid that ambiguous case
at nullable boundaries.

The `Ok` encoding has one advantage over a bare `A | Null`:
an outer empty `Maybe[Maybe[A]]` can be distinguished from an outer present
value containing an empty inner `Maybe[A]`. A bare nested nullable union has
only one `null` state. Each `Ok` adds one box. Each read removes one layer.

Convert to the standard type before leaving the narrow internal area:

```scala
import redef.data.toMaybe

assert(Some(null).toMaybe.toOption == Some(null))
```

On the JVM, use `import redef.data.unsafe.*` to enable `Maybe.get` and `Maybe.toTry`. On empty input, `get` throws `NoSuchElementException`.
The experimental `toTry` creates a distinct exception for each empty conversion.
Use `fold`, `getOrElse`, or `toResult` on all platforms. `toResult` now returns `Err(null)` for empty input. Use `withErr(())` for the old `Result[A, Unit]` contract.

## `Maybe` is a `Result` with no error reason

`toResult` returns the same value. For other error types, `toMaybe` keeps each
success box and discards the error reason. Use `withErr` to supply a new reason.

```scala
import redef.data.{Maybe, Ok, Result}

val count: Maybe[Int] = Ok(2)
val result: Result[Int, String] = count.withErr("missing count")
val back: Maybe[Int] = result.toMaybe
val absent: Maybe[Int] = Maybe.empty
val total: Result[Int, List[String]] =
  count.withErr(List("missing count")).map2(absent.withErr(List("missing offset")))(_ + _)
// Err(List("missing offset"))
```

Give each input a reason before `map2`. If you call `withErr` only on the combined
`Maybe`, you cannot tell which input was empty.

`withErr(reason)` replaces only a failure. `withOk(value)` replaces only a success.
Each evaluates the replacement only on the selected branch. Without a value argument,
`withErr[E]` and `withOk[A]` widen the corresponding type and keep the original box.

`andThen` can widen the error type. Give the result a `Maybe[A]` annotation
when only absence is valid. Scala then rejects a step that returns a named error.

## Accept conversions at `into` parameters

`Result.from` and `Maybe.from` accept `scala.Conversion.into` parameters. An input that
already has the target type passes through unchanged. The default adapters convert
`Either[E, A]` to and from `Result[A, E]`, and `Option[A]` to and from `Maybe[A]`.
They do not change ordinary assignments or require `scala.language.implicitConversions`.

```scala
import scala.Conversion.into
import redef.data.{Maybe, Result}

def read(value: into[Option[Int]]): Option[Int] = value
val count = Maybe.from(Some(2))
val original = read(count) // Some(2)
val missing = Maybe.from(None) // Err(null)
val presentNull = Maybe.from(Some(null)) // Ok(null)
val parsed = Result.from(Left("invalid"): Either[String, Int])
val reason = parsed.to[Either[String, Int]] // Left("invalid")
val widened = parsed.to[Result[Int, String | Null]] // Err("invalid")
val discarded = parsed.to[Maybe[Int]] // Err(null)
```

Widening preserves the original error. Use `parsed.toMaybe` or `parsed.to[Maybe[Int]]`
to discard the reason explicitly. `Maybe.from(parsed)` and `read(parsed)` fail to compile
even with `import redef.data.FromResult.given`. Use `Maybe(value)` for nullable input.

Define a `ToResult[A, E, Source]` or `FromResult[A, E, Target]` given for a custom adapter.
`ToMaybe[A, Source]` and `FromMaybe[A, Target]` specialize those types to `E = Null`.
`FromResult` and `FromMaybe` require an exact target type. They work with `.to[Target]`
and `into[Target]`. For `.to[Target]` alone, use `FromResult.Projection[Result[A, E], Target]`.
The built-in projections to `Maybe`, `Option` and `Seq` use this interface when they discard errors.

Put the given in scope at the call site. `Result.from` now takes only the success and
error type arguments. Replace `Result.from[A, E, Source](x)(using adapter)` with
`adapter(x)` to select one adapter explicitly.

## Choose between dependent and independent checks

For `m: Maybe[A]` and `r = m.toResult`, both types support `andThen`,
`fold(onSuccess, onError)`, `mapErr` and `withErr`. The optional also accepts
`fold(ifEmpty)(onSuccess)`. Use `m.filter(p)` or `r.ensure(null)(p)` to reject a value.
Both `contains` methods skip the comparison argument on failure.

`m.withFilter(p)` delays the guard until `map`, `flatMap` or `foreach` uses the view.
Each use tests the present value again. Empty inputs skip every guard. Chained guards
stop at the first rejection.

`maybe { m.ok }` and `Result { r.ok }` exit their respective scopes on failure.
Inside `Result`, `.ok` preserves the original error. Use `m.withErr(reason).ok`
to give an empty optional a reason before exiting a `Result` block.
Enable `-language:experimental.captureChecking` in callers. Keep callbacks and guards
that use `.ok` inside the block. Put tail-recursive loops inside the block too.

For two independent `Maybe` values, use `a.map2(b)(f)` to compute a value or `a.product(b)`
to keep the pair. For a collection, use `Result.sequence`. Two absences still give
`Err(null)`. A present null counts as a success.

The choice matters when the second input takes work. `a.map2(loadB())(f)` and
`a.product(loadB())` call `loadB()` even if `a` is empty. To skip that call on absence,
use `a.andThen(x => loadB().map(y => f(x, y)))` or `maybe { f(a.ok, loadB().ok) }`.

`flatMap`, `flatten`, `joinOk`, `zip`, their `Union` variants and `andTrace` are experimental.
This includes multi-generator `for` expressions on `Maybe`, which call `Result.flatMap`.
The `Result.zip` method skips its right argument on failure. The generic `Zip` type class
takes both inputs by value. Migrate calls by behavior:

| Previous call | New call | Failure behavior |
| --- | --- | --- |
| `and` / `andUnion` | `zip` / `zipUnion` | Return the first error. |
| List-accumulating `zip` / `zipUnion` | `a.toErr(List).product(b.toErr(List))` | Evaluate both inputs and return errors in input order. |

`Result.accumulate` checks for errors at `.ok` and block completion. To skip a dependent
step after validation fails, put that step in `andThen` after the block.

## Why `Option` remains the default

`Option[A]` is a sealed standard library type. Its values are `Some[A]` and
`None`, and the compiler and library know that complete shape. The
[official API](https://www.scala-lang.org/api/current/scala/Option.html) supports
transformation, filtering, folding, pattern matching, simple and guarded
comprehensions, iteration, and conversion to other standard types.
Its `get` method throws `NoSuchElementException` for `None`, but the method's
standard signature does not name that exception. Prefer the total alternatives
for expected absence.

Use it for application models, library interfaces, collection elements,
configuration, parsing, and lookups where absence is expected and needs no
explanation:

```scala
def findUser(id: UserId): Option[User] =
  users.get(id)

val displayName = findUser(id)
  .map(_.displayName)
  .filter(_.nonEmpty)
  .getOrElse("anonymous")
```

At a nullable boundary, [`Option.apply`](https://github.com/scala/scala3/blob/3.8.4/library/src/scala/Option.scala)
maps null to `None` and every other argument to `Some`. Constructing
`Some(null)` directly remains a different operation when the payload type
allows `Null`, so use `Option(nullableValue)` when normalization is intended.
With [explicit nulls](https://docs.scala-lang.org/scala3/reference/experimental/explicit-nulls.html),
reference types are non-nullable unless `Null` is named in the type. This
prevents a raw null from being used as either `Option[A]` or `Maybe[A]`.

The standard library also supplies
[`scala.jdk.OptionConverters`](https://github.com/scala/scala3/blob/3.8.4/library/src/scala/jdk/OptionConverters.scala)
for conversions to and from Java `Optional` and its primitive variants. Custom
`Maybe` values can use `toOption` before calling those converters.

## Migrating to SIP-84

[SIP-84](https://github.com/scala/improvement-proposals/pull/140) is still a draft.
Use `Ok` for both constructors and patterns. No import rename is necessary.

```scala
import redef.data.{Ok, Maybe, maybe}

def sum(a: Maybe[Int], b: Maybe[Int]): Maybe[Int] =
  maybe { a.ok + b.ok }

val missing: Maybe[String] = Maybe.empty
val nested: Maybe[Maybe[String]] = Ok(missing)
val presentNull: Maybe[String | Null] = Ok(null)
```

When the [compiler implementation](https://github.com/scala/scala3/pull/26956) is available, check its final syntax and remove the library imports.
For simple type positions, find `\bMaybe\[([A-Za-z_]\w*)\](?!\s*\()` and replace with `$1?`.
Review matches before replacing. Skip term calls and unrelated types such as `java.util.Optional`.
Rewrite compound types by hand: `Maybe[List[A]]` becomes `List[A]?`,
`Maybe[A | Null]` becomes `(A | Null)?`, and `Maybe[Maybe[A]]` becomes `(A?)?`.
Change `a.ok` to `a?`. The example becomes `def sum(a: Int?, b: Int?): Int? = maybe { a? + b? }`.

The library differs from the [draft](https://github.com/odersky/improvement-proposals/blob/error-handling/error-handling.md) in these ways:

- Stock Scala lacks [automatic adaptation](https://contributors.scala-lang.org/t/7533/106). Use `Ok(x)` for a value, `Maybe(x)` for nullable input, and `m.orNull` to return nullable data. The last operation loses the distinction between empty and present null.
- Each present value has a box. Avoid `copy`, `Product` and assumptions about [hash keys](product-equality.md) after widening to `Any`. The draft can erase the box.
- The library boxes absence as `Err(null)`. Review `Maybe.empty` and pattern matches against the final compiler rules before migration.
- Stock Scala cannot use `Maybe[A]` directly as a custom extractor result. Match a typed optional with both cases:

```scala
import redef.data.{Err, Ok, Maybe}

def readMaybe[A](m: Maybe[A]): Option[A] = m match
  case Ok(a)  => Some(a)
  case Err(_) => None
```

## Decision guide

- Use `scala.Option[A]` for almost all optional values, especially in public
  APIs and code shared with other Scala libraries.
- Use `Maybe[A]` for SIP-84-style code with explicit nulls.
  Adapt it to `Option` at the boundary.
- Use `Either`, `Result`, or another error type when the caller needs to know
  why a value is missing. Neither optional type records a reason.
  The [Scala error handling guide](https://docs.scala-lang.org/scala3/book/fp-functional-error-handling.html)
  makes the same distinction between absence and a returned failure value.
