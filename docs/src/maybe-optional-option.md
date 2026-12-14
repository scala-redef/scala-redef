# Choosing between `Maybe`, `Optional`, and `scala.Option`

The three types do not represent the same set of states. In the current
implementation, `scala.Option[A]` and `Optional[A]` can be present or empty.
`Maybe[A]` has a constructible present state only. Use `scala.Option` for
ordinary optional data. Reserve `Optional` for a small, measured internal path
where a `null` empty value is an accepted representation. Do not use the
current `Maybe` to model absence.

## Comparison

| Question                             | `Maybe[A]`                                                                              | `Optional[A]`                                                                                                                            | `scala.Option[A]`                                                                        |
| ------------------------------------ | --------------------------------------------------------------------------------------- | ---------------------------------------------------------------------------------------------------------------------------------------- | ---------------------------------------------------------------------------------------- |
| What does it model?                  | A wrapped value, despite the name                                                       | A present value or a deliberately null empty value                                                                                       | A present value or an explicit empty value                                               |
| Present representation               | `Just[A]`, a case value class                                                           | `Present[A]`, a case value class                                                                                                         | `Some[A]`, a normal final case class                                                     |
| Empty representation                 | None                                                                                    | Raw `null`                                                                                                                               | The singleton `None`                                                                     |
| Type design                          | Opaque type represented by `Just[A]` plus `Nothing`, with that union as its lower bound | Opaque type represented by `Present[A]` plus `Null`, with that union as its lower bound                                                  | Sealed standard library hierarchy with `Some` and `None`                                 |
| Public operations in this repository | No operations on `Maybe` itself. `Just` has its generated case class API                | Many methods modeled on `Option`, including `map`, `flatMap`, `fold`, `filter`, `getOrElse`, and conversions to local `Result` and `Try` | The standard API, collections behavior, guarded comprehensions, and standard conversions |
| Direct extraction                    | No accessor on `Maybe`                                                                  | `get` is written with `throws NoSuchElementException`, an unchecked exception                                                            | `get` throws the same unchecked exception for `None`                                     |
| Null behavior with explicit nulls    | Null is not an empty branch                                                             | Null is intentionally admitted as the empty branch                                                                                       | The `Option` value is normally not null. `Option(x)` converts a null argument to `None`  |
| Ecosystem fit                        | Local to this repository and currently minimal                                          | Local to this repository, with no standard adapter to `Option` or Java `Optional`                                                        | Used throughout Scala libraries and supported by Scala's Java converters                 |
| Sensible default                     | No                                                                                      | Only after measurement and with a narrow boundary                                                                                        | Yes                                                                                      |

In sum-type terms, `Option[A]` and `Optional[A]` both intend to model `1 + A`: one empty state plus every value of `A`. The current `Maybe[A]` models `0 + A`, because `Nothing` contributes no value. Its inhabitable representation therefore reduces to the present branch alone.

## Why `Maybe` has no empty value

The definition is:

```scala
case class Just[A](value: A) extends AnyVal

opaque type Maybe[+A] >: (Just[A] | Nothing) = Just[A] | Nothing
```

[`Nothing` is uninhabited](https://www.scala-lang.org/api/current/scala/Nothing.html):
it is a subtype of every type, but there are no instances of it. An expression
such as `throw new RuntimeException()` has type `Nothing` because it never
returns. It does not produce an empty value at run time. The inhabitable part of
`Just[A] | Nothing` is therefore only `Just[A]`. The
[union subtyping rules](https://docs.scala-lang.org/scala3/reference/new-types/union-types-spec.html#subtyping-rules)
make the equivalence precise: `Just[A]` is a subtype of the union, and the union
is a subtype of `Just[A]` because both of its arms are.

```scala
import redef.data.{Just, Maybe}

val present: Maybe[Int] = Just(42)

// There is no corresponding empty Maybe[Int] value.
```

A function can accept and return a `Maybe[A]` without examining it. The public
API provides no total operation that recovers its `A`, so forwarding or storing
the opaque value is its only direct use today.

This differs from the standard library definition
[`case object None extends Option[Nothing]`](https://github.com/scala/scala3/blob/3.8.4/library/src/scala/Option.scala).
`None` is a real object whose type conforms to `Option[Nothing]`. It is not an
instance of `Nothing`.

The opaque declaration also matters. Outside the source file, an opaque alias
is treated as an abstract type with its declared bounds. An omitted upper bound
defaults to `Any`, as described in the
[opaque type checking rules](https://docs.scala-lang.org/scala3/reference/other-new-features/opaques-details.html#type-checking).
The lower bound permits a `Just[A]` to widen to `Maybe[A]`, but callers are not
told that every `Maybe[A]` is a `Just[A]`. The generated `Just` extractor can
test for that case, but the visible opaque bounds do not make that match
exhaustive. The file supplies no accessor or `fold` on `Maybe` itself.

As implemented, `Maybe` offers construction of a wrapped value but no total
consumer API, so it is not an alternative to `Option`. If the intended
abstraction guarantees a value, a plain `A`, `Just[A]`, or a domain opaque type
with a public constructor and accessor communicates that contract more clearly.

## How `Optional` uses null

`Optional` has two actual states:

```scala
case class Present[+A](value: A) extends AnyVal

opaque type Optional[+A] >: (Present[A] | Null) = Present[A] | Null
```

Its lower bound deliberately establishes `Null <: Optional[A]`, even with explicit nulls enabled. `Optional.empty[A]` returns `null`, and `Optional(value)` returns `null` for a null argument or `Present(value)` for an argument that is not null. Its extension methods check the sentinel before reading the payload.

```scala
import redef.data.Optional

def normalize(raw: String | Null): Optional[String] =
  Optional(raw)

val label = normalize("  admin ")
  .map(_.trim)
  .filter(_.nonEmpty)
  .getOrElse("anonymous")
```

This representation can be useful when all of these conditions hold:

- the value stays inside code that understands `Optional`
- a nullable input or output already exists at the boundary
- profiling identifies allocation or layout as a relevant cost
- a benchmark confirms that this representation helps on the target platform

It is a poor public API default. A raw `null` can escape to code that does not
use the extension methods that check null. Debuggers, Java callers, generic APIs,
serializers, and libraries expecting `scala.Option` do not automatically gain
`Optional` semantics. The current API also is not identical to `Option`:
`Optional` is not an `IterableOnce`, and it does not define `withFilter`,
`iterator`, `toLeft`, or `toRight`. Do not assume that every `Option` idiom has
the same behavior or result type.

The current source defines an implicit conversion from `Optional` to
`Iterable`. Collection operations can therefore resolve through that
conversion, but their result need not remain an `Optional`. Standard
[`Option` collection behavior](https://docs.scala-lang.org/overviews/collections-2.13/conversion-between-option-and-the-collections.html)
is part of the library contract rather than an adaptation in this repository.

Prefer `Optional(value)` over direct `Present(value)` at a nullable boundary.
The factory normalizes null to the empty state. Direct construction skips that
policy, and its payload type can itself admit `Null`. Avoid that ambiguous case
at nullable boundaries.

The `Present` wrapper does provide one semantic advantage over a bare `A | Null`:
an outer empty `Optional[Optional[A]]` can be distinguished from an outer present
value containing an empty inner `Optional[A]`. A bare nested nullable union has
only one `null` state. The wrapper also lets `Optional` cover value types such as
`Int`, but both properties make it different from a direct nullable reference.

Convert to the standard type before leaving the narrow internal area:

```scala
import redef.data.Optional

def toOption[A](value: Optional[A]): Option[A] =
  value.fold(Option.empty[A])(Some(_))
```

`Optional.get` is written with `throws NoSuchElementException`, but that
exception is unchecked. Naming it does not make extraction total: an empty value
still throws at run time. Prefer `fold`, `getOrElse`, `toResult`, or `toTry` when
the empty branch is expected.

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
normally prevents a raw null from being used as an `Option[A]` value, while
`Optional` explicitly opts its own type back into that representation.

The standard library also supplies
[`scala.jdk.OptionConverters`](https://github.com/scala/scala3/blob/3.8.4/library/src/scala/jdk/OptionConverters.scala)
for conversions to and from Java `Optional` and its primitive variants. Custom
`Maybe` and `Optional` values need adapters owned by this repository instead.

## Allocation is not guaranteed by `AnyVal`

Scala documents
[opaque aliases as type abstraction without extra overhead](https://docs.scala-lang.org/scala3/reference/other-new-features/opaques.html).
The alias does not add a wrapper object by itself, but that does not prove that
either custom type is allocation free. `Just[A]` and `Present[A]` are `AnyVal`
value classes. Scala 3 retains value classes for compatibility, and Scala's
[value class documentation](https://docs.scala-lang.org/overviews/core/value-classes.html#when-allocation-is-necessary)
lists cases that require a wrapper allocation, including treating the value as
another type, passing it through generic code, storing it in an array, and
performing a run time type test such as pattern matching. Widening a
`Present[A]` or `Just[A]` to an opaque abstract type therefore should not be
assumed to stay unboxed. Check the generated code and benchmark the exact path
on each target platform.

`None` is a singleton, so using an empty `Option` does not allocate a fresh
empty object on every use. A present `Option` uses the ordinary `Some` case
class, and the standard API makes no allocation free promise. Choose `Optional`
for performance only when a representative benchmark shows a useful
difference.

`Optional.empty` uses `null`, so it has no empty sentinel object. This does not
remove a fresh allocation from each empty result compared with `Option`, since
all empty `Option` values reuse the same `None` object.

The local `Optional` is also different from using a bare `A | Null`: every
present branch still goes through `Present[A]`. The outer opaque alias adds no
wrapper, but it does not remove the value class allocation cases listed above.

## Decision guide

- Use `scala.Option[A]` for almost all optional values, especially in public
  APIs and code shared with other Scala libraries.
- Use `Optional[A]` inside a small implementation detail when null is an
  intentional sentinel and measured performance justifies the compatibility
  and safety costs. Adapt it to `Option` at the boundary.
- Do not use the current `Maybe[A]` for a value that may be absent. It has no
  empty inhabitant and no total consumer API. If absence is impossible, prefer
  `A` or a complete domain wrapper.
- Use `Either`, `Result`, or another error type when the caller needs to know
  why a value is missing. None of these three optional types records a reason.
  The [Scala error handling guide](https://docs.scala-lang.org/scala3/book/fp-functional-error-handling.html)
  makes the same distinction between absence and a returned failure value.
