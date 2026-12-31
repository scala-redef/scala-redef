# How Result and Maybe preserve constructors

`Result` and `Maybe` keep each `Ok` or `Err` constructor when stored as `Any`.

## A key must survive a round trip through a hash table

`Maybe[A]` is `Result[A, Null]`. Each extra layer gives a distinct key.

These examples use Scala 3.10 on the JVM with `-Yexplicit-nulls`:

```scala
import redef.data.{Err, Maybe, Ok}
import scala.collection.immutable.HashSet

val keys = HashSet[Any]("x", Ok("x"), Err("x"), Ok(Ok("x")), Err(Err("x")))
assert(keys.size == 5)
assert(keys.contains(Ok(Ok("x"))))

val empty: Maybe[String] = Maybe.empty
val nested: Maybe[Maybe[String]] = Ok(empty)
assert(nested.isDefined && nested.flatten.isEmpty)
assert(HashSet[Any](null, Ok(null), Err(null)).size == 3)
```

Equality must be reflexive, symmetric and transitive. Equal keys must have equal hashes. The reverse does not hold: a hash collision is legal if equality still distinguishes the keys. A lookup that misses an equal key is a bug.

## The old value classes could lose an equal key

The original generic `Ok` and `Err` extended `AnyVal`. The generated equality used Scala numeric comparison, but the hash came from the boxed payload. This small example reproduces the former behavior without changing the library:

```scala
object Before:
  final case class Box[+A](value: A) extends AnyVal

  val pos: Any = Box(0.0)
  val neg: Any = Box(-0.0)
  assert(pos == neg)
  assert(pos.hashCode != neg.hashCode) // 0 and -2147483648
  assert(!scala.collection.immutable.HashSet(pos).contains(neg))

  val a: Any = Box(16777217)
  val b: Any = Box(16777216f)
  val c: Any = Box(16777216)
  assert(a == b && b == c && a != c)
```

The second example crosses the precision limit of `Float`. Converting 16777217 to `Float` rounds it to 16777216. Comparing the two integers directly preserves the difference. Changing only the hash would leave this transitivity failure intact.

## Why each part of the design matters

| Candidate                                           | What it keeps                                 | Why we kept or rejected it                                                                                                                                                    |
| --------------------------------------------------- | --------------------------------------------- | ----------------------------------------------------------------------------------------------------------------------------------------------------------------------------- |
| Generic case class extending `AnyVal`               | A distinct constructor when boxed             | A value class cannot define its own `equals` and `hashCode`. Passing through the union can box it anyway.                                                                     |
| Opaque type over a raw payload                      | The original reference for ordinary successes | A string, its success and its nested success become one key after widening. An alias cannot change the string's virtual methods.                                              |
| Case class with generated equality                  | `Product`, `copy`, matching and nesting       | Generic fields still use Scala equality. Two separately constructed wrappers around NaN can compare unequal. Making the class final does not change that comparison.          |
| Final case class with explicit equality and hashing | Structural keys and the case class API        | `final` prevents a subclass from adding state or changing equality. The overrides choose the payload relation and matching hash. This costs a wrapper when the value escapes. |

`Result.Conversions.BoxedEquality` offers `boxedKey` and `containsBoxed` for explicit boxed comparisons. `Maybe` follows Scala equality, including numeric comparisons across types.

```scala
import redef.data.{Err, Ok}
import redef.data.Result.Conversions.BoxedEquality.*
import scala.collection.immutable.HashSet

assert(HashSet(Ok(Double.NaN).boxedKey).contains(Ok(Double.NaN).boxedKey))
assert(HashSet(Err(0.0).boxedKey, Err(-0.0).boxedKey).size == 2)
assert(HashSet[Any](Ok(1), Ok(1.0)).size == 1)
assert(!Ok("x").equals(Err("x")))
```

The two zeros have different reciprocals. Boxed equality distinguishes them and treats NaNs as equal. Functions that inspect NaN bit patterns can still distinguish those NaNs. The functor and monad laws assume pure functions that respect the chosen equality. Wrappers cannot repair an unlawful payload `equals` or a key that mutates after insertion. Scala.js can erase numeric type distinctions, so the portable contract follows each platform's boxed equality.

## When to keep a wrapper

Use `scala.Option` for heterogeneous keys that must distinguish `"x"`, `Some("x")` and `Some(Some("x"))`. Convert nested layers before losing their types. For example, `nested.map(_.toOption).toOption` produces `Some(None)` in the example above.

Recompile downstream code because the erased signatures changed. See [Migrating to SIP-84](maybe-option.md#migrating-to-sip-84).

## Regression checks

`ResultProperties` checks boxed keys and distinct result constructors. `MaybeProperties` checks signed zeros, NaNs, null layers and distinct keys after widening.

Run `./mill redef.base._.test` for JVM, Scala.js and Scala Native, or `bazel test //modules/base:scalacheck_test` for JVM only.
