# redef

Improved `Predef` modules for Scala 3

## Motivation

`redef` uses these Scala 3 features to build safer `Predef` modules:

New Features in Scala 3

- [Safe Initialization](https://www.scala-lang.org/api/current/docs/other-new-features/safe-initialization.html)
- [Tupled Function](https://www.scala-lang.org/api/current/docs/experimental/tupled-function.html)
- [The `into` Type Modifier](https://www.scala-lang.org/api/current/docs/experimental/into-modifier.html)
  - enable by default after Scala 3.9

Experimental

- [Explicit Nulls](https://www.scala-lang.org/api/current/docs/experimental/explicit-nulls.html)
- [Modularity Improvements](https://www.scala-lang.org/api/current/docs/experimental/modularity.html)
- [Better Support for Type Classes](https://www.scala-lang.org/api/current/docs/experimental/typeclasses.html)
- [Capture Checking](https://www.scala-lang.org/api/current/docs/experimental/capture-checking/index.html)
  - [Separation Checking](https://www.scala-lang.org/api/current/docs/experimental/capture-checking/separation-checking.html)
- [Inline Traits](https://scala-lang.org/api/current/docs/experimental/inline-traits.html)
- [CanThrow Capabilities](https://www.scala-lang.org/api/current/docs/experimental/canthrow.html)

## Compiler settings

Mill and Bazel use Scala 3.10.0 with these compiler flags by default:

- `-source:future`
- `-preview`
- `-Wsafe-init`
- `-Werror`
- `-Yexplicit-nulls`
- `-language:strictEquality`
- `-language:experimental.captureChecking`
- `-language:experimental.separationChecking`
- `-language:experimental.modularity`
- `-language:experimental.erasedDefinitions`
- `-language:experimental.pureFunctions`
- `-language:experimental.inlineTraits`
- `-language:experimental.specializedTraits`
- `-language:experimental.saferExceptions` (only applicable on JVM backend)

Scala 3.9 supports `scala.Conversion.into` without a language flag. Before 3.9, you needed to enable it with
`-language:experimental.into`.

Use the same language flags in downstream modules. With these settings, no separate
`-experimental` flag is necessary. Capture checking alone does not enable experimental APIs.

## Principles

- TASTy-first API design: `redef` treats Scala 3 TASTy (not raw JVM bytecode) as its primary distribution and optimization contract.
  - Optional JVM bytecode optimization (`-opt` / `-opt-inline`): For JVM applications that also want bytecode-level inlining of non-`inline` methods, downstream builds can opt in `-opt` and `-opt-inline:redef.modules` (e.g., `-opt-inline:redef.data.**`).
  - `redef` does not require `-opt-inline` by default because TASTy `inline` already handles the primary hot paths cleanly across all three backends.
- Value-semantic errors: In stable algebraic APIs, prefer errors with value semantics so that equivalent failures compare equal. Use exception objects primarily at boundaries where `redef` interacts with external runtimes or libraries that throw exceptions.

### Prefer using Type class witnesses and `Self`

Use `type Self` to name the type that an instance acts on. For example, `String is Semigroup` fixes `Self` to `String`. A context bound makes the instance available through the type parameter:

```scala
import redef.typeclass.Semigroup

def append[A: Semigroup](x: A, y: A): A = A.combine(x, y)
def instance[A: Semigroup as sg]: A is Semigroup = sg
```

Name the witness with `as` when you pass or return the instance itself. When two instances must agree on an associated type, express that constraint directly, as in `[A: Parser, B: Parser { type Input = A.Input }]`.
