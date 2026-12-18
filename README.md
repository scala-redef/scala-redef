# redef

Improved `predef` modules for Scala 3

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
- [Capture Checking](https://www.scala-lang.org/api/current/docs/experimental/cc.html)
- [Inline Traits](https://scala-lang.org/api/current/docs/experimental/inline-traits.html)
- [CanThrow Capabilities](https://www.scala-lang.org/api/current/docs/experimental/canthrow.html)

## Compiler settings

Mill and Bazel use Scala 3.10.0 with these compiler flags by default:

- `-source:future`
- `-preview`
- `-Wsafe-init`
- `-Werror`
- `-Yexplicit-nulls`
- `-language:experimental.captureChecking`
- `-language:experimental.erasedDefinitions`
- `-language:experimental.pureFunctions`
- `-language:experimental.modularity`
- `-language:experimental.inlineTraits`

Scala 3.9 supports `scala.Conversion.into` without a language flag. Before 3.9, you needed to enable it with
`-language:experimental.into`.

Downstream modules must use the five `-language:experimental.*` flags listed
above to match the `redef` language baseline. No blanket `-experimental` flag
is necessary. Capture checking alone does not enable experimental APIs.

## Principles

- In stable algebraic APIs, prefer errors with value semantics so that equivalent
  failures compare equal. Use exception objects primarily at boundaries where
  `redef` interacts with external runtimes or libraries that throw exceptions.
