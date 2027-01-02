# Build System for Scala Redef

## Mill runs the base tests on three platforms

Run `./mill` from the repository root with a JDK, Node.js for Scala.js, and Clang for Scala Native. The launcher reads the Mill version from `build.mill`. Both builds use Scala 3.10.0, the version pinned by `rules_scala` 7.4.1.

If Mill reports `Cannot find **/scala-library-2.13.*.jar`, compare `mill --version` with `./mill --version`. A standalone Mill 1.0.0 binary ignores the project pin and expects the old library layout. Use `./mill` or `make test` instead.

Mill loads `mill-contrib-jmh` to compile the build. Only `modules/base/benchmark-jvm/package.mill` applies `JmhModule`, which adds the JMH runtime. Run `./mill modules.base.benchmark-jvm.test` from the repository root.

`CommonTestModule` supplies uTest. Only base tests add ScalaCheck and Discipline. Keep `checkedLanguage` in `build.mill` and `CHECKED_LANGUAGE` in `scalacopts.bzl` in sync.

Libraries, tests and benchmarks use `-source:future`, `-preview` and `-Yexplicit-nulls`. They enable `captureChecking`, `erasedDefinitions`, `pureFunctions`, `modularity` and `inlineTraits` through `-language:experimental.<name>`.

Scala 3.10.0 ignores `-Ycc`. Use `-language:experimental.captureChecking` instead. The standard `scala.Conversion.into` type needs no language flag. For example:

```scala
import scala.Conversion.into

def accept(value: into[String]): String = value
```

Downstream modules can use `checkedLanguage` without a separate `-experimental` flag. Scala 3.10.0 marks top-level definitions experimental when the library enables `erasedDefinitions`. A client with only `-Yexplicit-nulls` cannot use `Result`, even for stable methods such as `map` and `andThen`. Keep capture checking enabled in callers to reject callbacks that can exit a closed `Result` or `maybe` block.

```sh
./mill redef.base._.compile
./mill redef.base._.test
```

All platforms use `modules/base/src` and `modules/base/test/src`. Mill and Bazel add `src-jvm` and `test-jvm/src` for the JVM. Mirror the source layout in each test tree. For example, put tests for `src/redef/data/Result.scala` in `test/src/redef/data/Result/`.

Keep `Try`, `SafeTry`, checked arithmetic and throwing projections in `src-jvm`. On the JVM, use `import redef.data.unsafe.*` for `Result.get`, `Result.getErr` and `Maybe.toTry`. `Maybe` shares `Result.get`. Shared code uses `fold` or `getOrElse` instead.

`./mill redef.base.jvm.test` also runs `./mill redef.base.jvm.checkNegative`. Mirror the same directories under `test/negative` for shared APIs and `test-jvm/negative` for JVM APIs. Mark each expected diagnostic with its code, for example `// E007`. Mill compiles each file separately and compares codes and line numbers. These probes need the full compiler because `typeChecks` stops before capture checking. Neither build runs the examples in `test/reference`.

The JVM test task also runs `./mill redef.base.jvm.checkArithmetic`. Mill uses its JDK's `javap` to inspect `ArithmeticProbe` after compiling it separately from the library. The task checks that the compiler folds literal expressions and emits primitive arithmetic without method calls. Run it directly after a compiler upgrade to inspect these optimizations without running the test suite.

## Bazel verifies the JVM and builds the documentation

Bazel is the source of truth for the JVM library, tests, dependency lock, and documentation:

```sh
bazel build //...
bazel test //...
bazel build //docs:site
```

The generated Scaladoc site is at `bazel-bin/docs/site/index.html`, with API documentation under `api/`.

Git ignores `maven_install.json`. On a fresh checkout, create the file and pin the Maven dependencies before running Bazel:

```sh
touch maven_install.json
REPIN=1 bazel run @maven//:pin
```

Repeat the pin command after you change the artifact list in `MODULE.bazel`.
