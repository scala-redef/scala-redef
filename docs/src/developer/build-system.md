# Build System for Scala Redef

## Mill runs the base tests on three platforms

Use Mill 1.4.1 with a JDK, Node.js for Scala.js, and Clang for Scala Native. Both builds use Scala 3.8.4.

```sh
mill redef.base._.compile
mill redef.base._.test
```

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
