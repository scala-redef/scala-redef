# Base Module Benchmarks

The JVM benchmarks use `redef.data.Result` and fixed-width arithmetic from `redef.base.jvm`.
Only the benchmark module depends on the JMH runtime.

## How to run

Run these commands from the `scala-redef` repository root. The default task runs JMH.

```sh
# Correctness regression checks for the benchmarks
./mill redef.modules.base.benchmark.jvm.test

# Check literal folding and primitive arithmetic without running the full JVM test suite
./mill redef.base.jvm.checkArithmetic

# List JMH benchmarks
./mill redef.modules.base.benchmark.jvm -l

# Run Result or arithmetic benchmarks with GC allocation profiling
./mill redef.modules.base.benchmark.jvm '.*ResultBench.*' -prof gc -foe true
./mill redef.modules.base.benchmark.jvm '.*ArithmeticBench.*' -prof gc -foe true

# Compare the same expression across dispatch paths, or select individual operations
./mill redef.modules.base.benchmark.jvm '.*ArithmeticBench.*Mixed$' -prof gc -foe true
./mill redef.modules.base.benchmark.jvm '.*ArithmeticBench.*(Sub|Mul|Neg|Shift)$' -prof gc -foe true

# Vary the number of FixedWidthInt implementations at a single call site
./mill redef.modules.base.benchmark.jvm '.*ArithmeticBench\.polymorphicMixed$' -prof gc -foe true

# Run a targeted subset (e.g. direct style vs Applicative product / map2)
./mill redef.modules.base.benchmark.jvm '.*(productAccumulate|map2Accumulate|directAccumulate|directFailFast)$' -prof gc -foe true

# Optional: compare with Scala 3 JVM bytecode optimizer (-opt -opt-inline)
REDEF_OPT_INLINE=1 ./mill redef.modules.base.benchmark.jvm '.*(productAccumulate|map2Accumulate|traverseAccumulate|pipelineAndThen)$' -prof gc -foe true
```

## Result scopes

Run all five scopes and their controls with an extra rare-error profile:

```sh
./mill redef.modules.base.benchmark.jvm '.*ResultBench\.(direct.*|andThenFailFast|map2Accumulate|pipeline(FoldFromResult|Unfold.*))$' \
  -t 1 -f 3 -p errorPercent=0,1,50,100 -prof gc -foe true
```

[ResultBench](src/redef/benchmark/ResultBench.scala) shuffles 1,024 inputs with seed 42. `errorPercent` applies to individual inputs.
The pair benchmarks read adjacent inputs and wrap at the end. At 1% and 50%, respectively, 20 and 757 pairs fail per cycle.
The [tests](test/src/redef/benchmark/ResultBenchSuite.scala) compare the outputs over each full cycle.

| Scope benchmark            | Work per invocation                                                                            | Matched control without a scope                         |
| -------------------------- | ---------------------------------------------------------------------------------------------- | ------------------------------------------------------- |
| `directFailFast`           | Add two prebuilt results or return the first error.                                            | `andThenFailFast` uses `andThen` and `map`.             |
| `directMaybe`              | Add two present values or stop at the first absence.                                           | None                                                    |
| `directTask`               | Call `.check` on both inputs or stop at the first error. Success returns the shared `Ok.unit`. | None                                                    |
| `directAccumulate`         | Register both results with `.acc` before reading `.ok`.                                        | `map2Accumulate` uses the same prebuilt lists.          |
| `directAccumulateLift`     | Lift each bare error into a list with `.accErr`.                                               | None                                                    |
| `pipelineUnfoldFromResult` | Read one prebuilt result and return an `Int`.                                                  | `pipelineFoldFromResult` uses `fold` on the same input. |
| `pipelineUnfoldCps`        | Read a raw `Int` and call `raise` on failure.                                                  | None                                                    |

Each invocation includes the cursor update and input loads. JMH consumes the returned object for pairs and a primitive for pipelines.
Compare allocations within the same workload. The returned `Ok` and boxed sum also count toward the total.

## Fixed-width arithmetic

[ArithmeticBench](src/redef/benchmark/ArithmeticBench.scala) uses the same 2,048 seeded pairs for `Byte`, `Short`, `Int` and `Long`.
Each invocation includes the cursor update and input loads. Negation reads only the first operand.
The [benchmark tests](test/src/redef/benchmark/ArithmeticBenchSuite.scala) compare each result with exact `BigInt` arithmetic outside the timed loop.

`Native`, `Wrap` and `Sat` compare addition, subtraction and multiplication. Negation has only native and wrapping forms.
The native controls narrow `Byte` and `Short` results after each operation.
Shift counts include negative, zero, in-range and oversized values. `NativeShift` masks the count according to JVM rules.
Use it only as a timing control. `SatShift` returns the input for nonpositive counts and clamps the exact result for positive counts.

All `Mixed` variants evaluate `(x +% y) -| y`. The four width-specific variants use one width per JMH fork.

| Suffix          | How the benchmark calls the operations                                                                             |
| --------------- | ------------------------------------------------------------------------------------------------------------------ |
| `DirectMixed`   | Calls the concrete extensions.                                                                                     |
| `Mixed`         | Scala expands an `inline` method with a `FixedWidthInt` bound.                                                     |
| `GenericMixed`  | Calls an ordinary generic method. HotSpot can inline the call and eliminate boxing.                                |
| `NoInlineMixed` | JMH prevents HotSpot from inlining the generic helper. This control includes the call and any boxing that remains. |

### Multiple widths at one call site

`polymorphicMixed` passes each pair and its `FixedWidthInt` instance to the same generic helper.
`receivers` selects the first one to four implementations in this order: `Int`, `Long`, `Short`, `Byte`.
Setup shuffles the widths separately for small and full-width inputs so each implementation gets a balanced share of both.

`cached=false` uses the original input cycle. `cached=true` uses `n % 8` to keep both operands between −7 and 7.
This lets the JVM reuse cached objects for both the sum and the final result.
Setup boxes the inputs before timing. JMH consumes an object result, so use `receivers=1` as the baseline. `intGenericMixed` returns a primitive.
