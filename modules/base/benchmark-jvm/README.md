# Base Module Benchmarks

The JVM benchmarks and correctness tests use `redef.data.Result` from `redef.base.jvm`.
Only the benchmark module depends on the JMH runtime.

## How to run

Run these commands from the `scala-redef` repository root. The default task runs JMH.

```sh
# Correctness regression checks for the benchmarks
./mill redef.modules.base.benchmark.jvm.test

# List JMH benchmarks
./mill redef.modules.base.benchmark.jvm -l

# Run all Result benchmarks with GC allocation profiling
./mill redef.modules.base.benchmark.jvm -prof gc -foe true

# Run a targeted subset (e.g. direct style vs Applicative product / map2)
./mill redef.modules.base.benchmark.jvm '.*(productAccumulate|map2Accumulate|directAccumulate|directFailFast)$' -prof gc -foe true

# Optional: compare with Scala 3 JVM bytecode optimizer (-opt -opt-inline)
REDEF_OPT_INLINE=1 ./mill redef.modules.base.benchmark.jvm '.*(productAccumulate|map2Accumulate|traverseAccumulate|pipelineAndThen)$' -prof gc -foe true
```
