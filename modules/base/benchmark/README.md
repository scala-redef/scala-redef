# Base Module Benchmarks

Colocated JMH regression benchmarks and correctness checks for stable `redef.data.Result`.

## How to run

```sh
# Correctness regression checks for the benchmarks
mill redef.base.jvm.benchmark.test
# or via modules.base
mill modules.base.benchmark.test

# List JMH benchmarks
mill redef.base.jvm.benchmark.listJmhBenchmarks

# Run all Result benchmarks with GC allocation profiling
mill redef.base.jvm.benchmark.runJmh -prof gc -foe true

# Run a targeted subset (e.g. direct style vs Applicative product)
mill redef.base.jvm.benchmark.runJmh '.*(productAccumulate|directAccumulate|directFailFast)$' -prof gc -foe true

# Optional: compare with Scala 3 JVM bytecode optimizer (-opt -opt-inline)
REDEF_OPT_INLINE=1 mill redef.base.jvm.benchmark.runJmh '.*(productAccumulate|traverseAccumulate|pipelineAndThen)$' -prof gc -foe true
```
