# Cold packaged CLI on Metabase

The default check fell from 28.67 s to 19.62 s (32%) on the same Apple M1.
Strict nil fell from 30.66 s to 20.57 s (33%). The first target is 10 s.
Body checking still took 10.14 s in the instrumented run.

## End-to-end measurements

Base `0ba835f1128e238625466f2b9d784afd13e98924` and candidate `9316683`
ran on macOS, Apple M1 with eight logical CPUs and 16 GiB RAM, Amazon Corretto
26.0.2.1, and a 3072 MiB maximum heap. Each row is a separate ABBA, with two
fresh JVMs per build. Time includes JVM startup, checking, writing the entire
JSON report and process exit. Peak RSS is the median of the process peaks.
The host filesystem cache was warm. These are local measurements of the
clean-CI command.

| Input | Mode | Base (s) | Candidate (s) | Base RSS (MiB) | Candidate RSS (MiB) | Diagnostics | Exit |
|---|---|---:|---:|---:|---:|---:|---:|
| Metabase, 1,966 files | Default | 28.67 | 19.62 | 2733 | 2663 | 21,643 | 1 |
| Metabase, 1,966 files | Strict nil | 30.66 | 20.57 | 2729 | 2684 | 23,324 | 1 |
| data.json 2.5.2, 1 file | Default | 1.59 | 1.57 | 276 | 280 | 48 | 0 |
| data.json 2.5.2, 1 file | Strict nil | 1.65 | 1.54 | 284 | 283 | 91 | 1 |

Metabase default ran in 28.82, 19.56, 19.69 and 28.52 s in run order.
Strict nil ran in 31.88, 20.71, 20.43 and 29.44 s. Earlier paired base
medians on this host ranged from 31.48 to 33.08 s. Compare the two builds
within each ABBA.

All four pairs produced byte-identical JSON and equal exit codes, including
diagnostic order, source locations and trust counts. The corpus was Metabase
`41c8541962e84ce7e3202d01875c0c56ff8d407f`, `src/metabase`, with the 21
classpath JARs and macro contracts alongside this report. Each run used
`check --json --no-incremental`. Unit verification with `clojure -M:test`
passed 2,094 tests containing 6,624 assertions.

## Phase measurements

Times are wall seconds from separate instrumented default checks. The
predicate total includes candidate compilation and proof validation. Worker
times overlap.

| Phase | Base (s) | Candidate (s) |
|---|---:|---:|
| Read and parse | 2.97 | 2.03 |
| Build environment | 1.37 | 1.07 |
| Compile normal guards | 0.20 | 0.15 |
| Compile and prove predicate contracts | 7.17 | 1.78 |
| Collect private argument inputs | 0.30 | 0.29 |
| Check bodies and publish results | 17.17 | 10.14 |
| Convert to CLI report | 0.02 | 0.03 |
| Serialize JSON | 0.15 | 0.12 |

Candidate guard-plan construction took 0.23 s, leaving 1.55 s for proof
scheduling, validation and collection. Predicate body validation
accumulated 11.58 worker-seconds, including waits on earlier proofs. The
sequential base spent 6.83 s validating bodies. Process startup, other
checker passes and CLI work account for additional end-to-end time.

## Inference and ordering

The return table used to give every guard proof a fresh start, then fill a
separate table on first use during the file walk. A recursive initializer
reads a temporary unknown. A recursive function reads its declared fallback
signature. Entering a probe forks the return table and leaving it discards
the probe's writes. Changing the order of first inference can change the
return type seen by a caller.

Declaration plans are shared within a check and partitioned by strict nil.
A quiet inference result can also be shared when its strict scope, guard
lookups, namespace-dependent display and nested return reads still match.
Nested definitions and observable effects require fresh computation. The
profile counted 13,465 computations and 2,961 reuses, including 734 reuses
of a predicate-phase result during body checking.

Workers check ordered chunks with a published return-table snapshot and
collect diagnostics locally. The coordinator visits forms in source order.
It replays reads, recursive provisional values, writes and probe forks. A
conflict sends that form through the sequential checker. This preserves the
original first-visit semantics across namespaces. The measured run had two
such forms and zero repeated batches. Predicate cycles use the original
sorted dependency walk and recursion limit.

The regression cases cover mutual recursion across namespaces, a local
strict scope, two definitions of a Var and a checked string predicate beside
a keyword predicate making the same string claim. Two calls to `inc` also
exercise inferred numeric and string returns. A separate test exercises
recursive provisional values, metadata and discarded probe writes.

## Further experiments

The first parallel implementation that waited for prior files on inference
misses measured 32.45 → 28.04 s in default mode. Publishing individual
forms after validating their return reads measured 31.48 → 22.18 s in a
later ABBA. Direct linking is also enabled in the packaged CLI build.

In the final JFR recording the nearest Typespec frame in 169 execution
samples was `same-return?`, followed by `infer-list` (150) and `sub1?`
(90). An explicit indexed walk for comparing inferred types measured
20.37 → 21.05 s in a separate default-mode ABBA. Deferring macro lookups
inside call dispatch also failed to establish a speedup. Its trial
overlapped a test suite and cannot quantify the cost. Both experiments
were left out of the candidate. The separate GraalVM compiler ABBA was
interrupted at the checkpoint before a median was available.

## Reproduction

The benchmark README gives the build, classpath and command lines. Keep each
output directory. It contains the complete stdout and stderr per JVM,
individual timings, peak RSS, exit codes, JDK, exact commands, JAR and
report digests, and a manifest of all source and classpath inputs.
