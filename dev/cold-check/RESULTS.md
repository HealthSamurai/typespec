# Cold packaged CLI on Metabase

See the [965-file adoption check](#adoption-check-on-965-metabase-files)
for the report changes, editor latency and peak RSS with the POSIX launcher.

In the original 1,966-file study, the default check fell from 28.67 s to 19.62 s (32%) on the same Apple M1.
Strict nil fell from 30.66 s to 20.57 s (33%). The first target is 10 s.
Body checking still took 10.14 s in the instrumented run.

The rebuilt CLI measurements and the separate AOT series are in the
[final verification](#final-verification).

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

## Checkpoint reproduction and body profile

A fresh JAR from `f3625679c5cb4e4a640cb3ffe44f0349ea1a2b44` was built with
Corretto 26.0.2.1. The Metabase revision, 1,966 source files, 21 classpath JARs
and macro contracts matched the checkpoint inputs. The following ABBA runs
used the historical `0ba835f` JAR and the rebuilt checkpoint at a 3072 MiB
maximum heap.

| Input | Mode | Historical (s) | f362567 (s) | Historical RSS (MiB) | f362567 RSS (MiB) | Diagnostics | Exit |
|---|---|---:|---:|---:|---:|---:|---:|
| Metabase | Default | 32.57 | 23.11 | 2679 | 2420 | 21,643 | 1 |
| Metabase | Strict nil | 44.71 | 28.17 | 2718 | 2473 | 23,324 | 1 |
| data.json 2.5.2 | Default | 2.28 | 2.06 | 282 | 275 | 48 | 0 |
| data.json 2.5.2 | Strict nil | 2.08 | 1.97 | 293 | 277 | 91 | 1 |

All reports matched byte for byte within their project and mode. The strict
Metabase observations ranged from 23.35 to 55.59 s. Compare candidate
performance with the checkpoint in the same measurement series.

The phase agent on the unmodified checkpoint measured 12.36 s for the body
phase and 73.43 elapsed worker-seconds. Reading and parsing took 2.72 s,
environment building 1.34 s, and predicate proofs 2.29 s. The memo counters
were 13,438 computations, 2,189 same-phase reuses and 737 reuses from guard
validation.

A separate instrumented JAR attributed 74.36 elapsed worker-seconds to chunks.
The coordinator spent 9.34 s waiting for the next ordered chunk, 2.90 s replaying
return events, and 0.18 s merging results and running publication bookkeeping
outside those calls. Two forms took the sequential fallback, at 0.003 s
combined. These intervals overlap the workers. The main thread ran 12,561
non-identity comparisons in 2.31 s. Of those comparisons, 6,182 repeated the
same ordered identity pair and took 1.34 s. That time measures the candidate
work to remove from replay. The end-to-end effect depends on overlap and worker
availability.

| Function or arity | `var-type` in body phase | `var-type` in proof phase | Direct proof body | Regular body |
|---|---:|---:|---:|---:|
| `slackbot.streaming/collect-viz-blocks` | 3 | 0 | 0 | 1 |
| `slackbot.streaming/send-dm-response` | 3 | 0 | 0 | 1 |
| `agent-api.api/evaluate-external-query-to-live-query` | 2 | 0 | 0 | 1 |
| `util.performance/reduce`, 6 parameters | 7 | 51 | 0 | 1 |
| `serialization.protocol.mp/field-path` | 27 | 9 | 0 | 1 |
| `metabot.tools.construct/field-ref-for-error` | 2 | 0 | 1 | 1 |

The three quiet `collect-viz-blocks` evaluations took 1.26 exclusive
worker-seconds (1.33 s including nested evaluations). The regular body took
0.47 s. The six-parameter `reduce` body used 0.55 exclusive worker-seconds
across 58 quiet inferences, mostly during guard validation. For
`evaluate-external-query-to-live-query`, the 1.00 s regular evaluation
included about 1.00 s of nested work. The coordinator waited 0.73 s for its
chunk while an average of 6.07 of eight workers remained active. The next
longest wait was 0.62 s for the chunk beginning at `slackbot/api.clj:151`,
with 4.93 workers active on average. The longest individual form was
`initial-page-state` at 1.15 s.

### Publication experiment

The experimental JAR cached successful comparisons by ordered object identity,
only on the coordinator. It kept the comparison of class, metadata and
iteration order and reused the answers across replay forks. The cache was
local to one check and bounded at 8,192 pairs. The replay test also exercised
an equal pair with distinct identities and a pair with the same type fields
and different evidence. `clojure -M:test` passed 2,094 tests and 6,629
assertions.

| Metabase mode | Series | f362567 (s) | Cache (s) | f362567 RSS (MiB) | Cache RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Default | First | 22.04 | 21.99 | 2625 | 2595 |
| Strict nil | First | 21.63 | 21.35 | 2672 | 2678 |
| Default | Repeat | 21.02 | 20.59 | 2666 | 2676 |
| Strict nil | Repeat | 21.62 | 21.16 | 2670 | 2671 |

The first series also compared the data.json JARs in both modes. The default
medians were 1.553 and 1.578 s, and the strict-nil medians were 1.529 and 1.536 s,
respectively. The reports matched the checkpoint byte for byte and all exit codes agreed.

In the detailed default profile, the new comparisons took 1.00 s, including
0.003 s for repeated pairs. Total replay took 1.69 s compared with 2.90 s.
The two sequential fallback forms remained. The CLI medians moved by
0.06–0.46 s across the four Metabase ABBA series, within the observed timing
spread. The checker source remains at the checkpoint for this experiment.

### Worker window experiment

The default trace showed 8.07 s with all eight workers active and 1.85 s
with no chunks running between the start of the first chunk and finish of
the last. A scheduling model using the observed chunk and publication
durations estimated 1.55 s less time to publish the final chunk with
192 pending chunks instead of 64. The model held chunk
cost fixed. In a real run, lead time can change the number of Var returns
already present in a worker's starting snapshot.

| Metabase mode | Series | f362567 (s) | 192 pending chunks (s) |
|---|---|---:|---:|
| Default | First | 22.49 | 21.84 |
| Strict nil | First | 22.34 | 22.37 |
| Default | Repeat | 21.43 | 21.43 |
| Strict nil | Repeat | 21.98 | 21.80 |

The complete matrix and repeat produced identical reports and exit codes.
The phase agent measured the wait falling from 9.11 to 8.02 s, while
elapsed worker time rose from 68.14 to 72.33 worker-seconds and replay rose
from 2.47 to 2.77 s. The expanded window was left out after the repeat.

### GraalVM experiment

Both sides used the rebuilt `f362567` JAR and Oracle GraalVM JDK
21.0.11+9.1 at a 3072 MiB maximum heap. On Metabase default, C2 and JVMCI
produced identical JSON and exit status 1. The report also matched the
Corretto report. In ABBA order the runs took 31.07, 27.14, 26.86 and 30.67 s.
The C2 median was 30.87 s at 2,036 MiB peak RSS. The JVMCI median was
27.00 s at 2,121 MiB peak RSS, a 12.5% time reduction within this JDK.

The follow-up used the same `f362567` JAR, JVM and flags for strict
Metabase and both data.json runs. Every row matched within the
compiler comparison and with the Corretto 26 checkpoint.

| Input | Mode | C2 (s) | JVMCI (s) | C2 RSS (MiB) | JVMCI RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Strict nil | 32.124 | 29.244 | 1972.5 | 2006.5 |
| data.json 2.5.2 | Default | 2.594 | 2.388 | 233.4 | 266.2 |
| data.json 2.5.2 | Strict nil | 2.547 | 2.406 | 240.3 | 267.0 |

### Sequential retry isolation

The ordered retry now runs with a private return table and publishes it
after the form finishes. A worker starting during the retry therefore
gets a completed snapshot. The regression test observed a provisional
recursive return in the shared table at `f362567`. The same test passes
with the private table, and the suite passes 2,095 tests and 6,628 assertions.

The four Corretto ABBA comparisons produced the same JSON and exit status
as `f362567`. Metabase medians were 21.47 and 21.59 s in default mode and
22.36 and 23.02 s in strict nil. The strict checkpoint runs spanned
21.29–23.44 s. This change fixes publication consistency.

On the fixed JAR, the phase agent measured 21.27 s in the CLI check function,
including 11.77 s in the body phase and 2.20 s preparing macros. Preliminary
Var scanning accounted for 0.43 s of macro preparation, source schema discovery
for 0.10 s, and registry collection for 0.03 s. Environment building took
1.27 s, separate from macro preparation. The two declaration scans together
took 0.61 s.

### Nested return inference

Commit `2b0ec0e` allows nested quiet inference to use the declaration's
return memo. A nested computation adds the predicate proofs, display
context reads, and definitions it observed to the enclosing calculation.
A cached result still has to replay its recursive reads and writes in the
current return table. The tests verify both fresh and cached nested proof
lookups. A nested call chain ending in an integer passes. The same chain
ending in a string produces `TSP2345` at `inc`.

| Input | Mode | Series | f362567 (s) | Nested memo (s) | f362567 RSS (MiB) | Nested RSS (MiB) |
|---|---|---|---:|---:|---:|---:|
| Metabase | Default | First | 22.04 | 19.49 | 2669 | 2667 |
| Metabase | Strict nil | First | 22.59 | 20.20 | 2673 | 2673 |
| Metabase | Default | Rebuilt from commit | 21.54 | 19.06 | 2670 | 2672 |
| Metabase | Strict nil | Rebuilt from commit | 22.22 | 20.67 | 2670 | 2676 |
| data.json 2.5.2 | Default | Rebuilt from commit | 1.737 | 1.654 | 286 | 274 |
| data.json 2.5.2 | Strict nil | Rebuilt from commit | 1.634 | 1.733 | 271 | 270 |

All reports and exit codes match `f362567`. The suite passes 2,097 tests
and 6,639 assertions. Across three small-corpus comparisons, the default
median changed direction and the strict median moved by 0.05–0.10 s.

The phase agent measured 9.60 s in the body phase, 56.05 elapsed
worker-seconds, 7.22 s waiting for ordered chunks, and 2.23 s in replay.
The guard phase took 1.40 s and accumulated 8.41 worker-seconds in guard
validation. The memo counters now include nested inferences. They recorded
19,823 computations, 8,505 same-phase reuses and 3,233 reuses from guard
validation. The checker again retried two individual forms.

In the detailed trace, body-phase Var inference evaluated 18,554 function
bodies, compared with 31,485 at the checkpoint. The guard phase evaluated
2,919, compared with 6,042. Exclusive body-phase Var inference fell from
38.08 to 26.14 elapsed worker-seconds. `collect-viz-blocks` still ran three
quiet evaluations and one ordinary check. Its quiet evaluations took
1.48 exclusive worker-seconds. The longest coordinator wait moved from
the `agent_api/api.clj:250` chunk to `slackbot/api.clj:151` at 0.60 s.
Replay made 5,248 non-identity comparisons, including 2,668 repeated
pairs that took 1.27 s.

### Parallel macro normalization

Commit `94b914f` normalizes declarations across source files after it has
collected the macro definitions, literal schemas and registries. It uses
the ordered batch helper already used for reading source files. Results
retain source order, caller bindings, and the context class loader.

| Metabase mode | Series | `2b0ec0e` (s) | Parallel normalization (s) | `2b0ec0e` RSS (MiB) | Parallel RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Default | First | 20.35 | 19.06 | 2668 | 2656 |
| Strict nil | First | 20.31 | 19.84 | 2669 | 2666 |
| Default | Repeat | 20.15 | 19.21 | 2668 | 2662 |
| Strict nil | Repeat | 20.09 | 19.48 | 2663 | 2667 |

Both Metabase modes and both data.json modes produced byte-identical
reports and matching exit codes. The test suite passes 2,098 tests and
6,640 assertions. The clean phase profile measured 1.67 s in macro
preparation, down from 2.31 s before this change.

Rebuilding the commit and comparing the complete CLI against `f362567`
gave 21.89 → 19.11 s in default mode and 21.58 → 19.72 s in strict nil.
Peak RSS was 2,673 → 2,665 MiB and 2,674 → 2,667 MiB, respectively.
The same series measured 1.620 → 1.692 s and 1.730 → 1.705 s on data.json.
The diagnostics and exit codes matched the checkpoint in all four cases.
Restricting nested memoization to projects with parallel body workers
gave 1.741 → 1.691 s and 1.717 → 1.740 s on data.json in a separate ABBA.
The size restriction stayed out of the checker.

In a separate trace, all three quiet `collect-viz-blocks` calls started
within 13 ms on separate workers. The declaration memo was empty at each
lookup and the workers had different snapshots. The regular body took
0.48 s and the quiet bodies took 0.45–0.46 s each while overlapping. The
JFR samples during those calls were concentrated in subtype checks of the
`reduce` accumulator, especially required map fields and their collection
types.

### Structural subtype experiments

Each trial compared with a fresh `94b914f` JAR and preserved the full CLI
report and exit codes in both modes on both corpora.

| Experiment | Metabase default, base → trial (s) | Metabase strict nil, base → trial (s) |
|---|---:|---:|
| Walk structural child sequences once | 19.27 → 20.04 | 19.50 → 19.57 |
| Skip isolated proof reasons for a boolean result | 19.39 → 19.18 | 19.47 → 19.83 |
| Reuse the per-field reason accumulator | 19.29 → 19.65 | 19.38 → 19.38 |

The first trial slowed default checking. The other trials showed no paired
speedup across modes. The diagnostic proof test distinguished a field with
unknown type from the same map with an incompatible known sibling field.

The input reader spent 2.49 s elapsed and 19.30 elapsed worker-seconds
reading the 1,966 Metabase files. All eight workers were active for 2.27 s.
A simulation holding per-file durations fixed estimated 2.484 s at the
current batch size and 2.468 s with eight files per batch. This leaves
little time to gain through changing the batch size alone.

### HotSpot AOT-cache experiment

Both sides used the same `94b914f` JAR on Corretto 26.0.2.1 with
`-Xmx3072m`. The candidate loaded an 83 MiB AOT archive trained once on
Metabase default. Archive generation took 22.98 s, outside the
measurement series. Each timed process ran `check --json --no-incremental`.

| Input | Mode | Default JVM (s) | AOT cache (s) | Default RSS (MiB) | AOT RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 20.16 | 15.34 | 2661 | 2702 |
| Metabase | Strict nil | 20.06 | 15.12 | 2665 | 2704 |
| data.json 2.5.2 | Default | 1.661 | 0.827 | 274 | 274 |
| data.json 2.5.2 | Strict nil | 1.653 | 0.860 | 267 | 284 |

Both modes on both corpora produced the same report bytes and exit codes.
The archive stores JVM class and linkage data and method training profiles.
It is tied to the trained JAR, ordered classpath and Java installation.

A separate JFR run used an archive trained with `jdk.jfr` in the module
graph. The sum of recorded compilation intervals fell from 26.53 to
15.27 compiler-thread seconds. Recorded coordinator parks fell from
7.35 to 3.93 s. Recorded GC pauses were 0.83 and 0.80 s, respectively.

### Display memo and reader experiments

The function memo trace attributed 2,142 misses to the display namespace.
Those computations used 4.65 exclusive worker-seconds. A memo retaining up
to four display namespaces still validated the guard and return reads.
The default Metabase ABBA changed from 20.25 to 19.51 s and then from
19.14 to 19.41 s in the repeat. Strict nil changed from 19.74 to 19.58 s
and from 19.86 to 19.61 s. The first default baseline included a 21.12 s run.
The repeat failed to establish a gain across both modes.

A reader variant bypassed line-ending normalization for files without CR
characters. A regression test compared reader positions and prefix recovery
for LF, CRLF, CR and CR followed by form feed. The read phase took 2.61 s
compared with 2.49 s. The default CLI median went from 19.57 to 19.73 s and
strict nil from 19.67 to 19.84 s. Both trials preserved report bytes and
exit codes across the full corpus matrix. The checker retains the existing
memo and reader.

### HotSpot runtime flag experiments

Each ABBA used the same `94b914f` JAR and Corretto 26.0.2.1 on both sides.
All four reports and exit codes matched for each flag.

| JVM flag | Metabase default (s) | Metabase strict nil (s) | data.json default (s) | data.json strict nil (s) |
|---|---:|---:|---:|---:|
| `-XX:+UseCompactObjectHeaders` | 19.39 → 19.21 | 19.60 → 19.31 | 1.652 → 1.683 | 1.813 → 1.714 |
| `-XX:TieredStopAtLevel=1` | 18.90 → 20.91 | 19.53 → 21.20 | 1.733 → 1.239 | 1.700 → 1.255 |

Compact object headers moved the larger corpus within the run-to-run
spread and kept its peak RSS near 2,670 MiB. Restricting compilation to
tier 1 helped data.json but slowed Metabase in both modes.

### Repeated union proofs in a reduction

Each of the four overlapping `collect-viz-blocks` evaluations made 77,194
subtype calls inside reduction-invariant proofs with reason and bypass
tracking off. More than 76,300 calls per evaluation repeated the same
ordered operand identities, environment, depth and proof mode. Repeated
subtrees accounted for 0.17–0.30 elapsed worker-seconds per evaluation
when measured with instrumentation. Union-to-union proofs accounted for
most of this time. The largest individual invariant contained 111 distinct
union comparisons keyed by operand identity and recursion depth.

A trial cached up to 256 pairs within one invariant comparison. The four
`collect-viz-blocks` evaluations fell from 0.45–0.48 s to 0.36–0.41 s
in separate targeted traces. The packaged CLI kept the same reports and
exit codes across both corpora and modes. The suite passed 2,100 tests
and 6,645 assertions.

| Metabase mode | Series | `94b914f` (s) | Scoped union memo (s) |
|---|---|---:|---:|
| Default | First | 20.01 | 19.33 |
| Strict nil | First | 19.40 | 19.69 |
| Default | Repeat | 19.21 | 19.63 |
| Strict nil | Repeat | 19.50 | 19.97 |

The local proof became faster and the repeated CLI comparison favored
the existing checker. Separately, a scheduling model using the nested
inference trace found no gain from splitting chunks by line span or
prioritizing longer chunks within a bounded window.

An `infer-list` trial memoized source head resolution by file and symbol
within the same checking environment. It left arity checks, macro
forwarding and live Var reads on the existing path. The Metabase median
moved from 19.43 to 19.32 s in default mode and from 19.22 to 19.93 s in
strict nil. The JSON and exit codes matched across both corpora and modes.

A fused string reader kept the existing parser and used the original
reader on CR input. Its Metabase medians were 20.12 → 19.93 s in default
mode and 19.62 → 19.71 s in strict nil. The full matrix matched and the
reader remains unchanged.

### Namespace dependencies in return inference

Commit `88ed871` records the namespaces of the names rendered during
inference, including names rendered by nested computations. A name is
abbreviated only when its namespace matches the display context. Moving
between two namespaces keeps a memo entry valid when neither namespace
affected the rendered names. Predicate lookups and return traces still
have to validate in the current context.

| Metabase mode | Baseline | Baseline median (s) | `88ed871` median (s) | Baseline RSS (MiB) | `88ed871` RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Default | `94b914f` | 19.73 | 17.36 | 2665 | 2665 |
| Strict nil | `94b914f` | 19.32 | 17.48 | 2666.0 | 2665.5 |
| Default | `f362567`, rebuilt `88ed871` | 21.78 | 17.42 | 2666 | 2658 |
| Strict nil | `f362567`, rebuilt `88ed871` | 21.86 | 17.51 | 2674 | 2670 |

Both series match the report bytes and exit codes on both corpora in both
modes. The rebuilt JAR changed data.json medians from 1.725 to 1.750 s
and from 1.808 to 1.729 s against `f362567`. The suite passes 2,100 tests
and 6,649 assertions. A nested memo test exercises reuse between two
unrelated namespaces and revalidation in the namespace that abbreviates
the name. A paired program exercises a namespaced contract across calls
and emits `TSP2345` for the string return passed to `inc`.

Against `94b914f`, the first data.json series moved from 1.604 to 1.671 s
and from 1.670 to 1.718 s. The repeat moved from 1.741 to 1.671 s and from
1.709 to 1.639 s. Both comparisons kept the same report and exit code.

The phase agent on the rebuilt JAR recorded 8.58 s in the body phase.
Coordinator replay fell from 2.17 to 0.20 s, and waiting for ordered
worker results was 8.23 s. The coordinator retried two forms. The memo
recorded 17,724 computations, 8,291 same-phase hits and 2,926 hits from
guard validation. The body run still accumulated 62.37 worker-seconds,
which overlap and include waits.

The detailed run recorded 4,136 non-identity comparisons in 0.187 s.
The 2,281 repeated pairs accounted for 0.049 s of that total. Ordered
worker results account for most of the remaining body phase.

### Special-form dispatch

A trace on `94b914f` attributed 4.02 elapsed thread-seconds to 110,839
lookups that found no special rule outside guard validation. Another
8,642 such lookups took 1.75 elapsed thread-seconds during validation.
Exact rule lookups took 0.21 and 0.01 elapsed thread-seconds, respectively.

The trial used the exact method table for direct lookups and retained
multimethod lookup for inherited dispatch. It passed 2,101 tests with
6,653 assertions, including a derived operator and its replacement rule.
Each ABBA preserved report bytes and exit codes in both modes.

| Mode | Series | `88ed871` (s) | Dispatch trial (s) |
|---|---|---:|---:|
| Default | First | 16.91 | 16.98 |
| Strict nil | First | 18.28 | 17.01 |
| Default | Repeat | 16.93 | 16.80 |
| Strict nil | Repeat | 18.63 | 18.41 |

The first strict baseline included an 18.92 s run. The repeat moved both
Metabase medians within their run-to-run spread. The data.json default
median increased by 0.125 s and 0.103 s in the two series. The trial
stayed out of the checker.

### HotSpot AOT cache on `88ed871`

The later ABBA used `target/cold-check/88ed871.jar` for both sides.
Metabase default trained an 83 MiB archive in 21.54 s outside the series.
The new process on each candidate run loaded the archive and checked the
entire source tree.

| Input | Mode | Default JVM (s) | AOT cache (s) | Default RSS (MiB) | AOT RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 17.72 | 12.59 | 2665 | 2687 |
| Metabase | Strict nil | 17.94 | 12.16 | 2672 | 2699 |
| data.json 2.5.2 | Default | 1.641 | 0.851 | 276 | 280 |
| data.json 2.5.2 | Strict nil | 1.653 | 0.832 | 273 | 284 |

All four report and exit-code comparisons matched. The local cache is
`target/cold-check/88ed871-corretto26.aot`.

An instrumented build of the same revision was trained and run separately
to measure wall and worker CPU time. Both processes produced the same
Metabase default JSON and exit code as the checkpoint.

| Measurement | Default JVM (s) | AOT cache (s) |
|---|---:|---:|
| Process wall time | 17.41 | 12.46 |
| Read and parse | 2.37 | 2.01 |
| Prepare macros | 1.72 | 1.38 |
| Build environment | 1.22 | 1.08 |
| Compile and prove guards | 1.45 | 1.14 |
| Body wall time | 7.91 | 5.08 |
| Body coordinator waits | 7.14 | 4.40 |
| Body return replay | 0.23 | 0.24 |
| Body worker elapsed time, summed | 58.41 | 36.52 |
| Body worker CPU time, summed | 29.42 | 19.37 |

Coordinator waits and replay are intervals within the body phase. Worker
intervals overlap each other and include time off CPU. The archive saved
2.83 s of body wall time in this run.

### Processor count and garbage collection with AOT

Both sides used the same `88ed871` JAR and the same AOT archive. With
`-XX:ActiveProcessorCount=6`, the default Metabase median fell in each
of three ABBA series. In strict nil, the second series included a
13.47 s candidate run. Both candidate runs in the third series were
faster than both controls.

| Experiment | Metabase default (s) | Metabase strict nil (s) | data.json default (s) | data.json strict nil (s) |
|---|---:|---:|---:|---:|
| Six processors, first | 11.79 → 11.40 | 12.10 → 11.61 | 0.833 → 0.738 | 0.819 → 0.784 |
| Six processors, second | 12.19 → 11.41 | 12.19 → 12.59 | 0.791 → 0.738 | 0.865 → 0.769 |
| Six processors, third | 11.85 → 11.51 | 12.22 → 11.89 | 0.810 → 0.784 | 0.812 → 0.741 |
| Two compiler threads | 11.64 → 12.42 | 12.01 → 12.00 | 0.809 → 0.697 | 0.845 → 0.649 |
| Parallel GC, six processors | 11.56 → 11.29 | 11.78 → 11.47 | 0.750 → 0.742 | 0.771 → 0.722 |
| Parallel GC, repeat | 12.33 → 12.16 | 11.78 → 11.60 | 0.741 → 0.767 | 0.769 → 0.765 |
| Four vs six processors with Parallel GC | 11.80 → 12.08 | 12.01 → 12.51 | 0.739 → 0.717 | 0.718 → 0.765 |
| 3 GiB initial heap, six processors | 11.66 → 12.14 | 11.78 → 11.69 | 0.739 → 0.703 | 0.757 → 0.751 |

Every report matched byte for byte and exit codes matched. Parallel GC
reduced median Metabase peak RSS from 2,674 to 1,744 MiB in default mode
and from 2,676 to 1,749 MiB in strict nil. The repeat measured 1,748 and
1,749 MiB for the two modes. The Metabase speed difference was within
the timing spread. A 3 GiB initial heap increased peak RSS for data.json
by around 63 MiB and slowed default Metabase.

### Parallel Var declaration collection

The trial collected declarations per file and folded initializer sites
and visibility in file order. The suite passed 2,101 tests and 6,654
assertions, including a Var made public or private by the last file.
Metabase default changed from 18.15 to 17.79 s and from 17.29 to 17.01 s
in the repeat. Strict nil changed from 17.36 to 17.22 s and from 17.17 to
17.35 s. Reports and exit codes matched. The speed differences fell
within the timing spread and the trial stayed out of the checker.

### Contextual checking by expected type

The trial skipped contextual preparation for expected types that cannot
describe a function or a cell. A paired case retained the argument error
for a callback reached through a nilable spec reference. The suite passed
2,101 tests and 6,651 assertions. Reports and exit codes matched, and the
Metabase medians rose from 17.44 to 18.15 s and from 17.53 to 17.97 s.
The trial stayed out of the checker.

### Leaf handling in the Var scan

A trial skipped leaf forms in the Var declaration scan. It passed
2,100 tests and 6,649 assertions. Reports and exit codes matched.
Metabase default changed from 17.38 to 17.60 s and data.json default
from 1.605 to 1.728 s. Strict Metabase changed from 18.43 to 17.64 s
with one 19.42 s control, and strict data.json stayed near 1.67 s.
The trial stayed out of the checker.

### Shared primitive type maps

Reusing immutable maps for the common primitive types passed 2,100 tests
and 6,649 assertions. Metabase went from 18.00 to 17.87 s in default mode
and from 18.19 to 18.29 s in strict nil. Both data.json medians stayed
within 0.01 s. The reports and exit codes matched. The timing spread
covered the changes, so the trial stayed out of the checker.

### Unavailable return memo entries

A further Metabase default run of an instrumented `88ed871` build
classified the outcome of each memo lookup. Reports and exit codes
matched the checkpoint. The body phase took 9.03 s wall time.
The coordinator waited for 8.67 s and replayed events for 0.21 s.

| Decision | Body calls | Exclusive body CPU (s) | Guard calls | Exclusive guard CPU (s) |
|---|---:|---:|---:|---:|
| No completed entry | 14,226 | 11.015 | 2,641 | 3.068 |
| Reuse disabled in the current context | 1,303 | 0.833 | 202 | 0.270 |
| Return reads differed | 711 | 0.573 | 54 | 0.070 |
| Predicate proofs differed | 190 | 0.183 | 16 | 0.023 |
| Checking mode or display scope differed | 13 | 0.020 | 0 | 0 |
| Reused | 10,032 | 0.310 | 1,307 | 0.097 |

The CPU totals exclude nested memo calls. An empty entry can be the
first use of its plan, so the first row includes required computation.
The three overlapping `collect-viz-blocks` calls all saw empty entries,
each produced a reusable result, and together used 1.45 CPU s.

### Reuse while a return is being inferred

Commit `7d3681e` lets a body worker wait for an in-progress memo entry
when the same long definition is being inferred under the same
environment and checking mode. The per-check wait graph rejects cycles.
After a wait, the checker validates the completed entry's return reads,
predicate proofs and display scope before reusing it. A mismatch still
runs inference in the caller's context.

All four CLI reports and exit codes matched `88ed871` in both series.
The suite passed 2,103 tests with 6,666 assertions. Tests covered
concurrent reuse with compatible reads, recomputation with a different
read, rejection of a wait cycle, and the `TSP2345` argument error for
a long function returning a string where its caller needs an integer.

| Input | Mode | Series | `88ed871` (s) | `7d3681e` (s) |
|---|---|---|---:|---:|
| Metabase | Default | First | 18.51 | 17.05 |
| Metabase | Strict nil | First | 18.39 | 17.48 |
| Metabase | Default | Repeat | 17.21 | 16.36 |
| Metabase | Strict nil | Repeat | 17.57 | 17.39 |
| data.json 2.5.2 | Default | First | 1.664 | 1.697 |
| data.json 2.5.2 | Strict nil | First | 1.622 | 1.672 |
| data.json 2.5.2 | Default | Repeat | 1.720 | 1.673 |
| data.json 2.5.2 | Strict nil | Repeat | 1.727 | 1.728 |

The first default control included a 19.51 s run. Both candidate runs
were faster than both controls in the repeat in each Metabase mode.
The data.json timing differences were within the observed spread.

In a separate default phase run, the candidate took 7.23 s in body
checking with 6.83 s of coordinator waiting and 0.25 s of replay.
Its workers accumulated 52.30 elapsed worker-seconds including 3.81 s
across 235 memo waits. The preceding stored profile had 8.58 s body wall
time and 62.37 elapsed worker-seconds. Both runs retried two forms.

The rebuilt `7d3681e` JAR was compared with the independently rebuilt
`f362567` JAR in a fresh ABBA on Corretto 26.0.2.1 with a 3 GiB heap.
Each pair had byte-identical JSON and identical exit codes.

| Input | Mode | `f362567` (s) | `7d3681e` (s) | `f362567` RSS (MiB) | `7d3681e` RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 22.850 | 17.542 | 2605 | 2667 |
| Metabase | Strict nil | 22.159 | 17.597 | 2674 | 2662 |
| data.json 2.5.2 | Default | 1.628 | 1.674 | 283 | 279 |
| data.json 2.5.2 | Strict nil | 1.768 | 1.646 | 285 | 271 |

On the rebuilt JAR, a separate profile measured 7.61 s body wall time,
7.18 s of coordinator waiting and 0.25 s of replay. Workers accumulated
55.77 elapsed worker-seconds, with 3.86 s across 199 memo waits. Reading
and parsing took 2.72 s, macro preparation 1.65 s, environment construction
1.17 s, and guard compilation and validation 1.53 s.

A more detailed run after the change recorded one `var-type` evaluation
of `collect-viz-blocks`. It used 0.48 CPU s. The report and exit code
still matched the checkpoint.

### Further HotSpot AOT experiments

For `88ed871`, both timed sides used six processors and Parallel GC.
The control archive was trained on Metabase default. The trial archive
was trained on both corpora in both modes in one JVM with six processors
and Parallel GC. Training took 31.96 s and produced an 86 MiB archive.
All training reports and CLI ABBA reports matched. Metabase default
changed from 11.30 to 11.95 s and strict nil from 11.88 to 12.30 s.
The single-workload archive was faster in this comparison.

The `7d3681e` experiment used one stable JAR on both sides. The candidate
loaded an archive trained in 20.33 s on Metabase default and used six
processors and Parallel GC. The control used the default JVM settings.
Both sides used a 3 GiB maximum heap. Every report matched byte for byte
and all exit codes matched.

| Input | Mode | Default JVM (s) | Tuned AOT JVM (s) | Default RSS (MiB) | Tuned AOT RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 17.321 | 12.419 | 2658 | 1767 |
| Metabase | Strict nil | 17.777 | 12.459 | 2669 | 1765 |
| data.json 2.5.2 | Default | 1.672 | 0.732 | 290 | 207 |
| data.json 2.5.2 | Strict nil | 1.706 | 0.743 | 290 | 213 |

The local JAR and its archive are `target/cold-check/7d3681e.jar` and
`target/cold-check/7d3681e-corretto26.aot`.

An alternate archive trained the same JAR with G1 and eight processors.
Both archives were tested with Parallel GC and six processors. Compared
with the original archive, the alternate archive moved Metabase from
11.720 to 11.706 s in default mode and from 11.864 to 11.975 s in strict
nil. Reports and exit codes matched. The Metabase differences were within
the spread of the individual runs.

### JDK 28 early-access machine-code cache

On the same machine, Temurin `28-beta+26-ea` trained one AOT archive with
`-XX:+AOTCodeCaching` from the stable `7d3681e` JAR. The training run
matched the Corretto 26 Metabase default report and exit code. The
archive included 1,551 Tier 5 compilation entries, and the separate
startup trace reported loading 1,541 of them.
[JDK 28 EA Java command reference](https://download.java.net/java/early_access/jdk28/docs/specs/man/java.html)

Each ABBA side loaded that archive with six processors, Parallel GC and
a 3 GiB heap. The control disabled loading cached machine code and the
candidate enabled it. Within each row, all four reports and exit codes
matched.

| Input | Mode | Code cache off (s) | Code cache on (s) | Off RSS (MiB) | On RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 11.751 | 11.334 | 1739.5 | 1813.0 |
| Metabase | Strict nil | 12.296 | 11.724 | 1748.1 | 1806.3 |
| data.json 2.5.2 | Default | 0.732 | 0.646 | 217.2 | 286.9 |
| data.json 2.5.2 | Strict nil | 0.788 | 0.640 | 216.7 | 290.0 |

Against the Corretto 26 checkpoint, JDK 28 matched the Metabase default
report and both data.json reports. Strict Metabase emitted 23,343
diagnostics, including 19 extra `TSP2531` warnings on fluent calls in
`src/metabase/sql_parsing/core.clj` and `src/metabase/upload/parsing.clj`.
The exit remained 1. A direct read of the JDK 28 `StringBuilder` class
confirmed that the bundled ASM 9.9.1 rejects class file version 72. The
checker consequently falls back to platform nullability for those calls.

### Java bytecode compatibility on JDK 28

Commit `0bc9436` updates ASM to 9.11.1. On Temurin 28, the bundled reader
opens the platform `StringBuilder` class and the strict Metabase report
again matches Corretto 26 byte for byte, with 23,324 diagnostics and
exit 1. The paired test checks that fluent `StringBuilder` and
`DateTimeFormatterBuilder` calls retain a non-null receiver and that
an explicit nil branch still produces `TSP2531`. On Corretto 26 the
suite passed 2,104 tests and 6,668 assertions.
[ASM release notes](https://asm.ow2.io/versions.html)

Both Corretto 26 ABBA comparisons against `7d3681e` matched all four
reports and exits. These timings characterize the compatibility change.

| Input | Mode | First control (s) | First trial (s) | Repeat control (s) | Repeat trial (s) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 17.223 | 16.972 | 16.671 | 16.820 |
| Metabase | Strict nil | 17.773 | 17.990 | 17.112 | 17.115 |
| data.json 2.5.2 | Default | 1.590 | 1.774 | 1.653 | 1.709 |
| data.json 2.5.2 | Strict nil | 1.761 | 1.685 | 1.707 | 1.700 |

A separate native-cache comparison used one stable `f028f58` JAR and
an archive trained with Temurin `28-beta+26-ea`. All four reports
and exit codes matched within the series and with Corretto 26,
including strict Metabase.

| Input | Mode | Code cache off (s) | Code cache on (s) | Off RSS (MiB) | On RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 12.367 | 12.284 | 1716.1 | 1793.3 |
| Metabase | Strict nil | 12.175 | 12.224 | 1716.7 | 1797.2 |
| data.json 2.5.2 | Default | 0.734 | 0.640 | 211.5 | 299.6 |
| data.json 2.5.2 | Strict nil | 0.742 | 0.700 | 216.0 | 299.5 |

The Metabase differences were within the timing spread. Both
data.json modes spent less time and used more peak memory with cached
machine code.

### Malli options parsed by the consuming form

A trial skipped the preliminary option parse for schema forms that
already validate their options. It passed 2,104 tests and 6,668
assertions, including a closed map that emits `TSP2353` for an extra field.
Reports and exit codes matched `7d3681e`. Metabase changed from 16.79 to
16.97 s in default mode and from 16.89 to 17.02 s in strict nil. Both
data.json medians increased. The trial stayed out of the checker.

### Local symbols before Java lookup

A trial returned the local type before attempting Java owner resolution
for a symbol. It passed 2,104 tests with 6,668 assertions, including a
local `String` binding that shadows the Java class. All reports and exit
codes matched `7d3681e`. Metabase changed from 17.69 to 17.71 s in default
mode and from 17.20 to 16.98 s in strict nil. The data.json medians
increased by 0.063 s and 0.032 s. The trial stayed out of the checker.

### Direct normalization for two union operands

A trial passed two non-union operands directly to union normalization
and used the general normalization path when an operand was itself a
union. The suite passed 2,105 tests and 6,672 assertions, including
adjacent cases for two string branches and a nil branch that produces
`TSP2531`. Both series matched every `7d3681e` report and exit code.

| Input | Mode | First control (s) | First trial (s) | Repeat control (s) | Repeat trial (s) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 17.201 | 16.684 | 16.966 | 16.915 |
| Metabase | Strict nil | 17.265 | 16.893 | 17.179 | 17.150 |
| data.json 2.5.2 | Default | 1.633 | 1.661 | 1.650 | 1.688 |
| data.json 2.5.2 | Strict nil | 1.712 | 1.677 | 1.708 | 1.724 |

The repeat reduced the apparent Metabase gains to 51 ms and 29 ms,
within the observed spread. Both data.json medians increased in the
repeat. This result leaves `7d3681e` as the performance baseline.

### Reduction probes after shared return inference

The instrumented `7d3681e` check kept the Metabase default report and
exit code. It recorded 2,184 iterations across 1,557 calls to the
reduction accumulator. Probe evaluation took 1.705 summed CPU s and
the subsequent subtype proofs took 0.434 summed CPU s. Consecutive
iterations never saw the same accumulator by the checker's return
comparison, which also compares metadata and representation.

The two remaining visits to the `collect-viz-blocks` reducer took
0.974 CPU s across 16 iterations, of which 0.385 s was subtype proof.
The last two iterations of each visit accounted for 0.780 CPU s.
Separately, 4,875 transducer construction probes used 0.721 CPU s.
Guard body validation used 4.161 CPU s across 1,269 calls. The
simple single-argument predicate wrapper accounted for one of those
calls and 0.05 ms.

### Reusing union-valued field proofs

Commit `f028f58` reuses a repeated pair of union-valued fields within
one wide map-union invariant. The comparison keeps the operand identities,
environment, proof depth and class resolution context. Checks that track
reasons or trust continue through the original field comparison.

The regression tests cover valid and invalid field unions, including the
recursion depth limit, and a reducer whose caller gets `TSP2345` when a
string replaces an integer. The suite passed 2,106 tests and 6,673
assertions. All three CLI series matched `0bc9436` byte for byte and
preserved every exit code.

| Input | Mode | First control → candidate (s) | Second control → candidate (s) | Third control → candidate (s) |
|---|---|---:|---:|---:|
| Metabase | Default | 17.671 → 17.246 | 17.071 → 16.888 | 17.190 → 16.890 |
| Metabase | Strict nil | 17.080 → 16.983 | 17.685 → 17.083 | 17.256 → 17.065 |
| data.json 2.5.2 | Default | 1.665 → 1.623 | 1.661 → 1.722 | 1.673 → 1.731 |
| data.json 2.5.2 | Strict nil | 1.666 → 1.658 | 1.679 → 1.681 | 1.655 → 1.679 |

The field memo was opened 47 times in a separate Metabase default
trace, with 2,496 hits and 642 misses. Subtype proof CPU time in the
two `collect-viz-blocks` reductions fell from 0.385 to 0.155 s.
Their combined probe and proof time fell from 0.974 to 0.827 CPU s.
These are summed CPU times. The complete CLI medians are in the table.

The rebuilt `f028f58` JAR matched the independently rebuilt `f362567`
reports and exit codes in a new Corretto 26 ABBA.

| Input | Mode | `f362567` (s) | `f028f58` (s) | `f362567` RSS (MiB) | `f028f58` RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 22.171 | 17.012 | 2663.3 | 2661.1 |
| Metabase | Strict nil | 22.243 | 17.056 | 2681.3 | 2667.3 |
| data.json 2.5.2 | Default | 1.633 | 1.665 | 276.7 | 283.3 |
| data.json 2.5.2 | Strict nil | 1.718 | 1.644 | 280.2 | 283.6 |

The fresh default phase trace measured 7.283 s in body checking,
6.945 s of coordinator waits and 0.198 s of return replay. Workers
accumulated 53.201 elapsed worker-seconds, including 3.928 s waiting on
206 in-progress returns. Two forms ran again through the sequential
path. Reading and parsing took 2.294 s, macro preparation 1.878 s,
environment construction 1.213 s and guard work 1.520 s.

### Automatic guard demand and worker waits

A default Metabase trace of `0bc9436` recorded 1,269 guard candidates,
with 4.004 summed CPU s in evaluation. The body phase read 435
candidates. The observed proof dependencies added one more. The 833
unreached candidates accounted for 3.246 CPU s. The guard compile and
evaluation phase in this trace took 1.669 s of wall time.

A separate exact-report trace recorded 4,035 body chunks and 217 waits
for in-progress returns. The workers spent 4.063 summed seconds waiting
and peaked at five simultaneous waits. During 1.939 s of body wall time,
at least one worker awaited a return while another chunk was queued.
The coordinator was waiting for its next chunk during 1.844 s of that
interval. The 0.495 s wait on `collect-viz-blocks` occurred before its
contending chunk reached ordered publication. The `dev-handler` wait
overlapped the head of the publication queue for 0.152 s.

### Validation of automatic guards on demand

A trial started inferred guard validation on its first lookup in a
large cold CLI check. An explicit claim continued through eager
validation. The trial passed 2,107 tests and 6,681 assertions. The
paired case checked a transitive inferred predicate with either a valid
string projection or `TSP2345`. It also verified the diagnostic for
an uncalled explicit claim. Both corpora and modes kept the same JSON
and exit codes as `f028f58`.

| Input | Mode | Control (s) | On demand (s) |
|---|---|---:|---:|
| Metabase | Default | 16.892 | 17.435 |
| Metabase | Strict nil | 17.263 | 17.999 |
| data.json 2.5.2 | Default | 1.651 | 1.682 |
| data.json 2.5.2 | Strict nil | 1.665 | 1.672 |

The separate default trace reduced guard preparation from 1.520 to
0.294 s and increased body checking from 7.283 to 9.439 s. Coordinator
waits increased from 6.945 to 9.094 s. The body phase reused 38 return
inferences from the guard phase, compared with 2,906 on the control.
The runtime cost of moving this work into body checking exceeded the
preparation savings.

### Reusing diagnostic results from guard validation

A trace compared each early definition check to its ordinary body
check. Of 1,269 definitions, 1,174 matched the recorded proof reads,
return observations, namespace display context and checking options.
They differed in file fields and had used 2.472 guard CPU s. Another
92 differed in both file fields and proof reads, accounting for 1.383
guard CPU s.

The trial recorded diagnostics and validated the saved return events,
predicate reads, display and file context before using them in a
body worker. The paired test observed one definition check for a
valid integer call and one for the same call with a string, which
retained the original `TSP2345`. The suite passed 2,107 tests and
6,679 assertions. All four reports and exit codes matched `f028f58`.

| Input | Mode | Control (s) | Reused guard diagnostics (s) |
|---|---|---:|---:|
| Metabase | Default | 17.456 | 17.356 |
| Metabase | Strict nil | 16.744 | 17.313 |
| data.json 2.5.2 | Default | 1.703 | 1.649 |
| data.json 2.5.2 | Strict nil | 1.688 | 1.731 |

Both strict Metabase candidate runs took longer than both controls.
The retained optimization is the field-proof memo in `f028f58`.

### Body workers while another return is pending

A trial used a ForkJoinPool with up to four additional workers for
managed waits. A regression test exercises queued work that releases
two waiting workers. The suite passed 2,107 tests and 6,676 assertions.
All four reports and exit codes matched `f028f58`.

| Input | Mode | Control (s) | Managed waits (s) |
|---|---|---:|---:|
| Metabase | Default | 16.918 | 16.488 |
| Metabase | Strict nil | 17.155 | 17.885 |
| data.json 2.5.2 | Default | 1.611 | 1.688 |
| data.json 2.5.2 | Strict nil | 1.701 | 1.657 |

The separate default trace recorded 241 waits with a peak of seven
waiting workers. Waits accumulated 5.074 worker-seconds. Its body
phase took 7.290 s and still used the sequential path for two forms.
The full CLI comparison favored the managed pool in default mode and
the fixed pool in strict nil. Both strict candidate runs exceeded
both strict controls.

### Repeated named Malli schemas

The `f028f58` macro preparation trace recorded 4,359 root reads of named
keyword schemas with 2.264 summed CPU s. In the preparation workers,
508 named roots were read repeatedly with the same registry entry and
literal Var table. Reads after the first accounted for 2.130 CPU s,
including both keyword and symbol roots. The largest case was
`:metabase.lib.schema/query`, with 871 reads and 0.968 CPU s after the
first read. The trace kept the Metabase default JSON and exit code.

Commit `2564599` caches complete qualified keyword schema reads within
one preparation pass. A hit requires the same registry and literal Var
table. Recursive reads inside a root retain their original budget and
active references. The paired test exercises one key in two registries
and the `TSP2345` for the wrong declared argument type. The suite
passed 2,107 tests and 6,675 assertions.

The instrumented candidate expanded 1,518 named keyword roots, taking
0.717 CPU s, compared with 4,359 expansions and 2.264 CPU s on the
control. The full macro preparation phase moved from 1.936 to 1.188 s
in these traces.

| Input | Mode | First control → candidate (s) | Second control → candidate (s) | Third control → candidate (s) |
|---|---|---:|---:|---:|
| Metabase | Default | 17.107 → 16.666 | 17.263 → 17.770 | 16.843 → 16.363 |
| Metabase | Strict nil | 17.298 → 16.767 | 17.809 → 17.272 | 16.879 → 17.404 |
| data.json 2.5.2 | Default | 1.684 → 1.679 | 1.707 → 1.686 | 1.635 → 1.732 |
| data.json 2.5.2 | Strict nil | 1.687 → 1.632 | 1.652 → 1.719 | 1.633 → 1.668 |

The default JVM series varied in both Metabase modes. Two additional
ABBA series used Corretto AOT with a separate archive trained for each
JAR, six processors and Parallel GC on both sides. Both candidate runs
beat both controls in both Metabase modes in each series. Every
comparison across the five series matched the JSON bytes and exit
codes.

| Input | Mode | AOT control → candidate (s) | AOT repeat control → candidate (s) |
|---|---|---:|---:|
| Metabase | Default | 11.621 → 11.159 | 11.464 → 11.019 |
| Metabase | Strict nil | 11.696 → 11.250 | 11.821 → 11.501 |
| data.json 2.5.2 | Default | 0.718 → 0.759 | 0.782 → 0.719 |
| data.json 2.5.2 | Strict nil | 0.744 → 0.765 | 0.771 → 0.770 |

### Corretto AOT on the rebuilt field-proof JAR

The comparison used `target/cold-check/f028f58.jar` on both sides.
The control used the default JVM settings. The candidate loaded the
Corretto 26 archive trained on Metabase default and used six processors
and Parallel GC. Both used a 3 GiB maximum heap. All reports and exits
matched.

| Input | Mode | Default JVM (s) | Tuned AOT JVM (s) | Default RSS (MiB) | Tuned AOT RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 17.756 | 12.213 | 2661.4 | 1750.1 |
| Metabase | Strict nil | 17.907 | 11.890 | 2674.7 | 1760.8 |
| data.json 2.5.2 | Default | 1.626 | 0.837 | 283.0 | 207.8 |
| data.json 2.5.2 | Strict nil | 1.641 | 0.780 | 270.5 | 208.3 |

Corretto 26 loaded `target/cold-check/f028f58-corretto26.aot` with
`-XX:AOTMode=on`. The startup log confirms the cache path and layout.

### Rebuilt Malli checkpoint

The `2564599` rebuild was compared directly with `f362567` on the default
Corretto 26 JVM. All four rows matched the checkpoint JSON and exit codes.

| Input | Mode | f362567 (s) | 2564599 (s) | f362567 RSS (MiB) | 2564599 RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 22.331 | 17.747 | 2670.9 | 2662.5 |
| Metabase | Strict nil | 21.973 | 16.388 | 2675.3 | 2660.2 |
| data.json 2.5.2 | Default | 1.619 | 1.708 | 277.7 | 280.3 |
| data.json 2.5.2 | Strict nil | 1.650 | 1.671 | 284.2 | 267.8 |

Separate default and strict phase traces took 7.357 and 7.504 s in body
checking. The coordinator spent 6.976 and 7.121 s waiting for the next
ordered result. Workers accumulated 3.770 and 4.350 s across 214 and 212
return memo waits, respectively. Macro preparation took 1.270 and 1.327 s.

With six processors, Parallel GC and a separately trained Corretto AOT
archive for each official JAR, the follow-up ABBA gave these results.

| Input | Mode | f028f58 (s) | 2564599 (s) | f028f58 RSS (MiB) | 2564599 RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 11.819 | 11.515 | 1757.3 | 1741.1 |
| Metabase | Strict nil | 11.672 | 11.352 | 1776.8 | 1732.5 |
| data.json 2.5.2 | Default | 0.774 | 0.720 | 210.7 | 207.4 |
| data.json 2.5.2 | Strict nil | 0.773 | 0.738 | 210.8 | 211.7 |

The same `2564599` JAR and archive were also tested with five processors
instead of six. The first series fell within the timing spread. In the
repeat, both Metabase default runs favored five processors and both
strict-nil runs favored six. All reports and exit codes matched.

| Input | Mode | First six → five (s) | Repeat six → five (s) |
|---|---|---:|---:|
| Metabase | Default | 11.783 → 11.719 | 11.364 → 11.219 |
| Metabase | Strict nil | 12.409 → 12.245 | 11.248 → 11.613 |
| data.json 2.5.2 | Default | 0.768 → 0.733 | 0.795 → 0.741 |
| data.json 2.5.2 | Strict nil | 0.791 → 0.751 | 0.790 → 0.741 |

A separate six-processor GC trace measured 47 pauses totaling 0.998 s,
of which 0.501 s fell within the first three seconds of the process.

### Results after a pending return is published

A separate trace counted whether workers reused the return after a wait
and kept both Metabase reports byte identical to `f362567`. Workers in
default mode reused the result after 188 of 234 waits, covering 3.652
summed worker-seconds. The 46 waits followed by fresh inference accounted
for 0.657 worker-seconds. In strict nil these figures were 189 of 222 and
3.096 worker-seconds for reuse, plus 33 waits and 0.491 worker-seconds
before fresh inference. Reuse followed the longest waits for
`slackbot.streaming/send-response`, `slackbot.streaming/collect-viz-blocks`
and `metabot.tools.construct/execute-representations-query` in both modes.
The intervals measure worker waits. The coordinator and other workers
can make progress during those intervals.

The scheduling trial ran each ordered chunk on a virtual thread. A fair
semaphore retained the existing concurrency limit, and a worker released
its permit while waiting for an in-progress return. A queued chunk could
use that slot, and the original worker reacquired a permit before inference
continued. The suite passed 2,108 tests and 6,679 assertions, including a
case with two waiting workers and a queued chunk. Both full CLI series
preserved every report byte and exit code.

| Input | Mode | First control → candidate (s) | Repeat control → candidate (s) |
|---|---|---:|---:|
| Metabase | Default | 16.596 → 16.814 | 17.270 → 17.382 |
| Metabase | Strict nil | 17.102 → 16.630 | 17.708 → 17.577 |
| data.json 2.5.2 | Default | 1.672 → 1.780 | 1.679 → 1.716 |
| data.json 2.5.2 | Strict nil | 1.789 → 1.669 | 1.684 → 1.658 |

Both default medians rose. In strict nil the controls and candidates
overlapped in both series. The checker retains the fixed worker pool.

### Initial young generation with Corretto AOT

Both sides ran the same `2564599` JAR and AOT archive with six processors
and Parallel GC. The candidate added `-XX:NewSize=512m`. All reports and
exit codes matched.

| Input | Mode | First control → candidate (s) | Repeat control → candidate (s) |
|---|---|---:|---:|
| Metabase | Default | 11.240 → 11.187 | 11.484 → 11.311 |
| Metabase | Strict nil | 11.787 → 11.391 | 11.887 → 12.218 |
| data.json 2.5.2 | Default | 0.740 → 0.730 | 0.730 → 0.687 |
| data.json 2.5.2 | Strict nil | 0.741 → 0.738 | 0.773 → 0.791 |

In the separate default GC trace the setting reduced the pause count
from 47 to 28. Total paused time went from 0.998 to 1.158 s. In the
first three seconds it went from 0.501 to 0.605 s. Peak RSS on data.json
rose by 112–123 MiB across the two series. The six-processor setup used
for the final comparison uses the JVM's default young-generation sizing.

### Compact object headers with Corretto AOT

The experiment trained a separate cache for `-XX:+UseCompactObjectHeaders`
using the same `2564599` JAR, six processors and Parallel GC. Both sides
produced the same JSON and exit codes. The Metabase medians moved from
11.611 to 11.200 s in default and 11.228 to 11.680 s in strict nil. Peak
RSS moved from 1,742.4 to 1,709.2 MiB and from 1,736.5 to 1,721.3 MiB,
respectively. The data.json medians moved from 0.748 to 0.734 s in
default and 0.774 to 0.702 s in strict nil.

The repeat reused both archives. The Metabase medians were 11.272 →
11.274 s in default and 11.315 → 11.206 s in strict nil. Peak RSS was
1,731.9 → 1,708.1 MiB and 1,740.0 → 1,710.7 MiB, respectively. The
data.json medians were 0.736 → 0.729 s and 0.744 → 0.765 s. All report
bytes and exit codes matched. The repeat confirmed the Metabase RSS
reduction. The speed differences varied across the two series.

### Caching unavailable Malli roots

An additional trial cached nil outcomes for repeated root schema reads
using the same registry and literal definitions. A paired test exercised
an unsupported root alongside a supported root with the same keyword in
another registry and checked its `TSP2345` diagnostic. The suite passed
2,108 tests and 6,677 assertions. Separate standard and six-processor AOT
series both kept the report bytes and exit codes.

| Input | Mode | Standard control → candidate (s) | AOT control → candidate (s) |
|---|---|---:|---:|
| Metabase | Default | 16.369 → 16.656 | 11.695 → 12.136 |
| Metabase | Strict nil | 16.896 → 16.221 | 12.392 → 12.063 |
| data.json 2.5.2 | Default | 1.636 → 1.753 | 0.745 → 0.724 |
| data.json 2.5.2 | Strict nil | 1.691 → 1.669 | 0.764 → 0.735 |

The default Metabase median rose in both series. The checker keeps the
cache for successfully expanded roots.

### Compiler threads with Corretto AOT

The same `2564599` JAR and AOT archive ran with Parallel GC and six
processors on both sides. `-XX:CICompilerCount=4` replaced the default
three compiler threads on the candidate. All reports and exits matched.
Metabase moved from 11.303 to 11.193 s in default and from 11.324 to
11.435 s in strict nil. The data.json medians were 0.747 → 0.813 s and
0.785 → 0.840 s. These results favor the default compiler-thread setting.

### Nominal type stripping

A separate Metabase trace recorded 1,316,477 calls through the generic
field-stripping path. Of those, 1,004,175 repeated a recently seen object
identity for a combined 1.170 CPU s in the measured path. Most of that
time was spent scanning collection and map types whose fields were already
nominal. The trace preserved the full report and exit code.

A worker-local identity cache was tested against `2564599`. The suite
passed 2,109 tests with 6,681 assertions, including metadata, identity
collisions and a paired field type diagnostic. The CLI reports and codes
were identical. Metabase medians rose in both modes.

| Input | Mode | 2564599 (s) | Worker-local cache (s) |
|---|---|---:|---:|
| Metabase | Default | 16.564 | 17.114 |
| Metabase | Strict nil | 16.664 | 16.935 |
| data.json 2.5.2 | Default | 1.661 | 1.721 |
| data.json 2.5.2 | Strict nil | 1.710 | 1.685 |

A second trial skipped the walk when the field count and known nominal
keys accounted for every field in a small structural type. The tests
covered metadata, a platform flag and the same paired field diagnostic.
The suite passed 2,109 tests and 6,693 assertions. Both CLI series returned
the exact reports and exit codes. The strict-nil timing reversed in the
repeat, so the checker retains its existing stripping path.

| Input | Mode | First control → candidate (s) | Repeat control → candidate (s) |
|---|---|---:|---:|
| Metabase | Default | 16.216 → 16.129 | 16.712 → 16.453 |
| Metabase | Strict nil | 16.970 → 16.686 | 16.979 → 17.205 |
| data.json 2.5.2 | Default | 1.620 → 1.713 | 1.692 → 1.656 |
| data.json 2.5.2 | Strict nil | 1.665 → 1.707 | 1.627 → 1.671 |

## Final verification

The final JAR was rebuilt from `4282227` after `clojure -M:test` passed
2,107 tests and 6,675 assertions. Each row is a fresh four-process ABBA
of `check --json --no-incremental` on the same Apple M1 and Corretto
26.0.2.1, with the default JVM settings and a 3072 MiB maximum heap.
All JSON reports matched the independently rebuilt `f362567` JAR byte
for byte, including diagnostic order and trust counts. Exit codes and
source, classpath and configuration manifests also matched.

| Input | Mode | f362567 (s) | Final (s) | f362567 RSS (MiB) | Final RSS (MiB) | Diagnostics | Exit |
|---|---|---:|---:|---:|---:|---:|---:|
| Metabase, 1,966 files | Default | 21.808 | 16.649 | 2672.6 | 2659.4 | 21,643 | 1 |
| Metabase, 1,966 files | Strict nil | 22.521 | 17.762 | 2673.2 | 2667.3 | 23,324 | 1 |
| data.json 2.5.2 | Default | 1.665 | 1.709 | 280.2 | 287.8 | 48 | 0 |
| data.json 2.5.2 | Strict nil | 1.726 | 1.651 | 273.9 | 292.7 | 91 | 1 |

Separate phase runs of the final JAR matched both Metabase reports and
exit codes. Body checking remains the longest phase. Waiting for the next
ordered chunk accounts for most of the coordinator's time in that phase.

| Measurement | Default (s) | Strict nil (s) |
|---|---:|---:|
| Read and parse wall time | 2.245 | 2.572 |
| Macro preparation wall time | 1.260 | 1.186 |
| Environment build wall time | 1.291 | 1.219 |
| Guard compilation and validation wall time | 1.531 | 1.599 |
| Body wall time | 7.096 | 7.738 |
| Coordinator waiting for chunks | 6.750 | 7.275 |
| Coordinator replaying return events | 0.197 | 0.310 |
| Summed elapsed body worker time | 51.859 | 57.154 |
| Summed return memo wait time across workers | 3.979 | 3.823 |

The sequential path rechecked two forms in each profile. Coordinator
waiting and replay are included in the body wall time. The worker times
can overlap one another and the coordinator.

A separate ABBA used the final JAR on both sides. The candidate loaded a
Corretto archive trained on default Metabase with six processors and
Parallel GC. Both sides used the same 3072 MiB maximum heap. Each JVM
ran the full check and emitted the checkpoint report with its original
exit code. A separate startup log confirmed AOT-linked classes were in use.

| Input | Mode | Default JVM (s) | AOT with six processors (s) | Default RSS (MiB) | AOT RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 16.099 | 10.977 | 2661.6 | 1734.2 |
| Metabase | Strict nil | 16.356 | 11.334 | 2667.8 | 1752.4 |
| data.json 2.5.2 | Default | 1.631 | 0.779 | 276.0 | 210.6 |
| data.json 2.5.2 | Strict nil | 1.655 | 0.755 | 277.4 | 210.2 |

Two more ABBA series compared six and seven processors using that same
JAR and archive. All four reports and exits matched in both series.

| Input | Mode | First six → seven (s) | Repeat six → seven (s) |
|---|---|---:|---:|
| Metabase | Default | 11.090 → 10.881 | 11.177 → 10.902 |
| Metabase | Strict nil | 11.653 → 11.083 | 11.261 → 11.308 |
| data.json 2.5.2 | Default | 0.704 → 0.699 | 0.725 → 0.718 |
| data.json 2.5.2 | Strict nil | 0.768 → 0.791 | 0.740 → 0.766 |

Seven processors sped up each default Metabase run relative to the controls.
Strict-nil time moved in opposite directions across the two Metabase series.
The table comparing the final JAR with and without AOT uses six processors
on the tuned side for both modes.

The 10 s Metabase median and the subsequent 5 s target remain open.
The final JAR and its trained archive are `target/cold-check/final.jar`
and `target/cold-check/final-corretto26.aot`.

The local archive `target/cold-check/f362567-continuation.tar.gz` retains
complete CLI outputs, commands, input digests, per-process times and peak
RSS for the reproduction and experiments. Its repeated reports are tar
hard links to identical contents. An archive check verified the input
manifests, full reports, exit codes and checkpoint and final JAR hashes
recorded for the reproduction and final matrices. The separately rebuilt
checkpoint JAR is `target/cold-check/f362567.jar`.

## Follow-up on the type checker

The control is the packaged CLI from `f9356d6`. A fresh default-mode JFR
run matched the Metabase checkpoint report and exit code. The nearest
Typespec frame during body visits was `infer-list` in 81 samples,
`sub1?` in 55 and the union normalizer's reduction function in 27.
The subtype comparison `ordinary-sub?` appeared on 245 visit stacks.

### Comparing types with a single alternative

The trial sent comparisons directly to the existing subtype check when
both operands had one member. Structural comparisons still charged a
proof depth level. References, computed members and strict platform
nullability retained their existing paths. The suite passed 2,109 tests
and 6,682 assertions, including a paired map return with `TSP2322`.
All four ABBA series matched the reports and exit codes for both corpora.

| Runtime | Mode | First control → candidate (s) | Repeat control → candidate (s) |
|---|---|---:|---:|
| Standard | Default | 15.408 → 15.262 | 14.576 → 14.934 |
| Standard | Strict nil | 15.971 → 16.487 | 14.822 → 15.089 |
| AOT | Default | 10.950 → 10.848 | 10.033 → 10.172 |
| AOT | Strict nil | 11.463 → 11.227 | 10.529 → 11.824 |

Both Metabase modes slowed in the repeat on both runtimes. The checker
keeps the existing subtype traversal.

### Normalizing unions that contain `any`

The duplicate-member trace from the same control recorded 30,477 pairs
of plain primitive types. Reconciling their shapes and JVM evidence used
0.305 summed CPU s under instrumentation. The trial instead targeted a
case that can avoid traversing an entire union. Once the normalizer sees
`any`, only evidence from the original inputs can affect the result.

A generated CLI fixture checks 1,024 functions that join an explicit
`any` branch with a return type of 2,048 keyword alternatives. Both modes
reported one deliberate `TSP2345`, recorded 1,024 `any` trust sites and
exited with status 1. Every report matched byte for byte.

| Mode | Control (s) | Early termination (s) | Control RSS (MiB) | Early termination RSS (MiB) |
|---|---:|---:|---:|---:|
| Default | 2.028 | 1.676 | 1051.9 | 323.7 |
| Strict nil | 1.998 | 1.580 | 1039.7 | 312.7 |

On Metabase the standard medians were 16.321 → 17.758 s and
14.903 → 14.961 s. The repeat measured 14.758 → 14.561 s and
14.963 → 15.260 s. With separately trained AOT archives they moved from
11.174 to 10.095 s and from 11.182 to 11.648 s. Data.json with AOT moved
from 0.816 to 1.073 s and from 0.851 to 1.006 s. Every report and exit
code matched the control. The Metabase results motivated a narrower
trial for a leading `any`, with the regular normalization loop retained.

Recognizing a leading `any` at every union call improved the generated
fixture again. Default changed from 2.152 to 1.767 s and 903.2 to 324.0
MiB. Strict nil changed from 2.046 to 1.611 s and 962.9 to 323.8 MiB.
Metabase changed from 15.476 to 16.831 s in the standard default run
and from 16.411 to 16.226 s in strict nil. AOT medians were 10.845 →
10.909 s and 11.323 → 11.107 s. Both standard default candidate runs
took longer than both controls. The reports and exits matched in every
comparison.

### Direct nilability checks for ordinary types

A trial looked for nil directly when a type had one member and no bound
or platform expansion. The tests covered references, rigid bounds, strict
platform types and the `TSP2531` diagnostic for an unguarded parameter.
The suite passed 2,109 tests and 6,683 assertions. Both corpus comparisons
matched the control reports and exits.

| Metabase mode | First control → candidate (s) | Repeat control → candidate (s) |
|---|---:|---:|
| Default | 14.993 → 15.061 | 16.072 → 15.191 |
| Strict nil | 16.966 → 15.330 | 17.035 → 18.006 |

Both candidate runs in the strict-nil repeat took longer than both
controls. The checker retains the current member-based nilability check.

### Joining already checked conditional branches

Commit `aa30b37` specializes the join of two checked branch results. When
the left result is `any` and the right result is a union, the join reads
the evidence from both inputs in order and returns `any` without
expanding the right branch's alternatives. Branch evaluation and
continuation handling still happen before the join. The regression
tests cover a valid trusted call, a `TSP2345` when the trust directive is
removed, a `TSP2345` inside the other branch despite the leading `any`, and
preservation of type metadata. The suite passed 2,109 tests and 6,683
assertions.

| Wide-union fixture mode | f9356d6 (s) | Scoped join (s) | f9356d6 RSS (MiB) | Scoped join RSS (MiB) |
|---|---:|---:|---:|---:|
| Default | 2.276 | 1.679 | 969.0 | 313.1 |
| Strict nil | 2.108 | 1.724 | 973.3 | 316.3 |

Each scoped join run beat both controls on the generated fixture. Its
report and exit code matched in both modes. The initial standard
Metabase medians were 16.200 → 16.199 s in default and 16.256 → 15.895 s
in strict nil. The initial data.json medians were 1.564 → 1.671 s and
1.717 → 1.652 s. All four real-project reports and exit codes matched.

With separately trained Corretto AOT archives, six processors and
Parallel GC on both sides, the initial Metabase medians were
10.846 → 10.635 s in default and 11.084 → 10.819 s in strict nil.
Both candidate observations were shorter than both controls in each
Metabase mode. The data.json medians were 0.678 → 0.724 s and
0.713 → 0.736 s. The reports and exit codes matched in all four cases.

### Rebuilt `aa30b37` checkpoint

The committed sources passed `clojure -M:test` with 2,109 tests and 6,683
assertions. The rebuilt JAR ran `check --json --no-incremental` in fresh
Corretto 26.0.2.1 JVMs with a 3072 MiB maximum heap. The independent
`f362567` control and `aa30b37` matched byte for byte, with equal exits.

| Input | Mode | f362567 (s) | aa30b37 (s) | f362567 RSS (MiB) | aa30b37 RSS (MiB) | Diagnostics | Exit |
|---|---|---:|---:|---:|---:|---:|---:|
| Metabase | Default | 22.563 | 16.209 | 2571.7 | 2658.9 | 21,643 | 1 |
| Metabase | Strict nil | 21.571 | 16.231 | 2674.3 | 2663.9 | 23,324 | 1 |
| data.json 2.5.2 | Default | 1.624 | 1.585 | 273.5 | 277.9 | 48 | 0 |
| data.json 2.5.2 | Strict nil | 1.642 | 1.554 | 279.4 | 276.0 | 91 | 1 |

A fresh standard comparison against `f9356d6` also matched every report
and exit code. The Metabase timing differences fell within the spread of
the two standard series.

| Input | Mode | f9356d6 (s) | aa30b37 (s) | f9356d6 RSS (MiB) | aa30b37 RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 15.727 | 15.843 | 2663.8 | 2656.5 |
| Metabase | Strict nil | 16.325 | 16.453 | 2672.0 | 2668.5 |
| data.json 2.5.2 | Default | 1.657 | 1.624 | 277.1 | 291.3 |
| data.json 2.5.2 | Strict nil | 1.617 | 1.593 | 268.3 | 272.6 |

Separate phase runs of `aa30b37` matched the checkpoint reports and exit
codes. Body wall time was 7.315 s in default and 7.371 s in strict nil.
Waiting for the next chunk occupied 6.947 and 6.957 s of that wall time.
Coordinator replay occupied 0.215 and 0.242 s. Workers accumulated 54.858
and 53.822 elapsed worker-seconds, which can overlap coordinator work.
The sequential path rechecked two forms in each run.

The rebuilt JAR repeated the wide-union comparison against `f9356d6`.
Reports, trust counts and exit codes matched in both modes.

| Wide-union fixture mode | f9356d6 (s) | aa30b37 (s) | f9356d6 RSS (MiB) | aa30b37 RSS (MiB) |
|---|---:|---:|---:|---:|
| Default | 2.263 | 1.689 | 1045.0 | 318.6 |
| Strict nil | 2.085 | 1.721 | 1039.4 | 317.8 |

The AOT repeat against `f9356d6` used a separately trained archive for
each JAR, six processors and Parallel GC. It preserved the JSON and exit
codes. A separate startup log confirms that the rebuilt JAR loaded its
AOT-linked classes.

| Input | Mode | f9356d6 (s) | aa30b37 (s) | f9356d6 RSS (MiB) | aa30b37 RSS (MiB) |
|---|---|---:|---:|---:|---:|---:|
| Metabase | Default | 11.007 | 11.362 | 1743.9 | 1738.4 |
| Metabase | Strict nil | 11.017 | 11.218 | 1765.4 | 1736.0 |
| data.json 2.5.2 | Default | 0.711 | 0.723 | 208.5 | 207.6 |
| data.json 2.5.2 | Strict nil | 0.714 | 0.718 | 209.8 | 209.6 |

Metabase moved in opposite directions across the two AOT series. Both
wide-union series confirmed lower time and peak RSS in both modes.

The artifacts are `target/cold-check/aa30b37.jar`,
`target/cold-check/aa30b37-corretto26.aot` and
`target/cold-check/typechecking-followup-aa30b37.tar.gz`. The last archive
contains full reports, exit codes, wall times, RSS, input manifests and
the generated fixture. Its checkpoint reports and run records were
verified against the saved JARs.

## Literal checks and body scheduling

This follow-up uses the `aa30b37` JAR shipped with `af7996c` as the
control. A separately instrumented JAR reproduced both Metabase reports
and exits. The extra map checks after proved assignments performed 2,155
field proofs in default mode and 2,175 in strict nil. Those proofs used
0.028 and 0.031 summed CPU s, respectively. In the same runs, the
coordinator waited 6.961 and 7.207 s for the next body chunk.

The first candidate looked only for extra keys in the outer literal when
its type was already proved compatible. The paired test used an accepted
call and one with a misspelled key, checking the `TSP2353` location and
code. All 2,110 tests and 6,684 assertions passed. Metabase and data.json
matched all report bytes and exit codes. The ordinary Metabase series
included a 27.627 s candidate observation during high host load.

Code review found that a map-valued field also uses the `TSP2353` code
when its structural mismatch has an unexpected key. The first candidate
discarded that check. The revised candidate checks every map-valued field
as before and skips the checks for absent required keys and other field
types, whose diagnostic codes are filtered after the outer proof.

The generated map fixture checks 385 calls with 48 collection-valued
fields each. The final call produces one `TSP2353` for a misspelled key.
The first default ABBA measured 2.374 → 2.267 s, and strict nil measured
2.499 → 2.352 s. The four JVMs per mode produced identical reports and
exit status 1.

A second candidate handled undecorated scalar literals directly when
expression observations and coverage were disabled. The tests exercised
directives and `type-at`. All 2,110 tests and 6,687 assertions passed,
and the real-project reports and exits matched. Metabase default moved
from 21.765 to 22.739 s and strict nil from 20.230 to 19.497 s. The
results varied by mode and do not establish a general speedup.

The repeat on wide maps measured 2.408 → 2.237 s in default and
2.323 → 2.259 s in strict nil. Both candidate measurements beat both
controls in each mode and the JSON remained identical.

The revised map candidate retained the byte-identical reports and exit
codes across both real projects, and its 2,110 tests and 6,684 assertions
passed. It beat both controls on the wide-map fixture in both modes
while preserving the expected `TSP2353` and exit status 1. Metabase was
slower in that series. Other processes were active during the measurement
and the strict-nil controls ranged from 20.822 to 24.811 s.

| Input | Mode | aa30b37 (s) | Revised map checks (s) | aa30b37 RSS (MiB) | Revised map checks RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 18.394 | 19.591 | 2645.1 | 2658.9 |
| Metabase | Strict nil | 22.816 | 25.846 | 2545.6 | 2588.7 |
| data.json 2.5.2 | Default | 2.214 | 2.205 | 276.2 | 278.4 |
| data.json 2.5.2 | Strict nil | 2.152 | 2.211 | 279.3 | 277.1 |
| Wide-map fixture | Default | 2.835 | 2.763 | 477.9 | 478.6 |
| Wide-map fixture | Strict nil | 2.923 | 2.755 | 499.6 | 481.3 |

The Metabase trace counted 180,408 visits eligible for the scalar path in
default mode and 181,250 in strict nil. A separate count of second
return proofs after a successful check found 2,016 and 2,005 eligible
checks. They used about 0.043 summed CPU s in each mode.

The scheduler trace captured the 4,035 chunks in each Metabase mode.
Both reports and exits matched the checkpoint. Workers used 28.304 and
30.443 actual CPU seconds during body checking. The coordinator waited
7.548 and 8.158 s elapsed. In those intervals, a worker slot was idle
with an empty queue and additional chunks yet to be submitted for 1.095
and 0.986 s, respectively. Queued work and a worker parked on an
in-progress return overlapped coordinator waits for 1.998 and 1.991 s.

The longest wait in the default trace was 0.613 s for `slackbot.api`
lines 151–288. The worker used 0.027 CPU s and spent 0.555 s waiting
for `slackbot.streaming/send-response`. In strict nil the same chunk
delayed the coordinator by 0.538 s and used 0.430 CPU s without a memo
wait. A FIFO simulation holding measured chunk durations fixed estimated
8.102 → 7.744 s in default and 8.656 → 8.329 s in strict nil for 64 → 96
pending chunks. The simulation keeps memo waits and CPU times fixed.

The same chunk also accounted for the largest single period with idle
slots and additional unsubmitted work, 0.461 s in default and 0.376 s
in strict nil. The first ABBA changed only the window on one JAR and
matched all four reports and exits.

| Input | Mode | 64 pending chunks (s) | 96 pending chunks (s) |
|---|---|---:|---:|
| Metabase | Default | 18.140 | 18.131 |
| Metabase | Strict nil | 18.971 | 18.326 |
| data.json 2.5.2 | Default | 1.780 | 1.778 |
| data.json 2.5.2 | Strict nil | 1.750 | 1.785 |

The repeat used the same JAR and changed only the submission window
again. With 96 pending chunks, both Metabase strict-nil runs finished
before both controls in each series. The strict-nil median fell by
3.4% in the first series and 8.1% in the second. The default and
data.json differences were within the variation of the series. An
eight-worker run now allows 96 pending chunks in `d8cca82`. The
coordinator still publishes results in source order and replays each
preview against the published return table.

| Input | Mode | 64 pending chunks (s) | 96 pending chunks (s) | 64 RSS (MiB) | 96 RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 23.928 | 23.635 | 2534.0 | 2659.1 |
| Metabase | Strict nil | 21.376 | 19.645 | 2665.7 | 2660.4 |
| data.json 2.5.2 | Default | 1.768 | 1.792 | 270.0 | 275.9 |
| data.json 2.5.2 | Strict nil | 1.805 | 1.843 | 286.5 | 289.8 |

### Indexing known keys on wide maps

A separate trial built a key set when both maps had more than eight
keys. It retained the original key order for suggestions. All 2,111
tests and 6,686 assertions passed. The packaged checker matched all
real-project reports and exits, with Metabase moving from 18.679 to
18.714 s in default and from 18.874 to 19.404 s in strict nil. On the
wide-map fixture, the version with a key set and the first candidate
above measured 2.397 → 2.216 s in default and 2.404 → 2.230 s in
strict nil against `aa30b37`. Isolating the key set against the first
candidate gave 2.491 → 2.406 s and 2.229 → 2.282 s, respectively,
with identical JSON and exit codes. The default and strict timings
moved in different directions.

### Rebuilt `d8cca82` checkpoint

The committed source passed 2,109 tests and 6,683 assertions. A new JAR
ran the same four cold CLI comparisons against the independently
rebuilt `f362567` control with Corretto 26.0.2.1 and a 3072 MiB heap.
The report bytes and exit codes matched on every run.

| Input | Mode | f362567 (s) | d8cca82 (s) | f362567 RSS (MiB) | d8cca82 RSS (MiB) | Diagnostics | Exit |
|---|---|---:|---:|---:|---:|---:|---:|
| Metabase, 1,966 files | Default | 24.906 | 18.656 | 2577.9 | 2666.0 | 21,643 | 1 |
| Metabase, 1,966 files | Strict nil | 24.368 | 19.196 | 2674.3 | 2664.5 | 23,324 | 1 |
| data.json 2.5.2 | Default | 1.792 | 1.841 | 273.5 | 276.7 | 48 | 0 |
| data.json 2.5.2 | Strict nil | 1.781 | 1.829 | 268.1 | 278.7 | 91 | 1 |

The first comparison against `aa30b37` used the rebuilt JAR and the
same standard JVM settings. All four reports and exits matched.
Default Metabase was effectively unchanged and strict nil rose by
0.153 s, within the 0.680 s control range.

| Input | Mode | aa30b37 (s) | d8cca82 (s) | aa30b37 RSS (MiB) | d8cca82 RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 18.291 | 18.286 | 2664.6 | 2665.3 |
| Metabase | Strict nil | 18.830 | 18.983 | 2658.6 | 2666.3 |
| data.json 2.5.2 | Default | 1.794 | 1.902 | 268.9 | 274.7 |
| data.json 2.5.2 | Strict nil | 1.880 | 1.771 | 275.9 | 279.3 |

The rebuilt comparison was repeated with the same JARs. Strict nil was
0.345 s slower in the repeat and default fell within the control range.
Commit `1a12c29` restored the 64-chunk window on eight processors after
the two rebuilt strict-nil medians rose.

| Input | Mode | aa30b37 (s) | d8cca82 (s) | aa30b37 RSS (MiB) | d8cca82 RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 19.204 | 19.040 | 2551.5 | 2660.4 |
| Metabase | Strict nil | 18.980 | 19.325 | 2662.0 | 2648.8 |
| data.json 2.5.2 | Default | 1.737 | 1.838 | 265.1 | 278.2 |
| data.json 2.5.2 | Strict nil | 1.845 | 1.810 | 282.7 | 274.8 |

Separate phase runs of the rebuilt JAR preserved both Metabase reports
and exits. The coordinator replay was under a quarter second in both
modes. The two sequential fallbacks remained in each mode.

| Phase | Default (s) | Strict nil (s) |
|---|---:|---:|
| Read and parse | 2.526 | 2.470 |
| Macro preparation | 1.407 | 1.412 |
| Environment build | 1.408 | 1.421 |
| Guard compilation and validation | 1.664 | 1.690 |
| Body wall time | 8.631 | 8.787 |
| Coordinator waiting for chunks | 8.288 | 8.398 |
| Coordinator replaying return events | 0.172 | 0.236 |
| Summed elapsed body worker time | 65.556 | 66.859 |

The detailed trace with 96 pending chunks also kept both reports and
exit codes. Compared with the earlier 64-chunk traces, the coordinator
spent less time waiting while a worker was idle and the work queue
was empty. Worker CPU time and the periods with a parked worker
alongside queued work increased in these individual traces.

| Body trace measurement | Default, 64 → 96 | Strict nil, 64 → 96 |
|---|---:|---:|
| Coordinator wait (s) | 7.548 → 7.883 | 8.158 → 8.371 |
| Coordinator wait with an idle worker and work yet to submit (s) | 1.095 → 0.498 | 0.986 → 0.516 |
| Coordinator wait with a parked worker and queued work (s) | 1.998 → 2.250 | 1.991 → 2.572 |
| Summed worker CPU (s) | 28.304 → 29.623 | 30.443 → 31.178 |

### Publishing a ready chunk

A follow-up kept the 64-chunk window and let the coordinator publish the
first pending chunk as soon as it was ready. The single-JAR ABBA retained
source order and matched all report bytes and exit codes. The Metabase
median moved from 19.452 to 19.049 s in default and from 19.374 to
20.020 s in strict nil. Data.json moved from 1.848 to 1.808 s and from
1.848 to 1.844 s. The Metabase results varied by mode, so this option
stayed experimental.

The local archive `target/cold-check/typechecking-schedule-d8cca82.tar.gz`
contains the full JSON and stderr, runtime and peak RSS records, input
manifests, the wide-map fixture, trial patches, and both schedule traces.
The archive audit verified 200 measured CLI runs and eight profile reports.
`target/cold-check/d8cca82.jar` is the rebuilt 96-chunk trial.
`target/cold-check/aa30b37.jar` is the retained checker. The 10 s
Metabase median remains open.

## Argument retries after a failed call

Two fresh JFR recordings of `aa30b37` matched the original Metabase
reports and exits. During body checks, the nearest Typespec frame was
`infer-list` in 127 default and 103 strict-nil samples, and
`failed-call-result` in 13 and 12 samples. The allocation samples also
included the handling of failed calls.

A separate instrumented JAR measured the argument retry for failures
with one ordinary arity. It preserves the original diagnostics and
measures both building arguments with nil removed and checking those
arguments again when they changed. There were 11,809 eligible failures
in default and 12,185 in strict nil. Removing nil changed the inputs on
602 and 1,219 visits. The total recorded CPU time was 0.188 and 0.211 s,
respectively. These figures sum thread CPU across guard and body
checks. The coordinator waited 7.498 and 7.881 s in the body phase of
the same runs. Both instrumented reports also matched byte for byte.

The trial reuses the initial diagnostics for a failed call with one
ordinary arity. The original path still handles overloads, callback
domains, keyword arguments and reads of an optional key that can require
another inference. The regression pair accepts a nil-guarded argument
and reports `TSP2531` for the same argument without the guard. All
2,110 tests and 6,685 assertions passed.

The first standard ABBA matched the reports and exit codes in all modes.
Metabase moved from 17.186 to 17.058 s in default and from 17.025 to
17.203 s in strict nil. The data.json medians were 1.667 → 1.968 s and
1.717 → 1.683 s. A generated fixture checks 384 failed calls with a
nullable union of 96 keyword alternatives and one valid call. All
fixture reports contain 384 `TSP2345` diagnostics and exit status 1.
The first fixture series measured 1.651 → 1.607 s in default and
1.660 → 1.579 s in strict nil.

Both candidate observations beat both controls on the fixture in both
series and modes. All fixture reports and exit codes matched. The
repeat real-project comparison also matched every report and exit.
Metabase was within the timing spread in each mode.

| Input | Mode | aa30b37 (s) | Trial (s) | aa30b37 RSS (MiB) | Trial RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 16.756 | 16.815 | 2661.4 | 2669.1 |
| Metabase | Strict nil | 17.469 | 17.511 | 2669.8 | 2663.8 |
| data.json 2.5.2 | Default | 1.686 | 1.765 | 284.0 | 276.8 |
| data.json 2.5.2 | Strict nil | 1.729 | 1.653 | 288.5 | 271.5 |
| Failed-call fixture | Default | 1.669 | 1.598 | 453.7 | 400.2 |
| Failed-call fixture | Strict nil | 1.661 | 1.602 | 463.6 | 390.8 |

Another data.json ABBA moved the medians from 1.676 to 1.720 s in
default and 1.648 to 1.695 s in strict nil, with equal reports and
exits. The default data.json median rose in all three comparisons, so
the failed-call shortcut stayed experimental.

## Duplicate nominal union members

A separate trace on the same checker measured reconciliation for
repeated primitive and non-array JVM class members that contain only
their tag and name. It checked that reconciliation returned the
original object in every counted case. In default mode the trace
recorded 30,464 primitive duplicates using 0.245 summed CPU s and
4,753 class duplicates using 0.027 s. Strict nil recorded 30,628
primitive duplicates using 0.237 s and 10,725 class duplicates using
0.049 s. Both complete Metabase reports and exits matched.

The trial returns the first such member directly. The two inputs must
have the same tag and name, two fields each, and no metadata. Platform
facts and JVM arrays go through the normal merge. The paired test
checks both a duplicate nominal member and the same member joined with
a platform value that is nullable in strict nil. All 2,110 tests and
6,691 assertions passed.

The first real-project ABBA matched all four reports and exit codes.
Metabase moved from 17.284 to 17.376 s in default mode and from 17.182
to 17.166 s in strict nil. Data.json moved from 1.782 to 1.707 s and
from 1.806 to 1.715 s. The fixture checks 640 vectors of 96 strings
each plus one invalid call. It retained one `TSP2345` and exit
status 1 in both modes. The fixture runs used 1.920 → 1.775 s and
499.6 → 473.0 MiB in default, and 1.930 → 1.804 s and 498.4 → 468.8
MiB in strict nil.

The repeat confirmed the fixture improvement. Its medians moved from
1.935 to 1.810 s in default and from 1.899 to 1.822 s in strict nil.
Both candidate observations beat both controls in each mode. Metabase
moved from 16.825 to 17.384 s and from 17.225 to 17.129 s in the
repeat. Data.json default moved from 1.632 to 1.745 s and strict nil
from 1.641 to 1.717 s. The reports and exits matched. The next trial
limits the shortcut to metadata-free primitive types, which accounted
for most of the measured merge CPU.

The primitive-only trial passed 2,111 tests and 6,689 assertions,
including a program whose two string branches typecheck and a close
variant whose nil branch yields `TSP2531`. Its first reports and
exit codes matched across Metabase and data.json. Metabase moved from
17.391 to 17.194 s in default and from 16.973 to 17.547 s in strict
nil. The vector fixture moved from 1.892 to 1.814 s and from 1.863
to 1.796 s, with both candidates faster than both controls in each mode.

The repeat matched every report and exit. On Metabase default, both
candidate observations beat both controls in both series. The strict
Metabase median was within the control range in the repeat. Both
vector fixture series favored the shortcut in both modes.

| Input | Mode | aa30b37 (s) | Primitive-only trial (s) | aa30b37 RSS (MiB) | Trial RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 17.053 | 16.755 | 2665.4 | 2650.5 |
| Metabase | Strict nil | 17.201 | 17.168 | 2662.3 | 2665.1 |
| data.json 2.5.2 | Default | 1.713 | 1.705 | 270.9 | 270.6 |
| data.json 2.5.2 | Strict nil | 1.643 | 1.705 | 274.6 | 273.8 |
| Vector fixture | Default | 1.868 | 1.815 | 498.1 | 479.1 |
| Vector fixture | Strict nil | 1.894 | 1.827 | 494.4 | 478.9 |

Commit `bdc29b8` retains the primitive-only shortcut. It returns the
existing member when both types have equal tag and name and lack
metadata and other fields. Joins with platform or JVM evidence still
use the original merge.

## Var declaration scan

The same JFR recordings attributed Metabase environment and macro
preparation samples to the Var declaration collector. The trial constructs
qualified target names only for declarations and creates initializer
records only when an initializer is recorded. The preliminary macro
scan also skips qualifying the head for the empty macro set. The paired
program checks a declared Var initialized at load time and the same
assignment inside a function, which leaves the use with `TSP721-01`.

The suite passed 2,110 tests and 6,685 assertions. The first packaged
ABBA matched the reports and exits on both corpora in both modes.
Metabase medians moved from 17.465 to 16.699 s in default and from
17.518 to 17.160 s in strict nil. Both candidate observations were
shorter than both controls. The slower control was 18.211 s in
default and 17.854 s in strict nil. Data.json moved from 1.681 to
1.714 s and from 1.742 to 1.647 s.

The repeat also favored the trial in both Metabase modes. Both
candidate observations beat both strict-nil controls. The two
data.json medians differed by less than 0.010 s. Every report and
exit code matched.

| Input | Mode | aa30b37 (s) | Var scan trial (s) | aa30b37 RSS (MiB) | Trial RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 17.269 | 16.912 | 2664.3 | 2659.9 |
| Metabase | Strict nil | 17.556 | 17.088 | 2592.8 | 2666.8 |
| data.json 2.5.2 | Default | 1.695 | 1.688 | 275.8 | 277.4 |
| data.json 2.5.2 | Strict nil | 1.695 | 1.687 | 282.3 | 271.3 |

Commit `7366f74` retains the Var scan change. Qualified target names
and initializer records still reach the same ordered declaration
reduction.

In separate phase runs the preliminary Var scan took 0.454 → 0.401 s
in default and 0.476 → 0.413 s in strict nil. Summed time in the
declaration collector took 0.701 → 0.688 s and 0.717 → 0.667 s.
The preliminary scan includes one of those collector invocations.
The generated declaration fixture measured 2.344 → 2.348 s in
default and 2.369 → 2.448 s in strict nil. It retained one `TSP2345`
and exit status 1 in both modes.

## Rebuilt `7366f74` checkpoint

The combined source passed 2,112 tests and 6,691 assertions. The final
JAR was built with Corretto 26.0.2.1. Each timed process ran
`check --json --no-incremental` with a 3072 MiB maximum heap.

The independent `f362567` reference produced the same JSON bytes and
exit codes for all four inputs and modes.

| Input | Mode | f362567 (s) | 7366f74 (s) | f362567 RSS (MiB) | 7366f74 RSS (MiB) | Diagnostics | Exit |
|---|---|---:|---:|---:|---:|---:|---:|
| Metabase, 1,966 files | Default | 22.956 | 17.163 | 2628.4 | 2661.1 | 21,643 | 1 |
| Metabase, 1,966 files | Strict nil | 22.861 | 16.958 | 2660.3 | 2654.7 | 23,324 | 1 |
| data.json 2.5.2 | Default | 1.667 | 1.665 | 283.3 | 268.8 | 48 | 0 |
| data.json 2.5.2 | Strict nil | 1.663 | 1.669 | 269.7 | 274.7 | 91 | 1 |

The first direct comparison against `aa30b37` also matched all four
reports and exits. The timing differences were within the spread of
the two observations per side.

| Input | Mode | aa30b37 (s) | 7366f74 (s) | aa30b37 RSS (MiB) | 7366f74 RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 17.855 | 17.865 | 2661.3 | 2657.2 |
| Metabase | Strict nil | 17.551 | 17.302 | 2664.1 | 2604.0 |
| data.json 2.5.2 | Default | 1.704 | 1.692 | 283.9 | 276.4 |
| data.json 2.5.2 | Strict nil | 1.667 | 1.681 | 269.9 | 275.3 |

The repeat favored the combined JAR on Metabase default. Both candidate
observations were shorter than both controls. Strict nil remained
within the observed spread. Every report and exit matched again.

| Input | Mode | aa30b37 (s) | 7366f74 (s) | aa30b37 RSS (MiB) | 7366f74 RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 17.808 | 17.223 | 2544.3 | 2668.5 |
| Metabase | Strict nil | 17.569 | 17.495 | 2666.3 | 2660.0 |
| data.json 2.5.2 | Default | 1.738 | 1.782 | 289.1 | 277.1 |
| data.json 2.5.2 | Strict nil | 1.788 | 1.754 | 262.0 | 284.0 |

Separate phase runs of the rebuilt JAR matched the Metabase reports
and exits. Both followed the sequential fallback for two forms.
Body checking still took the largest share of wall time. The table
reports coordinator waits and replay within that phase, alongside the
sum of elapsed worker time.

| Phase | Default (s) | Strict nil (s) |
|---|---:|---:|
| Read and parse | 2.306 | 2.441 |
| Macro preparation | 1.272 | 1.390 |
| Environment build | 1.313 | 1.319 |
| Guard compilation and validation | 1.574 | 1.699 |
| Body wall time | 7.473 | 8.391 |
| Coordinator waiting for chunks | 7.084 | 8.016 |
| Coordinator replaying return events | 0.240 | 0.195 |
| Summed elapsed body worker time | 55.834 | 60.408 |

### Corretto AOT

Each side used its own cache trained on Metabase default. The timed
processes used six processors, Parallel GC and the same 3072 MiB
maximum heap. All four reports and exits matched. Both candidate
Metabase observations beat both controls in each mode.

| Input | Mode | aa30b37 (s) | 7366f74 (s) | aa30b37 RSS (MiB) | 7366f74 RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 11.909 | 11.739 | 1749.7 | 1739.5 |
| Metabase | Strict nil | 12.105 | 11.944 | 1742.7 | 1742.4 |
| data.json 2.5.2 | Default | 0.757 | 0.745 | 207.6 | 214.2 |
| data.json 2.5.2 | Strict nil | 0.773 | 0.816 | 212.4 | 211.5 |

The repeat reused both caches. The strict Metabase candidates again
finished before both controls. The default observations overlapped.
Every report and exit matched.

| Input | Mode | aa30b37 (s) | 7366f74 (s) | aa30b37 RSS (MiB) | 7366f74 RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 11.878 | 11.906 | 1733.9 | 1736.3 |
| Metabase | Strict nil | 11.998 | 11.930 | 1740.6 | 1742.8 |
| data.json 2.5.2 | Default | 0.782 | 0.753 | 208.7 | 209.7 |
| data.json 2.5.2 | Strict nil | 0.774 | 0.773 | 210.5 | 210.8 |

The rebuilt JAR is `target/cold-check/7366f74.jar`. A separate startup
check loaded AOT-linked classes from
`target/cold-check/7366f74-corretto26.aot` and preserved the Metabase
report and exit. The 10 s median remains open.

The archive `target/cold-check/typechecking-hotpaths-7366f74.tar.gz`
contains the full benchmark reports and stderr, commands, run times,
peak RSS, input digests, paired test logs, trial patches, fixtures and
phase and JFR recordings. The archive audit verified 272 measured
runs and 14 profile reports.

## AOT body and reader follow-up

The control is the `7366f74` JAR. The phase recorder used its own JAR
and trained cache, six processors, Parallel GC and a 3072 MiB maximum
heap. Both modes reproduced the Metabase report and exit. A separate
JFR archive for the control included `jdk.jfr` in the module graph
at training and runtime.

| AOT phase | Default (s) | Strict nil (s) |
|---|---:|---:|
| Read and parse | 2.643 | 2.448 |
| Macro preparation | 1.254 | 1.245 |
| Environment build | 1.225 | 1.262 |
| Compile and prove guards | 1.320 | 1.270 |
| Construct return plans | 0.013 | 0.008 |
| Body wall time | 5.344 | 5.609 |
| Coordinator waiting for chunks | 4.689 | 4.903 |
| Coordinator replaying returns | 0.186 | 0.287 |
| Summed body worker CPU | 18.409 | 19.270 |

The ordered checker retried two forms in each mode. The worker CPU
time sums across threads. Coordinator waits and replay are intervals
inside body wall time. In the JFR captures, C2 spent about 0.54 summed
compiler-thread seconds in `specialize-call-return` in each mode.
The reader captures attributed about 5 GiB of sampled allocation
weight to the rewrite-clj parser under `parse-string`.

The exact-report GC trace of the stable JAR and cache recorded 47
pauses totaling 0.990 s, with 0.471 s in the first three seconds.

### Call returns with a plain arity

A separate AOT trace counted 140,337 call returns in default mode and
140,127 in strict nil. The plain arity path accepted 10,897 and 10,242
of those calls, with 0.074 and 0.072 summed CPU s in the existing
specializer. Every counted result was the same object as the declared
return type. Both reports and exits matched the control. The cost
measurement favored moving on to the reader and declaration passes.

### Initial heap with the same AOT archive

The candidate used `-Xms256m` with the stable JAR and cache. Both
sides used Parallel GC and six processors. All four reports and exits
matched. The first Metabase series moved in opposite directions by
mode. The data.json medians fell and peak RSS rose about 64 MiB.

| Input | Mode | Default initial heap (s) | 256 MiB initial heap (s) | Default RSS (MiB) | 256 MiB RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 11.650 | 11.907 | 1739.3 | 1741.4 |
| Metabase | Strict nil | 11.874 | 11.619 | 1750.1 | 1744.0 |
| data.json 2.5.2 | Default | 0.765 | 0.712 | 209.5 | 273.4 |
| data.json 2.5.2 | Strict nil | 0.800 | 0.719 | 211.9 | 275.7 |

The repeat preserved every report and exit. The Metabase default
median moved in the opposite direction from the first series and
strict nil observations overlapped. Both data.json medians fell
again, with peak RSS increasing by 57–59 MiB. In a separate default
Metabase trace the setting reduced the pause count from 47 to 31 and
total paused time from 0.990 to 0.954 s. Through the first three
seconds the paused time went from 0.471 to 0.455 s. The benchmark
continues to use the default initial heap for the source comparison.

| Input | Mode | Default initial heap (s) | 256 MiB initial heap (s) | Default RSS (MiB) | 256 MiB RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 11.684 | 11.394 | 1735.3 | 1747.6 |
| Metabase | Strict nil | 11.462 | 11.447 | 1743.0 | 1746.3 |
| data.json 2.5.2 | Default | 0.728 | 0.695 | 210.7 | 267.4 |
| data.json 2.5.2 | Strict nil | 0.777 | 0.704 | 215.7 | 275.1 |

### Reading top-level forms

The trial uses the existing rewrite-clj reader to collect top-level
forms in a vector, dropping comments and whitespace that the conversion
pass already skips. Reader conditionals and discarded forms still
reach the converter. The paired test uses a comment and CRLF before
a directive target and checks the exact `TSP2345` position when the
directive is absent. The suite passed 2,113 tests and 6,693 assertions.

Every report and exit matched in the first standard and AOT series.
The standard timings moved from 18.147 to 18.368 s and from 17.494 to
17.316 s on Metabase. Data.json moved from 1.695 to 1.729 s and from
1.712 to 1.688 s. With separately trained AOT caches and the same
six-processor Parallel GC settings, both candidate Metabase runs beat
both controls in each mode.

| Input | Mode | AOT control (s) | AOT reader trial (s) | AOT control RSS (MiB) | AOT trial RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 11.475 | 11.213 | 1735.5 | 1723.5 |
| Metabase | Strict nil | 11.791 | 11.377 | 1744.2 | 1720.8 |
| data.json 2.5.2 | Default | 0.768 | 0.750 | 215.4 | 208.8 |
| data.json 2.5.2 | Strict nil | 0.786 | 0.741 | 211.2 | 211.9 |

The AOT repeat reused both caches and matched all four reports and
exit codes. The strict Metabase candidates again finished before
both controls. The default observations overlapped. Peak Metabase
RSS fell by 18–25 MiB across the two modes in the repeat.

| Input | Mode | AOT control (s) | AOT reader trial (s) | AOT control RSS (MiB) | AOT trial RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 11.367 | 11.426 | 1737.7 | 1719.8 |
| Metabase | Strict nil | 11.750 | 11.404 | 1744.0 | 1719.1 |
| data.json 2.5.2 | Default | 0.722 | 0.751 | 212.3 | 210.6 |
| data.json 2.5.2 | Strict nil | 0.764 | 0.772 | 212.9 | 215.2 |

The standard JVM repeat also matched all four reports and exits.
The strict Metabase candidate median fell in both series, with
non-overlapping runs in the repeat. The default observations overlapped.
On default data.json the candidate median rose by 34 ms in the first
series and 65 ms in the repeat, with overlapping runs in both series.

| Input | Mode | Standard control (s) | Standard reader trial (s) | Standard control RSS (MiB) | Standard trial RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 17.093 | 17.063 | 2589.1 | 2651.3 |
| Metabase | Strict nil | 17.968 | 17.490 | 2668.9 | 2658.4 |
| data.json 2.5.2 | Default | 1.621 | 1.687 | 269.6 | 271.8 |
| data.json 2.5.2 | Strict nil | 1.690 | 1.659 | 277.8 | 265.6 |

A generated fixture put 64 top-level values with comments, commas
and blank lines in each of 256 files. The final file contains a call
that produces one `TSP2345`. The standard ABBA preserved that report
and exit 1 in both modes. Default time moved from 1.661 to 1.720 s
and strict nil from 1.674 to 1.642 s. Peak RSS moved from 394.3 to
390.0 MiB and from 409.3 to 379.5 MiB, respectively.

### Registry-site traversal by file

The trial runs the registry-site walk in the existing ordered worker
pool and combines the per-file results in source order. A paired
test uses two differently ordered registrar files and 128 padding
files. The quoted registrar leaves the checked `s/valid?` proof in
place. The actual registrar produces `TSP260-02` followed by
`TSP210-01`, with the related position in `z-mutation.clj`. The suite
passed 2,113 tests and 6,694 assertions.

The standard ABBA matched all four reports and exits. The Metabase
default runs favored the candidate. The strict observations overlapped.

| Input | Mode | Control (s) | Registry trial (s) | Control RSS (MiB) | Registry trial RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 17.031 | 16.676 | 2564.7 | 2665.6 |
| Metabase | Strict nil | 17.104 | 16.981 | 2664.7 | 2663.3 |
| data.json 2.5.2 | Default | 1.663 | 1.720 | 278.1 | 286.0 |
| data.json 2.5.2 | Strict nil | 1.731 | 1.688 | 289.1 | 272.3 |

The separate phase runs on the standard JVM also matched both
Metabase reports. The registry walk itself went from 0.184 to
0.200 s in default and from 0.179 to 0.230 s in strict nil. The scan
includes dispatch and collection of the ordered worker results.

With separately trained AOT caches, the Metabase observations
overlapped in both modes. Each report and exit matched the control.

| Input | Mode | AOT control (s) | AOT registry trial (s) | AOT control RSS (MiB) | AOT trial RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 11.510 | 11.398 | 1738.5 | 1733.6 |
| Metabase | Strict nil | 11.755 | 11.574 | 1740.8 | 1747.7 |
| data.json 2.5.2 | Default | 0.736 | 0.795 | 211.9 | 211.7 |
| data.json 2.5.2 | Strict nil | 0.760 | 0.750 | 212.1 | 213.3 |

The repeat used the same caches and reproduced every report and
exit. The default Metabase median moved in the opposite direction.
The strict runs still overlapped. Together with the measured cost of
the walk, the repeat favors keeping the existing sequential scan.

| Input | Mode | AOT control (s) | AOT registry trial (s) | AOT control RSS (MiB) | AOT trial RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 11.438 | 11.468 | 1732.8 | 1742.4 |
| Metabase | Strict nil | 11.760 | 11.556 | 1739.6 | 1724.7 |
| data.json 2.5.2 | Default | 0.737 | 0.744 | 210.8 | 211.6 |
| data.json 2.5.2 | Strict nil | 0.758 | 0.765 | 210.8 | 214.3 |

### Rebuilt `b9758e8` checkpoint

The checkpoint includes direct top-level form collection. The
source passed 2,113 tests and 6,693 assertions under `clojure -M:test`.
The standard comparisons used the independently rebuilt `f362567`
and the immediate `7366f74` control with a 3072 MiB maximum heap.
The AOT comparison used a separately trained archive and the same
six-processor Parallel GC settings for each side.

Both Metabase modes took about 24–25% less time than the original
`f362567` JAR. Each report and exit matched.

| Input | Mode | f362567 (s) | b9758e8 (s) | f362567 RSS (MiB) | b9758e8 RSS (MiB) | Diagnostics | Exit |
|---|---|---:|---:|---:|---:|---:|---:|
| Metabase | Default | 22.586 | 17.091 | 2655.8 | 2658.4 | 21,643 | 1 |
| Metabase | Strict nil | 22.645 | 17.058 | 2605.1 | 2662.4 | 23,324 | 1 |
| data.json 2.5.2 | Default | 1.732 | 1.720 | 295.3 | 268.4 | 48 | 0 |
| data.json 2.5.2 | Strict nil | 1.671 | 1.715 | 272.7 | 276.8 | 91 | 1 |

Against `7366f74`, both candidate Metabase observations finished
before both controls in each mode of this series. The earlier reader
series also favored strict nil, with overlapping default observations.
Each report and exit matched.

| Input | Mode | 7366f74 (s) | b9758e8 (s) | 7366f74 RSS (MiB) | b9758e8 RSS (MiB) | Diagnostics | Exit |
|---|---|---:|---:|---:|---:|---:|---:|
| Metabase | Default | 17.194 | 16.627 | 2655.6 | 2658.1 | 21,643 | 1 |
| Metabase | Strict nil | 17.443 | 17.127 | 2660.2 | 2669.6 | 23,324 | 1 |
| data.json 2.5.2 | Default | 1.662 | 1.643 | 278.8 | 265.5 | 48 | 0 |
| data.json 2.5.2 | Strict nil | 1.724 | 1.651 | 293.0 | 269.1 | 91 | 1 |

The standard phase runs of the rebuilt JAR preserved both Metabase
reports and exits. Body evaluation still dominates wall time. The
coordinator's wait and replay intervals are inside body wall time.
Worker elapsed times overlap. Two forms used the sequential fallback
in each mode.

| Phase | Default (s) | Strict nil (s) |
|---|---:|---:|
| Read and parse | 2.269 | 2.468 |
| Macro preparation | 1.233 | 1.279 |
| Environment build | 1.279 | 1.282 |
| Guard compilation and validation | 1.508 | 1.515 |
| Body wall time | 7.413 | 7.718 |
| Coordinator waiting for chunks | 6.962 | 7.336 |
| Coordinator replaying return events | 0.231 | 0.199 |
| Summed body worker elapsed time | 53.688 | 55.849 |

With AOT, both rebuilt candidate Metabase observations finished
before both controls in each mode of this series. Strict nil also
improved in both earlier AOT series. All sources, classpath entries
and macro configuration matched the controls, as did the report
bytes and exit codes.

| Input | Mode | 7366f74 AOT (s) | b9758e8 AOT (s) | 7366f74 RSS (MiB) | b9758e8 RSS (MiB) | Diagnostics | Exit |
|---|---|---:|---:|---:|---:|---:|---:|
| Metabase | Default | 11.886 | 11.618 | 1734.2 | 1727.6 | 21,643 | 1 |
| Metabase | Strict nil | 12.179 | 11.939 | 1734.8 | 1733.0 | 23,324 | 1 |
| data.json 2.5.2 | Default | 0.766 | 0.722 | 209.6 | 209.4 | 48 | 0 |
| data.json 2.5.2 | Strict nil | 0.745 | 0.733 | 211.4 | 212.8 | 91 | 1 |

The rebuilt JAR is `target/cold-check/b9758e8.jar`. A separate startup
run confirmed AOT-linked classes from
`target/cold-check/b9758e8-corretto26.aot` with the exact Metabase
default report and exit. The 10 s Metabase median remains open.

`target/cold-check/typechecking-aot-reader-b9758e8.tar.gz` contains
the full JSON reports, stderr, commands, times, peak RSS, input
manifests, trial patches, test logs, GC logs and JFR recordings.
The archive audit verified 200 measured runs and 19 profile reports.

The next body profile will correlate exclusive work by form on the
rebuilt JAR with intervals when the coordinator is waiting and workers
have no work queued.

## AOT body scheduling on `b9758e8`

The temporary Metabase checkout had lost its source files. The surviving
offline Git pack contained the pinned commit and tree. A second local
copy supplied all 1,966 corpus files with the original SHA-256 digests.
The restored `src/metabase` tree passed `git diff --quiet HEAD`.

The schedule trace used a dedicated JAR and AOT archive with six
processors, Parallel GC and a 3072 MiB maximum heap. It recorded
4,035 chunks in each mode. Both reports and exits matched `f362567`.

| Body measurement | Default (s) | Strict nil (s) |
|---|---:|---:|
| Summed body worker CPU | 16.589 | 17.261 |
| Summed body worker elapsed | 22.907 | 23.687 |
| Summed worker time waiting for a pending return | 1.560 | 1.580 |
| Coordinator waiting on the leading chunk | 3.342 | 3.274 |
| Coordinator waiting with a worker waiting for a return and work queued | 0.836 | 0.791 |
| Coordinator waiting with an idle worker, empty queue and work still to submit | 0.337 | 0.339 |

The coordinator waited longest on the chunk beginning at
`slackbot/api.clj:151`, 0.234 s and 0.277 s. Its worker waited for
`slackbot.streaming/collect-viz-blocks` for 0.178 s and 0.229 s. The
independent `collect-viz-blocks` form in `slackbot/streaming.clj:567`
used 0.171 and 0.215 CPU s and was already finished by its own
publication turn. Worker sums can overlap each other and the coordinator.

A separate exact-report JFR capture associated execution samples with
form intervals on the sampled worker. `sub1?` was the nearest Typespec
frame in 17 of 55 and 14 of 52 samples for `collect-viz-blocks` in
default and strict nil. `strip` accounted for another 8 and 5 samples.
The candidate tests whether inexpensive differences in structural
shapes can skip the nominal equality check.

### Rejecting nominal equality before stripping fields

The candidate compares the required and optional key counts and known
key completeness on maps, or the kind on collections and tuples. These
fields survive `strip`. A difference bypasses the equality branch and
continues through the existing structural containment rules. The paired
test accepts an open map with an extra `:label` and requires `TSP2345`
at row 4, column 48 when `:id` changes from an integer to a string.
The suite passed 2,114 tests and 6,695 assertions.

The first standard ABBA preserved the four reports and exits. Both
default Metabase candidates finished before the controls. In strict
nil the observations ranged from 23.002 to 26.361 s across both JARs.

| Input | Mode | b9758e8 (s) | Trial (s) | b9758e8 RSS (MiB) | Trial RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 22.950 | 22.632 | 2635.8 | 2645.5 |
| Metabase | Strict nil | 23.935 | 24.681 | 2621.5 | 2648.5 |
| data.json 2.5.2 | Default | 2.197 | 2.195 | 275.4 | 285.1 |
| data.json 2.5.2 | Strict nil | 2.209 | 2.126 | 291.4 | 282.3 |

The first AOT ABBA used separate caches and kept the reports and exits.
The Metabase ranges overlapped, and strict-nil controls ranged from
14.950 to 19.844 s. Repeats used the same JARs and caches.

| Input | Mode | b9758e8 AOT (s) | Trial AOT (s) | b9758e8 RSS (MiB) | Trial RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 15.989 | 15.419 | 1739.1 | 1714.3 |
| Metabase | Strict nil | 17.397 | 16.050 | 1723.7 | 1717.9 |
| data.json 2.5.2 | Default | 0.956 | 1.112 | 211.7 | 209.5 |
| data.json 2.5.2 | Strict nil | 0.994 | 0.982 | 210.8 | 214.1 |

The AOT repeat kept the report and exit in all four cases. The ordinary
Metabase median was within 8 ms of the control, and the fastest strict
Metabase run was a control. Both ordinary data.json candidates were
slower than both controls in each AOT series.

| Input | Mode | b9758e8 AOT (s) | Trial AOT (s) | b9758e8 RSS (MiB) | Trial RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 15.557 | 15.564 | 1727.1 | 1717.4 |
| Metabase | Strict nil | 16.308 | 15.448 | 1732.5 | 1719.2 |
| data.json 2.5.2 | Default | 0.979 | 1.196 | 210.9 | 206.9 |
| data.json 2.5.2 | Strict nil | 1.211 | 1.124 | 211.2 | 210.3 |

The standard repeat matched all four reports and exits as well. The
Metabase observations overlapped in both modes. The shape checks stayed
experimental because the strict-nil results varied across the standard
series and the AOT path reproducibly slowed ordinary data.json.

| Input | Mode | b9758e8 (s) | Trial (s) | b9758e8 RSS (MiB) | Trial RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 25.157 | 23.960 | 2559.1 | 2647.1 |
| Metabase | Strict nil | 24.314 | 23.629 | 2583.6 | 2670.1 |
| data.json 2.5.2 | Default | 2.154 | 2.160 | 283.9 | 267.2 |
| data.json 2.5.2 | Strict nil | 2.203 | 2.156 | 282.9 | 273.2 |

### Reading a single resolved type

The next trial returns a one-member sequence directly from
`read-members` when the type already represents that member. It
shares the expansion predicate with `resolve-t`. References, unions,
dependent types, rigid bounds and platform types in strict nil still
use the existing expansion path. The paired test accepts a guarded
Java receiver in strict nil and requires `TSP2531` for the same
receiver without the guard. In ordinary mode the unguarded example
also passes. The suite passed 2,114 tests and 6,696 assertions.

The first standard ABBA preserved all four reports and exit codes.
The two strict Metabase control runs took 23.922 and 16.146 s. The
candidate observations were close to the faster control.

| Input | Mode | b9758e8 (s) | Trial (s) | b9758e8 RSS (MiB) | Trial RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 24.256 | 26.371 | 2498.4 | 2553.7 |
| Metabase | Strict nil | 20.034 | 16.257 | 2660.2 | 2663.5 |
| data.json 2.5.2 | Default | 1.620 | 1.626 | 267.8 | 270.6 |
| data.json 2.5.2 | Strict nil | 1.607 | 1.893 | 269.8 | 283.5 |

The first AOT comparison matched the four reports and exits. The
ordinary Metabase observations overlapped. The strict median rose by
0.265 s and Metabase peak RSS rose in both modes.

| Input | Mode | b9758e8 AOT (s) | Trial AOT (s) | b9758e8 RSS (MiB) | Trial RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 10.755 | 10.714 | 1735.4 | 1771.4 |
| Metabase | Strict nil | 10.976 | 11.241 | 1729.6 | 1797.2 |
| data.json 2.5.2 | Default | 0.712 | 0.682 | 209.0 | 208.6 |
| data.json 2.5.2 | Strict nil | 0.717 | 0.699 | 212.2 | 211.4 |

The AOT repeat reused both caches and matched every report and exit.
The Metabase medians fell by 17–40 ms and the observations overlapped in
both modes. Peak RSS rose about 18 MiB in each mode. The ordinary
data.json improvement was about 28–30 ms in both series. Strict
data.json moved in opposite directions. The Metabase throughput and
memory results favored keeping the existing member path.

| Input | Mode | b9758e8 AOT (s) | Trial AOT (s) | b9758e8 RSS (MiB) | Trial RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 10.690 | 10.673 | 1739.2 | 1757.4 |
| Metabase | Strict nil | 10.919 | 10.879 | 1746.7 | 1765.0 |
| data.json 2.5.2 | Default | 0.708 | 0.679 | 210.5 | 209.0 |
| data.json 2.5.2 | Strict nil | 0.718 | 0.747 | 211.3 | 210.4 |

The standard repeat matched all four reports and exit codes. The
Metabase runs overlapped in both modes. Both ordinary data.json
candidate runs were slower than both controls in this series.

| Input | Mode | b9758e8 (s) | Trial (s) | b9758e8 RSS (MiB) | Trial RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 16.071 | 16.268 | 2544.7 | 2659.5 |
| Metabase | Strict nil | 16.326 | 16.138 | 2666.4 | 2658.0 |
| data.json 2.5.2 | Default | 1.581 | 1.664 | 280.4 | 271.6 |
| data.json 2.5.2 | Strict nil | 1.633 | 1.652 | 304.7 | 272.1 |

`target/cold-check/typechecking-aot-body-b9758e8.tar.gz` contains
the full reports, commands, source and classpath manifests, wall times,
peak RSS, test logs, source patches, chunk events and JFR recordings.
The audit verified 128 measured runs and 8 profile and training reports.
The `explain` directory in the archive contains three small CLI examples.
`type-at` reports `(s/nilable string?)` before `some?` and `string?`
inside the guarded branch. The adjacent failing examples report
`TSP2345` for a wrong argument type and `TSP2531` for a possibly nil
value.

## Reusing plain string literals

The reader reuses unescaped lines from rewrite-clj string nodes. A
single plain line becomes the string value directly. Multiline
strings are joined with line breaks, and the existing decoder
handles escapes. The reader-position and decoding tests passed with
the full suite of 2,236 tests and 7,319 assertions.

The control was `aa55e90`. Each row uses fresh Corretto 26 JVMs with a
3072 MiB maximum heap in ABBA order. The generated reader workload
contains 64 files with 130,048 plain strings, 8,128 multiline strings
with escapes, and one deliberate `TSP2345`. All reports and exit codes
matched, including the source inventory, diagnostics and trust counts.

| Input | Mode | Control → candidate (s) | Control → candidate peak RSS (MiB) |
|---|---|---:|---:|
| Metabase | Default | 17.123 → 17.148 | 2672.8 → 2672.5 |
| Metabase | Strict nil | 17.066 → 17.140 | 2670.6 → 2680.8 |
| data.json 2.5.2 | Default | 1.608 → 1.644 | 273.3 → 278.3 |
| data.json 2.5.2 | Strict nil | 1.646 → 1.722 | 282.9 → 286.6 |
| Generated string workload | Default | 2.592 → 2.387 | 1095.5 → 1081.4 |

The data.json repeat measured 1.649 → 1.716 s in default mode and
1.693 → 1.695 s in strict nil. User plus system CPU time in the
default repeat was 5.805 → 5.813 s. The improvement in wall time
was demonstrated on the string workload.

A separate Metabase default ABBA measured 18.57 → 18.35 GiB of
estimated cumulative heap allocation using the same shutdown-hook
agent in both JVMs. Both candidate values were lower than both
controls and the reports and exits matched. This measurement sums
allocations through process exit. Peak RSS is measured separately.
[Thread allocation counter](https://docs.oracle.com/en/java/javase/26/docs/api/jdk.management/com/sun/management/ThreadMXBean.html#getTotalThreadAllocatedBytes())

### A smaller maximum heap on the same JAR

Both arms used the packaged `d94e4ad` checker with Corretto 26 and the
default garbage collector. The only JVM option changed was the
maximum heap, from 3072 to 2304 MiB. All four ABBA series matched
report bytes and exit status. CPU seconds are user plus system time
for the JVM process.

| Input | Mode | Wall time (s) | Peak RSS (MiB) | CPU (s) |
|---|---|---:|---:|---:|
| Metabase | Default | 16.843 → 17.543 | 2671.6 → 2176.3 | 90.39 → 93.02 |
| Metabase | Strict nil | 17.428 → 17.661 | 2659.8 → 2170.6 | 93.26 → 93.06 |
| data.json 2.5.2 | Default | 1.652 → 1.641 | 258.4 → 274.5 | 5.66 → 5.64 |
| data.json 2.5.2 | Strict nil | 1.658 → 1.688 | 270.9 → 269.4 | 5.77 → 5.74 |

On this Metabase checkout the smaller maximum cut peak RSS by
489–495 MiB at a median cost of 0.23–0.70 s. The heap options in
the benchmark driver make this trade-off reproducible on the same
input and runtime.

### Finishing union normalization

The union checker now builds the normalized result directly from the
member vector. It finds the absorbing type with indexed reads and
keeps the original inputs for provenance and trust. The packaged
fixture produced the same return error, the same `TSP210-01` and one
`any` trust site on both builds.

An isolated source comparison against `aa55e90` matched all four
reports and exits in standard Corretto 26 ABBA runs. Wall medians
were 17.191 → 17.319 s and 17.258 → 17.214 s on Metabase, and
1.667 → 1.723 s and 1.737 → 1.660 s on data.json, for default and
strict nil respectively. A separate Metabase default series with
the allocation agent measured 18.65 → 18.41 GiB. Both candidate
allocation estimates were lower than both controls. The combined
build with the string reader also matched all four reports and exits.

### Parallel GC with a 2 GiB heap

An isolated collector comparison used the `d94e4ad` JAR with 2304
MiB on both sides. Switching to Parallel GC moved Metabase peak RSS
from 2170.7 to 1564.0 MiB in default mode and from 2170.4 to 1565.4
MiB in strict nil. The wall medians were 17.052 → 16.800 s and
17.028 → 17.380 s. On data.json, peak RSS fell by 43–47 MiB and the
wall medians differed by at most 0.007 s. All four reports and exit
codes matched.

The direct comparison used the published `d24cacd` JAR on both
sides with Corretto 26. The control used a 3072 MiB maximum heap
and the default collector. The candidate used `-Xmx2048m` and
`-XX:+UseParallelGC`. All sixteen report hashes and exit statuses
matched the verified corpora. The standalone `java -jar` command
with those settings also matched the paired fixture report.

| Input | Mode | Wall time (s) | Peak RSS (MiB) | CPU (s) |
|---|---|---:|---:|---:|
| Metabase | Default | 17.639 → 17.263 | 2661.9 → 1493.3 | 88.41 → 88.75 |
| Metabase | Strict nil | 17.985 → 18.409 | 2673.3 → 1507.9 | 86.74 → 87.09 |
| data.json 2.5.2 | Default | 1.624 → 1.685 | 268.6 → 237.0 | 5.55 → 5.62 |
| data.json 2.5.2 | Strict nil | 1.766 → 1.707 | 283.9 → 243.5 | 6.11 → 5.81 |

Metabase peak RSS fell by about 44% in each mode. The default
control observations ranged from 17.105 to 18.172 s. The results
establish the memory savings on these inputs. Strict-nil wall time
increased by 0.424 s in this comparison.

#### Corretto 25

The same comparison ran on Corretto 25.0.5.1 with the `e8f5ba2`
JAR in both arms. The control used the default collector and a
3072 MiB maximum heap. The candidate used `-Xmx2048m` and
`-XX:+UseParallelGC`. All 16 report hashes and exits matched the
independently verified `e8f5ba2` reports.

| Input | Mode | Wall time (s) | Peak RSS (MiB) | CPU (s) |
|---|---|---:|---:|---:|
| Metabase | Default | 20.208 → 19.252 | 1931.5 → 1513.1 | 92.95 → 91.59 |
| Metabase | Strict nil | 21.215 → 20.312 | 1890.1 → 1499.7 | 95.58 → 89.25 |
| data.json 2.5.2 | Default | 1.899 → 1.947 | 215.2 → 242.3 | 6.21 → 6.04 |
| data.json 2.5.2 | Strict nil | 1.900 → 1.997 | 219.4 → 243.0 | 6.23 → 6.18 |

Both Metabase candidates used less peak RSS than both controls in
each mode. In the data.json comparisons, the candidate peak RSS
was higher in both modes.

## Special-form dispatch in parallel body checks

The parallel body workers use the current method table for exact
symbolic heads and call the selected checker rule directly.
Inherited rules go through the multimethod. A paired regression
tests a derived rule and an exact replacement in the worker path.
The packaged CLI fixture kept the same argument error and unknown
external call report. The suite passed 2,238 tests and 7,331
assertions.

The whole-check trial sped up ordinary Metabase in two comparisons,
with a repeated slowdown on ordinary data.json. The version scoped
to parallel body checks was compared with `d24cacd` in Corretto 26
ABBA runs with the default collector and a 3072 MiB maximum heap.
All four reports and exit codes matched.

| Input | Mode | Wall time (s) | CPU (s) | Peak RSS (MiB) |
|---|---|---:|---:|---:|
| Metabase | Default | 16.843 → 16.449 | 90.15 → 88.27 | 2672.1 → 2666.7 |
| Metabase | Strict nil | 17.508 → 17.272 | 93.45 → 90.66 | 2678.2 → 2666.3 |
| data.json 2.5.2 | Default | 1.681 → 1.678 | 5.77 → 5.62 | 271.0 → 265.2 |
| data.json 2.5.2 | Strict nil | 1.688 → 1.682 | 5.92 → 5.70 | 301.2 → 268.1 |

Both candidate observations finished before both controls in
default Metabase. Strict-nil observations overlapped. CPU medians
fell by 1.9 and 2.8 s on Metabase in this series.

### Additional library and self-check inputs

The same two JARs checked the embedded `.clj` and `.cljc` sources from
`org.clojure/core.async` 1.8.741 and `com.github.seancorfield/next.jdbc`
1.2.780. The self-check used the `src` tree from `d24cacd`. Each
comparison used the same input directory, Corretto 26, the default
collector, a 3072 MiB maximum heap and the checker JAR alone on the
classpath. All 24 timed reports and their exit codes matched.

| Input | Mode | Sources | Diagnostics | Wall time (s) | CPU (s) | Peak RSS (MiB) |
|---|---|---:|---:|---:|---:|---:|
| core.async | Default | 10 | 273 | 2.183 → 1.999 | 7.86 → 7.26 | 313.6 → 317.7 |
| core.async | Strict nil | 10 | 317 | 2.249 → 2.139 | 7.94 → 7.71 | 311.0 → 311.1 |
| next.jdbc | Default | 17 | 229 | 2.143 → 2.167 | 7.87 → 7.99 | 340.9 → 343.1 |
| next.jdbc | Strict nil | 17 | 350 | 2.135 → 2.248 | 7.79 → 8.38 | 338.0 → 340.9 |
| Typespec | Default | 41 | 3209 | 59.643 → 60.666 | 300.42 → 306.00 | 2016.3 → 2078.8 |
| Typespec | Strict nil | 41 | 3475 | 63.313 → 60.974 | 301.42 → 280.62 | 2022.8 → 2211.8 |

The libraries fell below the 32-file threshold for parallel body
checking. Both self-check timing ranges overlapped, and peak RSS
increased in both modes. The comparisons show that diagnostics
remain stable across these source sets.

### AOT caches with a 2 GiB heap

Both sides used a local JAR built from `e0b2836` with Corretto 26,
Parallel GC, six active processors and a 2048 MiB maximum heap.
The candidate opened a HotSpot AOT archive in each fresh JVM. The
Metabase archive was trained with the ordered project classpath.
A separate archive was trained for data.json with the checker JAR
alone. Both training reports and all sixteen timed reports matched
the verified outputs and exit codes. A separate startup log
confirmed that HotSpot opened the Metabase cache.

| Input | Mode | Wall time (s) | CPU (s) | Peak RSS (MiB) |
|---|---|---:|---:|---:|
| Metabase | Default | 16.240 → 11.642 | 77.59 → 59.35 | 1433.2 → 1390.8 |
| Metabase | Strict nil | 16.071 → 12.126 | 82.62 → 61.52 | 1431.4 → 1390.9 |
| data.json 2.5.2 | Default | 1.558 → 0.639 | 4.58 → 2.22 | 216.6 → 180.9 |
| data.json 2.5.2 | Strict nil | 1.519 → 0.666 | 4.49 → 2.36 | 223.1 → 181.0 |

Both candidate observations finished before both controls in every
row. Each command ran the full checker with `--no-incremental`. The
two archives used about 85 MiB and 64 MiB on disk, respectively.

Separate phase traces on the same JAR compared the standard JVM with
the six-processor Parallel GC settings before enabling AOT. Body
checking took 8.74 and 7.79 s, respectively. Reading and parsing
took 2.69 and 2.49 s. These instrumented traces matched the default
Metabase report.

## Bindings for subtype results

Ordinary subtype proofs isolate their reasons and reuse any active
trust accumulator. A proof creates a new bypass binding only when
the caller asks to record bypasses and has no accumulator. The test
suite passed 2,239 tests and 7,334 assertions. A packaged check paired
a valid string return with an incompatible branch and verified the
unknown-type diagnostic and `any` count.

With separate Corretto 26 ABBA runs and the same allocation agent on
each side, estimated heap allocation for ordinary Metabase fell from
18.03 to 17.66 GiB. Both candidate observations allocated less than
both controls. The allocation figure is cumulative over the process.
Standard peak RSS medians were 2611 and 2665 MiB in default mode.
The default controls ranged from 2545 to 2676 MiB. Strict-nil
medians were both about 2666 MiB.

| Input | Mode | Standard wall time (s) | Repeat wall time (s) |
|---|---|---:|---:|
| Metabase | Default | 17.079 → 16.579 | |
| Metabase | Strict nil | 16.976 → 16.971 | |
| data.json 2.5.2 | Default | 1.611 → 1.708 | 1.957 → 1.951 |
| data.json 2.5.2 | Strict nil | 1.676 → 1.742 | 1.978 → 1.912 |

The first data.json series took longer on the candidate. Both modes
overlapped in the repeat. The packaged reports from both corpora and
the exit codes matched in every comparison.

## A 1792 MiB maximum heap

This ABBA used the same `e0b2836` source JAR and Corretto 26.0.2.1
in both arms. Each invocation used Parallel GC and
`-XX:ActiveProcessorCount=6`. The candidate lowered `-Xmx` from
2048m to 1792m. All 16 reports and exits matched the independent
corpus checks.

| Input | Mode | Wall time (s) | Peak RSS (MiB) | CPU (s) |
|---|---|---:|---:|---:|
| Metabase | Default | 20.329 → 19.944 | 1439.8 → 1353.0 | 86.85 → 90.32 |
| Metabase | Strict nil | 21.181 → 21.246 | 1451.9 → 1351.3 | 85.22 → 85.49 |
| data.json 2.5.2 | Default | 1.805 → 1.829 | 215.7 → 216.1 | 5.23 → 5.35 |
| data.json 2.5.2 | Strict nil | 1.825 → 1.848 | 217.0 → 223.4 | 5.27 → 5.49 |

Both Metabase candidate observations had lower peak RSS than either
control in each mode. The default wall times overlapped and the
candidate used about 3.46 more median CPU seconds. The strict-nil wall
median rose by 0.065 s. A standalone `java -Xmx1792m
-XX:+UseParallelGC -XX:ActiveProcessorCount=6 -jar` check also matched
the paired fixture report and exit.

### A 1536 MiB maximum heap

Both arms ran the same `e8f5ba2` JAR on Corretto 26 using Parallel GC
and six active processors. The control used `-Xmx1792m` and the
candidate used `-Xmx1536m`. All sixteen reports and exits matched.

| Input | Mode | Wall time (s) | Peak RSS (MiB) | CPU (s) |
|---|---|---:|---:|---:|
| Metabase | Default | 19.554 → 19.466 | 1364.0 → 1288.4 | 90.75 → 89.88 |
| Metabase | Strict nil | 19.984 → 20.521 | 1361.5 → 1299.9 | 91.11 → 86.88 |
| data.json 2.5.2 | Default | 1.850 → 1.859 | 226.8 → 223.9 | 5.51 → 5.51 |
| data.json 2.5.2 | Strict nil | 1.850 → 1.823 | 218.6 → 220.9 | 5.54 → 5.46 |

Both Metabase candidate peaks were lower than both controls. In strict
nil, elapsed times ranged from 19.850 to 20.119 s on the control and
from 19.505 to 21.536 s on the candidate.

## Canceling an editor request during source reading

The reader checks for cancellation every 64 parser steps when an
editor request supplies a cancellation predicate. A parser step may
read a top-level form, whitespace, or a comment. The packaged test
sends `$/cancelRequest` 80 ms after requesting symbols from a file
with 500,000 top-level literals. Both JARs reply with LSP error
`-32800`, answer a symbol request for a small source file, and shut
down normally. The interval from cancellation to the reply fell from
697.9 ms to 1.5 ms in this test.

In a separate Corretto 26 ABBA using the allocation agent, estimated
JVM heap allocation over each process fell from 1.36 to 0.20 GiB.
Control cancellation replies took 690–724 ms. Both candidate replies
took 1 ms to the recorded precision. The suite passed 2,241 tests
and 7,344 assertions.

| Input | Mode | Standard wall time (s) | Repeat wall time (s) |
|---|---|---:|---:|
| Metabase | Default | 20.980 → 20.446 | |
| Metabase | Strict nil | 20.670 → 20.897 | |
| data.json 2.5.2 | Default | 1.918 → 2.043 | 1.987 → 1.998 |
| data.json 2.5.2 | Strict nil | 1.995 → 1.998 | 1.913 → 1.948 |

The standard and repeat series used the `e8f5ba2` source JAR as the
control. The data.json observations overlapped in both repeat series.
Every packaged corpus report and exit status matched.

## Incremental checks in fresh JVMs

The ABBA uses an isolated copy of each pinned input. Each observation
runs `check --json --incremental` twice. The first JVM starts with an
empty Typespec cache. The second uses the cache written by the first.
Both use Corretto 26.0.2.1 and a 3072 MiB maximum heap. The controls
use `aa55e90`. The default candidates use `e0b2836` and the strict-nil
candidates use `62f9bbb`.

| Input | Mode | Empty cache (s) | Report reuse (s) | Report reuse RSS (MiB) |
|---|---|---:|---:|---:|
| Metabase | Default | 33.556 → 32.858 | 2.443 → 2.498 | 570.6 → 559.9 |
| Metabase | Strict nil | 35.926 → 34.418 | 2.614 → 2.709 | 559.5 → 566.8 |
| data.json 2.5.2 | Default | 2.111 → 1.986 | 1.511 → 1.497 | 254.4 → 252.1 |
| data.json 2.5.2 | Strict nil | 2.348 → 2.206 | 1.597 → 1.690 | 245.8 → 236.2 |

The Metabase cache was 22.9 MiB in default and 23.6 MiB in strict
nil. The first check analyzed all 1,966 files. Each repeat verified
the inputs and reused all 1,966 results. Reports matched byte for
byte between JARs for each cache state and mode, with equal exit
codes. The only report difference between the two cache states was
the number of files checked or reused.

## Observation state in return inference

The return memo captures the current diagnostic, type, trust, ignore,
and case observation values. It compares their identities directly
after inference. Replacing an ignore observation with an equal value
that carries different metadata still invalidates reuse. The suite
passed 2,242 tests and 7,347 assertions. A packaged 34-file fixture
preserved its incompatible call and `any` trust count.

In a separate Metabase default ABBA, estimated cumulative JVM heap
allocation fell from 17.659 to 17.496 GiB. Both candidate observations
allocated less than both controls. Standard peak RSS in each Metabase
mode was within 2 MiB of the control median in the first series.

| Input | Mode | Standard wall time (s) | Repeat wall time (s) |
|---|---|---:|---:|
| Metabase | Default | 20.237 → 20.217 | |
| Metabase | Strict nil | 20.472 → 20.862 | 21.028 → 20.773 |
| data.json 2.5.2 | Default | 1.986 → 2.058 | 2.018 → 1.924 |
| data.json 2.5.2 | Strict nil | 2.009 → 1.980 | |

All reports and exits matched the `62f9bbb` control. The repeats
reversed the initial wall-time changes for strict Metabase and
ordinary data.json.

## Top-level comments in large sources

The ordinary reader skips top-level `;` comment text through the indexing
reader when the source contains a semicolon and is at least 262,144
UTF-16 code units long. This path is selected at the start of a file.
Requests with a cancellation predicate use the cooperative reader.
The packaged fixture combines a long comment, mixed line endings,
a valid call, and an incompatible argument at line 6, column 6. The
suite passed 2,243 tests and 7,350 assertions. The packaged LSP test
also completed a cancellation followed by a healthy symbol request.

The 32-file fixture contains 65.3 MiB of source dominated by comment
text. The ABBA used a 1024 MiB maximum heap and matched the report
and exit in all four invocations. Both candidate runs were faster
and used less peak RSS than both `85b0d06` controls.

| Input | Mode | Wall time (s) | Peak RSS (MiB) |
|---|---|---:|---:|
| Comment fixture | Default | 4.855 → 3.068 | 423.8 → 274.2 |
| Metabase | Default | 20.859 → 20.345 | 2671.1 → 2669.1 |
| Metabase | Strict nil | 21.059 → 20.542 | 2667.3 → 2671.9 |
| data.json 2.5.2 | Default | 1.923 → 1.996 | 290.9 → 265.4 |
| data.json 2.5.2 | Strict nil | 2.024 → 1.966 | 276.6 → 282.2 |

The two pinned corpora used the standard 3072 MiB maximum heap.
All their reports and exits matched. Their sources fell below the
size threshold. The Metabase time ranges overlapped in both modes.

## Normalizing a single distinct union member

The normalizer keeps the first distinct shape and result in local bindings.
It creates a shape index and member vector when it encounters a second
shape. A test covers unknown provenance, nullability, distinct shape order,
and merging JVM boxing facts. The suite passed 2,244 tests and 7,357
assertions. A packaged fixture kept the same incompatible call and trust
counts.

The four cold corpus reports and exits matched the `be7efad` controls.
On the pinned `d24cacd` Typespec source, all four default self-checks also
matched. Both candidate self-checks had lower peak RSS and estimated
cumulative JVM heap allocation than both controls. The self-check ABBA
used the allocation agent in each JVM.

| Input | Mode | Wall time (s) | Peak RSS (MiB) |
|---|---|---:|---:|
| Metabase | Default | 20.360 → 20.794 | 2651.1 → 2678.9 |
| Metabase | Strict nil | 20.619 → 20.861 | 2672.9 → 2640.4 |
| data.json 2.5.2 | Default | 1.881 → 1.939 | 263.8 → 285.8 |
| data.json 2.5.2 | Strict nil | 1.957 → 1.914 | 266.3 → 263.8 |
| Typespec `d24cacd` source | Default | 75.763 → 72.684 | 2329.4 → 2109.9 |

Self-check allocations fell from 128.491 to 121.668 GiB. The wall time
ranges overlapped in all five comparisons.

## Source declaration indexing for editor requests

An editor session reuses the load-time declaration index while it retains
the same parsed file. A changed file is indexed again, and a removed file
leaves the session snapshot. The suite passed 2,245 tests and 7,366
assertions. Both packaged JARs returned the same check report and `serve`
replies for saved, unsaved, and restored content.

Each ABBA arm ran 11 measured rounds after 5 warm-up rounds in the
same JVM. The 300-file comparison used `7e77e2b`. The 600-file comparison
used `be7efad` with the same editor change. Each hover checked the type
and definition returned for the symbol.

| Input | Hover | Median latency (ms) | Median request thread allocation (MiB) |
|---|---|---:|---:|
| 300 files | Saved | 122.455 → 119.774 | 141.69 → 139.49 |
| 300 files | Buffer | 123.307 → 119.407 | 141.79 → 139.59 |
| 600 files | Saved | 250.829 → 243.193 | 281.95 → 283.80 |
| 600 files | Buffer | 253.262 → 243.426 | 282.19 → 284.03 |

Whole-process peak RSS for the warm harness moved from 1128.5 to
1118.7 MiB for 300 files and from 1186.9 to 1145.5 MiB for 600 files.
The 600-file peak RSS ranges overlapped. All four standard cold corpus
reports and exits matched on the combined build.

| Input | Mode | Wall time (s) |
|---|---|---:|
| Metabase | Default | 20.403 → 20.798 |
| Metabase | Strict nil | 20.542 → 20.650 |
| data.json 2.5.2 | Default | 1.929 → 1.956 |
| data.json 2.5.2 | Strict nil | 1.946 → 1.931 |

The default Metabase repeat was 20.299 → 20.136 s with the same
report and exit. The timing ranges overlapped in both series.

## Equality with a stable keyword Var

The checker uses a source keyword initializer in an ordinary `=` or
`not=` guard on a local when the Var is stable. The paired packaged
fixture passes in both nil modes for the matching sentinel. It retains
`TSP2345` for a different keyword, a redefined Var, a dynamic binding,
and a local that shadows the source name. The suite passed 2,246 tests
and 7,367 assertions.

In pinned Metabase, `mcp/permissions.clj` compares `policy` with
`unrestricted-policy` before reaching `seq` or `some`. The comparison
excludes `:unrestricted` from the second operand of `or`, removing the
false `TSP2345` diagnostics at 59:52 and 75:46. The default count fell
from 21,448 to 21,446 and the strict-nil count from 23,127 to 23,125.
The remaining diagnostics, including their order, and other report fields
matched. The data.json reports matched byte for byte in both modes.
All exit statuses matched.

Cold ABBA used the reviewed report hash and exit for each JAR. The
ordinary Metabase timing change reversed in the repeat. Both data.json
modes had overlapping wall-time ranges in the repeat.

| Input | Mode | First wall time (s) | Repeat wall time (s) |
|---|---|---:|---:|
| Metabase | Default | 20.023 → 20.535 | 20.897 → 19.749 |
| Metabase | Strict nil | 20.564 → 20.109 | |
| data.json 2.5.2 | Default | 1.930 → 2.025 | 2.168 → 2.167 |
| data.json 2.5.2 | Strict nil | 1.912 → 1.999 | 1.993 → 2.031 |


## A 512 MiB heap for small-source checks

The `e8f5ba2` JAR ran in both arms. The control used the default
collector and a 3072 MiB maximum heap. The candidate used
`-Xmx512m -XX:+UseSerialGC`. Reports and exit statuses matched
in each comparison.

| Input | JVM | Mode | Wall time (s) | Peak RSS (MiB) |
|---|---|---|---:|---:|
| data.json 2.5.2 | Corretto 25 | Default | 2.029 → 1.867 | 233.2 → 246.8 |
| data.json 2.5.2 | Corretto 25 | Strict nil | 1.978 → 1.960 | 223.0 → 253.9 |
| data.json 2.5.2 | Corretto 26 | Default | 1.921 → 1.977 | 273.5 → 204.4 |
| data.json 2.5.2 | Corretto 26 | Strict nil | 1.977 → 1.968 | 276.7 → 197.5 |
| Generated report | Corretto 25 | Default | 2.162 → 2.214 | 296.9 → 256.0 |
| Generated report | Corretto 25 | Strict nil | 2.180 → 2.167 | 297.0 → 256.3 |

`src/report.clj` in the generated project defines a function with an
`int?` argument contract. A second function calls it 3,521 times with
one untyped parameter. A third calls it 623 times with a string. The
packaged check returned exit 1 with all 4,144 diagnostics and a single
unknown origin grouping 3,521 diagnostics. Both candidate peaks were
lower than both controls in each mode.

## Writing type evidence directly

Type origins and assumptions update metadata with `assoc` and `with-meta`.
The paired fixture kept its type mismatch, the unknown parameter origin,
and the `any` trust count. The suite passed 2,247 tests and 7,373
assertions. All four cold corpus reports and exits matched `2ae7670`.

In a small ABBA with two million origin and assumption updates per run,
benchmark-thread allocations fell from 1.136 to 0.400 GB. The harness
checked that the unknown cause and assumption survived both updates.
The pinned Typespec self-check also matched its output in all four runs.
Its estimated cumulative JVM allocations fell from 121.847 to
119.488 GiB, with both candidates below both controls. Peak RSS medians
were 2121.3 and 2158.7 MiB.

| Input | Mode | Standard wall time (s) |
|---|---|---:|
| Metabase | Default | 20.073 → 20.411 |
| Metabase | Strict nil | 20.333 → 20.543 |
| data.json 2.5.2 | Default | 1.948 → 1.966 |
| data.json 2.5.2 | Strict nil | 1.932 → 1.943 |

The standard wall-time ranges overlapped in all four comparisons.

A separate default Metabase ABBA with the allocation agent reproduced
all reports and exits. Estimated cumulative JVM allocation fell from
17.402 to 17.290 GiB, with both candidate runs below both controls.
Wall medians were 20.438 → 20.222 s and peak RSS was
2583.3 → 2600.0 MiB in that series.

## Rebuilt first-check checkpoint

The workspace build of `2cec61b` passed `clojure -M:test` with
2,247 tests and 7,373 assertions. `clojure -T:build uber`
produced `target/typespec.jar` with SHA-256
`67ce098d9e3bd6f76a29995317da16387c9eb8ed494e419adb8f8f4a7b52749d`.

The packaged CLI reports the number of sources found and read. On the
historical fixtures it reported `empty` for the explicit empty directory,
`complete` for one valid file, and `partial` for a syntax error or invalid
UTF-8. The empty scan exited with status 0. `--require-sources` gave
status 1 on that scan. An intentionally empty `:paths []` succeeded
with the default source options. The packaged examples also exercised
unknown origins, suppression, trust counts, and the baseline status 2
for a file removed from the input set.

The package reproduced the passing and failing keyword-guard fixtures on
Corretto 25. The generated 4,144-diagnostic report matched on the same
JVM with a 512 MiB heap, grouping all 3,521 unknown consequences at one
parameter.

| Corpus | Mode | Source files read | Diagnostics | Exit |
|---|---|---:|---:|---:|
| Metabase | Default | 1,966 | 21,446 | 1 |
| Metabase | Strict nil | 1,966 | 23,125 | 1 |
| data.json 2.5.2 | Default | 1 | 48 | 0 |
| data.json 2.5.2 | Strict nil | 1 | 91 | 1 |

The independently rebuilt reports matched the accepted engine reports
byte for byte. Compared with the session start at `57d8882`, the
Metabase reports dropped six default and seven strict diagnostics.
The removals came from dynamic map membership in
`query_permissions/impl.clj` at line 867, guaranteed regex groups in
`documents/markdown.clj` at lines 825 and 829 and at line 833 in strict
nil, a saved truthy condition in `mcp/session.clj` at line 173, and
keyword guards in `mcp/permissions.clj` at lines 59 and 75.

One warning in `prompt_fingerprint.clj` now shows the inferred `some?`
actual type at the same origin. The remaining diagnostic order, report
fields, and exit statuses matched. Both data.json reports matched byte
for byte.

The stock cold ABBA used Corretto 26 with a 3072 MiB maximum heap.
The comparison starts at the quality checkpoint `aa55e90`. The two
reviewed keyword-guard removals account for the Metabase report deltas.
Each run matched its reviewed report hash and exit status.

| Corpus | Mode | Wall time (s) | Peak RSS (MiB) | CPU (s) |
|---|---|---:|---:|---:|
| Metabase | Default | 20.888 → 20.020 | 2590.2 → 2652.2 | 100.00 → 95.37 |
| Metabase | Strict nil | 20.897 → 20.452 | 2651.7 → 2567.4 | 99.80 → 97.15 |
| data.json 2.5.2 | Default | 1.919 → 1.935 | 275.5 → 276.6 | 6.64 → 6.63 |
| data.json 2.5.2 | Strict nil | 1.949 → 1.918 | 276.5 → 276.8 | 6.74 → 6.69 |

The rebuilt package also matched the recorded core.async 1.8.741
reports on 10 source files and next.jdbc 1.2.780 reports on 17 source
files. Their default and strict-nil runs preserved the exit statuses
and diagnostic counts of 273/317 and 229/350 respectively.

### Current engine with a smaller Java 25 heap

Both arms used the `2cec61b` package on Corretto 25.0.5.1. The control
used the default collector with a 3072 MiB maximum heap. The candidate
used `-Xmx1536m -XX:+UseParallelGC -XX:ActiveProcessorCount=6`. Each
of the 16 reports and exit statuses matched the independently verified
report for its corpus and nil mode.

| Corpus | Mode | Wall time (s) | Peak RSS (MiB) | CPU (s) |
|---|---|---:|---:|---:|
| Metabase | Default | 19.499 → 18.861 | 1910.4 → 1310.7 | 92.32 → 85.53 |
| Metabase | Strict nil | 19.907 → 18.933 | 1915.0 → 1314.8 | 95.33 → 86.80 |
| data.json 2.5.2 | Default | 1.851 → 1.799 | 212.5 → 245.0 | 6.18 → 5.44 |
| data.json 2.5.2 | Strict nil | 1.956 → 1.824 | 222.8 → 238.0 | 6.65 → 5.48 |

Metabase median peak RSS fell by about 600 MiB in both modes.
The candidate peak RSS increased on data.json in both modes.

## Skipping top-level source separators

`e003946` skips whitespace and semicolon comments between top-level forms
on the indexing reader used by the ordinary check. The paired fixture
checks the same directive and diagnostic coordinates with and without
cancellation enabled. The suite passed 2,256 tests and 7,432 assertions.

The 3072 MiB cold ABBA against `7c6fb14` matched the reviewed reports and
exits for both nil modes on Metabase and data.json. The repeated Metabase
series also matched. The median timings moved in different directions
between series and median peak RSS stayed within 14 MiB of the Metabase
controls.

| Metabase mode | First wall time (s) | Repeat wall time (s) |
|---|---:|---:|
| Default | 11.768 → 12.184 | 11.581 → 11.463 |
| Strict nil | 12.289 → 12.608 | 11.730 → 11.790 |

A separate default-mode ABBA with the allocation agent estimated
6.531 → 6.464 GiB of cumulative JVM heap allocation. Both candidate
estimates were lower than both controls.

## A 512 MiB heap on Metabase

Both arms used the `e003946` JAR on Apple M1 with Amazon Corretto 26.0.2.1.
The control used the default collector with `-Xmx3072m`. The candidate
used `-Xmx512m -XX:+UseParallelGC -XX:ActiveProcessorCount=6`. Each row
is an ABBA of fresh JVMs running `check --json --no-incremental`.
Metabase `6b828bd31bf1cdd9875c367ea7d931a76463bac6` provided 965 files
under `src/metabase`. The runs used the partial classpath and macro
contracts alongside this report. Data.json 2.5.2 provided one file.

| Corpus | Mode | Wall time (s) | Peak RSS (MiB) | Diagnostics | Exit |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 11.290 → 12.533 | 2017.3 → 629.6 | 9,157 | 1 |
| Metabase | Strict nil | 11.755 → 11.784 | 2100.4 → 633.7 | 10,019 | 1 |
| data.json 2.5.2 | Default | 2.201 → 2.165 | 275.0 → 226.8 | 48 | 0 |
| data.json 2.5.2 | Strict nil | 2.180 → 2.079 | 272.1 → 217.0 | 89 | 1 |

Every JSON report and exit status matched its reviewed reference.
The strict-nil Metabase time ranges overlapped. The default Metabase
median increased by 1.243 s. All four Metabase candidate peaks were
between 628 and 635 MiB. A strict-nil check with both source requirement
flags also matched at 628.5 MiB peak RSS. The 1,966-file Metabase snapshot
has separate [measurements with a 2 GiB heap](#parallel-gc-with-a-2-gib-heap).

In a separate trace of the same Metabase default workload, G1 with
`-Xmx3072m` expanded the heap to a capacity of 1,812 MiB. Late young
collections left about 210–215 MiB occupied at that capacity. The
allocation agent counted about 6.5 GiB cumulatively across each JVM run.

## Sorting and writing check reports

The checker compares diagnostic file, row, column, and code directly.
The CLI writes the JSON report through a buffered writer. The package
was compared with `14abc62` on Apple M1 with Corretto 26.0.2.1 and a
3072 MiB maximum heap, using the 965-file Metabase checkout above and
data.json 2.5.2. Both nil modes preserved the reviewed JSON bytes and
exit codes. The suite passed 2,257 tests and 7,436 assertions.

An independent fixture has 128 source files with 256 invalid `inc`
calls each. Its 6.5 MiB JSON report contains 32,768 instances of
`TSP2345`. The comparison checked the exact position and order of every
diagnostic, along with identical report bytes and exit 1.

| Input | Mode | First wall time (s) | Repeat wall time (s) | Repeat peak RSS (MiB) |
|---|---|---:|---:|---:|
| Metabase | Default | 9.890 → 9.796 | 11.872 → 11.859 | 2077.7 → 2103.7 |
| Metabase | Strict nil | 11.733 → 12.331 | 11.931 → 11.957 | 2107.5 → 2001.3 |
| data.json 2.5.2 | Default | 2.249 → 2.209 | 2.167 → 2.251 | 270.9 → 281.7 |
| data.json 2.5.2 | Strict nil | 2.362 → 3.241 | 2.241 → 2.240 | 266.5 → 273.6 |

In a separate Metabase default ABBA, estimated cumulative JVM heap
allocation fell from 6.464 to 6.444 GiB. Both candidate estimates were
below both controls. The uninstrumented Metabase process still peaked
at around 2 GiB RSS with the 3072 MiB heap limit.

The large report took 5.404 → 4.624 s at 1002.3 → 1077.4 MiB peak RSS
in the uninstrumented ABBA. With the allocation agent, it took
4.583 → 4.918 s at 1084.4 → 1085.2 MiB peak RSS. Estimated cumulative
heap allocation fell from 2.488 to 2.420 GiB, with both candidates
below both controls. A separate Metabase strict-nil run with the
512 MiB profile and both source requirements matched at 623.8 MiB
peak RSS.

## Reusing flat union alternatives

`members` and `read-members` reuse the existing types in short unions
whose alternatives need no further expansion.
The returned sequence still permits one-at-a-time consumption. The
regression test exercises that behavior and checks unresolved-reference
evidence and platform nullability. The full suite passed 2,258 tests
and 7,452 assertions.

The packaged comparison against `c190535` used Corretto 26.0.2.1 on
Apple M1 with a 3072 MiB maximum heap. The 965-file Metabase checkout
and data.json 2.5.2 matched their reviewed JSON bytes and exit statuses
in both nil modes across all 28 cold and instrumented runs.

| Input | Mode | First wall time (s) | First peak RSS (MiB) | Repeat wall time (s) | Repeat peak RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 11.738 → 11.404 | 1938.0 → 2057.7 | 12.213 → 12.109 | 1902.2 → 1824.3 |
| Metabase | Strict nil | 11.821 → 12.286 | 2072.3 → 2033.0 | 13.059 → 13.065 | 1835.8 → 1905.3 |
| data.json 2.5.2 | Default | 2.168 → 2.196 | 292.4 → 278.8 | | |
| data.json 2.5.2 | Strict nil | 2.160 → 2.058 | 267.8 → 267.0 | | |

Metabase peak RSS moved in opposite directions across the repeats. A
separate strict-nil run with the 512 MiB profile and both source
requirements matched at 632.4 MiB peak RSS.

In an instrumented Metabase default ABBA, cumulative heap allocation
fell from 6.413 to 6.187 GiB, a reduction of about 231 MiB. Both candidate
runs allocated less than both controls. A separate warmed ABBA called
the two operations directly and counted allocation on the caller thread.

| Input | `members` (bytes/call) | `read-members` (bytes/call) |
|---|---:|---:|
| Two flat alternatives | 1072 → 248 | 2152 → 235 |
| Eight flat alternatives | 4824 → 664 | 9728 → 664 |
| Union with a platform member in strict nil | 2756 → 2103 | 4816 → 4248 |
| 64 alternatives | 29360 → 29384 | 66072 → 66864 |

## Source traversal and diagnostic text

Each change ran separately against the preceding JAR on Corretto 26
with a 3072 MiB heap limit. Each pair below gives the two medians from
one cold ABBA. All 48 runs matched the reviewed JSON bytes and exit
codes for the 965-file Metabase input and data.json 2.5.2 in both nil
modes. The printer also produced identical text across all 15,590
top-level Metabase forms.

| Change | Control | Metabase time (s) | Strict nil (s) | Metabase RSS (MiB) | Strict nil RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Ignore traversal | `42670ff` | 11.133 → 10.965 | 11.073 → 10.930 | 2110 → 2098 | 2107 → 2097 |
| Spec registrations | `6a4ef3f` | 11.130 → 11.437 | 11.146 → 11.014 | 2097 → 2048 | 2110 → 2104 |
| Expression printer | `a5796c2` | 11.577 → 11.080 | 10.873 → 10.870 | 2066 → 2066 | 2095 → 2052 |

| Change | data.json time (s) | Strict nil (s) | data.json RSS (MiB) | Strict nil RSS (MiB) |
|---|---:|---:|---:|---:|
| Ignore traversal | 2.038 → 2.070 | 2.033 → 2.075 | 279 → 284 | 264 → 294 |
| Spec registrations | 2.108 → 1.980 | 2.014 → 2.031 | 280 → 261 | 270 → 291 |
| Expression printer | 2.056 → 2.094 | 2.000 → 2.071 | 275 → 271 | 274 → 282 |

Separate instrumented Metabase ABBA runs measured cumulative heap
allocation of 6.242 → 6.178 GiB, 6.217 → 6.157 GiB and 6.154 → 6.120 GiB
respectively. Both candidates in each run allocated less than either
control. Peak RSS was less consistent. For example, the instrumented
printer run rose from 1863 to 2008 MiB. The data.json ignore traversal
repeat took 1.995 → 2.237 s and 2.093 → 1.979 s with strict nil.
These samples establish a reduction in allocation volume. They leave
the effect on process memory and wall time uncertain.

## Cold checks with a smaller heap

The `b01465d` JAR ran on Apple M1 with Corretto 26.0.2.1. The inputs
were the [965-file Metabase checkout and data.json 2.5.2](#a-512-mib-heap-on-metabase).
Each row compares fresh JVMs in ABBA order using `bench.py` with
`check --json --no-incremental`. All 192 runs across 12 configurations
matched the four reviewed JSON hashes and exit statuses. The Metabase
reference includes the five new callback schema locations in each mode.

Both arms used `-XX:+UseParallelGC -XX:ActiveProcessorCount=6`. The control
used `-Xmx512m`. The following candidate used `-Xmx384m -XX:TieredStopAtLevel=1`.
Values are medians of two samples per arm.

| Input | Mode | Wall time (s) | Peak RSS (MiB) | Diagnostics | Exit |
|---|---|---:|---:|---:|---:|
| Metabase | Default | 10.632 → 8.655 | 641.8 → 479.9 | 9157 | 1 |
| Metabase | Strict nil | 11.391 → 8.806 | 633.8 → 489.2 | 10019 | 1 |
| data.json | Default | 2.005 → 1.494 | 211.7 → 207.5 | 48 | 0 |
| data.json | Strict nil | 2.071 → 1.468 | 217.0 → 213.3 | 89 | 1 |

With both source requirements enabled, Metabase returned the same reports
and exits at 485.6 and 483.7 MiB peak RSS. The packaged CLI also accepted
a clean file and returned exit 1 for an invalid file with `--summary`.

For a smaller footprint, `-Xmx320m -XX:+UseParallelGC -XX:ActiveProcessorCount=6
-XX:TieredStopAtLevel=1 -XX:NewRatio=4` gave the following results.

| Input | Mode | Wall time (s) | Peak RSS (MiB) |
|---|---|---:|---:|
| Metabase | Default | 11.015 → 9.412 | 633.9 → 428.5 |
| Metabase | Strict nil | 11.199 → 9.273 | 635.6 → 433.2 |
| data.json | Default | 1.972 → 1.347 | 221.8 → 180.0 |
| data.json | Strict nil | 1.885 → 1.384 | 216.1 → 177.6 |

At 320 MiB with tier 1 and the default young generation settings,
two Metabase ABBAs per mode gave candidate medians of 8.79–8.96 seconds
and 462–466 MiB peak RSS. At 288 MiB the medians rose to 9.68 and 10.26
seconds. Tier 1 [slowed an earlier larger Metabase run](#hotspot-runtime-flag-experiments).
Measure your own workload before adopting a small heap or limiting
compilation for watch, serve or LSP. These flags are opt-in.

### Repeated editor diagnostics

This measures the language server separately from cold CLI runs. On the
same M1 with Corretto 26, a fresh server per run used `-Xmx512m
-XX:+UseParallelGC -XX:ActiveProcessorCount=6` with normal tiered
compilation. ABBA compared f05498c with reuse of the last diagnostic
report. The client opened one document, requested diagnostics three times,
appended `(inc "bad")`, requested diagnostics twice, reverted and requested
diagnostics twice more. Each request waited for the preceding response and
sent the previous result ID when available. All response bytes matched.

| Input | First pull (s) | Unchanged (s) | Edit or revert (s) | Startup + seven pulls (s) | Peak RSS (MiB) |
|---|---:|---:|---:|---:|---:|
| Metabase, src/metabase/actions/actions.clj | 11.00 → 11.34 | 3.584 → 0.109 | 3.13 → 4.65 | 34.10 → 22.48 | 754 → 710 |
| data.json, src | 0.56 → 0.61 | 0.169 → 0.020 | 0.194 → 0.221 | 3.12 → 2.58 | 263 → 248 |

Values are medians by request category or by process for totals and RSS.
After edits the checker still ran in full. These requests took longer in
this sequence, which also gave the JVM fewer checks to warm up. Metabase
used the same source tree and partial classpath as the CLI benchmark,
without the CLI macro configuration.

A second ABBA compared 2bb6dfe against parallel body checks on diagnostic
cache misses, with the same protocol and flags. Again all replies matched.

| Input | First pull (s) | Unchanged (s) | Edit or revert (s) | Startup + seven pulls (s) | Peak RSS (MiB) |
|---|---:|---:|---:|---:|---:|
| Metabase | 10.75 → 6.96 | 0.100 → 0.125 | 4.48 → 2.88 | 21.87 → 14.69 | 716 → 666 |
| data.json | 0.61 → 0.59 | 0.019 → 0.018 | 0.266 → 0.220 | 2.83 → 2.53 | 245 → 236 |

The single-file run and unchanged requests do not enter the parallel
body checker. Their differences illustrate run-to-run variation.

### Language server heap settings

At 5b22c45 each server opened the same document as above, pulled once,
then alternated between appending `(inc "bad")` and reverting it for 13
edits. After each edit it requested diagnostics twice, passing the last
result ID. All 29 responses per process (initialize, 27 diagnostics,
shutdown) matched byte for byte for each project. Two fresh processes per
setting ran in forward and reverse order on each corpus with Corretto 26,
Parallel GC and six active processors. Totals include initialization and
all diagnostic requests. Edit latency is the median for edits 4 through 13.

| Heap, compilation, extra flag | Metabase total (s) | Edit (s) | Unchanged (ms) | Peak RSS (MiB) | data.json total (s) | Peak RSS (MiB) |
|---|---:|---:|---:|---:|---:|---:|
| 512m, tiered | 38.17 | 2.00 | 99 | 818 | 4.26 | 339 |
| 384m, tiered | 38.82 | 2.09 | 103 | 672 | 4.23 | 316 |
| 384m, tier 1 | 51.02 | 3.06 | 301 | 554 | 6.57 | 222 |
| 320m, tier 1, `-XX:NewRatio=4` | 52.34 | 3.11 | 303 | 493 | 6.66 | 206 |
| 320m, tiered, `-XX:NewRatio=4` | 40.36 | 2.13 | 99 | 608 | 4.28 | 277 |

Tier 1 means `-XX:TieredStopAtLevel=1`. It improved startup but slowed
repeated checks in both projects. Heap limits exclude native allocations
and JIT code. Projects with larger live data may need more heap.

### Share repeated symbols during source conversion

Compared with d4f7abd, conversion now keeps one symbol per distinct
metadata-free name within a file. The table is local to the conversion.
A separate 512 MiB JVM warmed up by parsing 20 files, then retained
all 965 Metabase parse trees. The difference in live bytes reported by
`gcClassHistogram` before and after retaining the trees fell from
125.8 to 112.8 MiB in both ABBA pairs. Walking the trees by identity
counted 245,180 → 90,217 symbol objects.

Cold CLI medians over two ABBAs per mode, with a 384 MiB heap, Parallel GC,
six active processors and tier 1 on Corretto 26. All report bytes and
exit codes matched.

| Input | Mode | Wall time (s) | Peak RSS (MiB) |
|---|---|---:|---:|
| Metabase | Default | 8.682 → 8.644 | 479.6 → 469.4 |
| Metabase | Strict nil | 8.908 → 9.000 | 482.0 → 467.7 |
| data.json | Default | 1.383 → 1.371 | 203.5 → 198.6 |
| data.json | Strict nil | 1.380 → 1.374 | 203.3 → 206.0 |

Metabase strict nil took 5.3% longer on the first ABBA and 1.6% less
time on the second. The lower Metabase RSS repeated in both modes.

### Share reader row numbers

At f636398 the live heap increase for the same 965 parse trees was
112.8 MiB. Reusing boxed row numbers from 128 through 4095 reduced it to
103.5 MiB. The reader still records the exact coordinates for longer
files. The table occupies a fixed amount of memory per checker class
loader. Sharing a row can require rebuilding a position map.

The 384 MiB comparison used the same settings and two ABBAs per mode
as the symbol experiment. At 288 and 256 MiB each side also used
`-XX:NewRatio=4`, with one ABBA per mode. All 64 packaged reports and
exit codes matched their respective controls.

| Input | Mode | Heap | Wall time (s) | Peak RSS (MiB) |
|---|---|---:|---:|---:|
| Metabase | Default | 384m | 8.950 → 9.155 | 468.4 → 461.4 |
| Metabase | Strict nil | 384m | 9.168 → 9.116 | 467.4 → 459.9 |
| data.json | Default | 384m | 1.318 → 1.340 | 206.6 → 203.3 |
| data.json | Strict nil | 384m | 1.347 → 1.327 | 202.8 → 203.1 |
| Metabase | Default | 288m | 9.654 → 9.664 | 407.3 → 397.2 |
| Metabase | Strict nil | 288m | 9.842 → 9.745 | 412.7 → 401.0 |
| Metabase | Default | 256m | 9.787 → 9.647 | 406.5 → 391.3 |
| Metabase | Strict nil | 256m | 10.166 → 10.178 | 405.5 → 396.7 |
| data.json | Default | 256m | 1.390 → 1.445 | 180.3 → 178.3 |
| data.json | Strict nil | 256m | 1.392 → 1.386 | 175.1 → 178.5 |

The memory improvement repeated on Metabase. Wall time increased in
both default 384m Metabase comparisons and varied at smaller heap sizes.
Small projects may see little benefit. The 256m results apply to this
snapshot and configuration, which may have a smaller live set than
other projects.

### Compact source positions

Compared with `aa7b6c6`, storing the four coordinates in immutable map
fields removes the backing array from each retained position. A live
class histogram after parsing the same 965 Metabase files showed
103.5 → 79.2 MiB above the warmed reader in each half of an ABBA.
This is the retained tree size, measured separately from process RSS.

One cold ABBA per mode used Corretto 26, Parallel GC, six active
processors and tier 1 compilation. The 256m runs also used
`-XX:NewRatio=4`. All 32 JSON reports and exit codes matched.

| Input | Mode | Heap | Wall time (s) | Peak RSS (MiB) |
|---|---|---:|---:|---:|
| Metabase | Default | 384m | 8.682 → 8.343 | 461.5 → 433.6 |
| Metabase | Strict nil | 384m | 8.562 → 8.426 | 462.4 → 435.8 |
| data.json | Default | 384m | 1.238 → 1.249 | 202.8 → 202.9 |
| data.json | Strict nil | 384m | 1.264 → 1.265 | 208.4 → 211.1 |
| Metabase | Default | 256m | 8.759 → 8.755 | 388.8 → 365.1 |
| Metabase | Strict nil | 256m | 8.445 → 8.342 | 396.0 → 372.1 |
| data.json | Default | 256m | 1.249 → 1.276 | 183.4 → 175.5 |
| data.json | Strict nil | 256m | 1.249 → 1.263 | 179.1 → 180.5 |

Metabase peak RSS dropped about 6% in all four comparisons. Small
projects showed no consistent RSS benefit and slightly longer launches.

### Compact tokens and branches

Compared with `7194873`, field-backed token and branch maps reduced the
live parse tree from 79.2 to 55.2 MiB in both halves of a heap histogram
ABBA. The same 965 files contained 364,804 compact tokens and 169,739
compact branches. Edits return ordinary persistent maps. Repeated
lookups use the original fields.

One cold ABBA per mode used the same settings as the compact position
experiment. All 32 JSON reports and exit codes matched.

| Input | Mode | Heap | Wall time (s) | Peak RSS (MiB) |
|---|---|---:|---:|---:|
| Metabase | Default | 384m | 7.873 → 8.012 | 433.9 → 409.0 |
| Metabase | Strict nil | 384m | 7.894 → 7.992 | 436.8 → 409.9 |
| data.json | Default | 384m | 1.240 → 1.250 | 208.8 → 209.7 |
| data.json | Strict nil | 384m | 1.253 → 1.265 | 205.7 → 206.1 |
| Metabase | Default | 256m | 8.295 → 8.371 | 367.7 → 339.5 |
| Metabase | Strict nil | 256m | 8.622 → 8.479 | 371.2 → 346.4 |
| data.json | Default | 256m | 1.241 → 1.252 | 178.1 → 176.4 |
| data.json | Strict nil | 256m | 1.255 → 1.276 | 182.5 → 182.8 |

Peak RSS fell by 5.7–7.7% on Metabase. The 384m runs took 1.2–1.8%
longer. The 256m runs varied by mode. Small projects still saw little
memory benefit and slightly slower starts.

A separate same-JAR ABBA changed only the maximum heap from 256m to
192m with `-XX:NewRatio=4`. All 16 reports and exit codes matched.
On Metabase the default run went from 8.345 to 8.644 s and from 343.1
to 334.0 MiB peak RSS. Strict nil went from 8.476 to 8.892 s and from
346.4 to 336.4 MiB. For this snapshot 256m leaves more room for growth
at a modest RSS cost. Larger projects may require a larger heap.

### Nested collection separators

Compared with `c10c065`, reading ordinary lists, vectors and maps
without building nodes for separators reduced allocation in a single
reader thread from 2,812 to 1,161 MiB for 15,590 forms in 965 files.
This uses the thread allocation counter after warming the reader on
60 files. A full scan took 3.67–3.87 s before and 1.95–2.00 s after
in two passes per JVM, with four JVMs in ABBA order. The allocation
counter includes garbage collected during the scan.

The packaged checker used one ABBA per mode with the settings above.
Each of the 32 reports matched the reference JSON and exit code.

| Input | Mode | Heap | Wall time (s) | Peak RSS (MiB) |
|---|---|---:|---:|---:|
| Metabase | Default | 256m | 8.420 → 7.742 | 341.9 → 342.9 |
| Metabase | Strict nil | 256m | 8.499 → 7.730 | 344.0 → 343.8 |
| data.json | Default | 256m | 1.254 → 1.232 | 177.1 → 176.1 |
| data.json | Strict nil | 256m | 1.256 → 1.248 | 176.2 → 177.3 |
| Metabase | Default | 384m | 7.944 → 7.293 | 408.0 → 409.4 |
| Metabase | Strict nil | 384m | 7.993 → 7.339 | 409.2 → 410.3 |
| data.json | Default | 384m | 1.256 → 1.228 | 213.8 → 200.0 |
| data.json | Strict nil | 384m | 1.287 → 1.291 | 207.4 → 204.4 |

The Metabase runs finished 8–9% sooner with little change in peak RSS.

### Ordinary source symbols

Compared with `14a7077`, the reader handles words beginning with ASCII
letters or an underscore using rewrite-clj's symbol and token functions.
The parsed values, positions, metadata and reader failures matched on
14,700 generated fragments and 1,073 files. Reading the 15,590 Metabase
forms on one thread after a 60-file warmup allocated 912–914 MiB per pass,
down from 1,160–1,162 MiB. This measures cumulative allocation.

One cold ABBA per input and mode used Corretto 26, Parallel GC, six active
processors and tier 1. The 256m runs also used `-XX:NewRatio=4`. All 32
reports and exit codes matched. The observed time differences are small.

| Input | Mode | Heap | Wall time (s) | Peak RSS (MiB) |
|---|---|---:|---:|---:|
| Metabase | Default | 256m | 7.693 → 7.551 | 340.0 → 338.8 |
| Metabase | Strict nil | 256m | 7.674 → 7.590 | 343.2 → 343.1 |
| data.json | Default | 256m | 1.273 → 1.252 | 181.3 → 178.1 |
| data.json | Strict nil | 256m | 1.266 → 1.242 | 175.4 → 174.7 |
| Metabase | Default | 384m | 7.250 → 7.135 | 409.5 → 408.0 |
| Metabase | Strict nil | 384m | 7.316 → 7.239 | 410.7 → 411.0 |
| data.json | Default | 384m | 1.250 → 1.236 | 203.0 → 200.7 |
| data.json | Strict nil | 384m | 1.256 → 1.236 | 205.9 → 202.3 |

On the preceding build (`14a7077`) an additional ABBA compared the 256m
profile against 192m with `-XX:+UseCompactObjectHeaders`. Peak RSS fell
from 338–342 to 317–320 MiB on Metabase while wall time rose 1.7–3.6%.
The 160m variant peaked at 316–319 MiB. These smaller heaps leave less
room for larger inputs. All three compact-header variants (256m, 192m
and 160m) preserved both corpora's JSON and exit codes in both modes.

### POSIX launcher settings

The same JAR built from the source in `c78df23` ran on both sides. The
baseline allowed Corretto 26 to size its heap and choose its collector.
The candidate used the launcher's `check` settings. Both let the JVM
detect available processors. Add these arguments to the corpus commands
in the [benchmark guide](README.md) and use the same JAR twice.

```sh
--baseline-heap default --candidate-heap 256m \
  --candidate-jvm-arg=-XX:+UseParallelGC --candidate-jvm-arg=-XX:NewRatio=4 \
  --candidate-jvm-arg=-XX:TieredStopAtLevel=1
```

Each row is the median of two runs per side in one ABBA. Metabase used
the 965-file checkout and partial classpath. All 16 JSON reports and
exit codes matched the reviewed references.

| Input | Mode | Wall time (s) | Peak RSS (MiB) |
|---|---|---:|---:|
| Metabase | Default | 9.701 → 7.616 | 1227.4 → 344.8 |
| Metabase | Strict nil | 9.897 → 7.693 | 1223.0 → 350.9 |
| data.json | Default | 1.773 → 1.247 | 263.2 → 181.8 |
| data.json | Strict nil | 1.794 → 1.262 | 270.2 → 182.1 |

In a separate ABBA the same 256m settings with six active processors
peaked at 340–343 MiB on Metabase and took 7.72–7.81 s. The launcher
leaves CPU detection enabled to respect smaller CPU allocations. The
heap needed for a different corpus, classpath or command can vary.

### Repeated keyword completions in LSP

The baseline was `11734b4`. Each fresh LSP process used Corretto 26,
a 256m heap, Parallel GC, six active processors and `-XX:NewRatio=4`
with regular tiered compilation. The clients opened unsaved buffers
based on three Metabase sources in order (actions, lib/util, then
xrays/automagic_dashboards/comparison) and one data.json source.
Each appended a lookup on a map with three keyword fields, then requested
completion at `:`, `:n`, `:na` and `:nam`. Metabase used the partial classpath
without extra macro contracts. All 80 responses across both ABBAs matched
byte for byte, including the edit ranges.

| Corpus | First request (s) | Subsequent prefix (s) | Initialize and all completions (s) | Peak RSS (MiB) |
|---|---:|---:|---:|---:|
| Metabase | 3.807 → 3.967 | 3.148 → 0.098 | 40.75 → 16.51 | 608 → 477 |
| data.json | 0.510 → 0.526 | 0.180 → 0.047 | 2.35 → 1.96 | 241 → 223 |

Medians include all repeated prefix requests. The first request at each
new location still checks the project. The slowest location's first
request rose from 4.45 to 5.71 seconds in this sequence.

### Processing earlier source files for editor queries

Baseline `503d67e` and the candidate used the same settings and files as
the repeated completion test. The signature client appended
`(subs "abcd" 0 2)`, requested help on each of the three parameters and
then hovered over the string. The keyword client followed the sequence
above. All 160 responses across both workloads and corpora matched byte
for byte. The table shows medians from ABBA, including initialization
in the totals.

| Workload | Corpus | First query (s) | First query in last Metabase file (s) | Total (s) | Peak RSS (MiB) |
|---|---|---:|---:|---:|---:|
| Signatures and hover | Metabase | 4.01 → 3.99 | 4.68 → 3.06 | 23.01 → 17.38 | 540 → 542 |
| Signatures and hover | data.json | 0.47 → 0.54 | — | 1.95 → 2.07 | 225 → 226 |
| Keyword completion | Metabase | 3.80 → 3.84 | 5.24 → 3.63 | 15.51 → 12.64 | 497 → 468 |
| Keyword completion | data.json | 0.52 → 0.54 | — | 1.93 → 1.96 | 219 → 223 |

The parallel pass starts with at least 32 selected files before the
cursor's file. It publishes their inferred returns in order before checking
the active file. Reference searches still visit the full component. The
one-file data.json run never entered the parallel pass.

### Primitive character appends for symbol tokens

Baseline `0bb80c5`. ABBA with the same reader workload (15,590 forms,
60 warm-up files) reduced second-pass thread allocations from 913.5 to
801.5 MiB, with times of 1.74–1.77 and 1.70–1.71 seconds respectively.
All 15,774 AST and error digests matched, including Unicode, token
boundaries and malformed inputs.

Cold CLI ABBA on Corretto 26 with six processors, Parallel GC and C1
(`NewRatio=4` for 256m only) showed no consistent change to wall time.
All reports and exit codes matched. Allocations are cumulative and the
process RSS reduction was small.

| Corpus | Heap | Default (s) | Strict nil (s) | Default RSS (MiB) | Strict nil RSS (MiB) |
|---|---:|---:|---:|---:|---:|
| Metabase | 256m | 7.66 → 7.61 | 7.62 → 7.70 | 343 → 341 | 343 → 341 |
| Metabase | 384m | 7.13 → 7.27 | 7.30 → 7.20 | 408 → 408 | 410 → 409 |
| data.json | 256m | 1.26 → 1.26 | 1.25 → 1.25 | 178 → 179 | 179 → 179 |
| data.json | 384m | 1.25 → 1.23 | 1.25 → 1.24 | 202 → 203 | 203 → 203 |

### Diagnostic IDs with plain EDN strings

Baseline `ebc06a6`. On a fixed set of 9,121 Metabase diagnostic records,
hashing their relative paths, ranges, codes and messages took 51.9 → 23.3 MiB
of cumulative thread allocations per pass. Each hash matched the EDN printer.
Cold CLI ABBA used Corretto 26, six processors, Parallel GC and C1
(`NewRatio=4` for 256m only). Both reports and exit codes matched in all
runs. The large reports finished sooner in these samples, with little
change in peak RSS. Small reports showed no consistent speedup.

| Corpus | Heap | Default (s) | Strict nil (s) | Default RSS (MiB) | Strict nil RSS (MiB) |
|---|---:|---:|---:|---:|---:|
| Metabase | 256m | 7.72 → 7.41 | 7.70 → 7.57 | 341 → 343 | 345 → 343 |
| Metabase | 384m | 7.20 → 6.90 | 7.57 → 7.04 | 408 → 408 | 411 → 407 |
| data.json | 256m | 1.24 → 1.25 | 1.26 → 1.25 | 179 → 183 | 183 → 181 |
| data.json | 384m | 1.26 → 1.26 | 1.25 → 1.24 | 201 → 196 | 203 → 199 |

### Function body searches and small argument lists

Baseline `c6b3dbd`. Separate full-corpus passes over the parsed Metabase
forms used 506.9 → 8.8 MiB to search 15,590 trees for directives and
108.7 → 17.1 MiB to map indexed arguments over 103,186 lists. A real
check visits only a subset of these. Instrumented ABBA on the default
Metabase check at 256m estimated a reduction of 79 MiB of cumulative JVM
allocations per process. The uninstrumented timings and peak RSS show
no consistent improvement. All JSON bytes and exit codes matched.
Corretto 26, six processors, Parallel GC and C1, `NewRatio=4` at 256m.

| Corpus | Heap | Default (s) | Strict nil (s) | Default RSS (MiB) | Strict nil RSS (MiB) |
|---|---:|---:|---:|---:|---:|
| Metabase | 256m | 7.37 → 7.34 | 7.42 → 7.64 | 342 → 342 | 344 → 344 |
| Metabase | 384m | 6.85 → 6.92 | 7.35 → 7.41 | 410 → 412 | 410 → 411 |
| data.json | 256m | 1.28 → 1.24 | 1.24 → 1.26 | 183 → 178 | 175 → 183 |
| data.json | 384m | 1.23 → 1.23 | 1.24 → 1.25 | 201 → 197 | 203 → 201 |

### String and keyword reader positions

Baseline `258a7a2`. All 29,494 AST and error digests matched on project
sources and generated cases, including malformed literals. In ABBA on
15,590 Metabase forms, second-pass thread allocations fell from 801.5 to
664.9 MiB and parse time from 1.68 to 1.58–1.59 seconds. Cold CLI ABBA
(Corretto 26, Parallel GC, six processors, C1, `NewRatio=4` at 256m)
showed no consistent change in peak RSS or wall time on Metabase.
Reports and exit codes were identical.

| Corpus | Heap | Default (s) | Strict nil (s) | Default RSS (MiB) | Strict nil RSS (MiB) |
|---|---:|---:|---:|---:|---:|
| Metabase | 256m | 7.37 → 7.54 | 7.39 → 7.35 | 343 → 341 | 340 → 343 |
| Metabase | 384m | 7.07 → 6.93 | 7.05 → 7.00 | 408 → 408 | 408 → 411 |
| data.json | 256m | 1.25 → 1.23 | 1.25 → 1.25 | 176 → 177 | 178 → 178 |
| data.json | 384m | 1.23 → 1.23 | 1.25 → 1.25 | 195 → 195 | 202 → 198 |

## Repeated hover in one open document

Against 8ba12aa, ABBA with Corretto 26, Parallel GC, six processors,
256m heap, NewRatio=4 and normal tiered compilation. Each document
received four different hover requests on a threaded expression. All
80 responses matched. Holding the most recent document's display labels
helped repeated queries. The first query on a new document was slower.

| Corpus | First hover (s) | Subsequent hover (s) | Startup and all hovers (s) | Peak RSS (MiB) |
|---|---:|---:|---:|---:|
| Metabase, three documents | 3.87 → 4.00 | 1.899 → 0.087 | 27.54 → 12.58 | 551 → 448 |
| data.json, one document | 0.49 → 0.60 | 0.183 → 0.016 | 2.40 → 2.00 | 238 → 211 |

## Share names during a batch of source reads

Baseline 4bab652. Repeated names across 965 Metabase files now share
immutable symbols through a 32,768-slot table during reading. After a
140-file warmup, comparing live class histograms before and after reading
all files gave 55.25 → 50.64 MiB in ABBA. There were 25,618 unique
names and 90,217 → 28,663–28,671 distinct symbol instances. A 160-file
collision test and all four cold reports matched byte for byte.

Cold ABBA on Corretto 26, Parallel GC, C1, six processors and NewRatio=4
at 256m. Metabase RSS was lower across both heaps and nil modes. No
consistent timing change. The one-file data.json input skips the table.

| Corpus | Heap | Default (s) | Strict nil (s) | Default RSS (MiB) | Strict nil RSS (MiB) |
|---|---:|---:|---:|---:|---:|
| Metabase | 256m | 7.80 → 7.84 | 7.85 → 7.81 | 342 → 336 | 344 → 338 |
| Metabase | 384m | 7.17 → 7.05 | 7.14 → 7.26 | 406 → 402 | 411 → 406 |
| data.json | 256m | 1.24 → 1.24 | 1.25 → 1.26 | 174 → 176 | 179 → 182 |
| data.json | 384m | 1.27 → 1.30 | 1.24 → 1.25 | 193 → 201 | 198 → 199 |

## Single-line source positions

Baseline e4b8fff. Using the same live histogram test, 482,137 of
542,805 positions shared the row field with the end row, reducing live
objects after parsing from 50.64 to 46.95 MiB. All 29,494 tree and
reader-error digests matched. Reports and statuses were identical.

Corretto 26 cold CLI, Parallel GC, C1, six processors. One ABBA at
256m with NewRatio=4 and two at 384m. Metabase default at 384m was
slower in the first ABBA (7.34 → 7.72 s), essentially unchanged in
the second (7.263 → 7.266 s). The table pools the two 384m series.

| Corpus | Heap | Default (s) | Strict nil (s) | Default RSS (MiB) | Strict nil RSS (MiB) |
|---|---:|---:|---:|---:|---:|
| Metabase | 256m | 7.82 → 7.82 | 7.84 → 7.83 | 336 → 333 | 338 → 332 |
| Metabase | 384m | 7.26 → 7.43 | 7.44 → 7.37 | 404 → 399 | 403 → 405 |
| data.json | 256m | 1.32 → 1.26 | 1.27 → 1.25 | 179 → 180 | 178 → 180 |
| data.json | 384m | 1.24 → 1.25 | 1.24 → 1.24 | 196 → 196 | 200 → 198 |

## Bounded incremental cache writer

Against 3dca23c, ABBA on 965 Metabase files with Corretto 26, Parallel
GC, six processors, C1, 256m and NewRatio=4. Each arm ran two separate
CLI processes with `check --json --incremental`, starting with an empty
cache in a dedicated root and passing absolute source paths. The first
process checked 965 files, the second reused 965. Both produced identical
JSON apart from the expected incremental counters. SHA-256 checks passed
and body and result bytes after the manifest were identical across arms.

| Mode | Fill (s) | Fill RSS (MiB) | Hit (s) | Hit RSS (MiB) |
|---|---:|---:|---:|---:|
| Default | 14.53 → 13.93 | 387 → 331 | 2.59 → 2.65 | 224 → 216 |
| Strict nil | 14.41 → 14.12 | 375 → 335 | 2.62 → 2.63 | 226 → 218 |

In the separate cold CLI ABBA without incremental caching, Metabase took
7.34 → 7.42 s and 7.32 → 7.43 s with strict nil. RSS was 333 → 333 MiB
and 336 → 334 MiB. Both data.json modes stayed within 1% of baseline
time. All reports and exits matched.

## Bounded incremental cache reader

Against 8e7b444, same incremental CLI ABBA as the writer. Decoding EDN
from a bounded byte stream avoided the full intermediate String. The
second CLI process reused 965 files. Default peak RSS went from 224 to
201 MiB (2.572 → 2.629 s), strict nil from 222 to 206 MiB (2.624 →
2.632 s). Fill times were 13.97 → 13.80 and 14.13 → 14.29 s respectively.
The separate 256m non-incremental ABBA showed wall time differences up
to 1.2% on both corpora. All reports, exits, and incremental body and
result bytes matched.

## Threaded receiver labels

Against bbd1cae, materialize source labels only when needed. Checking a
generated 2,048-step identity thread after warmup allocated 128.1 → 14.1
MB on the checking thread (Corretto 26, C1, Parallel GC, 384m). At 128
steps it was 1.46 → 0.96 MB. In a separate 256m cold CLI ABBA, Metabase
took 7.29 → 7.24 s and 7.63 → 7.69 s with strict nil. Peak RSS rose by
about 3 MiB in each mode. Only messages and derived IDs changed for 9
and 32 diagnostics respectively. Both data.json reports and all exits
matched.

## Reader child buffers

Against a1702c4, grow the private child buffer from four slots and freeze
it at each delimiter. Across 15,590 Metabase forms, the reader thread
allocated 665 → 619 MiB after warmup (384m, C1, Corretto 26). All 29,494
syntax and reader failure digests matched. In the separate 256m ABBA,
Metabase took 7.74 → 7.74 s and 7.74 → 7.85 s with strict nil. Peak RSS
was 337 → 332 and 335 → 335 MiB. Both data.json modes took about 1.3 s.
All four JSON reports and exit codes matched. Allocation fell without a
consistent change in process RSS.

## Shared document analysis in LSP

Against 35fe3e1, ABBA with Corretto 26, normal tiered compilation,
-Xmx256m, Parallel GC, NewRatio=4 and six active processors. Append a
local binding to each open buffer and rotate document highlights, hover
and inlay hints, repeating the first request in each document. Metabase
used three files in source order, data.json one. All 80 replies,
including initialization and shutdown, matched byte for byte.

Metabase initialization plus 12 requests took 24.07 → 12.81 s. Median
peak RSS was 544 → 452 MiB. Within-document followups took 1.535 →
0.085 s. The first request per file took 4.40 → 4.03, 2.65 → 3.01 and
2.95 → 3.53 s respectively. Collecting all views can cost more for a
single request. For data.json the total was 2.35 → 1.97 s, peak RSS
237 → 216 MiB. The four CLI reports and exits were unchanged.

## Flat pair unions

Against d152c52, avoid building a shape index for a pair of types.
Corretto 26 C1, checking-thread bytes per operation over 100,000 calls
after warmup were 344 → 128 for int plus nil, 464 → 320 for a located
unknown plus int, and 1,104 → 1,088 for a nested union plus string.
28,224 pairs matched general normalization including metadata.

In a 256m cold CLI ABBA, Metabase took 7.80 → 7.57 s and 8.19 → 8.07 s
with strict nil. Peak RSS was 333 → 335 and 334 → 334 MiB. Both data.json
modes took 1.32 s. All JSON reports and exit codes matched.

## Symbol and Var lookups

Against 8838af2, resolve standard library flags by qualified symbol and
avoid allocating lookup paths for lexical bindings and Vars. On Corretto
26 C1, checking-thread allocation for one local lookup fell from 128 to
0 bytes and a missing Var from 544 to 0 bytes (500,000 calls after
warmup). All 1,901 catalogue and negative probes agreed.

Metabase ABBA with the allocation agent estimated 124 MiB less cumulative
heap allocation. In a separate 256m ABBA without the agent, default
elapsed time was 7.50 → 7.44 s and strict nil was 7.68 → 7.60 s. Peak RSS
was slightly higher, 330 → 335 and 333 → 339 MiB. Both data.json runs
stayed within 1% of baseline time. All JSON reports and exits matched.

## Primitive proof experiment

Against f357dd5, tested a separate path for simple primitive targets,
skipping dynamic bindings for trust and failure evidence. All 35,904
comparisons agreed with the general path. Checking-thread allocations
fell from 952 to 96 bytes for unknown to int and 776 to 256 bytes for
int to string. All four CLI reports and exit codes matched.

Whole-process heap allocation on Metabase stayed near 4.46 GB in the
instrumented ABBA. Without the agent at 256m, default elapsed time was
7.43 → 7.38 s and strict nil was 7.56 → 7.55 s. Peak RSS was 334 → 336
and 335 → 334 MiB respectively. The general path remains in use because
the small process-level difference did not justify duplicating proof rules.

## Adoption check on 965 Metabase files

Compared `70fcc5d` with `6a759da` on the same Apple M1 using Corretto 26.
The inputs were [Metabase at 6b828bd](https://github.com/metabase/metabase/tree/6b828bd31bf1cdd9875c367ea7d931a76463bac6/src/metabase)
with the [21 dependency JARs](classpath.txt) and [macro contracts](metabase.edn),
and the source of data.json 2.5.2. This is a smaller checkout than the
1,966-file study above. The classpath covers only part of Metabase.

### Report changes

| Input | Mode | Diagnostics | Errors | TSP210-01 | Unknowns without a location | Exit |
|---|---|---:|---:|---:|---:|---:|
| Metabase | Default | 9,157 → 9,127 | 258 → 262 | 6,242 → 6,205 | 1,176 → 788 | 1 |
| Metabase | Strict nil | 10,019 → 9,988 | 1,107 → 1,111 | 6,247 → 6,210 | 1,186 → 798 | 1 |
| data.json | Default | 48 → 48 | 0 → 0 | 22 → 22 | 0 → 0 | 0 |
| data.json | Strict nil | 89 → 89 | 41 → 41 | 22 → 22 | 0 → 0 | 1 |

All four original reports matched the initial baseline byte for byte.
Both builds agreed on every file, read status, trust counter and exit
code. The default data.json JSON matched exactly. Strict nil added related
locations to 39 diagnostics without changing their IDs or messages.

On Metabase, more precise schema leaves exposed two possibly nil operands
in `xrays/automagic_dashboards/comparison.clj:33`, a number passed where a
nullable integer was expected in `lib/drill_thru/quick_filter.cljc:168`
and a return contract mismatch in `lib/stage.cljc:383`. These are static
contract gaps. Two more skipped calls to `metabase.util.i18n/tru` appear
in both modes. The default run also gained one reflection warning in
`util/retry.clj:97`, where the partial classpath lacks Resilience4j.
Its runtime behavior remains unverified.

The unknown summary counts checks with an unknown type or an identified
origin. Other reasons for TSP210-01 include integer bounds and accumulator
types. In the default run, 5,887 diagnostics entered this summary. Of
those, 5,099 had a location across 3,929 origins. The single parameter
`coll` at `util/performance.cljc:58:4` accounts for 58 checks. To review
the remaining 788, run `check src/metabase --origin unknown` with the same
classpath and configuration.

Some diagnostic IDs changed when synthetic thread variables were replaced
with source expressions. Recheck an accepted revision with the new build
before adopting a new baseline.

### First text report

Ran the actual `bin/typespec check` launcher in ABBA order with and
without `--summary` on the final Metabase build. The first table above
counts diagnostics. This table counts output lines, including notes.

| Mode | Lines | Bytes | Wall s | Peak RSS MiB |
|---|---:|---:|---:|---:|
| Default | 14,591 → 67 | 2,068,959 → 5,682 | 7.159 → 7.112 | 326 → 330 |
| Strict nil | 15,883 → 67 | 2,187,258 → 5,641 | 7.173 → 7.173 | 331 → 327 |

The summary shortens the report. The checker still analyzes all files.
Both modes printed 22 lines with `--summary --errors-only`. The error,
`--origin unknown` and `--origin untyped-parameter` counts matched the
JSON in each mode. A separate project with an accepted baseline and a
new TSP2345 exited 1 even when `--code TSP330-02` matched zero entries.

### Cold checks

Each pair is one ABBA in fresh JVMs with a warm filesystem cache. The
tables give median wall time including JSON output, user CPU time and
process peak RSS. Every run checked the SHA-256 and exit status against
the corresponding build's reviewed report. Incremental caching was off.

Both builds used `-Xmx384m`, `-XX:+UseParallelGC`, `-XX:ActiveProcessorCount=6`
and `-XX:TieredStopAtLevel=1` to isolate the code changes.

| Input | Mode | Wall s | User CPU s | Peak RSS MiB |
|---|---|---:|---:|---:|
| Metabase | Default | 8.375 → 6.825 | 29.48 → 23.60 | 486 → 401 |
| Metabase | Strict nil | 8.742 → 6.892 | 30.12 → 24.08 | 483 → 401 |
| data.json | Default | 1.245 → 1.242 | 1.85 → 1.85 | 202 → 200 |
| data.json | Strict nil | 1.263 → 1.252 | 1.89 → 1.86 | 206 → 200 |

A separate instrumented Metabase ABBA used the same flags plus
`-XX:NewRatio=4`, the [allocation counter](README.md) and GC logging.
Estimated cumulative heap allocation fell from 6.86 to 4.46 GB per
default check. Median total GC pause time fell from 1.244 to 0.704 s.
The four runs each included four full collections. Cumulative bytes count
memory allocated repeatedly over the process lifetime.

The next comparison includes the change in launch settings. The original
build used JVM defaults. The final build used the `bin/typespec check`
settings `-Xmx256m -XX:+UseParallelGC -XX:NewRatio=4 -XX:TieredStopAtLevel=1`.
Both used the host processor count. The driver launches Java directly
so that it can capture the JVM command and measure each process.

| Input | Mode | Wall s | User CPU s | Peak RSS MiB |
|---|---|---:|---:|---:|
| Metabase | Default | 10.387 → 7.395 | 45.66 → 24.86 | 2,247 → 339 |
| Metabase | Strict nil | 10.154 → 7.381 | 45.85 → 25.51 | 2,171 → 343 |
| data.json | Default | 1.835 → 1.308 | 6.04 → 1.93 | 279 → 183 |
| data.json | Strict nil | 1.746 → 1.255 | 5.75 → 1.92 | 269 → 179 |

The 256 MiB limit applies to the Java heap. It excludes native JVM memory.
Direct `java -jar` invocations still use the caller's JVM settings.

### Launch settings on the final build

With `6a759da` on both sides, changing only JVM defaults to the launcher
settings above gave the following results. Each pair required byte-for-byte
JSON equality and identical exit status.

| Input | Mode | Wall s | Peak RSS MiB |
|---|---|---:|---:|
| Metabase | Default | 9.855 → 7.296 | 1,077 → 337 |
| Metabase | Strict nil | 9.630 → 7.351 | 1,215 → 340 |
| data.json | Default | 1.986 → 1.356 | 266 → 185 |
| data.json | Strict nil | 1.821 → 1.275 | 268 → 185 |

A separate ABBA with the same launcher settings reduced just the heap
limit from 256 to 192 MiB. Metabase peak RSS went from 338 to 329 MiB
and wall time from 7.257 to 7.411 s. Strict nil used 338 then 333 MiB
and took 7.260 then 7.568 s. The smaller heap saved little resident
memory and left less headroom. Both nil modes and both data.json runs
kept identical JSON and exit status.


### Editor diagnostics

The [diagnostic pull benchmark](README.md#editor-diagnostics) used a
384 MiB heap, six active processors, Parallel GC and normal tiered
compilation. Metabase used `src/metabase/actions/actions.clj` with the
same partial classpath, without CLI macro contracts. The second input
was `src/clojure/data/json.clj`. Each JVM initialized the server and made
seven requests, including an unsaved edit and revert. The edit column
times the diagnostic request immediately following the change. Repeat
is the median of the four unchanged requests per JVM across two runs.
Total sums initialization and seven request round trips per JVM.

| Input | First s | Repeat s | Edit s | Revert s | Total s | Peak RSS MiB |
|---|---:|---:|---:|---:|---:|---:|
| Metabase | 9.537 → 5.758 | 3.173 → 0.132 | 3.050 → 2.955 | 2.748 → 2.416 | 30.11 → 12.93 | 687 → 531 |
| data.json | 0.469 → 0.497 | 0.144 → 0.017 | 0.159 → 0.227 | 0.135 → 0.186 | 2.56 → 2.24 | 271 → 248 |

The small file took longer on the first request, edit and revert.
On Metabase, fresh edits still took nearly three seconds. The repeated
requests benefit most. Each edit added exactly one probe error. Reverting
restored the original diagnostics and ID. The two builds' diagnostic
replies agreed after excluding related locations and derived result IDs.
The final server advertised five additional capabilities for signature
help, completion, inlay hints, document highlights and selection ranges.

### Warm checks on 60 generated files

Ran `typespec.bench 7 --components 20` from `dev` against each packaged
JAR in ABBA order. The JVM settings matched the editor benchmark. Each
process had five warmup rounds. Values are medians of 14 samples per
build. Allocations cover the benchmark thread alone.

| Scenario | Wall ms | Thread allocations MB |
|---|---:|---:|
| Full check | 68.0 → 63.3 | 66.3 → 47.0 |
| Populate cache | 146.5 → 148.1 | 67.6 → 48.8 |
| Reuse all 60 files | 103.6 → 101.8 | 35.9 → 18.7 |
| Edit provider, recheck two files | 124.8 → 120.4 | 52.5 → 34.8 |
| Saved hover | 35.2 → 34.1 | 28.5 → 26.8 |
| Unsaved hover | 32.1 → 37.0 | 28.4 → 26.8 |

The small generated project took longer to read from the incremental
cache than to check in full. Allocation improvements did not make every
operation faster. In particular, hover on an unsaved buffer regressed
by about 5 ms in this comparison.

A separate three-file CLI check used a named `(comp :table :lhs)` in one
namespace, a consumer in another and an independent file. The initial
incremental run checked all three and the next reused all three. Changing
the projected input from `123` to `"orders"` rechecked two files, reused one
and reported TSP2345. Reverting the edit restored a clean report. Full and
incremental JSON agreed after removing the incremental counters.

### Single document diagnostic pulls

Compared with `4eb097e` using [pulls.py](README.md#editor-diagnostics)
and the same 965-file Metabase source, 21 JARs and data.json 2.5.2.
Corretto 26, Parallel GC, 384 MiB heap, six active processors and normal
tiered compilation. ABBA medians for `src/metabase/actions/actions.clj`
were 6.688 → 3.094 s for the first pull, 3.449 → 1.046 s after inserting
an error and 2.778 → 0.871 s after undo. Unchanged pulls took 140 → 120 ms.
Peak RSS fell from 534 to 418 MiB.

This document comes first in source order. Later files require more body
checks. Workspace pulls still check the whole project. Separate probes
compared ten documents across the source tree, the workspace report and
three unsaved edits. All replies agreed. In data.json the edit took
315 → 259 ms with peak RSS of 260 → 257 MiB. A single file bypasses this
optimization, so that difference is run variation. Both ABBA series
produced identical decoded replies. The four cold CLI JSON reports and
exit statuses were unchanged.

### UTF-8 decoding on repeat editor requests

Compared with `31f9e75` on the same Metabase project, Corretto 26, Parallel
GC, six processors and a 384 MiB heap. In an ABBA run of the first document
followed by 60 diagnostic pulls with unchanged content, GC pauses per
process fell from 63 and 65 to 48 and 49. The median of the two repeat
medians changed from 89 to 87 ms and median peak RSS from 391 to 381 MiB.
All four processes returned the same decoded messages.

The standard seven-pull ABBA on the last file
(`xrays/transforms/specs.clj`) showed 525 → 514 MiB peak RSS and
3.44 → 3.55 s for the edit. The first file showed 411 → 403 MiB and
0.96 → 0.99 s. These runs support lower allocation pressure. Edit latency
still depends on checking prior files. Both documents and data.json
matched across JARs, as did all four CLI reports and exit statuses.

### Canonical path matching for diagnostic pulls

With `4e56b98` as baseline and the same LSP setup, searching in bounded
parallel windows took the first Metabase document from 88 to 75 ms over
60 unchanged pulls (median of ABBA process medians). The standard
seven-pull series showed 131 → 108 ms for repeats and 975 → 959 ms
for the edit. On the last document the search stops in the sequential
tail. Repeats there took 125 → 131 ms and edits 3.25 → 3.22 s. Median
peak RSS changed from 416 to 403 MiB for the first document and 512 to
521 MiB for the last. All decoded replies matched, including data.json.

### Reading the editor classpath during source discovery

Compared with `0a2f947`, the first Metabase document's 60-pull ABBA
repeat median changed from 73 to 62 ms. With the standard seven-pull
driver, repeat medians changed from 109 to 88 ms for the first document,
133 to 118 ms for the last and 20 to 19 ms for data.json. Edit medians
were 988 → 933 ms, 3.17 → 3.13 s and 230 → 222 ms respectively. Peak
RSS was within 7 MiB in each comparison. Decoded messages matched across
JARs in every run. The classpath is read afresh for each request.

### Source digests in editor session keys

Compared with `5fc9a23`, streaming ordered path and SHA pairs into a
digest brought the first Metabase document's 60-pull median from 62
to 56 ms (ABBA). Seven-pull repeats changed from 94 to 76 ms for that
document, 120 to 108 ms for the last and 19 to 17 ms for data.json.
Median peak RSS stayed within 9 MiB. All decoded replies and the four
CLI reports matched. This digest is local to the running editor process.
Persistent incremental keys and baseline hashes are unchanged.

### Undo and redo with a validated document history

Compared with `e4ac37c`, using the same Corretto 26 setup and ABBA order.
All replies from both JARs matched.

| Document | New edit (ms) | Undo (ms) | Peak RSS (MiB) |
| --- | ---: | ---: | ---: |
| Metabase actions/actions.clj | 896 → 1009 | 819 → 84 | 408 → 397 |
| Metabase xrays/transforms/specs.clj | 3279 → 3175 | 2758 → 92 | 519 → 495 |
| data.json | 267 → 228 | 193 → 29 | 244 → 246 |

A separate sequence compared ten documents against workspace diagnostics
and exercised edit, undo, redo and undo on four of them. The final
workspace report matched the original. A previous workspace pull alone
does not populate the document history, so the first undo after switching
files can still need a full check. Both nil modes of each CLI corpus
matched byte for byte, including exit status.

### One pass over key lookup alternatives

Compared with `d4610bc`, 74,896 ordered combinations of one to five
key statuses matched with metadata, including both ordinary and path
lookups. The four JSON reports and exit statuses matched in every run.
The allocation agent estimated 4,484 → 4,437 MB allocated per Metabase
process at 256 MiB with NewRatio 4. This is cumulative allocation.

| Metabase ABBA | Default (s) | Strict nil (s) | Peak RSS default / strict (MiB) |
| --- | ---: | ---: | ---: |
| 256 MiB | 8.56 → 8.29 | 8.56 → 8.58 | 330 → 333 / 332 → 337 |
| 384 MiB | 7.72 → 7.56 | 7.93 → 7.83 | 404 → 404 / 404 → 406 |

The change reduced temporary allocations without a clear peak RSS benefit.

### Editing a trailing expression in a late document

Baseline `f6e6381`. Same seven-pull LSP ABBA and inputs as above. Appending
an invalid call to the last source file, `xrays/transforms/specs.clj`,
changed the median edit from 3.238 s to 0.945 s and peak RSS from 492 to
459 MiB. First pull was 6.284 → 6.239 s, repeat 99 → 99 ms, undo 105 →
113 ms. The first document and data.json skip this path. Their edits
were 985 → 973 ms and 222 → 263 ms respectively.

A second run compared ten documents, workspace diagnostics and 22 unsaved
edits across two documents, including changed definitions, a shadowing
binding and a reader failure. All replies matched and the workspace report
was restored on close. Changes to function bodies still require the full
prefix. All four CLI JSON reports and exit codes were unchanged.

### Editing a function with a fixed primitive contract

ABBA against `8632140`. The last Metabase document was opened with
`(defn typespec-probe-value {:t/sig '[int? :-> int?]} [x] (inc x))`
appended to the unsaved buffer. Replacing `(inc x)` with a call to
`inc` on a string produced the same diagnostic in both JARs and took
3.210 → 1.091 s. First pull was 6.422 → 6.206 s, unchanged pull
97 → 107 ms, undo 109 → 112 ms and peak RSS 499 → 455 MiB.
The standard standalone expression edit in the same document took
945 → 1034 ms. All decoded messages, four CLI reports and exit codes
matched. A changed guard or signature still invalidates earlier checks.

### Reading keyword characters

ABBA against `c30d5c8`, Corretto 26, six processors, Parallel GC, C1.
The reader now appends primitive characters for keywords beginning with
an ASCII letter or underscore and shares an ASCII boundary table with
the symbol reader. With a 256 MiB heap, parsing the 15,590 Metabase forms
on one thread allocated 619–620 → 592–594 MiB per pass after a 60-file
warmup. Digests of 44,314 parsed inputs including metadata and reader
errors matched. All four CLI reports and exit statuses matched.

| Input | 256 MiB elapsed (s) | 256 MiB RSS (MiB) | 384 MiB elapsed (s) | 384 MiB RSS (MiB) |
| --- | --- | --- | --- | --- |
| Metabase | 8.331 → 8.244 | 332 → 329 | 7.548 → 7.321 | 400 → 406 |
| Metabase strict nil | 8.577 → 8.501 | 338 → 334 | 8.044 → 8.028 | 401 → 404 |
| data.json | 1.407 → 1.436 | 176 → 183 | 1.437 → 1.387 | 203 → 198 |
| data.json strict nil | 1.417 → 1.422 | 181 → 180 | 1.418 → 1.387 | 200 → 200 |

The reader allocation saving is repeatable. Whole-process RSS moved in
both directions. The separate 256 MiB allocation probe on Metabase
estimated 4.431 → 4.416 GB across the whole check. The closest pair
differed by less than 1 MB.

### Indexing distinct union shapes

ABBA against `7176f8d`. A transient hash index avoids comparing a new
shape with every existing map key twice. Expanding a final union uses its
alternatives directly. All 60,000 generated unions matched with metadata,
including nested groups, repeated numbers with different JVM boxes,
platform nullability and unknown sources. All CLI reports and exits matched.

For eight distinct keyword literals the checking thread allocated
9,296 → 1,816 bytes per normalization, taking 7.30 → 2.52 µs. At 512
alternatives the cost was 105,704 → 83,120 bytes and 156 → 153 µs.
On Metabase the separate allocation probe found 4.407 → 4.311 GB per
check. With a 256 MiB heap the cold check took 8.232 → 7.877 s and
8.054 → 7.988 s under strict nil. Peak RSS was 334 → 334 MiB and
334 → 335 MiB. With a 384 MiB heap the times were 7.444 → 7.317 s and
7.563 → 7.445 s. Both data.json modes stayed between 1.38 and 1.44 s.

### Compiler threads on a one-shot check

Same `63c70b2` JAR, ABBA with the POSIX check settings on Corretto 26.
The only extra candidate flag was `-XX:CICompilerCount=1`. It limits
JIT compilation work without changing the processor count used for file
analysis. Both reports and exit codes matched in each comparison.

| JVM processors | Input | Wall (s) | Peak RSS (MiB) |
| --- | --- | --- | --- |
| Host | Metabase | 8.817 → 8.547 | 343 → 323 |
| Host | Metabase strict nil | 8.466 → 8.731 | 343 → 325 |
| Host | data.json | 1.400 → 1.397 | 187 → 172 |
| Host | data.json strict nil | 1.423 → 1.439 | 182 → 172 |
| 6 | Metabase | 7.838 → 7.989 | 335 → 322 |
| 6 | Metabase strict nil | 7.873 → 8.122 | 336 → 325 |
| 8 | Metabase | 8.337 → 7.998 | 341 → 324 |
| 8 | Metabase strict nil | 7.922 → 8.139 | 345 → 325 |

The launcher accepts about 3% longer strict nil checks on this Metabase
fixture for lower peak memory. At one or two active processors Corretto
26 already used a single compiler thread. Forcing three GC threads and
two compiler threads increased RSS by about 10 MiB at those processor
counts. The GC thread count stays automatic. Editor and watch sessions
keep their normal tiered compilation settings.

### Signature help following hover

ABBA against `b38b8a1` in fresh LSP processes with Corretto 26, Parallel
GC, six processors and a 384 MiB heap. Open a buffer with an appended
`(inc 7)`, request hover, signature, diagnostics and hover. Replace the
argument with `"oops"`, request diagnostics, hover and signature. Undo,
request hover, diagnostics and hover. All decoded replies matched,
including the added diagnostic, type ranges and overloads. Means of two
runs per JAR, excluding initialization and shutdown.

| Document | Signature after edit, ms | Ten requests, s | Peak RSS, MiB |
| --- | --- | --- | --- |
| Metabase actions/actions.clj | 968 → 56 | 10.230 → 8.328 | 457 → 448 |
| Metabase xrays/transforms/specs.clj | 2,503 → 60 | 21.463 → 16.639 | 605 → 553 |
| data.json | 152 → 20 | 1.821 → 1.546 | 264 → 264 |

This saves a separate check when a signature follows a document view.
The first diagnostic in the last Metabase file took 3.182 s after the
change versus 2.653 s before it, with one fewer warm-up check.

The same ABBA sequence against `13665b5` with reuse of earlier body
checks for document views gave the following means. Decoded results
also matched across 22 edits including definition changes and a reader
failure, with workspace checks before and after the edits.

| Document | Hover after edit, s | Hover after undo, s | Ten requests, s | Peak RSS, MiB |
| --- | --- | --- | --- | --- |
| Metabase xrays/transforms/specs.clj | 2.781 → 1.068 | 2.613 → 1.072 | 16.737 → 13.777 | 554 → 497 |
| Metabase actions/actions.clj | 1.210 → 1.271 | 1.107 → 1.119 | 8.358 → 8.314 | 445 → 437 |
| data.json | 0.200 → 0.202 | 0.198 → 0.191 | 1.582 → 1.486 | 260 → 264 |

Only the first row has enough earlier files to qualify. The initial
hover in that case took 7.086 s versus 6.963 s before the change.

### Streaming diagnostic arrays

ABBA against `26b03fe` with Corretto 26, six processors, Parallel GC,
NewRatio 4, C1 level 1 and one compiler thread. Each of 128 namespaces
contains 256 invalid `(inc "oops")` calls. All completed runs matched
the baseline digest, position, code and order for each of the 32,768
diagnostics. JSON was 6,200,727 bytes and SARIF was 8,724,320 bytes at
this workspace path. Exit 1 alone would miss the old SARIF failure,
which produced zero bytes and a Java heap error on both 64 MiB runs.

| Format | Heap, MiB | Mean elapsed, s | Mean peak RSS, MiB |
| --- | --- | --- | --- |
| SARIF | 256 | 3.836 → 3.628 | 216 → 195 |
| SARIF | 80 | 4.134 → 3.867 | 190 → 172 |
| SARIF | 64 | failed → 4.001 | failed → 171 |
| JSON | 256 | 3.547 → 3.445 | 207 → 195 |
| JSON | 80 | 3.874 → 3.753 | 178 → 170 |
| JSON | 64 | 4.016 → 3.854 | 175 → 168 |

The checker still retains diagnostics and computes global summaries.
The CLI now renders and writes one entry at a time for both formats.
Metabase and data.json retained byte-identical JSON and SARIF with
both nil modes. In the standard six-processor 256 MiB JSON ABBA,
Metabase changed from 7.970 to 7.859 s and 336 to 336 MiB, strict nil
from 8.290 to 8.109 s and 338 to 335 MiB. data.json took 1.404 to
1.405 s and 1.401 to 1.437 s. These smaller reports showed no
consistent peak memory improvement across heap settings.

### Packed single-line positions

ABBA against `c555e5a` on Corretto 26. A live class histogram after
batch parsing 965 files found 482,137 single-line ranges. Their storage
fell from 11,571,288 to 7,714,192 bytes. Measured live heap above the
warmed empty process fell from 47.05 to 43.42 MiB. Wider coordinates
and multiline ranges use the original layouts. All 44,314 digests of
reader trees and reader errors matched. The suite passed 2,411 tests
with 9,094 assertions. A preliminary implementation used variadic
bounds checks that allocated about 150 MB per check. With binary
checks, cumulative allocation was 4.319 → 4.308 GB.

Cold CLI with six processors, Parallel GC, C1 and NewRatio 4 at 256 MiB.
All four JSON outputs and exit codes matched.

| Metabase heap | Default (s) | Strict nil (s) | Peak RSS default / strict (MiB) |
| --- | --- | --- | --- |
| 256 MiB | 7.965 → 7.998 | 8.688 → 8.688 | 336 → 327 / 330 → 329 |
| 384 MiB | 7.809 → 7.416 | 7.647 → 7.536 | 402 → 402 / 405 → 402 |

data.json at 256 MiB initially took 1.479 → 1.593 s. Four additional
ABBAs gave medians of 1.411 → 1.422 s and 181 → 180 MiB, strict nil
1.406 → 1.408 s and 182 → 181 MiB. The repeatable gain is in retained
syntax tree size.

### Single-line coordinates stored inside syntax nodes

ABBA against `cd62be5` on Corretto 26. The 965 Metabase files retained
36.32 MiB above the warmed empty process, down from 43.42 MiB.
Only 7,982 of 482,137 short position maps remained live after parsing.
Reading `:pos` now creates a temporary value for these nodes. One walk
reading row and column for all 538,131 nodes allocated 26.49 → 34.17 MB.
Over the entire check, estimated cumulative allocation at 256 MiB went
from 4.331 to 4.373 GB. All 44,314 parser digests and all four JSON
reports and exit codes matched. The suite passed 2,417 tests with
9,183 assertions.

Cold CLI with six processors, Parallel GC, C1, NewRatio 4 at 192
and 256 MiB. The 384 MiB results use medians over two ABBAs after
a first run of 8.484 s followed by 7.324 s on the candidate.

| Metabase heap | Default (s) | Strict nil (s) | Peak RSS default / strict (MiB) |
| --- | --- | --- | --- |
| 192 MiB | 7.963 → 7.922 | 8.780 → 8.162 | 319 → 314 / 321 → 313 |
| 256 MiB | 7.770 → 7.855 | 7.906 → 7.805 | 326 → 324 / 332 → 323 |
| 384 MiB | 7.433 → 7.413 | 7.470 → 7.541 | 398 → 392 / 399 → 393 |

For data.json with a 256 MiB heap, default took 1.522 → 1.514 s
and strict nil 1.398 → 1.421 s. In separate LSP ABBA sessions with ten
hover, signature and diagnostic requests including an edit and undo,
Metabase first / last file peak RSS was 451 → 434 / 509 → 497 MiB.
Time was 8.30 → 8.37 / 13.47 → 13.46 s. For data.json it was
263 → 268 MiB and 1.60 → 1.56 s. All decoded responses matched.

### Switching key completion positions after hover

Compared with `571e0f7` using real stdio LSP sessions, ABBA on Corretto 26,
Parallel GC, 256 MiB heap, NewRatio 4 and six active processors.
Appended three literal map lookups and an `inc` call to the open buffer.
Each session hovered the number, requested completion in the three lookups,
edited the number and hovered it again, then changed a map and completed
two keys. All decoded replies matched across builds. Totals exclude
initialization and shutdown. RSS covers the process lifetime.

| Project | First hover (s) | First completion (s) | Seven requests (s) | Peak RSS (MiB) |
| --- | --- | --- | --- | --- |
| Metabase, last file | 7.218 → 7.239 | 3.782 → 1.599 | 23.555 → 14.663 | 542 → 452 |
| data.json | 0.584 → 0.551 | 0.257 → 0.292 | 1.882 → 1.869 | 254 → 244 |

The last Metabase completion took 2.669 → 1.008 s. The smaller data.json
project is below the reuse threshold. Its timing differences include
run-to-run variation. CLI JSON and exit statuses matched in both modes.

### Accumulating parsed siblings

Compared with `86a3404`. A private buffer holds converted siblings until
the reader publishes their vector. The SHA-256 digests of printed ASTs
with metadata or reader errors matched on 48,114 inputs, including
conditional splices, discarded nodes and directives. Both CLI JSON and
exit status matched on all four project and mode combinations.

In a standalone ABBA on Corretto 26 with six active processors, Parallel
GC, C1 and a 384 MiB heap, reading 15,590 top-level Metabase forms twice
per process after warming up on 60 files took 1.615 → 1.576 s per pass.
The parsing thread allocated 589.3 → 572.5 MiB per pass. In separate
cold CLI ABBA runs, Metabase with a 256 MiB heap took 7.835 → 7.942 s
(default) and 7.822 → 7.775 s (strict nil). Peak RSS was 319 → 319 MiB
and 326 → 320 MiB. At 384 MiB both modes were within 2 MiB of the
control. There was no consistent improvement in cold wall time or RSS.

### Repeated words and resolved token values

Compared with `fdffb83` using the preceding ABBA setup. Each source read
has 256 slots for tokens before positions are attached. Plain symbols and
keywords can reuse the value the reader parsed. Checksums matched for
50,760 parser inputs, including name collisions, reader suffixes, aliases,
namespace-qualified maps, metadata and reader errors. All CLI JSON and
exit codes matched.

The Metabase parsing thread allocated 572.4 → 541.4 MiB per pass. The
retained heap above an empty reader after GC was 36.43 → 36.35 MiB.
In a separate 256 MiB allocation run the whole process allocated about
4.377 → 4.335 GB cumulatively. None of those values is peak RSS.

| Metabase heap | Default (s) | Strict nil (s) | Peak RSS default / strict (MiB) |
| --- | --- | --- | --- |
| 256 MiB | 7.820 → 7.691 | 7.935 → 8.118 | 324 → 320 / 326 → 319 |
| 384 MiB | 7.376 → 7.355 | 7.483 → 7.535 | 394 → 394 / 394 → 395 |

The 256 MiB data.json runs took 1.403 → 1.406 s and 1.416 → 1.398 s.
The smaller allocation volume did not consistently improve elapsed time.

### Reusing guard proofs during expression edits

Real LSP ABBA against `fd6d055` on Corretto 26, Parallel GC, six
processors and a 384 MiB heap. In the last Metabase file a diagnostic
pull after appending an invalid `inc` took 1.082 → 0.785 s. Session
peak RSS was 449 → 442 MiB. A mixed series of ten requests took
13.857 → 12.497 s with peak RSS 498 → 499 MiB. Hover after the edit
took 1.140 → 0.584 s and after undo 1.071 → 0.566 s. The first file
still took 0.992 → 1.007 s for the edited pull.

Changing the body of a function with a primitive signature still
invalidated guard proofs. Its edited pull took 1.021 → 1.122 s and
0.980 → 1.015 s in a second ABBA. Peak RSS was 441 → 452 and
448 → 451 MiB. The gain was specific to standalone expression edits.
All decoded replies matched, including mixed edits with workspace
pulls. Cold CLI JSON and exit statuses matched on both projects in both modes.

### Guard proofs in early files

With `f99f98d` as the control and the same LSP ABBA setup, checking the
first Metabase file after a trailing expression edit took 1.040 → 0.771 s.
In the ten-request series, hovering after the change took 1.325 → 0.596 s
and after undo 1.174 → 0.558 s. Total time was 8.587 → 6.927 s and
peak RSS 434 → 424 MiB. For the last file total time was 12.414 → 12.543 s
and peak RSS 512 → 507 MiB. The small data.json session took 1.564 → 1.599 s
and 255 → 264 MiB. All responses matched, including document highlights
and workspace diagnostics in the separate mixed edit run. Both CLI reports
and exit codes matched in default and strict nil modes.

### Editing local bindings

With `745d6cf` as the control, the LSP ABBA run used Corretto 26, six
processors, Parallel GC and a 384 MiB heap. Appending
`(let [x "typespec-pull-probe"] (inc x))` changed the diagnostic pull
from 1.004 to 0.640 s in the first Metabase file and from 3.373 to
0.798 s in the last. Editing a similar `let` inside a function with
an explicit integer signature in the last file took 3.389 → 1.046 s.

A ten-request series checking diagnostics, hover and signatures around
edits to the local initializer and undo took 19.373 → 13.051 s in the
last file. Peak RSS was 585 → 501 MiB and the first hover still took
7.342 → 7.182 s. In the first file total time was 8.600 → 7.000 s and
RSS 431 → 433 MiB. The data.json series took 1.516 → 1.500 s.
Decoded responses matched in each run and in a separate sequence
including shadowed names, incomplete inputs and workspace pulls.
Cold CLI JSON and exit codes matched on both projects in both modes.

### Parsing Malli endpoint parameters

On 378 Metabase parameter vectors the direct reader and the existing
Spec grammar returned identical bindings, annotations and positions.
With Corretto 26 at tier 1, eight passes per arm in ABBA order averaged
117 → 3.6 ms per pass, allocating 79.21 → 2.25 MiB on the calling thread.
A separate comparison included 20,000 generated inputs with callback
pairs, invalid tails, destructuring, arbitrary schemas and missing values.

Against `35f11aa` the full default Metabase check allocated an estimated
4.34 → 4.25 GB on the heap. At 256 MiB with Parallel GC, NewRatio 4 and
six processors, ABBA elapsed times were 7.799 → 7.709 s in default mode
and 8.106 → 7.963 s with strict nil. Peak RSS was 321 → 325 MiB and
322 → 326 MiB. At 384 MiB elapsed time changed by less than 1% in both
modes. On data.json a 6% increase in the first default series did not
repeat. Across three 256 MiB ABBA series the medians were 1.418 → 1.417 s
and 1.434 → 1.434 s. All JSON and exit codes matched.

### Single matching signatures

Against `992baed`, the one-candidate call path reduced estimated heap
allocation for the default Metabase check from 4.26 to 4.21 GB. In ABBA
using the launcher JVM settings, default and strict checks took
7.996 → 8.047 s and 8.101 → 8.048 s, with peak RSS around 313 and 314 MiB.
Both data.json modes stayed within 1%. The six-processor, 384 MiB runs
were less stable. Across two series Metabase took 7.536 → 7.424 s and
7.634 → 7.837 s. The allocation agent series itself took 8.324 → 9.111 s.
There was no consistent elapsed-time or RSS benefit. All CLI JSON and
exit codes matched, as did coverage JSON on data.json and the call fixture
in both modes.

### Reducing the young generation for one-shot checks

With `25d92c7` on both sides, compared `-XX:NewRatio=4` to
`-XX:NewRatio=6`. Both used the 256 MiB heap, Parallel GC, tier 1
and one compiler thread. Each row is one cold ABBA per mode using
`bench.py`. JSON and exit status matched in every run.

| JVM and workload | Default s | Strict nil s | Default / strict peak RSS MiB |
|---|---|---|---|
| Corretto 26, Metabase | 8.456 → 8.575 | 8.736 → 8.894 | 313 → 300 / 314 → 302 |
| Corretto 26, Metabase, six processors | 8.391 → 8.617 | 8.392 → 8.193 | 312 → 299 / 314 → 300 |
| Corretto 26, data.json | 1.406 → 1.430 | 1.451 → 1.416 | 173 → 164 / 172 → 164 |
| GraalVM Community JDK 21, Metabase | 9.646 → 9.602 | 9.645 → 9.916 | 326 → 309 / 329 → 311 |
| GraalVM Community JDK 21, data.json | 2.422 → 2.444 | 2.425 → 2.469 | 186 → 172 / 186 → 173 |

The JDK 21 run was an extra comparison. The documented launcher target
remains HotSpot 25 or later. A ratio of 8 lowered peak RSS on Corretto 26
to 293 and 296 MiB on Metabase but increased elapsed time by 6% and 4%.
Serial GC with one compiler thread used 307 and 308 MiB and took
8.451 and 8.402 s versus 8.084 and 8.221 s in the paired controls.
The launcher now uses 6 for `check` only. Editor and long-lived JVMs
retain their previous settings.

### Creating the function plan table on first use of each nil mode

With 12,000 declared functions and one nil mode in use, a Corretto 26
thread allocation counter measured 5.95 → 2.98 MiB for table construction
and 24 requested plans. Requesting all 12,000 plans took 11.98 → 9.01 MiB.
These figures cover just the plan table and its lookups.

In separate ABBA runs against `d50ef99`, using launcher flags for cold
checks, Metabase peak RSS was 299 → 298 MiB by default and 302 → 300 MiB
with strict nil. Elapsed times were 9.62 → 8.81 s and 11.41 → 9.03 s.
data.json took 1.315 → 1.329 s and 1.348 → 1.352 s at 164 MiB. Host load
varied, so the elapsed differences are inconclusive. All report bytes
and exit codes matched. With six processors, 384 MiB and normal tiered
compilation, all nine LSP replies matched for each of three documents.
For the first and last Metabase files, edit latency was 599 → 591 ms
and 670 → 726 ms, with RSS 383 → 392 and 447 → 445 MiB. The measured
allocation savings did not translate to a consistent RSS or speed gain.

### Compiler threads in editor sessions

On Corretto 26, using the same JAR built at `3a3f88b` on both sides,
`pulls.py` compared three compiler threads with two at 384 MiB using
Parallel GC. The project used the Metabase benchmark checkout and classpath
and its own LSP configuration. All nine decoded responses matched in every
run, including an edit with an invalid call to `inc` and its reversal.

| Document | Peak RSS, MiB | Process CPU, s | First pull, s | After edit, s |
| --- | ---: | ---: | ---: | ---: |
| Metabase `xrays/transforms/specs.clj` | 444.6 → 422.4 | 39.44 → 36.02 | 8.331 → 8.418 | 1.381 → 1.209 |
| data.json `clojure/data/json.clj` | 232.0 → 224.8 | 9.08 → 7.21 | 1.085 → 0.829 | 0.545 → 0.303 |

Use the editor command in the [benchmark instructions](README.md#editor-diagnostics)
with the same JAR twice, no processor override and
`--baseline-jvm-arg=-XX:CICompilerCount=3 --candidate-jvm-arg=-XX:CICompilerCount=2 --require-identical`.

A longer trial used the JVM's default compiler count as the control.
It included nine edits, repeated pulls, hover, signature help and two
workspace reports. Limiting compilation to two threads reduced peak RSS
from 543 to 474 MiB on the first Metabase file and from 516 to 483 MiB
on the last. The last file's first pull took 7.77 → 9.71 s in this trial.
Host load varied, so startup costs remain uncertain. Limiting the JVM
to the first compilation tier in a separate six-processor trial increased
median repeat latency on that file from 91 to 264 ms. The launcher keeps
tiered compilation and the 384 MiB heap for `lsp`.

### First reports and editor latency on 965 Metabase files

Compared `4eb097e` with `295013f` on Corretto 26, using Metabase
`6b828bd31bf1cdd9875c367ea7d931a76463bac6` with the partial classpath
and macro configuration in the [benchmark instructions](README.md),
and data.json 2.5.2. The later `4d89a3c` adds an opt-in ignore audit.
Its four default JSON outputs and exit codes matched `295013f` exactly
with the audit off. The tables give medians from four cold JVMs per
case in ABBA order. Each JAR had its own expected report hash and exit
status. The benchmark uses local checkouts without incremental caching.

Both launchers use Parallel GC, a 256 MiB maximum heap and
`-XX:TieredStopAtLevel=1` for `check`. The baseline used
`-XX:NewRatio=4`. The candidate used `-XX:NewRatio=6 -XX:CICompilerCount=1`.
The JVM selected the processor count.

| Input | Mode | Wall time, s | Peak RSS, MiB |
| --- | --- | ---: | ---: |
| Metabase | Default | 9.252 → 9.287 | 345.9 → 298.4 |
| Metabase | Strict nil | 7.722 → 7.366 | 341.4 → 300.4 |
| data.json | Default | 1.317 → 1.346 | 183.1 → 163.6 |
| data.json | Strict nil | 1.306 → 1.322 | 182.8 → 163.9 |

An independent control used identical JVM settings on both sides, with
384 MiB, six processors, Parallel GC, first-tier compilation and the
default compiler count and generation ratio. Metabase time was
6.439 → 6.412 s and 6.398 → 6.386 s. Peak RSS was 403.5 → 395.7 MiB
and 404.2 → 394.4 MiB. The larger memory reduction in the launcher
comparison includes changes to JVM settings. Host load varied between
runs. These measurements give no consistent cold start speedup.

The LSP control used `pulls.py` with six processors, 384 MiB and full
tiered compilation on both sides, using the project's editor settings.
All nine decoded replies matched per document. The edit appends a
standalone invalid `inc` call in memory. Changing a public contract or
an arbitrary body can require more work.

| Document | First pull, s | Edit, s | Undo, ms | Repeat, ms | Peak RSS, MiB |
| --- | ---: | ---: | ---: | ---: | ---: |
| Metabase `actions/actions.clj` | 5.351 → 2.523 | 2.935 → 0.662 | 2615 → 74 | 123 → 81 | 531 → 381 |
| Metabase `xrays/transforms/specs.clj` | 6.092 → 5.480 | 3.194 → 0.663 | 3009 → 77 | 135 → 82 | 540 → 446 |
| data.json `clojure/data/json.clj` | 0.467 → 0.443 | 0.194 → 0.193 | 183 → 23 | 18 → 18 | 256 → 237 |

#### Report changes through `4d89a3c`

| Input | Mode | Errors | Warnings | Unknown diagnostics without a location | Exit |
| --- | --- | ---: | ---: | ---: | ---: |
| Metabase | Default | 262 → 265 | 8865 → 8837 | 788 → 516 | 1 |
| Metabase | Strict nil | 1111 → 1114 | 8877 → 8849 | 798 → 517 | 1 |
| data.json | Default | 0 | 48 | 0 | 0 |
| data.json | Strict nil | 41 | 48 | 0 | 1 |

The data.json reports matched byte for byte. On Metabase, each mode
lost 42 and gained 13 `TSP210-01` entries. Analysis of a forwarding macro
replaced one skipped call with two skipped log calls inside the body.
Three new `TSP2322` diagnostics concern the declared returns at
`lib/expression.cljc:493`, `lib/metric.cljc:109` and `lib/stage.cljc:127`.
They describe contract mismatches. They do not establish runtime failures.
Among matching diagnostic IDs, only `unknown-origin` and `related` changed.
Source coverage, trust counts and exits matched in all four runs.

On this Metabase revision, `--related src/metabase/util/performance.cljc:204:4`
selects 36 callers in 23 files. The same function's arity at `209:4`
accounts for one other diagnostic. Adding `--focus src/metabase/driver`
and `--code TSP210-01` to the first query selects two diagnostics. Each
selection matched the individual locations in the full JSON for both
nil modes. Filters leave exit status and totals unchanged.

An incremental test changed either a function or its caller in a
three-file project. Across 14 cases per nil mode, the check after
each edit and the following repeat agreed with a fresh check on all
report fields except the incremental counters. Each repeat reused
all three files.

#### Final launcher comparison under load

A second ABBA series used `4eb097e` and `4d89a3c` with their respective
launcher options. The host was busy and load changed during the runs.
The median Metabase wall time rose in default mode and fell in strict
mode. The direction of the peak RSS change held across both series.

| Input | Mode | Wall time, s | Peak RSS, MiB |
| --- | --- | ---: | ---: |
| Metabase | Default | 16.479 → 18.789 | 342.9 → 288.8 |
| Metabase | Strict nil | 9.150 → 7.548 | 343.3 → 299.8 |
| data.json | Default | 1.429 → 1.401 | 183.3 → 163.8 |
| data.json | Strict nil | 1.461 → 1.542 | 182.0 → 163.7 |

The final LSP series used six active processors on both sides and
`--candidate-jvm-arg=-XX:CICompilerCount=2 --require-identical`.
All nine replies per document matched. The initial pull for the last
Metabase file regressed by 1.204 s in this series. Repeated requests,
edits and undo were faster on each document.

| Document | First pull, s | Edit, s | Undo, ms | Repeat, ms | Peak RSS, MiB |
| --- | ---: | ---: | ---: | ---: | ---: |
| Metabase `actions/actions.clj` | 8.157 → 3.938 | 4.566 → 1.119 | 3908 → 119 | 153 → 107 | 534 → 366 |
| Metabase `xrays/transforms/specs.clj` | 9.467 → 10.671 | 5.082 → 1.273 | 4072 → 250 | 176 → 117 | 537 → 422 |
| data.json `clojure/data/json.clj` | 0.503 → 0.443 | 0.232 → 0.172 | 216 → 19 | 20 → 16 | 247 → 223 |

With the 128-file fixture of 32,768 invalid calls, both JARs completed
all runs at 64 and 256 MiB using the same settings (six processors,
Parallel GC, NewRatio 6, C1 level 1, one compiler thread). All JSON
and SARIF bytes, source positions, codes and ordering matched. Both
returned 1. At 256 MiB, peak RSS was 192.7 → 185.0 MiB for JSON and
202.8 → 185.4 MiB for SARIF. The old 64 MiB SARIF failure measured
with NewRatio 4 did not recur with NewRatio 6.

### Failed calls with one applicable signature

Compared with `189bed7`, the checker skips overload selection for a failed
call with one candidate. The [call allocation matrix](README.md#argument-checking-allocations)
produced identical output for 12,800 calls. Across three measured rounds,
allocations fell from 59,038,168 to 37,298,792 bytes for the single-signature
subset and from 789,351,192 to 765,030,984 bytes for the full matrix.

Cold runs used Corretto 26, 256 MiB heap, Parallel GC, NewRatio 6, three
active processors, tier 1 and one compiler thread. Time and peak RSS are
medians from ABBA and BAAB. A separate ABBA run used ProcessAllocation to
measure cumulative JVM heap allocations in decimal MB. JSON bytes and
exit codes matched in every run on the 965-file Metabase and data.json
fixtures. The reduction in allocation did not yield a consistent reduction
in cold latency or peak RSS.

| Input | Mode | Wall time, s | Peak RSS, MiB | Allocated, MB |
|---|---|---:|---:|---:|
| Metabase | Default | 7.938 → 8.079 | 290.7 → 293.5 | 4188.8 → 4126.4 |
| Metabase | Strict nil | 7.998 → 8.140 | 298.4 → 291.5 | 4274.5 → 4202.7 |
| data.json | Default | 1.297 → 1.324 | 163.8 → 164.1 | 249.0 → 248.6 |
| data.json | Strict nil | 1.362 → 1.309 | 164.2 → 164.3 | 252.0 → 250.8 |

## Concurrent return inference on short functions

On `f80601c`, the checker waits for an in-flight return computation for
definitions spanning at least 16 lines. A local variant allocated a pending
slot for every definition using the same wait graph and validation. One
ABBA series used JDK 27, a 1 GiB heap, the 1,966-file Metabase fixture
(`41c8541`), `metabase.edn`, default nil checking and extended diagnostics.
The private comparison reported matching diagnostics, file lists and exit
codes in all four runs (557 errors, 20,765 warnings, exit 1).

| Run | Wall (s) | Peak RSS (MiB) | Repeated empty reads | Waits | Worker seconds waiting |
|---|---:|---:|---:|---:|---:|
| Existing | 35.471 | 885.4 | 579 | 240 | 8.064 |
| All sizes | 37.971 | 873.3 | 312 | 480 | 9.686 |
| All sizes | 35.874 | 913.1 | 297 | 443 | 10.384 |
| Existing | 36.865 | 866.0 | 636 | 227 | 9.122 |

Waiting on short functions roughly halved repeated empty reads and doubled
the wait count. The wall time ranges overlapped. The experiment showed no
latency benefit, so the existing threshold remains in place.
