# Cold packaged check

The Metabase and data.json measurements are in [RESULTS.md](RESULTS.md).

## Checking the Metabase source tree

For a checkout of Metabase at `41c8541`, run this from the Typespec repository.
Replace the project path with your checkout.

```sh
java -Xmx3g -jar target/typespec.jar check --root /path/to/metabase src \
  --config "$PWD/dev/cold-check/metabase-project.edn" --no-incremental \
  --errors-only --summary --extended-diagnostics
```

The optional [project configuration](metabase-project.edn) checks arguments
to the JVM translation macros `tru` and `trs` and treats their results as
strings. It checks arguments to `logp` and `logf` and their level-specific
wrappers conditionally because logging can be disabled. For `logf` the
template follows the level. A lone literal is logged verbatim. Calls with
a throwable in that slot retain expression checking only. It does not validate
translation placeholders. It also declares
`metabase.util.performance/some` as a selector in Malli class predicates
and treats the two- and three-argument forms of
`metabase.util.malli/with-api-error-message` as preserving the schema in
their first argument. It also uses the Toucan2 JDBC update-count contracts. Verify these assumptions
before using the file with other revisions. The benchmark configuration
in `metabase.edn` stays separate so previous measurements remain comparable.

## Summarizing a saved private report

Run this locally with Python 3.9+ if you already have a `check --json` report.
This mode works without a JDK or access to the original project.

```sh
python3 dev/cold-check/private_check.py --summarize-report report.json > summary.json
```

Review `summary.json` before sharing it. Keep the original report local.
The summary contains source coverage, counts by source kind, severity and
code, and a breakdown of TSP210-01 by known origin categories. Unrecognized
origin labels fall into `unclassified`. The separate `unchecked_by_reason`
counts each reason once per TSP210-01 diagnostic. An issue can have several
reasons. For accumulator warnings, `accumulator_failures` separates an
unknown reducer result from exhaustion of the analysis budget. Older reports
without a recognizable note use `unclassified`.

The `shared_origins` list counts groups of TSP210-01 warnings with the same
known origin category, file, range and symbol. Each group has at least two
warnings. Only category names, group counts, total warnings in those groups
and the largest group size are exported. To inspect a group locally, find
its location in the original report's `unknown-summary.origins` and run
`typespec check --related FILE:LINE:COLUMN` on the same project.

The `shared_dependencies` list groups missing external declarations and
unsupported macros by qualified symbol across at least two distinct origin
locations. A direct external call and a reference to the same external var
count together. Each category gives the number of symbols and warnings, the
most warnings for one symbol and the most locations for one symbol. The two
maxima can refer to different symbols. Names and locations stay local.

For each code and severity,
`shared_notes` counts notes shared by multiple distinct source ranges
and shows the size of the largest group. A diagnostic can belong to more
than one group. The script rebuilds these groups locally from related
locations, including on older reports. Paths, messages, symbols, IDs and
content hashes stay out of the summary. Exit 0 means the conversion succeeded
even if the report contains type errors.

## Comparing saved reports

Run this locally on two full `check --json` reports generated with the
same source revision, root, configuration and filters. No JAR or source
checkout is required for this step.

```sh
python3 dev/cold-check/private_check.py --compare-reports old.json new.json > delta.json
```

The script checks that both runs read the same nonempty file list completely.
It cannot verify identical file contents or checker settings. A moved diagnostic
counts as removed and added. A change to the message, notes, ID or other details
at the same file, range, severity and code counts as `changed`. Counts include
duplicates. Exit 0 means comparison succeeded even when counts differ.
Review `delta.json` before sharing and keep both input files private.

## Profiling a private project

For a single check, use `check src --json --no-incremental --extended-diagnostics`.
Keep stdout local. The timing summary goes to stderr. Review it before sharing
because other components can also write to stderr.

To share a timing summary without the raw logs, use the following commands.

```sh
typespec check src --json --no-incremental --slow-forms 20 > report.json 2> timings.log
python3 /path/to/private_check.py --summarize-timings timings.log > timing-summary.json
```

Keep both `report.json` and `timings.log` local. The second command runs
offline and exports only known numeric metrics. It also works with an
existing JSON `--extended-diagnostics` log. When a slow-form list is present,
`slow-forms.dominant` counts which category took the most time in each
sampled body check. The summary includes the maximum and median duration,
the worker time by category and counts by execution mode. These are
statistics for the selected sample, not totals for the project. No paths,
source coordinates or arbitrary labels from the log are copied.

For a comparison, run `python3 /path/to/private_check.py old.jar src --candidate new.jar`
from the project root on macOS or Linux with Python 3.9+ and a HotSpot JDK.
Set `TYPESPEC_CLASSPATH` to the project classpath if needed. Use `--heap 8g`
(default), `--config` and `--strict-nil` to match the original run.
With no candidate, the B runs use the same JAR with `-XX:-DontCompileHugeMethods`.
Use this mode only to investigate a suspected JIT regression.

`runs[].source_kind_counts` splits errors and warnings by `source` and
`test`. The script counts each diagnostic locally, including test forms
in source files. The `unclassified` bucket covers missing or unknown labels
from older reports.

Add `--extended-diagnostics` when both JARs support it. Each run then includes
`phases` with the check time, total time, end-of-check heap usage and a breakdown
of wall and worker time. `wall_changes` ranks shared phases by absolute
change in median wall time. Positive `delta_ms` means B took longer than A.
When a JAR reports `analysis-ms`, the script includes its selected checker
timings under `runs[].phases.analysis-ms`. Older JARs can omit this field.
The `return-wait` entry measures time spent waiting for another worker's
inferred return type. It duplicates the corresponding worker metric.
Earlier JARs charged this wait to the active check. Compare elapsed time
before attributing a decrease in that check to faster analysis.
If both versions report the same checks, `analysis_changes` ranks their
median worker time changes separately.
When available, `runs[].phases.analysis-counts` gives the invocation count
for each measured check. Compare counts alongside total worker time to see
whether a slowdown coincides with more calls. For each version with counts
in every run, `analysis_changes` includes median calls (`a_calls`, `b_calls`).
For positive counts it also gives the median of each run's mean worker
microseconds per call (`a_us_per_call`, `b_us_per_call`).
When one JAR lacks analysis timings, the other still reports its averages
in `runs[].phases.analysis-us-per-call`. Checks with zero calls are omitted.
For parallel checks, `runs[].phases.parallel-bodies` separates worker time,
the longest batch, waits for ordered results and sequential retries. It
contains aggregate numbers only.
For high return inference time, compare the return cache counters under
`runs[].phases.counts`. The [CLI guide](../../README.md) explains the
`return-miss-*` reasons, repeated empty reads, storage outcomes and the
separate bypass count.
Worker times can overlap. The script exports only known numeric fields from stderr and
fails if the timing summary is missing. Run `python3 dev/cold-check/test_private_check.py`
to test the filtering.

The script runs four JVMs in ABBA order. It compares the file inventory,
diagnostics and exit status locally. Its JSON contains aggregate statistics
and the JAR digests. The `process_changes` section compares elapsed and CPU
seconds and peak RSS in MiB, including JVM startup. It reports the median
and observed range for A and B. The delta is B minus A. Percentages are
relative to A and are null for a zero baseline. With only two runs per
variant, check the ranges and file coverage before drawing conclusions.
A false `matches_first` produces exit 1.
`comparison_to_first` reports whether the file list and exit status match,
plus counts of added, removed and changed diagnostics. A changed diagnostic
keeps its file, range, code and severity. A moved diagnostic counts as one
removal and one addition. When diagnostics differ, `comparison_to_first.by_code`
breaks down the counts by severity and Typespec code. Paths, raw messages
and diagnostic hashes stay local.

A missing JIT event can also mean the workload was too short to trigger compilation.
To inspect the AOT method size, run `java dev/cold-check/MethodSizes.java target/typespec.jar`
from the Typespec checkout with JDK 25+. The size check fails if the
`sub1?` dispatch method is missing or any new AOT `invokeStatic` method exceeds
8,000 bytes. Existing oversized dispatchers are listed in `MethodSizes.java`.
Remove each exception once the method fits. Generated namespace initializers
are reported separately and do not fail the check.

## Comparing packaged builds

Build each revision with `clojure -T:build uber` and save target/typespec.jar
under a separate name. The examples use `target/base.jar` for the original
build and `target/typespec.jar` for the candidate. Use the same clean
Metabase checkout for both builds.
With `--config dev/cold-check/metabase.edn` the driver checks the commit,
source inventory, tracked contents and classpath order. It records the
revision in `inputs.json` under `metabase_revision`. Compare runs within
one fixture.

| Metabase revision | Source files under `src/metabase` |
|---|---:|
| `6b828bd31bf1cdd9875c367ea7d931a76463bac6` | 965 |
| `41c8541962e84ce7e3202d01875c0c56ff8d407f` | 1,966 |

The partial Maven classpath, in classloader order, is listed in
classpath.txt. Populate the local repository from Maven Central and Clojars
with the following command in an empty directory. The original real-project
fixture also supplies the completed library-classpath file.

```sh
clojure -Srepro -P -Sdeps '{:deps
 {cheshire/cheshire {:mvn/version "6.1.0"}
  org.clojure/clojure {:mvn/version "1.12.4"}
  org.clojure/data.json {:mvn/version "2.5.2"}
  org.clojure/tools.cli {:mvn/version "1.4.256"}
  rewrite-clj/rewrite-clj {:mvn/version "1.2.50"}
  ring/ring-core {:mvn/version "1.15.3"}}}'
```

Run the driver from the Typespec checkout.

```sh
awk -v repo="$HOME/.m2/repository/" '{p=p sep repo $0; sep=":"} END {print p}' dev/cold-check/classpath.txt > target/metabase.cp
python3 dev/cold-check/bench.py "$METABASE" src/metabase target/base.jar target/typespec.jar target/default-run \
  --config dev/cold-check/metabase.edn --classpath-file target/metabase.cp --java "$JAVA_HOME/bin/java"
```

Repeat with a fresh output directory and --strict-nil. For data.json,
extract clojure/data/json.clj from org.clojure/data.json 2.5.2 under src in a
separate root and pass that root and src, omitting --config. Each observation
starts a JVM and includes startup and writing stdout. Filesystem caches remain
warm. runs.json records commands, JDK, heap, JAR and report hashes, wall time,
user and system CPU seconds, peak RSS in bytes, and exit status. stdout and
stderr are saved for each run.
inputs.json records the SHA-256 of every input file and classpath entry. Keep
the absolute project root identical across builds because diagnostic IDs can
depend on source paths. The driver requires POSIX wait4 for per-process RSS.

The default comparison requires byte-for-byte reports and matching exit
codes. For a checker change that intentionally changes the report, first
run both JARs outside the benchmark and review the diagnostic delta.
Pass `--expected-reports reviewed.json` with an object containing
`baseline` and `candidate` entries, each with a lowercase `sha256` of the
reviewed stdout and its integer `exit` status. Each ABBA observation must
match the report and exit status for its JAR. The input manifest records
both expectations.

Use the same JAR on both sides to compare heap limits. `--heap` sets a
shared maximum. `--baseline-heap` and `--candidate-heap` override the
maximum for one side. Use `--baseline-heap default` to omit `-Xmx` for
the baseline and let the JVM choose its own heap limit. The same value
works for the shared and candidate options. For example, compare `--baseline-heap 3072m` with
`--candidate-heap 2304m` and review time, peak RSS, reports and exit codes.

For cumulative JVM heap allocation, build the optional counter with JDK
21 or newer and pass its archive as a Java agent to both arms in a separate
series. Each JVM writes its approximate allocated bytes to stderr at exit.
[Thread allocation counter](https://docs.oracle.com/en/java/javase/26/docs/api/jdk.management/com/sun/management/ThreadMXBean.html#getTotalThreadAllocatedBytes())

```sh
alloc_dir=target/allocation-agent
mkdir -p "$alloc_dir"
javac --release 21 -d "$alloc_dir" dev/cold-check/ProcessAllocation.java
printf 'Premain-Class: ProcessAllocation\n' > "$alloc_dir/manifest"
jar cfm "$alloc_dir/allocations.jar" "$alloc_dir/manifest" -C "$alloc_dir" ProcessAllocation.class
```

Pass `--baseline-jvm-arg="-javaagent:$alloc_dir/allocations.jar"` and
`--candidate-jvm-arg="-javaagent:$alloc_dir/allocations.jar"` to the driver.

For phase timings build the optional Java agent against either uberjar. This
also measures direct-linked methods. Run the same Java command shown in
runs.json with -javaagent:target/phases.jar before -cp. Keep these measurements
separate from the uninstrumented timings.

```sh
mkdir -p target/phase-classes
javac --release 11 -cp target/base.jar -d target/phase-classes dev/cold-check/PhaseTimer.java
printf 'Premain-Class: PhaseTimer\n' > target/phase-manifest
jar cfm target/phases.jar target/phase-manifest -C target/phase-classes .
```

Times go to stderr. guard-candidates measures plan construction. guards-inclusive covers compilation,
validation and proof solving. guard-validation-thread-time sums validation
time over workers, including waits. body-thread-time sums elapsed body checks
across workers. Use parallel-body-wall for the elapsed body phase. Serialization
and conversion to the CLI report are separate. publish-inclusive measures
the coordinator's ordered publication calls. publish-await measures waiting
for the next worker result, and publish-replay measures validation of the
return trace. Both are included in publish-inclusive and can overlap worker
activity. Add -Dtypespec.profile=true to
print counts of sequential fallback forms and reused return inferences.
The return memo's `:wait-nanos` counter sums elapsed waits across workers.
Use parallel-body-wall to measure the effect on completion time.

To isolate the Graal compiler in a separate ABBA, use the same candidate JAR
in both positions and the same GraalVM JDK 21 java executable. Append
the following flags to the benchmark command.

```sh
--baseline-jvm-arg=-XX:+UnlockExperimentalVMOptions --baseline-jvm-arg=-XX:-UseJVMCICompiler \
--candidate-jvm-arg=-XX:+UnlockExperimentalVMOptions --candidate-jvm-arg=-XX:+UseJVMCICompiler
```

Corretto 26.0.2.1 also supports a separate HotSpot AOT-cache comparison.
Train the archive with the same absolute JAR and ordered classpath that
the timed runs will use. Keep training outside the measurement series.

```sh
CP=$(cat target/metabase.cp)
METABASE_CONFIG="$(pwd)/dev/cold-check/metabase.edn"
"$JAVA_HOME/bin/java" -Xmx3072m -XX:AOTCacheOutput="$AOT" -cp "$JAR:$CP" \
  typespec.main check --root "$METABASE" src/metabase --json --no-incremental \
  --config "$METABASE_CONFIG" > training.stdout 2> training.stderr
```

Use absolute paths for `JAR` and `AOT`. Run this command from the Typespec
checkout to resolve `METABASE_CONFIG`. The training command exits with the
checker status and prints archive assembly messages after the JSON.
Compare the same JAR on both sides and enable the archive only for the
candidate runs.

```sh
python3 dev/cold-check/bench.py "$METABASE" src/metabase "$JAR" "$JAR" target/aot-run \
  --config dev/cold-check/metabase.edn --classpath-file target/metabase.cp --java "$JAVA_HOME/bin/java" \
  --candidate-jvm-arg="-XX:AOTCache=$AOT" --candidate-jvm-arg=-XX:AOTMode=on
```

Repeat with a new output directory and `--strict-nil`. Each observation
still starts a JVM and performs the full check. Rebuild the archive when
the JAR, classpath, or Java installation changes.

For the six-processor comparison using Parallel GC, add
`-XX:ActiveProcessorCount=6 -XX:+UseParallelGC` to the training JVM.
For an AOT-only comparison, pass both flags to each benchmark side using
`--baseline-jvm-arg` and `--candidate-jvm-arg`. Use the same JAR on both
sides and pass the AOT flags to the candidate. For the 2 GiB series, use
`-Xmx2048m` during training and `--heap 2048m` for the comparison.

For a source comparison with AOT, train an archive for each JAR and give
both sides the same JVM flags apart from the archive paths. Use a separate
startup run with `-Xlog:aot=info` to confirm that the JVM opened the
intended archive.

## Editor diagnostics

On macOS or Linux, run four language servers in ABBA order. Select a
readable Clojure file under the source directory that refers to core
`inc`. The driver opens the file, requests diagnostics seven times and
sends a change and a revert in memory. It checks that the new TSP2345
appears, that reverting restores the initial result and that the four
other pulls return the previous result ID with `unchanged`.

```sh
python3 dev/cold-check/pulls.py "$METABASE" src/metabase \
  src/metabase/actions/actions.clj target/base.jar target/typespec.jar target/pulls \
  --classpath-file target/metabase.cp --java "$JAVA_HOME/bin/java" \
  --jvm-arg=-XX:ActiveProcessorCount=6
```

Choose a new output directory. The default is a 384 MiB heap, Parallel
GC and normal tiered compilation. Set `--heap` or repeat `--jvm-arg` to
change both builds. To isolate a JVM setting, supply the same JAR twice
and add `--candidate-jvm-arg=-XX:CICompilerCount=2 --require-identical`.
Both `--baseline-jvm-arg` and `--candidate-jvm-arg` accept multiple uses.
These options follow shared flags. Each server has a 300 second timeout. Run with the
same project configuration for both builds. The command above uses the
project's own LSP settings, without the CLI benchmark macro contracts.

`runs.json` records each JVM command, JAR digest, peak RSS in bytes,
process CPU seconds (user plus system) and round-trip times in seconds.
The driver requires identical decoded replies
across repeats of each build. Review the numbered JSON files for differences
between builds, including newly advertised editor capabilities. Use
`--require-identical` to fail on any such difference.

### Argument checking allocations

Run the same script against each JAR on the same HotSpot JDK (tested on 26).
The example uses the current JAR. Change the JAR and output file for the
baseline, then compare the two output files with `cmp`.

```sh
java -XX:TieredStopAtLevel=1 -Xmx256m -cp target/typespec.jar clojure.main \
  dev/cold-check/call_allocations.clj >target/candidate-calls.edn
```

Standard output contains the return type and diagnostics for 12,800 calls
covering both nil modes and one, two, four or eight signatures. Standard
error reports three rounds of calling-thread allocation totals in bytes
for the 3,200 single-signature calls and the full matrix. These totals
exclude printing. Use the packaged CLI benchmark above for peak RSS and
cold wall time.
