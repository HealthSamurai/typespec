# Cold packaged check

The Metabase and data.json measurements are in [RESULTS.md](RESULTS.md).

Build each revision with `clojure -T:build uber` and save target/typespec.jar
under a separate name. Check out Metabase at
41c8541962e84ce7e3202d01875c0c56ff8d407f. Use the same clean checkout for
both builds. The partial Maven classpath, in classloader order, is listed in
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
awk -v repo="$HOME/.m2/repository/" '{p=p sep repo $0; sep=":"} END {print p}' dev/cold-check/classpath.txt > /tmp/metabase.cp
python3 dev/cold-check/bench.py "$METABASE" src/metabase /tmp/base.jar /tmp/candidate.jar /tmp/default-run \
  --config dev/cold-check/metabase.edn --classpath-file /tmp/metabase.cp --java "$JAVA_HOME/bin/java"
```

Repeat with a fresh output directory and --strict-nil. For the smaller fixture,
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
alloc_dir=$(mktemp -d)
javac --release 21 -d "$alloc_dir" dev/cold-check/ProcessAllocation.java
printf 'Premain-Class: ProcessAllocation\n' > "$alloc_dir/manifest"
jar cfm "$alloc_dir/allocations.jar" "$alloc_dir/manifest" -C "$alloc_dir" ProcessAllocation.class
```

Pass `--baseline-jvm-arg="-javaagent:$alloc_dir/allocations.jar"` and
`--candidate-jvm-arg="-javaagent:$alloc_dir/allocations.jar"` to the driver.

For phase timings build the optional Java agent against either uberjar. This
also measures direct-linked methods. Run the same Java command shown in
runs.json with -javaagent:/tmp/phases.jar before -cp. Keep these measurements
separate from the uninstrumented timings.

```sh
mkdir -p /tmp/phase-classes
javac --release 11 -cp /tmp/base.jar -d /tmp/phase-classes dev/cold-check/PhaseTimer.java
printf 'Premain-Class: PhaseTimer\n' > /tmp/phase-manifest
jar cfm /tmp/phases.jar /tmp/phase-manifest -C /tmp/phase-classes .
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
CP=$(cat /tmp/metabase.cp)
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
python3 dev/cold-check/bench.py "$METABASE" src/metabase "$JAR" "$JAR" /tmp/aot-run \
  --config dev/cold-check/metabase.edn --classpath-file /tmp/metabase.cp --java "$JAVA_HOME/bin/java" \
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
