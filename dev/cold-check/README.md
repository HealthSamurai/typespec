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
warm. runs.json records commands, JDK, heap, jar and report hashes, wall time,
peak RSS in bytes and exit status. stdout and stderr are saved for each run.
inputs.json records the SHA-256 of every input file and classpath entry. Keep
the absolute project root identical across builds because diagnostic IDs can
depend on source paths. The driver requires POSIX wait4 for per-process RSS.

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

To isolate the Graal compiler in a separate ABBA, use the same candidate JAR
in both positions and the same GraalVM JDK 21 java executable. Append
the following flags to the benchmark command.

```sh
--baseline-jvm-arg=-XX:+UnlockExperimentalVMOptions --baseline-jvm-arg=-XX:-UseJVMCICompiler \
--candidate-jvm-arg=-XX:+UnlockExperimentalVMOptions --candidate-jvm-arg=-XX:+UseJVMCICompiler
```
