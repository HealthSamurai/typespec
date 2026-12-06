# Cold packaged check

Build each revision with `clojure -T:build uber` and save target/typespec.jar
under a separate name. Check out Metabase at
41c8541962e84ce7e3202d01875c0c56ff8d407f. Use the same clean checkout for
both builds. The partial Maven classpath, in classloader order, is listed in
classpath.txt. Fetch each artifact from Maven Central into the local repository
or use the existing library-classpath file from the real-project fixture.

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
time over workers, including waits. body-thread-time sums elapsed file
checks across threads, including waits. Use parallel-body-wall for the elapsed
parallel phase. Serialization and conversion to the CLI report are separate.
