# Typespec — a static type checker for Clojure, built for agentic code

> 🇬🇧 English · 🇷🇺 [Русский](README.ru.md)
>
> Try the [CLI](#try-it) or see [the reference](docs/reference.md) for supported forms and configuration.

Typespec checks Clojure code before it runs, the way `tsc` checks TypeScript. It starts from what the code already has: `s/def` for data, `s/fdef` for function signatures, type hints, `:pre` conditions and Java classes. Nothing is added at runtime.

## Why now

Static types never took off in Clojure for one main reason: people did not want to write and maintain annotations. That cost is gone. Most new code is written by LLM agents, and **agents are not lazy**: an agent can annotate a whole codebase and keep the annotations current on every change.

What agents lack is fast feedback. In a dynamic language their typical mistakes stay hidden until the code runs: a misspelled key, a nil nobody expected, arguments in the wrong order, a map of the wrong shape, a library function that does not exist. A type checker reports these in seconds, in a form an agent can act on.

So the deal is:

- **Agents write the types.** Annotation is cheap, so we can ask for a signature on every public function.
- **The type checker judges.** It is the same for every agent and every model, and it cannot be talked into anything.
- **People read less.** Reviewing a signature and a diff of types is faster than reviewing bodies.

Because the annotator is an agent, the design adds guardrails a human-oriented checker would not need:

| Guardrail | What it prevents |
|---|---|
| EDN sidecars hold type declarations alongside the source | changing application forms while adding type information |
| The CI baseline checks for new `any`, `cast`, and `ignore` sites | silencing checks to get a passing run |
| The baseline compares public type contracts | breaking a published type contract while fixing a local error |
| `fix --apply` verifies safe edits against the checked source | applying a stale edit or introducing other diagnostics |
| Types come from schemas first (FHIR Schema, existing specs), guesses last | plausible but invented types |
| One JSON format, stable error ids, errors grouped by root cause | an agent chasing fifty symptoms of one mistake |
| Behavior changes (`:keys!`, new hints) go in a separate PR from annotations | mixed diffs nobody can review |

## What it looks like

```clojure
(ns app.patients
  (:require [clojure.spec.alpha :as s]
            [clojure.string :as str]))

(s/def ::db map?)
(s/def :patient/id     string?)
(s/def :patient/name   string?)
(s/def :patient/status #{"active" "inactive"})
(s/def ::patient (s/keys :req [:patient/id :patient/status] :opt [:patient/name]))

(s/fdef find-patient
  :args (s/cat :db ::db :id :patient/id)
  :ret (s/nilable ::patient))
(defn find-patient [db id]
  (get db id))

(s/fdef greeting
  :args (s/cat :patient ::patient)
  :ret string?)
(defn greeting [{:patient/keys [name status]}]
  (str (case status "active" "Hi, ")
       (str/upper-case name)))

(defn greet-first [db]
  (greeting (find-patient db 42)))
```

Save the example as `src/app/patients.clj` and run the command from its project directory.

```
$ java -jar /path/to/typespec.jar check src
src/app/patients.clj:15:3  TSP210-01  compatibility not checked: t/unknown to (s/nilable ::patient) (unknown)  [warning]
  note  src/app/patients.clj:5:8  spec :app.patients/db checks map? but leaves the value type unknown
src/app/patients.clj:21:8  TSP8001  case is not exhaustive: "inactive" is not handled
src/app/patients.clj:22:24  TSP2531  name may be nil: :patient/name is optional in ::patient
  note  src/app/patients.clj:20:33  bound from [:patient/name]
src/app/patients.clj:25:13  TSP2531  (find-patient db 42) may be nil: find-patient returns (s/nilable ::patient)
src/app/patients.clj:25:27  TSP210-01  compatibility not checked: t/unknown to ::db (map?) (unknown)  [warning]
  note  src/app/patients.clj:24:20  parameter db has no type
src/app/patients.clj:25:30  TSP2345  42 is not assignable to :patient/id (string?)

4 error(s), 2 warning(s). Trust: 0 cast, 0 any, 0 ignore.
Sources complete. Found 1, read 1.
Files read.
  src/app/patients.clj
Unknown types. 2 diagnostic(s), 2 known origin(s), 0 diagnostic(s) with unknown origin.
Known causes of unknown types.
  missing-map-value-type  1 diagnostic(s) from 1 origin(s).
  untyped-parameter  1 diagnostic(s) from 1 origin(s).
```

Typespec reads the signatures from `s/fdef` and infers the return type of `greet-first` from its body. The first note points to `::db`. If the map stores patients by ID, define `(s/def ::db (s/map-of :patient/id ::patient))` after the patient spec. The other source of `t/unknown` is the `db` parameter of `greet-first`, which needs its own signature.

## Try it

Use Java 25 or newer. On macOS or Linux with HotSpot, download both
`typespec` and `typespec.jar` from the [main preview](https://github.com/HealthSamurai/typespec/releases/tag/main-preview)
into the same directory. Verify both SHA-256 checksums against the release notes.

```sh
chmod +x typespec
./typespec check --root path/to/project src --summary
```

The launcher limits the heap to 256 MiB when the first argument is `check`.
For a larger project, try `TYPESPEC_HEAP=512m ./typespec check src`. Other
commands default to 384 MiB and keep tiered compilation for editor sessions.
[Launcher settings](docs/reference.md#8-cli-and-json-for-agents)

On any supported platform you can also run the JAR directly using the JVM defaults.

```sh
java -jar typespec.jar check --root path/to/project src --summary
```

Pass the source directories you want to check. With no paths, Typespec uses
`:paths` from `typespec.edn` or defaults to `src`. The source summary shows how
many `.clj` and `.cljc` files were found and read. It lists up to five files
read and identifies input gaps. Add `--json` for the complete file list.

The summary groups diagnostics by code and shows errors first, with a count
and a source example for each group. When errors span several files,
it lists up to five files with the most errors. It ranks shared notes
separately for errors and warnings, showing up to five of each.
For example, if three calls use
a value that may be `nil`, the shared note can take you to its initializer.
For collection length errors (`TSP330-01`), a note points to the Malli
`:min` or `:max` declaration when its source is unambiguous. This groups
calls that may pass an empty collection to a function requiring `{:min 1}`.
When notes repeat, `--json` includes all groups in `shared-notes`, ranked
by distinct use sites within each severity. Each group includes `code`,
`severity`, `note`, `use-sites` and `diagnostic-ids`. Several diagnostics
on one expression count as a single use site. A diagnostic can appear in
multiple groups if it refers to several shared notes.
On a large project, start
with the error groups alone. If you run the JAR directly, replace `./typespec` with
`java -jar typespec.jar` in the following commands.

```sh
./typespec check --root path/to/project src --summary --errors-only
```

Omit `--summary` to see every location. Use `--errors-only` to list errors or `--code` to
inspect one group. Repeat `--code` for multiple groups. The totals and
exit status always describe the full check.

```sh
./typespec check --root path/to/project src --errors-only
./typespec check --root path/to/project src --code TSP2345
```

To review application and test diagnostics separately, include both directories
in the check and select the group to display. The filter keeps the full check's
totals and exit status.

```sh
./typespec check --root path/to/project src test --source-kind source
./typespec check --root path/to/project src test --source-kind test
```

Test diagnostics carry a `[test]` label. With `--json`, use the `source-kind`
field (`source` or `test`) instead of the text filter. Typespec recognizes
`test/` and `tests/` directories, file names ending in `_test` or `-test`
(also plural), and namespaces ending in `-test`, `.test` or their plurals.
It also checks `clojure.test/deftest`, `deftest-`, `testing`, `is`, `set-test`
and the test body of `with-test` in mixed files.

When test diagnostics are present, `--summary` shows separate error and
warning counts for source code and tests. Text filters narrow this breakdown.
The JSON report always includes `source-kind-counts` with `errors` and
`warnings` for both `source` and `test`. SARIF stores the same counts in
`runs[0].properties.source-kind-counts` and labels each result in
`properties.source-kind`. The exit status still covers the full check.

Typespec checks each row of `clojure.test/are` as a separate assertion.
It points to the failing cell when possible. Errors inside the shared expression
point to the first cell of the failing row and link back to the expression.

Within `is` or `are`, an explicit `thrown?` or `thrown-with-msg?` assertion for
`NullPointerException` allows nil failures in the asserted body. In test code,
a `try` that catches `NullPointerException` also allows them in the protected
body. Broad catches such as `Exception` keep the diagnostics. A wrong argument
type such as `(inc "bad")` is still reported.

For a direct parser call with a literal `nil`, Typespec checks which
exception the assertion expects. On the JVM, `parse-long`, `parse-double`
and `parse-boolean` throw `IllegalArgumentException` for this input.
`parse-uuid` throws `NullPointerException`. With a string literal, these
four parsers return normally, even for malformed input. Typespec reports
`TSP420-05` for assertions such as
`(is (thrown? NumberFormatException (parse-long "oops")))`. The call
returns `nil`, so the assertion should use `(is (nil? (parse-long "oops")))`.
The same diagnostic covers valid literal indices in `subs`, `.substring`,
`.subSequence` and `.charAt`. For example, `(subs "abc" 3)` returns `""`.
Only `(.charAt "abc" 3)` throws at that index. A computed argument may
throw before the call, so Typespec skips this check for such arguments.

For literal lookups, `(nth [] 0)` throws `IndexOutOfBoundsException`,
while `(nth [] 0 nil)`, `(nth nil 0)` and `(get [] 0)` return nil.
Typespec checks the exception class in a direct `thrown?` assertion and
recognizes a matching test-only catch. A rethrow keeps the diagnostic.

A standalone `for` in the protected body evaluates its first collection
expression immediately. Its loop body runs later, when the sequence is read.
For example, `(is (thrown? NullPointerException (for [x [1]] (inc nil))))`
returns a lazy sequence from `for` before the exception can occur. Typespec
reports the invalid argument. Wrapping the `for` in `doall` forces the body
inside the assertion.

For `first`, `second` and `nth` with a literal nonnegative integer index,
Typespec uses the guaranteed length of earlier `lazy-cat` arguments. Once
those arguments supply the requested element, later arguments need not return
sequences. Their expressions are still typechecked.

Typespec also recognizes this test for accidental realization of a lazy tail.

```clojure
(let [seen (atom false)]
  (is (= 1 (find-one (lazy-cat [1] (reset! seen true)))))
  (is (false? @seen)))
```

Here the second assertion signals that the write is intentional. This heuristic
applies to a direct argument of a user function with a nonempty prefix. It
does not prove that the function stops early. Run the test to verify that.

To work on one file or directory, keep the project roots and add
`--focus`. This keeps contracts from other files available and still
fails CI if another file has an error. Use a path from the summary.

```sh
./typespec check --root path/to/project src --focus src/app/patients.clj --errors-only
```

To see every diagnostic that points to a shared note or repeated origin,
copy its location from the summary. This includes callers in other files.

```sh
./typespec check --root path/to/project src --related src/app/patients.clj:12:9
```

Use `--reason accumulator` to find reducers whose accumulator type the
checker could not establish. Repeat `--reason` to match any listed reason.
The complete JSON report lists these labels under `reasons` on each diagnostic.

For `TSP210-01`, use `--origin` to focus on one cause. Try `--origin unknown`
for cases with no reliable source. Add `--summary` to find repeated uses
of the same local value and pass its location to `--related`.

```sh
./typespec check --root path/to/project src --origin missing-extern
```

If the trust counters show any `ignore` directives, review what they hide
with `./typespec check --root path/to/project src --summary --audit-ignores`.
This lists up to five suppressed diagnostics separately, errors first.
Use `--json` in place of `--summary` for all suppressed diagnostics and
the reasons given in the source. The audit leaves the exit status unchanged.

For repeated local checks, try
`./typespec check --root path/to/project src --incremental --summary`.
This writes `.typespec/check-cache.edn` under
the project root. Use `--json` in place of `--summary` to see how many
files were checked and reused. Small projects can be faster with
`--no-incremental`.

For CI, require both a nonempty scan and readable inputs. The JSON report
contains the full source inventory, individual diagnostics, grouped unknown
origins, and a summary of macro calls reported as skipped by `TSP7031`.

```sh
./typespec check --root path/to/project src \
  --require-sources --require-complete-sources --json
```

For an intentionally empty check, use `:paths []` in `typespec.edn` and run
`check` with the default source options. [Check output and exit codes](docs/reference.md#8-cli-and-json-for-agents)

Use `check --extended-diagnostics` to see where the check spends time.
Statistics go to stderr, as a separate JSON object with `--json`. The normal
report on stdout and the exit code stay unchanged. Inspect stderr for unrelated
JVM or library messages before sharing it.

Use `check --slow-forms 10 --no-incremental --json` to locate expensive
top-level forms. This enables extended diagnostics and adds `slow-forms`
to stderr. Choose a limit from 1 to 100. **This option includes file paths**
relative to the project root, or a basename for external files. It omits
source text and function names. Ordinary extended diagnostics omit the list.

Each entry records the starting row and column, elapsed worker time and a
breakdown by check. `other-ms` covers time outside the measured categories.
The list ranks body checks, including work on callees, by elapsed time.
A parallel attempt and its sequential retry can appear separately as
`parallel` and `retry`. A sequential run uses `sequential`. Cached forms
are absent. If the entire report is cached, the list is empty.

`total-ms` excludes JVM startup. The phases in `wall-ms` partition that total.
`check-ms` is the subtotal for guards, private arguments, multimethods,
bodies and effects. `worker-ms` sums overlapping intervals across threads.
`heap-used-mib` measures JVM heap in use at the end of the check.

When Typespec checks bodies in parallel, `parallel-bodies` shows the pool size
(`workers`) and number of batches (`chunks`). `worker-ms` sums the time spent
checking those batches. `longest-chunk-ms` measures the slowest batch.
`await-ms` measures how long the coordinator spent retrieving results in
source order, including time when workers were still checking code.
`retry-ms` covers forms the coordinator had to check again. These times
overlap with `wall-ms.bodies`.

`analysis-ms` shows how much worker time went into selected checks across
all phases. For example, if a callback checks a Java method argument, the
argument check temporarily stops the callback timer. Parallel workers can
accumulate more time than the command takes. These numbers cover only the
listed operations and overlap with `wall-ms` and `worker-ms`.
When a worker waits for another worker to infer a return type, the calling
check's timer pauses. Both `analysis-ms.return-wait` and `worker-ms.return-wait`
show that same interval summed across workers. Count it once. Older builds
included this wait in the active check, so a drop in its time alone does
not demonstrate a speedup.

`analysis-counts` records how often each check ran. Nested calls count as
separate entries. Resuming the caller after a nested check adds no entry.
`analysis-us-per-call` gives the average worker time per invocation in
microseconds, excluding nested checks. It uses unrounded worker totals
and omits checks with zero calls.

| Field | Work measured |
|---|---|
| `assignability` | Checking a value against an expected type |
| `narrowing` | Inferring what a condition proves on each branch |
| `java-overloads` | Checking Java method and constructor candidates |
| `return-inference` | Computing function returns on demand, excluding cache hits |
| `callback-inference` | Inferring callbacks from their calling context |
| `return-check` | Comparing inferred results to declared return contracts |
| `malli-schema` | Reading Malli schema roots, including nested forms, excluding prepared cache hits |

When `return-inference` dominates, inspect `counts`. The five
`return-miss-*` counters add up to `returns-computed`. Each lookup records
the first reason it needed to recompute a return type.

| Suffix | Reason |
|---|---|
| `empty` | No result was available, including the first lookup |
| `mode` | The checking mode changed |
| `display` | Names would be displayed differently in this namespace |
| `guards` | A predicate used by the previous result changed |
| `replay` | Nested return reads or writes no longer match |

`return-bypass` counts computations outside the return cache separately.
`return-empty-repeat` counts the subset of empty reads after the first
empty read of each cache entry. This includes concurrent reads. Subtract
it from `return-miss-empty` to count distinct entries seen empty.

For completed computations, `return-stored`, `return-skip-definition`
and `return-skip-observations` break down the outcomes. The checker skips
storage when a body contains a nested definition or when it records
observations such as diagnostics that a cache hit would omit. A nested
definition takes precedence if both reasons apply.

On Corretto 26, the launcher used about 300 MiB of peak process memory
to check 965 Metabase files in either nil mode. This includes memory outside
the Java heap. Project size, classpath and JVM settings affect the result.
[Measurements and JVM settings](dev/cold-check/RESULTS.md#first-reports-and-editor-latency-on-965-metabase-files)
· [Larger Metabase checkout](dev/cold-check/RESULTS.md#parallel-gc-with-a-2-gib-heap)

Use the origin notes on `TSP210-01` to find where a parameter needs a type,
a dependency needs a declaration, or a skipped macro needs a checker rule.
The summary groups warnings by origin and ranks missing external declarations
and skipped macros that affect multiple locations. Configure external signatures
with `:externs` or `:extern-resources`, and supported macro forms with
`:macro-contracts`. [Configuration](docs/reference.md#7-configuration)

For Java types and declaration resources supplied by a Clojure CLI project's
dependencies, use the launcher from that project with its classpath.

```sh
TYPESPEC_CLASSPATH="$(clojure -Spath)" /path/to/typespec check --summary
```

Run this in the application directory. If its classpath already includes
Typespec, adding the standalone JAR can load duplicate core declarations.
When working in the Typespec checkout, use the local build command below
without `TYPESPEC_CLASSPATH`.

The preview is published after the current `main` build passes. To build the same standalone
JAR locally and try the launcher from this checkout, run the following
commands from the repository root.

```sh
clojure -T:build uber
TYPESPEC_JAR=target/typespec.jar bin/typespec check --root demo --summary
```

The demo contains intentional errors. This check reads seven files and exits
with status 1.
You can also run the commands from source.

The `:check` alias uses direct linking and limits HotSpot compilation to
tier 1 for short-lived CLI runs. For a long-running editor session or a
JVM without that option, use `clojure -M -m typespec.main lsp` or replace
`lsp` with the desired command. The test alias keeps normal Var dispatch.

```
git clone https://github.com/HealthSamurai/typespec && cd typespec
clojure -M:check check --root demo        # a small clinic app with 23 planted mistakes
clojure -M:check check --root demo --json
clojure -M:check sig clinic.billing --root demo
clojure -M:check type-at src/clinic/patients.clj:57:9 --root demo
clojure -M:check coverage --root demo --trust
clojure -M:test                           # compares the output with the expected files
```

Terminal output shortens long optional key lists in `s/keys`. For example,
`… +106` means another 106 keys are available in the full message via
`--json`. Required keys are always shown in full.

The [demo](demo/README.md) lists every mistake, what it does at run time today, and what Typespec says. Eight of the 23 fail silently at run time: the code returns a wrong value and nothing is thrown.

Run `clojure -M:bench` to measure checker changes on a generated 60-file
project. The benchmark reports JSON with timings for a regular check, an
empty incremental cache, a cache hit, and an edit that affects two files.
It also measures editor hover for a saved file and an unsaved buffer.
All timings use one JVM after warmup. When the JVM exposes allocation
counters, the JSON also includes bytes allocated on the benchmark thread.
Run `clojure -M:bench 11 --components 100` for 11 samples on 300 files.
Each increment adds a provider, its caller, and an independent file.

To hide unknown-type warnings during adoption, put this rule in your project's `typespec.edn`.

```clojure
{:suppress-warnings {TSP210-01 #{:unknown}}}
```

`check` keeps errors and warnings with other reasons visible and reports
how many warnings it hid. Use `typespec check --show-suppressed-warnings`
to bypass this filter for one run. [Warning configuration](docs/reference.md#7-configuration)

Use `{:typespec/strict :local}` on an `ns` form for namespace-scoped
checking, or `:transitive` to include static source dependencies. To
adopt Typespec in CI, capture the accepted revision with `typespec baseline`
and set `:baseline "baseline.edn"` in `typespec.edn`. The check reports
known errors and blocks new errors, new trust sites, and contract
regressions. [Configuration](docs/reference.md#7-configuration)

**Where the prototype takes types from**, in this order:

| Source | Example | Written for Typespec? |
|---|---|---|
| `s/def` | `(s/def :patient/status #{"active" "inactive"})` | no |
| `s/fdef` | `(s/fdef greeting :args (s/cat :patient ::patient) :ret string?)` | no |
| type hints | `(defn slug ^String [^String title ^long max] ...)` | no |
| `:pre` conditions | `{:pre [(s/valid? ::invoice invoice) (number? rate)]}` | no |
| Java classes on the classpath | `(.plusDays date "30")` | no |
| destructuring patterns | `[& {:keys! [host port]}]` | no |
| the function body | the return type, when nothing declares it | no |
| `{:t/sig '[...]}` | a shorter way to write a signature, for code without `s/fdef` | yes |

**What works in the prototype** (each item is covered by `clojure -M:test`): structural maps and key lookup with suggestions, literal unions and exhaustive `case`, nil tracking and narrowing (`if`, `when`, `if-let`, `cond`, `and`/`or`, `some?`), `->` and `some->`, `map`/`filter`/`reduce` over typed collections, `assoc`/`update`/`get-in`/`select-keys`/`merge`, Clojure 1.13 `:keys!` and `:missing`, hints as signatures, hint checks, Java method calls with overloads, reflection warnings with a fix, unresolved names, `#_(t/cast)`/`#_(t/ignore)`/`#_(t/any)` with trust counters, JSON output, `sig`, `type-at`, `--strict`, `--strict-nil`.

**Also implemented:** bounded rank-1 generics (`t/all`), contextual callbacks, named refs and structural map constraints; local EDN extern declarations; opt-in binding-body macro contracts without macro expansion. See [solver usage](docs/solver-usage.md) and the verified [context-clj HTTP + PostgreSQL example](examples/context-web-pg/README.md).

For projects using Toucan2's standard JDBC row counts, enable the bundled
declarations in `typespec.edn` with
`{:extern-resources ["typespec/externs/toucan2.edn"]}`. This trusts
`toucan2.core/update!` and `delete!` to return `int?` as in Toucan2 1.0.568.
It leaves `query` unspecified because its result depends on the SQL statement.
Omit these declarations if your project overrides the update-count reducer.

Two optional declaration sets cover JSON and character readers.
Add either resource or both to the existing `:extern-resources` vector.

```clojure
{:extern-resources ["typespec/externs/cheshire.edn"
                    "typespec/externs/tools-reader.edn"]}
```

Cheshire's `generate-string` and `encode` return a string on success and
accept an optional options map or nil. Serialization can still fail.
For `parse-string`, `parse-string-strict`, `decode` and `decode-strict`, the
checker accepts one to three arguments starting with a string or nil.
The decoded value has type `t/unknown` until its shape is established.
The `tools.reader` functions `read-char` and `peek-char` return a character
or nil at end of stream. The declarations assume a valid reader.

**Type declarations** use the same EDN format as the built-in signatures under `resources/typespec/types/`. Use `:externs ["types/vendor.edn"]` for local files and `:extern-resources ["vendor/types.edn"]` for resources on the checker's classpath. [Declaration files and distribution](docs/type-declarations.md)

**Regression checks.** `clojure -M:test` runs the checker suites, golden files, CLI checks, and the positive and negative static checks for [context-web-pg](examples/context-web-pg/README.md). With `JAVA_HOME` set to a JDK 25 or newer, run the acceptance checks on pinned upstream sources:

```sh
sh examples/context-pg-check/acceptance.sh
sh examples/context-http-check/run.sh --accept
```

These check all nine production source files in `pg` and all eight in `http`. The `pg` check preserves two known error locations, and the `http` check compares exact diagnostics with a reviewed snapshot. [pg results](docs/context-pg-check.md) · [http results](docs/context-http-check.md)

The Ring Core audit checks all 28 Clojure sources in the pinned release with the standard `check` command. [Ring Core results and reproduction](docs/ring-core-check.md)

**Project workflows.** `check --incremental` reuses checked results. `watch`
checks after changes, `fix` previews edits and applies safe fixes, `serve`
accepts editor requests, and `lsp` starts the language server. The checker
checks protocols, multimethods, and interface implementations in `reify` and
`proxy` against available contracts. [CLI and editor setup](docs/reference.md#8-cli-and-json-for-agents)

**Current scope.** Generic inference covers documented rank-1 patterns.
Undescribed project macros can leave gaps. Configured macro contracts are
trusted assumptions. Java signatures come from reflection. The checker
also reads bytecode for specific proofs such as returning the receiver.
[Macro coverage](docs/reference.md#macros) · [JVM contracts](docs/reference.md#43-java-types-from-bytecode)

**First run on real code.** Three modules of an internal library (5,800 lines, almost no specs) check in 1–4 seconds each, JVM start included. The result is 1 error and 39 warnings. The error is real: a `BufferedReader` is passed to a parameter hinted `^InputStream`, a `ClassCastException` at run time. The warnings are reflective calls and undescribed project macros. Code without specs gives the checker little to work with, so little is reported; getting to zero false errors took about ten fixes to the checker.

## More examples

Every `today` line was run on Clojure 1.13.0-alpha11. The examples describe diagnostics for the illustrated source. The CLI may use different wording.

### Type hints are types

Hints you already have work as a signature, and the checker tells you when a hint is wrong or in the wrong place.

```clojure
(defn slug ^String [^String title ^long max]          ; the hints are the signature
  (subs (.toLowerCase title) 0 (min max (.length title))))

(slug 42 "hello")
;;    ^^ TSP2345: 42 is not assignable to String
;;       ^^^^^^^ TSP2345: "hello" is not assignable to long
;; today: ClassCastException at run time

(defn ^long total [xs] (reduce + xs))
;;    ^^^^^ TSP7021: a hint on the name is not a return type; write (defn total ^long [xs] ...)
;; today: every caller fails to compile: "Unable to resolve classname: clojure.core$long@…"

(defn first-len
  {:t/sig '[(s/coll-of int?) :-> int?]}
  [ids]
  (let [^String s (first ids)]
;;      ^^^^^^^ TSP2322: hint String contradicts the type: int?
    (.length s)))
;; today: ClassCastException: Long cannot be cast to String
```

### Java interop

Java types are read from bytecode, so interop is checked without any declarations. Because the checker knows types the compiler does not see, it can also insert the hints that remove reflection.

```clojure
(defn size
  {:t/sig '[java.io.File :-> long]}
  [f]
  (.length f))
;; TSP7023: reflective call, but f is known to be java.io.File
;;          fix (safe): (.length ^java.io.File f)
;; today: a reflection warning and a slow call; (size "abc") quietly returns 3

(defn request-id-length ^long [^java.util.Map headers]
  (.length ^String (.get headers "x-request-id")))
;; TSP2531: (.get headers "x-request-id") may be nil: java.util.Map.get may return null
;; today: NullPointerException when the header is absent

(def by-pair
  (reify java.util.Comparator
    (compare [_ a b] (str a b))))
;;                   ^^^^^^^^^ TSP2322: returns string?, but the signature says number? (java.util.Comparator.compare)
;; today: compiles; ClassCastException on the first comparison
```

### Destructuring

Destructuring is checked against the declared type, so a typo in a key is an error and not a silent nil.

```clojure
(defn display-name
  {:t/sig '[::patient :-> string?]}
  [{:patient/keys [id nmae]}]
;;                    ^^^^ TSP2339: :patient/nmae is not a key of ::patient. Did you mean :patient/name?
  (str id " " nmae))
;; today: returns "p1 " and nobody notices

(s/def :job/retries (s/nilable int?))

(defn next-try
  {:t/sig '[(s/keys :opt [:job/retries]) :-> int?]}
  [{:job/keys [retries] :or {retries 0}}]
  (inc retries))
;;     ^^^^^^^ TSP2531: retries may be nil: :job/retries is (s/nilable int?), and :or applies only when the key is absent
;; today: (next-try {:job/retries nil}) throws NullPointerException
```

### Clojure 1.13: `:keys!`, required keyword arguments, `:missing`

The new directives throw at run time when a key is missing. Typespec reports the same thing at the call site, before anything runs.

```clojure
(s/def :address/city string?)
(s/def :contact/address (s/keys :req [:address/city]))
(s/def ::contact (s/keys :req [:contact/id] :opt [:contact/address]))

(defn city
  {:t/sig '[::contact :-> string?]}
  [{{:address/keys! [city]} :contact/address}]
;;                          ^^^^^^^^^^^^^^^^ TSP2741: :keys! below requires :contact/address, but it is optional in ::contact
  city)
;; today: (city {:contact/id "c1"}) throws "Missing required key: :address/city"

(defn- connect [& {:keys! [host port]}] ...)

(connect :host "localhost")
;; TSP2741: required key :port is missing
;; today: IllegalArgumentException: Missing required key: :port

(defn- register [{:user/keys! [email name] :missing m}]
  (if m
    {:error m}                    ; here email and name may be nil
    (send-welcome email name)))   ; here both are narrowed back to non-nil
```

### Maps and narrowing

```clojure
(assoc patient :patient/status "archived")
;;                             ^^^^^^^^^^ TSP2322: "archived" is not assignable to :patient/status (#{"active" "inactive"})
;; today: the map now holds a status that no code expects

(get-in bundle [:bundle/entry 0 :entry/resourse])
;;                              ^^^^^^^^^^^^^^^ TSP2339: no such key. Did you mean :entry/resource?
;; today: nil

(defn label
  {:t/sig '[(s/nilable ::patient) :-> string?]}
  [p]
  (if p (:patient/id p) "unknown"))     ; ok: p is narrowed to ::patient inside the branch
```

### What an agent gets

Diagnostics as JSON, with a fix the agent can apply without thinking, and commands to ask about types instead of guessing. This is real output for the demo.

```json
{"id": "a34443c4", "code": "TSP7023", "severity": "warning", "file": "src/clinic/export.clj",
 "range": {"start": [39, 3], "end": [39, 17]},
 "message": "reflective call, but file is known to be java.io.File",
 "fixes": [{"title": "Add hint ^java.io.File", "risk": "safe",
            "edits": [{"range": {"start": [39, 12], "end": [39, 12]}, "text": "^java.io.File "}]}]}
```

```
$ clojure -M:check type-at src/clinic/patients.clj:57:9 --root demo
(s/nilable :clinic/patient)

$ clojure -M:check sig clinic.billing --root demo
line-total     [:clinic/line :-> number?]   ; from s/fdef
total          [:clinic/invoice :-> number?]   ; from s/fdef
new-invoice    [:invoice/id :clinic/patient :-> :clinic/invoice]   ; from s/fdef
with-tax       [:clinic/invoice number? :-> number?]   ; from the body
...
```


## Typespec and TypeScript

`+` Typespec is ahead by design, `=` the same idea, `−` TypeScript is ahead. The Typespec column describes the design; the prototype covers part of it (see [Try it](#try-it)).

| | TypeScript | Typespec | |
|---|---|---|:-:|
| Where types are written | syntax of the language, erased by the compiler | quoted data in metadata, `s/def`, EDN; nothing to erase | = |
| Shape of an object | `interface`, `type` | `s/keys` | = |
| Type of a field | declared per interface | declared per key, once for the whole project | + |
| Structural typing, open objects | yes | yes | = |
| Extra-key check on literals | yes | yes | = |
| Exact (closed) objects | no | `t/exact` | + |
| Unions and literal types | `"a" \| "b"` | `#{"a" "b"}`, `s/or` | = |
| Intersections | `A & B` | `s/merge`, `t/and` | = |
| Null safety | `strictNullChecks` | `s/nilable`; rules for nil-punning | = |
| Narrowing | `typeof`, `in`, `instanceof`, type predicates | `if`/`when`/`cond`/`case`, `some?`, `instance?`, `contains?`, checked guards | = |
| Exhaustiveness | the `never` idiom | built in: `case`, `cond`, closed multimethods | + |
| Generics with bounds | `<T extends X>` | `(t/all [(a :< X)] ...)` | = |
| Utility types | `Pick`, `Omit`, `Partial`, `keyof`, `T[K]` | `t/pick`, `t/omit`, `t/partial`, `t/keys-of`, `t/get` | = |
| Conditional, mapped, template literal types | yes | no | − |
| `unknown` vs `any` | yes | `t/unknown` vs `any?` with a reason | = |
| `as const` | yes | `#_(t/const)` | = |
| Escape hatches | `as`, `@ts-ignore`, `@ts-expect-error` | `#_(t/cast)`, `#_(t/ignore "reason")`, counted by the trust budget | + |
| Overloads | yes | several signatures in one `t/sig` | = |
| Inference | local, contextual for callbacks | local; contextual for `map`/`filter`/`reduce`; partial for `comp`, `partial`, transducers | − |
| Modules | file; `isolatedDeclarations` | namespace; public signatures required in strict mode | = |
| Types for libraries | `.d.ts`, DefinitelyTyped | EDN externs, `typespec.exports/` in jars; no ecosystem yet | − |
| Platform types | `lib.d.ts`, maintained separately from the runtime | Java types read from bytecode | + |
| Nominal types | no (brands by convention) | records and Java classes; `t/brand` (optional) | + |
| Runtime validation | a separate tool (zod, io-ts) | the same `s/def` validates at run time | + |
| Mutation and variance | `readonly`, known unsound spots | persistent data is immutable. Typed atoms and volatiles are invariant | + |
| Macros | none in the language | built-in rules, `:lint-as`, and `:macro-contracts` | − |
| Dynamic code | `eval` is rare | REPL redefinition, `binding`, `resolve` are common; typed as `t/unknown` | − |
| Data DSLs | typed builders and JSX are common | honeysql, hiccup, Integrant configs are typed as plain data, not by meaning | − |
| Keys built at run time | template literal types | `t/unknown` or `s/map-of` | − |
| Editor | tsserver | built-in LSP with inlay hints, hover, signature help, map key completion, navigation, references, diagnostics, and quick fixes | − |
| Incremental checking | `--incremental`, project references | cached diagnostic checks with dependency-based invalidation | = |
| Gradual adoption | `allowJs`, strictness flags | `:strict`, baseline file | = |
| Support for agents | text diagnostics, language server | JSON with stable ids and root causes, verified fixes, `sig`/`type-at`, trust budget | + |
| Maturity | 12+ years, huge ecosystem | a design and a prototype | − |

The `−` rows are the honest limits. Some are permanent: the checker sees files and not the running REPL image, macros must be described, and data DSLs get their meaning only when interpreted. Others are a matter of work: distribution of externs with libraries, the editor, inference for `comp` and transducers.

## Design decisions

Each decision has a default. Where a real project may need something else, there is an option.

**1. No runtime.** Typespec adds no checks, no wrappers and no dependency. Signatures are quoted data in var metadata; escape hatches are `#_` comments that Clojure discards.
*Option:* put type declarations in a `.types.edn` file next to the namespace's source file. [Namespace sidecars](docs/reference.md#22-namespace-sidecars-for-type-only-declarations)

**2. One type language, and it is data.** A subset of spec forms plus a few `t/` forms. The same notation is used in `s/def`, signatures, externs, error messages and JSON, so whatever the checker prints can be pasted back into code. Anything outside the subset is an error, never a silent `any?`.

**3. Key = type.** A qualified key such as `:patient/id` means the same thing everywhere. This is the core idea of spec, and it is why renaming and typo detection work across a whole project.
*Option:* declare a key in `s/def` for runtime validation or in a `.types.edn` sidecar for checking.

**4. Signatures at boundaries, inference within.** Declare public contracts with `s/fdef`, type hints, `{:t/sig '[...]}`, or a namespace sidecar. Typespec checks bodies against those contracts and can infer an undeclared return from a known function body. That return can inform checks at its callers. Strict namespaces require declared public contracts.
*Option:* use a baseline to account for existing errors while catching new ones. [Strictness and baselines](docs/reference.md#7-configuration)

**5. Read source, do not load it.** Declarations come from the text of files. Checking a namespace does not run its top-level code, so there are no side effects and no stale registry.

**6. Macro checks use rules and contracts.** Core macros have built-in rules. For project macros, use `:lint-as` to reuse a rule or `:macro-contracts` to describe supported forms. A macro with no supported rule reports `TSP7031` and returns `t/unknown`. [Macro checking](docs/reference.md#macros)

**7. Type hints are types.** `^String`, `^long` and `^[String]` are read as types; a fully hinted function needs no other signature. The checker reports hints that are wrong, missing or misplaced, and can insert proven hints that remove reflection. Hints are compiler input, so Typespec inserts them only through an explicit `fix`.

**8. Java types come from bytecode.** Classes, subtyping, overloads, generics and nullability annotations are read from the classpath. No declarations are needed for Java.
A hinted value or a Java result is a *platform type*, as in Kotlin: nil is not checked, but the place is counted.
*Option:* `:strict-nil true` turns platform types into `T | nil`.

**9. Maps are structural and open.** A map type lists the keys it needs and accepts extra ones. Reading an undeclared key is an error. Literals are checked for extra keys against the declared type. `t/exact` closes a map.

**10. Destructuring is checked, not trusted.** With a declared type, destructuring is checked against it. Clojure 1.13 `:keys!` and friends are understood, but they are code that changes behavior, so Typespec never adds or removes them.

**11. A namespace is a module.** A namespace is checked against the *signatures* of its dependencies, not their bodies. This gives caching, parallel checking and a fast editor loop.

**12. Libraries get externs.** Types are inert EDN declaration files. Local files already work; built-in declarations are classpath resources. User-library JAR declarations and separately packaged declarations (similar to `.d.ts` / `@types`) are the next distribution step, not automatic discovery already available. See [the decision and current status](docs/type-declarations.md).

**13. Honest gaps.** Everything unproven is visible and counted: `t/unknown`, `any?` with a reason, casts, externs, platform types. The trust budget keeps that number from growing.

**14. TypeScript first.** Where TypeScript has an answer, we take it: structural types, narrowing, literal unions, `unknown` vs `any`, `isolatedDeclarations`, error codes. A few ideas from OCaml and F# (type providers, brands, row polymorphism) are optional extensions, each behind a flag.

## Next to existing tools

| Tool | What it is | Why it is not enough here |
|---|---|---|
| clojure.spec, malli | runtime validation and generation | checks happen when code runs |
| clj-kondo | fast static linter that reads source | types are shallow: arity and basic type mismatches |
| [crabjure](https://github.com/ribelo/crabjure) | a clj-kondo-style linter in Rust, a proof of concept, about 20× faster than clj-kondo by its own benchmarks | a linter; its type checker is a gated experiment with types written in comments (`@param`, `@return`) |
| Typed Clojure | a real static type system (a port of Typed Racket) | loads the code it checks, has its own type syntax, one maintainer |

Typespec takes the reading model from clj-kondo, the type system core from Typed Clojure, the type notation from spec, and the product decisions from TypeScript.

## Documents

- [Checker internals](docs/checker.md) — trace an expression and locate the rule to change.

- [Feature cards](features/README.md) — accepted Flow-inspired proposals, examples, implementation status and open questions.

- [docs/reference.md](docs/reference.md) — type language, sources of types, type system rules, hints and Java, externs, escape hatches, configuration, CLI and JSON, optional extensions, error codes.
- [demo/README.md](demo/README.md) — the demo project: 23 mistakes, what they do at run time, what Typespec reports.
- [PLAN.md](PLAN.md) — architecture, implementation choices, what already exists, milestones, open questions.
