# Demo: a small clinic app with 23 planted mistakes

The demo is ordinary Clojure. Its types come from what Clojure code already has:
`s/def` for data, `s/fdef` for function signatures, type hints, `:pre` conditions and Java classes.
Nothing in it was written specially for Typespec, except three `#_(t/...)` comments in `legacy.clj`.

```
cd ..                                   # the repository root
clojure -M:check check --root demo      # 26 errors, 6 warnings
clojure -M:check check --root demo --json
clojure -M:check sig clinic.billing --root demo
clojure -M:check type-at src/clinic/patients.clj:57:9 --root demo
clojure -M:test                         # compares the output with expected.txt
```

The expected diagnostic lines are in [expected.txt](expected.txt).
The full check reads seven files and exits with status 1.

To investigate a single issue, narrow the report to the two nullable
values in `patients.clj`. The first call reads an optional name. The
second passes the result of a lookup straight to `greeting`.

```sh
clojure -M:check check --root demo --focus src/clinic/patients.clj --code TSP2531
clojure -M:check type-at src/clinic/patients.clj:57:9 --root demo
clojure -M:check type-at src/clinic/patients.clj:59:17 --root demo
```

The two type queries show how `greet-or-default` handles a missing patient.
At the binding the type is `(s/nilable :clinic/patient)`. Inside the
truthy branch it is `:clinic/patient`.

To see what the two broad ignores hide, run the following command.

```sh
clojure -M:check check --root demo --focus src/clinic/legacy.clj --summary --audit-ignores
```

The file has no visible diagnostics. Both directives hide warnings about
the untyped `db` parameter. The first also hides the invalid numeric ID.
Change the second directive to `#_(t/ignore TSP2345 "was needed before the fix")`
to see both the unused directive warning and the compatibility warning.

| File | What it shows |
|---|---|
| `specs.clj` | the domain model in plain `clojure.spec` |
| `patients.clj` | signatures from `s/fdef`: key typos, a non-exhaustive `case`, nil, wrong argument order |
| `billing.clj` | map literals, collections, `get-in` paths, types read from `:pre` |
| `export.clj` | type hints as signatures, Java interop, reflection warnings with a ready fix |
| `intake.clj` | Clojure 1.13 destructuring: `:keys!`, required keyword arguments, `:missing` |
| `legacy.clj` | a cast and two broad ignores that hide diagnostics |
| `unresolved.clj` | names that do not exist |

## What the same code does without Typespec

Every namespace except `unresolved.clj` loads without errors on Clojure 1.13.0-alpha11. Each mistake was then run:

| # | Mistake | What happens at run time | Typespec |
|---|---|---|---|
| 1 | typo in a destructured key | returns `"p1 "`, silently | `TSP2339`, with a suggestion |
| 2 | `case` without `"deceased"` | `IllegalArgumentException` for such a patient | `TSP8001` |
| 3 | `upper-case` on an optional name | `NullPointerException` | `TSP2531` |
| 4 | patient not found | passes a nil on, returns `"Hello"` | `TSP2531` |
| 5 | status `"discharged"` | the map now holds an invalid status | `TSP2322` |
| 6 | arguments in the wrong order | returns `"Hello, stranger"`, silently | `TSP2345` ×2 |
| 7 | typo in a literal key, a required key missing | returns an invalid invoice | `TSP2304`, `TSP2741` |
| 8 | summing titles | `ClassCastException` | `TSP2345` |
| 9 | typo in a `get-in` path | returns `nil` | `TSP2339`, with a suggestion |
| 10 | a string for the rate | `AssertionError` from `:pre` | `TSP2345` |
| 11 | returns nil instead of a boolean | returns `nil` | `TSP2322` |
| 12 | swapped arguments of a hinted function | `ClassCastException` | `TSP2345` ×2 |
| 13 | a string for `plusDays` | `ClassCastException` | `TSP2345` |
| 14 | `Map.get` of a missing key | `NullPointerException` | `TSP2531` |
| 15 | a `^String` hint on a number | `ClassCastException` | `TSP2322` |
| 16 | reflective call, the type is known | works, slowly; `(file-size "abc")` returns 3 | `TSP7023` with a fix |
| 17 | reflective call, the type is unknown | works, slowly | `TSP7020` |
| 18 | `^long` on the function name | loads; a caller that does arithmetic on the result does not compile | `TSP7021` |
| 19 | `.getYears` does not exist | `IllegalArgumentException: No matching field found` | `TSP2339`, with a suggestion |
| 20 | `:keys!` under an optional key | `IllegalArgumentException: Missing required key` | `TSP2741` |
| 21 | a required keyword argument is missing | `IllegalArgumentException: Missing required key` | `TSP2741` |
| 22 | `:missing` is bound but not checked | returns `"Welcome,  <a@b.c>"` | `TSP2531` ×2 |
| 23 | a broad ignore left after fixing the ID | hides a warning about `db` | `TSP210-01` in the ignore audit |
| — | `str/uppercase`, `patients/find-patients` | the namespace does not compile | `TSP2305`, with a suggestion |

Eight of the 23 fail silently: the code returns a wrong value and nothing is thrown.

The functions marked `;; OK` in the sources do the same things correctly and produce no diagnostics.
