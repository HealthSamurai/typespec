# Working on the checker

Start at [`check-files`](../src/typespec/check.clj). It accepts parsed files
and options. [`modules.clj`](../src/typespec/check/modules.clj) lists the
rule files in evaluation order.

## Follow a project check

| Stage | Responsibility |
|---|---|
| [Preparation](../src/typespec/check/project/preparation.clj) | Expand source forms, build declarations, validate guards and select bodies. Dependency files supply declarations even when their bodies are excluded. |
| [Analysis](../src/typespec/check.clj) | Bind the per-check observations and counters. Each invocation starts with its own return cache. |
| [Body checks](../src/typespec/check/project/bodies.clj) | Select parallel or sequential execution, apply namespace strictness and reuse cached results. |
| [File analysis](../src/typespec/check/project/file_analysis.clj) | Walk forms in source order, prepare editor queries and publish worker results. |
| [Results](../src/typespec/check/project/results.clj) | Combine diagnostics, apply ignores and assemble coverage, editor and CLI output. |

## Follow one expression

For `(if (some? x) (inc x) 0)`, follow these calls.

1. [`visit-source-forms!`](../src/typespec/check/project/file_analysis.clj)
   passes a top-level form to the checker.
2. [`infer` and `infer-list`](../src/typespec/check/project/expression_inference.clj)
   dispatch the list to the appropriate rule.
3. [`if-form`](../src/typespec/check/forms/branches.clj) asks
   [`condition-contexts`](../src/typespec/check/flow/conditions.clj)
   for the bindings that hold in each branch. Inspect `(:locals ctx)`
   inside the branch to see the narrowed type of `x`.
4. [`call-fn`](../src/typespec/check/infer/arguments.clj) handles function
   calls. For an incompatible argument, follow
   [`raw-problems*`](../src/typespec/check/diagnosis/assignability.clj)
   to [`report!`](../src/typespec/check/diagnosis/reporting.clj).

## Where to change a rule

| Question | Start here |
|---|---|
| Can a local or a redefined Var invalidate a built-in rule? | [proofs](../src/typespec/check/proofs.clj) |
| What does destructuring bind? | [destructuring](../src/typespec/check/flow/destructuring.clj) |
| Can a lookup return the default? | [get](../src/typespec/check/collections/get.clj) |
| Which JVM overload applies? | [java_overloads](../src/typespec/check/interop/java_overloads.clj) |
| What propagates through a transducer? | [transducers](../src/typespec/check/reduction/transducers.clj) |
| Can the checker reuse a return type? | [return_inference](../src/typespec/check/infer/return_inference.clj) |
| Can two workers wait on each other? | [return_waits](../src/typespec/check/return_waits.clj) |
| How do ignores and severity filters affect the result? | [diagnostics](../src/typespec/check/diagnostics.clj) |

## Adding code

Prefer a separate namespace with explicit dependencies for logic that can
run independently. Add its resource path to `checker-resources` in
[baseline.clj](../src/typespec/baseline.clj) so that changing the logic
invalidates cached diagnostics.

Rules that call each other recursively share the `typespec.check` namespace,
private helpers, dynamic bindings and the `special` multimethod. Their files
start with `(in-ns 'typespec.check)`. Require `typespec.check` from callers.
When adding a rule file, register it once in `modules/parts` before its
first caller. That list also feeds the cache fingerprint. Reload
`typespec.check` after moving definitions, and restart the REPL to clear
removed Vars.

Run `clojure -M:test`. For a behavior-preserving refactor, compare JSON
reports from the same source tree with the same options and
`--no-incremental`. Use `--slow-forms 10` to inspect expensive forms on
stderr separately from the JSON report.
