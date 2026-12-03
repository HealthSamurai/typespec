(ns typespec.regression-test
  "Runs the focused regression suites added with the top-ten improvements."
  (:require [clojure.test :as test]))

(def suites
  '[typespec.types-regression-test
    typespec.recursive-types-test
    typespec.incomplete-boundary-test
    typespec.incomplete-overload-test
    typespec.maps-regression-test
    typespec.records-test
    typespec.destructuring-test
    typespec.platform-nullability-test
    typespec.tuples-and-rows-test
    typespec.collection-length-test
    typespec.apply-test
    typespec.spec-args-test
    typespec.spec-predicate-test
    typespec.spec-conform-test
    typespec.project-contracts-test
    typespec.contract-diff-test
    typespec.baseline-test
    typespec.coverage-test
    typespec.strict-namespaces-test
    typespec.protocol-contracts-test
    typespec.multimethod-contracts-test
    typespec.case-narrowing-test
    typespec.control-flow-test
    typespec.checked-guards-test
    typespec.type-operators-test
    typespec.diagnostic-json-test
    typespec.diagnostics-regression-test
    typespec.externs-regression-test
    typespec.solver-test
    typespec.generic-integration-test
    typespec.contextual-callback-test
    typespec.atom-test
    typespec.function-composition-test
    typespec.literal-contract-test
    typespec.generic-extern-test
    typespec.generic-maps-test
    typespec.macro-contracts-test
    typespec.main-test
    typespec.reader-test
    typespec.watch-test
    typespec.review-fixes-test
    typespec.string-contracts-test
    typespec.java-fields-test
    typespec.java-generic-return-test
    typespec.java-overloads-test
    typespec.java-varargs-test
    typespec.declaration-resources-test
    typespec.pg-connection-regression-test
    typespec.pg-json-contract-test
    typespec.pg-precision-test
    typespec.extern-resources-test
    typespec.schema-provider-test
    typespec.pg-boundary-contract-test
    typespec.metadata-autoload-test
    typespec.metadata-determinism-test
    typespec.var-initialization-test
    typespec.context-web-pg-test
    typespec.http-replace-regression-test])

(defn run-suites []
  ;; Missing namespaces are an error, never a silently skipped test group.
  (doseq [suite suites] (require suite))
  (apply test/run-tests suites))

(defn -main [& _]
  (let [{:keys [fail error]} (run-suites)]
    (shutdown-agents)
    (System/exit (if (zero? (+ fail error)) 0 1))))
