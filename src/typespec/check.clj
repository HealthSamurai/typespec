(ns typespec.check
  "The checker: walks forms, infers types, reports diagnostics."
  (:require [clojure.string :as str]
            [clojure.set :as set]
            [clojure.walk :as walk]
            [typespec.check.diagnostics :as diagnostics]
            [typespec.check.modules :as modules]
            [typespec.check.proofs :as proofs]
            [typespec.check.return-waits :as return-waits]
            [typespec.check.suggestions :as suggestions]
            [typespec.builtins :as builtins]
            [typespec.comparison :as comparison]
            [typespec.baseline :as baseline]
            [typespec.cancellation :as cancellation]
            [typespec.parallel :as parallel]
            [typespec.parse :as parse]
            [typespec.types :as t]
            [typespec.timings :as timings]
            [typespec.length :as length]
            [typespec.regex :as regex]
            [typespec.literals :as literals]
            [typespec.type-operators :as operators]
            [typespec.refinements :as refinements]
            [typespec.effects :as effects]
            [typespec.spec-conform :as conform]
            [typespec.solver :as solver]
            [typespec.env :as env]
            [typespec.destructuring :as destructuring]
            [typespec.contract-sources :as contracts]
            [typespec.externs :as externs]
            [typespec.java :as java]
            [typespec.java-bytecode :as java-bytecode]
            [typespec.core-types :as core]
            [typespec.guards :as guards]
            [typespec.strict-namespaces :as strict-namespaces]
            [typespec.coverage :as coverage]
            [typespec.recursive-types :as recursive]
            [typespec.macro-contracts :as macros])
  (:import [clojure.lang MultiFn Reflector]
           [java.lang.reflect Method Modifier]
           [java.util ArrayDeque IdentityHashMap]
           [java.util.concurrent.atomic AtomicReference LongAdder]
           [java.util.concurrent Callable ConcurrentHashMap ExecutionException ExecutorService Executors Future FutureTask]
           [java.util.regex Pattern]))

(def ^:dynamic *diags* nil)
(def ^:dynamic *types* nil)
(def ^:dynamic ^:private *observed-position* nil)
(def ^:dynamic ^:private *definitions* nil)
(def ^:dynamic ^:private *reference-sites* nil)
(def ^:dynamic ^:private *callables* nil)
(def ^:dynamic ^:private *key-sources* nil)
(def ^:dynamic *var-uses* nil)
(def ^:dynamic *spec-uses* nil)
(def ^:dynamic *ignores* nil)
(def ^:dynamic *trust* nil)
(def ^:dynamic ^:private *case-observations* nil)
(def ^:dynamic *rets* nil)
(def ^:dynamic ^:private *return-events* nil)
(def ^:dynamic ^:private *ordered-reduction* false)
(def ^:dynamic ^:private *nested-definition* nil)
(def ^:dynamic ^:private *return-stats* nil)
(def ^:dynamic ^:private *guard-validation* false)
(def ^:dynamic ^:private *batch-returns* nil)
(def ^:dynamic ^:private *return-waits* nil)
(def ^:dynamic ^:private *parallel-special-dispatch* false)

(def ^:private map-path-budget 256)
(def ^:private empty-map-shape {:t :map :req {} :opt {} :inferred true :complete-keys? true})
(def ^:private unchecked-map-shape
  (assoc empty-map-shape :complete-keys? false :unchecked-extra-keys? true))

;; collections
(declare read-map-of array-component array-read-type fixed-array-component? unsupported-sequence-member
         run-deferred-call callable-data-result boxed-class-problems boxed-java-value-type
         report-store-problem! spread-map-target? apply-map-lookup assoc-call dissoc-call constructed-map
         apply-arity! assoc-vector-value record-write-value apply-result sort-result distinct-result
         distinct-predicate-result dedupe-result checked-concat concatenated-spread apply-map-sequences
         checked-call-target juxt-type spread-juxt-type filter-splitter literal-path-step get-source-kind
         project-map-keys dissoc-map-keys merge-map-shapes subvec-result frequencies-result set-result
         set-union-result last-sequence-result disj-result pop-result distinct-positions fixed-range-shape
         literal-bounded-range-result checked-get checked-nth indirect-constructor indirect-array-call
         checked-count)
;; flow
(declare bind-pattern narrow finite-map-keys java-element-type membership-values)
;; forms
(declare regex-literal-type referenced-var-value naming-call-result)
;; infer
(declare infer-body apply-fn-node why-of var-type infer-fn record! force-callback fn-bodies
         specialize-map-return direct-callback-context specialize-call-return run-composition
         class-symbol-name bind-pairs callback-signature quietly fixed-integer-bounds fixed-literal?
         vector-member?)
;; project
(declare infer dynamic-definition? literal-element-type apply-body-preconditions check-body-preconditions
         check-return!)
;; reduction
(declare append-to-vectors checked-vector-into map-entry-sequence map-into-member conj-input-types
         indirect-sequence-call indirect-function-constructor reduction-result known-transducer-form?
         transducer-construction into-binary-result empty-result atom-operation swap-result
         indirect-reduction reduction-call)

;; The mutually recursive rules share private vars and multimethods.
;; See check/modules.clj for the load order and subject index.
(apply load modules/parts)

(defn- analyze-project!
  [{:keys [env files source-files dependency-paths env-diags guard-result scope effects?
           spec-entry selected-key spec-references?] :as project} opts]
  (let [type-query (::type-query opts)
        guard-trust (count (filter #(= :trusted (:mode %)) (vals (:guards env))))]
    (binding [*diags* (atom (vec (map #(merge {:severity :error} %)
                                      (concat env-diags (:diagnostics guard-result) (:issues scope)))))
              *types* (when (or effects? (not (::diagnostics-only opts))) (atom []))
              *observed-position* (when-not effects? type-query)
              *definitions* (when (and type-query (::capture-definitions opts)) (atom #{}))
              *reference-sites* (when (and type-query (:file type-query) (::capture-references opts) (not spec-references?))
                                  (volatile! {:targets #{} :uses {}}))
              *key-sources* (when (::key-completion type-query) (volatile! #{}))
              *callables* (when (and type-query (::capture-callables opts)) (volatile! {:entries #{}}))
              *var-uses* (when (:track-uses opts) (atom #{}))
              *spec-uses* (when (:track-uses opts) (atom #{}))
              *ignores* (atom [])
              *trust* (atom (cond-> {:cast 0 :any 0 :ignore 0} (pos? guard-trust) (assoc :guard guard-trust)))
              coverage/*state* (when (::coverage opts)
                                 (atom (-> (coverage/inventory source-files env built-in-special?)
                                           (update :gaps into (::coverage-gaps opts)))))
              coverage/*owner* nil
              *rets* (atom {})]
      (when (and *definitions* spec-entry)
        (add-definition! :spec selected-key spec-entry))
      (when timings/*stats*
        (timings/counts! {:forms (reduce + 0 (map #(count (:forms %)) files))
                          :vars (count (:vars env)) :specs (count (:specs env))
                          :guards (count (:guards env))}))
      (timings/timed :multimethods
        (check-multimethod-snapshots! env (cond-> opts
                                            (seq dependency-paths) (assoc ::dependency-paths dependency-paths))))
      (timings/timed :bodies (check-bodies! project opts))
      (cancellation/checkpoint!)
      (project-results project opts))))

(defn- check-files-with-class-resolutions [files opts]
  (cancellation/checkpoint!)
  (let [prefix (::editor-prefix opts)
        opts (dissoc opts ::editor-prefix)
        sources (timings/timed :macro-preparation (prepare-sources files opts))
        declarations (timings/timed :environment (build-declarations (:files sources) opts))
        contracts (timings/timed :macro-contracts (compile-project-contracts sources declarations opts))
        guarded (timings/timed :guards (prepare-guards contracts opts prefix))]
    (analyze-project! (plan-bodies guarded opts) opts)))

(defn check-files
  "Checks parsed files. With ::diagnostics-only, omit expression types and the signature index."
  [files opts]
  (binding [t/*class-resolutions* (atom {})
            *return-stats* (when (or timings/*stats* (Boolean/getBoolean "typespec.profile"))
                             (return-counters))]
    (let [result (check-files-with-class-resolutions files opts)]
      (when *return-stats*
        (let [stats (update-vals (dissoc *return-stats* :empty-entries) #(.sum ^LongAdder %))
              stats (assoc stats :computed (reduce + (map stats timings/return-misses)))]
          (when timings/*stats* (timings/return-stats! stats))
          (when (Boolean/getBoolean "typespec.profile")
            (binding [*out* *err*] (println "Function inference:" stats)))))
      result)))
