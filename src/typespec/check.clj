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

(declare infer infer-body bind-pattern apply-fn-node why-of var-type infer-fn narrow record! force-callback fn-bodies
         specialize-map-return dynamic-definition? read-map-of literal-element-type
         finite-map-keys array-component array-read-type fixed-array-component? append-to-vectors checked-vector-into
         unsupported-sequence-member direct-callback-context specialize-call-return run-composition run-deferred-call map-entry-sequence
         apply-body-preconditions check-body-preconditions regex-literal-type class-symbol-name callable-data-result map-into-member
         boxed-class-problems boxed-java-value-type report-store-problem! bind-pairs spread-map-target? apply-map-lookup check-return! conj-input-types
         assoc-call dissoc-call constructed-map apply-arity! assoc-vector-value record-write-value
         apply-result sort-result distinct-result distinct-predicate-result dedupe-result indirect-sequence-call checked-concat concatenated-spread apply-map-sequences checked-call-target juxt-type spread-juxt-type indirect-function-constructor
         reduction-result known-transducer-form? transducer-construction callback-signature referenced-var-value
         java-element-type quietly filter-splitter membership-values literal-path-step get-source-kind
         project-map-keys dissoc-map-keys merge-map-shapes fixed-integer-bounds fixed-literal? subvec-result frequencies-result set-result
         set-union-result last-sequence-result disj-result into-binary-result pop-result distinct-positions
         fixed-range-shape literal-bounded-range-result checked-get checked-nth indirect-constructor indirect-array-call empty-result atom-operation swap-result indirect-reduction reduction-call checked-count naming-call-result vector-member?)

;; The mutually recursive rules share private vars and multimethods.
;; See check/modules.clj for the load order and subject index.
(apply load modules/parts)

(defn- check-files-with-class-resolutions
  [files opts]
  (cancellation/checkpoint!)
  (let [prefix (::editor-prefix opts)
        opts (dissoc opts ::editor-prefix)
        dependency-files (::dependency-files opts)
        dependency-paths (into #{} (map :file) dependency-files)
        dependency-site? (comp dependency-paths :file)
        prepare-start (timings/start)
        source-files (env/expand-wildcard-refers (if (seq dependency-files) (into (vec files) dependency-files) files))
        validations (when (set? (:validated-specs opts)) (:validated-specs opts))
        files (cond->> source-files
                (true? (:brands opts)) (mapv #(assoc % :brands true))
                (seq validations) (mapv #(assoc % :validated-specs validations)))
        wrappers (get opts :malli-schema-wrappers {})
        valid-wrappers? (and (map? wrappers)
                             (every? (fn [[sym arities]]
                                       (and (qualified-symbol? sym) (set? arities)
                                            (seq arities) (every? pos-int? arities)))
                                     wrappers))
        instance-selectors (get opts :malli-instance-selectors #{})
        valid-selectors? (and (set? instance-selectors) (every? qualified-symbol? instance-selectors))
        configured (:macro-contracts opts)
        built-in-special? #(not= (get-method special %) (get-method special ::none))
        lint-declarations (when (or (:lint-as opts) (::imported-lint-as opts))
                            (macros/lint-as-declarations
                             files {:direct (:lint-as opts) :imported (::imported-lint-as opts)
                                    :configured (when (map? configured) configured)
                                    :extern-vars (get-in opts [:extern-contracts :vars])}
                             built-in-special?))
        definition-contracts (if (seq lint-declarations)
                               (merge lint-declarations (when (map? configured) configured))
                               configured)
        {:keys [files malli-registries]} (macros/prepare-files files definition-contracts
                                                             (when valid-selectors? instance-selectors)
                                                             (when valid-wrappers? wrappers))
        _ (timings/elapsed! :macro-preparation prepare-start)
        env-start (timings/start)
        [env0 env-diags] (env/build files (:extern-contracts opts)
                                   (cond-> opts
                                     (or (::capture-references opts) (::highlights (::type-query opts)))
                                     (assoc ::env/capture-reference-declarations true)))
        _ (timings/elapsed! :environment env-start)
        macro-start (timings/start)
        apply-source-expansions (when-let [index (not-empty (::env/expanded-source-forms env0))]
                                  (fn [files]
                                    (mapv (fn [file]
                                            (if-let [forms (get index (:file file))]
                                              (assoc file :forms forms)
                                              file)) files)))
        files (cond-> files apply-source-expansions apply-source-expansions)
        source-files (cond-> source-files apply-source-expansions apply-source-expansions)
        all-files files
        files (if (seq dependency-paths) (filterv (complement dependency-site?) files) files)
        source-files (if (seq dependency-paths) (filterv (complement dependency-site?) source-files) source-files)
        env-diags (if (seq dependency-paths) (remove dependency-site? env-diags) env-diags)
        _ (cancellation/checkpoint!)
        built-in? #(or (contains? (:import-forwarders env0) %) (built-in-special? %))
        compiled (macros/compile-contracts (get opts :macro-contracts {}) env0 built-in?)
        lint-as (macros/compile-lint-as (:lint-as opts) (::imported-lint-as opts)
                                        env0 (:contracts compiled) built-in?)
        java-returns (when (contains? opts :java-static-returns)
                       (java/compile-static-return-contracts (:java-static-returns opts)))
        env-diags (concat (::reader-diagnostics opts) env-diags (:diagnostics compiled) (::lint-as-diagnostics opts) (:diagnostics lint-as)
                          (map (fn [message] {:code "TSP9004" :file "typespec.edn" :pos externs/position
                                              :message message}) (:issues java-returns))
                          (when-not valid-wrappers?
                            [{:code "TSP9004" :file "typespec.edn" :pos externs/position
                              :message ":malli-schema-wrappers must map qualified symbols to nonempty sets of positive arities"}])
                          (when-not valid-selectors?
                            [{:code "TSP9004" :file "typespec.edn" :pos externs/position
                              :message ":malli-instance-selectors must be a set of qualified symbols"}]))
        guard-env (assoc (merge env0 (macros/infer-source-contracts env0))
                         :macro-contracts (merge (:contracts compiled) (:contracts lint-as))
                         :java-static-returns (:contracts java-returns)
                         :malli-registries malli-registries
                         :assert-mode (:assert-mode opts)
                         :strict-nil (boolean (:strict-nil opts))
                         :nss (set (map :ns all-files)))
        _ (timings/elapsed! :macro-contracts macro-start)
        guards-start (timings/start)
        guard-env (assoc guard-env :normal-guards (compile-normal-guards guard-env))
        effects? (effects/active? files opts)
        type-query (::type-query opts)
        body-files (when (and type-query (not effects?)) (::body-files opts))
        cache (when-not effects? (::body-cache opts))
        ;; Planning depends on declarations and strict-nil. A body calculation
        ;; receives the live environment, including the current guard proofs.
        plans (into {} (for [strict-nil [false true]
                             :let [declarations (assoc guard-env :strict-nil strict-nil)]]
                         [strict-nil (function-plans declarations opts)]))
        guard-env (assoc guard-env ::function-type-plans plans)
        prefix (when prefix (assoc prefix :source (editor-guard-input guard-env (:source prefix))))
        guard-result (or (when prefix (previous-guards prefix)) (compile-guards guard-env opts cache))
        prefix (when prefix (body-prefix prefix guard-result))
        _ (timings/elapsed! :guards guards-start)
        private-inputs (timings/timed :private-inputs (private-argument-inputs all-files guard-env))
        relative (::project-relative opts identity)
        test-files (into #{} (keep (fn [{:keys [file ns]}]
                                     (when (test-source? (relative file) ns) file)))
                         (concat files (::reader-diagnostics opts)))
        env (cond-> (assoc guard-env :guards (:guards guard-result) ::test-files test-files)
              (seq dependency-paths) (assoc ::dependency-paths dependency-paths)
              (seq private-inputs) (assoc ::private-argument-inputs private-inputs))
        selected-key (when (and type-query (or (::capture-definitions opts) (::capture-references opts)))
                       (let [{:keys [file row col]} type-query
                             source (some #(when (= file (:file %)) %) source-files)]
                         (keyword-at (:forms source) row col)))
        spec-entry (when selected-key (get-in env [:specs selected-key]))
        spec-references? (and (::capture-references opts) spec-entry)
        highlight-sites (when (and (::highlights type-query) (:file type-query))
                          (volatile! {:targets #{} :uses {}}))
        scope (strict-namespaces/scopes files env)
        ;; Declarations, guards, private call sites and multimethod checks stay
        ;; project-wide. Only prior bodies can contribute inferred returns to
        ;; this file. Strict namespace outcomes also depend on later bodies.
        body-inputs (if (and (::diagnostic-limit opts) (::diagnostics-only opts)
                             (::parallel-bodies opts) (not (or scope cache effects? type-query
                                                              (:track-uses opts) (::coverage opts))))
                      (take (::diagnostic-limit opts) files)
                      files)
        cache-result (when cache (volatile! {:reused 0 :entries (sorted-map)
                                             :guard-results (:validation-results guard-result)}))
        catalog (when cache
                  (baseline/fingerprint
                   [(sort (keys (:specs env)))
                    (mapv (fn [[namespace names]] [namespace (sort names)]) (sort-by key (:ns-defs env)))]))
        scoped-opts (fn [f]
                      (cond-> opts
                        (contains? (:strict-ns scope) (:ns f)) (assoc :strict true ::strict-scope true)
                        (contains? (:transitive-ns scope) (:ns f)) (assoc ::transitive-strict true)))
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
                                 (atom (-> (coverage/inventory source-files env #(not= (get-method special %) (get-method special ::none)))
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
        (check-multimethod-snapshots! env (cond-> opts (seq dependency-paths) (assoc ::dependency-paths dependency-paths))))
      (timings/timed :bodies
        (if (and (::parallel-bodies opts) (>= (count body-inputs) 32)
                 (not (or cache effects? type-query *types* *var-uses* coverage/*state*)))
          (binding [*parallel-special-dispatch* true]
            (if (and prefix (not scope) (= (get-in prefix [:source :file]) (:file (last body-inputs))))
              (let [bodies (vec body-inputs)]
                (check-prefix! (pop bodies) env scoped-opts prefix)
                (check-files-parallel! [(peek bodies)] env scoped-opts))
              (check-files-parallel! body-inputs env scoped-opts)))
          (let [selected (if body-files (filter #(contains? body-files (:file %)) body-inputs) body-inputs)
                remaining (if (and (<= 33 (count body-files)) (:file type-query)
                                   (not (or cache (::capture-references opts) *var-uses* coverage/*state*)))
                            (check-editor-prefix! selected env scoped-opts (:file type-query) (when-not scope prefix))
                            selected)]
            (doseq [f remaining]
              (cancellation/checkpoint!)
              (let [observe? (or effects? (nil? type-query) (= (:file type-query) (:file f)))
                    file-opts (cond-> (scoped-opts f)
                                (not observe?) (dissoc ::capture-refinements))]
                (if-let [dependency-key (get-in cache [:keys (:file f)])]
                  (let [key (cond-> {:dependency-key dependency-key :catalog catalog
                                     :strictness (select-keys file-opts [:strict ::strict-scope ::transitive-strict])}
                              (contains? private-inputs (:file f)) (assoc :private-arguments (get private-inputs (:file f))))]
                    (check-with-cache! f env file-opts key (get-in cache [:previous (:file f)]) cache-result))
                  (cond
                    (and highlight-sites (= (:file type-query) (:file f)))
                    (binding [*reference-sites* highlight-sites] (check-source-file! f env file-opts))
                    observe? (check-source-file! f env file-opts)
                    :else (binding [*types* nil *definitions* nil *callables* nil] (check-source-file! f env file-opts)))))))))
      (cancellation/checkpoint!)
      (let [effect-result (when effects? (timings/timed :effects (effects/check-project env opts @*types*)))
            diagnostics-start (timings/start)
            _ (when effect-result (swap! *diags* into (remove dependency-site?) (:diagnostics effect-result)))
            forbidden (into #{} (map str) (:forbid-ignore opts))
            {:keys [valid invalid] ignore-count :count} (diagnostics/collect-ignores body-inputs forbidden)
            {::keys [escape-sites] :as trust} @*trust*
            sites (when (or scope (::capture-trust-sites opts))
                    (vec (diagnostics/trust-sites env escape-sites valid invalid)))
            {:keys [scopes diagnostics]} (when scope
                                         (strict-namespaces/outcomes scope (concat @*diags* invalid)
                                                                     (into #{} (map :file) sites)))
            ;; Inner ranges win; equal ranges retain source directive order.
            ignores (sort-by (fn [i] [(- (or (:row (:pos i)) 0)) (- (or (:col (:pos i)) 0))
                                     (:end-row (:pos i)) (:end-col (:pos i))]) valid)
            matches (diagnostics/match-ignores (concat @*diags* diagnostics) ignores forbidden)
            used (into #{} (keep second) matches)
            unmatched (keep (fn [[diagnostic directive]] (when-not directive diagnostic)) matches)
            unused (for [i ignores :when (not (used i))]
                     {:code "TSP2578" :severity :warning :file (:file i) :pos (:at i) :message "unused t/ignore: nothing to ignore here"})
            levels (:levels opts)
            report (->> (concat unmatched invalid unused)
                        (map #(if-let [l (get levels (symbol (:code %)))] (assoc % :severity l) %))
                        (remove #(= :off (:severity %))))
            [visible suppressed] (diagnostics/filter-warnings report (:suppress-warnings opts))
            trust (assoc (dissoc trust ::escape-sites)
                         :cast (count (:cast escape-sites))
                         :any (count (:any escape-sites))
                         :ignore ignore-count)
            ds (->> visible
                    (map #(cond-> (assoc % :id (baseline/diagnostic-id %))
                            (contains? test-files (:file %)) (assoc :source-kind :test)))
                    (sort diagnostics/compare-diagnostics))
            _ (timings/elapsed! :diagnostics diagnostics-start)
            callables (when *callables* (editor-callables @*callables*))
            observations (cond
                           (::diagnostics-only opts) []
                           (::hover-file type-query) (filterv #(and (not (::binding %)) (= (:file type-query) (:file %))) @*types*)
                           (::inlay-hints type-query) []
                           type-query (let [{:keys [file row col]} type-query]
                                        (filterv #(and (= file (:file %)) (position-covers? (:pos %) row col)) @*types*))
                           :else @*types*)]
        (cond-> {:diagnostics (vec ds) :types observations :trust trust :env (dissoc env ::function-type-plans)
                 :uses (vec (sort-by (juxt :file (comp :row :pos) (comp :col :pos) :var :kind) (when *var-uses* @*var-uses*)))
                 :spec-uses (vec (sort-by (juxt :file (comp :row :pos) (comp :col :pos) :spec) (when *spec-uses* @*spec-uses*)))
                 :sigs (if (or (::diagnostics-only opts) type-query)
                         {}
                         (into {} (for [sym (keys (:vars env))]
                                    [sym (var-type {:env env :opts opts} sym)])))}
          *definitions* (assoc ::definitions
                               (vec (sort-by (juxt :file (comp :row :pos) (comp :col :pos) (comp str :name))
                                             @*definitions*)))
          (and *types* (::inlay-hints type-query)) (assoc ::bindings (filterv ::binding @*types*))
          highlight-sites (assoc ::highlights
                                 (document-highlight-groups env (some #(when (= (:file type-query) (:file %)) %) source-files)
                                                            (:uses @highlight-sites)))
          spec-references? (assoc ::references (spec-reference-sites source-files selected-key spec-entry
                                                                     (::include-reference-declaration opts)))
          *reference-sites* (assoc ::references (editor-reference-result env type-query @*reference-sites*
                                                                         (::include-reference-declaration opts)))
          *key-sources* (assoc ::key-sources @*key-sources*)
          (and callables (::hover-file type-query)) (assoc ::hover-callables callables)
          (= 1 (count callables)) (assoc ::callable (first callables))
          (pos? suppressed) (assoc :suppressed-warnings suppressed)
          effect-result (assoc :effects (if (seq dependency-paths)
                                           (update (:report effect-result) :functions #(filterv (complement dependency-site?) %))
                                           (:report effect-result)))
          (seq scopes) (assoc :strict-namespaces scopes)
          cache-result (assoc ::body-cache @cache-result)
          coverage/*state* (assoc :coverage
                                  (coverage/report @coverage/*state*
                                                   (cond-> env
                                                     (seq dependency-paths)
                                                     (-> (update :spec-gaps #(remove dependency-site? %))
                                                         (update :protocol-gaps #(remove dependency-site? %))))
                                                   (cond-> {:strict (boolean (:strict opts)) :strict-nil (boolean (:strict-nil opts))
                                                            :strict-namespaces (mapv #(select-keys % [:namespace :mode]) scopes)}
                                                     (#{:enabled :disabled} (:assert-mode opts)) (assoc :assert-mode (:assert-mode opts))
                                                     (destructuring/dialect (:clojure opts)) (assoc :clojure (:clojure opts)))
                                                   trust (map (fn [d] (assoc d :id (baseline/diagnostic-id d)))
                                                              (concat (map first matches) invalid unused))))
          (::capture-trust-sites opts) (assoc ::trust-sites sites)
          (:audit-ignores opts) (assoc :ignore-audit (diagnostics/ignore-audit ignore-count used matches)))))))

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
