(in-ns 'typespec.check)

(defn- built-in-special? [head]
  (not= (get-method special head) (get-method special ::none)))

(defn- prepare-sources [files opts]
  (let [dependency-files (::dependency-files opts)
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
                                                             (when valid-wrappers? wrappers))]
    {:files files :source-files source-files :malli-registries malli-registries
     :valid-selectors? valid-selectors? :valid-wrappers? valid-wrappers?}))

(defn- build-declarations [files opts]
  (env/build files (:extern-contracts opts)
             (cond-> opts
               (or (::capture-references opts) (::highlights (::type-query opts)))
               (assoc ::env/capture-reference-declarations true))))

(defn- expand-source-forms [env files]
  (if-let [index (not-empty (::env/expanded-source-forms env))]
    (mapv (fn [file]
            (if-let [forms (get index (:file file))]
              (assoc file :forms forms)
              file))
          files)
    files))

(defn- compile-project-contracts
  [{:keys [files source-files malli-registries valid-wrappers? valid-selectors?]} [env0 env-diags] opts]
  (let [dependency-paths (into #{} (map :file) (::dependency-files opts))
        dependency-site? (comp dependency-paths :file)
        ;; Dependencies contribute declarations, but their bodies and diagnostics
        ;; are outside this check's scope.
        all-files (expand-source-forms env0 files)
        source-files (expand-source-forms env0 source-files)
        files (if (seq dependency-paths) (filterv (complement dependency-site?) all-files) all-files)
        source-files (if (seq dependency-paths) (filterv (complement dependency-site?) source-files) source-files)
        env-diags (if (seq dependency-paths) (remove dependency-site? env-diags) env-diags)
        _ (cancellation/checkpoint!)
        built-in? #(or (contains? (:import-forwarders env0) %) (built-in-special? %))
        compiled (macros/compile-contracts (get opts :macro-contracts {}) env0 built-in?)
        lint-as (macros/compile-lint-as (:lint-as opts) (::imported-lint-as opts)
                                        env0 (:contracts compiled) built-in?)
        java-returns (when (contains? opts :java-static-returns)
                       (java/compile-static-return-contracts (:java-static-returns opts)))
        env-diags (concat (::reader-diagnostics opts) env-diags (:diagnostics compiled)
                          (::lint-as-diagnostics opts) (:diagnostics lint-as)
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
                         :nss (set (map :ns all-files)))]
    {:files files :source-files source-files :all-files all-files
     :dependency-paths dependency-paths :env guard-env :env-diags env-diags}))

(defn- prepare-guards [{:keys [env files] :as project} opts prefix]
  (let [guard-env (assoc env :normal-guards (compile-normal-guards env))
        effects? (effects/active? files opts)
        cache (when-not effects? (::body-cache opts))
        ;; Planning depends on declarations and strict-nil. A body calculation
        ;; receives the live environment, including the current guard proofs.
        plans (into {} (for [strict-nil [false true]
                             :let [declarations (assoc guard-env :strict-nil strict-nil)]]
                         [strict-nil (function-plans declarations opts)]))
        guard-env (assoc guard-env ::function-type-plans plans)
        prefix (when prefix (assoc prefix :source (editor-guard-input guard-env (:source prefix))))
        guard-result (or (when prefix (previous-guards prefix)) (compile-guards guard-env opts cache))
        prefix (when prefix (body-prefix prefix guard-result))]
    (assoc project :env guard-env :effects? effects? :cache cache
           :guard-result guard-result :prefix prefix)))

(defn- plan-bodies
  [{:keys [all-files files source-files guard-result cache effects? dependency-paths] guard-env :env :as project} opts]
  (let [type-query (::type-query opts)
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
                                             :guard-results (:validation-results guard-result)}))]
    (-> project
        (dissoc :all-files)
        (assoc :env env :scope scope :body-inputs body-inputs :cache-result cache-result
               :selected-key selected-key :spec-entry spec-entry :spec-references? spec-references?
               :highlight-sites highlight-sites))))
