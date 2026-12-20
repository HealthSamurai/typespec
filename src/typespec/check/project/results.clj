(in-ns 'typespec.check)

(defn- project-diagnostics
  [{:keys [env dependency-paths body-inputs scope]} opts effect-result]
  (let [dependency-site? (comp dependency-paths :file)
        test-files (::test-files env)
        findings (cond-> @*diags*
                   effect-result (into (remove dependency-site?) (:diagnostics effect-result)))
        forbidden (into #{} (map str) (:forbid-ignore opts))
        {:keys [valid invalid] ignore-count :count} (diagnostics/collect-ignores body-inputs forbidden)
        {::keys [escape-sites] :as trust} @*trust*
        sites (when (or scope (::capture-trust-sites opts))
                (vec (diagnostics/trust-sites env escape-sites valid invalid)))
        {:keys [scopes diagnostics]} (when scope
                                     (strict-namespaces/outcomes scope (concat findings invalid)
                                                                 (into #{} (map :file) sites)))
        ;; Inner ranges win; equal ranges retain source directive order.
        ignores (sort-by (fn [i] [(- (or (:row (:pos i)) 0)) (- (or (:col (:pos i)) 0))
                                 (:end-row (:pos i)) (:end-col (:pos i))]) valid)
        matches (diagnostics/match-ignores (concat findings diagnostics) ignores forbidden)
        used (into #{} (keep second) matches)
        unmatched (keep (fn [[diagnostic directive]] (when-not directive diagnostic)) matches)
        unused (for [i ignores :when (not (used i))]
                 {:code "TSP2578" :severity :warning :file (:file i) :pos (:at i)
                  :message "unused t/ignore: nothing to ignore here"})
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
                (sort diagnostics/compare-diagnostics))]
    (cond-> {:diagnostics (vec ds) :trust trust}
      (pos? suppressed) (assoc :suppressed-warnings suppressed)
      (seq scopes) (assoc :strict-namespaces scopes)
      (::capture-trust-sites opts) (assoc ::trust-sites sites)
      (:audit-ignores opts) (assoc :ignore-audit (diagnostics/ignore-audit ignore-count used matches))
      coverage/*state* (assoc ::coverage-diagnostics (concat (map first matches) invalid unused)))))

(defn- project-coverage
  [{:keys [env dependency-paths]} opts {:keys [trust strict-namespaces] :as report}]
  (let [dependency-site? (comp dependency-paths :file)
        env (cond-> env
              (seq dependency-paths)
              (-> (update :spec-gaps #(remove dependency-site? %))
                  (update :protocol-gaps #(remove dependency-site? %))))
        settings (cond-> {:strict (boolean (:strict opts)) :strict-nil (boolean (:strict-nil opts))
                          :strict-namespaces (mapv #(select-keys % [:namespace :mode]) strict-namespaces)}
                   (#{:enabled :disabled} (:assert-mode opts)) (assoc :assert-mode (:assert-mode opts))
                   (destructuring/dialect (:clojure opts)) (assoc :clojure (:clojure opts)))]
    (coverage/report @coverage/*state* env settings trust
                     (map #(assoc % :id (baseline/diagnostic-id %)) (::coverage-diagnostics report)))))

(defn- project-results
  [{:keys [env effects? dependency-paths source-files selected-key spec-entry spec-references?
           highlight-sites cache-result] :as project} opts]
  (let [type-query (::type-query opts)
        dependency-site? (comp dependency-paths :file)
        effect-result (when effects? (timings/timed :effects (effects/check-project env opts @*types*)))
        report (timings/timed :diagnostics (project-diagnostics project opts effect-result))
        callables (when *callables* (editor-callables @*callables*))
        observations (cond
                       (::diagnostics-only opts) []
                       (::hover-file type-query) (filterv #(and (not (::binding %)) (= (:file type-query) (:file %))) @*types*)
                       (::inlay-hints type-query) []
                       type-query (let [{:keys [file row col]} type-query]
                                    (filterv #(and (= file (:file %)) (position-covers? (:pos %) row col)) @*types*))
                       :else @*types*)]
    (cond-> (assoc (dissoc report ::coverage-diagnostics)
                   :types observations :env (dissoc env ::function-type-plans)
                   :uses (vec (sort-by (juxt :file (comp :row :pos) (comp :col :pos) :var :kind) (when *var-uses* @*var-uses*)))
                   :spec-uses (vec (sort-by (juxt :file (comp :row :pos) (comp :col :pos) :spec) (when *spec-uses* @*spec-uses*)))
                   :sigs (if (or (::diagnostics-only opts) type-query)
                           {}
                           (into {} (for [sym (keys (:vars env))]
                                      [sym (var-type {:env env :opts opts} sym)]))))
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
      effect-result (assoc :effects (if (seq dependency-paths)
                                       (update (:report effect-result) :functions #(filterv (complement dependency-site?) %))
                                       (:report effect-result)))
      cache-result (assoc ::body-cache @cache-result)
      coverage/*state* (assoc :coverage (project-coverage project opts report)))))
