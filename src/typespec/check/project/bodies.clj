(in-ns 'typespec.check)

(defn- check-planned-file!
  [{:keys [env cache cache-result effects? highlight-sites]} opts f catalog file-opts]
  (cancellation/checkpoint!)
  (let [type-query (::type-query opts)
        private-inputs (::private-argument-inputs env)
        observe? (or effects? (nil? type-query) (= (:file type-query) (:file f)))
        file-opts (cond-> file-opts (not observe?) (dissoc ::capture-refinements))]
    (if-let [dependency-key (get-in cache [:keys (:file f)])]
      (let [key (cond-> {:dependency-key dependency-key :catalog catalog
                         :strictness (select-keys file-opts [:strict ::strict-scope ::transitive-strict])}
                  (contains? private-inputs (:file f)) (assoc :private-arguments (get private-inputs (:file f))))]
        (check-with-cache! f env file-opts key (get-in cache [:previous (:file f)]) cache-result))
      (cond
        (and highlight-sites (= (:file type-query) (:file f)))
        (binding [*reference-sites* highlight-sites] (check-source-file! f env file-opts))
        observe? (check-source-file! f env file-opts)
        :else (binding [*types* nil *definitions* nil *callables* nil]
                (check-source-file! f env file-opts))))))

(defn- check-bodies!
  [{:keys [env body-inputs scope prefix effects? cache] :as project} opts]
  (let [type-query (::type-query opts)
        body-files (when (and type-query (not effects?)) (::body-files opts))
        catalog (when cache
                  (baseline/fingerprint
                   [(sort (keys (:specs env)))
                    (mapv (fn [[namespace names]] [namespace (sort names)]) (sort-by key (:ns-defs env)))]))
        scoped-opts (fn [f]
                      (cond-> opts
                        (contains? (:strict-ns scope) (:ns f)) (assoc :strict true ::strict-scope true)
                        (contains? (:transitive-ns scope) (:ns f)) (assoc ::transitive-strict true)))]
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
          (check-planned-file! project opts f catalog (scoped-opts f)))))))
