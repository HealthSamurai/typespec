(in-ns 'typespec.check)

(defn- static-map-key [node]
  (case (:op node)
    (:kw :str) (:val node)
    (:quote :list) (parse/quoted-symbol node)
    nil))

(defn- integer-map-key [node]
  (when (and (= :num (:op node)) (integer? (:val node)))
    (:val node)))

(defn- map-literal-key [node]
  (if (= :bool (:op node))
    (:val node)
    (or (static-map-key node) (integer-map-key node))))

(defn- literal-node? [node]
  (and (#{:str :kw :num :bool :nil} (:op node)) (empty? (:directives node))
       (not (env/tag-node node))))

(defn- stable-map-key [node]
  (when (and (empty? (:directives node)) (not (env/tag-node node)))
    (static-map-key node)))

(defn- selector-literal-key [member]
  (when (= :lit (:t member))
    (let [value (:val member)]
      (when (or (keyword? value) (string? value) (symbol? value)) value))))

(defn- map-lookup-key [member]
  (or (selector-literal-key member)
      (when (and (= :lit (:t member))
                 (or (integer? (:val member)) (boolean? (:val member))))
        (:val member))))

(defn- lookup-key-choice [member]
  (let [value (map-lookup-key member)]
    (when (or (some? value) (= :nil (:t member)))
      [value])))

(defn- quoted-map-key-type [node ty]
  (let [key (when (= (t/prim :symbol) ty) (static-map-key node))]
    (if (symbol? key) (t/with-assumption (t/lit key) (t/assumption ty)) ty)))

(defn- at-type-path [node path]
  (reduce (fn [current step]
            (if-let [child (case (:op current)
                             :map (some (fn [[k v]] (when (= step (map-literal-key k)) v))
                                        (partition 2 (:children current)))
                             :vector (when (integer? step) (get (:children current) step))
                             nil)]
              child
              (reduced current)))
          node path))

(deftype ValueInitializer [pos])

(defn- unknown-local-note [ctx node code details]
  ;; An unresolved choice can still have one definite binding site.
  ;; Keep that location separate from evidence about a single cause.
  (when (and (= :sym (:op node)) (= "TSP210-01" code)
             (contains? (:reasons details) :unknown)
             (not (:unknown-origin details)) (not (:synthetic node)))
    (let [id (get-in ctx [:binding-ids (:val node)])]
      (when (instance? ValueInitializer id)
        {:file (get-in ctx [:file :file]) :pos (.-pos ^ValueInitializer id)
         :message "this expression supplies the local value"}))))

(defn- body-result-note [ctx node code details]
  ;; A navigation target is not evidence for an unknown origin. Retain
  ;; the diagnostic on the whole form, including its existing fingerprint.
  (when (and (= :list (:op node)) (not (:synthetic node))
             (or (#{"TSP2322" "TSP2345" "TSP2531"} code)
                 (and (= "TSP210-01" code) (contains? (:reasons details) :unknown)
                      (not (:unknown-origin details)))))
    (let [head (proofs/stable-proof-head ctx node)
          forms (:children node)]
      (when (and (not (contains? (:macros (:env ctx)) head))
                 (or (and (= 'clojure.core/do head) (next forms))
                     (and (#{'clojure.core/let 'clojure.core/letfn 'clojure.core/binding
                             'clojure.core/with-open} head)
                          (= :vector (:op (second forms))) (<= 3 (count forms)))))
        (let [value (last forms)
              pos (:pos value)]
          (when (and (not (:synthetic value)) (diagnostics/inside? pos (:pos node))
                     (< (get-in node [:pos :row]) (:row pos)))
            {:file (get-in ctx [:file :file]) :pos pos
             :message (str "this expression supplies the result of " (name head))}))))))

(defn- report! [ctx node code msg & {:as extra}]
  (when-not (or (:quiet ctx)
                (and (= "TSP2345" code) node (identical? node (::expected-parser-input ctx)))
                (and (::expected-npe ctx)
                     ;; A literal nil argument is reported as a type mismatch,
                     ;; while an inferred nullable value gets TSP2531.
                     (or (= code "TSP2531")
                         (and (= code "TSP2345") (= :nil (:op node))))))
    (let [msg (if (and (= "TSP2345" code) (identical? node (::parser-input ctx)) (::parser-exception ctx))
                (str msg " (" (::parser-exception ctx) ")")
                msg)
          at (at-type-path node (:type-path extra))
          extra (if-let [note (or (body-result-note ctx at code extra)
                                  (unknown-local-note ctx at code extra))]
                  (update extra :related #(conj (vec %) note))
                  extra)
          row (::test-row ctx)
          ;; Resolution of a fixed var in the template is shared by all rows.
          in-template? (and row (not= code "TSP2305") (diagnostics/inside? (:pos at) (:template row)))
          extra (cond-> extra
                  in-template? (update :related #(conj (vec %) {:file (get-in ctx [:file :file])
                                                                :pos (:pos at)
                                                                :message "in this are assertion"})))
          diagnostic (cond-> (merge {:code code :severity :error :file (:file (:file ctx)) :pos (:pos at) :message msg} extra)
                       in-template? (assoc :pos (:first-cell row))
                       (::test-code ctx) (assoc :source-kind :test))]
      (swap! *diags* conj diagnostic)
      (when coverage/*state* (coverage/diagnostic! ctx node (assoc diagnostic :id (baseline/diagnostic-id diagnostic))))))
  nil)

(defn- eff
  "With :strict-nil, a platform type (from a hint or from Java) may be nil."
  [ctx ty]
  (if (:strict-nil (:opts ctx)) (t/allow-platform-nil ty) ty))

(defn- show-ref [ctx ty]
  (let [s (t/show ty)]
    (if (= :ref (:t ty))
      (let [r (t/resolve-t (:env ctx) ty)]
        (if (#{:map :merge :unknown} (:t r)) s (str s " (" (t/show r) ")")))
      s)))
