(in-ns 'typespec.check)

(defn- read-set-get [ctx members key-type not-found]
  (apply t/union
         (for [member members]
           (case (:t member)
             :never t/never
             :nil not-found
             (if-let [values (fixed-set-values (:env ctx) member)]
               (set-call-result ctx values key-type not-found member)
               (typed-set-call-result ctx member key-type not-found))))))

(defn- untyped-map-spec-result [env source not-found]
  ;; Follow aliases to the declaration that actually chose map?. A nil
  ;; branch cannot supply a value. Two different map branches can.
  (when (#{:ref :union} (:t source))
    (loop [type source, seen #{}, declaration nil]
      (case (:t type)
        :ref (let [k (:name type)]
               (when-not (contains? seen k)
                 (recur (get-in env [:specs k :type]) (conj seen k) k)))
        :union (let [[a b & more] (:types type)]
                 (when (and b (nil? more))
                   (cond
                     (= :nil (:t a)) (recur b seen declaration)
                     (= :nil (:t b)) (recur a seen declaration))))
        :prim (when (and declaration (= :map (:name type))
                         (not (#{:unknown :any} (:t (t/resolve-t env not-found)))))
                (let [{:keys [file pos]} (get-in env [:specs declaration])]
                  (when (and file pos)
                    (t/with-unknown-source t/unknown
                      {:reason :missing-map-value-type :file file :pos pos :symbol (str declaration)}))))
        nil))))

(defn- plain-closed-fields? [shape]
  (and (closed-clojure-map? shape)
       (or (:fresh shape) (:plain-map? shape))
       (not (:map-index shape))
       (not (:unchecked-extra-keys? shape))
       (<= (+ (count (:req shape)) (count (:opt shape))) map-path-budget)))

(defn- singleton-map-key [shape]
  (when (and (plain-closed-fields? shape) (empty? (:opt shape))
             (every? finite-value? (vals (:req shape))))
    (update-vals (:req shape) :val)))

(defn- present-map-key? [source key-type]
  ;; A nonempty dictionary whose keys can denote only one map
  ;; must contain that map, even if the lookup uses a fresh literal.
  (and (= :map-of (:t source)) (pos? (get source :min-count 0))
       (when-let [key (singleton-map-key key-type)]
         (= key (singleton-map-key (:k source))))))

(defn- read-map-get [ctx type key-node key-type not-found]
  (if (= :kw (:op key-node))
    (read-key ctx type (:val key-node) key-node not-found t/unknown)
    (let [env (:env ctx)
          source (eff ctx type)
          lookup-keys (when (some #(or (= :map (:t %)) (source-record-member? env %)) (t/members env source))
                        (finite-lookup-keys env key-type))
          open-map-key (when (and (= :prim (:t source)) (= :map (:name source)))
                         (lookup-key-choice key-type))]
      (cond
        lookup-keys
        (t/with-assumption
         (apply t/union (map #(read-literal-map-key ctx source % not-found key-node) lookup-keys))
         (or (t/assumption source) (t/assumption key-type)))

        (present-map-key? source key-type)
        (:v source)

        ;; A projected get may have no key node. A plain map still
        ;; cannot equal any keyword in a fully known set of fields.
        (and (plain-closed-fields? key-type) (plain-closed-fields? source)
             (every? keyword? (keys (:req source)))
             (every? keyword? (keys (:opt source))))
        not-found

        (and open-map-key (not (#{:unknown :any} (:t (t/resolve-t env not-found)))))
        (unknown-map-key-value ctx key-node (first open-map-key))

        :else (or (untyped-map-spec-result env source not-found)
                  (read-map-of ctx source key-type not-found
                               (when-not (or open-map-key (literal-node? key-node)) key-node)))))))

(defn- java-map-get-step [ctx member key-type]
  (or (java-map-content-lookup ctx member key-type)
      {:type (or (java-map-value-type member) t/never)
       :optional? (not= :never (:t member))}))

(defn- read-java-map-get [ctx members key-type not-found]
  (apply t/union
         (for [member members
               :let [{:keys [type optional?]} (java-map-get-step ctx member key-type)]]
           (if optional? (t/union type not-found) type))))

(defn- get-source-kind [env member]
  (cond
    (#{:nil :never} (:t member)) (:t member)
    (indexed-get-source? member) :indexed
    (set-type? member) :set
    (or (#{:map :map-of} (:t member))
        (= (t/prim :map) (t/strip member))
        (source-record-member? env member)) :map
    (or (:java-map-content member) (java-map-entry-info member 1)) :java-map
    (or (and (= {:t :class :name "java.lang.Object"} (t/strip member))
             (::t/exact-jvm-class (meta member)))
        (unsupported-lookup-member? member get-lookup-classes)) :fallback
    :else :other))

(defn- dictionary-key-presence [ctx pair members]
  (when pair
    (when-let [presence (cond
                          (contains? (::present-map-keys ctx) pair) :present
                          (contains? (::absent-map-keys ctx) pair) :absent)]
      (when (persistent-lookup-maps? members) presence))))

(defn- present-map-value [ctx pair value]
  (cond
    (contains? (::truthy-map-keys ctx) pair) (truth-part (:env ctx) value true)
    (contains? (::non-nil-map-keys ctx) pair) (t/remove-nil (:env ctx) value)
    :else value))

(defn- checked-get [ctx source-node key-node source-type key-type not-found]
  (let [env (:env ctx)
        source (eff ctx source-type)
        members (t/members env source)
        groups (group-by (partial get-source-kind env) members)
        kinds (set (keys (dissoc groups :nil :never)))
        binding-pair (when (and (or (::present-map-keys ctx) (::truthy-map-keys ctx) (::absent-map-keys ctx))
                                (not (:guards-disabled? ctx)))
                       (dictionary-index-pair ctx source-node key-node))
        dictionary-presence (dictionary-key-presence ctx binding-pair members)]
    (when (and *key-sources* (= :str (:op key-node)))
      (capture-key-source! ctx source key-node))
    (t/with-assumption
     (cond
       (some #{t/never} [source key-type not-found]) t/never
       (finished-builder? ctx source-node) t/never
       (invalid-sorted-probe? ctx "get" source key-node key-type) t/never
       (or (= :present dictionary-presence)
           (and binding-pair (contains? (::truthy-map-keys ctx) binding-pair) (= #{:map} kinds)))
       (present-map-value ctx binding-pair (read-map-get ctx source key-node key-type t/never))
       (= :absent dictionary-presence) not-found
       (= #{:indexed} kinds)
       (or (read-indexed-position-ranges ctx 'clojure.core/get source-node key-node key-type members not-found false)
           (read-indexed-get ctx members key-type not-found))
       (= #{:set} kinds) (read-set-get ctx members key-type not-found)
       (= #{:java-map} kinds) (read-java-map-get ctx members key-type not-found)
       (= #{:fallback} kinds) not-found
       (and (< 1 (count kinds)) (not (contains? kinds :other)))
       (apply t/union
              (for [[kind group] groups]
                (case kind
                  :map (read-map-get ctx (apply t/union group) key-node key-type not-found)
                  :java-map (read-java-map-get ctx group key-type not-found)
                  :set (read-set-get ctx group key-type not-found)
                  :indexed (read-indexed-get ctx group key-type not-found)
                  (:nil :fallback) not-found
                  :never t/never)))
       :else (read-map-get ctx source-type key-node key-type not-found))
     (or (t/assumption source) (t/assumption key-type)))))

(defn- present-lookup? [ctx source key-node source-type key-type]
  (let [members (t/members (:env ctx) (eff ctx source-type))]
    (or (and (::present-map-keys ctx) (not (:guards-disabled? ctx))
             (= :present (dictionary-key-presence ctx (dictionary-index-pair ctx source key-node) members)))
        (and (= :lit (:t key-type)) (seq members)
             (every? (fn [member]
                       (let [key (:val key-type)]
                         (or (and (= :map (:t member)) (contains? (:req member) key))
                             (and (vector-member? member) (integer? key)
                                  (not (unsupported-vector-index-box? key-type))
                                  (= :present (indexed-get-position (sequence-member-bounds member)
                                                                   (indexed-get-index member key)))))))
                     members)))))

(defn- explain-nullable-lookup [ctx selector result present?]
  (if (and (not (::t/nil-reason (meta result)))
           (not (:platform result)) (not (t/assumption result))
           (not (#{:any :unknown :never} (:t result)))
           (t/nilable? (:env ctx) result))
    (let [stored? (present?)]
      (vary-meta result assoc ::t/nil-reason (if stored? :stored-nil :nullable-lookup)
                 ::lookup-site (when (and (:pos selector) (not (:synthetic selector)))
                                 {:file (get-in ctx [:file :file]) :pos (:pos selector)
                                  :message (if stored?
                                             "this entry is present but its value can be nil"
                                             "lookup returns nil if this key, index or path is not found")})))
    result))

(defn- explain-lookup-default [ctx fallback result]
  (if (and (not (#{:nil :never} (:t fallback)))
           (not (:platform result)) (not (t/assumption result))
           (t/nilable? (:env ctx) result)
           (not (t/assumption fallback))
           (= :proved (:status (t/sub-result (assoc (:env ctx) :strict-nil true) fallback t/some-t))))
    (vary-meta result assoc ::t/nil-reason :stored-nil ::lookup-default true)
    result))

(defmethod special 'get [ctx node _]
  (let [[m k default & extra :as arguments] (args-of node)
        mty (infer-lookup-target ctx m)]
    (if (or (nil? k) (seq extra))
      (do (run! #(infer ctx %) (rest arguments))
          (report! ctx node "TSP2554" (str "get is called with " (count arguments) " argument(s)"))
          t/unknown)
      (let [key-type (quoted-map-key-type k (eff ctx (infer ctx k)))
            not-found (if default (infer ctx default) t/nil-t)]
        (if (or (some #{t/never} [mty key-type not-found])
                (proofs/stable-collection-callable? ctx 'clojure.core/get))
          (let [result (checked-get ctx m k mty key-type not-found)]
            (if default
              (explain-lookup-default ctx not-found result)
              (explain-nullable-lookup ctx k result #(present-lookup? ctx m k mty key-type))))
          t/unknown)))))

(defn- numeric-path-value [ctx members node key]
  (let [env (:env ctx)
        vector-type (t/prim :vector)]
    (apply t/union
           (for [member members]
             (if (indexed-get-source? member)
               (read-indexed-get ctx [member] (t/lit key) t/never)
               (case (:t member)
                 ;; A kindless coll-of can be a map whose entries fit the
                 ;; element spec. get returns the value of an entry there.
                 :coll (if (nil? (:kind member))
                         (if (some #(or (t/sub? env % vector-type)
                                        (not= :mismatch (:status (t/sub-result env vector-type %))))
                                   (t/members env (:of member)))
                           t/unknown (:of member))
                         t/never)
                 :map (or (get (:req member) key)
                          (get (:opt member) key)
                          (if-let [index-type (:map-index member)]
                            (or (t/map-of-entry env index-type key) t/never)
                            (cond
                              (:complete-keys? member) t/never
                              (:inferred member) (unknown-map-key-value ctx node key)
                              :else t/unknown)))
                 :map-of (read-map-of ctx member (t/lit key) t/never)
                 :prim (case (:name member)
                         :map (unknown-map-key-value ctx node key)
                         :coll t/unknown
                         t/never)
                 :any t/any
                 :unknown (located-unknown-result member)
                 (:class :var :rigid :ivar) t/unknown
                 t/never))))))

(defn- literal-path-key? [value]
  (or (keyword? value) (string? value) (symbol? value) (number? value) (boolean? value) (nil? value)))

(defn- non-set-path-step [ctx source node value]
  (if (number? value)
    (let [members (t/members (:env ctx) source)]
      {:type (numeric-path-value ctx members node value)
       :optional? (not (every? (fn [member]
                                 (or (numeric-tree-map-presence member value)
                                     (and (= :map (:t member)) (contains? (:req member) value))
                                     (and (indexed-get-source? member)
                                          (= :present (indexed-get-position (sequence-member-bounds member)
                                                                            (indexed-get-index member value))))))
                               members))})
    (key-info ctx source value node true)))

(defn- literal-path-step [ctx source node value]
  (let [env (:env ctx)
        path-source-kind (fn [member]
                           (case (get-source-kind env member)
                             :set :set
                             :java-map :java-map
                             :fallback :absent
                             :indexed (if (number? value) :other :absent)
                             :other))
        {sets :set java-maps :java-map absent :absent others :other}
        (group-by path-source-kind (t/members env source))]
    (if (and (empty? sets) (empty? java-maps) (empty? absent))
      (non-set-path-step ctx source node value)
      (let [key-type (literal-type value)
            ;; This path only carries Clojure equality for numeric keys.
            java-key (cond-> key-type (number? value) (assoc :ambiguous-number-box? true))
            steps (cond->
                   (mapv (fn [member]
                           (if-let [values (fixed-set-values env member)]
                             (let [type (set-call-result ctx values key-type t/never member)]
                               {:type type :optional? (= t/never type)})
                             {:type (typed-set-call-result ctx member key-type t/never) :optional? true}))
                         sets)
                    (seq java-maps) (into (map #(java-map-get-step ctx % java-key) java-maps))
                    (seq others) (conj (non-set-path-step ctx (apply t/union others) node value)))]
        {:type (apply t/union (map :type steps))
         :optional? (boolean (or (seq absent) (some :optional? steps)))}))))

(defn- vector-interval-path-step [ctx members key-type]
  (when-let [interval (jvm-index-interval ctx key-type)]
    (when (and (not-any? :platform members) (stable-get-in-indexing? ctx))
      (let [vectors (filter vector-member? members)]
        {:type (apply t/union (map #(indexed-interval-read ctx % interval false t/never) vectors))
         :optional? (boolean (or (some #(= :nil (:t %)) members)
                                 (some #(not= :present (indexed-interval-position % interval)) vectors)))}))))

(defn- computed-path-step [ctx source node key-type]
  (let [env (:env ctx)
        key-members (t/members env key-type)
        keys (mapcat expand-boolean key-members)
        members (t/members env source)]
    (cond
      (every? #(or (#{:map-of :nil :never} (:t %)) (= :java-map (get-source-kind env %))) members)
      (let [steps (map #(if (= :java-map (get-source-kind env %))
                          (java-map-get-step ctx % key-type)
                          {:type (read-map-of ctx % key-type t/never) :optional? true}) members)]
        {:type (apply t/union (map :type steps))
         :optional? (boolean (some :optional? steps))})

      (every? #(and (finite-value? %) (literal-path-key? (:val %))) keys)
      (let [steps (mapv #(literal-path-step ctx source node (:val %)) keys)]
        {:type (apply t/union (map :type steps))
         :optional? (boolean (some :optional? steps))})

      (and (some vector-member? members)
           (every? #(or (vector-member? %) (#{:nil :never} (:t %))) members))
      (let [{:keys [type] :as step} (or (vector-interval-path-step ctx members key-type)
                                       {:type (read-indexed-get ctx members key-type t/never) :optional? true})]
        (when (or (not= :unknown (:t type)) (t/unknown-source type)) step))

      (some :map-index members)
      {:type (read-map-of ctx source key-type t/never) :optional? true}

      (bounded-closed-map-lookup? members key-members)
      {:type (apply t/union (indexed-map-values env members key-members)) :optional? true})))

(defn- guarded-vector-path-step [ctx source-node source key-node key-type]
  (when (and (seq (::index-below-count ctx))
             (contains? (::index-below-count ctx) (count-index-pair ctx source-node key-node))
             (stable-get-in-indexing? ctx))
    (let [members (t/members (:env ctx) source)]
      (when (and (some vector-member? members)
                 (every? #(or (vector-member? %) (#{:nil :never} (:t %))) members))
        (when-let [type (read-indexed-position-ranges ctx 'clojure.core/get source-node key-node key-type members t/never true)]
          (when (or (not= :unknown (:t type)) (t/unknown-source type))
            {:type type :optional? false}))))))

(defn- guarded-dictionary-path-step [ctx source-node source key-node key-type]
  (when (and (or (::present-map-keys ctx) (::absent-map-keys ctx)) (not (:guards-disabled? ctx)))
    (when-let [pair (dictionary-index-pair ctx source-node key-node)]
      (when-let [presence (dictionary-key-presence ctx pair (t/members (:env ctx) source))]
        (when (stable-get-in-indexing? ctx)
          (case presence
            :present {:type (present-map-value ctx pair (read-map-get ctx source key-node key-type t/never))
                      :optional? false}
            :absent {:type t/never :optional? true}))))))

(defn- padded-vector-path-step [ctx root size source key key-type]
  (when-let [[_ expression] (count-index-pair ctx root key)]
    (when (contains? (::padded-index-bounds ctx) [size expression])
      (when-let [[lo _ :as interval] (jvm-index-interval ctx key-type)]
        (let [members (t/members (:env ctx) source)]
          (when (and (<= 0 lo) (every? vector-member? members) (stable-get-in-indexing? ctx))
            {:type (apply t/union (map #(indexed-interval-read ctx % interval true t/never) members))
             :optional? false}))))))

(defn- path-value [ctx root ty path steps not-found]
  (loop [ty ty, steps (seq steps), source-node root,
         axes (when-let [shapes (::rectangular-vector-axes ctx)]
                (get shapes (get-in ctx [:binding-ids (plain-local ctx root)]))),
         missing? false]
    (if (and steps (not= :never (:t ty)))
      (let [[[key key-type] & more] steps
            current (eff ctx ty)
            key-type (quoted-map-key-type key (eff ctx key-type))
            guarded-step (when (and source-node key (not (literal-node? key)))
                           (or (guarded-vector-path-step ctx source-node current key key-type)
                               (guarded-dictionary-path-step ctx source-node current key key-type)))
            padded-step (when (and (seq axes) key)
                          (padded-vector-path-step ctx root (first axes) current key key-type))]
        (if-let [{:keys [type optional?]} (or (when (or (and source-node (finished-builder? ctx source-node))
                                                        (invalid-sorted-probe? ctx "get-in" current (or key path) key-type))
                                               {:type t/never})
                                             ;; Rebuilding a literal from :val would lose the
                                             ;; alternate JVM boxes of an equal numeric key.
                                             (when (some t/narrow-integer-box (t/members (:env ctx) key-type))
                                               (let [members (t/members (:env ctx) current)]
                                                 (when (every? #(or (vector-member? %) (= :nil (:t %))) members)
                                                   {:type (read-indexed-get ctx members key-type t/never)
                                                    :optional? true})))
                                             guarded-step
                                             padded-step
                                             (if (and (literal-node? key) (literal-path-key? (:val key)))
                                               (literal-path-step ctx current key (:val key))
                                               (computed-path-step ctx current (or key path) key-type)))]
          (recur (t/with-assumption type (or (t/assumption current) (t/assumption key-type)))
                 more nil (when-not optional? (next axes))
                 (or missing? optional?))
          (let [fallback (unknown-lookup-result current not-found)
                reason (when key
                         (cond
                           (vector-member? current) :unresolved-vector-path-index
                           (case (:t current) :map true :prim (= :map (:name current)) false)
                           :unresolved-map-path-key))]
            (if (and reason
                     (not (#{:any :unknown} (:t (t/resolve-t (:env ctx) not-found)))))
              (unknown-at ctx key fallback reason
                          (when (= :sym (:op key)) (:val key)))
              (or (untyped-map-spec-result (:env ctx) current not-found) fallback)))))
      (cond
        missing? (t/union ty not-found)
        (and (= :vector (:op path)) (seq (:children path)) (= :nil (:t not-found))
             (stable-get-in-indexing? ctx))
        (explain-nullable-lookup ctx path ty (constantly true))
        :else ty))))

(defn- path-key-nodes [path]
  (when (and (= :vector (:op path)) (empty? (:directives path)) (not (env/tag-node path)))
    (:children path)))

(defn- invalid-path-source [ctx type]
  (some (fn [member]
          (when (or (guards/non-seqable-input? member)
                    (and (= :prim (:t member)) (= :int (:name member))))
            member))
        (t/members (:env ctx) type)))

(defn- get-in-input-types [ctx source-node source path path-type not-found label]
  (let [path-type (eff ctx path-type)
        key-nodes (path-key-nodes path)]
    (if (some #{t/never} [source path-type not-found])
      t/never
      (if-let [invalid (invalid-path-source ctx path-type)]
        (do (report! ctx path "TSP2345" (str label " cannot read a path from " (t/show invalid)))
            t/unknown)
        (t/with-assumption
         (apply t/union
                (for [{:keys [items] :as member} (t/members (:env ctx) path-type)]
                  (cond
                    (= :nil (:t member)) source
                    (= :never (:t member)) t/never
                    (some #{t/never} items) t/never
                    items (path-value ctx source-node source path (map vector (concat key-nodes (repeat nil)) items) not-found)
                    :else t/unknown)))
         (t/assumption path-type))))))

(defmethod special 'get-in [ctx node _]
  (let [[m path default & extra :as arguments] (args-of node)
        ;; With an empty path get-in returns the mutable map itself.
        mty (if (and (= :vector (:op path)) (seq (:children path)))
              (infer-lookup-target ctx m)
              (infer ctx m))]
    (if (or (nil? path) (seq extra))
      (do (run! #(infer ctx %) (rest arguments))
          (report! ctx node "TSP2554" (str "get-in is called with " (count arguments) " argument(s)"))
          t/unknown)
      (let [path-type (infer ctx path)
            fallback (if default (infer ctx default) t/nil-t)
            result (if (identical? node (::expected-lookup-failure ctx))
                     t/never
                     (get-in-input-types ctx m mty path path-type fallback "get-in"))]
        (if (and (= :vector (:op path)) (seq (:children path)) (stable-get-in-indexing? ctx))
          (if default
            (explain-lookup-default ctx fallback result)
            (explain-nullable-lookup ctx path result (constantly false)))
          result)))))
