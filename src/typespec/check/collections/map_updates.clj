(in-ns 'typespec.check)

(defn- map-assoc-source? [member]
  (or (#{:map :map-of :nil} (:t member)) (= (t/prim :map) (t/strip member))))

(defn- record-write-value [ctx shape key value node input]
  (if-let [boxed (boxed-record-field (:env ctx) shape key)]
    (do
      (when node (assignable! ctx node input (t/prim :number)))
      boxed)
    value))

(defn- assoc-key-type [ctx ty k value & [value-node input]]
  (let [env (:env ctx)
        members (mapv #(source-record-shape env %) (t/members env ty))]
    (if (every? map-assoc-source? members)
      (t/with-assumption
       (apply t/union
              (for [member members
                    :let [shape (case (:t member)
                                  :nil empty-map-shape
                                  :prim unchecked-map-shape
                                  :map-of (indexed-map-shape member)
                                  member)]]
                (t/assoc-map-field shape k (record-write-value ctx shape k value value-node input))))
       (t/assumption ty))
      ty)))

(defn- forget-map-keys [ctx ty]
  (apply t/union (for [member (t/members (:env ctx) ty)]
                   (cond (= :map (:t member)) (t/prim :map)
                         (or (:items member) (length/constrained? member))
                         (assoc (dissoc member :items :prefix-items :seqable-element :min-count :max-count :entry-map)
                                :of t/unknown)
                         :else member))))

(defn- literal-map-key-type? [ty]
  (some? (selector-literal-key ty)))

(defn- map-path-key-type? [ty]
  (or (literal-map-key-type? ty)
      (and (= :prim (:t ty)) (#{:keyword :string :symbol} (:name ty)))))

(defn- unbounded-vector-index? [ty]
  (and (= :prim (:t ty)) (= :int (:name ty)) (not (:int-range ty))))

(defn- path-write-key-type? [ty]
  (or (:int-range ty) (unbounded-vector-index? ty) (#{:nil :unknown :any} (:t ty))
      (some? (map-lookup-key ty)) (numeric-tree-key? ty) (map-path-key-type? ty)))

(defn- fixed-map-key-sequences [ctx path path-type supported-key?]
  (let [env (:env ctx)
        key-nodes (concat (path-key-nodes path) (repeat path))
        choices (fn [node ty]
                  (let [keys (mapcat expand-boolean
                                     (t/members env (quoted-map-key-type node (eff ctx ty))))]
                    (when (every? supported-key? keys)
                      (mapv (fn [key-type] [node key-type]) keys))))
        paths (mapv (fn [member]
                      (if (= :nil (:t member))
                        []
                        (when-let [items (:items member)] (mapv choices key-nodes items))))
                    (t/members env path-type))]
    (when (every? #(and (some? %) (every? seq %)) paths)
      (bounded-combinations paths))))

(defn- fixed-write-paths [ctx node type]
  (when-let [paths (fixed-map-key-sequences ctx node type path-write-key-type?)]
    ;; Destructuring the empty path supplies nil as the final key.
    (mapv #(if (seq %) % [[node t/nil-t]]) paths)))

(defn- grow-map-of [source]
  (let [ty (dissoc source :tree-entries)]
    (if (length/constrained? ty)
      (let [[lo hi] (length/bounds ty)]
        (length/with-bounds ty (max 1 lo) (some-> hi inc')))
      ty)))

(defn- edit-numeric-tree [source keys values]
  (when-let [entries (fixed-tree-entries source)]
    (when (and (every? numeric-tree-key? keys)
               (<= (+ (count entries) (count keys)) map-path-budget))
      (try
        (let [tree (into (sorted-map) entries)
              edited (if values
                       (reduce (fn [m [k v]] (assoc m (:val k) (dissoc v :fresh))) tree (map vector keys values))
                       (reduce dissoc tree (map :val keys)))]
          (t/with-assumption (numeric-tree-shape edited)
                             (or (t/assumption source) (some t/assumption keys) (some t/assumption values))))
        (catch ArithmeticException _ nil)))))

(defn- map-path-entry [ctx member key-node key-type]
  (let [env (:env ctx)
        k (:val key-type)
        m (if (= :nil (:t member)) empty-map-shape member)]
    (case (:t m)
      (:coll :prim)
      [(read-indexed-get ctx [m] key-type t/nil-t)
       (fn [value _] (assoc-vector-value ctx m key-node key-type value))]

      :map-of
      (if (= 0 (:max-count m))
        (recur ctx empty-map-shape key-node key-type)
        [(if (and (finite-value? key-type) (not (fixed-tree-entries m)))
           (t/union (or (t/map-of-entry env m k) t/never) t/nil-t)
           (read-map-of ctx m key-type t/nil-t))
         (fn [value _]
           (or (edit-numeric-tree m [key-type] [value])
               (grow-map-of (cond-> m
                              (not= :proved (:status (t/contract-sub-result env value (:v m))))
                              (update :v t/union value)
                              (not (t/sub? env key-type (:k m))) (update :k t/union key-type)))))])

      :map
      (if (finite-value? key-type)
        [(cond
           (contains? (:req m) k) (get (:req m) k)
           (contains? (:opt m) k) (t/union (get (:opt m) k) t/nil-t)
           (:map-index m) (t/union (or (t/map-of-entry env (:map-index m) k) t/never) t/nil-t)
           (:complete-keys? m) t/nil-t
           (get-in env [:specs k]) (t/union (t/ref-t k) t/nil-t)
           :else t/unknown)
         (fn [value node]
           (t/assoc-map-field m k (record-write-value ctx m k value node value)))]
        (if-let [domain (map-index-domain m)]
          (recur ctx domain key-node key-type)
          (when (and (:complete-keys? m) (empty? (:req m)) (empty? (:opt m)))
            [t/nil-t (fn [value _] {:t :map-of :k key-type :v value})]))))))

(defn- unresolved-map-path-write [member more]
  (let [sized (if (= :map (:t member)) (t/map-length member) member)
        previous (cond
                   (or (= :nil (:t member)) (= 0 (second (length/bounds sized)))) t/nil-t
                   (and (empty? more) (= :map-of (:t member))) (t/union (:v member) t/nil-t)
                   :else t/unknown)]
    [previous (fn [_ _] (t/prim :map))]))

(defn- path-writes
  "Find the previous leaf and rebuild each possible root after a map-path write."
  [ctx root keys budget]
  (let [env (:env ctx)
        unchecked [t/unknown (constantly t/unknown)]]
    (letfn [(walk [ty [[key key-type] & more]]
              (capture-key-source! ctx ty key)
              (let [k (:val key-type)
                    unresolved-key? (#{:unknown :any} (:t key-type))
                    members (mapv (partial source-record-shape env)
                                  (take (inc @budget) (t/members env (eff ctx ty))))]
                (if (neg? (vswap! budget - (count members)))
                  [unchecked]
                  (into []
                        (mapcat
                         (fn [member]
                           (cond
                             (and (number? k) (not (integer? k)) (not (fixed-tree-entries member)))
                             [unchecked]

                             (and unresolved-key? (map-assoc-source? member) (not (:record member)))
                             [(unresolved-map-path-write member more)]

                             ;; An unbounded intermediate index may select an existing
                             ;; element or append. Following the missing path as nil would
                             ;; invent nested maps when the index depends on the length.
                             (and (seq more) (unbounded-vector-index? key-type) (vector-member? member))
                             [unchecked]

                             (or (#{:map :nil :map-of} (:t member))
                                 (and (vector-member? member)
                                      (or (integer? k) (:int-range key-type) (unbounded-vector-index? key-type))))
                             (if-let [[previous store] (map-path-entry ctx member key key-type)]
                               (if (seq more)
                                 (for [[leaf rebuild] (walk previous more)]
                                   [leaf (fn [value node]
                                           (let [child (rebuild value node)]
                                             (if (= t/never child)
                                               t/never
                                               (do (when-not (= :unknown (:t child)) (check-key-value! ctx k key child))
                                                   (store child key)))))])
                                 [[previous store]])
                               [unchecked])
                             (= :never (:t member)) []
                             (or (#{:any :unknown :class :var :rigid :ivar} (:t member))
                                 (and unresolved-key? (vector-member? member))
                                 (= (t/prim :map) (t/strip member))) [unchecked]
                             :else
                             (do (report! ctx key "TSP2339"
                                          (if (and (= :coll (:t member)) (= :sequential (:kind member)))
                                            (str "path index "
                                                 (- (count keys) (count more) 1)
                                                 " requires an associative target. sequential? allows lists. Use a vector for indexed writes")
                                            (str "cannot write " (or k (t/show key-type)) " into " (t/show member))))
                                 [])))
                        members)))))]
      (walk root keys))))

(defn- prepare-map-path-writes [ctx mty paths]
  (let [budget (volatile! map-path-budget)]
    (into []
          (keep (fn [keys]
                  (when-let [writes (seq (path-writes ctx mty keys budget))]
                    [(:val (second (peek keys))) writes])))
          paths)))

(defn- store-map-path-writes [ctx mty selector-type value vty branches]
  (let [stored (into {} (for [k (distinct (map first branches))]
                         [k (dissoc (check-key-value! ctx k value vty) :fresh)]))]
    (t/with-assumption
     (apply t/union (for [[key writes] branches, [_ rebuild] writes]
                      (rebuild (get stored key) value)))
     (or (t/assumption mty) (t/assumption selector-type)))))

(defn- update-map-path-writes [ctx source selector-type callback branches invoke]
  (t/with-assumption
   (apply t/union
          (for [[key writes] branches
                :let [value (invoke (apply t/union (map first writes)))]
                :when (not= t/never value)
                :let [stored (dissoc (check-key-value! ctx key callback value) :fresh)]
                [_ rebuild] writes]
            (rebuild stored callback)))
   (or (t/assumption source) (t/assumption selector-type))))

(defn- write-map-paths [ctx mty selector-type paths value arg-types update?]
  (let [writes (prepare-map-path-writes ctx mty paths)
        evaluated (into [mty selector-type] arg-types)]
    (if (and update? (seq writes))
      (let [result (update-map-path-writes ctx mty selector-type value writes
                                           #(apply-fn-node ctx value (into [%] arg-types)))]
        (if (some #{t/never} evaluated) t/never result))
      (let [vty (infer ctx value)]
        (cond
          (some #{t/never} (conj evaluated vty)) t/never
          (nil? paths) t/unknown
          :else (store-map-path-writes ctx mty selector-type value vty writes))))))

(defn- write-path-alternatives [ctx node type label]
  (if-let [invalid (invalid-path-source ctx type)]
    (report! ctx node "TSP2345" (str label " cannot read a path from " (t/show invalid)))
    (fixed-write-paths ctx node type)))

(defn- write-path [ctx node update?]
  (let [[m path value & args :as arguments] (args-of node)
        mty (infer ctx m)
        label (if update? "update-in" "assoc-in")]
    (if (or (nil? value) (and (not update?) (seq args)))
      (let [types (mapv #(infer ctx %) (rest arguments))]
        ;; The editor can ask for a key before the value or callback exists.
        (when (and *key-sources* path (nil? value))
          (prepare-map-path-writes ctx mty (fixed-write-paths ctx path (eff ctx (first types)))))
        (report! ctx node "TSP2554" (str label " is called with " (count arguments) " argument(s)"))
        t/unknown)
      (let [path-type (eff ctx (infer ctx path))
            paths (write-path-alternatives ctx path path-type label)
            arg-types (mapv #(infer ctx %) args)]
        (write-map-paths ctx mty path-type paths value arg-types update?)))))

(defmethod special 'assoc-in [ctx node _] (write-path ctx node false))
(defmethod special 'update-in [ctx node _] (write-path ctx node true))

(defn- assoc-unresolved-key [ctx source key-type value]
  (let [env (:env ctx)
        members (t/members env source)]
    (if (some #(record-member? env %) members)
      (let [written (dissoc (widen value) :fresh)]
        (t/with-assumption
         (apply t/union
                (for [member members
                      :let [shape (source-record-shape env member)]]
                  (cond
                    (:record shape)
                    (let [update-fields (fn [fields]
                                          (into {}
                                                (map (fn [[key previous]]
                                                       (let [fits? (not= :mismatch (:status (t/sub-result env (literal-type key) key-type)))]
                                                         [key (if fits?
                                                                (or (boxed-record-field env shape key) (t/union previous written))
                                                                previous)])))
                                                fields))]
                      (-> shape
                          (dissoc :fresh :map-index :complete-keys? :unchecked-keys)
                          (assoc :unchecked-extra-keys? true)
                          (update :req update-fields)
                          (update :opt update-fields)))
                    (= :nil (:t member)) (t/prim :map)
                    :else (forget-map-keys ctx member))))
         (or (t/assumption source) (t/assumption key-type) (t/assumption value))))
      (forget-map-keys ctx source))))

(defn- edited-vector [result source]
  ;; Operations on a standard map entry materialize a persistent vector.
  ;; Other IPersistentVector implementations need not return their own class.
  (cond-> (dissoc result :map-entry?)
    (:map-entry? source) (dissoc :jvm-class)
    (#{"clojure.lang.PersistentVector" "clojure.lang.AMapEntry"
       "clojure.lang.MapEntry"} (:jvm-class source))
    (assoc :jvm-class "clojure.lang.PersistentVector")))

(defn- assoc-vector-position [ctx shape node index value]
  (let [[lower upper] (length/bounds shape)]
    (cond
      (and index (or (neg? index) (and upper (> index upper))))
      (do (report! ctx node "TSP330-02" (str "index " index " is out of bounds for length " (length/describe shape)))
          t/never)

      (and index (:items shape))
      (edited-vector (t/tuple (assoc (:items shape) index value)) shape)

      (= :prim (:t shape)) shape

      :else
      (let [prefix (when index (sequence-prefix-items shape))
            result (cond-> (update (dissoc shape :items :prefix-items) :of t/union (widen value))
                     prefix (assoc :prefix-items (if (< index (count prefix))
                                                   (assoc prefix (int index) value)
                                                   prefix)))]
        (edited-vector
         (if index
           (let [written-length (inc' index)]
             (length/with-bounds result (max lower written-length) (some-> upper (max written-length))))
           (length/with-bounds result lower (some-> upper inc')))
         shape)))))

(defn- finite-vector-indices [ctx shape key-type limit]
  (let [keys (vec (take (inc limit) (t/members (:env ctx) (eff ctx key-type))))
        indices (mapv #(when (= :lit (:t %)) (indexed-get-index shape (:val %))) keys)]
    (when (and (<= 1 (count indices) limit) (every? some? indices))
      (distinct indices))))

(defn- assoc-vector-interval [ctx shape node [lo hi] value]
  (let [[lower upper] (length/bounds shape)
        start (max 0 lo)
        end (if upper (min upper hi) hi)]
    (cond
      (> start end)
      (do (report! ctx node "TSP330-02"
                   (str "indices " lo " through " hi " are out of bounds for length " (length/describe shape)))
          t/never)
      (= start end) (assoc-vector-position ctx shape node start value)
      :else
      (let [result (assoc-vector-position ctx shape node nil value)
            minimum (max lower (inc' start))
            maximum (when upper (max upper (inc' end)))
            known (or (:items shape) (sequence-prefix-items shape))
            items (when known
                    (mapv (fn [i item] (if (<= start i end) (t/union item value) item))
                          (range) known))]
        (cond-> (length/with-bounds result minimum maximum)
          items (assoc (if (= minimum maximum (count items)) :items :prefix-items) items))))))

(defn- assoc-vector-value [ctx shape node key-type value & [budget]]
  (assignable! ctx node key-type t/integer-type)
  (t/with-assumption
   (cond
     (unsupported-vector-index-box? key-type)
     (do (report! ctx node "TSP2345" "assoc requires an integer vector index, not a boxed Byte or Short")
         t/never)
     :else
     (if-let [indices (finite-vector-indices ctx shape key-type (or budget map-path-budget))]
       (apply t/union (map #(assoc-vector-position ctx shape node % value) indices))
       (if-let [interval (jvm-index-interval ctx key-type)]
         (assoc-vector-interval ctx shape node interval value)
         (assoc-vector-position ctx shape node nil value))))
   (t/assumption key-type)))

(defn- assoc-entries [ctx base entries]
  (reduce (fn [ty [[k v] [kt vt]]]
            (let [literal-key (if (= :kw (:op k)) (:val k) (stable-map-key k))
                  tree (when (:tree-entries ty) (edit-numeric-tree ty [kt] [vt]))
                  written (when (some? literal-key) (written-key-type ctx literal-key v vt))
                  env (:env ctx)
                  members (t/members env ty)
                  maps? (every? #(or (map-assoc-source? %) (source-record-member? env %)) members)
                  keys (when (and (nil? literal-key) maps?)
                         (finite-lookup-keys env (eff ctx kt)))
                  add (fn [base shape]
                        (cond
                          (and (nil? literal-key) (record-member? env shape))
                          (assoc-unresolved-key ctx base kt vt)

                          (and (nil? literal-key) (:map-index shape))
                          (let [domain (map-index-domain shape)] (recur domain domain))

                          (and (= :map-of (:t shape)) (nil? literal-key))
                          (let [fits? (and (t/sub? env kt (:k shape)) (t/sub? env vt (:v shape)))]
                            (if (and fits? (not (length/constrained? shape)))
                              base
                              (grow-map-of (cond-> shape
                                             (not fits?) (update :k t/union (widen kt))
                                             (not fits?) (update :v t/union (widen vt))))))
                          (vector-member? shape)
                          (assoc-vector-value ctx shape k kt vt
                                              (max 1 (quot map-path-budget (count members))))
                          (some? literal-key)
                          (assoc-key-type ctx base literal-key written v vt)
                          (= :nil (:t shape)) (t/prim :map)
                          :else (assoc-unresolved-key ctx base kt vt)))]
              (cond
                tree tree
                (t/symbolic-row? ty)
                (if (and (keyword? literal-key) (t/sub? env ty (t/prim :map)))
                  (t/row-edit ty [[:assoc literal-key written]])
                  (t/unknown-from :unresolved-row-write))
                keys
                (let [written (mapv #(written-key-type ctx % v vt) keys)]
                  (if (<= (* (count keys) (count members)) map-path-budget)
                    (t/with-assumption
                     (apply t/union (map #(assoc-key-type ctx ty %1 %2 v vt) keys written))
                     (or (t/assumption ty) (t/assumption kt)))
                    (t/remove-nil env (assoc-unresolved-key ctx ty kt vt))))

                (and (next members)
                     (some #(or (= :map-of (:t %)) (= :vector (:kind %)) (= (t/prim :vector) %)
                                (and (nil? literal-key)
                                     (or (:map-index %) (and maps? (= :nil (:t %)))))) members))
                (apply t/union (map #(add % %) members))

                :else (add ty (first members)))))
          base entries))

(defmethod special 'assoc [ctx node _]
  (let [args (args-of node)]
    (assoc-call ctx node "assoc" args (mapv #(infer ctx %) args))))

(defn- dissoc-map-keys [member keys track-absence?]
  (let [shape (cond
                (and (seq keys) (= :map-of (:t member))) (indexed-map-shape member)
                (= (t/prim :map) (t/strip member)) unchecked-map-shape
                :else member)]
    (if (= :map (:t shape))
      (reduce (fn [shape k]
                (t/dissoc-map-field shape k (or track-absence? (:map-index shape) (string? k) (symbol? k))))
              (cond-> (dissoc shape :fresh)
                (and (:fresh shape) (not (:record shape))) (assoc :plain-map? true)) keys)
      shape)))

(defn- dissoc-computed-record-key [env member key-type]
  (let [possible (into [] (comp (filter #(not= :mismatch (:status (t/sub-result env (literal-type %) key-type))))
                               (take (inc map-path-budget)))
                        (keys (:req member)))
        unchanged (cond-> (dissoc member :fresh)
                    (:map-index member) (update :map-index dissoc :min-count))]
    (if (<= (count possible) map-path-budget)
      (apply t/union unchanged (map #(t/dissoc-map-field unchanged % true) possible))
      (t/prim :map))))

(defn- dissoc-input-types [ctx mty ks typed-keys]
  (when *key-sources* (doseq [key ks] (capture-key-source! ctx mty key)))
  (let [env (:env ctx)
        members (mapv (partial source-record-shape env) (t/members env mty))
        map-shapes? (every? map-assoc-source? members)
        keys (mapv #(if (= :kw (:op %)) (:val %) (stable-map-key %)) ks)]
    (cond
      (empty? ks) mty
      (and (seq typed-keys) (fixed-tree-entries mty))
      (or (edit-numeric-tree mty typed-keys nil)
          (recur ctx (dissoc mty :tree-entries) ks typed-keys))
      (t/symbolic-row? mty)
      (if (and (every? keyword? keys) (t/sub? env mty (t/prim :map)))
        (t/row-edit mty (mapv #(vector :dissoc %) keys))
        (t/unknown-from :unresolved-row-write))
      (and map-shapes? (every? some? keys))
      (apply t/union (map #(dissoc-map-keys % keys false) members))
      :else
      (let [key-types (mapv #(eff ctx %) (or typed-keys (map #(infer ctx %) ks)))
            choices (when map-shapes?
                      (mapv (fn [key ty] (if (some? key) [key] (finite-lookup-keys env ty)))
                            keys key-types))
            variants (when (and choices (every? seq choices))
                       (bounded-combinations [(into [members] choices)]))]
        (cond
          (some #{t/never} key-types) t/never
          variants (t/with-assumption
                    (apply t/union (map (fn [[member & keys]] (dissoc-map-keys member keys true)) variants))
                    (or (t/assumption mty) (some t/assumption key-types)))
          :else
          (let [key-type (when (= 1 (count key-types)) (first key-types))]
            (apply t/union
                   (for [member members]
                     (if (and key-type (:record member))
                       (t/with-assumption (dissoc-computed-record-key env member key-type)
                                          (or (t/assumption mty) (t/assumption key-type)))
                       (or (map-index-domain member) (forget-map-keys ctx member)))))))))))

(defmethod special 'dissoc [ctx node _]
  (let [args (args-of node)]
    (dissoc-call ctx node "dissoc" args (mapv #(infer ctx %) args))))

(defn- map-update-paths [ctx source node key-type]
  (if-let [key (stable-map-key node)]
    [[[node (t/with-assumption (t/lit key) (t/assumption key-type))]]]
    (let [env (:env ctx)
          members (map #(source-record-shape env %) (t/members env (eff ctx source)))]
      (when (every? #(or (#{:map :map-of :nil :never} (:t %)) (vector-member? %)) members)
        (let [keys (vec (take (inc map-path-budget) (mapcat expand-boolean (t/members env (eff ctx key-type)))))
              supported-key? (if (some #(and (= :map (:t %)) (not (:map-index %))) members)
                               lookup-key-choice path-write-key-type?)]
          (when (and (<= 1 (count keys) map-path-budget) (every? supported-key? keys))
            (mapv (fn [key] [[node key]]) keys)))))))

(defn- vector-update? [ctx source]
  (every? vector-member? (t/members (:env ctx) (eff ctx source))))

(defn- update-last-vector-value [ctx receiver source key key-type invoke]
  ;; The last index and the vector must refer to the same immutable binding.
  ;; A different vector's count may instead select the append position.
  (when (and (= 'clojure.core/dec (proofs/stable-proof-head ctx key))
             (= 2 (count (:children key))) (not (t/assumption key-type)))
    (when-let [id (stable-counted-vector ctx receiver)]
      (when-let [counted (counted-vector-source ctx (second (:children key)))]
        (let [members (t/members (:env ctx) source)]
          (when (and (identical? id (stable-counted-vector ctx counted))
                     (every? #(and (:of %) (pos? (first (length/bounds %)))) members))
            (apply t/union
                   (for [member members
                         :let [items (:items member)
                               previous (if items (peek items) (:of member))
                               value (invoke previous)]
                         :when (not= t/never value)]
                     (if items
                       (assoc-vector-position ctx member key (dec (count items)) value)
                       (let [[lo hi] (length/bounds member)]
                         (length/with-bounds (assoc-vector-position ctx member key nil value) lo hi)))))))))))

(defn- update-vector-value [ctx source key key-type f invoke]
  (let [members (t/members (:env ctx) (eff ctx source))
        indices (finite-vector-indices ctx (first members) key-type (quot map-path-budget (count members)))]
    (if (and indices (or (next indices) (next members)))
      (do
        (assignable! ctx key key-type t/integer-type)
        (t/with-assumption
         (apply t/union
                (for [member members, index indices
                      :let [previous (read-indexed-get ctx [member] (t/lit index) t/nil-t)
                            value (invoke previous)]
                      :when (not= t/never value)]
                  (assoc-vector-position ctx member key index value)))
         (or (t/assumption source) (t/assumption key-type))))
      (let [previous (read-indexed-get ctx members (eff ctx key-type) t/nil-t)
            value (invoke previous)]
        (if (some #{t/never} [key-type value])
          t/never
          (assoc-entries ctx source [[[key f] [key-type value]]]))))))

(defmethod special 'update [ctx node _]
  (let [[m k f & args :as arguments] (args-of node)
        mty (infer ctx m)
        arg-types (mapv #(infer ctx %) args)]
    (cond
      (nil? f)
      (do (when k (infer ctx k) (capture-key-source! ctx mty k))
          (apply-arity! ctx node "update" ["3+"] (count arguments)))

      (vector-update? ctx mty)
      (let [key-type (infer ctx k)
            invoke #(apply-fn-node ctx f (into [%] arg-types))]
        (or (update-last-vector-value ctx m mty k key-type invoke)
            (update-vector-value ctx mty k key-type f invoke)))

      (= :kw (:op k))
      (let [cur (read-key ctx mty (:val k) k)
            ret (apply-fn-node ctx f (into [cur] arg-types))]
        (assoc-key-type ctx mty (:val k) (written-key-type ctx (:val k) f ret) f ret))

      :else
      (let [key-type (infer ctx k)]
        (if-let [paths (map-update-paths ctx mty k key-type)]
          (write-map-paths ctx mty key-type paths f arg-types true)
          (do (infer ctx f) (forget-map-keys ctx mty)))))))
