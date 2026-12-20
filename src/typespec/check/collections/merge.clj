(in-ns 'typespec.check)

(defn- merged-map-index [left right]
  (when (every? #(or (:complete-keys? %) (:map-index %)) [left right])
    (when-let [indexes (seq (keep :map-index [left right]))]
      {:t :map-of :k (apply t/union (map :k indexes)) :v (apply t/union (map :v indexes))})))

(defn- unresolved-merge [unsupported]
  ;; An unknown base, a non-map input, or the combination limit can all
  ;; block a merge. Attribute it only if every blocker has the same site.
  (if-let [site (unknown-leaf-origin (first unsupported))]
    (if (every? #(= site (unknown-leaf-origin %)) (rest unsupported))
      (t/with-unknown-source t/unknown site)
      t/unknown)
    t/unknown))

(defn- merge-overlay [input]
  ;; This transient shape can overwrite an existing field but cannot
  ;; remove it. Carry the source on affected values only.
  (if-let [site (unknown-leaf-origin input)]
    (with-meta unchecked-map-shape {::overlay-value (t/with-unknown-source t/unknown site)})
    unchecked-map-shape))

(defn- merge-map-shapes [env left right]
  (let [field (fn [shape key]
                (or (get (:req shape) key) (optional-map-value env shape key)
                    (::overlay-value (meta shape)) t/unknown))
        keys (distinct (mapcat keys [(:req left) (:req right) (:opt left) (:opt right)]))
        index (merged-map-index left right)
        complete? (and (:complete-keys? left) (:complete-keys? right))
        shape (cond-> (assoc empty-map-shape :complete-keys? (boolean complete?))
                (and (not complete?) (or (:unchecked-extra-keys? left) (:unchecked-extra-keys? right)))
                (assoc :unchecked-extra-keys? true)
                index (assoc :map-index index)
                (and (or complete? (= (t/prim :string) (:k index)))
                     (or (:string-keys? left) (:string-keys? right))
                     (every? string? keys)) (assoc :string-keys? true))]
    (reduce (fn [result key]
              (let [right-required (get (:req right) key)
                    required? (or right-required (contains? (:req left) key))
                    value (or right-required
                              (let [a (field left key) b (field right key)]
                                (cond
                                  (= t/unknown a) (unknown-lookup-result a b)
                                  (= t/unknown b) (unknown-lookup-result b a)
                                  :else (t/union a b))))]
                (cond-> (assoc-in result [(if required? :req :opt) key] value)
                  (and (not required?) (or (recursive/presence-unchecked? left key)
                                           (recursive/presence-unchecked? right key)))
                  (update :unchecked-keys (fnil conj #{}) key))))
            shape keys)))

(defn- finish-map-merge [env record shape]
  (if record
    (reduce (fn [shape [key boxed]]
              (if boxed (assoc-in shape [:req key] boxed) shape))
            (assoc shape :record record)
            (:record-fields (source-record-layout env (:class record))))
    (dissoc shape :record)))

(defn- open-merged-record [left]
  (assoc unchecked-map-shape :req (zipmap (keys (:req left)) (repeat t/unknown))))

(defn- field-value-node [node field]
  (or (when (= :map (:op node))
        (some (fn [[key value]] (when (= field (map-literal-key key)) value))
              (partition 2 (:children node))))
      node))

(defn- check-record-field-writes! [ctx record-shape node entries]
  (when (and (:record record-shape) node)
    (doseq [[field value] entries
            :when (not= t/never value)]
      (record-write-value ctx record-shape field value (field-value-node node field) value))))

(defn- merged-map-storage [base result]
  (case (if (= :nil (:t base)) :array (:map-storage base))
    :hash :hash
    :array (when (and (:complete-keys? result) (empty? (:opt result)))
             (if (and (> (count (:req result)) t/array-map-max-entries)
                      (some #(not (contains? (:req base) %)) (keys (:req result))))
               :hash :array))
    nil))

(defn- preserve-merge-base [base result]
  ;; merge and merge-with start with their first argument or {} for nil.
  (cond
    (or (:record base) (not (#{:map :map-of} (:t result)))) result
    (= "clojure.lang.PersistentTreeMap" (:jvm-class base))
    (assoc (dissoc result :map-storage) :jvm-class "clojure.lang.PersistentTreeMap")
    (or (= :nil (:t base)) (:plain-map? base) (:fresh base))
    (let [storage (merged-map-storage base result)]
      (cond-> (assoc (dissoc result :map-storage :jvm-class :tree-entries) :plain-map? true)
        storage (assoc :map-storage storage)))
    :else result))

(defn- merge-map-branch [env members]
  (let [[left & overlays :as maps] (remove #(= :nil (:t %)) members)
        record (:record (first members))
        indexed? #(or (:map-index %) (= :map-of (:t %)))
        shape (cond
                (nil? left) t/nil-t
                (empty? overlays) left
                (and (indexed? left) (every? #(and (:complete-keys? %) (empty? (:opt %))) overlays))
                (let [base (if (= :map-of (:t left)) (indexed-map-shape left) left)]
                  (reduce #(reduce-kv t/assoc-map-field %1 (:req %2)) base overlays))
                (and record (some indexed? maps)) (open-merged-record left)
                :else (reduce (partial merge-map-shapes env)
                              (map #(case (:t %)
                                      :prim (assoc empty-map-shape :complete-keys? false)
                                      :map-of (indexed-map-shape %)
                                      %) maps)))]
    (preserve-merge-base (first members) (finish-map-merge env record shape))))

(defn- merge-input-types [ctx inputs & [nodes]]
  (let [env (:env ctx)]
    (if (some #{t/never} inputs)
      t/never
      (let [domains (mapv #(mapv (partial source-record-shape env) (t/members env %)) inputs)
            [base & overlays] domains
            untyped? #(#{:unknown :any} (:t %))
            ;; Conjoining an overlay into a persistent map can overwrite values but cannot remove keys.
            domains (if (and (some untyped? (mapcat identity overlays))
                             (every? #(and (map-assoc-source? %) (not= :nil (:t %))) base))
                      (into [base]
                            (map (fn [choices] (mapv #(if (untyped? %) (merge-overlay %) %) choices)))
                            overlays)
                      domains)
            branches (when (every? map-assoc-source? (mapcat identity domains)) (bounded-combinations [domains]))]
        (if branches
          (t/with-assumption
           (apply t/union
                  (for [[base & overlays :as members] branches]
                    (do (doseq [[overlay node] (map vector overlays (rest nodes))]
                          (check-record-field-writes! ctx base node (concat (:req overlay) (:opt overlay))))
                        (merge-map-branch env members))))
           (some t/assumption inputs))
          (unresolved-merge (remove map-assoc-source? (mapcat identity domains))))))))

(defmethod special 'merge [ctx node _]
  (let [args (args-of node)]
    (merge-input-types ctx (mapv #(infer ctx %) args) args)))

(defn- merge-spread-maps [ctx inputs tail]
  (when (seq inputs)
    (let [members (t/members (:env ctx) (eff ctx tail))]
      (when (and (seq members)
                 (every? #(and (= :map (:t %)) (:complete-keys? %)
                               (empty? (:opt %)) (nil? (:map-index %)))
                         members))
        ;; With a map accumulator, conjoining each entry has the same effect
        ;; as merging the tail once. An empty tail contributes no argument.
        (t/with-assumption
         (apply t/union (map #(merge-input-types ctx (cond-> inputs (seq (:req %)) (conj %))) members))
         (t/assumption tail))))))

(defn- combine-map-fields [env combine left right]
  (let [old-fields (merge (:opt left) (:req left))
        new-fields (merge (:opt right) (:req right))
        closed-left? (:complete-keys? left)
        closed-right? (:complete-keys? right)
        left-index (:map-index left)
        right-index (:map-index right)
        index (cond-> (merged-map-index left right)
                (and left-index right-index (not-any? #{t/never} (mapcat (juxt :k :v) [left-index right-index])))
                (update :v t/union (combine (:v left-index) (:v right-index))))
        shape (cond-> (assoc empty-map-shape :complete-keys? (boolean (and closed-left? closed-right?)))
                index (assoc :map-index index)
                (or (:unchecked-extra-keys? left) (:unchecked-extra-keys? right))
                (assoc :unchecked-extra-keys? true))]
    (reduce (fn [result key]
              (let [old-required? (contains? (:req left) key)
                    new-required? (contains? (:req right) key)
                    required? (or old-required? new-required?)
                    old (or (get old-fields key) (optional-map-value env left key))
                    new (or (get new-fields key) (optional-map-value env right key))
                    value (cond
                            (or (= t/never old) (and (nil? old) closed-left?))
                            (or new (if closed-right? t/never t/unknown))
                            (or (= t/never new) (and (nil? new) closed-right?))
                            (or old (if closed-left? t/never t/unknown))
                            (or (nil? old) (nil? new)) t/unknown
                            :else (cond-> (combine old new)
                                    (not new-required?) (t/union old)
                                    (not old-required?) (t/union new)))]
                (cond-> (assoc-in result [(if required? :req :opt) key] (dissoc value :fresh))
                  (and (not required?) (or (recursive/presence-unchecked? left key)
                                           (recursive/presence-unchecked? right key)))
                  (update :unchecked-keys (fnil conj #{}) key))))
            shape
            (distinct (concat (keys old-fields) (keys new-fields))))))

(defn- merge-with-map-branch [ctx types combine at]
  (let [env (:env ctx)
        false-value? #(and (= :lit (:t %)) (false? (:val %)))]
    (cond
      (some #{t/never} types) t/never
      (every? #(or (= :nil (:t %)) (false-value? %)) types) t/nil-t
      (= 1 (count types)) (first types)
      :else
      (let [members (cond-> (mapv #(source-record-shape env %) types)
                      (false-value? (first types)) (assoc 0 t/nil-t))
            record (:record (first members))
            maps (map #(if (= :map-of (:t %)) (indexed-map-shape %) %) (remove #(= :nil (:t %)) members))
            shape (cond
                    (every? #(= :map (:t %)) maps)
                    (reduce (fn [left right]
                              (let [result (combine-map-fields env combine left right)]
                                (check-record-field-writes! ctx left at (:req result))
                                (finish-map-merge env record result)))
                            (finish-map-merge env record (first maps)) (rest maps))
                    (and (some :record maps) (every? map-assoc-source? maps))
                    (if record
                      (finish-map-merge env record (open-merged-record (first members)))
                      (t/prim :map)))
            shape (if (and (:map-index shape) (empty? (:req shape)) (empty? (:opt shape)) (not (:record shape)))
                    (:map-index shape)
                    shape)]
        (if shape (preserve-merge-base (first members) shape)
            (unresolved-merge (remove #(= :map (:t %)) maps)))))))

(defn- merge-with-input-types [ctx types combine at]
  (let [env (:env ctx)
        types (mapv #(t/resolve-t env (eff ctx %)) types)
        branches (if (some #(= :union (:t %)) types)
                   (bounded-combinations [(mapv #(t/members env %) types)])
                   [types])
        combine (if (next branches) (memoize combine) combine)]
    (if branches
      (t/with-assumption (apply t/union (map #(merge-with-map-branch ctx % combine at) branches))
                         (some t/assumption types))
      t/unknown)))

(defn- merge-with-source-callback [ctx f maps]
  (let [called? (volatile! false)
        result (merge-with-input-types ctx maps
                                       (fn [old value]
                                         (vreset! called? true)
                                         (apply-fn-node ctx f [old value]))
                                       f)]
    (when-not @called? (infer ctx f))
    result))

(defmethod special 'merge-with [ctx node _]
  (if-let [[f & args] (seq (args-of node))]
    (merge-with-source-callback ctx f (mapv #(infer ctx %) args))
    (do (report! ctx node "TSP2554" "merge-with expects a function") t/unknown)))

(defn- known-renames [env ty]
  (cond
    (= t/nil-t ty) {}
    (and (= :map (:t ty)) (:complete-keys? ty) (empty? (:opt ty)))
    (let [entries (into {} (map (fn [[old new]] [old (selector-literal-key (t/resolve-t env new))])) (:req ty))]
      (when (every? some? (vals entries)) entries))))

(defn- remove-renamed-index-keys [ctx shape renames]
  (if-let [keys (get-in shape [:map-index :k])]
    (let [untouched (remove #(and (finite-value? %) (contains? renames (:val %)))
                            (t/members (:env ctx) keys))]
      (assoc-in shape [:map-index :k] (apply t/union untouched)))
    shape))

(defn- rename-map-fields [ctx source renames]
  (cond
    (or (empty? renames) (#{:nil :never} (:t source))) source
    (#{:map :map-of} (:t source))
    (reduce-kv
     (fn [shape new olds]
       (let [entries (keep (fn [old]
                             (let [{:keys [status type] :as entry} (lookup-key ctx source old)]
                               (when-not (or (= :absent status) (= t/never type))
                                 entry)))
                           olds)
             required? (some #(= :req (:status %)) entries)
             prior (when-not required?
                     (or (get (:req shape) new) (get (:opt shape) new)
                         (when-let [index (:map-index shape)]
                           (t/map-of-entry (:env ctx) index new))))
             value (apply t/union (concat (map #(or (:type %) t/unknown) entries) (when prior [prior])))]
         (cond
           (empty? entries) shape
           (or required? (contains? (:req shape) new)) (t/assoc-map-field shape new value)
           :else (cond-> (assoc-in shape [:opt new] value)
                   (or (recursive/presence-unchecked? shape new)
                       (some #(or (= :unknown (:status %)) (:unchecked-presence? %)) entries))
                   (update :unchecked-keys (fnil conj #{}) new)))))
     (remove-renamed-index-keys ctx (dissoc-map-keys source (keys renames) true) renames)
     (group-by renames (keys renames)))
    :else t/unknown))

(defmethod special 'clojure.set/rename-keys [ctx node _]
  (let [args (args-of node)
        [source mapping :as types] (mapv #(eff ctx (infer ctx %)) args)
        env (:env ctx)]
    (cond
      (not= 2 (count types))
      (do (report! ctx node "TSP2554" "rename-keys expects two arguments") t/unknown)
      (some #{t/never} types) t/never
      :else
      (if-let [renames (known-renames env (t/resolve-t env mapping))]
        (t/with-assumption
         (apply t/union (map #(rename-map-fields ctx % renames) (t/members env source)))
         (or (t/assumption source) (t/assumption mapping)))
        t/unknown))))

(defn- projected-key-info [ctx source key-type node]
  (if (vector-member? source)
    (let [index (indexed-get-index source (:val key-type))
          position (indexed-get-position (sequence-member-bounds source) index)]
      {:type (if (= :absent position) t/never (read-indexed-get ctx [source] key-type t/never))
       :declared? true :optional? (not= :present position)})
    (key-info ctx source (:val key-type) node)))

(defn- project-map-keys [ctx source keys]
  (reduce (fn [shape [node key-type]]
            (let [k (:val key-type)
                  {:keys [type optional? declared? unchecked-presence?]} (projected-key-info ctx source key-type node)
                  site (when (and unchecked-presence? (not declared?)) (unknown-leaf-origin type))]
              (if (= t/never type)
                shape
                (cond-> (assoc-in shape [(if (or optional? (not declared?)) :opt :req) k] type)
                  unchecked-presence? (update :unchecked-keys (fnil conj #{}) k)
                  site (t/with-map-key-presence-source k site)))))
          (assoc empty-map-shape :plain-map? true) keys))

(defn- stable-map-selection? [ctx]
  (and (not (:guards-disabled? ctx))
       (every? #(proofs/stable-collection-callable? ctx %)
               '[clojure.core/select-keys clojure.core/seq clojure.core/first clojure.core/next
                 clojure.core/conj clojure.core/with-meta clojure.core/meta])))

(defn- select-possible-map-keys [ctx source key-node key-source]
  (let [env (:env ctx)
        members (t/members env key-source)]
    (when (and (every? #(or (= :nil (:t %))
                            (and (= :coll (:t %)) (#{:seq :vector :set :sequential} (:kind %)))) members)
               (stable-map-selection? ctx))
      (let [{:keys [element lower upper]} (sequence-summary ctx key-source)
            keys (vec (take (inc map-path-budget) (mapcat expand-boolean (t/members env element))))]
        (cond
          (= 0 upper) empty-map-shape
          (and (seq keys) (<= (count keys) map-path-budget)
               (every? lookup-key-choice keys))
          ;; A member of a dynamic key domain need not occur in a caller's input.
          (let [projected (project-map-keys (assoc ctx :quiet true) source (map #(vector key-node %) keys))]
            (if (and (= 1 (count keys)) (pos? lower))
              projected
              (-> projected
                  (assoc :req {} :opt (merge (:req projected) (:opt projected)))
                  (vary-meta dissoc ::t/map-key-presence-sources)))))))))

(defn- unresolved-map-selection [ctx source selector keys-type]
  (let [env (:env ctx)
        map-type (t/resolve-t env source)
        inputs (t/members env keys-type)]
    (if (and (#{:map :map-of} (:t map-type))
             (or (:map-index map-type) (not= 0 (:max-count (t/map-length map-type))))
             (every? #(or (#{:nil :unknown} (:t %))
                          (and (= :coll (:t %)) (#{:seq :vector :set :sequential} (:kind %))))
                     inputs)
             (stable-map-selection? ctx))
      (if-let [site (or (unknown-leaf-origin keys-type)
                        (unknown-leaf-origin (elem-type ctx keys-type)))]
        (t/with-unknown-source t/unknown site)
        (unknown-at ctx selector t/unknown :unresolved-map-selection (plain-local ctx selector)))
      t/unknown)))

(declare ^:private report-invalid-sequence-args!)

(defn- select-keys-result [ctx [_ path] [source keys-type :as types]]
  (cond
    (some #{t/never} types) t/never
    (report-invalid-sequence-args! ctx 'select-keys [path] [keys-type]) t/unknown
    :else
    (let [paths (fixed-map-key-sequences ctx path keys-type lookup-key-choice)
          members (t/members (:env ctx) source)
          sources (if (some vector-member? members) members [source])]
      (t/with-assumption
       (apply t/union
              (for [m sources]
                (if paths
                  (apply t/union (map #(project-map-keys ctx m %) paths))
                  (or (select-possible-map-keys ctx m path keys-type)
                      (unresolved-map-selection ctx m path keys-type)))))
       (or (t/assumption source) (t/assumption keys-type))))))

(defmethod special 'select-keys [ctx node _]
  (let [args (args-of node)
        types (mapv #(eff ctx (infer ctx %)) args)]
    (if (= 2 (count args))
      (select-keys-result ctx args types)
      (do (report! ctx node "TSP2554" "select-keys expects two arguments") t/unknown))))

;; collections
