(in-ns 'typespec.check)

(defn- invalid-kv-source [ctx source]
  (or (unsupported-sequence-member ctx source)
      (some #(when (or (= :string (:name %)) (string? (:val %)) (array-component %)
                       (#{:set :seq} (or (:kind %) (:name %)))) %)
            (t/members (:env ctx) source))))

(defn- kv-input-type [ctx node axis source type]
  (cond
    (or (not= :unknown (:t type)) (t/unknown-source type)) type
    (= :unknown (:t source))
    (if-let [origin (t/unknown-source source)]
      (t/with-unknown-source type origin)
      type)
    (and (= :prim (:t source)) (= :map (:name source)))
    (unknown-at ctx node type (if (= :key axis) :missing-map-key-type :missing-map-value-type)
                (when (= :sym (:op node)) (:val node)))
    :else type))

(defn- kv-entry-sequence-input [ctx source]
  (when (and (= :coll (:t source)) (#{:seq :sequential :set} (:kind source)))
    (let [bounds (length/bounds source)
          element (or (:of (map-entry-sequence source)) (:of source))
          members (when element (t/members (:env ctx) element))]
      (cond
        (= 0 (second bounds)) {:bounds bounds}
        (and (seq members) (every? :map-entry? members))
        {:bounds bounds :key (positional-type ctx element 0) :value (positional-type ctx element 1)}))))

(defn- indexed-fields [member]
  (let [[lo hi] (length/bounds member)]
    (if-let [items (when (and (:items member) (<= (count (:items member)) map-path-budget))
                     (:items member))]
      (assoc empty-map-shape :req (into {} (map-indexed vector items)))
      (length/with-bounds {:t :map-of :k (t/prim :int) :v (:of member)} lo hi))))

(defn- rewrite-source [ctx head member]
  ;; update-vals starts with a transient of the input only when it is editable.
  ;; A SubVector falls back to an empty map with numeric keys.
  (cond
    (and (= "clojure.lang.PersistentTreeMap" (:jvm-class member)) (#{:map :map-of} (:t member)))
    (assoc (dissoc member :jvm-class :tree-entries) :plain-map? true)
    (and (= 'update-vals head) (= "clojure.lang.APersistentVector$SubVector" (:jvm-class member)))
    (indexed-fields member)
    (and (= :lit (:t member)) (= "" (:val member))) empty-map-shape
    (and (= 'update-vals head) (= :set (:kind member))) member
    (:entry-map member) (:entry-map member)
    :else
    (if-let [{:keys [bounds key value]} (kv-entry-sequence-input ctx member)]
      (if (= 0 (second bounds))
        empty-map-shape
        (let [[lo hi] bounds]
          (length/with-bounds {:t :map-of :k key :v value} (min 1 lo) hi)))
      member)))

(defn- identity-rewrite? [ctx f]
  (and (= :sym (:op f)) (empty? (:directives f)) (not (env/tag-node f))
       (proofs/stable-collection-callable? ctx 'clojure.core/identity)
       (or (= 'clojure.core/identity (proofs/guard-symbol ctx f))
           (= (get builtins/collection-callable-types 'clojure.core/identity) (get-in ctx [:locals (:val f)])))))

(defn- kv-rewrite-result [ctx coll f source head axis transform]
  (let [sources (mapv #(rewrite-source ctx head %) (t/members (:env ctx) source))
        empty-set? #(and (= :set (:kind %)) (= 0 (second (length/bounds %))))
        bad (some #(when-not (empty-set? %) (invalid-kv-source ctx %)) sources)]
    (cond
      (= t/never source) (do (infer ctx f) t/never)
      bad (do (infer ctx f)
              (report! ctx coll "TSP2345" (str head " cannot reduce keys and values of " (t/show bad)))
              t/unknown)
      :else
      (let [members (mapv #(cond-> (kv-rewrite-input %) (empty-set? %) (assoc :bounds [0 0])) sources)
            active (remove #(= 0 (second (:bounds %))) members)
            input (apply t/union (map #(kv-input-type ctx coll axis (:source %) (axis %)) active))
            result (if (seq active) (apply-fn-node ctx f [input]) (infer-unused-callback ctx f))
            unchanged? (identity-rewrite? ctx f)]
        (if (and (empty? active) (= t/never result))
          t/never
          (t/with-assumption
           (apply t/union
                  (for [{[lo _] :bounds m :source :as member} members]
                    (cond
                      (empty-set? m) m
                      (and unchanged? (#{:map :map-of} (:t m))) (dissoc m :record :fresh)
                      (and unchanged? (vector-member? m))
                      (if (= :key axis) (indexed-fields m) m)
                      (not= t/never result) (transform member (dissoc result :fresh))
                      (pos? lo) t/never
                      :else (transform (assoc member :bounds [0 0]) result))))
           (or (t/assumption source) (t/assumption result))))))))

(defn- check-kv-rewrite [ctx node head axis transform]
  (let [[coll f :as args] (args-of node)]
    (if (not= 2 (count args))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" (str head " expects two arguments"))
          t/unknown)
      (kv-rewrite-result ctx coll f (eff ctx (infer ctx coll)) head axis transform))))

(defn- rewritten-map-values [{member :source [lo hi] :bounds} result]
  (cond
    (vector-member? member)
    (cond-> (length/with-bounds (coll-of :vector (if (= 0 hi) t/never result)) lo hi)
      (:items member) (assoc :items (mapv (constantly result) (:items member))))
    (= 0 hi) empty-map-shape
    (= :map-of (:t member)) (assoc member :v result)
    (= :map (:t member))
    (cond-> (-> (dissoc member :fresh :record)
                (update :req update-vals (constantly result))
                (update :opt update-vals #(if (= t/never %) % result)))
      (:map-index member) (assoc-in [:map-index :v] result))
    (= (t/prim :map) (t/strip member)) {:t :map-of :k t/unknown :v result}
    :else t/unknown))

(defmethod special 'update-vals [ctx node _]
  (check-kv-rewrite ctx node 'update-vals :value rewritten-map-values))

(defn- rewritten-map-keys [{member :source [lo hi] :bounds value :value} result]
  (let [open? (and (= :map (:t member)) (not (:complete-keys? member)) (not (:map-index member)))]
    (cond
      (= 0 hi) empty-map-shape
      (and (not open?) (literal-map-key-type? result))
      (assoc-in empty-map-shape [(if (pos? lo) :req :opt) (:val result)] value)
      :else (length/with-bounds {:t :map-of :k (if open? t/unknown result) :v (if open? t/unknown value)} (min 1 lo) hi))))

(defmethod special 'update-keys [ctx node _]
  (check-kv-rewrite ctx node 'update-keys :key rewritten-map-keys))

(defn- inversion-key [env type]
  (let [member (t/resolve-t env type)
        key (map-lookup-key member)]
    (when (or (= t/nil-t member) (some? key)) [key])))

(defn- invert-vector-positions [ctx source]
  (when-let [items (when (vector-member? source) (:items source))]
    (when (<= (count items) map-path-budget)
      (let [keys (mapv #(inversion-key (:env ctx) %) items)
            ordered? (= "clojure.lang.PersistentVector" (:jvm-class source))]
        (when (every? some? keys)
          (t/with-assumption
           (reduce-kv (fn [shape index [key]]
                        (let [position (cond-> (t/lit (int index))
                                         (not ordered?) (assoc :fixed-int? true :ambiguous-number-box? true))
                              prior (when-not ordered? (get-in shape [:req key]))]
                          (assoc-in shape [:req key] (if prior (t/union prior position) position))))
                      empty-map-shape keys)
           (some t/assumption items)))))))

(defn- invert-map-fields [ctx source]
  (let [{[lo hi] :bounds key :key value :value} (kv-rewrite-input source)
        open? (and (= :map (:t source)) (not (:complete-keys? source)) (not (:map-index source)))
        vector? (vector-member? source)
        positions (when vector? (invert-vector-positions ctx source))
        fields (concat (:req source) (remove (comp #{t/never} val) (:opt source)))
        pairs (mapv (fn [[k v]] [k (inversion-key (:env ctx) v)]) fields)]
    (cond
      (= :never (:t source)) t/never
      (= 0 hi) empty-map-shape
      positions positions
      (and (:complete-keys? source) (every? (comp some? second) pairs))
      (reduce-kv (fn [shape [v] entries]
                   (let [keys (map first entries)
                         slot (if (some #(contains? (:req source) %) keys) :req :opt)]
                     (assoc-in shape [slot v] (apply t/union (map literal-type keys)))))
                 empty-map-shape (group-by second pairs))
      :else (let [value-type (cond open? t/unknown
                                  vector? (t/fixed-int-range 0 (or hi Integer/MAX_VALUE))
                                  :else key)]
              (length/with-bounds {:t :map-of :k (if open? t/unknown value) :v value-type} (min 1 lo) hi)))))

(defmethod special 'clojure.set/map-invert [ctx node _]
  (let [[coll :as args] (args-of node)]
    (if (not= 1 (count args))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "map-invert expects one argument")
          t/unknown)
      (let [source (eff ctx (infer ctx coll))]
        (if-let [bad (invalid-kv-source ctx source)]
          (do (report! ctx coll "TSP2345" (str "map-invert cannot reduce keys and values of " (t/show bad)))
              t/unknown)
          (t/with-assumption
           (apply t/union (map #(invert-map-fields ctx %) (t/members (:env ctx) source)))
           (t/assumption source)))))))

(doseq [[head part] {'keys :key 'vals :value}]
  (defmethod special head [ctx node _]
    (let [args (args-of node)
          [source :as types] (mapv #(eff ctx (infer ctx %)) args)]
      (if (not= 1 (count types))
        (do (report! ctx node "TSP2554" (str head " expects 1 argument")) t/unknown)
        (t/with-assumption
         (apply t/union
                (for [member (t/members (:env ctx) source)]
                  (case (:t member)
                    (:nil :never) member
                    (let [map-shape? (or (= :map-of (:t member)) (:complete-keys? member) (:map-index member))
                          java-map? (and (= :class (:t member))
                                         (t/sub? (:env ctx) member (t/class-type "java.util.Map")))
                          {[lo hi] :bounds :as entries} (when (or (#{:map :map-of} (:t member)) java-map?)
                                                         (kv-reduction-input member))
                          element (if (or map-shape?
                                          (and java-map? (or (:java-map-classes member)
                                                             (some #(not= t/unknown (% entries)) [:key :value]))))
                                    (part entries) t/any)
                          minimum (or lo 0)]
                      (if (= 0 hi)
                        t/nil-t
                        (let [items (length/with-bounds {:t :coll :kind :seq :of element} (max 1 minimum) hi)
                              items (cond-> items
                                      (or (:fresh member) (:plain-map? member)
                                          (= "clojure.lang.PersistentTreeMap" (:jvm-class member)))
                                      (assoc :jvm-class (if (= :key part)
                                                          "clojure.lang.APersistentMap$KeySeq"
                                                          "clojure.lang.APersistentMap$ValSeq")))]
                          (if (zero? minimum) (t/union items t/nil-t) items)))))))
         (t/assumption source))))))

(defn- positional-kv-reduction [ctx f initial members]
  (when (ordered-reduction-eligible? ctx 'clojure.core/reduce-kv members)
    (let [member (first members)
          items (when (= "clojure.lang.PersistentVector" (:jvm-class member))
                  (ordered-reduction-items member))]
      (when (and (seq items) (<= (count items) 8)
                 (or (ordered-inline-reducer? ctx f 3)
                     (and (= 'clojure.core/assoc (reducer-var ctx f))
                          (proofs/stable-collection-callable? ctx 'clojure.core/assoc))))
        ;; PersistentVector.kvreduce boxes indexes as Integer.
        (observe-ordered-reduction
         #(reduce-ordered-inputs ctx 'clojure.core/reduce-kv f initial
                                 (map-indexed (fn [index value] [(t/lit (int index)) value]) items)))))))

(defn- reduce-kv-result [ctx f initial c ct]
  (let [members (t/members (:env ctx) ct)
        empty-string? #(and (= :lit (:t %)) (= "" (:val %)))
        invalid (or (unsupported-sequence-member ctx ct)
                    (some #(when (and (not (empty-string? %))
                                      (or (= :string (:name %)) (string? (:val %))))
                             %)
                          members))
        entries (mapv #(or (kv-entry-sequence-input ctx %)
                           (kv-reduction-input (if (empty-string? %) t/nil-t %)))
                      members)
        active (remove #(= 0 (second (:bounds %))) entries)]
    (cond
      (or (= :never (:t initial)) (= :never (:t ct)))
      (do (infer ctx f) t/never)

      invalid
      (if (= t/never (infer ctx f))
        t/never
        (do (report! ctx c "TSP2345" (str "reduce-kv cannot read key/value entries from " (t/show invalid)))
            t/unknown))

      (empty? active)
      (if (= t/never (unused-reducer ctx f 'reduce-kv members)) t/never initial)

      :else
      (if-let [exact (positional-kv-reduction ctx f initial members)]
        (t/with-assumption exact (t/assumption ct))
        (let [may-be-empty? (some #(zero? (first (:bounds %))) entries)
              repeat? (some #(let [maximum (second (:bounds %))] (or (nil? maximum) (> maximum 1))) active)
              inputs (mapv (fn [part]
                             (t/with-assumption (kv-input-type ctx c part ct (apply t/union (map part active)))
                                                (t/assumption ct)))
                           [:key :value])
              start (reduction-start ctx f (widen (dissoc initial :fresh)))
              [invariant failure] (if repeat? (reduction-accumulator ctx f start inputs false) [start])
              step-args (into [(or invariant start)] inputs)
              ty (reduction-function ctx f [step-args])
              [step stopped] (reduction-step ctx f ty step-args)
              result (t/union step stopped)]
          (when (and (or (nil? invariant) (= :unknown (:t step)))
                     (or (empty? (:arities ty)) (seq (matching-arities ty 3))))
            (unchecked-reduce-accumulator! ctx f 'clojure.core/reduce-kv failure step ty))
          (cond
            (nil? invariant) (failed-reduction-result ctx f failure step ty
                                                      (when may-be-empty? initial) stopped)
            may-be-empty? (t/union initial result)
            :else result))))))

(defmethod special 'reduce-kv [ctx node _]
  (let [[f init c :as args] (args-of node)]
    (if (not= 3 (count args))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "reduce-kv expects 3 arguments")
          t/unknown)
      (reduce-kv-result ctx f (infer ctx init) c (eff ctx (infer ctx c))))))

(defn- reduction-call [ctx head f sites inputs]
  (let [rewrite? (#{'update-keys 'update-vals} head)
        coll (if rewrite? (first sites) (last sites))
        source (eff ctx (if rewrite? (first inputs) (last inputs)))
        initial (when (= 3 (count inputs)) (second inputs))]
    (case head
      update-keys (kv-rewrite-result ctx coll f source head :key rewritten-map-keys)
      update-vals (kv-rewrite-result ctx coll f source head :value rewritten-map-values)
      reduce-kv (reduce-kv-result ctx f initial coll source)
      reductions (reductions-result ctx f (when initial (eff ctx initial)) coll source)
      reduce (cond
               (some #{t/never} inputs) (do (infer ctx f) t/never)
               (report-invalid-sequence-args! ctx 'reduce [coll] [source]) (do (infer ctx f) t/unknown)
               :else (reduce-over-sequence ctx f initial coll source nil)))))

(defn- indirect-reduction [ctx head sites inputs]
  ;; A partial can outlive the callback's lexical scope. Bind the captured type once.
  (let [index (reduction-callback-index head)
        callback (nth inputs index)
        site (nth sites index)
        reducer (when (zero? index)
                  (some #(when (and (= callback (get builtins/collection-callable-types %))
                                    (proofs/stable-collection-callable? ctx %)) %)
                        '[clojure.core/conj clojure.core/into clojure.core/assoc]))
        local (when-not reducer (gensym "reducer"))
        f {:op :sym :val (or reducer local) :pos (:pos site) :synthetic true
           ::parse/display-form (if (= :sym (:op site)) site {:op :sym :val 'reducer})}]
    (cond
      (some #{t/never} inputs) t/never
      (::contextual-operation (meta callback)) (reduction-call ctx head site sites inputs)
      :else (reduction-call (if local (bind ctx local callback) ctx) head f sites inputs))))

(defn- append-to-vectors [ctx target vectors source]
  (let [{:keys [lower upper element]} (sequence-summary ctx source)]
    (t/with-assumption
     (if (= 0 upper)
       (dissoc target :fresh)
       (apply t/union
              (for [vector-type vectors
                    :let [[target-min target-max] (length/bounds vector-type)
                          items (:items vector-type)
                          exact? (and items (:items source))
                          prefix (when-not exact?
                                   (if items
                                     (-> (append-sequence-prefix [] items)
                                         (append-sequence-prefix (sequence-prefix-items source)))
                                     (sequence-prefix-items vector-type)))
                          elements (t/union (elem-type ctx vector-type) element)
                          result (length/with-bounds (coll-of :vector elements)
                                                     (+' target-min lower)
                                                     (when (and target-max upper) (+' target-max upper)))]]
                (cond-> result
                  exact? (assoc :items (into items (:items source)))
                  (seq prefix) (assoc :prefix-items prefix)
                  (or (pos? lower) (not (:map-entry? vector-type)))
                  (edited-vector vector-type)))))
     (or (t/assumption target) (t/assumption source)))))

(defn- checked-vector-into [ctx at target vectors source]
  (t/with-assumption
   (apply t/union
          (for [member (t/members (:env ctx) source)]
            (cond
              (= t/never member) t/never
              (unsupported-sequence-member ctx member)
              (do (report! ctx at "TSP2345" (str "into cannot sequence " (t/show member))) t/never)
              :else (append-to-vectors ctx target vectors (or (map-entry-sequence member) member)))))
   (or (t/assumption target) (t/assumption source))))

(defn- conj-map-value [ctx node target entry & [operation]]
  (let [env (:env ctx)
        target (source-record-shape env target)
        [key value] (:items entry)
        pair? (and (= :vector (:kind entry)) (= 2 (count (:items entry))))
        tree (when (and pair? (:tree-entries target)) (edit-numeric-tree target [key] [value]))
        key-choice (when pair? (lookup-key-choice (t/resolve-t env key)))
        key (first key-choice)]
    (cond
      (some #{t/never} [target entry]) t/never
      (or (= t/nil-t entry) (= (t/lit "") entry)) target
      (and (= :map-of (:t entry)) (= 0 (:max-count entry))) target
      tree tree
      key-choice
      (let [value-node (or (when (= :vector (:op node)) (second (:children node))) node)
            written (if (:record target) (written-key-type ctx key value-node value) value)]
        (assoc-key-type ctx target key written value-node value))
      (and (= :map (:t entry)) (:complete-keys? entry) (empty? (:opt entry)))
      (reduce-kv (fn [shape key value]
                   (let [value-node (field-value-node node key)]
                     (assoc-key-type ctx shape key value value-node value)))
                 target (:req entry))
      (:record target)
      (let [domain (conj-map-input ctx node (or operation "conj") entry)]
        (if (= t/never domain)
          t/never
          (assoc-unresolved-key ctx target (get domain :k t/unknown) (get domain :v t/unknown))))
      :else (if-let [domain (map-conj-domain target)]
              (conj-map-step ctx node domain [entry] operation)
              t/unknown))))

(defn- conj-map-values [ctx target nodes types & [operation]]
  (let [env (:env ctx)]
    (reduce (fn [target [node entry]]
              (if-let [pairs (bounded-combinations [[(t/members env target) (t/members env entry)]])]
                (t/with-assumption
                 (apply t/union (map (fn [[target entry]] (conj-map-value ctx node target entry operation)) pairs))
                 (or (t/assumption target) (t/assumption entry)))
                t/unknown))
            target (map vector nodes types))))

(defn- into-record-elements [ctx node target element lower]
  (let [env (:env ctx)
        members (t/members env (eff ctx element))
        result (if (next members)
                 (let [domains (remove #{t/never} (map #(conj-map-input ctx node "into" %) members))]
                   (if (seq domains)
                     (do
                       (doseq [domain domains
                               :let [key (some-> (:k domain) lookup-key-choice first)]
                               :when (some? key)]
                         (record-write-value ctx target key (:v domain) node (:v domain)))
                       (assoc-unresolved-key ctx target
                                             (apply t/union (map #(get % :k t/unknown) domains))
                                             (apply t/union (map #(get % :v t/unknown) domains))))
                     t/never))
                 (conj-map-value ctx node target (first members)))]
    (if (zero? lower) (t/union target result) result)))

(defn- conj-present [ctx target members nodes types]
  (let [member (first members)]
    (cond
      (empty? members) t/never
      (every? #(or (#{:map :map-of} (:t %)) (source-record-member? (:env ctx) %)) members)
      (conj-map-values ctx target nodes types)
      (some :map-index members) (t/prim :map)
      (every? vector-member? members)
      (let [items (vec types)]
        (if (some #{t/never} items)
          t/never
          (append-to-vectors ctx target members (t/tuple items))))
      ;; A union need not have a common element type or insertion order.
      (next members)
      (t/with-assumption (apply t/union (map #(conj-present ctx % [%] nodes types) members))
                         (t/assumption target))
      (and (= :seq (:kind member)) (:items member)
           (literal-list? member))
      (t/with-assumption (constructed-list ctx (concat (reverse types) (:items member)))
                         (t/assumption target))
      (= :coll (:t member)) (assoc (dissoc (forget-list-kind member) :items :prefix-items :seqable-element
                                          :min-count :max-count :entry-map :iterate-seed)
                                   :of (apply t/union (:of member) (map widen types)))
      :else target)))

(defn- conj-input-types [ctx at target nodes inputs]
  (cond
    (nil? target) (length/with-bounds (t/tuple []) 0 0)
    (= t/never target) t/never
    (empty? nodes) target
    (invalid-sorted-edit? ctx "conj" target nodes inputs) t/never
    :else
    (let [_ (check-collection-target! ctx at target "clojure.lang.IPersistentCollection")
          env (:env ctx)
          types (map #(dissoc % :fresh) inputs)
          members (t/members env target)
          nil-target? (some #(= :nil (:t %)) members)
          present (remove #(= :nil (:t %)) members)
          result (conj-present ctx (if nil-target? (t/remove-nil env target) target) present nodes types)]
      (if nil-target?
        (t/with-assumption (t/union result (constructed-list ctx (reverse types))) (t/assumption target))
        result))))

(defmethod special 'conj [ctx node _]
  (let [[collection & nodes] (args-of node)
        target (when collection (infer ctx collection))]
    (conj-input-types ctx collection target nodes (mapv #(infer ctx %) nodes))))

(defmethod special 'record? [ctx node _]
  (let [[value :as args] (args-of node)
        types (mapv #(infer ctx %) args)]
    (if (= 1 (count args))
      (let [type (first types)
            env (assoc (:env ctx) :strict-nil true)
            strict (assoc ctx :env env)
            outcomes (map #(instance-parts strict "clojure.lang.IRecord" %) (t/members env type))]
        (cond
          (= t/never type) t/never
          (every? (comp nil? second) outcomes) (t/lit true)
          (every? (comp nil? first) outcomes) (t/lit false)
          :else (t/prim :boolean)))
      (do (report! ctx (or value node) "TSP2554" "record? expects one argument")
          t/unknown))))

(defn- empty-member [env member]
  (let [kind (or (:kind member) (:name member))]
    (cond
      (or (= :never (:t member)) (record-member? env member)) t/never
      (:map-entry? member) t/nil-t
      (and (= "clojure.lang.PersistentTreeMap" (:name member)) (::t/exact-jvm-class (meta member))) member
      (vector-member? member) (assoc (t/tuple []) :jvm-class "clojure.lang.PersistentVector")
      (or (#{:map :map-of} (:t member)) (= :map kind))
      (cond-> empty-map-shape
        (or (:plain-map? member) (:fresh member)) (assoc :plain-map? true)
        (:map-storage member) (assoc :map-storage (:map-storage member))
        (= "clojure.lang.PersistentTreeMap" (:jvm-class member))
        (assoc :jvm-class "clojure.lang.PersistentTreeMap"))
      (= :set kind) (preserve-set-implementation (length/with-bounds (coll-of :set t/never) 0 0) member)
      (= :seq kind) (assoc (t/tuple []) :kind :seq :jvm-class "clojure.lang.PersistentList$EmptyList")
      (or (#{:nil :lit} (:t member)) (array-component member)
          (#{:string :number :int :double :boolean :keyword :symbol :uuid :inst} kind)) t/nil-t
      :else t/unknown)))

(defn- empty-result [ctx value type]
  (let [env (assoc (:env ctx) :strict-nil true)
        members (t/members env (eff ctx type))]
    (when (and (seq members) (every? #(record-member? env %) members)
               (#{:warning :error} (get-in ctx [:opts :levels 'TSP350-04])))
      (report! ctx value "TSP350-04" "empty cannot create a value of this record class"
               :severity :warning :reasons #{:record-empty}))
    (t/with-assumption (apply t/union (map #(empty-member env %) members)) (t/assumption type))))

(defmethod special 'empty [ctx node _]
  (let [[value :as args] (args-of node)
        types (mapv #(infer ctx %) args)]
    (if (= 1 (count args))
      (empty-result ctx value (first types))
      (do (report! ctx node "TSP2554" "empty expects one argument") t/unknown))))
