(in-ns 'typespec.check)

(defmethod special 'vector [ctx node _]
  (constructed-vector ctx (mapv #(infer ctx %) (args-of node))))

(defn- constructed-map [ctx node head types & [arg-nodes constructor]]
  (cond
    (some #{t/never} types) t/never
    (odd? (count types))
    (do (report! ctx node "TSP2554" (str head " expects complete key/value pairs")) t/never)
    :else
    (let [pairs (mapv (fn [[k v]] [(t/resolve-t (:env ctx) (eff ctx k)) (dissoc v :fresh)])
                      (partition 2 types))
          last-fields (into {} (keep-indexed (fn [index [key]]
                                               (when (and (= :lit (:t key)) (qualified-keyword? (:val key)))
                                                 [(:val key) index]))) pairs)
          pairs (into []
                      (keep-indexed (fn [index [key value :as pair]]
                                      (if-some [last-index (get last-fields (:val key))]
                                        (when (= index last-index)
                                          [key (check-key-value! ctx (:val key)
                                                                 (nth arg-nodes (inc (* 2 index)) node) value)])
                                        pair)))
                      pairs)]
      (t/with-assumption
       (if (every? #(literal-map-key-type? (first %)) pairs)
         (let [storage (case (name (or constructor head))
                         "array-map" :array
                         "hash-map" (if (seq pairs) :hash :array)
                         nil)
               ;; array-map constructs its backing array directly, even above
               ;; the size where repeated assoc would promote it to a hash map.
               shape (reduce (fn [shape [k v]] (t/assoc-map-field shape (:val k) v))
                             (assoc empty-map-shape :plain-map? true) pairs)]
           (vary-meta (cond-> shape storage (assoc :map-storage storage)) assoc ::known-map-fields true))
         (length/with-bounds {:t :map-of :plain-map? true
                              :k (apply t/union (map first pairs))
                              :v (apply t/union (map second pairs))}
                             1 (count pairs)))
       (some t/assumption types)))))

(doseq [head '[hash-map array-map]]
  (defmethod special head [ctx node _]
    (let [args (vec (args-of node))]
      (constructed-map ctx node head (mapv #(infer ctx %) args) args))))

(defn- incompatible-sorted-literal [ctx inputs arg-nodes]
  (let [keys (for [[at type] (map vector arg-nodes inputs)
                   :let [type (t/resolve-t (:env ctx) (eff ctx type))
                         kind (sorted-key-kind type)]
                   :when kind]
               [at type kind])
        [_ first-type kind] (first keys)
        [at type] (first (remove #(= kind (nth % 2)) (rest keys)))]
    (when at [at type first-type])))

(defn- constructed-sorted-map [ctx node label inputs arg-nodes]
  (let [[at type first-type] (when (and (even? (count inputs)) (not-any? #{t/never} inputs))
                              (incompatible-sorted-literal ctx (take-nth 2 inputs) (take-nth 2 arg-nodes)))]
    (if at
      (do (report! ctx at "TSP2345" (str label " cannot compare " (t/show type) " with " (t/show first-type)))
          t/never)
      (let [result (or (when-not (some #{t/never} inputs) (numeric-tree-map inputs))
                       (constructed-map ctx node label inputs arg-nodes))]
        (cond-> result
          (#{:map :map-of} (:t result)) (assoc :jvm-class "clojure.lang.PersistentTreeMap"))))))

(defmethod special 'sorted-map [ctx node _]
  (let [args (args-of node)]
    (constructed-sorted-map ctx node 'sorted-map (mapv #(infer ctx %) args) args)))

(defn- constructed-set [types]
  (if (some #{t/never} types)
    t/never
    (let [size (when (every? finite-value? types) (count (set (map :val types))))
          elements (apply t/union types)
          result (if size {:t :coll :kind :set :of elements} (coll-of :set elements))]
      (t/with-assumption
       (length/with-bounds (assoc result :jvm-class "clojure.lang.PersistentHashSet")
                           (or size (min 1 (count types))) (or size (count types)))
       (some t/assumption types)))))

(defn- literal-sorted-set [types]
  (when (and (<= (count types) map-path-budget)
             (every? #(and (not (:ambiguous-number-box? %))
                           (or (= t/nil-t %) (sorted-key-kind %))) types))
    (try (apply sorted-set (map :val types))
         (catch RuntimeException _ nil))))

(defn- tree-set-type [element lower upper]
  (length/with-bounds {:t :coll :kind :set :of element :jvm-class "clojure.lang.PersistentTreeSet"}
                      lower upper))

(defn- constructed-sorted-set [ctx args inputs]
  (if (some #{t/never} inputs)
    t/never
    (if-let [[at type first-type] (incompatible-sorted-literal ctx inputs args)]
      (do (report! ctx at "TSP2345" (str "sorted-set cannot compare " (t/show type) " with " (t/show first-type)))
          t/never)
      (let [values (literal-sorted-set inputs)
            size (when values (count values))
            elements (if values (map literal-type values) inputs)]
        (t/with-assumption
         (tree-set-type (apply t/union elements) (or size (min 1 (count inputs))) (or size (count inputs)))
         (some t/assumption inputs))))))

(defmethod special 'sorted-set [ctx node _]
  (let [args (args-of node)]
    (constructed-sorted-set ctx args (mapv #(eff ctx (infer ctx %)) args))))

(defn- sorted-set-by-result [ctx node at [comparator & inputs]]
  (if comparator
    (let [comparison (check-sorted-comparator! ctx "sorted-set-by" at comparator inputs)]
      (if (some #{t/never} (cons comparison inputs))
        t/never
        (t/with-assumption
         (assoc (tree-set-type (apply t/union inputs) (min 1 (count inputs)) (count inputs)) :custom-comparator? true)
         (some t/assumption inputs))))
    (apply-arity! ctx node "sorted-set-by" ["1+"] 0)))

(defmethod special 'sorted-set-by [ctx node _]
  (let [args (args-of node)]
    (sorted-set-by-result ctx node (first args) (comparator-inputs ctx args))))

(defn- indirect-constructor [ctx node head sites inputs]
  (case head
    hash-set (constructed-set inputs)
    sorted-set (constructed-sorted-set ctx sites (mapv #(eff ctx %) inputs))
    sorted-map (constructed-sorted-map ctx node head inputs sites)
    sorted-map-by (sorted-map-by-result ctx node head (first sites) inputs true)
    sorted-set-by (sorted-set-by-result ctx node (first sites) inputs)))

(defmethod special 'hash-set [ctx node _]
  (constructed-set (mapv #(infer ctx %) (args-of node))))

(defn- bounded-key-selection [ctx head key-node types]
  (let [env (:env ctx)]
    (when (and head (= :kw (:op key-node)) (literal-node? key-node)
               (not (:guards-disabled? ctx))
               (<= (count types) map-path-budget)
               (proofs/stable-proof-var? env (symbol "clojure.core" (name head))))
      (let [key (:val key-node)
            scores (mapv (fn [type]
                           (let [fields (map #(when (= :map (:t %)) (get (:req %) key))
                                             (t/members env type))]
                             (when (every? some? fields) (apply t/union fields))))
                         types)
            bounds (mapv #(when % (fixed-long-input-bounds ctx %)) scores)]
        (when (every? some? bounds)
          (let [ordered (if (= 'min-key head) (mapv (fn [[lo hi]] [(-' hi) (-' lo)]) bounds) bounds)
                [minimum position] (apply max-key first (map-indexed (fn [i [lo _]] [lo i]) ordered))]
            (t/with-assumption
             (apply t/union
                    (keep-indexed (fn [i [_ hi]]
                                    (when (or (> hi minimum) (and (= hi minimum) (>= i position)))
                                      (nth types i)))
                                  ordered))
             (some t/assumption scores))))))))

(defn- checked-key-selection [ctx node head label [key-node & values] [key-type & types]]
  (let [infer-key #(or key-type (when key-node (infer ctx key-node)))]
    (cond
      (empty? values)
      (do (infer-key)
          (report! ctx node "TSP2554" (str label " expects a key function and at least one value"))
          t/unknown)

      (some #{t/never} types) (do (infer-key) t/never)
      (= t/never key-type) t/never
      (empty? (rest values)) (if (= t/never (infer-key)) t/never (first types))

      :else
      (let [value (apply t/union types)
            score (if (and key-type (:synthetic key-node))
                    (call-inferred-target ctx key-node {:type key-type :label label} [value])
                    (apply-fn-node ctx key-node [value]))
            number (t/prim :number)]
        (when (= :mismatch (:status (t/sub-result (:env ctx) (eff ctx score) number)))
          (assignable! ctx key-node score number))
        (if (= t/never score) t/never (or (bounded-key-selection ctx head key-node (vec types)) value))))))

(doseq [head '[min-key max-key]]
  (defmethod special head [ctx node _]
    (let [[_ & values :as args] (args-of node)]
      (checked-key-selection ctx node head head args (cons nil (mapv #(infer ctx %) values))))))

(def ^:private reduction-arities
  '{reduce [2 3] reductions [2 3] reduce-kv [3] update-keys [2] update-vals [2]})

(defn- reduction-callback-index [head]
  (if (#{'update-keys 'update-vals} head) 1 0))

(defn- apply-contextual-callback [ctx constructor prefix tail]
  (when-let [index (if (reduction-arities constructor)
                     (reduction-callback-index constructor)
                     (case constructor
                       atom (when (= :vector (:op tail))
                              (atom-option-index (into prefix (:children tail)) :validator))
                       (map pmap mapcat merge-with trampoline sorted-set-by sorted-map-by) 0
                       (swap! swap-vals! set-validator!) 1
                       (update update-in) 2
                       nil))]
    (let [in-tail? (>= index (count prefix))
          callback (if in-tail?
                     (when (and (or (reduction-arities constructor) (#{'map 'pmap 'mapcat 'merge-with 'sorted-set-by 'sorted-map-by 'update 'update-in 'trampoline 'swap! 'swap-vals! 'atom 'set-validator!} constructor))
                                (= :vector (:op tail)) (empty? (:directives tail)) (not (env/tag-node tail)))
                       (get (:children tail) (- index (count prefix))))
                     (get prefix index))]
      (when (and (callback-node? ctx callback) (empty? (:directives callback)) (not (env/tag-node callback)))
        {:callback-node callback :index index :in-tail? in-tail?}))))

(declare ^:private set-overlap-result)

(def ^:private apply-constructors
  (into '#{vector list str format hash-map array-map hash-set merge merge-with dissoc assoc assoc-in get-in conj update
           update-in concat map pmap mapcat juxt sorted-map sorted-map-by sorted-set sorted-set-by trampoline swap! swap-vals! atom set-validator!}
        (concat builtins/partition-heads (keys reduction-arities))))

(defn- set-overlap-head [ctx node]
  (when (and (empty? (:directives node)) (not (env/tag-node node)))
    (let [sym (proofs/guard-symbol ctx node)
          env (:env ctx)]
      (when (and (#{'clojure.set/intersection 'clojure.set/difference} sym)
                 (not= :extern (get-in env [:vars sym :source]))
                 (proofs/stable-proof-var? env sym))
        (symbol (name sym))))))

(defn- spread-conj-vector [ctx shape prefix tail members]
  ;; A representative call checks argument types, but its length is not
  ;; the spread length. Append the actual tail to a known vector prefix.
  (let [arities (:arities shape)
        variadic (some #(when (:rest %) %) arities)]
    (when (and (= :conj (get-in variadic [:deferred-call :op]))
               (every? #(and (not (:composition %))
                             (or (= :conj (get-in % [:deferred-call :op]))
                                 (and (empty? (:params %)) (not (:rest %))))) arities)
               (proofs/stable-collection-callable? ctx 'clojure.core/conj)
               (every? spread-seqable? members))
      (let [[target & items] (into (vec (:captured-args variadic)) prefix)
            vectors (when target (t/members (:env ctx) (eff ctx target)))]
        (when (and (seq vectors) (every? vector-member? vectors))
          (let [base (if items (append-to-vectors ctx target vectors (constructed-vector ctx items)) target)
                bases (t/members (:env ctx) (eff ctx base))]
            (t/with-assumption
             (apply t/union (map #(append-to-vectors ctx base bases %) members))
             (t/assumption tail))))))))

(defn- opaque-apply-result [target]
  (if (and (= :unknown (:t target)) (not (t/assumption target))
           (= :missing-extern-var (:reason (t/unknown-source target))))
    (located-unknown-result target)
    t/unknown))

(defn- apply-result [ctx node nodes inputs]
  (let [[f & args] nodes]
    (if (empty? args)
      (do (when (and f (not inputs)) (infer ctx f))
          (report! ctx node "TSP2554" "apply expects a function and a final sequence argument")
          t/unknown)
      (let [prefix (vec (butlast args))
            tail (last args)
            constructor (core-callback-head ctx f apply-constructors)
            constructor (cond
                          (= 'mapcat constructor) (when (proofs/stable-mapcat? ctx) constructor)
                          (= 'pmap constructor) (when (proofs/stable-pmap? ctx) constructor)
                          (or (#{'concat 'trampoline 'swap! 'swap-vals! 'atom 'set-validator!} constructor) (reduction-arities constructor) (builtins/partition-heads constructor))
                          (when (proofs/stable-collection-callable? ctx (symbol "clojure.core" (name constructor))) constructor)
                          :else constructor)
            {:keys [callback-node index in-tail?]} (when-not inputs (apply-contextual-callback ctx constructor prefix tail))
            infer-arg #(if (identical? callback-node %) (t/prim :fn) (infer ctx %))
            stages (when (and (not inputs) (= :vector (:op tail))
                              (empty? (:directives tail)) (not (env/tag-node tail))
                              (or (core-callback-head ctx f #{'comp})
                                  (and (= :sym (:op f)) (contains? (:locals ctx) (:val f))
                                       (comp-constructor? (first (:arities (local-type ctx (:val f))))))))
                     (composition-inputs ctx (into prefix (:children tail))))
            prefix-types (cond
                           inputs (subvec (vec inputs) 1 (dec (count inputs)))
                           stages (subvec stages 0 (count prefix))
                           :else (mapv infer-arg prefix))
            tail-type (cond
                        inputs (last inputs)
                        stages (record! ctx tail (constructed-vector ctx (subvec stages (count prefix))))
                        in-tail?
                        (record! ctx tail (constructed-vector ctx (mapv infer-arg (:children tail))))
                        :else (infer ctx tail))
            tail-members (mapv #(or (map-entry-sequence %) %) (t/members (:env ctx) (eff ctx tail-type)))
            spreads (spread-tail-types ctx tail tail-members)
            known-spreads (finite-spreads ctx spreads tail-members)
            exact? (some? known-spreads)
            overlap (when exact? (set-overlap-head ctx f))
            selector (core-callback-head ctx f #{'min-key 'max-key})
            positional-index (when exact? (positional-callback-index ctx f))
            entry-index (when exact? (entry-callback-index ctx f))
            unary-refiner (when exact? (core-callback-refiner ctx f))
            callback? (and (not inputs) exact? (callback-node? ctx f))
            individual-context (fn [items] (direct-callback-context (into prefix-types items) false))
            shared-context (when (and callback? (next known-spreads) (apply distinct? (map count known-spreads)))
                             {:t :fn :arities (into [] (mapcat (comp :arities individual-context)) known-spreads)})
            spread-context (fn [items] (or shared-context (individual-context items)))
            ftype (when-not callback?
                    (let [type (t/resolve-t (:env ctx) (if inputs (first inputs) (infer ctx f)))]
                      (or (referenced-var-value ctx f type) type)))
            shape (call-shape ftype)
            candidates (when-not exact? (spread-call-candidates ctx shape (count prefix) tail-members spreads))
            conj-vector (when-not exact? (spread-conj-vector ctx shape prefix-types tail-type tail-members))
            merged-maps (when (= 'merge constructor) (merge-spread-maps ctx prefix-types tail-type))
            invalid-tail (invalid-seq-source ctx tail-type)
            contextual-callback? (and callback-node exact? (not invalid-tail)
                                      (not-any? #{t/never} (conj prefix-types tail-type)))
            prefix-types (if (and callback-node (not contextual-callback?))
                           (let [type (infer ctx callback-node)]
                             (if in-tail? prefix-types (assoc prefix-types index type)))
                           prefix-types)]
        (cond
          (some #(= :never (:t %)) (into [ftype tail-type] prefix-types))
          (do (when callback? (infer ctx f (some-> (first known-spreads) spread-context)))
              t/never)

          invalid-tail
          (do (report! ctx tail "TSP2345" (str "apply cannot spread " (t/show invalid-tail)))
              t/unknown)

          merged-maps merged-maps
          conj-vector conj-vector

          exact?
          (let [label (str "apply " (parse/unparse f))]
            (apply t/union
                   (map
                    (fn [items]
                      (let [ty (if callback?
                                 (t/resolve-t (:env ctx) (infer ctx f (spread-context items)))
                                 ftype)
                            types (into prefix-types items)
                            types (cond
                                    (and (= 'trampoline constructor) contextual-callback?)
                                    (assoc types 0 (infer ctx callback-node (direct-callback-context (subvec types 1) false)))
                                    (and (#{'set-validator! 'sorted-map-by 'sorted-set-by} constructor) contextual-callback?)
                                    (assoc types index contextual-operation-type)
                                    :else types)
                            nodes (into prefix (spread-tail-nodes tail items))]
                        (cond
                          (= :never (:t ty)) t/never
                          (= 'vector constructor) (constructed-vector ctx types)
                          (= 'list constructor) (constructed-list ctx types)
                          (#{'hash-map 'array-map} constructor) (constructed-map ctx node label types nil constructor)
                          (#{'hash-set 'sorted-set 'sorted-map 'sorted-map-by 'sorted-set-by} constructor)
                          (indirect-constructor ctx node constructor nodes types)
                          (= 'merge constructor) (merge-input-types ctx types nodes)
                          (= 'concat constructor) (checked-concat ctx nodes types)
                          (builtins/partition-heads constructor) (partition-call ctx node constructor nodes types)
                          (#{'map 'pmap 'mapcat} constructor)
                          (apply-map-sequences ctx node constructor label nodes types contextual-callback?)
                          (and (= 'atom constructor) contextual-callback?)
                          (atom-operation ctx node constructor nodes (assoc types index contextual-operation-type))
                          (and (#{'swap! 'swap-vals!} constructor) contextual-callback?)
                          (swap-result ctx node constructor nodes types)
                          (and (reduction-arities constructor) contextual-callback?)
                          (let [arities (reduction-arities constructor)]
                            (if (some #{(count types)} arities)
                              (reduction-call ctx constructor callback-node nodes types)
                              (do (infer-unused-callback ctx callback-node)
                                  (apply-arity! ctx node label arities (count types)))))
                          (= 'juxt constructor)
                          (if (seq types)
                            (juxt-type (mapv #(checked-call-target ctx 'juxt %1 %2) nodes types))
                            (apply-arity! ctx node label ["1+"] 0))
                          (= 'merge-with constructor) (apply-merge-with ctx node label nodes types contextual-callback?)
                          (#{'update 'update-in} constructor)
                          (apply-update ctx node label nodes types (= 'update-in constructor) contextual-callback?)
                          (= 'assoc constructor) (assoc-call ctx node label nodes types)
                          (= 'assoc-in constructor) (apply-assoc-in ctx node label nodes types)
                          (= 'get-in constructor) (apply-get-in ctx node label nodes types)
                          (= 'conj constructor)
                          (conj-input-types ctx (first nodes) (first types) (rest nodes) (rest types))
                          (= 'dissoc constructor) (dissoc-call ctx node label nodes types)
                          overlap (set-overlap-result ctx node overlap nodes types)
                          selector (checked-key-selection ctx node selector label nodes types)
                          (or (some? positional-index) (some? entry-index))
                          (if (= 1 (count types))
                            (if (some? positional-index)
                              (or (checked-sequence-position ctx (first nodes) label (first types) positional-index)
                                  t/unknown)
                              (checked-entry-position ctx (first nodes) label (first types) entry-index))
                            (apply-arity! ctx node label [1] (count types)))
                          (or (= :all (:t ty)) (seq (:arities ty)) (return-type-without-arity ty))
                          (let [result (call-fn ctx node label ty nodes types)]
                            (cond
                              (= 'str constructor) (bounded-str-result ctx types result)
                              (= 'format constructor) (checked-format-result ctx node nodes types result)
                              (and unary-refiner (= 1 (count types)))
                              (refine-unary-result ctx (first types) result unary-refiner)
                              :else result))
                          :else
                          (or (callable-data-result ctx node f label ty nodes types)
                              (do (when-not (= :any (:t ty)) (check-composable! ctx f ty "apply"))
                                  (opaque-apply-result ty))))))
                    known-spreads)))

          (and (= 'concat constructor) (every? #(#{:coll :nil} (:t %)) tail-members))
          (concatenated-spread ctx prefix prefix-types tail tail-type tail-members)

          (and (= 'vector constructor) (every? spread-seqable? tail-members))
          (let [base (constructed-vector ctx prefix-types)]
            (t/with-assumption
             (apply t/union (map #(append-to-vectors ctx base [base] %) tail-members))
             (t/assumption tail-type)))

          (and (= 'juxt constructor) (every? #(#{:coll :nil} (:t %)) tail-members))
          (spread-juxt-type ctx prefix prefix-types tail tail-type)

          (and (= 'sorted-map-by constructor) (seq prefix))
          (sorted-map-by-result ctx node (str "apply " (parse/unparse f)) (first prefix) prefix-types false)

          (and (nil? candidates) (impossible-spread-arity? ctx shape (count prefix) tail-members spreads))
          (do (report! ctx tail "TSP2554" (str "apply " (parse/unparse f) " has no arity for the possible argument counts"))
              t/unknown)

          candidates
          (let [label (str "apply " (parse/unparse f))
                element-node {:op :spread :pos (:pos tail) :synthetic true
                              :display (str "element of " (parse/unparse tail))}
                ;; A representative call without a prefix cannot specialize a
                ;; map edit for an arbitrarily positioned spread element.
                general (if (seq prefix) shape (update shape :arities #(mapv (fn [a] (dissoc a :map-edits)) %)))]
            (t/with-assumption
             (apply t/union
                    (for [{:keys [items exact?]} candidates]
                      (let [nodes (if exact? (spread-tail-nodes tail items) (repeat (count items) element-node))
                            nodes (into prefix nodes)
                            types (into prefix-types items)]
                        (if selector
                          (checked-key-selection ctx node (when exact? selector) label nodes types)
                          (call-fn (cond-> ctx (not exact?) (assoc ::representative-spread? true))
                                   node label (if exact? shape general) nodes types)))))
             (t/assumption tail-type)))

          :else
          (let [short-tail (short-spread-message ctx f shape (count prefix) tail-members spreads)]
            ;; A typed input may allow zero elements even if the function needs one.
            ;; Derived sequences can lose length facts, so keep those checks strict-only
            ;; for variadic functions with no element constraints.
            (when (or (:strict (:opts ctx)) (checkable-spread-contract? ftype (count prefix))
                      (and short-tail (= :sym (:op tail)) (contains? (:params ctx) (:val tail))))
              (report! ctx tail "TSP410-01"
                       (or short-tail "apply cannot verify the length or positions of the final argument")
                       :severity (if (:strict (:opts ctx)) :error :warning) :reasons #{:apply-tail}))
            (or (some-> (return-type-without-arity ftype)
                        (t/with-assumption (t/assumption tail-type)))
                (opaque-apply-result ftype))))))))

(defmethod special 'apply [ctx node _]
  (apply-result ctx node (args-of node) nil))

(defn- prefixed-sequence [ctx prefix source]
  (let [size (count prefix)]
    (apply t/union
           (for [member (t/members (:env ctx) source)
                 :let [member (or (map-entry-sequence member) member)
                       [lo hi] (sequence-member-bounds member)
                       known-tail (when-not (or (:platform member) (t/assumption member))
                                    (sequence-prefix-items member))
                       tail-items (or (:items member)
                                      (when (and (= lo hi) (<= lo 64))
                                        (into (or known-tail [])
                                              (repeat (- lo (count known-tail)) (member-element member)))))
                       items (when tail-items (into prefix tail-items))
                       prefix-items (when-not items
                                      (let [front (if (<= size sequence-prefix-limit)
                                                    prefix
                                                    (append-sequence-prefix [] prefix))]
                                        (append-sequence-prefix front known-tail)))
                       element (if items (apply t/union items)
                                   (apply t/union (member-element member) prefix))]]
             (cond-> (length/with-bounds (coll-of :seq element) (+' size lo) (when hi (+' size hi)))
               items (assoc :items items)
               prefix-items (assoc :prefix-items prefix-items)
               (and (= 1 size) (= :nil (:t member)))
               (assoc :jvm-class "clojure.lang.PersistentList")
               (or (> size 1) (and (not (:platform member))
                                   (#{:coll :map :map-of :lit} (:t member))))
               (assoc :jvm-class "clojure.lang.Cons"))))))

(defn- check-prefixed-sequence [ctx node head args types]
  (let [cons? (= 'cons head)]
    (cond
      (if cons? (not= 2 (count types)) (empty? types))
      (do (report! ctx node "TSP2554"
                   (str head (if cons? " expects two arguments" " expects at least one argument")))
          t/unknown)

      (some #{t/never} types) t/never
      :else
      (let [tail (peek args)
            source (peek types)
            prefix (mapv #(dissoc % :fresh) (pop types))]
        (if (report-invalid-sequence-args! ctx head [tail] [source])
          t/unknown
          (t/with-assumption
           (if (empty? prefix)
             (sequence-tail ctx source 0 true)
             (prefixed-sequence ctx prefix source))
           (some t/assumption types)))))))

(doseq [head '[cons list*]]
  (defmethod special head [ctx node _]
    (let [args (args-of node)]
      (check-prefixed-sequence ctx node head args (mapv #(eff ctx (infer ctx %)) args)))))

(defn- lazy-sequence-body [ctx head forms unused?]
  (let [body (eff ctx (infer-body (thunk-body ctx) forms))
        bad (invalid-seq-source ctx body)]
    (lazy-seq-shape
     (cond
       bad (do (when-not unused?
                 (report! ctx (last forms) "TSP2345" (str head " cannot realize a sequence from " (t/show bad))))
               (coll-of :seq t/unknown))
       (= t/never body) (coll-of :seq t/never)
       :else (sequence-tail ctx body 0 false)))))

(defmethod special 'lazy-seq [ctx node head]
  (lazy-sequence-body ctx head (args-of node) false))

(defn- lazy-probe-write? [ctx node part]
  (when (and (::lazy-probe ctx) (some #(identical? node %) (::probe-args ctx))
             (= 'reset! (proofs/builtin-head ctx part)))
    (let [[flag value & more] (args-of part)]
      (and (empty? more) (true? (:val value)) (= :sym (:op flag))
           (identical? (::lazy-probe ctx) (get-in ctx [:binding-ids (:val flag)]))))))

(defn- with-lazy-demand [ctx arg n]
  (if (and (= :list (:op arg)) (= 'lazy-cat (proofs/builtin-head ctx arg)))
    (assoc ctx ::lazy-demand [arg n])
    ctx))

(defmethod special 'lazy-cat [ctx node head]
  ;; Each argument has its own zero-argument lazy-seq body, including
  ;; its own recur target and reachability after a throw.
  (let [args (args-of node)
        stable? (proofs/stable-collection-callable? ctx 'clojure.core/concat)
        [target demand] (::lazy-demand ctx)
        limit (when (and stable? (identical? target node)) demand)
        ;; A probe needs at least one guaranteed element before the write.
        needed (or limit (when (and stable? (::lazy-probe ctx)) 1))
        parts (loop [[arg & more] args, remaining needed, parts []]
                (if arg
                  (let [unused? (and (= 0 remaining) (or limit (lazy-probe-write? ctx node arg)))
                        part (lazy-sequence-body ctx head [arg] unused?)
                        lower (when remaining
                                (reduce min remaining
                                        (map (comp first sequence-member-bounds) (t/members (:env ctx) part))))]
                    (recur more (when remaining (- remaining lower)) (conj parts part)))
                  parts))]
    (if stable?
      (checked-concat ctx args parts)
      t/unknown)))

(doseq [[h i] {'first 0 'second 1}]
  (defmethod special h [ctx node _]
    (if (proofs/stable-collection-callable? ctx (sequence-position-var i))
      (if-let [source (unary-sequence-source (with-lazy-demand ctx (first (args-of node)) (inc i)) node h)]
        (if (= t/never source) t/never (sequence-position-type ctx source i))
        t/unknown)
      (if (some #{t/never} (mapv #(infer ctx %) (args-of node))) t/never t/unknown))))

(defmethod special 'key [ctx node _]
  (entry-access ctx node 'key 0))

(defmethod special 'val [ctx node _]
  (entry-access ctx node 'val 1))

(doseq [operator (keys builtins/composed-sequence-readers)
        :let [head (symbol (name operator))]]
  (defmethod special head [ctx node _]
    (if-let [source (unary-sequence-source ctx node head)]
      (composed-sequence-result ctx (first (args-of node)) operator source)
      t/unknown)))
