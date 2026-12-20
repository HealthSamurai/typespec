(in-ns 'typespec.check)

(defn- set-spec-plan [values]
  ;; A set used as a predicate returns the member itself. Both nil and
  ;; false fail, even if present. Avoid numeric representation changes.
  (when (and (<= (count values) 64)
             (every? #(or (keyword? %) (string? %) (boolean? %) (nil? %)) values))
    [:or (mapv #(vector :equal %) (filter identity values))]))

(defn- core-spec-plan [ctx operator]
  (when (and operator (proofs/stable-collection-callable? ctx operator)
             (not= :extern (get-in ctx [:env :vars operator :source])))
    (if (= 'clojure.core/any? operator) [:constant true] (guards/unary-type-test operator))))

(defn- safe-spec-stages? [[op arg] numeric?]
  ;; A sign test can throw on non-numbers. Only use it after a stage
  ;; which already rejected every non-numeric value.
  (case op
    (:numeric-sign :floating-kind) numeric?
    :tuple-items (every? #(safe-spec-stages? % false) arg)
    :or (every? #(safe-spec-stages? % numeric?) arg)
    :and (loop [stages (seq arg) numeric? numeric?]
           (if-let [[kind pred :as stage] (first stages)]
             (when (safe-spec-stages? stage numeric?)
               (recur (next stages)
                      (or numeric? (#{:integer :floating :exact-number :fixed-range} kind)
                          (and (= kind :predicate)
                               (#{'clojure.core/number? 'clojure.core/int? 'clojure.core/nat-int?
                                  'clojure.core/pos-int? 'clojure.core/neg-int?} pred)))))
             true))
    true))

(defn- valid-spec-element [stage]
  [:and [stage [:not [:equal conform/invalid-key]]]])

(defn- keys-spec-plan [env args named guard?]
  (let [shape (t/parse-type {:spec? true :fail (constantly nil)}
                            (cons 'clojure.spec.alpha/keys args))
        rows (t/members env shape)]
    (when (and (not (::t/unchecked-contract (meta shape)))
               (every? #(= :map (:t %)) rows))
      (let [refs (merge (:req (first rows)) (:opt (first rows)))
            fields (update-vals refs #(named (:name %)))
            ;; s/keys looks up every additional qualified key in the registry.
            extra (memoize
                   (fn [k]
                     (when (and (qualified-keyword? k)
                                (or (get-in env [:specs k]) (env/runtime-spec-mutation env k)))
                       (let [stage (named k)]
                         (if (and stage (safe-spec-stages? stage false)) stage [:opaque])))))
            stage-for #(or (get fields %) (extra %))
            field-plan (fn [k]
                         (when-let [stage (stage-for k)]
                           (if (= [:opaque] stage) stage (valid-spec-element stage))))]
        (when (every? #(and % (safe-spec-stages? % false)) (vals fields))
          ;; A persisted guard cannot hold the registry resolver or its environment.
          (let [checks (cond-> {:fields (update-vals fields valid-spec-element)}
                         (not guard?) (assoc :extra-plan field-plan))]
            (with-meta
              [:and [[:predicate 'clojure.core/map?]
                     [:or (mapv (fn [row]
                                  [:spec-keys (assoc checks :required (:req row))])
                                rows)]]]
              (cond-> {::spec-output :keys} (not guard?) (assoc ::field-plan stage-for)))))))))

(defmethod guards/split-collection-spec :spec-coll [[_ template kind-test element] env member run]
  (let [map? (#{:map :map-of} (:t member))
        coll? (= :coll (:t member))
        [accepted rejected] (if (and (or map? coll?) (nil? (:kind template)))
                              [member t/never]
                              (run kind-test member))
        source (cond map? (or (map-entry-sequence member) {:t :coll :of t/unknown})
                     coll? member
                     :else {:t :coll :kind (:kind template) :of t/unknown})
        counted (guards/counted-status member)
        ;; Spec compares :count with bounded-count. Uncounted sequences
        ;; can have more elements than the requested count.
        limit (:counted-max template)
        exact (when (= :counted counted) limit)
        [lo hi] (length/intersect [(length/bounds source) (length/bounds template) [0 exact]])
        distinct? (:distinct? template)
        items (:items source)]
    (if (or (= t/never accepted) (and hi (> lo hi)) (length/repeated-item? source template))
      [t/never member]
      (let [bounded (cond-> (length/with-bounds source lo hi)
                      (and (:kind template)
                           (not (and (= :sequential (:kind template)) (#{:seq :vector} (:kind source)))))
                      (assoc :kind (:kind template))
                      distinct? (assoc :distinct? true))
            split #(run element %)
            ;; A set with exactly as many members as possible literal
            ;; values must contain each of those values.
            literals (when (and (= :set (:kind source)) (= lo hi) (<= lo 64))
                       (t/members env (:of source)))
            [pass fail] (cond
                          map? (every-map-parts env split member)
                          (and literals (= lo (count literals)) (every? finite-value? literals))
                          (let [[yes no] (every-vector-parts split (assoc bounded :items (vec literals)))]
                            [(some-> yes (dissoc :items)) no])
                          :else (every-vector-parts split bounded))
            distinct-known? (or (not distinct?) map? (= :set (:kind source)) (:distinct? source)
                                (and hi (<= hi 1)) (and items (every? finite-value? items)))
            certain? (and (= t/never rejected) (nil? fail) distinct-known?
                          (= [lo hi] (length/bounds source))
                          (or (nil? limit) (not= :unknown counted)
                              (and hi (<= hi limit))))]
        [(or pass t/never) (if certain? t/never member)]))))

(defn- collection-spec-plan [env context options stage]
  (let [opts (t/spec-option-map options)
        kind (if-let [k (:kind opts)] (t/core-name context k) 'coll?)
        operator (when kind (symbol "clojure.core" (name kind)))
        kind-test (case kind
                    list? [:class "clojure.lang.IPersistentList"]
                    sequential? [:class "clojure.lang.Sequential"]
                    (guards/unary-type-test operator))
        target (:into opts)]
    (when (and stage (safe-spec-stages? stage false) opts kind-test
               (#{'coll? 'vector? 'set? 'seq? 'list? 'sequential?} kind)
               (every? #{:kind :into :min-count :max-count :count :distinct} (keys opts))
               (or (nil? (:distinct opts)) (boolean? (:distinct opts)))
               (or (nil? target) (and (or (vector? target) (set? target)) (empty? target)))
               (every? #(proofs/stable-proof-var? env %) [operator 'clojure.core/bounded-count 'clojure.core/distinct?]))
      (let [form (list 'clojure.spec.alpha/coll-of 'clojure.core/any? opts)
            template (t/parse-type (assoc context :fail (constantly nil) :spec? true) form)
            element (valid-spec-element stage)]
        (when (= :coll (:t template))
          (with-meta [:spec-coll template kind-test element]
            {::spec-output :collection ::element-plan stage ::into target}))))))

(defmethod guards/split-collection-spec :spec-map [[_ template entry-plan] env member run]
  (let [[accepted rejected] (run [:predicate 'clojure.core/map?] member)
        shape (if (#{:map :map-of} (:t accepted))
                accepted
                {:t :map-of :k t/unknown :v t/unknown})
        original (if (= :map (:t shape)) (t/map-length shape) shape)
        bounded (or (t/refine-count-bounds shape (length/bounds template)) shape)]
    (if (or (= t/never accepted) (= t/never bounded))
      [t/never member]
      (let [[pass fail] (every-map-parts env #(run entry-plan %) bounded)
            certain? (and (= rejected t/never) (nil? fail) (length/subset? original template))]
        [(or pass t/never) (if certain? t/never member)]))))

(defn- dictionary-spec-plan [env context options key-stage value-stage]
  (let [{:keys [kind into conform-keys] :as opts} (t/spec-option-map options)]
    (when (and opts key-stage value-stage
               (every? #(safe-spec-stages? % false) [key-stage value-stage])
               (every? #{:kind :into :count :min-count :max-count :conform-keys} (keys opts))
               (or (nil? kind) (= 'map? (t/core-name context kind)))
               (or (nil? into) (and (or (map? into) (vector? into)) (empty? into)))
               (or (nil? conform-keys) (boolean? conform-keys))
               (every? #(proofs/stable-proof-var? env %) '[clojure.core/map? clojure.core/bounded-count]))
      (let [form (list 'clojure.spec.alpha/map-of 'clojure.core/any? 'clojure.core/any? opts)
            template (t/parse-type (assoc context :fail (constantly nil) :spec? true) form)
            entry [:tuple-items (mapv valid-spec-element [key-stage value-stage])]]
        (when (= :map-of (:t template))
          (with-meta [:spec-map template entry]
            {::spec-output :dictionary ::into into
             ::key-stage (when (or conform-keys (vector? into)) key-stage)
             ::value-stage value-stage}))))))

(defn- integer-range-plan [ctx context bounds]
  (when (and (= 2 (count bounds)) (not (:guards-disabled? ctx)) (not (::opaque-root-redefs? ctx))
             (every? #(proofs/stable-proof-var? (:env ctx) %)
                     '[clojure.spec.alpha/int-in-range? clojure.core/int? clojure.core/<= clojure.core/<]))
    (let [scope (or context (assoc (:file ctx) :locals (:locals ctx)))
          bound (fn [node]
                  (when (and (empty? (:directives node)) (not (env/tag-node node)))
                    (case (:op node)
                      :num (:val node)
                      :sym (let [ty (if-let [local (plain-local ctx node)]
                                      (local-type ctx local)
                                      (when-let [sym (proofs/guard-symbol ctx node)]
                                        (let [{:keys [literal-root constant]}
                                              (env/stable-var-initializer (:env ctx) sym)]
                                          (or literal-root (:type constant)))))]
                             (when (and (= :lit (:t ty)) (not (:platform ty)) (not (t/assumption ty)))
                               (:val ty)))
                      nil)))
          values (if context bounds (mapv bound bounds))]
      (when-let [target (t/int-range-spec-type scope (cons 'clojure.spec.alpha/int-in values))]
        (if (= target t/never) [:constant false] [:fixed-range target])))))

(defn- compile-spec-test [ctx spec]
  ;; Validation tests the original input. Only conform needs output tags.
  (let [env (:env ctx)
        remaining (volatile! 64)]
    (letfn [(named [key seen]
              (let [{:keys [spec-form spec-context declarations]} (get-in env [:specs key])]
                (when (and spec-context (not declarations) (not (seen key))
                           (not (get-in env [:validation-specs key]))
                           (not (env/runtime-spec-mutation env key)))
                  (plan spec-context spec-form (conj seen key)))))
            (compound [context head args seen]
              (when (and head (proofs/stable-proof-var? env head) (<= (count args) @remaining)
                         (or (seq args) (= head 'clojure.spec.alpha/keys)))
                (case head
                  clojure.spec.alpha/int-in (integer-range-plan ctx context args)
                  clojure.spec.alpha/merge
                  (when (proofs/stable-proof-var? env 'clojure.core/merge)
                    ;; Every s/keys validates the original map. Each output
                    ;; contains all input keys, so the last one wins on merge.
                    (let [stages (mapv #(plan context % seen) args)]
                      (when (every? #(= :keys (::spec-output (meta %))) stages)
                        (with-meta [:and stages] (meta (peek stages))))))
                  clojure.spec.alpha/map-of
                  (when (next args)
                    (dictionary-spec-plan env (or context (assoc (:file ctx) :locals (:locals ctx)))
                                          (if context (drop 2 args) (mapv parse/node->data (drop 2 args)))
                                          (plan context (first args) seen) (plan context (second args) seen)))
                  clojure.spec.alpha/coll-of
                  (collection-spec-plan env (or context (assoc (:file ctx) :locals (:locals ctx)))
                                        (if context (rest args) (mapv parse/node->data (rest args)))
                                        (plan context (first args) seen))
                  clojure.spec.alpha/keys
                  (when (every? #(proofs/stable-proof-var? env %)
                                '[clojure.core/map? clojure.core/contains? clojure.core/get])
                    (keys-spec-plan env (if context args (mapv parse/node->data args))
                                    #(named % seen) (::guard-spec? ctx)))
                  clojure.spec.alpha/tuple
                  (when (every? #(proofs/stable-proof-var? env %)
                                '[clojure.core/vector? clojure.core/count clojure.core/nth])
                    (let [elements (mapv #(plan context % seen) args)]
                      (when (every? some? elements)
                        (let [valid (mapv valid-spec-element elements)]
                          (with-meta [:and [[:predicate 'clojure.core/vector?] [:count-equal (count args)]
                                            [:tuple-items valid]]]
                            {::spec-output :tuple ::element-plans elements})))))
                  clojure.spec.alpha/or
                  (when (even? (count args))
                    (let [pairs (partition 2 args)
                          tags (mapv (fn [[tag]]
                                       (if context tag (when (= :kw (:op tag)) (:val tag)))) pairs)
                          branches (mapv #(plan context (second %) seen) pairs)]
                      (when (and (every? keyword? tags) (every? some? branches))
                        (with-meta [:or branches] {::spec-output tags}))))
                  clojure.spec.alpha/and
                  (let [stages (mapv #(plan context % seen) args)]
                    ;; A following predicate would see a tagged entry instead of the input.
                    (when (and (every? some? stages) (not-any? (comp ::spec-output meta) (pop stages)))
                      (cond-> [:and stages]
                        (::spec-output (meta (peek stages))) (with-meta {::spec-output :final-stage}))))
                  clojure.spec.alpha/with-gen
                  (when (and (= 2 (count args)) (proofs/stable-proof-var? env 'clojure.spec.alpha/with-gen*))
                    (plan context (first args) seen))
                  clojure.spec.alpha/spec
                  (when (or (= 1 (count args))
                            (and (= 3 (count args))
                                 (= :gen (if context (second args) (:val (second args))))))
                    (plan context (first args) seen))
                  (clojure.spec.alpha/nilable clojure.spec.alpha/nonconforming)
                  (when (= 1 (count args))
                    (when-let [inner (plan context (first args) seen)]
                      (case head
                        clojure.spec.alpha/nilable
                        (cond-> [:or [[:nil true] inner]]
                          (::spec-output (meta inner)) (with-meta {::spec-output [nil nil]}))
                        clojure.spec.alpha/nonconforming (vary-meta inner dissoc ::spec-output))))
                  nil)))
            (plan [context form seen]
              (when-not (neg? (vswap! remaining dec))
                (if context
                  (cond
                    (qualified-keyword? form) (named form seen)
                    (symbol? form) (core-spec-plan ctx (env/referred-core-var context form))
                    (set? form) (set-spec-plan form)
                    (and (seq? form) (symbol? (first form)))
                    (compound context (env/resolve-sym context (first form)) (rest form) seen))
                  (when (and (empty? (:directives form)) (not (env/tag-node form)))
                    (case (:op form)
                      :sym (core-spec-plan ctx (proofs/guard-symbol ctx form))
                      :kw (named (:val form) seen)
                      :set (when-let [members (env/finite-set-member-types env (:file ctx) form)]
                             (set-spec-plan (mapv :val members)))
                      :list (compound nil (proofs/builtin-head ctx form) (rest (:children form)) seen)
                      nil)))))]
      (when-let [result (plan nil spec #{})]
        (when (safe-spec-stages? result false) result)))))

(defn- stable-spec-plan [ctx call spec]
  (when (and (not (:guards-disabled? ctx)) (not (::opaque-root-redefs? ctx))
             (proofs/stable-proof-var? (:env ctx) call)
             (every? #(proofs/stable-proof-var? (:env ctx) %)
                     '[clojure.spec.alpha/conform* clojure.spec.alpha/specize])
             (or (= call 'clojure.spec.alpha/conform)
                 (every? #(proofs/stable-proof-var? (:env ctx) %)
                         '[clojure.spec.alpha/invalid? clojure.core/not])))
    (compile-spec-test ctx spec)))

(defn- spec-predicate-plan [ctx call args]
  (when (#{2 3} (count args))
    (stable-spec-plan ctx call (first args))))

(defn- validation-guard [ctx spec]
  (some-> (stable-spec-plan (assoc ctx ::guard-spec? true) 'clojure.spec.alpha/valid? spec)
          valid-spec-element))

(defn- partial-validation-plan [ctx node]
  (let [[head f & args] (:children node)]
    (when (and (= :list (:op node)) (= 'clojure.core/partial (proofs/guard-symbol ctx head))
               (every? #(and (empty? (:directives %)) (not (env/tag-node %))) [node head f])
               (every? #(proofs/stable-collection-callable? ctx %) '[clojure.core/partial clojure.core/apply]))
      (case (proofs/guard-symbol ctx f)
        clojure.spec.alpha/valid?
        (when (= 1 (count args)) (validation-guard ctx (first args)))
        clojure.spec.alpha/int-in-range? (integer-range-plan ctx nil args)
        nil))))

(defn- split-spec-predicate [ctx plan input]
  ;; A predicate spec conforms to its input. The invalid sentinel therefore
  ;; fails validation even when the predicate itself accepts that keyword.
  (let [env (:env ctx)
        [yes no] (guards/split env plan input)
        parts (map #(invalid-parts ctx %) (t/members env yes))]
    [(apply t/union (keep second parts)) (apply t/union no (keep first parts))]))

(declare ^:private conform-parts)

(defn- conform-collection [ctx plan member]
  (let [stage (::element-plan (meta plan))
        target (::into (meta plan))
        changed? (::spec-output (meta stage))
        convert #(if changed? (first (conform-parts ctx stage %)) %)
        source (or (map-entry-sequence member) member)
        [lo hi] (length/bounds source)
        items (when (:items source) (mapv convert (:items source)))
        element (if items (apply t/union items) (convert (or (:of source) t/unknown)))
        result (cond-> (length/with-bounds {:t :coll :of element :kind (:kind source)} lo hi)
                 items (assoc :items items))]
    (cond
      (= t/never member) member
      ;; Spec realizes ISeq inputs into lists, even for identity predicates.
      (and (nil? target) (= :seq (:kind member)))
      (assoc result :jvm-class (cond (= 0 hi) "clojure.lang.PersistentList$EmptyList"
                                     (pos? lo) "clojure.lang.PersistentList"
                                     :else "clojure.lang.IPersistentList"))
      (and (nil? target) (not changed?)) member
      (vector? target)
      (cond-> (assoc result :kind :vector :jvm-class "clojure.lang.PersistentVector")
        (and (not changed?) (or (:distinct? source) (= :set (:kind source)))) (assoc :distinct? true))
      (or (set? target) (= :set (:kind source)))
      (let [unique (distinct-positions items)
            shape (cond
                    unique (length/with-bounds {:t :coll :kind :set :of (apply t/union unique)}
                                               (count unique) (count unique))
                    (and (not changed?) (or (:distinct? source) (= :set (:kind source))))
                    (length/with-bounds {:t :coll :kind :set :of element} lo hi)
                    :else (set-result ctx (assoc result :kind :vector)))]
        (cond-> shape (set? target) (assoc :jvm-class "clojure.lang.PersistentHashSet")))
      (#{:map :map-of} (:t member)) (t/prim :map)
      :else result)))

(defn- entry-component-change [stage result]
  (let [output (::spec-output (meta stage))]
    (cond
      (or (nil? output) (= t/nil-t result)) :unchanged
      (= :final-stage output) (recur (peek (second stage)) result)
      (vector? output) (if (or (every? keyword? output) (:map-entry? result)) :changed :unknown)
      (= :tuple output) (if (not-any? (comp ::spec-output meta) (::element-plans (meta stage)))
                          :unchanged :unknown)
      :else :unknown)))

(defn- conform-dictionary [ctx plan member]
  (let [{::keys [key-stage value-stage into]} (meta plan)
        key-change (::spec-output (meta key-stage))
        convert (fn [stage ty]
                  (if (and (not= ty t/never) (::spec-output (meta stage)))
                    (first (conform-parts ctx stage ty)) ty))
        row? (= :map (:t member))
        [lo hi] (length/bounds (if row? (t/map-length member) member))]
    (cond
      (= t/never member) member
      (and row? (not key-change) (not (vector? into)))
      (let [fields #(update-vals % (partial convert value-stage))]
        (-> member (update :req fields) (update :opt fields)))
      :else
      (let [entries (if row?
                      (concat (for [[k v] (concat (:req member) (:opt member)) :when (not= t/never v)]
                                [(t/lit k) v])
                              (when-not (:complete-keys? member) [[t/unknown t/unknown]]))
                      [[(:k member) (:v member)]])
            pairs (mapv (fn [[k v]] [(convert key-stage k) (convert value-stage v)]) entries)]
        (if (vector? into)
          ;; Vector destinations receive the conformed tuple, even when
          ;; :conform-keys is false. Map destinations keep raw keys by default.
          (let [items (mapv (fn [[k v]]
                              (let [changes [(entry-component-change key-stage k)
                                             (entry-component-change value-stage v)]]
                                (cond
                                  (some #{:changed} changes)
                                  (assoc (t/tuple-contract [k v]) :jvm-class "clojure.lang.PersistentVector")
                                  (every? #{:unchanged} changes) (t/map-entry-type member k v)
                                  :else (t/tuple-contract [k v])))) pairs)]
            (length/with-bounds {:t :coll :kind :vector :of (apply t/union items)
                                 :jvm-class "clojure.lang.PersistentVector"} lo hi))
          (length/with-bounds {:t :map-of :k (apply t/union (map first pairs))
                               :v (apply t/union (map second pairs))}
                              (if key-change (min 1 lo) lo) hi))))))

(defn- conform-parts [ctx plan input]
  (let [output (::spec-output (meta plan))
        stages (second plan)]
    (case output
      nil (split-spec-predicate ctx plan input)
      :dictionary
      (let [[accepted rejected] (split-spec-predicate ctx plan input)]
        [(apply t/union (map #(conform-dictionary ctx plan %) (t/members (:env ctx) accepted)))
         rejected])
      :collection
      (let [[accepted rejected] (split-spec-predicate ctx plan input)]
        [(apply t/union (map #(conform-collection ctx plan %) (t/members (:env ctx) accepted)))
         rejected])
      :keys
      (let [[accepted rejected] (split-spec-predicate ctx plan input)
            stage-for (::field-plan (meta plan))
            convert (fn [fields]
                      (reduce-kv (fn [out k value]
                                   (let [stage (stage-for k)]
                                     (cond
                                       (= :opaque (first stage)) (assoc out k t/unknown)
                                       (::spec-output (meta stage))
                                       (assoc out k (first (conform-parts ctx stage value)))
                                       :else out)))
                                 fields fields))]
        [(apply t/union
                (for [member (t/members (:env ctx) accepted)]
                  (if (= :map (:t member))
                    (-> member (update :req convert) (update :opt convert))
                    member)))
         rejected])
      :tuple
      (let [[accepted rejected] (split-spec-predicate ctx plan input)
            plans (::element-plans (meta plan))]
        [(apply t/union
                (for [member (t/members (:env ctx) accepted)
                      :when (not= t/never member)]
                  (t/tuple-contract
                   (mapv (fn [i stage]
                           (let [item (get (:items member) i t/unknown)]
                             (if (::spec-output (meta stage))
                               (first (conform-parts ctx stage item))
                               item)))
                         (range) plans))))
         rejected])
      :final-stage
      (let [[passed rejected] (split-spec-predicate ctx [:and (pop stages)] input)
            [result failed] (conform-parts ctx (peek stages) passed)]
        [result (t/union rejected failed)])
      ;; s/or tries the next branch only on values rejected by all earlier ones.
      (loop [remaining input branches (seq (map vector output stages)) outputs []]
        (if (or (= t/never remaining) (empty? branches))
          [(apply t/union outputs) remaining]
          (let [[tag branch] (first branches)
                [value rejected] (conform-parts ctx branch remaining)]
            (recur rejected (next branches)
                   (cond-> outputs
                     (not= t/never value) (conj (if tag (conform/tagged-entry tag value) value))))))))))
