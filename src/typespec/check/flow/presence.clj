(in-ns 'typespec.check)

(defn- join-contexts [base paths]
  (let [paths (vec (remove nil? paths))]
    (case (count paths)
      0 nil
      1 (first paths)
      (let [locals (apply merge-with t/union (map :locals paths))
            base (if (or (seq (::substring-facts base)) (seq (::substring-facts (first paths))))
                   (assoc base ::substring-facts (apply set/intersection (map #(or (::substring-facts %) #{}) paths)))
                   base)]
        (reduce-kv (fn [c sym {:keys [origin path binding-id]}]
                     (if (every? (fn [branch]
                                   (let [entry (get-in branch [:projections sym])]
                                     (and (= [origin path binding-id] ((juxt :origin :path :binding-id) entry))
                                          (= (get-in branch [:locals sym]) (:type entry)))))
                                 paths)
                       (remember-projection c sym origin path)
                       (update c :projections dissoc sym)))
                   (refinements/join (assoc base :locals locals :origins (apply merge-with t/union (map :origins paths))) paths)
                   (:projections base))))))

(defn- computed-presence-contexts [ctx source key-node]
  (when-let [local (when-not (env/tag-node key-node) (plain-local ctx key-node))]
    (let [env (:env ctx)
          keys (finite-map-keys env (eff ctx (get-in ctx [:locals local])))
          subject (when keys (stable-path ctx source))
          source-type (when subject (projected-type ctx (:type subject) (:path subject)))
          maps (when source-type (vec (take (inc map-path-budget) (t/members env source-type))))]
      (when (and (seq maps) (every? #(#{:map :map-of :nil} (:t %)) maps)
                 (<= (* (count keys) (+ (count keys) (count maps))) map-path-budget))
        (let [branches (mapv (fn [key]
                               (when-let [candidate (first (equality-contexts ctx key-node key))]
                                 (or (refine-path candidate source #(presence-parts env key %))
                                     [candidate candidate])))
                             keys)]
          [(join-contexts ctx (map first branches)) (join-contexts ctx (map second branches))])))))

(defn- vector-presence-parts [index member]
  (case (length/position member index)
    :absent [nil member]
    :present [member nil]
    :possible [(collection-with-position member index) (collection-without-position member index)]))

(defn- persistent-lookup-maps? [members]
  (let [maps (remove #(#{:nil :never} (:t %)) members)]
    (and (seq maps)
         (every? (fn [member]
                   (case (:t member)
                     :map-of (not (:java-map-classes member))
                     :map (and (:complete-keys? member)
                               (not (or (:map-index member) (:record member)
                                        (:java-map-classes member) (:jvm-class member))))
                     false))
                 maps))))

(defn- stable-dictionary-key? [type]
  (case (:t type)
    :nil true
    :prim (contains? #{:string :keyword :simple-keyword :qualified-keyword
                       :symbol :simple-symbol :qualified-symbol :boolean :int} (:name type))
    :lit (let [value (:val type)]
           (or (string? value) (keyword? value) (symbol? value) (boolean? value) (integer? value)))
    false))

(defn- stable-get-in-indexing? [ctx]
  (every? #(proofs/stable-collection-callable? ctx %)
          '[clojure.core/get-in clojure.core/get clojure.core/reduce1
            clojure.core/seq clojure.core/first clojure.core/next clojure.core/identical?]))

(defn- single-map-read [ctx node]
  (let [[head a b fallback & extra] (:children node)]
    (when (and a (empty? extra) (nil-lookup-default? ctx fallback))
      (cond
        (= :kw (:op head)) (when (and (not fallback) (nil-lookup-default? ctx b)) [a head])
        (plain-local ctx head) (when (and (not fallback) (nil-lookup-default? ctx b)) [head a])
        b (case (proofs/stable-proof-head ctx node)
            clojure.core/get (when (proofs/stable-collection-callable? ctx 'clojure.core/get) [a b])
            clojure.core/get-in (when (and (= :vector (:op b)) (= 1 (count (:children b)))
                                           (empty? (:directives b)) (not (env/tag-node b))
                                           (stable-get-in-indexing? ctx))
                                  [a (first (:children b))])
            nil)))))

(defn- dictionary-field-path [ctx node]
  (loop [expr node path ()]
    (when (and (empty? (:directives expr)) (not (env/tag-node expr))
               (<= (count path) map-path-budget))
      (if-let [local (plain-local ctx expr)]
        (when (seq path) [local path])
        (when (= :list (:op expr))
          (if-let [[row field] (single-map-read ctx expr)]
            (let [key (stable-map-key field)]
              (when (keyword? key)
                (recur row (conj path key))))
            (let [[_ row fields fallback & extra] (:children expr)]
              (when (and (= :vector (:op fields)) (empty? extra)
                         (empty? (:directives fields)) (not (env/tag-node fields))
                         (nil-lookup-default? ctx fallback)
                         (= 'clojure.core/get-in (proofs/stable-proof-head ctx expr))
                         (stable-get-in-indexing? ctx)
                         (<= 2 (count (:children fields)) map-path-budget))
                (let [keys (mapv stable-map-key (:children fields))]
                  (when (every? keyword? keys)
                    (recur row (into path (rseq keys)))))))))))))

(defn- dictionary-field-id [ctx node]
  ;; Every intermediate lookup must be stable. Keep the full path and
  ;; binding ID so equal field names on different rows cannot share facts.
  (when-not (:enclosing-source-class ctx)
    (when-let [[local path] (dictionary-field-path ctx node)]
      (when-let [id (get (:binding-ids ctx) local)]
        (let [env (:env ctx)]
          (loop [type (eff ctx (local-type ctx local)) [key & more] path]
            (when (and (not (t/assumption type))
                       (every? #(and (#{:map :map-of} (:t %))
                                     (not (or (:record %) (:java-map-classes %) (:jvm-class %))))
                               (t/members env type)))
              (when-let [value (projected-map-value ctx type key)]
                (if more
                  (recur (eff ctx value) more)
                  (when (every? stable-dictionary-key? (t/members env value))
                    [::field id path]))))))))))

(defn- dictionary-index-pair [ctx source key-node]
  (or (local-index-pair ctx source key-node)
      (when (and (= :list (:op key-node)) (not (env/tag-node source)))
        (when-let [id (get (:binding-ids ctx) (plain-local ctx source))]
          (when-let [field (dictionary-field-id ctx key-node)]
            [id field])))))

(defn- stable-dictionary-pair [ctx source key-node]
  (when-not (:guards-disabled? ctx)
    (when-let [bindings (dictionary-index-pair ctx source key-node)]
      (let [env (:env ctx)
            receiver (eff ctx (local-type ctx (:val source)))]
        (when (and (persistent-lookup-maps? (t/members env receiver))
                   (or (= :list (:op key-node))
                       (every? stable-dictionary-key? (t/members env (eff ctx (local-type ctx (:val key-node)))))))
          bindings)))))

(defn- dictionary-key-contexts [ctx source key-node operator]
  (when-let [bindings (stable-dictionary-pair ctx source key-node)]
    (when (proofs/stable-collection-callable? ctx operator)
      [(when-not (contains? (::absent-map-keys ctx) bindings)
         (update ctx ::present-map-keys (fnil conj #{}) bindings))
       (when-not (contains? (::present-map-keys ctx) bindings)
         (update ctx ::absent-map-keys (fnil conj #{}) bindings))])))

(defn- dictionary-read-contexts [ctx node fact]
  ;; Only a read with a nil fallback proves presence. A false result can
  ;; still be a stored false or nil, so leave the other branch alone.
  (when (and (= :list (:op node)) (empty? (:directives node)) (not (env/tag-node node)))
    (let [[source key-node] (single-map-read ctx node)]
      (when-let [pair (and source (stable-dictionary-pair ctx source key-node))]
        [(-> ctx
             (update-in [:locals (:val source)] #(t/remove-nil (:env ctx) %))
             (update ::present-map-keys (fnil conj #{}) pair)
             (update fact (fnil conj #{}) pair))
         ctx]))))

(defn- presence-contexts [ctx source key-node]
  (when-not (:guards-disabled? ctx)
    (if-let [[key] (stable-lookup-key ctx key-node)]
      (let [env (:env ctx)
            index (when (integer? key) (lookup-index key))]
        (refine-path ctx source (fn [member]
                                  (if (and (some? index) (= :vector (:kind member)))
                                    (vector-presence-parts index member)
                                    (presence-parts env key member)))))
      (computed-presence-contexts ctx source key-node))))

(defn- short-circuit-contexts [ctx args branch-contexts and?]
  (let [proceed (if and? first second)
        stop (if and? second first)
        [last-path stopped] (reduce (fn [[active stopped] arg]
                                      (if active
                                        (let [branches (branch-contexts active arg)]
                                          [(proceed branches) (conj stopped (stop branches))])
                                        (reduced [nil stopped])))
                                    [ctx []] args)
        stopped (join-contexts ctx stopped)]
    (if and? [last-path stopped] [stopped last-path])))

(defn- closed-map-keys [ctx source]
  (when (and (#{:sym :map} (:op source)) (empty? (:directives source)) (not (env/tag-node source)))
    (let [{:keys [t req opt complete-keys? map-index record jvm-class] :as source-type}
          (t/resolve-t (:env ctx) (quietly ctx source))
          keys (keys req)]
      (when (and (= :map t) complete-keys? (empty? opt) (not (or map-index record jvm-class))
                 (nil? (t/assumption source-type))
                 (<= (count keys) map-path-budget)
                 (every? #(or (keyword? %) (string? %) (symbol? %)) keys))
        (vec keys)))))

(defn- membership-values [ctx source]
  (when (and (not (:guards-disabled? ctx))
             (not (get-in ctx [:env :var-declarations 'clojure.core/contains? :root-may-change?])))
    (if-let [members (env/finite-set-member-types (:env ctx) (assoc (:file ctx) :locals (:locals ctx)) source)]
      (mapv :val members)
      (closed-map-keys ctx source))))

(defn- membership-contexts [ctx source selector]
  (when (stable-path ctx selector)
    (when-let [values (membership-values ctx source)]
      (short-circuit-contexts ctx values
                              (fn [branch value]
                                (or (equality-contexts branch selector value) [branch branch]))
                              false))))

(defn- logical-contexts [ctx args and?]
  (short-circuit-contexts ctx args narrow and?))

(defn- every-uniform-parts [member [accepted rejected] replace-element]
  (let [[lower upper] (length/bounds member)]
    [(cond
       (= 0 upper) member
       (not= t/never accepted) (replace-element accepted)
       (zero? lower) (length/with-bounds (replace-element t/never) 0 0))
     (when (and (not= 0 upper) (not= t/never rejected)) member)]))

(defn- every-vector-parts [split member]
  (if (:items member)
    (let [parts (mapv split (:items member))
          items (mapv first parts)]
      [(when-not (some #{t/never} items)
         (assoc member :items items :of (apply t/union items)))
       (when-not (every? #(= t/never (second %)) parts) member)])
    (every-uniform-parts member (split (:of member)) #(assoc member :of %))))

(defn- narrowed-map-entry-types [env original entries]
  (if (= t/never entries)
    [t/never t/never]
    (let [pairs (map :items (t/members env entries))
          assumption (t/assumption entries)]
      (if (and (seq pairs) (every? #(= 2 (count %)) pairs))
        [(t/with-assumption (apply t/union (map first pairs)) assumption)
         (t/with-assumption (apply t/union (map second pairs)) assumption)]
        original))))

(defn- every-map-of-parts [env split member]
  (let [key (:k member)
        value (:v member)]
    (every-uniform-parts member (split (t/map-entry-type member key value))
                         (fn [entries]
                           (let [[k v] (narrowed-map-entry-types env [key value] entries)]
                             (assoc member :k k :v v))))))

(defn- every-map-shape-parts [env split member]
  (let [check-fields (fn [fields]
                       (into (or (empty fields) {})
                             (map (fn [[k v]]
                                    [k (if (= t/never v)
                                         [t/never t/never]
                                         (let [key (literal-type k)
                                               [accepted rejected] (split (t/map-entry-type member key v))]
                                           [(second (narrowed-map-entry-types env [key v] accepted)) rejected]))]))
                             fields))
        required (check-fields (:req member))
        optional (check-fields (:opt member))]
    [(when-not (some #(= t/never (first %)) (vals required))
       (assoc member :req (update-vals required first) :opt (update-vals optional first)))
     (when (or (not (:complete-keys? member)) (:map-index member)
               (some #(not= t/never (second %)) (concat (vals required) (vals optional))))
       member)]))

(defn- every-map-parts [env split member]
  (cond
    (= :nil (:t member)) [member nil]
    (and (= :map-of (:t member)) (not (:java-map-classes member)))
    (every-map-of-parts env split member)
    (and (= :map (:t member)) (not (:record member)) (not (:java-map-classes member))
         (<= (+ (count (:req member)) (count (:opt member))) map-path-budget))
    (every-map-shape-parts env split member)
    :else [member member]))

(defn- every-collection-parts [env split member]
  (if (and (= :coll (:t member)) (= :vector (:kind member)))
    (every-vector-parts split member)
    (every-map-parts env split member)))

(defn- split-map-entry-position [split index entry]
  (let [items (:items entry)]
    (mapv #(if (= t/never %) t/never (merge entry (t/tuple (assoc items index %))))
          (split (nth items index)))))

(defn- every-lookup-contexts [ctx head predicate source]
  (when-let [pair (local-index-pair ctx predicate source)]
    (let [env (:env ctx)
          receiver (eff ctx (local-type ctx (:val predicate)))]
      (when (and (persistent-lookup-maps? (t/members env receiver))
                 (every? #(proofs/stable-collection-callable? ctx %)
                         '[clojure.core/every? clojure.core/seq clojure.core/first clojure.core/next]))
        (let [passed (update ctx ::truthy-map-inputs (fnil conj #{}) pair)]
          (if (= 'every? head) [passed ctx] [ctx passed]))))))

(defn- every-collection-contexts [ctx head predicate source]
  (when-not (:guards-disabled? ctx)
    (when-let [split (filter-splitter ctx predicate)]
      (let [[_ map-source & extra] (:children source)
            view (proofs/builtin-head ctx source)
            var-name (when (#{'keys 'vals} view) (proofs/guard-symbol ctx (first (:children source))))
            {:keys [root-may-change? root-rebound?]} (get-in ctx [:env :var-declarations var-name])
            index (when (and map-source (empty? extra) (not (or root-may-change? root-rebound?)))
                    (case var-name clojure.core/keys 0 clojure.core/vals 1 nil))
            parts (if (some? index)
                    (partial every-map-parts (:env ctx) (partial split-map-entry-position split index))
                    (partial every-collection-parts (:env ctx) split))]
        (when-let [branches (refine-path ctx (if (some? index) map-source source) parts)]
          (if (= 'every? head) branches (vec (rseq branches))))))))

(defn- literal-set-guard [node]
  (let [[operator subject & more] (:children node)
        members (:children operator)]
    (when (and (= :list (:op node)) (= :set (:op operator)) subject (empty? more)
               (empty? (:directives node)) (empty? (:directives operator))
               (not (env/tag-node node)) (not (env/tag-node operator))
               (<= (count members) map-path-budget))
      (let [literals (mapv equality-literal-type members)]
        (when (and (every? some? literals) (not-any? (comp number? :val) literals))
          [subject (filter identity (map :val literals))])))))

(defn- literal-map-guard [ctx node]
  (when (and (= :list (:op node)) (empty? (:directives node)) (not (env/tag-node node))
             (not (:guards-disabled? ctx)) (not (::opaque-root-redefs? ctx)))
    (let [[operator subject & more] (:children node)]
      (when (and subject (empty? more) (empty? (:directives operator)) (not (env/tag-node operator)))
        (let [source (if (= :map (:op operator))
                       operator
                       (when-let [name (proofs/guard-symbol ctx operator)]
                         (let [{:keys [collection-initializer constant]} (env/stable-var-initializer (:env ctx) name)]
                           (or (:node collection-initializer)
                               (when (:literal? constant) (:node constant))))))
              entries (:children source)]
          (when (and (= :map (:op source)) (<= (count entries) (* 2 map-path-budget))
                     (every? literal-node? entries))
            (let [pairs (partition 2 entries)
                  keys (mapv (comp :val first) pairs)]
              (when (and (every? keyword? keys) (= (count keys) (count (set keys))))
                [subject (keep (fn [[key value]] (when (:val value) (:val key))) pairs)]))))))))

(defn- literal-lookup-contexts [ctx test]
  (when-let [[subject values] (or (literal-set-guard test) (literal-map-guard ctx test))]
    ;; A lookup can only establish one of the keys with a truthy value.
    (short-circuit-contexts ctx values
                            (fn [active value]
                              (or (equality-contexts active subject value) [active active]))
                            false)))

(def ^:private regex-test-heads '#{re-find re-matches re-seq})

(defn- regex-guard-source [ctx node head]
  (when (and (regex-test-heads head) (= 3 (count (:children node)))
             (not (:guards-disabled? ctx)))
    (nth (:children node) 2)))

(declare ^:private class-instance-operands ^:private optional-test-operand ^:private objects-null-test)

(defn- condition-capture [ctx node]
  (or (when-let [local (when-not (env/tag-node node) (plain-local ctx node))]
        (get-in ctx [:conditions local]))
      (let [head (proofs/builtin-head ctx node)]
        (when (or (primitive-predicates head)
                  (builtins/jvm-type-predicates head)
                  (t/collection-interface-predicates head)
                  (#{'seqable? 'counted?} head)
                  (#{'fn? 'ifn?} head)
                  (guards/exact-number-predicates head)
                  (t/qualification-target head)
                  (blank-guard? ctx head)
                  (guard-call ctx node)
                  (class-instance-operands ctx head (rest (:children node)))
                  (optional-test-operand ctx head (rest (:children node)))
                  (objects-null-test ctx node)
                  (and (= 'count head) (count-source ctx node))
                  (and (= 'peek head) (vector-peek-source ctx node))
                  (regex-guard-source ctx node head)
                  (and (= 'apply head) (applied-predicate ctx node))
                  (literal-set-guard node)
                  (literal-map-guard ctx node)
                  (env/predicate-combination-test (partial proofs/builtin-head ctx) node)
                  (#{'some? 'some 'nil? 'true? 'false? 'seq 'empty? 'boolean 'not 'and 'or '= 'not= 'identical? '< '<= '> '>= 'contains? 'find 'instance? 'integer?
                     'every? 'not-every?
                     'clojure.string/includes? 'clojure.string/starts-with? 'clojure.string/ends-with?
                     'clojure.spec.alpha/valid? 'clojure.spec.alpha/invalid?
                     'clojure.spec.alpha/int-in-range?} head))
          (let [args (rest (:children node))]
            {:test node
             :head head
             :bindings (into {} (for [n (tree-seq (comp seq :children) :children node) :when (= :sym (:op n))]
                                  [(:val n) (get-in ctx [:binding-ids (:val n)])]))
             ;; Only direct operands can be replayed through a surviving alias.
             :targets (when (every? #(or (literal-node? %) (= :sym (:op %))) args)
                        (into {} (keep (fn [arg]
                                         (when-let [sym (when-not (env/tag-node arg) (plain-local ctx arg))]
                                           [sym (binding-snapshot ctx sym)])))
                              args))})))))

(defn- find-call-contexts [ctx node]
  (when (and (= :list (:op node)) (= 'find (proofs/builtin-head ctx node)))
    (let [[_ source key & extra] (:children node)]
      (when (and key (empty? extra))
        (or (presence-contexts ctx source key)
            (dictionary-key-contexts ctx source key 'clojure.core/find))))))

(defn- captured-nilable-contexts [ctx node head? call-contexts]
  (when-let [local (when-not (env/tag-node node) (plain-local ctx node))]
    (let [{:keys [head test]} (active-condition ctx local)]
      (when (head? head)
        (when-let [branches (call-contexts ctx test)]
          (let [env (:env ctx)
                ty (eff ctx (get-in ctx [:locals local]))]
            (mapv (fn [branch type]
                    (when (and branch (not= t/never type))
                      (assoc-in branch [:locals local] type)))
                  branches [(t/remove-nil env ty) (nil-part env ty)])))))))

(defn- find-contexts [ctx node]
  (or (find-call-contexts ctx node)
      (captured-nilable-contexts ctx node #{'find} find-call-contexts)))
