(in-ns 'typespec.check)

;; ---- locals and narrowing ----

(defn- bind [ctx sym ty & {:keys [why hinted param compiler-class declaration binding-path initializer]}]
  (when (and *reference-sites* declaration (not (::highlights *observed-position*)) (selected-editor-node? ctx declaration))
    (vswap! *reference-sites* update :targets conj [:local sym (get-in ctx [:file :file]) (:pos declaration)]))
  (let [ty (if (and (= :ref (:t ty)) (:pos declaration) (not (t/unknown-source ty))
                    (or (not (:quiet ctx)) (::infer-return-provenance ctx))
                    (not (get-in ctx [:env :specs (:name ty)])))
             (unknown-at ctx declaration ty :missing-spec-definition (:name ty))
             ty)
        locals (assoc (:locals ctx) sym ty)
        reasons (:why ctx)
        hints (or (:hinted ctx) #{})
        classes (:compiler-local-classes ctx)
        parameters (or (:params ctx) #{})
        id (cond
             (and (:pos declaration)
                  (or (seq binding-path) (and hinted (:platform ty) (env/tag-node declaration))))
             (LocatedBinding. (:pos declaration) binding-path (::sequence-members declaration))
             initializer initializer
             (and (:pos declaration) (not (:synthetic declaration)) (not (:quiet ctx)))
             (DeclaredBinding. (:pos declaration))
             :else (Object.))
        bound (cond-> (-> (transient (or ctx {}))
                          (assoc! :locals locals)
                          (assoc! :hinted (if hinted (conj hints sym) (disj hints sym)))
                          (assoc! :params (if param (conj parameters sym) (disj parameters sym)))
                          (assoc! :binding-ids (assoc (:binding-ids ctx) sym id)))
                (or why (contains? reasons sym))
                (assoc! :why (if why (assoc reasons sym why) (dissoc reasons sym)))
                (or compiler-class (contains? classes sym))
                (assoc! :compiler-local-classes (if compiler-class (assoc classes sym compiler-class) (dissoc classes sym)))
                (contains? (::compiler-receiver-hints ctx) sym)
                (assoc! ::compiler-receiver-hints (disj (::compiler-receiver-hints ctx) sym))
                (contains? (:projections ctx) sym)
                (assoc! :projections (dissoc (:projections ctx) sym))
                (contains? (:local-transducers ctx) sym)
                (assoc! :local-transducers (dissoc (:local-transducers ctx) sym))
                (contains? (:conditions ctx) sym)
                (assoc! :conditions (dissoc (:conditions ctx) sym))
                (contains? (:contextual-params ctx) sym)
                (assoc! :contextual-params (dissoc (:contextual-params ctx) sym))
                (contains? (:missing-of ctx) sym)
                (assoc! :missing-of (dissoc (:missing-of ctx) sym)))
        bound (if (and (or *definitions* *reference-sites*)
                       (= (get-in ctx [:file :file]) (get-in ctx [:opts ::type-query :file])))
                (let [sites (::binding-sites ctx)]
                  (assoc! bound ::binding-sites (if (and (:pos declaration) (not (:synthetic declaration)))
                                                 (assoc sites sym (:pos declaration))
                                                 (dissoc sites sym))))
                bound)]
    (cond-> (persistent! bound)
      (meta ctx) (with-meta (meta ctx)))))

(defn- plain-local [ctx node]
  (when (and (= :sym (:op node)) (empty? (:directives node))
             (contains? (:locals ctx) (:val node)))
    (:val node)))

(defn- local-type [ctx sym]
  (let [type (get (:locals ctx) sym)
        dependencies (when (and (::conditional-non-nil ctx) (not (:guards-disabled? ctx)))
                       (get (::conditional-non-nil ctx) (get (:binding-ids ctx) sym)))]
    ;; A saved conditional can only yield one of its original branch values.
    (if (and dependencies
             (let [env (assoc (:env ctx) :strict-nil true)
                   satisfies? (if (::requires-truthy? (meta dependencies))
                                #(and (not (t/assumption %))
                                      (or (::t/truthy? %) (and (= :lit (:t %)) (:val %))))
                                #(and (not (t/may-be-nil-leaf? %)) (t/sub? env % t/some-t)))]
               ((if (::any-input? (meta dependencies)) some every?)
                (fn [[local id]]
                  (and (= id (get-in ctx [:binding-ids local]))
                       (every? satisfies? (t/members env (get-in ctx [:locals local])))))
                dependencies)))
      (t/with-assumption (t/non-nil-leaf (t/remove-nil (:env ctx) type)) (t/assumption type))
      type)))

(defn- local-index-pair [ctx source index]
  (when-not (or (env/tag-node source) (env/tag-node index))
    (let [bindings (:binding-ids ctx)
          source-id (get bindings (plain-local ctx source))
          index-id (get bindings (plain-local ctx index))]
      (when (and source-id index-id) [source-id index-id]))))

(defn- binding-snapshot [ctx sym]
  (when-let [id (get (:binding-ids ctx) sym)]
    (let [{:keys [origin path type binding-id]} (get-in ctx [:projections sym])]
      (if (and origin (= id binding-id) (= type (get (:locals ctx) sym)))
        [origin path]
        [id []]))))

(defn- active-condition [ctx local]
  (when-let [{:keys [bindings targets] :as condition} (get-in ctx [:conditions local])]
    (let [stale (remove (fn [[sym id]] (= id (get (:binding-ids ctx) sym))) bindings)]
      (if (empty? stale)
        condition
        (when (every? #(contains? targets (key %)) stale)
          (let [available (into {} (map (fn [sym] [(binding-snapshot ctx sym) sym]))
                                (sort (keys (:binding-ids ctx))))
                aliases (into {} (keep (fn [[sym]]
                                         (when-let [alias (get available (get targets sym))]
                                           [sym alias])))
                              stale)]
            (when (= (count stale) (count aliases))
              (update-in condition [:test :children]
                         (fn [[head & args]]
                           (into [head] (map (fn [arg]
                                               (if-let [alias (get aliases (:val arg))]
                                                 (assoc arg :val alias)
                                                 arg))) args))))))))))

(defn- sequence-position-var [index]
  (if (zero? index) 'clojure.core/first 'clojure.core/second))

(defn- positional-callback-index [ctx node]
  (when (and (= :sym (:op node))
             (empty? (:directives node)) (not (env/tag-node node)))
    (when-some [index (get '{first 0 second 1} (t/core-name (:file ctx) (:val node)))]
      (let [operator (sequence-position-var index)]
        (when (and (= operator (proofs/guard-symbol ctx node)) (proofs/stable-collection-callable? ctx operator))
          index)))))

(def ^:private entry-reader-indices {'clojure.core/key 0 'clojure.core/val 1})

(defn- entry-callback-index [ctx node]
  (when (and (= :sym (:op node))
             (empty? (:directives node)) (not (env/tag-node node)))
    (let [operator (proofs/guard-symbol ctx node)]
      (when-some [index (get entry-reader-indices operator)]
        (when (proofs/stable-collection-callable? ctx operator) index)))))

(defn- stable-empty-test? [ctx]
  (and (not (:guards-disabled? ctx))
       (every? #(proofs/stable-proof-var? (:env ctx) %) env/empty-test-vars)))

(defn- guard-call [ctx node]
  (when (and (not (:guards-disabled? ctx))
             (= :list (:op node))
             (empty? (:directives node)) (not (env/tag-node node)))
    (when-let [summary (guards/summary (:env ctx) (proofs/guard-symbol ctx (first (:children node))))]
      (when (= (inc (:arity summary 1)) (count (:children node)))
        summary))))

(defn- blank-guard? [ctx head]
  (and (= 'clojure.string/blank? head) (not (:guards-disabled? ctx))
       (not (:root-may-change? (get (:var-declarations (:env ctx)) head)))))

(declare ^:private validation-guard)

(defn- guard-compiler [ctx]
  (let [env (:env ctx)
        declarations (:var-declarations env)
        imports (:imports (:file ctx))]
    {:resolve-head
     (fn [node]
       (when (= :list (:op node))
         (let [operator (first (:children node))
               head (proofs/guard-symbol ctx operator)]
           (when (case head
                   clojure.core/empty? (stable-empty-test? ctx)
                   clojure.core/namespace
                   (and (proofs/stable-collection-callable? ctx head)
                        (empty? (:directives node)) (not (env/tag-node node))
                        (empty? (:directives operator)) (not (env/tag-node operator)))
                   (clojure.core/some? clojure.core/= clojure.core/not= clojure.core/not)
                   (proofs/stable-collection-callable? ctx head)
                   clojure.core/if-not (proofs/stable-collection-callable? ctx 'clojure.core/not)
                   clojure.string/blank? (blank-guard? ctx head)
                   true)
             head))))
     :class-name #(when-let [name (t/resolve-class imports %)]
                    (when-let [class (t/load-class name)]
                      (when-not (.isPrimitive ^Class class) name)))
     :membership-values #(membership-values ctx %)
     :valid-predicate #(validation-guard ctx (first %))
     :java-list-empty-call? #(and (= '.isEmpty (proofs/builtin-head ctx %))
                                 (not-any? (fn [operator] (:root-may-change? (get declarations operator)))
                                           ['clojure.core/count 'clojure.core/instance?]))
     :macro? #(and % (or (contains? (:macros env) %)
                         (contains? (:macro-contracts env) %)
                         (core/stdlib-macro? %)))
     :callable? #(contains? (:vars env) %)}))

(defn- remember-projection [ctx sym origin path]
  (assoc-in ctx [:projections sym]
            {:origin origin :path path :type (get (:locals ctx) sym)
             :binding-id (get (:binding-ids ctx) sym)}))

(declare projected-type)

(defn- map-entry-type? [ctx ty]
  (every? :map-entry? (t/members (:env ctx) ty)))

(defn- single-member [ctx ty]
  (let [[member & more] (t/members (:env ctx) (eff ctx ty))]
    (when-not (seq more) member)))

(defn- stable-local-member [ctx node]
  (when-let [local (when-not (env/tag-node node) (plain-local ctx node))]
    (single-member ctx (get-in ctx [:locals local]))))

(defn- stable-selector-value [ctx node]
  (if (literal-node? node)
    (:val node)
    (let [member (stable-local-member ctx node)]
      (when (= :lit (:t member)) (:val member)))))

(defn- stable-lookup-key [ctx node]
  (or (some-> (stable-map-key node) vector)
      (lookup-key-choice (if (literal-node? node)
                           (t/lit (:val node))
                           (stable-local-member ctx node)))))

(defn- nil-lookup-default? [ctx node]
  (or (nil? node)
      (and (= :nil (:op node)) (literal-node? node))
      (= :nil (:t (stable-local-member ctx node)))))

(defn- lookup-index [^Number key]
  ;; Clojure vector and string lookup uses Number.intValue, including wraparound.
  (.intValue key))

(defn- checked-int-index [value]
  (try (int value)
       (catch IllegalArgumentException _ nil)
       (catch ArithmeticException _ nil)))

(defn- nth-lookup-step [ctx node default]
  (let [value (stable-selector-value ctx node)
        index (when (number? value) (checked-int-index value))]
    (when (and index (not (neg? index)) (nil-lookup-default? ctx default))
      (if default {:vector-index index} index))))

(defn- scalar-lookup-step [value]
  (cond
    (nil? value) t/nil-t
    (boolean? value) value
    (integer? value) {:map-key value :vector-index (lookup-index value)}))

(defn- selector-path-step [member]
  (case (:t member)
    :nil t/nil-t
    :lit (or (selector-literal-key member) (scalar-lookup-step (:val member)))
    nil))

(defn- stable-lookup-step [ctx node]
  (or (stable-map-key node)
      (if (literal-node? node)
        (scalar-lookup-step (:val node))
        (selector-path-step (stable-local-member ctx node)))))

(defn- stable-lookup-path [ctx node]
  (when (and (empty? (:directives node)) (not (env/tag-node node)))
    (case (:op node)
      :vector (mapv #(stable-lookup-step ctx %) (:children node))
      :nil []
      (when-let [member (stable-local-member ctx node)]
        (if (= :nil (:t member))
          []
          (when-let [items (:items member)]
            (mapv #(selector-path-step (single-member ctx %)) items)))))))

(defn- optional-position-index [step]
  (or (:vector-index step) (:seq-index step)))

(defn- position-step? [step]
  (or (integer? step) (some? (optional-position-index step))))

(defn- position-step-for? [step member]
  (and (position-step? step)
       (not (and (some? (:map-key step)) (#{:map :map-of} (:t member))))))

(defn- map-projection-key [step]
  (when-not (= t/nil-t step) (or (:map-key step) step)))

(defn- optional-step-presence [member step]
  (when-let [index (optional-position-index step)]
    (when (or (= :vector (:kind member))
              (and (:seq-index step) (#{:seq :sequential} (:kind member))))
      (length/position member index))))

(defn- projected-position [member step]
  (if-let [index (optional-position-index step)]
    (when (#{:present :possible} (optional-step-presence member step))
      (if-let [items (:items member)] (get items index) (:of member)))
    (get (:items member) step)))

(defn- missing-optional-position? [member step]
  (and (optional-position-index step)
       (or (= :nil (:t member)) (= :absent (optional-step-presence member step)))))

(defn- collection-with-position [member index]
  (let [[lo hi] (length/bounds member)]
    (length/with-bounds member (max lo (inc index)) hi)))

(defn- collection-without-position [member index]
  (let [[lo hi] (length/bounds member)]
    (length/with-bounds member lo (if hi (min hi index) index))))

(def ^:private delay-result-step {::delay-result true})

(defn- known-delay-result [member]
  ;; Only an inferred core delay carries its cached payload type.
  (when (and (= :class (:t member)) (= "clojure.lang.Delay" (:name member)))
    (:delay-result member)))

(defn- vector-invocation-index [ctx head argument]
  (when (and (plain-local ctx head) (not (:guards-disabled? ctx)))
    (let [index (stable-selector-value ctx argument)]
      (when (and (integer? index) (<= 0 index Integer/MAX_VALUE))
        (int index)))))

(defn- known-vector-position? [ctx type index]
  (let [members (t/members (:env ctx) (eff ctx type))]
    (and (seq members)
         (every? #(and (= :coll (:t %)) (= :vector (:kind %)) (some? (get (:items %) index)))
                 members))))

(defn- stable-path [ctx node]
  (when (and (empty? (:directives node)) (not (env/tag-node node)))
    (if-let [sym (plain-local ctx node)]
      (let [ty (local-type ctx sym)
            {:keys [origin path type binding-id]} (get-in ctx [:projections sym])]
        (if (and origin (= type ty) (= binding-id (get (:binding-ids ctx) sym)))
          {:origin origin :path path :type (get-in ctx [:origins origin])}
          {:local sym :path [] :type ty}))
      (when (= :list (:op node))
        (let [[head a b default & extra] (:children node)
              h (proofs/builtin-head ctx node)
              lookup-step (when (and (= 'get h) (empty? extra) (nil-lookup-default? ctx default)
                                     (not (:guards-disabled? ctx))
                                     (proofs/stable-proof-var? (:env ctx) 'clojure.core/get))
                            (stable-lookup-step ctx b))
              map-path (when (and (= 'get-in h) (empty? extra) (not (:guards-disabled? ctx))
                                  (proofs/stable-proof-var? (:env ctx) 'clojure.core/get-in))
                         (stable-lookup-path ctx b))
              nth-step (when (and (= 'nth h) (empty? extra)) (nth-lookup-step ctx b default))
              sequence-index (when (and (#{'first 'second} h) a (nil? b))
                               (positional-callback-index ctx head))
              entry-index (when (and (#{'key 'val} h) a (nil? b))
                            (entry-callback-index ctx head))
              vector-index (when (and a (nil? b)) (vector-invocation-index ctx head a))
              [base path] (cond
                            (and (= :kw (:op head)) a (nil? default) (nil-lookup-default? ctx b)) [a [(:val head)]]
                            (some? lookup-step) [a [lookup-step]]
                            (and (some? map-path)
                                 (or (empty? map-path)
                                     (and (nil-lookup-default? ctx default) (every? some? map-path)))) [a map-path]
                            (some? sequence-index) [a [{:seq-index sequence-index}]]
                            (some? entry-index) [a [entry-index]]
                            (some? vector-index) [head [vector-index]]
                            (and (= 'deref h) a (nil? b) (not (:guards-disabled? ctx))
                                 (= 'clojure.core/deref (proofs/guard-symbol ctx head))
                                 (proofs/stable-proof-var? (:env ctx) 'clojure.core/deref))
                            [a [delay-result-step]]
                            nth-step [a [nth-step]])]
          (when-let [p (and base (stable-path ctx base))]
            (when (if (or (integer? (first path)) (= delay-result-step (first path)))
                    (when-let [base-type (projected-type ctx (:type p) (:path p))]
                      (if (some? vector-index)
                        (known-vector-position? ctx base-type vector-index)
                        (and (or (not (#{'key 'val} h)) (map-entry-type? ctx base-type))
                             (projected-type ctx base-type path))))
                    true)
              (update p :path into path))))))))

(defn- track-path [ctx {:keys [local origin path type]}]
  (if origin
    [ctx origin path]
    (let [origin (or (get-in ctx [:binding-ids local]) (Object.))
          ctx (assoc-in ctx [:origins origin] type)]
      [(cond-> ctx local (remember-projection local origin [])) origin path])))

(defn- projected-map-value [ctx member step]
  (let [{:keys [type status]} (lookup-key ctx member (map-projection-key step))]
    (case status
      :req (if (t/nilable? (:env ctx) member) (t/union type t/nil-t) type)
      :opt (t/union type t/nil-t)
      (:nil :absent) t/nil-t
      nil)))

(defn- projected-position-value [member step]
  (if-let [field (projected-position member step)]
    (if (= :possible (optional-step-presence member step)) (t/union field t/nil-t) field)
    (when (missing-optional-position? member step) t/nil-t)))

(defn- projected-type [ctx ty path]
  (reduce (fn [current step]
            (or (cond
                  (= delay-result-step step)
                  (let [values (map known-delay-result (t/members (:env ctx) current))]
                    (when (every? some? values) (apply t/union values)))

                  (position-step? step)
                  (let [values (for [member (t/members (:env ctx) current)]
                                 (if (position-step-for? step member)
                                   (projected-position-value member step)
                                   (projected-map-value ctx member step)))]
                    (when (every? some? values) (apply t/union values)))

                  :else (projected-map-value ctx current step))
                (reduced nil)))
          ty path))

(defn- required-map-projection? [ctx ty path]
  (let [step (peek path)]
    (when (and (seq path) (not= delay-result-step step) (or (:map-key step) (not (position-step? step))))
      (when-let [parent (projected-type ctx ty (pop path))]
        (and (= :req (:status (lookup-key ctx parent (map-projection-key step))))
             (not (t/nilable? (:env ctx) parent)))))))

(defn- refine-origin [ctx {:keys [local origin]} ty]
  (when-not (= :never (:t ty))
    (if origin
      (reduce-kv (fn [c sym {:keys [path type binding-id] :as p}]
                   (if (and (= origin (:origin p))
                            (= binding-id (get (:binding-ids ctx) sym))
                            (= type (get (:locals ctx) sym)))
                     (if-let [narrowed (projected-type c ty path)]
                       (cond-> (-> c (assoc-in [:locals sym] narrowed) (remember-projection sym origin path))
                         (and (get-in c [:why sym]) (t/nilable? (:env c) narrowed)
                              (required-map-projection? c ty path))
                         (update :why dissoc sym))
                       c)
                     c))
                 (assoc-in ctx [:origins origin] ty) (:projections ctx))
      (assoc-in ctx [:locals local] ty))))

(defn- evidence-subject [ctx {:keys [local origin]}]
  (or origin (get-in ctx [:binding-ids local])))

(defn- remember-refinement [before after {:keys [path type local] :as subject} polarity]
  (if-let [site (::test-evidence before)]
    (let [old (or (when type (projected-type before type path)) (get-in before [:locals local]))
          updated (or (when-let [id (:origin subject)] (projected-type after (get-in after [:origins id]) path))
                      (get-in after [:locals local]))]
      (if (and updated (not= old updated))
        (refinements/remember after (evidence-subject before subject) (vec path)
                              (assoc site :branch polarity :type updated))
        after))
    after))

(defn- optional-map-value [env shape key]
  (or (get-in shape [:opt key])
      (when-let [index (:map-index shape)] (or (t/map-of-entry env index key) t/never))
      (when (:complete-keys? shape) t/never)))

(defn- indexed-map-shape [index]
  (t/with-assumption
   (if (= 0 (:max-count index))
     empty-map-shape
     (assoc empty-map-shape :complete-keys? false :map-index (dissoc index :min-count :max-count)))
   (t/assumption index)))

(defn- map-index-domain [shape]
  (when-let [index (:map-index shape)]
    (let [entries (remove #(= t/never (val %)) (concat (:req shape) (:opt shape)))]
      (t/with-assumption
       {:t :map-of
        :k (apply t/union (:k index) (map (comp t/lit key) entries))
        :v (apply t/union (:v index) (map val entries))}
       (t/assumption shape)))))

(defn- position-alternatives [member step descend]
  (if-let [field (projected-position member step)]
    (when-let [children (descend field)]
      (let [index (or (optional-position-index step) step)
            present (for [[leaf rebuild] children]
                      [leaf (if-let [items (:items member)]
                              (fn [part]
                                (let [items (assoc items index (rebuild part))]
                                  (assoc member :items items :of (apply t/union items))))
                              ;; The test only describes this element of a homogeneous collection.
                              (constantly (collection-with-position member index)))])]
        (if (= :possible (optional-step-presence member step))
          (cons [t/nil-t (constantly (collection-without-position member index))] present)
          present)))
    (when (missing-optional-position? member step)
      [[t/nil-t (constantly member)]])))

(defn- lookup-origin-node [ctx node]
  (when (= :list (:op node))
    (let [[head _ key-node] (:children node)]
      (if (= :kw (:op head))
        head
        (case (proofs/builtin-head ctx node)
          get key-node
          get-in (if (= :vector (:op key-node)) (peek (:children key-node)) key-node)
          nil)))))

(defn- path-alternatives
  "Pairs of [leaf type, rebuild]. Each rebuild retains its enclosing map or tuple."
  ([ctx ty path] (path-alternatives ctx ty path false))
  ([ctx ty path presence?] (path-alternatives ctx ty path presence? nil))
  ([ctx ty path presence? lookup]
   (let [budget (volatile! 256)
         env (:env ctx)]
     (letfn [(walk [ty path]
               (let [members (vec (take (inc @budget) (t/members env (eff ctx ty))))]
                 (when (and (seq members) (not (neg? (vswap! budget - (count members)))))
                   (if-let [[step & more] (seq path)]
                     (let [key (map-projection-key step)
                           required (fn [m field]
                                      (when-let [children (walk field more)]
                                        (for [[leaf rebuild] children]
                                          [leaf #(assoc-in m [:req key] (rebuild %))])))
                           optional (fn [m]
                                      (when-let [field (or (optional-map-value env m key)
                                                          ;; An inferred open row can have an unlisted key.
                                                          (when (and (empty? more) (:inferred m) (not (:guards-disabled? ctx))
                                                                     (not (or (:platform m) (:record m)
                                                                              (:java-map-content m)
                                                                              (= 0 (:max-count m)))))
                                                            (let [site (when-not (and (qualified-keyword? key)
                                                                                      (get-in env [:specs key]))
                                                                         (lookup-origin-node ctx lookup))]
                                                              (unknown-map-key-value ctx site key))))]
                                        (if (= t/never field)
                                          [[t/nil-t (constantly m)]]
                                          (when-let [present (required (update m :opt dissoc key) field)]
                                            (cons [t/nil-t (constantly (assoc-in m [:opt key] t/never))]
                                                  present)))))
                           paths (for [m members]
                                   (when-not (or (:java-map-classes m) (:array-length m))
                                     (cond
                                       (= delay-result-step step)
                                       (when-let [result (known-delay-result m)]
                                         (when-let [children (walk result more)]
                                           (for [[leaf rebuild] children]
                                             [leaf #(assoc m :delay-result (rebuild %))])))

                                       (position-step-for? step m)
                                       (position-alternatives m step #(walk % more))

                                       (get-in m [:req key]) (required m (get-in m [:req key]))
                                       (and presence? (= :map (:t m))) (optional m)
                                       (and presence? (= :map-of (:t m))) (optional (indexed-map-shape m))
                                       (and presence? (= :nil (:t m))) [[t/nil-t (constantly m)]])))]
                       (when (every? some? paths)
                         (mapcat identity paths)))
                     (map (fn [member] [member identity]) members)))))]
       (walk ty path)))))

(def ^:private primitive-predicates
  {'string? [:string string?] 'int? [:int int?] 'number? [:number number?]
   'pos-int? [:int pos-int?] 'nat-int? [:int nat-int?] 'neg-int? [:int neg-int?]
   'keyword? [:keyword keyword?] 'map? [:map map?] 'vector? [:vector vector?]
   'set? [:set set?] 'boolean? [:boolean boolean?] 'symbol? [:symbol symbol?]})
