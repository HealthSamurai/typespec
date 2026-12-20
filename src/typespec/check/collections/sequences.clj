(in-ns 'typespec.check)

(defn- set-element-type [element]
  (if (finite-literal-type? element #(or (nil? %) (keyword? %)))
    element
    (widen element)))

(defn- coll-of [kind ty] {:t :coll :kind kind :of (widen (dissoc ty :fresh))})

(defn- set-coll-of [element]
  {:t :coll :kind :set :of (set-element-type (dissoc element :fresh))})

(defn- forget-list-kind [type]
  (if (:list-kind? type)
    (-> type (dissoc :list-kind? :jvm-class) (assoc :kind nil))
    type))

(defn- unsupported-sequence-member
  ([ctx ty] (unsupported-sequence-member ctx ty nil))
  ([ctx ty invalid?]
   (some (fn [member]
           (when (or (and (not (:seqable-element member))
                          (#{:int :double :number :boolean :keyword :symbol :uuid :inst}
                           (:name (if (= :lit (:t member)) (t/lit-prim (:val member)) member))))
                     (and invalid? (invalid? member)))
             member))
         (t/members (:env ctx) ty))))

(defn- report-invalid-sequence-args! [ctx head args sources]
  ;; Some collection operations can use indexed or reducible inputs directly.
  (let [invalid? (case head
                   bounded-count invalid-count-or-seq?
                   (seq rest next last butlast not-empty nthnext nthrest cons list*
                    map pmap filter remove keep keep-indexed map-indexed mapcat
                    take-while drop-while split-with some every? not-every? not-any?
                    concat interleave take-nth partition-by random-sample zipmap)
                   guards/non-seqable-input?
                   nil)
        invalid (keep (fn [[arg source]]
                        (when-let [member (unsupported-sequence-member ctx source invalid?)]
                          [arg member]))
                      (map vector args sources))]
    (doseq [[arg member] invalid]
      (report! ctx arg "TSP2345" (str head " cannot sequence " (t/show member))))
    (boolean (seq invalid))))

(defn- realization-result [ctx node operator args types]
  (let [head (name operator)
        source (last types)]
    (cond
      (not (#{1 2} (count types)))
      (do (report! ctx node "TSP2554" (str head " expects one or two arguments")) t/unknown)

      (some #{t/never} types) t/never
      (not (proofs/stable-collection-callable? ctx operator)) t/unknown
      (report-invalid-sequence-args! ctx head [(last args)] [source]) t/unknown

      :else
      (do
        ;; The bounded arity checks (seq coll) before (pos? n).
        (when (and (= 2 (count types)) (not= 0 (:upper (sequence-summary ctx source))))
          (assignable! ctx (first args) (first types) (t/prim :number)))
        (if (= operator 'clojure.core/dorun) t/nil-t source)))))

(doseq [operator (keys builtins/realization-callables)]
  (defmethod special (symbol (name operator)) [ctx node _]
    (let [args (args-of node)]
      (realization-result ctx node operator args (mapv #(eff ctx (infer ctx %)) args)))))

(defn- unary-sequence-source [ctx node head]
  (let [args (args-of node)]
    (if (= 1 (count args))
      (let [arg (first args)
            source (infer ctx arg)]
        (if-let [bad (invalid-seq-source ctx (eff ctx source))]
          (report! ctx arg "TSP2345" (str head " cannot sequence " (t/show bad)))
          source))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" (str head " expects one argument"))))))

(defn- unordered-collection? [member]
  (or (#{:map :map-of} (:t member))
      (#{:map :set} (or (:kind member) (:name member)))))

(defn- spread-element-type [ctx member]
  (if (array-component member)
    (array-read-type member)
    (elem-type ctx member)))

(defn- spread-tail-types [ctx tail members]
  (let [form (if (= :quote (:op tail)) (first (:children tail)) tail)]
    (if (and (= :list (:op form)) (empty? (:children form)) (empty? (:directives tail)))
      [[]]
      (mapv (fn [member]
              (cond
                (= :nil (:t member)) []
                (:items member) (:items member)
                (:java-list-items member) (:java-list-items member)
                :else (let [[lo hi] (sequence-member-bounds member)]
                        (when (and (= lo hi) (<= lo 64))
                          (vec (repeat lo (spread-element-type ctx member)))))))
            members))))

(declare ^:private spread-seqable?)

(defn- finite-spreads [ctx spreads members]
  (if (every? some? spreads)
    spreads
    (let [choices (map (fn [items member]
                         (if items [items]
                             (when (or (= :coll (:t member))
                                       (and (or (:java-list-elements member) (:java-element-value member))
                                            (spread-seqable? member)))
                               (let [[lo hi] (length/bounds member)
                                     element (spread-element-type ctx member)]
                                 (when (and hi (<= hi 64))
                                   (map #(vec (repeat % element)) (range lo (inc hi))))))))
                       spreads members)]
      (when (every? some? choices)
        (let [spreads (vec (take 65 (mapcat identity choices)))]
          (when (<= (count spreads) 64) spreads))))))

(defn- spread-tail-nodes [tail items]
  (if (and (= :vector (:op tail)) (empty? (:directives tail)) (not (env/tag-node tail))
           (= (count items) (count (:children tail))))
    (:children tail)
    (mapv (fn [i ty]
            (cond-> {:op :spread :pos (:pos tail) :synthetic true
                     :display (str (parse/unparse tail) " at index " i)}
              (= :nil (:t ty)) (assoc :op :nil)
              (and (= :lit (:t ty)) (keyword? (:val ty))) (assoc :op :kw :val (:val ty))))
          (range) items)))

(defn- checkable-spread-contract? [ty prefix-count]
  (or (= :all (:t ty))
      (when-let [arities (seq (:arities ty))]
        (let [variadic (filter :rest arities)]
          (or (some (fn [{:keys [params rest kwargs]}]
                      (or kwargs
                          (some #(not (#{:unknown :any} (:t %)))
                                (cond-> params rest (conj rest)))))
                    arities)
              (empty? variadic)
              (when (some #(not (:rest %)) arities)
                (let [minimum (apply min (map t/arity-minimum variadic))]
                  (some #(empty? (matching-arities ty %)) (range prefix-count minimum)))))))))

(defn- spread-seqable? [ty]
  (case (:t ty)
    (:nil :never :coll :map :map-of) true
    :lit (string? (:val ty))
    :prim (#{:coll :seq :vector :set :map :string} (:name ty))
    :class (some-> (:name ty) t/load-class guards/seqable-class?)
    false))

(defn- spread-length-bounds [ctx member items]
  (cond
    (some? items) [(count items) (count items)]
    (= t/never (spread-element-type ctx member)) [0 0]
    (= :map (:t member)) (length/bounds (t/map-length member))
    :else (sequence-member-bounds member)))

(defn- short-spread-message [ctx f shape prefix-size members spreads]
  (let [arities (:arities shape)]
    (when (and (= :fn (:t shape)) (seq arities) (not-any? :kwargs arities)
               (seq members) (every? spread-seqable? members))
      (let [required (- (apply min (map t/arity-minimum arities)) prefix-size)
            lower (apply min (map #(first (spread-length-bounds ctx %1 %2)) members spreads))]
        (when (< lower required)
          (str "apply " (parse/unparse f) " needs at least " required
               (if (= 1 required) " element" " elements") " in the final argument, "
               (if (zero? lower) "which may be empty" (str "which guarantees only " lower))))))))

(defn- impossible-spread-arity? [ctx shape prefix-size members spreads]
  (let [arities (:arities shape)]
    (and (= :fn (:t shape)) (seq arities) (every? spread-seqable? members)
         (not-any? (fn [[member items]]
                     (let [[lower upper] (spread-length-bounds ctx member items)
                           lower (+ prefix-size lower)
                           upper (when upper (+ prefix-size upper))]
                       (some (fn [arity]
                               (let [minimum (t/arity-minimum arity)]
                                 (and (or (nil? upper) (<= minimum upper))
                                      (or (:rest arity) (:kwargs arity) (<= lower minimum)))))
                             arities)))
                   (map vector members spreads)))))

(defn- spread-call-candidates [ctx shape prefix-size members spreads]
  (let [arities (:arities shape)]
    (when (and (= :fn (:t shape)) (seq arities) (not-any? :kwargs arities)
               (every? spread-seqable? members))
      ;; Above the last fixed arity and every variadic minimum, only
      ;; homogeneous rest parameters are added. One call covers that region.
      (let [limit (max 1 (- (inc (apply max (map t/arity-minimum arities))) prefix-size))]
        (when (<= limit 64)
          (let [choices (map (fn [member items]
                               (if items
                                 [{:items items :exact? true}]
                                 (let [element (spread-element-type ctx member)
                                       [lo hi] (spread-length-bounds ctx member items)
                                       low (min lo limit)
                                       high (min (or hi limit) limit)]
                                   (map (fn [n] {:items (vec (repeat n element))})
                                        (range low (inc high))))))
                             members spreads)
                candidates (vec (take 65 (mapcat identity choices)))]
            (when (and (<= (count candidates) 64)
                       (every? #(seq (matching-arities shape (+ prefix-size (count (:items %)))))
                               candidates))
              candidates)))))))

(defn- apply-arity! [ctx node label expected actual]
  (report! ctx node "TSP2554"
           (str label " expects " (str/join " or " expected) " argument(s), got " actual))
  t/unknown)

(defn- comparator-inputs [ctx [at & args]]
  (when at
    (let [comparison (if (callback-node? ctx at) contextual-operation-type (infer ctx at))]
      (into [comparison] (map #(infer ctx %)) args))))

(defn- check-sorted-comparator! [ctx label at comparison inputs]
  (let [env (:env ctx)
        comparing? (< 1 (count inputs))
        element (apply t/union inputs)
        params [element element]
        comparison (if (::contextual-operation (meta comparison))
                     (if comparing?
                       (infer ctx at (direct-callback-context params false))
                       (infer ctx at))
                     comparison)
        members (t/members env (eff ctx comparison))
        comparator-type (t/with-assumption
                         (apply t/union
                                (map #(if (#{:fn :all} (:t %)) (t/class-type "clojure.lang.AFunction") %) members))
                         (t/assumption comparison))
        contract (t/class-type "java.util.Comparator")]
    (when-not (some #{t/never} (cons comparison inputs))
      (assignable! ctx at comparator-type (if comparing? contract (t/union contract t/nil-t)))
      (when comparing?
        (doseq [member members :when (#{:fn :all} (:t member))]
          (let [ret (apply-type ctx member params at (str label " comparator"))]
            (when (or (= :all (:t member)) (seq (matching-arities member 2)))
              (assignable! ctx at ret (t/union (t/prim :number) (t/prim :boolean))))))))
    comparison))

(defn- sorted-map-by-result [ctx node label at [comparator & pairs :as inputs] fixed?]
  (cond
    (nil? comparator) (apply-arity! ctx node label ["1+"] 0)
    (and fixed? (odd? (count pairs)))
    (do (when (::contextual-operation (meta comparator)) (infer ctx at))
        (report! ctx node "TSP2554" (str label " expects complete key/value pairs")) t/unknown)
    :else
    (let [comparison (check-sorted-comparator! ctx label at comparator (take-nth 2 pairs))]
      (if (or (= t/never comparison) (some #{t/never} inputs))
        t/never
        (with-meta (t/class-type "clojure.lang.PersistentTreeMap") {::t/exact-jvm-class true})))))

(defmethod special 'sorted-map-by [ctx node _]
  (let [args (args-of node)]
    (sorted-map-by-result ctx node "sorted-map-by" (first args) (comparator-inputs ctx args) true)))

(defn- check-collection-target! [ctx node type class-name]
  (let [expected (t/union t/nil-t (t/class-type class-name))]
    (when (= :mismatch (:status (t/sub-result (:env ctx) (eff ctx type) expected)))
      (assignable! ctx node type expected))))

(defn- assoc-call [ctx node label nodes inputs]
  (let [arity (count inputs)]
    (when *key-sources*
      (doseq [key (take-nth 2 (rest nodes))]
        (capture-key-source! ctx (first inputs) key)))
    (cond
      (< arity 3) (apply-arity! ctx node label ["3+"] arity)
      (even? arity) (do (report! ctx node "TSP2554" (str label " expects complete key/value pairs")) t/unknown)
      (some #{t/never} inputs) t/never
      (invalid-sorted-edit? ctx "assoc" (first inputs) (take-nth 2 (rest nodes)) (take-nth 2 (rest inputs))) t/never
      :else (let [target (first inputs)]
              (check-collection-target! ctx (first nodes) target "clojure.lang.Associative")
              (assoc-entries ctx target
                             (map (fn [[key _ :as pair] [kt vt]]
                                    [pair [(quoted-map-key-type key kt) vt]])
                                  (partition 2 (rest nodes)) (partition 2 (rest inputs))))))))

(defn- dissoc-call [ctx node label nodes inputs]
  (cond
    (empty? inputs) (apply-arity! ctx node label ["1+"] 0)
    (some #{t/never} inputs) t/never
    (invalid-sorted-edit? ctx "dissoc" (first inputs) (rest nodes) (rest inputs)) t/never
    :else
    (let [target (first inputs)]
      (when (next inputs)
        (check-collection-target! ctx (first nodes) target "clojure.lang.IPersistentMap"))
      (dissoc-input-types ctx target (rest nodes) (subvec inputs 1)))))

(defn- apply-key-lookup [ctx node label key args]
  (let [[source not-found] args
        not-found (or not-found t/nil-t)
        env (:env ctx)]
    (if-not (#{1 2} (count args))
      (apply-arity! ctx node label [1 2] (count args))
      (t/with-assumption
       (apply t/union
              (for [member (t/read-members env (eff ctx source))]
                (case (:t member)
                  :never t/never
                  (:map :map-of) (read-literal-map-key ctx member key not-found node)
                  (:nil :lit) not-found
                  :coll (case (:kind member)
                          :vector not-found
                          :set (t/union (t/remove-nil env (typed-set-call-result ctx member (t/lit key))) not-found)
                          t/unknown)
                  :prim (if (scalar-primitives (:name member)) not-found t/unknown)
                  :unknown (unknown-lookup-result member not-found)
                  t/unknown)))
       (some t/assumption args)))))

(defn- spread-map-target? [members]
  (every? #(and (not (:record %))
                (or (#{:map :map-of} (:t %)) (= (t/prim :map) (t/strip %))))
          members))

(defn- apply-map-lookup [ctx node label source args]
  (let [[key not-found] args
        not-found (or not-found t/nil-t)
        env (:env ctx)]
    (if-not (#{1 2} (count args))
      (apply-arity! ctx node label [1 2] (count args))
      (t/with-assumption
       (apply t/union
              (for [member (t/members env source)
                    key-member (mapcat expand-boolean (t/members env (eff ctx key)))]
                (cond
                  (and (= :map (:t member)) (#{:lit :nil} (:t key-member)))
                  (read-literal-map-key ctx member (:val key-member) not-found node)
                  (or (= :map-of (:t member)) (:map-index member))
                  (read-map-of ctx member key-member not-found)
                  (:complete-keys? member)
                  (apply t/union not-found (vals (merge (:req member) (:opt member))))
                  :else t/unknown)))
       (or (t/assumption source) (some t/assumption args))))))

(defn- spread-set-target? [members]
  (every? set-type? members))

(defn- apply-set-lookup [ctx node f label source args]
  (if (not= 1 (count args))
    (apply-arity! ctx node label [1] (count args))
    (let [input (first args)]
      (if-let [values (literal-set-members f)]
        (set-call-result ctx values input)
        (t/with-assumption
         (apply t/union (map #(typed-set-call-result ctx % input) (t/members (:env ctx) source)))
         (t/assumption source))))))

(defn- apply-vector-lookup [ctx node label vectors arg-nodes args]
  (if (not= 1 (count args))
    (apply-arity! ctx node label [1] (count args))
    (let [env (:env ctx)
          index-node (first arg-nodes)
          index (eff ctx (first args))
          indices (t/members env index)]
      (if (= :mismatch (:status (t/sub-result env index t/integer-type)))
        (do (assignable! ctx index-node index t/integer-type) t/unknown)
        (let [parts (for [vector vectors
                          position indices
                          :let [value (:val position)
                                interval (jvm-index-interval ctx position)]]
                      (cond
                        (unsupported-vector-index-box? position)
                        (do (report! ctx (or index-node node) "TSP2345"
                                     "vector invocation requires an integer index, not a boxed Byte or Short")
                            t/never)
                        (and (= :lit (:t position)) (integer? value))
                        (let [i (lookup-index value)
                              element (vector-element-at vector i)]
                          (when (= :absent (length/position vector i))
                            (report! ctx index-node "TSP330-02"
                                     (str "index " i " is out of bounds for length " (length/describe vector))))
                          element)
                        interval
                        (do (report-nth-range-miss! ctx (or index-node node) [[vector interval]])
                            (indexed-interval-read ctx vector interval false t/never))
                        (= 0 (second (length/bounds vector)))
                        (do (report! ctx index-node "TSP330-02" "cannot index an empty vector") t/never)
                        :else (or (:of vector) t/unknown)))]
          (t/with-assumption (apply t/union parts) (t/assumption index)))))))

(defn- function-alternative? [member]
  (or (#{:fn :all} (:t member)) (seq (:arities member))))

(defn- definitely-noncallable? [ctx type]
  (and (not (#{:unknown :any :never} (:t type)))
       (= t/never (first (guards/split (:env ctx) [:class "clojure.lang.IFn"] type)))))

(defn- call-alternatives [ctx node target label type members arg-nodes inputs]
  ;; A union describes a runtime choice, not overloads. Each possible
  ;; callee must accept the same arguments, inferred once at the call site.
  (let [sites (vec arg-nodes)]
    (if (some #{t/never} inputs)
      t/never
      (t/with-assumption
       (apply t/union
              (for [member members]
                (cond
                  (function-alternative? member)
                  (call-fn ctx node label member sites inputs)

                  (= :nil (:t member))
                  (do (report! ctx (or target node) "TSP2531" (str label " may be nil")) t/never)

                  (definitely-noncallable? ctx member)
                  (do (report! ctx (or target node) "TSP2345"
                               (str label " may be a non-callable value of type " (t/show member)))
                      t/never)

                  :else (or (callable-data-result ctx node target label member sites inputs)
                            (t/unknown-result member)))))
       (t/assumption type)))))

(defn- matching-row-inputs [ctx node selector key sites inputs]
  ;; In (kind row), each keyword alternative selects only the variants
  ;; whose tag equals it. Require a projection or an explicit equality.
  (let [row (first sites)]
    (when (and (keyword? key) (= 1 (count inputs)) (not (:guards-disabled? ctx))
               (identical? selector (first (:children node)))
               (identical? row (second (:children node))))
      (when-let [pair (local-index-pair ctx row selector)]
        (let [[origin path] (binding-snapshot ctx (:val selector))
              [base prefix] (binding-snapshot ctx (:val row))
              tag (or (get-in ctx [::matching-tags pair])
                      (when (and (= origin base) (seq path) (= (pop path) prefix))
                        (peek path)))
              env (:env ctx)
              source (first inputs)]
          (when (and (keyword? tag) (persistent-lookup-maps? (t/members env source)))
            [(first (guards/split env [:key-equal {:key tag :value key}] source))]))))))

(defn- callable-data-result [ctx node target label type arg-nodes arg-types]
  (let [env (:env ctx)
        members (t/members env type)]
    (cond
      (and (= :lit (:t type)) (ident? (:val type)))
      (if (and (#{1 2} (count arg-types))
               (invalid-sorted-probe? ctx label (first arg-types) node type))
        t/never
        (apply-key-lookup ctx node label (:val type)
                          (or (matching-row-inputs ctx node target (:val type) arg-nodes arg-types)
                              arg-types)))

      (and (or (= 1 (count arg-types))
               (and (= 2 (count arg-types)) (spread-map-target? members)))
           (invalid-sorted-probe? ctx label type (or (first arg-nodes) node) (first arg-types)))
      t/never

      (some #(record-member? env %) members)
      (if-let [record (noncallable-record env members)]
        (do (report-record-call! ctx (or target node) record)
            (if (= 1 (count members)) t/never t/unknown))
        t/unknown)

      (spread-map-target? members)
      (let [pair (when (and (or (::present-map-keys ctx) (::absent-map-keys ctx) (::truthy-map-keys ctx))
                            (not (:guards-disabled? ctx)) (#{1 2} (count arg-types))
                            (identical? target (first (:children node))))
                   (dictionary-index-pair ctx target (first arg-nodes)))]
        (cond
          (not pair) (apply-map-lookup ctx node label type arg-types)
          (some #{t/never} arg-types) t/never
          :else
          (case (dictionary-key-presence ctx pair members)
            :absent (or (second arg-types) t/nil-t)
            :present (present-map-value ctx pair (apply-map-lookup ctx node label type [(first arg-types) t/never]))
            (present-map-value ctx pair (apply-map-lookup ctx node label type arg-types)))))

      (spread-set-target? members)
      (apply-set-lookup ctx node target label type arg-types)

      (every? vector-member? members)
      (t/with-assumption (apply-vector-lookup ctx node label members arg-nodes arg-types)
                         (t/assumption type))

      (and (= :union (:t type))
           (some #(or (function-alternative? %)
                      ;; fn? and ifn? describe callable values without arity information.
                      ;; A nil alternative still fails before the function body runs.
                      (and (= :class (:t %)) (#{"clojure.lang.Fn" "clojure.lang.IFn"} (:name %)))
                      (and (= :prim (:t %)) (= :fn (:name %)))
                      (and (= :lit (:t %)) (ident? (:val %)))
                      (vector-member? %) (set-type? %) (spread-map-target? [%])) members))
      (call-alternatives ctx node target label type members arg-nodes arg-types))))
