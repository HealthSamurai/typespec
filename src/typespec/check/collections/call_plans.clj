(in-ns 'typespec.check)

(defn- constructed-list [ctx types]
  (if (some #{t/never} types)
    t/never
    (t/with-assumption (list-value-type ctx (mapv #(dissoc % :fresh) types))
                       (some t/assumption types))))

(defn- constructed-vector [ctx types]
  (if (some #{t/never} types)
    t/never
    (let [items (mapv #(dissoc % :fresh) types)]
      (t/with-assumption
       (assoc (t/tuple items (literal-element-type ctx items)) :jvm-class "clojure.lang.PersistentVector")
       (some t/assumption types)))))

(defn- call-inferred-target [ctx node {:keys [type label projection]} args & [sites]]
  (if-let [[kind index] projection]
    (if (= 1 (count args))
      (case kind
        :sequence (or (checked-sequence-position ctx node label (first args) index) t/unknown)
        :entry (checked-entry-position ctx node label (first args) index))
      (do (report! ctx node "TSP2554" (str label " expects one argument")) t/unknown))
    (let [arg-nodes (or sites (vec (repeat (count args) node)))]
      (or (callable-data-result ctx node nil label type arg-nodes args)
          (apply-type ctx type args node label true sites)))))

(defn- invoke-spread-callback [ctx f callback inputs]
  (let [type (t/resolve-t (:env ctx) (eff ctx callback))
        type (or (referenced-var-value ctx f type) type)]
    (cond
      (some #{t/never} (cons type inputs)) t/never
      (noncallable-scalar? type)
      (do (report! ctx f "TSP2345" (str "callback expects a callable value, got " (t/show type)))
          t/unknown)
      :else (refine-callback-result ctx f inputs
                                   (or (assoc-callback-result ctx f inputs)
                                       (call-inferred-target ctx f {:type type :label (parse/unparse f)} inputs))))))

(defn- apply-merge-with [ctx node label [f] [callback & maps] contextual?]
  (if callback
    (if contextual?
      (merge-with-source-callback ctx f maps)
      (merge-with-input-types ctx maps #(invoke-spread-callback ctx f callback [%1 %2]) f))
    (apply-arity! ctx node label ["1+"] 0)))

(defn- apply-get-in [ctx node label [target path] [source path-type not-found :as inputs]]
  (if (#{2 3} (count inputs))
    (get-in-input-types ctx target source path path-type (or not-found t/nil-t) label)
    (apply-arity! ctx node label [2 3] (count inputs))))

(defn- apply-assoc-in [ctx node label [_ path value-node] [source path-type value :as inputs]]
  (cond
    (not= 3 (count inputs)) (apply-arity! ctx node label [3] (count inputs))
    (some #{t/never} inputs) t/never
    :else (let [path-type (eff ctx path-type)]
            (if-let [paths (write-path-alternatives ctx path path-type label)]
              (store-map-path-writes ctx source path-type value-node value
                                     (prepare-map-path-writes ctx source paths))
              t/unknown))))

(defn- apply-update [ctx node label [_ selector f] [source selector-type callback & args :as inputs] nested? contextual?]
  (if callback
    (let [selector-type (eff ctx (quoted-map-key-type selector selector-type))
          invoke (if contextual?
                   #(apply-fn-node ctx f (into [%] args))
                   #(invoke-spread-callback ctx f callback (into [%] args)))]
      (if (and (not nested?) (vector-update? ctx source))
        (update-vector-value ctx source selector selector-type f invoke)
        (let [paths (if nested?
                      (write-path-alternatives ctx selector selector-type label)
                      (map-update-paths ctx source selector selector-type))
              writes (prepare-map-path-writes ctx source paths)]
          (if (seq writes)
            (update-map-path-writes ctx source selector-type f writes invoke)
            (do (when contextual? (infer ctx f))
                t/unknown)))))
    (apply-arity! ctx node label ["3+"] (count inputs))))

(defn- some-fn-type [stages]
  (if (some #(= t/never (:type %)) stages)
    t/never
    (t/with-assumption
     ^{::t/fn-instance true} {:t :fn :arities [{:params [] :rest t/any :ret t/unknown
                       :deferred-call {:op :some-fn :stages stages}}]}
     (some (comp t/assumption :type) stages))))

(defn- predicate-calls [stages inputs]
  ;; Both combinators run the first three arguments predicate by predicate.
  ;; With up to three predicates the remaining arguments run one at a time.
  (let [[prefix tail] (split-at 3 inputs)]
    (concat (for [stage stages, arg prefix] [stage arg])
            (if (<= (count stages) 3)
              (for [arg tail, stage stages] [stage arg])
              (for [stage stages, arg tail] [stage arg])))))

(defn- some-fn-result [ctx node stages args]
  (if (> (* (count stages) (count args)) map-path-budget)
    t/unknown
    (let [env (:env ctx)
          keep-last? (and (<= (count stages) 3) (<= (count args) 3))]
      (loop [[[stage arg] & more] (predicate-calls stages args) result t/never]
        (if stage
          (let [value (eff ctx (call-inferred-target ctx node stage [arg]))
                found (t/union result (truth-part env value true))]
            (cond
              (and keep-last? (empty? more)) (t/union result value)
              (= t/never (truth-part env value false)) found
              :else (recur more found)))
          (t/union result t/nil-t))))))

(defn- possible-truth-values [result]
  (cond
    (= t/never result) #{}
    (= t/nil-t result) #{false}
    (and (= :lit (:t result)) (not (:platform result))) #{(boolean (:val result))}
    :else #{true false}))

(defn- deferred-argument-nodes [node args arg-nodes]
  ;; Partial application captures types only. Align the current call's
  ;; arguments from the right and use the call site for captured values.
  (let [offset (- (count args) (count arg-nodes))]
    (if (zero? offset) arg-nodes (concat (repeat offset node) arg-nodes))))

(defn- unary-predicate-plan [operator]
  (case operator
    clojure.core/not [:not [:truth]]
    clojure.core/boolean [:truth]
    (guards/unary-type-test operator)))

(defn- predicate-result-plan [ctx plan {:keys [kind type]}]
  ;; A later stage may discard or invert the truth value. Only propagate
  ;; evidence through known boolean conversions of the preceding result.
  (let [{:keys [deferred-call composition captured-args]} (first (:arities type))
        {:keys [op operator]} deferred-call]
    (when (and (= :function kind) (= 1 (count (:arities type)))
               (not (t/assumption type)) (not (seq composition)) (not (seq captured-args))
               (= :unary-predicate op) (proofs/stable-collection-callable? ctx operator))
      (case operator
        clojure.core/boolean plan
        clojure.core/not (if (= :not (first plan)) (second plan) [:not plan])
        nil))))

(defn- saved-predicate-plan [ctx type]
  (when (and (= :fn (:t type))
             (or (= 1 (count (:arities type)))
                 (and (= :validation (get-in type [:arities 0 :deferred-call :op]))
                      (= [1 2] (mapv (comp count :params) (:arities type)))))
             (not (:guards-disabled? ctx)) (not (t/assumption type)))
    (let [{:keys [deferred-call composition captured-args]} (first (:arities type))
          {:keys [op target stages operator guard-plan]} deferred-call
          plan (case op
                 :unary-predicate (when (proofs/stable-collection-callable? ctx operator)
                                    (unary-predicate-plan operator))
                 (:instance-return :validation) guard-plan
                 :complement (when (and (:guard-plan target) (proofs/stable-collection-callable? ctx 'clojure.core/not))
                               [:not (:guard-plan target)])
                 :every-pred (when (and (some :guard-plan stages)
                                        (proofs/stable-collection-callable? ctx 'clojure.core/boolean)
                                        (or (<= (count stages) 3) (proofs/stable-collection-callable? ctx 'clojure.core/every?)))
                               [:and (mapv #(or (:guard-plan %) [:opaque]) stages)])
                 nil)]
      (when (and plan (not (seq captured-args)))
        (reduce #(or (predicate-result-plan ctx %1 %2) (reduced nil)) plan composition)))))

(declare ^:private positional-guard-plan)

(defn- callback-guard-plan [ctx f]
  (let [descriptor (deferred-callback ctx f)
        node (or (:node descriptor) f)
        captured (if descriptor (callback-scope descriptor) ctx)]
    (cond
      (seq (:directives node)) nil
      (= :sym (:op node))
      (let [parameter (gensym "guard-value")]
        [(guards/compile-body (guard-compiler ctx) [parameter]
                              [{:op :list :children [node {:op :sym :val parameter}]}])])
      (and (inline-callback? captured node)
           (or (= :fn-lit (:op node)) (not= :sym (:op (second (:children node))))))
      (let [[branch :as bodies] (fn-bodies node)
            [pattern] (:fixed branch)
            {:keys [reader? params body]} branch]
        (when (and (= 1 (count bodies) (count (:fixed branch))) (not (:rest branch)))
          (case (:op pattern)
            :sym [(guards/compile-body (assoc (guard-compiler captured) :keyword-tests? true)
                                      (cond-> [(:val pattern)] reader? (conj '%)) body)]
            :vector (when (and (empty? (:directives pattern)) (not (env/tag-node pattern))
                               (let [{:keys [pre post]} (env/function-conditions params body)]
                                 (and (nil? pre) (nil? post))))
                      [(positional-guard-plan (guard-compiler captured) pattern body) true])
            nil))))))

(defn- predicate-target [ctx head site input]
  (let [target (checked-call-target ctx head site input)
        plan (or (saved-predicate-plan ctx (:type target))
                 (when (and (not (:guards-disabled? ctx)) (empty? (:directives site))
                            (not (env/tag-node site))
                            (or (inline-callback? ctx site)
                                (when-let [sym (proofs/guard-symbol ctx site)]
                                  (and (= "clojure.core" (namespace sym)) (proofs/stable-proof-var? (:env ctx) sym)))))
                   (let [[plan truthy-only?] (callback-guard-plan ctx site)]
                     (when-not truthy-only? plan))))]
    (cond-> target
      (and plan (<= (bounded-count (inc map-path-budget) (tree-seq vector? seq plan)) map-path-budget)
           (guards/useful? plan))
      (assoc :guard-plan plan))))

(defn- every-pred-result [ctx node stages args arg-nodes]
  (let [n (count args)
        sites (vec (deferred-argument-nodes node args arg-nodes))]
    (cond
      (not (every? #(proofs/stable-collection-callable? ctx %)
                   (cond-> '[clojure.core/boolean]
                     (or (> n 3) (> (count stages) 3)) (conj 'clojure.core/every?)))) t/unknown
      (or (::representative-spread? ctx) (> (* (count stages) n) map-path-budget)) (t/prim :boolean)
      :else
      (loop [[[stage i] & more] (predicate-calls stages (range n))
             inputs (vec args)
             rejected t/never]
        (if stage
          (let [input (inputs i)
                result (call-inferred-target ctx node stage [input] [(sites i)])
                truth (possible-truth-values result)
                [yes no] (if-let [plan (:guard-plan stage)]
                           (guards/split (:env ctx) plan input)
                           [input input])
                rejected (if (and (contains? truth false) (not= t/never no)) (t/lit false) rejected)]
            (if (and (truth true) (not= t/never yes))
              (recur more (assoc inputs i yes) rejected)
              rejected))
          (if (= t/never rejected) (t/lit true) (t/prim :boolean)))))))

(defn- comparator-call-result [ctx node target args]
  (let [forward (call-inferred-target ctx node target args)
        forward-truth (possible-truth-values forward)
        backward (when (contains? forward-truth false)
                   (call-inferred-target ctx node target (vec (reverse args))))
        backward-truth (when backward (possible-truth-values backward))]
    (t/with-assumption
     (t/union (if (contains? forward-truth true) (t/lit -1) t/never)
              (if (contains? backward-truth true) (t/lit 1) t/never)
              (if (contains? backward-truth false) (t/lit 0) t/never))
     (or (t/assumption forward) (t/assumption backward) (t/assumption (:type target))))))

(defn- search-index-range [lower upper]
  (if (= lower upper) (t/lit lower) (t/fixed-int-range lower (inc' upper))))

(defn- bounded-string-index [operator source needle from fallback]
  (let [[minimum maximum] (string-member-bounds source)
        forward? (= operator 'clojure.string/index-of)
        offset (when (int? (:val from)) (unchecked-int (:val from)))
        start (if forward? (max 0 (or offset 0)) 0)
        limit (when-not forward? offset)]
    (if (= "" (:val needle))
      ;; The empty string matches at every boundary, including the end.
      (let [at (cond offset (max 0 offset)
                     (nil? from) (if forward? 0 Integer/MAX_VALUE))
            result (search-index-range (if at (min minimum at) 0)
                                       (min (or maximum Integer/MAX_VALUE) (or at Integer/MAX_VALUE)))]
        (if (and (not forward?) from (nil? offset)) (t/union t/nil-t result) result))
      (if (or maximum limit (pos? start))
        (let [width (or (first (string-member-bounds needle)) 0)
              ;; An unknown needle may be empty. Its match can precede
              ;; the requested offset if the text is shorter than that offset.
              start (if (zero? width) (min start minimum) start)
              end (min (or limit Integer/MAX_VALUE) (-' (or maximum Integer/MAX_VALUE) width))]
          (if (> start end) t/nil-t (t/union t/nil-t (search-index-range start end))))
        fallback))))

(defn- string-search-member [operator source needle from fallback]
  (let [text (:val source)
        value (or (:val needle) (t/character-value needle))
        offset (:val from)]
    (cond
      (and (= operator 'clojure.string/last-index-of) (int? offset) (neg? (unchecked-int offset)))
      t/nil-t

      (and (string? text) (or (string? value) (char? value)) (or (nil? from) (int? offset)))
      (let [search (if (= 'clojure.string/index-of operator) str/index-of str/last-index-of)
            result (if from (search text value offset) (search text value))]
        (if (nil? result) t/nil-t (t/lit result)))

      (or (string? text) (= :string (:name source)))
      (bounded-string-index operator source needle from fallback)

      :else fallback)))

(defn- string-search-result [ctx operator args fallback]
  (let [members (mapv #(vec (take 17 (t/members (:env ctx) (eff ctx %)))) args)]
    (if (<= (reduce * (map count members)) 16)
      (let [[sources needles offsets] members]
        (apply t/union (for [source sources needle needles from (or offsets [nil])]
                         (string-search-member operator source needle from fallback))))
      fallback)))

(defn- exact-suffix-index [ctx [haystack needle]]
  (let [[text-min text-max] (string-argument-bounds ctx haystack)
        [needle-min needle-max] (string-argument-bounds ctx needle)]
    (when (and text-max needle-max (= text-min text-max) (= needle-min needle-max))
      (let [index (-' text-max needle-max)]
        (when (<= 0 index Integer/MAX_VALUE)
          (t/lit (long index)))))))

(defn- guarded-string-search-result [ctx node operator args fallback]
  (let [facts (::substring-facts ctx)
        pair (when (and (seq facts) (= (inc (count args)) (count (:children node)))
                        (= operator (proofs/guard-symbol ctx (first (:children node)))))
               (string-search-operands ctx node))
        ;; The JVM implementation narrows the starting position to a signed int.
        offset (:val (nth args 2 nil))
        full-search? (or (= 2 (count args))
                         (and (int? offset)
                              (if (= 'clojure.string/index-of operator)
                                (<= (unchecked-int offset) 0)
                                (= (unchecked-int offset) Integer/MAX_VALUE))))
        result (cond
                 (contains? facts [pair :absent]) t/nil-t
                 (and full-search? (= 'clojure.string/index-of operator) (contains? facts [pair :prefix]))
                 (t/lit 0)
                 :else
                 (let [exact (when (and full-search? (= 'clojure.string/last-index-of operator)
                                        (contains? facts [pair :suffix]))
                               (exact-suffix-index ctx args))
                       inferred (or exact (string-search-result ctx operator args fallback))]
                   (if (and full-search? (contains? facts [pair :present]))
                     (t/remove-nil (:env ctx) inferred)
                     inferred)))]
    (cond-> (t/with-assumption result (some t/assumption args))
      (t/nilable? (:env ctx) result) (vary-meta assoc ::t/nil-reason :search-miss))))

(def ^:private transient-builders
  (into {} (for [[kind interface] {:vector "clojure.lang.ITransientVector"
                                   :set "clojure.lang.ITransientSet"
                                   :map "clojure.lang.ITransientMap"}]
             [kind (assoc (t/class-type interface) ::transient-kind kind)])))

(defn- editable-kind [member]
  (case (or (:jvm-class member) (:name member))
    "clojure.lang.PersistentVector" :vector
    "clojure.lang.PersistentHashSet" :set
    ("clojure.lang.PersistentArrayMap" "clojure.lang.PersistentHashMap") :map
    nil (when (and (#{:map :map-of} (:t member)) (or (:fresh member) (:plain-map? member))) :map)
    nil))

(defn- noneditable? [member]
  (or (#{:nil :lit} (:t member))
      (and (= :prim (:t member)) (scalar-primitives (:name member)))
      (::transient-kind member)
      (array-component member)
      (#{"clojure.lang.PersistentTreeMap" "clojure.lang.PersistentTreeSet"
         "clojure.lang.PersistentList" "clojure.lang.PersistentList$EmptyList"
         "clojure.lang.LazySeq" "clojure.lang.APersistentVector$SubVector"}
       (or (:jvm-class member) (:name member)))))

(defn- fresh-vector-size [ctx site]
  ;; Only inspect an unaliased expression. A let-bound transient may already
  ;; have grown or shrunk even when its original binding is still in scope.
  (when (and (= :list (:op site)) (empty? (:directives site)) (not (env/tag-node site)))
    (let [[head source :as forms] (:children site)]
      (case (core-callback-head ctx head #{'transient 'conj!})
        conj! (when (= 1 (count forms)) 0)
        transient (when (and (= 2 (count forms)) (empty? (:directives source))
                             (not (env/tag-node source)))
                    (case (:op source)
                      :vector (count (:children source))
                      :list (when (core-callback-head ctx (first (:children source)) #{'vector})
                              (count (args-of source)))
                      nil))
        nil))))

(defn- check-transient-indices! [ctx sites args]
  (loop [pairs (seq (partition-all 2 (rest args)))
         positions (next sites)
         size (fresh-vector-size ctx (first sites))]
    (when-let [[key] (first pairs)]
      (let [at (first positions)
            type (eff ctx key)
            indices (finite-vector-indices ctx (t/prim :vector) type map-path-budget)
            index (when (= 1 (count indices)) (first indices))]
        (cond
          (unsupported-vector-index-box? type)
          (report! ctx at "TSP2345" "assoc! requires an integer vector index, not a boxed Byte or Short")
          (some #(or (neg? %) (and size (> % size))) indices)
          (report! ctx at "TSP330-02"
                   (str "assoc! index " (t/show type) " is outside the vector"
                        (when size (str " of length " size))))
          :else
          (do (assignable! ctx at type t/integer-type)
              (recur (next pairs) (nnext positions)
                     (when (and size index) (if (= size index) (inc size) size)))))))))

(declare ^:private conj-map-input)

(defn- check-transient-map-item! [ctx site item]
  ;; A single vector is a key/value pair. A sequence is consumed as
  ;; java.util.Map.Entry objects, so a list of ordinary vectors fails.
  (let [env (:env ctx)]
    (if (and (= :coll (:t item)) (#{:seq :set} (:kind item)))
      (when (pos? (first (length/bounds item)))
        (let [items (or (:items item) [(:of item)])]
          (when-let [bad (some (fn [value]
                                (when (every? #(or (= :nil (:t %)) (incompatible-map-entry? env % false))
                                              (t/members env value))
                                  value))
                              items)]
            (report! ctx site "TSP2345" (str "conj! expects a sequence of Map.Entry, got " (t/show bad))))))
      (conj-map-input ctx site "conj!" item))))

(defn- transient-call-result [ctx operator sites args fallback]
  (let [env (:env ctx)
        source (first args)
        ;; ITransientCollection alone promises only IPersistentCollection.
        ;; Keep the concrete builder kind separate from an interface hint.
        kind-of (if (= operator 'clojure.core/transient) editable-kind ::transient-kind)
        members (when source (t/members env source))
        kind (when-let [k (some-> (first members) kind-of)]
               (when (every? #(= k (kind-of %)) (next members)) k))
        builder (get transient-builders kind)
        transient-map (t/class-type "clojure.lang.ITransientMap")
        result (case operator
                 clojure.core/transient
                 (if-let [bad (first (filter noneditable? members))]
                   (do (report! ctx (first sites) "TSP2345"
                                (str "transient expects an editable collection, got " (t/show bad)))
                       (when (every? noneditable? members) t/never))
                   builder)
                 clojure.core/pop!
                 (if (and (= :vector kind) (= 0 (fresh-vector-size ctx (first sites))))
                   (do (report! ctx (first sites) "TSP330-02" "pop! cannot remove from an empty vector")
                       t/never)
                   builder)
                 clojure.core/disj! (if (= 1 (count args)) source builder)
                 clojure.core/dissoc! builder
                 clojure.core/conj!
                 (case (count args)
                   0 (when (proofs/stable-collection-callable? ctx 'clojure.core/transient)
                       (:vector transient-builders))
                   1 source
                   2 (do (when (= :map kind)
                           (doseq [item (t/members env (eff ctx (second args)))]
                             (check-transient-map-item! ctx (second sites) item)))
                         builder))
                 clojure.core/assoc!
                 (cond
                   (= :vector kind) (do (check-transient-indices! ctx sites args) builder)
                   (= :map kind) builder
                   (guards/proves? env source transient-map) transient-map)
                 clojure.core/persistent!
                 (cond
                   kind (t/prim kind)
                   (guards/proves? env source transient-map) (t/prim :map)))]
    (t/with-assumption (or result fallback) (t/assumption source))))

(defn- reduced-payload [ty]
  (get ty :reduced-value t/unknown))

(defn- wrap-reduced [input]
  (if (= t/never input)
    t/never
    (assoc reduced-class :reduced-value (dissoc input :fresh))))

(defn- reduced-call-result [ctx operator input fallback]
  (if (= 'clojure.core/reduced operator)
    (wrap-reduced input)
    (refine-unary-result
     ctx input fallback
     (fn [member]
       (let [[wrapped plain] (reduced-value-parts ctx member)]
         (case operator
           clojure.core/reduced?
           (cond (= t/never wrapped) (t/lit false)
                 (= t/never plain) (t/lit true))
           clojure.core/ensure-reduced
           (cond (= t/never wrapped) (wrap-reduced plain)
                 (= t/never plain) wrapped)
           clojure.core/unreduced
           (t/union plain (if (= t/never wrapped) t/never (reduced-payload wrapped)))))))))

(declare ^:private partition-call ^:private deref-result ^:private vec-result
         ^:private sequence-slice-result ^:private drop-last-result
         ^:private while-sequence-result ^:private indexed-or-keep-result ^:private scan-collection ^:private apply-map-sequences
         ^:private filter-collection-result ^:private mapv-result
         ^:private empty-test-result ^:private not-empty-result ^:private zipmap-result)

(defn- random-integer-result [ctx input]
  (if (and (not (:guards-disabled? ctx))
           (every? #(proofs/stable-collection-callable? ctx %)
                   '[clojure.core/rand-int clojure.core/rand clojure.core/* clojure.core/int]))
    (let [[lo hi :as bounds] (fixed-integer-bounds ctx input)
          ;; int truncates toward zero. For a negative n the possible
          ;; results are strictly above n and include zero.
          result (if (and bounds (<= Integer/MIN_VALUE lo hi Integer/MAX_VALUE))
                   (t/fixed-int-range (min 0 (inc' lo)) (max 1 hi))
                   (t/fixed-int-range Integer/MIN_VALUE (inc' Integer/MAX_VALUE)))]
      (t/with-assumption (assoc result :java-boxed-class "java.lang.Integer") (t/assumption input)))
    t/unknown))

(def ^:private metadata-type (t/union (t/prim :map) t/nil-t))

(defn- metadata-receiver [ctx operator site source]
  (let [members (t/members (:env ctx) (eff ctx source))
        invalid (some (fn [member]
                        (when (or (= :nil (:t member))
                                  (#{:keyword :string :int :number :double :uuid :inst :boolean :char}
                                   (:name (if (= :lit (:t member)) (t/lit-prim (:val member)) member))))
                          member))
                      members)]
    (cond
      invalid
      (do (report! ctx site (if (and (= :nil (:t invalid)) (next members)) "TSP2531" "TSP2345")
                   (str (name operator) " expects a value supporting metadata, got " (t/show invalid)))
          t/unknown)

      ;; Replacing metadata may remove protocol implementations. A custom
      ;; IObj can return a different concrete type from withMeta.
      (every? #(and (not (:map-entry? %))
                    (case (:t %)
                      (:map :map-of :fn) true
                      :coll (#{:seq :vector :set} (:kind %))
                      :prim (#{:map :seq :vector :set :symbol} (:name %))
                      :lit (symbol? (:val %))
                      false)) members)
      (if (some :metadata-protocol-methods members)
        (t/with-assumption (apply t/union (map #(dissoc % :metadata-protocol-methods) members))
                           (t/assumption source))
        source)

      :else (if (= :unknown (:t source)) source t/unknown))))

(defn- metadata-result [ctx operator [site f] [source callback & more :as types] contextual?]
  (let [vary? (= operator 'clojure.core/vary-meta)
        before (when (and vary? *diags*) (count @*diags*))
        inputs (when vary? (into [metadata-type] more))
        metadata (cond
                   (not vary?) callback
                   contextual? (apply-fn-node ctx f inputs)
                   :else (invoke-spread-callback ctx f callback inputs))]
    (cond
      (or (= t/never metadata) (some #{t/never} types)) t/never
      (not (proofs/stable-collection-callable? ctx operator)) t/unknown
      :else
      (do
        (when-not (and before (= :unknown (:t metadata)) (< before (count @*diags*)))
          (assignable! ctx f metadata metadata-type))
        (metadata-receiver ctx operator site source)))))

(defmethod special 'vary-meta [ctx node _]
  (let [[value _ & more :as args] (args-of node)]
    (if (and (<= 2 (count args)) (proofs/stable-collection-callable? ctx 'clojure.core/vary-meta))
      (metadata-result ctx 'clojure.core/vary-meta args
                       (into [(infer ctx value) nil] (map #(infer ctx %)) more) true)
      ::none)))

(defn- literal-list? [member]
  (#{"clojure.lang.PersistentList" "clojure.lang.PersistentList$EmptyList"} (:jvm-class member)))

(defn- parameter-position-result [ctx operator input index missing]
  ;; Require a known order and extent. A generic seq is not necessarily
  ;; a stack, and a list exposes the opposite end from a vector.
  (when (proofs/stable-collection-callable? ctx operator)
    (let [members (t/read-members (:env ctx) (eff ctx input))
          i (when (and (= :lit (:t index)) (integer? (:val index)))
              (checked-int-index (:val index)))
          read-one (fn [{:keys [t kind items] :as member}]
                     (cond
                       (and index (nil? i)) nil
                       (and index (= :nil t)) (or missing member)
                       (#{:nil :never} t) member
                       (and items (#{:vector :seq} kind))
                       (case operator
                         ;; An invalid two-argument access cannot produce a value.
                         ;; Leave it unresolved instead of inferring a nil return.
                         clojure.core/nth (get items i missing)
                         clojure.core/first (get items 0 t/nil-t)
                         clojure.core/second (get items 1 t/nil-t)
                         clojure.core/last (or (peek items) t/nil-t)
                         clojure.core/peek (cond
                                             (= :vector kind) (or (peek items) t/nil-t)
                                             (literal-list? member) (get items 0 t/nil-t)))))
          values (mapv read-one members)]
      (when (and (seq values) (every? some? values))
        (t/with-assumption (apply t/union values)
                           (or (t/assumption input) (t/assumption index)))))))
