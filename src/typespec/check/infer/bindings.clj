(in-ns 'typespec.check)

(defn- builder-id [ctx node]
  (when-let [local (plain-local ctx node)]
    (when (::transient-kind (get-in ctx [:locals local]))
      (when-let [id (get-in ctx [:binding-ids local])]
        (get (::builder-aliases ctx) id id)))))

(defn- builder-source-id [ctx node]
  ;; Vector and set updates retain the builder. An array map can switch
  ;; to a new hash map on insertion, leaving its old owner usable.
  (loop [form node, may-replace? false, depth 0]
    (if-let [id (builder-id ctx form)]
      (when-not (and may-replace? (= :map (get-in ctx [:locals (:val form) ::transient-kind]))) id)
      (when (and (< depth 16) (= :list (:op form)) (empty? (:directives form))
                 (not (env/tag-node form)))
        (let [[op source & args] (:children form)
              name (proofs/guard-symbol ctx op)]
          (when (and source (empty? (:directives op)) (not (env/tag-node op))
                     (#{'clojure.core/identity 'clojure.core/conj! 'clojure.core/assoc!
                        'clojure.core/pop! 'clojure.core/dissoc! 'clojure.core/disj!} name)
                     (proofs/stable-collection-callable? ctx name))
            (recur source (or may-replace? (and (seq args) (#{'clojure.core/assoc! 'clojure.core/conj!} name)))
                   (inc depth))))))))

(defn- persistent-operator? [ctx node]
  (when (and (= :sym (:op node)) (empty? (:directives node)) (not (env/tag-node node)))
    (if-let [local (plain-local ctx node)]
      (let [[arity & others] (:arities (local-type ctx local))]
        (and (empty? others) (empty? (:captured-args arity))
             (= 'clojure.core/persistent! (get-in arity [:deferred-call :operator]))))
      (= 'clojure.core/persistent! (proofs/guard-symbol ctx node)))))

(defn- persistent-success-context [ctx node]
  ;; Only record a completed call in the current continuation. Do not
  ;; invalidate aliases speculatively while inferring a conditional body.
  (if-let [id (when (and (= :list (:op node)) (empty? (:directives node))
                         (not (:guards-disabled? ctx)) (seq (:locals ctx)))
                (let [[op arg tail :as forms] (:children node)]
                  (cond
                    (and (= 2 (count forms)) (persistent-operator? ctx op))
                    (builder-source-id ctx arg)
                    (and (= 3 (count forms)) (= :vector (:op tail))
                         (= 1 (count (:children tail))) (empty? (:directives tail))
                         (= 'clojure.core/apply (proofs/guard-symbol ctx op))
                         (proofs/stable-collection-callable? ctx 'clojure.core/apply)
                         (persistent-operator? ctx arg))
                    (builder-source-id ctx (first (:children tail))))))]
    (if (proofs/stable-collection-callable? ctx 'clojure.core/persistent!)
      (assoc-in ctx [::finished-builders id] (:pos node))
      ctx)
    ctx))

(defn- finished-builder? [ctx site]
  (when-let [pos (and (::finished-builders ctx)
                      (get (::finished-builders ctx) (builder-id ctx site)))]
    (report! ctx site "TSP2345" (str (:val site) " cannot be used after persistent!")
             :related [{:file (get-in ctx [:file :file]) :pos pos
                        :message "persistent! invalidated this transient"}])
    true))

(defn- strict-core-success-context [ctx node]
  ;; Only track immutable locals, never re-evaluate an argument expression.
  (if (and (= :list (:op node)) (not (:guards-disabled? ctx)) (not (:enclosing-source-class ctx))
           (let [arity (dec (count (:children node)))
                 op (when (<= 1 arity 3) (proofs/stable-proof-head ctx node))]
             (and (case op
                    (clojure.core/name clojure.core/namespace) (= 1 arity)
                    clojure.core/subs (#{2 3} arity)
                    false)
                  (proofs/stable-collection-callable? ctx op))))
    (reduce (fn [ctx arg]
              (if (and (not (env/tag-node arg)) (plain-local ctx arg))
                (or (first (some-contexts ctx arg)) ctx)
                ctx))
            ctx (args-of node))
    ctx))

(defn- call-success-context [ctx node]
  (-> ctx (objects-success-context node) (java-success-context node)
      (checked-call-success-context node) (strict-core-success-context node)
      (persistent-success-context node)))

(defn- conditional-non-nil-dependencies [ctx node]
  (when (and (= :list (:op node)) (not (:guards-disabled? ctx))
             (not (::opaque-root-redefs? ctx)) (not (:enclosing-source-class ctx)))
    (let [[operator & parts] (:children node)
          raw (:val operator)
          branches (when (symbol? raw)
                     (case (name raw)
                       "if" (when (and (= 3 (count parts)) (= 'if (proofs/builtin-head ctx node)))
                              (rest parts))
                       "cond" (let [size (count parts)]
                                (when (and (<= 2 size 16) (even? size)
                                           (= 'clojure.core/cond (proofs/stable-proof-head ctx node)))
                                  (let [last-test (nth parts (- size 2))]
                                    (when (and (literal-node? last-test) (:val last-test))
                                      (take-nth 2 (rest parts))))))
                       nil))
          dependencies (reduce (fn [deps branch]
                                 (cond
                                   (or (and (literal-node? branch) (not= :nil (:op branch)))
                                       (and (#{:vector :map :set} (:op branch))
                                            (empty? (:directives branch)) (not (env/tag-node branch))))
                                   deps
                                   (not (env/tag-node branch))
                                   (if-let [local (plain-local ctx branch)]
                                     (if-let [id (get-in ctx [:binding-ids local])]
                                       (assoc deps local id)
                                       (reduced nil))
                                     (reduced nil))
                                   :else (reduced nil)))
                               {} branches)]
      (not-empty dependencies))))

(defn- saved-when-test [ctx init]
  (let [[operator test] (:children init)
        raw (:val operator)]
    (when (and (= :list (:op init)) (symbol? raw) (= "when" (name raw))
               (not (:guards-disabled? ctx)) (not (::opaque-root-redefs? ctx))
               (not (:enclosing-source-class ctx)) (not (env/tag-node test))
               (= 'clojure.core/when (proofs/stable-proof-head ctx init))
               (not= :extern (get-in ctx [:env :vars 'clojure.core/when :source])))
      test)))

(defn- when-test-bindings [ctx test]
  (letfn [(inputs [node depth]
            (if-let [local (when-not (env/tag-node node) (plain-local ctx node))]
              (when-let [id (get-in ctx [:binding-ids local])]
                [[local id]])
              (when (and (pos? depth) (= 'clojure.core/and (proofs/stable-proof-head ctx node)))
                (mapcat #(inputs % (dec depth)) (take 16 (args-of node))))))]
    (not-empty (into {} (inputs test 3)))))

(defn- disjunction-inputs [ctx node]
  ;; A truthy operand proves an or result truthy. The converse cannot
  ;; identify which operand succeeded, so keep this out of when-test-bindings.
  (when (and (= :list (:op node)) (<= 3 (count (:children node)) 17)
             (let [op (get-in node [:children 0 :val])] (and (symbol? op) (= "or" (name op))))
             (not (:guards-disabled? ctx)) (not (::opaque-root-redefs? ctx))
             (= 'clojure.core/or (proofs/stable-proof-head ctx node)))
    (let [locals (mapv #(when-not (env/tag-node %) (plain-local ctx %)) (args-of node))]
      (when (every? #(get-in ctx [:binding-ids %]) locals)
        (select-keys (:binding-ids ctx) locals)))))

(defn- local-size-bounds [ctx node local]
  (if (count-measurement ctx node)
    ;; The built-in count returns the JVM int produced by RT.count.
    [Integer/MIN_VALUE Integer/MAX_VALUE]
    (fixed-long-input-bounds ctx (local-type ctx local))))

(defn- repeated-vector-count-id [ctx init]
  (when (and (= :list (:op init)) (= 2 (count (:children init)))
             (empty? (:directives init)) (not (env/tag-node init))
             (not (:guards-disabled? ctx)) (= 'vec (proofs/builtin-head ctx init)))
    (let [source (second (:children init))
          [_ size] (:children source)]
      (when (and (= :list (:op source)) (= 3 (count (:children source)))
                 (empty? (:directives source)) (not (env/tag-node source))
                 (= 'repeat (proofs/builtin-head ctx source)) (not (env/tag-node size))
                 (every? #(proofs/stable-collection-callable? ctx %)
                         '[clojure.core/vec clojure.core/repeat clojure.core/vector?]))
        (let [[operator argument] (:children size)
              padded? (and (= :list (:op size)) (= 2 (count (:children size)))
                           (empty? (:directives size)) (empty? (:directives operator))
                           (not (env/tag-node operator)) (not (env/tag-node argument))
                           (= 'clojure.core/inc (proofs/guard-symbol ctx operator))
                           (proofs/stable-collection-callable? ctx 'clojure.core/inc))
              size (if padded? argument size)
              local (plain-local ctx size)]
          (when-let [[_ upper] (when local (local-size-bounds ctx size local))]
            (when (or (not padded?) (< upper Long/MAX_VALUE))
              (when-let [binding (get-in ctx [:binding-ids local])]
                [binding (if padded? 1 0)]))))))))

(declare ^:private padded-vector-axes)

(defn- binding-initializer [ctx init why]
  ;; A direct alias keeps the call and declaration sites but needs a fresh
  ;; identity for shadowing, refinements and closure capture.
  (when-not (or (:synthetic init) (seq (:directives init)))
    (case (:op init)
      :list (when-let [pos (:pos init)]
              (if why
                (NullableInitializer. pos (source-call-site ctx init))
                (ValueInitializer. pos)))
      :sym (let [id (get-in ctx [:binding-ids (:val init)])]
             (if why
               (when (instance? NullableInitializer id)
                 (NullableInitializer. (.-pos ^NullableInitializer id) (.-site ^NullableInitializer id)))
               (when (instance? ValueInitializer id) (ValueInitializer. (.-pos ^ValueInitializer id)))))
      nil)))

(defn- stored-value [ty]
  (cond-> (dissoc ty :fresh)
    (and (= :map (:t ty)) (:fresh ty) (not (:record ty)))
    (assoc :plain-map? true)))

(defn- returns-input-or-nil? [ctx op]
  ;; Reuse the inferred return projection, never the spelling of a wrapper.
  (when (and op (get-in ctx [:env :vars op :parts]) (proofs/stable-proof-var? (:env ctx) op))
    (let [[arity & more] (matching-arities (lookup-var-type ctx op) 1)
          {:keys [operator index guard] :as descriptor} (:deferred-call arity)]
      (and (empty? more) (= :parameter-result (:op descriptor))
           (= op operator) (= 0 index) (#{:identity :truthy :nonempty :counted} guard)))))

(defn- nonempty-input [ctx init]
  ;; These operations cannot produce elements from an empty source. An
  ;; arbitrary transducer can emit values on completion, even with no input.
  (when (and (= :list (:op init)) (not (:guards-disabled? ctx)) (not (::opaque-root-redefs? ctx)))
    (loop [form init]
      (if-let [local (plain-local ctx form)]
        (when-let [id (and (not (env/tag-node form)) (get (:binding-ids ctx) local))]
          [local id])
        (let [op (proofs/stable-proof-head ctx form)
              [a b c :as args] (args-of form)]
          (case op
            clojure.core/not-empty
            (when (and (= 1 (count args)) (proofs/stable-collection-callable? ctx op)) (recur a))
            clojure.set/difference
            (when (and a (proofs/stable-collection-callable? ctx op)
                       (proofs/stable-collection-callable? ctx 'clojure.core/disj))
              (recur a))
            clojure.core/map
            (when (and (= 2 (count args)) (stable-counted-vector ctx b) (proofs/stable-map? ctx))
              (recur b))
            (clojure.core/mapv clojure.core/filterv)
            (when (and (= 2 (count args)) (stable-counted-vector ctx b)
                       (if (= op 'clojure.core/mapv)
                         (proofs/stable-mapv? ctx)
                         (every? #(proofs/stable-collection-callable? ctx %)
                                 '[clojure.core/filterv clojure.core/reduce clojure.core/transient
                                   clojure.core/conj! clojure.core/persistent!])))
              (recur b))
            clojure.core/into
            (when (and (#{:vector :set} (:op a)) (empty? (:children a))
                       (empty? (:directives a)) (not (env/tag-node a))
                       (or (= 2 (count args))
                           (and (= 3 (count args)) (empty? (:directives b)) (not (env/tag-node b))
                                (known-transducer-form? ctx b)))
                       (every? #(proofs/stable-collection-callable? ctx %)
                               '[clojure.core/into clojure.core/reduce clojure.core/transduce
                                 clojure.core.protocols/coll-reduce clojure.core/conj clojure.core/conj!
                                 clojure.core/transient clojure.core/persistent!]))
              (recur (or c b)))
            (when (and (= 1 (count args)) (returns-input-or-nil? ctx op))
              (recur a))))))))

(defn- position-vector-id [ctx init]
  ;; A vector runs out of keys before the zero-argument range can
  ;; promote to BigInt. Duplicate keys replace a position, never remove it.
  (when (and (not (:guards-disabled? ctx)) (= 3 (count (:children init)))
             (= 'clojure.core/zipmap (proofs/stable-proof-head ctx init)))
    (let [[keys positions] (args-of init)]
      (when (and (= 1 (count (:children positions)))
                 (= 'clojure.core/range (proofs/stable-proof-head ctx positions))
                 (every? #(proofs/stable-collection-callable? ctx %)
                         '[clojure.core/zipmap clojure.core/range clojure.core/iterate clojure.core/inc']))
        (stable-counted-vector ctx keys)))))

(defn- subset-vector-id [ctx source]
  ;; Only follow sets built from the vector, and only the left operand
  ;; of difference. Non-emptiness alone does not imply key provenance.
  (when-not (or (:guards-disabled? ctx) (::opaque-root-redefs? ctx))
    (loop [form source]
      (if-let [local (plain-local ctx form)]
        (when-not (env/tag-node form)
          (get (::vector-subsets ctx) (get-in ctx [:binding-ids local])))
        (let [[a & more] (args-of form)]
          (case (proofs/stable-proof-head ctx form)
            clojure.core/set
            (when (and a (empty? more)
                       (every? #(proofs/stable-collection-callable? ctx %)
                               '[clojure.core/set clojure.core/reduce clojure.core/seq clojure.core/conj!
                                 clojure.core/transient clojure.core/persistent!]))
              (stable-counted-vector ctx a))
            clojure.set/difference
            (when (and a (every? #(proofs/stable-collection-callable? ctx %)
                                 '[clojure.set/difference clojure.core/disj clojure.core/reduce
                                   clojure.core/contains? clojure.core/seq]))
              (recur a))
            nil))))))

(defn- bind-pairs [ctx bindings & [on-init]]
  (reduce (fn [ctx [p init]]
            (let [sym (when (= :sym (:op p)) (:val p))
                  pending (:pending-callbacks ctx)
                  defer? (and sym pending (not (env/tag-node p)) (not (env/tag-node init))
                              (empty? (:directives init)))
                  callback (when defer?
                             (or (deferred-callback ctx init)
                                 (let [partial-callback? (inline-partial-callback? ctx init)]
                                   (when (or partial-callback? (inline-callback? ctx init))
                                     (let [callback (local-callback (dissoc ctx :pending-callbacks) init partial-callback?)]
                                       (vswap! pending conj callback)
                                       callback)))))
                  transducer (when (and defer? (not callback) (:pending-transducers ctx))
                               (capture-transducer ctx init (:pending-transducers ctx)))
                  tag (when sym (env/tag-node p))
                  when-test (when (and sym (not callback) (not transducer) (empty? (:directives p))
                                       (or (nil? tag) (not (env/primitive-tag? tag))))
                              (saved-when-test ctx init))
                  when-inputs (when when-test (when-test-bindings ctx when-test))
                  alternatives (when (and when-test (nil? tag))
                                 (or (get (::disjunctions ctx) (get (:binding-ids ctx) (plain-local ctx when-test)))
                                     (disjunction-inputs ctx when-test)))
                  direct-when (when (and when-inputs (nil? tag) (plain-local ctx when-test)) when-inputs)
                  seq-input (when (and when-test (nil? tag) (= 2 (count (:children when-test)))
                                       (= 'clojure.core/seq (proofs/stable-proof-head ctx when-test))
                                       (proofs/stable-collection-callable? ctx 'clojure.core/seq))
                              (stable-counted-vector ctx (second (:children when-test))))
                  plain-binding? (and sym (empty? (:directives p)) (not (env/tag-node p)))
                  input-proof (when plain-binding? (guarded-input ctx init))
                  thread-result (when (and input-proof (not (::opaque-root-redefs? ctx))
                                           (#{"some->" "some->>"} (name (:val (first (:children init))))))
                                  (volatile! false))
                  when-result (when (or direct-when alternatives seq-input) (volatile! false))
                  ty (cond
                       callback (callback-local-type callback)
                       transducer (record! ctx init (:type transducer))
                       :else (let [analysis (cond-> ctx
                                               when-result (assoc ::saved-when [init when-result])
                                               thread-result (assoc ::saved-thread [init thread-result]))
                                   inferred (infer (non-tail analysis) init)]
                               (stored-value inferred)))
                  _ (when on-init (on-init ctx p init ty))
                  why (why-of ctx init ty)
                  captured (when (and sym (not (env/tag-node p))) (condition-capture ctx init))
                  non-nil-deps (if (and when-result @when-result (not seq-input))
                                 (with-meta (merge alternatives direct-when)
                                   {::requires-truthy? true ::any-input? (boolean alternatives)})
                                 (when (and sym (#{:union :unknown} (:t ty))
                                            (empty? (:directives p)) (not (env/tag-node p)))
                                   (if (and thread-result @thread-result)
                                     {(first input-proof) (second input-proof)}
                                     (conditional-non-nil-dependencies ctx init))))
                  compiler-class (when (and sym (not (env/tag-node p))) (compiler-value-class ctx init))
                  scoped-class? (and compiler-class
                                     (or (logical-compiler-form? ctx init)
                                         (and (not (env/tag-node init))
                                              (contains? (::compiler-receiver-hints ctx) (plain-local ctx init)))))
                  input (when (and plain-binding? (#{:coll :union} (:t ty))) (nonempty-input ctx init))
                  positions (when (and plain-binding? (= :map-of (:t ty))) (position-vector-id ctx init))
                  ;; (if valid? (filterv ...) []) can produce a union of set shapes.
                  subset (when (and plain-binding? (or (= :set (:kind ty)) (= :union (:t ty)))
                                    (or (= :list (:op init)) (::vector-subsets ctx)))
                           (subset-vector-id ctx init))
                  disjunction (when plain-binding? (disjunction-inputs ctx init))
                  count-id (when (and plain-binding? (= :coll (:t ty)) (= :vector (:kind ty)))
                             (repeated-vector-count-id ctx init))
                  axes (when (and plain-binding? (= :list (:op init)))
                         (padded-vector-axes ctx init count-id))
                  next-ctx (cond-> (note-binding-stop ctx ty) (not= t/never ty) (call-success-context init))
                  ctx' (bind-pattern next-ctx p ty why (stable-path ctx init)
                                     (when (or (and sym why)
                                               (and plain-binding? (#{:unknown :union} (:t ty)) (not (:quiet ctx))))
                                       (binding-initializer ctx init why)))
                  binding-id (get-in ctx' [:binding-ids sym])
                  alias (when (and plain-binding? (::transient-kind ty)) (builder-source-id ctx init))]
              (when-not callback (record! ctx p (get-in ctx' [:locals (:val p)] ty)))
              (cond-> ctx'
                positions (update-in [::position-maps positions] (fnil conj #{}) binding-id)
                subset (assoc-in [::vector-subsets binding-id] subset)
                alias (assoc-in [::builder-aliases binding-id] alias)
                (and transducer (not= t/never ty)) (assoc-in [:local-transducers sym] transducer)
                captured (assoc-in [:conditions sym] captured)
                input-proof (assoc-in [::guarded-inputs binding-id] input-proof)
                non-nil-deps (assoc-in [::conditional-non-nil (get-in ctx' [:binding-ids sym])] non-nil-deps)
                when-inputs (assoc-in [::when-test-bindings binding-id] when-inputs)
                (and seq-input @when-result) (assoc-in [::seq-callbacks binding-id] seq-input)
                input (assoc-in [::nonempty-inputs binding-id] input)
                (and input (#{'clojure.core/map 'clojure.core/mapv} (proofs/stable-proof-head ctx init)))
                (update-in [::mapped-outputs (second input)] (fnil conj []) [sym binding-id true])
                disjunction (assoc-in [::disjunctions binding-id] disjunction)
                count-id (update-in [::repeated-vector-counts count-id] (fnil conj #{}) binding-id)
                axes (assoc-in [::rectangular-vector-axes binding-id] axes)
                axes (update ::rectangular-sizes (fnil into #{}) axes)
                compiler-class (assoc-in [:compiler-local-classes sym] compiler-class)
                scoped-class? (update ::compiler-receiver-hints (fnil conj #{}) sym)
                (and sym (compiler-knows? ctx init)) (update :hinted (fnil conj #{}) sym))))
          ctx (partition 2 (:children bindings))))

(defn- invalid-seq-source [ctx type]
  (unsupported-sequence-member ctx type guards/non-seqable-input?))

(defn- invalid-count-or-seq? [member]
  ;; empty? and bounded-count bypass seq for Counted values, including transients.
  (and (guards/non-seqable-input? member) (not= :counted (guards/counted-status member))))

(defn- comprehension-stop [lower]
  (reduced {:lower 0 :upper 0 :no-normal-exit? (pos? lower)}))

(defn- comprehension-element [ctx member]
  (let [items (:items member)]
    (if (and (seq items) (<= (count items) 16)
             (every? #(and (= :lit (:t %)) (ident? (:val %))) items))
      (apply t/union items)
      (elem-type ctx member))))

(defn- counted-range-receiver [ctx head binding source]
  (when (and (= :sym (:op binding)) (empty? (:directives binding)) (not (env/tag-node binding))
             (= :list (:op source)) (= 2 (count (:children source)))
             (#{'for 'doseq} head) (not (:guards-disabled? ctx))
             (= 'range (proofs/builtin-head ctx source)))
    (when-let [receiver (counted-vector-source ctx (second (:children source)))]
      (when (every? #(proofs/stable-collection-callable? ctx %)
                    (conj '[clojure.core/range clojure.core/int? clojure.core/seq clojure.core/first
                            clojure.core/rest clojure.core/next clojure.core/chunked-seq?
                            clojure.core/chunk-first clojure.core/chunk-rest clojure.core/count
                            clojure.core/int clojure.core/< clojure.core/unchecked-inc
                            clojure.core/when-first clojure.core/cons clojure.core/concat]
                          (symbol "clojure.core" (name head))))
        receiver))))

(defn- bind-position-key [ctx bound head p init element]
  (if-let [source-id (when (and (::position-maps ctx) (#{'for 'doseq} head)
                                 (= :sym (:op p)) (empty? (:directives p)) (not (env/tag-node p))
                                 (not (:guards-disabled? ctx))
                                 (every? stable-dictionary-key? (t/members (:env ctx) element))
                                 (every? #(proofs/stable-collection-callable? ctx %)
                                         '[clojure.core/seq clojure.core/first clojure.core/next
                                           clojure.core/chunk-first clojure.core/chunk-rest clojure.core/nth]))
                        (or (stable-counted-vector ctx init) (subset-vector-id ctx init)))]
    (let [key-id (get-in bound [:binding-ids (:val p)])]
      (reduce #(update %1 ::present-map-keys (fnil conj #{}) [%2 key-id])
              bound (get (::position-maps ctx) source-id)))
    bound))

(defn- bind-seq-pairs [ctx head bindings & [eager? deferred-for?]]
  (reduce (fn [{:keys [ctx lower upper assumption] :as state} [p init]]
            (if (= :kw (:op p))
              (case (:val p)
                :let (let [bound (bind-pairs ctx init)]
                       (if (and eager? (::binding-stop bound))
                         (comprehension-stop lower)
                         (assoc state :ctx bound)))
                (:when :while) (let [[yes no] (condition-contexts ctx init)]
                                 (cond
                                   yes (cond-> (assoc state :ctx yes) no (assoc :lower 0))
                                   (and eager? (nil? no)) (comprehension-stop lower)
                                   :else (reduced nil)))
                state)
              (let [source (eff ctx (infer ctx init))
                    ;; The first source expression runs immediately. Destructuring,
                    ;; qualifiers, nested sources and the body run on realization.
                    ctx (if deferred-for? (dissoc ctx ::expected-npe) ctx)
                    {compatible false incompatible true} (group-by guards/non-seqable-input?
                                                                    (t/members (:env ctx) source))
                    _ (when-let [bad (first incompatible)]
                        (report! ctx init "TSP2345" (str head " cannot sequence " (t/show bad))))
                    entries (apply t/union (map #(or (map-entry-sequence %) %) compatible))
                    {lo :lower hi :upper element :element} (sequence-summary ctx entries comprehension-element)]
                (if (and eager? (= t/never source))
                  (comprehension-stop lower)
                  (let [receiver (when-not (= 0 hi) (counted-range-receiver ctx head p init))
                        element (if (and receiver (nil? (fixed-integer-bounds ctx element)))
                                  (t/fixed-int-range 0 Integer/MAX_VALUE)
                                  element)
                        receiver-id (when receiver (get-in ctx [:binding-ids (:val receiver)]))
                        bound (bind-pattern (cond-> ctx receiver (counted-vector-body receiver)) p
                                            (t/with-assumption element (t/assumption source)))
                        bound (bind-position-key ctx bound head p init element)
                        index-id (when receiver-id (get-in bound [:binding-ids (:val p)]))]
                    {:ctx (cond-> bound index-id (update ::index-below-count (fnil conj #{}) [receiver-id index-id]))
                     :lower (*' lower lo)
                     :upper (cond
                              (or (= 0 upper) (= 0 hi)) 0
                              (and upper hi) (*' upper hi))
                     :assumption (or assumption (t/assumption source))})))))
          {:ctx ctx :lower 1 :upper 1}
          (partition 2 (:children bindings))))

(defn- conditional-function [ctx form]
  (get-in ctx [:env :conditional-functions [(get-in ctx [:file :file]) (:pos form)]]))

(defn- body-initializers [ctx form]
  (case (proofs/builtin-head ctx form)
    (def defonce) (when-let [name (env/initialized-var (:file ctx) form)] [name])
    (defn defn-) (when-let [name (:sym (conditional-function ctx form))] [name])
    do (mapcat #(body-initializers ctx %) (args-of form))
    time (let [[expr & more] (args-of form)]
           (when (and expr (empty? more)) (body-initializers ctx expr)))
    clojure.test/with-test (when-let [definition (first (args-of form))]
                             (body-initializers ctx definition))
    nil))

(defn- form-continuation [ctx node]
  (let [[tracked continuation] (::form-continuation ctx)]
    (when (identical? node tracked)
      continuation)))
