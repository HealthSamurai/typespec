(in-ns 'typespec.check)

(defn- lookup-return [ctx {:keys [steps fallback]} source args]
  (let [value #(if (integer? %) (nth args % nil) %)]
    (reduce (fn [current [operation key default]]
              (let [missing (value default)]
                (case operation
                  :position (or (parameter-position-result ctx key current nil nil) (reduced fallback))
                  :nth (or (parameter-position-result ctx 'clojure.core/nth current (eff ctx (value key)) missing)
                           (reduced fallback))
                  :keyword (apply-key-lookup ctx nil key key [current missing])
                  :get (checked-get ctx nil nil current (eff ctx (value key)) missing)
                  :get-in (if (stable-get-in-indexing? ctx)
                            (let [path (mapv value key)]
                              (t/with-assumption
                               (path-value ctx nil current nil (map #(vector nil %) path) missing)
                               (some t/assumption path)))
                            (reduced fallback)))))
            source steps)))

(defn- select-case-return [ctx {:keys [results default fallback has-default? index]} arg sites]
  (if (or (:guards-disabled? ctx) (::opaque-root-redefs? ctx))
    fallback
    (let [input (eff ctx arg)
          members (t/members (:env ctx) input)
          select (fn [{:keys [t val] :as member}]
                   (when (and (finite-value? member)
                              (or (= :nil t) (keyword? val) (string? val) (boolean? val)))
                     (t/with-assumption (or (get results val default) fallback) (t/assumption member))))
          types (when (<= 1 (count members) 32) (mapv select members))]
      (if (and types (every? some? types))
        (t/with-assumption (apply t/union types) (t/assumption input))
        (let [id (when (::excluded-case-labels ctx)
                   (get (:binding-ids ctx) (plain-local ctx (nth sites index nil))))
              excluded (get (::excluded-case-labels ctx) id)
              remaining (when (some #(contains? results %) excluded)
                          (cond-> (vals (apply dissoc results excluded)) has-default? (conj default)))]
          ;; An opaque arm (including the default) must keep the original union.
          (if (and (seq remaining) (every? some? remaining))
            (t/with-assumption (apply t/union remaining) (t/assumption input))
            fallback))))))

(declare ^:private partition-by-result ^:private shuffle-result ^:private flattened-sequence)

(defn- choice-parts [env [op pred :as plan] test]
  ;; A collection interface alone does not rule out a custom Number
  ;; or a value implementing several collection interfaces.
  (let [kind (when (and (#{:map :coll} (:t test)) (not (:platform test)))
               (editable-kind test))]
    (if (and kind (#{:predicate :integer} op))
      (if (= kind (some-> pred name symbol primitive-predicates first))
        [test t/never] [t/never test])
      (guards/split env plan test))))

(defn- guard-result [ctx plan input fallback]
  (if (or (:guards-disabled? ctx) (::opaque-root-redefs? ctx))
    fallback
    (let [[yes no] (choice-parts (assoc (:env ctx) :strict-nil true) plan (eff ctx input))]
      (t/with-assumption
       (cond (= t/never yes no) t/never
             (= t/never yes) (t/lit false)
             (= t/never no) (t/lit true)
             :else fallback)
       (t/assumption input)))))

(defn- unary-predicate-result [ctx operator input fallback]
  (if (or (:guards-disabled? ctx) (not (proofs/stable-collection-callable? ctx operator)))
    fallback
    (let [head (symbol (name operator))
          env (assoc (:env ctx) :strict-nil true)
          plan (unary-predicate-plan operator)]
      (cond
        (#{'even? 'odd?} head)
        (if (and (proofs/stable-proof-var? env 'clojure.core/integer?)
                 (or (= 'even? head) (and (proofs/stable-proof-var? env 'clojure.core/even?)
                                         (proofs/stable-proof-var? env 'clojure.core/not))))
          (refine-unary-result ctx input fallback (unary-callback-refiners head))
          fallback)

        plan (guard-result ctx plan input fallback)
        :else fallback))))

(defn- choice-value [ctx operand args]
  (cond
    (integer? operand) (nth args operand)
    (:steps operand) (lookup-return ctx (assoc operand :fallback t/unknown)
                                    (nth args (:index operand)) args)
    :else operand))

(defn- parameter-choice-return [ctx {:keys [arity subject plan positive negative fallback]} args]
  (if (= arity (count args))
    (let [env (assoc (:env ctx) :strict-nil true)
          test (eff ctx (choice-value ctx subject args))
          [yes no] (cond
                     plan (choice-parts env plan test)
                     (or (::t/truthy? test) (boolean-cast-preserves-truth? env test))
                     [(truth-part env test true) (truth-part env test false)]
                     :else [test test])
          branch (fn [operand part]
                   (cond
                     (= t/never part) t/never
                     ;; Only the binding or a direct parameter denotes the
                     ;; tested value. A repeated lookup is a separate read.
                     (or (= :bound operand) (and (integer? operand) (= subject operand))) part
                     :else (choice-value ctx operand args)))]
      (t/with-assumption (t/union (branch positive yes) (branch negative no))
                         (t/assumption test)))
    fallback))

(defn- parameter-logical-return [ctx {:keys [arity operands and? fallback]} args]
  ;; Arguments to the function have already been evaluated. Inside its
  ;; body and/or return the first stopping value or the final operand.
  (if (= arity (count args))
    (let [env (assoc (:env ctx) :strict-nil true)]
      (loop [[operand & more] operands, out t/never]
        (let [value (choice-value ctx operand args)]
          (if more
            (let [test (eff ctx value)
                  split? (or (::t/truthy? test) (boolean-cast-preserves-truth? env test))
                  stop (if split? (truth-part env test (not and?)) test)
                  out (t/with-assumption (t/union out stop) (t/assumption test))]
              (if (and split? (= t/never (truth-part env test and?)))
                out
                (recur more out)))
            (t/union out value)))))
    fallback))

(defn- mapped-vector-return [ctx {:keys [index fallback composed? consumer]} args]
  (let [callback (nth args index nil)
        flatten? (= consumer 'clojure.core/into)
        arities (when (= :fn (:t callback)) (matching-arities callback 1))
        returns (mapv :ret arities)]
    (if (and (not (:platform callback)) (not (t/assumption callback))
             (proofs/stable-collection-callable? ctx consumer)
             (or (not composed?) (proofs/stable-collection-callable? ctx 'clojure.core/comp))
             (or (not flatten?) (proofs/stable-collection-callable? ctx 'clojure.core/mapcat)))
      (let [opaque (if (= :unknown (:t callback)) callback
                       (when (= 1 (count returns)) (first returns)))]
        (cond
          ;; Keep the unknown element, but point to the caller's actual
          ;; dependency instead of the wrapper's untyped parameter.
          (and (= :unknown (:t opaque)) (t/unknown-source opaque)
               (not (:platform opaque)) (not (t/assumption opaque)))
          (assoc fallback :of (t/with-unknown-source t/unknown (t/unknown-source opaque)))

          (and (seq returns)
               (every? #(and % (not (#{:never :unknown :any} (:t %)))
                             (not (:platform %)) (not (t/assumption %))
                             (or (not flatten?) (and (= :coll (:t %)) (:of %)))) returns))
          (assoc fallback :of (apply t/union (if flatten? (map :of returns) returns)))

          :else fallback))
      fallback)))

(defn- mapped-sum-return [ctx node {:keys [index fallback composed? consumer source-index]} args sites]
  (let [callback (nth args index nil)
        env (:env ctx)
        arities (when (= :fn (:t callback)) (matching-arities callback 1))
        returns (mapv :ret arities)]
    (if (and (seq arities) (not (t/assumption callback))
             (proofs/stable-collection-callable? ctx consumer)
             (proofs/stable-collection-callable? ctx 'clojure.core.protocols/coll-reduce)
             (proofs/stable-collection-callable? ctx 'clojure.core/map)
             (proofs/stable-collection-callable? ctx 'clojure.core/+)
             (or (not composed?) (proofs/stable-collection-callable? ctx 'clojure.core/comp))
             (every? #(and % (not= % t/never) (not (t/assumption %))) returns))
      (cond
        (every? #(= :proved (:status (t/contract-sub-result env (eff ctx %) t/fixed-integer-type))) returns)
        t/fixed-integer-type

        ;; The mapper may never run on an empty input. Only reject a disjoint
        ;; scalar result when an actual vector guarantees a reduction step.
        (and source-index (not composed?) (= (count sites) (count args))
             (let [source (nth args source-index nil)]
               (and (= :vector (:kind source)) (not (:platform source)) (not (t/assumption source))
                    (pos? (first (length/bounds source)))))
             (every? #(disjoint-scalars? env (t/prim :number) %) returns))
        (do (report! ctx (or (nth sites index nil) node) "TSP2345"
                     (str "mapped sum expects a numeric callback result, got " (t/show (apply t/union returns))))
            t/never)

        :else fallback)
      fallback)))

(defn- parameter-literal-return [ctx {:keys [arity field slots fallback]} args]
  (if (= arity (count args))
    (let [fields (reduce (fn [fields [k i]] (assoc fields k (dissoc (nth args i) :fresh)))
                         (field fallback) slots)]
      ;; Repeated fields can double the expanded type at every nested call.
      (if (<= (bounded-count (inc map-path-budget) (tree-seq coll? seq fields)) map-path-budget)
        (cond-> (assoc fallback field fields)
          (= field :items) (assoc :of (literal-element-type ctx fields)))
        fallback))
    fallback))

(defn- memoized-arity [arity]
  ;; Clojure cache keys use equality. A vector and a list with the same
  ;; elements can hit the same entry, so don't project the current input
  ;; into a result that may have been computed from an earlier input.
  (let [signature (dissoc arity :deferred-call :captured-args :composition :map-edits
                          :record-fields ::arithmetic-operator)
        descriptor (:deferred-call arity)
        op (:op descriptor)]
    (cond
      (and (= :unary-identity op) (not (:composition arity)) (not (:captured-args arity)))
      (assoc signature :ret t/unknown :deferred-call {:op :memoized-identity})

      ;; fnil validates the substituted inputs against the wrapped function.
      ;; Keep that call, using its cache-safe return contract.
      (and (= :fnil op) (not (:composition arity))
           (seq (get-in descriptor [:target :type :arities]))
           (not (get-in descriptor [:target :projection])))
      (assoc arity :deferred-call
             (update-in descriptor [:target :type :arities] #(mapv memoized-arity %)))

      ;; Deferred combinators may enforce input requirements beyond :params.
      ;; Check those calls but discard the input-specific return refinements.
      (or descriptor (:composition arity))
      (assoc signature :deferred-call {:op :memoized-call :arity arity})

      :else signature)))

(defn- memoized-callable [ctx site input]
  (let [{:keys [type]} (checked-call-target ctx 'memoize site input)
        shape (or (when (#{:fn :all} (:t type)) type)
                  (composition-entry (composition-projection ctx site type)))]
    (cond
      (= t/never type) t/never
      (= :all (:t shape)) shape
      (seq (:arities shape)) (t/with-assumption (update shape :arities #(mapv memoized-arity %))
                                                (t/assumption type))
      :else (located-unknown-result type))))

(defn- memoized-identity-result [ctx input]
  (t/with-assumption
   (apply t/union
          (for [member (t/read-members (assoc (:env ctx) :strict-nil true) (eff ctx input))]
            (cond
              (#{:unknown :any :never} (:t member)) member
              (or (= :nil (:t member))
                  (and (= :lit (:t member))
                       (some #(% (:val member)) [string? keyword? boolean? char?]))
                  (and (= :prim (:t member)) (#{:string :keyword :boolean :char} (:name member)))) member
              (t/sub? (:env ctx) member t/integer-type) t/integer-type
              (t/sub? (:env ctx) member (t/prim :number)) (t/prim :number)
              :else t/unknown)))
   (t/assumption input)))

(defn- trampoline-terminal [ctx site result]
  ;; Only functions are continuations. Keywords, vectors, sets and maps
  ;; implement IFn too, but trampoline returns them as ordinary values.
  (let [env (:env ctx)
        remaining (volatile! map-path-budget)]
    (letfn [(finish [type depth]
              (if (or (zero? depth) (not (pos? @remaining)))
                t/unknown
                (t/with-assumption
                 (reduce (fn [out member]
                           (if (neg? (vswap! remaining dec))
                             (reduced t/unknown)
                             (t/union out
                                      (case (:t member)
                                        (:fn :all)
                                        (let [value (apply-type ctx member [] site "trampoline continuation" true)]
                                          (finish value (dec depth)))
                                        :prim (if (= :fn (:name member)) t/unknown member)
                                        :class (if-let [^Class cls (t/load-class (:name member))]
                                                 (if (or (.isAssignableFrom clojure.lang.Fn cls)
                                                         (.isAssignableFrom cls clojure.lang.Fn))
                                                   t/unknown member)
                                                 t/unknown)
                                        member))))
                         t/never (t/members env (eff ctx type)))
                 (t/assumption type))))]
      (finish result 32))))

(defn- trampoline-exit [ctx branch]
  (cond
    (literal-node? branch) {:result (literal-type (:val branch))}
    (and (inline-callback? ctx branch)
         (or (= :fn-lit (:op branch)) (= :vector (get-in branch [:children 1 :op]))))
    (let [[{:keys [fixed rest body]} :as bodies] (fn-bodies branch)
          call (first body)]
      (when (and (= 1 (count bodies) (count body)) (empty? fixed) (not rest)
                 (= :list (:op call)) (not (env/tag-node call)))
        (when-let [target (proofs/guard-symbol ctx (first (:children call)))]
          {:next [target (count (args-of call))]})))))

(defn- trampoline-exits [env [sym argc]]
  (let [{:keys [pfile parts source bindings] :as entry} (get (:vars env) sym)
        [{:keys [params body]} :as bodies] (:arities parts)
        form (first body)]
    (when (and (= :hints source) (= 1 (get (:root-definitions env) sym))
               (proofs/stable-proof-var? env sym) (not (dynamic-definition? entry)) (empty? bindings)
               (= 1 (count bodies) (count body)) (= argc (count (:children params)))
               (every? #(and (= :sym (:op %)) (not= '& (:val %))) (:children params))
               (plain-conditional-return? form))
      (let [ctx {:env env :file pfile :locals (zipmap (map :val (:children params)) (repeat t/unknown))}
            branches (if (and (= 'if (proofs/builtin-head ctx form)) (= 4 (count (:children form))))
                       (drop 2 (:children form))
                       [form])
            exits (mapv #(trampoline-exit ctx %) branches)]
        (when (every? some? exits) exits)))))

(defn- recursive-trampoline-result [ctx site argc]
  ;; A provisional recursive signature ends in unknown. Recover the union
  ;; of literal exits only if every other branch is a known zero-arg step.
  (when (and (not (:guards-disabled? ctx)) (empty? (:directives site)) (not (env/tag-node site)))
    (when-let [root (proofs/guard-symbol ctx site)]
      (loop [pending (list [root argc]) visited #{} result t/never]
        (if-let [step (first pending)]
          (cond
            (visited step) (recur (rest pending) visited result)
            (>= (count visited) 32) nil
            :else
            (when-let [exits (trampoline-exits (:env ctx) step)]
              (recur (into (rest pending) (keep :next exits))
                     (conj visited step) (reduce t/union result (keep :result exits)))))
          (when-not (= t/never result) result))))))

(defn- trampoline-result [ctx [site & args] [callback & inputs]]
  (let [type (or (referenced-var-value ctx site callback) callback)]
    (cond
      (or (::representative-spread? ctx)
          (not (proofs/stable-collection-callable? ctx 'clojure.core/trampoline))
          (not (proofs/stable-collection-callable? ctx 'clojure.core/fn?))
          (and (seq inputs) (not (proofs/stable-collection-callable? ctx 'clojure.core/apply)))) t/unknown
      (::callback-arity-error (meta type)) t/never
      :else
      (let [members (t/members (:env ctx) (eff ctx type))
            inputs (vec inputs)
            args (vec args)]
        (if (> (bounded-count (inc map-path-budget) members) map-path-budget)
          t/unknown
          (let [initial (apply t/union
                               (for [member members]
                                 (call-inferred-target ctx site (checked-call-target ctx 'trampoline site member)
                                                       inputs args)))
                result (trampoline-terminal ctx site initial)]
            (t/with-assumption
             (or (when (and (= :unknown (:t result)) (= :fn (:t type)) (= :union (:t initial)))
                   (recursive-trampoline-result ctx site (count inputs)))
                 result)
             (t/assumption type))))))))

(defn- replacement-value [ctx table item]
  ;; Like core/replace, look up an entry, not the truthiness of its value.
  (let [env (:env ctx)]
    (cond
      (= :nil (:t table)) item
      (and (not (finite-value? item)) (bounded-closed-map-lookup? [table] [item]))
      (apply t/union item (indexed-map-values env [table] [item]))

      :else
      (let [entry (if (vector-member? table)
                    (find-vector-entry ctx table item)
                    (find-map-entry ctx table item))]
        (apply t/union
               (for [member (t/members env entry)]
                 (case (:t member)
                   :nil item
                   :coll (or (second (:items member)) t/unknown)
                   t/unknown)))))))

(defn- replacement-mapper [ctx site table upper]
  (let [env (:env ctx)
        tables (t/read-members env (eff ctx table))
        invalid (when-not (= 0 upper)
                  (some #(when (or (set-type? %)
                                   (#{"clojure.lang.PersistentList" "clojure.lang.LazySeq"} (:jvm-class %))
                                   (unsupported-find-literal? ctx site)
                                   (unsupported-lookup-member? % associative-lookup-classes))
                           %)
                        tables))]
    (when invalid
      (report! ctx site "TSP2345" (str "replace cannot look up an entry in " (t/show invalid))))
    (fn [type]
      (let [items (t/read-members env (eff ctx type))]
        (cond
          (= t/never type) t/never
          (or invalid (> (* (count tables) (count items)) map-path-budget)) t/unknown
          :else
          (t/with-assumption
           (apply t/union (for [source tables item items] (replacement-value ctx source item)))
           (or (t/assumption table) (t/assumption type))))))))

(defn- replacement-kind [member]
  ;; The vector branch is eager. A general collection contract permits
  ;; either a vector or a lazy seq, even if all its elements are known.
  (cond
    (vector-member? member) :vector
    (or (#{:unknown :any} (:t member))
        (and (= :coll (:t member)) (not (#{:seq :set} (:kind member))))
        (#{:sequential :coll} (:name member))) :sequential
    (= :class (:t member))
    (if-let [^Class cls (t/load-class (:name member))]
      (cond (.isAssignableFrom clojure.lang.IPersistentVector cls) :vector
            (.isAssignableFrom cls clojure.lang.PersistentVector) :sequential
            :else :seq)
      :sequential)
    :else :seq))

(defn- replacement-result [ctx site table source]
  (let [members (mapv #(or (map-entry-sequence %) %) (t/read-members (:env ctx) (eff ctx source)))
        empty-input? (every? #(= 0 (second (sequence-member-bounds %))) members)
        transform (replacement-mapper ctx site table (when empty-input? 0))]
    (t/with-assumption
     (apply t/union
            (for [member members
                  :let [[lo hi] (sequence-member-bounds member)
                        kind (replacement-kind member)
                        items (ordered-reduction-items member)
                        output (when (and items (<= (count items) map-path-budget)) (mapv transform items))
                        element (cond (= 0 hi) t/never
                                      output (apply t/union output)
                                      :else (transform (member-element member)))
                        result (cond-> (length/with-bounds (coll-of kind element) lo hi)
                                 output (assoc :items output))]]
              (if (= :seq kind) (lazy-seq-shape result) result)))
     (or (t/assumption source) (t/assumption table)))))
