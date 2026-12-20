(in-ns 'typespec.check)

(defn- literal-collection-count [node]
  (cond
    (#{:vector :set} (:op node)) (count (:children node))
    (and (= :quote (:op node)) (= :list (:op (first (:children node)))))
    (count (:children (first (:children node))))))

(defn- reduced-type? [ty]
  (and (= :class (:t ty)) (= (:name reduced-class) (:name ty))))

(defn- reducer-var [ctx f]
  (when (and (empty? (:directives f)) (not (env/tag-node f)))
    (when-let [sym (proofs/guard-symbol ctx f)]
      (when-not (= :extern (get-in ctx [:env :vars sym :source]))
        sym))))

(def ^:private collection-reducers
  '{clojure.core/conj conj clojure.core/into into
    clojure.core/assoc assoc clojure.core/assoc-in assoc-in
    clojure.core/concat concat clojure.core/dissoc dissoc
    clojure.core/merge merge
    clojure.set/intersection intersection clojure.set/difference difference})

(def ^:private collection-reducer-type
  {:t :fn :arities [{:params [] :rest t/unknown :ret t/unknown}]})

(declare completing-type)

(defn- reduction-function [ctx f calls]
  (let [expected {:t :fn :arities (mapv #(hash-map :params % :ret t/unknown) calls)}
        ty (cond
             (callback-node? ctx f) (infer ctx f expected)
             (and (= 'completing (proofs/builtin-head ctx f))
                  (proofs/stable-collection-callable? ctx 'clojure.core/completing))
             (record! ctx f (completing-type ctx f calls))
             :else (infer ctx f))
        sym (reducer-var ctx f)
        reducer (get collection-reducers sym)]
    (cond
      (and reducer (not (proofs/stable-proof-var? (:env ctx) sym))) t/unknown
      (= :ref (:t ty)) (t/resolve-t (:env ctx) ty)
      (and reducer (case reducer
                     merge (and (= ty (get core/table sym)) (not (:guards-disabled? ctx)))
                     (conj assoc assoc-in dissoc into) (or (= :unknown (:t ty)) (= ty (get builtins/collection-callable-types sym)))
                     (= :unknown (:t ty))))
      (with-meta collection-reducer-type {::collection-reducer reducer})
      :else ty)))

(defn- completion-arity [n type node]
  (let [arities (matching-arities type n)
        known (when (and (= 1 (count arities)) (not (:kwargs (first arities)))) (first arities))]
    {:params (if known (vec (take n (concat (:params known) (repeat (:rest known)))))
                       (vec (repeat n t/unknown)))
     :ret (get known :ret t/unknown)
     :deferred-call (if node
                      {:op :completion-stage
                       :target {:type type :label (or (:display node) (parse/unparse node))
                                :collection-reducer (::collection-reducer (meta type))}}
                      {:op :unary-identity :operator 'clojure.core/identity})}))

(defn- completed-reducer-type [step step-type finish finish-type]
  (if (some #{t/never} [step-type finish-type])
    t/never
    (t/with-assumption
     ^{::t/fn-instance true} {:t :fn :arities [(completion-arity 0 step-type step)
                       (completion-arity 1 finish-type finish)
                       (completion-arity 2 step-type step)]}
     (or (t/assumption step-type) (t/assumption finish-type)))))

(defn- completing-type [ctx node calls]
  (let [[step finish :as args] (args-of node)]
    (if-not (<= 1 (count args) 2)
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "completing expects 1 or 2 arguments")
          t/unknown)
      (let [{completion true reduction false} (group-by #(= 1 (count %)) calls)
            step-type (reduction-function ctx step (vec reduction))
            finish-type (when finish (reduction-function ctx finish (vec completion)))]
        (completed-reducer-type step step-type finish finish-type)))))

(defn- indirect-function-constructor [ctx node head sites inputs]
  ;; The caller has already checked these arguments. Reuse their types even
  ;; when a spread or a partial capture has no corresponding source form.
  (let [site (first sites)
        input (first inputs)]
    (case head
      comp (if (seq inputs) (or (compose-functions ctx sites inputs) t/unknown) comp-identity)
      partial (if (next inputs)
                (or (partial-function ctx node site (subvec sites 1) inputs) t/unknown)
                input)
      juxt (juxt-type (mapv #(checked-call-target ctx head %1 %2) sites inputs))
      fnil (fnil-result (checked-call-target ctx head site input) (subvec inputs 1))
      constantly (constant-function input)
      comparator (comparator-result ctx site input)
      completing (completed-reducer-type site input (second sites) (second inputs)))))

(defmethod special 'completing [ctx node _]
  (completing-type ctx node []))

(defn- map-conj-domain [ty]
  (case (:t ty)
    :map-of (select-keys ty [:t :k :v])
    :map (or (map-index-domain ty)
             (if (:complete-keys? ty)
               (let [entries (remove (comp #{t/never} val) (concat (:req ty) (:opt ty)))]
                 {:t :map-of :k (apply t/union (map (comp t/lit key) entries))
                  :v (apply t/union (map val entries))})
               {:t :map-of :k t/unknown :v t/unknown}))
    :prim (when (= :map (:name ty)) {:t :map-of :k t/unknown :v t/unknown})
    nil))

(defn- conj-map-input [ctx f operation ty]
  (let [[lo hi] (length/bounds ty)
        vector? (vector-member? ty)]
    (or (map-conj-domain ty)
        (cond
          (or (= :nil (:t ty)) (= (t/lit "") ty))
          {:t :map-of :k t/never :v t/never}
          (and vector? (= lo hi 2))
          (let [[k v] (or (:items ty) (repeat 2 (:of ty)))] {:t :map-of :k k :v v})
          (or (= :lit (:t ty)) (contains? scalar-primitives (:name ty))
              (and vector? (or (> lo 2) (and hi (< hi 2)))))
          (do (report! ctx f "TSP2345" (str operation " cannot add " (t/show ty) " to a map")) t/never)
          :else nil))))

(defn- conj-map-step [ctx f target items & [operation]]
  (let [branches (mapv #(mapv (partial conj-map-input ctx f (or operation "conj")) (t/members (:env ctx) %)) items)
        domains (cons target (remove #{t/never} (mapcat identity branches)))]
    (cond
      (some #(every? #{t/never} %) branches) t/never
      (some nil? domains) t/unknown
      :else {:t :map-of :k (apply t/union (map :k domains)) :v (apply t/union (map :v domains))})))

(defn- conj-reducer-member [ctx f target items]
  (let [kind (or (:kind target) (:name target))
        domain (map-conj-domain target)]
    (cond
      (= t/never target) t/never
      (vector-member? target) (append-to-vectors ctx target [target] (t/tuple items))
      (= :nil (:t target)) (length/with-bounds (coll-of :seq (apply t/union items)) 1 nil)
      (#{:set :seq} kind)
      (length/with-bounds (coll-of kind (apply t/union (elem-type ctx target) items)) 1 nil)
      domain (conj-map-step ctx f domain items)
      (or (= :lit (:t target)) (contains? scalar-primitives (:name target)))
      (do (report! ctx f "TSP2345" (str "conj cannot add elements to " (t/show target))) t/never)
      :else t/unknown)))

(defn- conj-reducer-step [ctx f [target & items]]
  (cond
    (nil? target) (t/tuple [])
    (empty? items) target
    :else (let [items (mapv #(dissoc % :fresh) items)]
            (t/with-assumption
             (apply t/union (map #(conj-reducer-member ctx f % items)
                                 (t/members (:env ctx) (eff ctx target))))
             (or (t/assumption target) (some t/assumption items))))))

(defn- reduction-start [ctx f seed]
  (let [sym (reducer-var ctx f)]
    (if (and (= 'clojure.core/conj sym) (proofs/stable-proof-var? (:env ctx) sym))
      (t/with-assumption (or (map-conj-domain seed) seed) (t/assumption seed))
      seed)))

(defn- into-reducer-step [ctx f args]
  (case (count args)
    0 (coll-of :vector t/never)
    1 (first args)
    2 (let [[target source] (mapv #(eff ctx %) args)
            members (t/members (:env ctx) target)]
        (if (every? vector-member? members)
          (checked-vector-into ctx f target members source)
          t/unknown))
    t/unknown))

(defn- assoc-reducer-step [ctx f [target key value :as args]]
  (if (not= 3 (count args))
    (apply-arity! ctx f "assoc" [3] (count args))
    (let [env (:env ctx)
          base (if (seq (finite-lookup-keys env key))
                 target
                 (t/with-assumption
                  (apply t/union
                         (for [member (t/members env target)]
                           (case (:t member)
                             :nil {:t :map-of :k t/never :v t/never}
                             (:map :prim) (or (map-conj-domain member) member)
                             member)))
                  (t/assumption target)))]
      ;; A bounded sequence of vector indexes does not need accumulator widening.
      (if (and *ordered-reduction* (= :lit (:t key)) (integer? (:val key))
               (or (= t/nil-t base)
                   (and (= :map (:t base)) (:complete-keys? base) (not (:record base)))))
        (assoc-key-type ctx base (:val key) (dissoc value :fresh))
        (assoc-entries ctx base [[[f f] [key value]]])))))

(defn- assoc-in-reducer-step [ctx f [target path value :as args]]
  (if (not= 3 (count args))
    (apply-arity! ctx f "assoc-in" [3] (count args))
    (if-let [invalid (unsupported-sequence-member ctx path)]
      (do (report! ctx f "TSP2345" (str "assoc-in cannot read a path from " (t/show invalid)))
          t/never)
      (if-let [paths (seq (fixed-write-paths ctx f (eff ctx path)))]
        (store-map-path-writes ctx target path f value (prepare-map-path-writes ctx target paths))
        t/unknown))))

(defn- reduction-result [ctx f ty args]
  (case (::collection-reducer (meta ty))
    conj (conj-reducer-step ctx f args)
    into (into-reducer-step ctx f args)
    assoc (assoc-reducer-step ctx f args)
    assoc-in (assoc-in-reducer-step ctx f args)
    merge (merge-input-types ctx (mapv #(eff ctx %) args) (repeat (count args) f))
    (intersection difference)
    (set-overlap-result ctx f (::collection-reducer (meta ty)) (repeat (count args) f) args)
    concat (let [type (checked-concat ctx (repeat f) args)]
             ;; The lazy sequence exists even if realizing one of its inputs fails.
             (if (= :unknown (:t type)) (lazy-seq-shape (coll-of :seq t/unknown)) type))
    dissoc (dissoc-call ctx f "dissoc" (vec (repeat (count args) f)) args)
    (if (or (= :all (:t ty)) (seq (:arities ty)))
      (eff ctx (apply-type ctx ty args f (parse/unparse f)))
      t/unknown)))

(defn- split-reduced [ctx ret]
  (let [members (t/members (:env ctx) ret)]
    (if (some reduced-type? members)
      (let [{stopped true continuing false} (group-by reduced-type? members)
            assumed (t/assumption ret)]
        [(t/with-assumption (apply t/union continuing) assumed)
         (t/with-assumption (apply t/union (map reduced-payload stopped)) assumed)])
      [ret t/never])))

(defn- reduction-step [ctx f ty args]
  (split-reduced ctx (reduction-result ctx f ty args)))

(defn- join-collection-fields [env type]
  ;; A common reducer partitions items with (update acc key conj item).
  ;; Only merge maps that agree everywhere except growing vector or set fields.
  ;; Freshness belongs to a literal branch, not to the next accumulator.
  (when (= :union (:t type))
    (let [members (t/members env type)
          base (first members)
          ks (keys (:req base))]
      (when (and (= :map (:t base)) (:complete-keys? base) (seq ks)
                 (not (or (:map-index base) (:record base) (:jvm-class base)))
                 (<= (* (count ks) (count members)) map-path-budget)
                 (every? #(and (= (dissoc base :req :fresh) (dissoc % :req :fresh))
                               (= (set ks) (set (keys (:req %))))
                               (not (t/assumption %))) members))
        (when-let [fields
                   (reduce (fn [fields k]
                             (let [field (apply t/union (map #(get (:req %) k) members))
                                   variants (t/members env field)]
                               (cond
                                 (every? #(= field (get (:req %) k)) members) (assoc fields k field)
                                 (every? vector-member? variants)
                                 (assoc fields k (or (widen-collection-growth env field) field))
                                 (every? #(and (= :coll (:t %)) (= :set (:kind %))
                                               (:of %) (not (:platform %))) variants)
                                 (assoc fields k
                                        (t/with-assumption
                                         (coll-of :set (widen (apply t/union (map :of variants))))
                                         (t/assumption field)))
                                 :else (reduced nil))))
                           {} ks)]
          (t/with-assumption (assoc (dissoc base :fresh) :req fields) (t/assumption type)))))))

(defn- join-indexed-map-growth [env type]
  (when (= :union (:t type))
    (let [members (t/members env type)
          indexed (filter #(= :map-of (:t %)) members)
          first-map (first indexed)
          domain (dissoc first-map :v)]
      (when (and (next indexed) (not (:java-map-classes first-map))
                 (not-any? t/assumption indexed)
                 (every? #(= domain (dissoc % :v)) indexed))
        (let [values (vec (take (inc map-path-budget) (mapcat #(t/members env (:v %)) indexed)))]
          (when (and (seq values) (<= (count values) map-path-budget)
                     (every? #(and (= :map (:t %)) (:complete-keys? %)
                                   (not (or (:map-index %) (:record %) (:jvm-class %) (t/assumption %))))
                             values))
            (let [possible (apply merge-with t/union (map #(merge (:req %) (:opt %)) values))
                  ;; A key is required after the join only if every alternative requires it.
                  {required true optional false}
                  (group-by (fn [[k]] (every? #(contains? (:req %) k) values)) possible)
                  entry-shape (assoc empty-map-shape :req (into {} required) :opt (into {} optional))]
              (t/with-assumption
               (apply t/union (assoc first-map :v entry-shape) (remove (set indexed) members))
               (t/assumption type)))))))))

(defn- merge-tuple-branches [env type width]
  (when (and (= :union (:t type)) (not (:platform type)))
    (let [members (t/members env type)]
      (when (and (<= (* (max 1 width) (bounded-count (inc map-path-budget) members)) map-path-budget)
                 (every? #(and (= :coll (:t %)) (= :vector (:kind %))
                               (vector? (:items %)) (= width (count (:items %))) (not (:platform %)))
                         members))
        (t/with-assumption
         (t/tuple (mapv (fn [index] (apply t/union (map #(nth (:items %) index) members))) (range width)))
         (t/assumption type))))))

(declare ^:private join-accumulator)

(defn- join-tuple-widths [ctx joined]
  ;; Keep [items] and [items size] separate. Pooling their elements would
  ;; put numbers into the items slot and lose the missing size.
  (when (and (= :union (:t joined)) (not (:platform joined)))
    (let [members (t/members (:env ctx) joined)]
      (when (and (every? #(and (= :vector (:kind %)) (vector? (:items %))
                               (not (:platform %))) members)
                 (<= (reduce + (map #(inc (count (:items %))) members)) map-path-budget))
        (let [widths (group-by #(count (:items %)) members)]
          ;; Fall back to ordinary vector widening for growing accumulators.
          (when (<= 2 (count widths) 4)
            (t/with-assumption
             (apply t/union (map #(reduce (partial join-accumulator ctx) %) (vals widths)))
             (t/assumption joined))))))))

(defn- join-accumulator
  ([ctx acc step] (join-accumulator ctx acc step true))
  ([ctx acc step align-positions?]
   (let [step (if (and align-positions? (= :vector (:kind acc)) (:items acc))
                (or (merge-tuple-branches (:env ctx) step (count (:items acc))) step)
                step)]
     (cond
       (and align-positions? (= :coll (:t acc) (:t step)) (= :vector (:kind acc) (:kind step))
            (:items acc) (:items step) (= (count (:items acc)) (count (:items step)))
            (<= (count (:items acc)) map-path-budget))
       (t/with-assumption
        (t/tuple (mapv (fn [before after]
                         (if (= before after) before
                             (join-accumulator ctx (widen before) (widen after) false)))
                       (:items acc) (:items step)))
        (or (t/assumption acc) (t/assumption step)))

       (and (= :coll (:t acc) (:t step)) (= (:kind acc) (:kind step))
            (= (:list-kind? acc) (:list-kind? step)))
       (update (dissoc acc :items :prefix-items :seqable-element :min-count :max-count :entry-map :iterate-seed)
               :of t/union (:of step))

       :else
       (let [joined (t/union acc step)]
         (or (when (and align-positions? (or (= :union (:t acc)) (= :union (:t step))))
               (join-tuple-widths ctx joined))
             (widen-collection-growth (:env ctx) joined)
             (join-collection-fields (:env ctx) joined)
             (join-indexed-map-growth (:env ctx) joined)
             joined))))))

(defn- array-reduction-invariant [ctx seed infer-step]
  (loop [acc seed, iterations 0]
    (let [step (probe ctx #(infer-step % acc))]
      (when-not (= :unknown (:t step))
        ;; Join even nominally equal classes. A later value can lose the
        ;; exact runtime component of a covariant JVM array accumulator.
        (let [joined (join-accumulator ctx acc (widen (dissoc step :fresh)))]
          (cond
            (= acc joined) acc
            (< iterations 7) (recur joined (inc iterations))))))))

(defn- array-reduction-result [ctx index target init body lengths]
  (let [index-sym (:val index)
        target-sym (:val target)
        index-ctx (-> (bind-pattern ctx index (t/lit 0))
                      (assoc-in [:compiler-local-classes index-sym] "long"))
        initial (infer index-ctx init)
        infer-step (fn [c acc]
                     (let [c (bind-pattern c target (dissoc acc :fresh))]
                       (record! c index (get-in c [:locals index-sym]))
                       (record! c target (get-in c [:locals target-sym]))
                       (infer c body)))]
    (cond
      (or (= t/never initial) (= #{0} lengths)) initial

      (and lengths (every? #{0 1} lengths))
      (let [step (infer-step (dissoc index-ctx :recur-target) initial)]
        (when (= :unknown (:t step))
          (unchecked-hof! ctx body "areduce accumulator is not checked" :accumulator))
        (if (contains? lengths 0) (t/union initial step) step))

      :else
      (let [body-ctx (-> index-ctx
                         (update-in [:locals index-sym] widen)
                         (dissoc :recur-target))
            seed (widen (dissoc initial :fresh))
            stable (array-reduction-invariant body-ctx seed infer-step)
            step (infer-step body-ctx (or stable seed))]
        (when (or (nil? stable) (= :unknown (:t step)))
          (unchecked-hof! ctx body "areduce accumulator is not checked" :accumulator))
        (if stable (widen (t/union seed (dissoc step :fresh))) t/unknown)))))

(defmethod special 'areduce [ctx node _]
  (let [[array index target init body :as args] (args-of node)
        source (when array (infer ctx array))
        [bad-binding message] (array-loop-binding-problem index target)]
    (cond
      (not= 5 (count args))
      (do (report! ctx node "TSP2554"
                   "areduce expects an array, an index name, an accumulator name, an initial value and an expression")
          t/unknown)

      bad-binding
      (do (report! ctx bad-binding "TSP2345" (str "areduce " message))
          t/unknown)

      (= t/never source) t/never

      :else
      (let [members (checked-array-members ctx array 'areduce (eff ctx source))
            receivers (remove #(#{:nil :mismatch} (array-argument-status %)) members)]
        (if (seq receivers)
          (t/with-assumption
           (array-reduction-result ctx index target init body (known-array-lengths receivers))
           (t/assumption source))
          t/never)))))

(defn- finite-keyword-state? [type]
  (and (#{:lit :nil :union} (:t type))
       (finite-literal-type? type #(or (nil? %) (keyword? %)))))

(defn- widen-growing-groups [env ty]
  ;; Appending to the last group grows its width on each iteration.
  (when (and (vector-member? ty) (not (:items ty)) (= :union (get-in ty [:of :t]))
             (every? vector-member? (t/members env (:of ty))))
    (when-let [element (widen-collection-growth env (:of ty))]
      (assoc ty :of element))))

(defn- reduction-accumulator [ctx f seed inputs empty-call?]
  (loop [acc seed iterations 0]
    (let [args (into [acc] inputs)
          calls (cond-> [] empty-call? (conj []) true (conj args))
          step (probe ctx #(first (reduction-step % f (reduction-function % f calls) args)))]
      (cond
        (t/sub-preserving-map-keys? (:env ctx) step acc) [acc]
        (= :unknown (:t step)) [nil step]
        (= iterations 7) [nil :analysis-budget]
        :else (let [step (dissoc step :fresh)
                    finite-state? (and (finite-keyword-state? acc) (finite-keyword-state? step))
                    ;; Leave time to converge after widening a growing set of keyword states.
                    next-acc (if (and finite-state? (< iterations 4))
                               (t/union acc step)
                               (join-accumulator ctx (if finite-state? (widen acc) acc) (widen step)))
                    ;; Repeated addition can increase the bound at every
                    ;; iteration. Keep the integer guarantee after widening.
                    widened (when (>= iterations 3)
                              (or (widen-loop-integer-growth (:env ctx) next-acc)
                                  (widen-growing-groups (:env ctx) next-acc)))]
                (recur (or widened next-acc) (inc iterations)))))))

(defn- iteration-element [ctx seed next-elements step-shape]
  (let [env (:env ctx)]
    (loop [element seed attempts 0]
      (let [step (probe ctx #(next-elements % element))]
        (cond
          (t/sub? env step element) [element true]
          (or (= :unknown (:t step)) (= attempts 7)) [element false]
          :else (recur (t/union element (step-shape (dissoc step :fresh))) (inc attempts)))))))

(defn- iterate-result [ctx initial invoke]
  (let [start (widen (dissoc initial :fresh))
        [element stable?] (iteration-element ctx start #(invoke %1 %2 true) widen)
        step (invoke ctx element false)]
    (t/with-assumption
     (assoc (length/with-bounds (coll-of :seq (if stable? element t/unknown)) sequence-prefix-limit nil)
            :iterate-seed (dissoc initial :fresh)
            :jvm-class "clojure.lang.Iterate")
     (or (t/assumption initial) (t/assumption step)))))

(defmethod special 'iterate [ctx node _]
  (let [[f seed :as args] (args-of node)]
    (if (not= 2 (count args))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "iterate expects two arguments")
          t/unknown)
      (let [initial (infer ctx seed)]
        (if (= t/never initial)
          (do (infer ctx f) t/never)
          (iterate-result ctx initial #(apply-fn-node %1 f [%2] %3)))))))

(defn- indirect-sequence-call [ctx node operator sites inputs]
  ;; Arguments have already been inferred at the alias, apply or partial site.
  (let [types (mapv #(eff ctx %) inputs)
        n (when (= 2 (count types)) (first types))
        value (peek types)]
    (cond
      (some #{t/never} types) t/never
      (or (::representative-spread? ctx) (not (proofs/stable-collection-callable? ctx operator))) t/unknown
      :else
      (case operator
        clojure.core/repeat (repeat-result ctx (first sites) types)
        clojure.core/replicate
        (if (and (proofs/stable-collection-callable? ctx 'clojure.core/repeat)
                 (proofs/stable-collection-callable? ctx 'clojure.core/take))
          (let [[lo hi] (taken-repetition-bounds ctx operator n)]
            (t/with-assumption (repeated-sequence value lo hi) (some t/assumption types)))
          t/unknown)
        clojure.core/repeatedly
        (if (or (nil? n) (proofs/stable-collection-callable? ctx 'clojure.core/take))
          (repeatedly-result ctx n #(if % value (invoke-spread-callback ctx (last sites) value [])))
          t/unknown)
        clojure.core/iterate
        (iterate-result ctx value (fn [analysis element _]
                                    (invoke-spread-callback analysis (first sites) (first types) [element])))
        (clojure.core/cons clojure.core/list*)
        (if (or (= operator 'clojure.core/cons)
                (proofs/stable-collection-callable? ctx (if (= 1 (count types)) 'clojure.core/seq 'clojure.core/cons)))
          (check-prefixed-sequence ctx node (symbol (name operator)) (vec sites) types)
          t/unknown)
        clojure.core/nthrest (nthrest-result ctx node sites types)
        clojure.core/nthnext (nthnext-result ctx node sites types)
        clojure.core/rand-nth (rand-nth-result ctx (first sites) value)
        clojure.core/random-sample (random-sample-result ctx node sites types)
        clojure.core/peek (peek-result ctx node sites types)
        clojure.core/reverse (reverse-result ctx node sites types)
        clojure.core/butlast (butlast-result ctx node sites types)
        clojure.core/cycle (cycle-result ctx value)
        clojure.core/interleave (interleave-result ctx node sites types)
        clojure.core/interpose (interpose-result ctx node sites types)
        clojure.core/take-nth (take-nth-result ctx node sites types)
        clojure.core/bounded-count (bounded-count-result ctx node sites types)))))

(defn- tree-callback-result [ctx callback element]
  (if (= :kw (:op callback))
    (let [key (:val callback)]
      (apply-key-lookup ctx callback (str key) key [element]))
    (apply-fn-node ctx callback [element])))

(defn- tree-branches [ctx branch element]
  (let [env (:env ctx)
        truthy? #(not= t/never (truth-part env % true))]
    (if (= :kw (:op branch))
      (let [members (vec (t/members env element))
            branches (filterv #(truthy? (tree-callback-result ctx branch %)) members)]
        (t/with-assumption (if (= members branches) element (apply t/union branches))
                           (t/assumption element)))
      (let [[decision branches] (apply-predicate ctx branch element true)]
        (t/with-assumption (if (truthy? decision) branches t/never)
                           (or (t/assumption element) (t/assumption decision)))))))

(defn- tree-child-elements [ctx branch children element]
  (let [env (:env ctx)
        branches (tree-branches ctx branch element)]
    (if (= t/never branches)
      (do (infer ctx children) branches)
      (let [source (eff ctx (tree-callback-result ctx children branches))]
        (assignable! ctx children source t/seqable-type)
        (t/with-assumption
         (apply t/union
                (for [member (t/members env source)
                      :when (not= :never (:t member))
                      :let [member (or (map-entry-sequence member) member)]
                      :when (not= 0 (second (sequence-member-bounds member)))]
                  (if-let [items (:items member)]
                    (apply t/union items)
                    (spread-element-type ctx member))))
         (or (t/assumption branches) (t/assumption source)))))))

(defmethod special 'tree-seq [ctx node _]
  (let [[branch children root :as args] (args-of node)]
    (if (not= 3 (count args))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "tree-seq expects three arguments")
          t/unknown)
      (let [initial (dissoc (infer ctx root) :fresh)]
        (if (= t/never initial)
          (do (infer ctx branch) (infer ctx children) t/never)
          (let [step #(tree-child-elements %1 branch children %2)
                [element stable?] (iteration-element ctx initial step identity)
                child-elements (step ctx element)
                result (if (and stable? (= t/never child-elements))
                         (assoc (t/tuple [initial]) :kind :seq)
                         {:t :coll :kind :seq :of (if stable? element t/unknown) :min-count 1})]
            (t/with-assumption (assoc result :jvm-class "clojure.lang.LazySeq")
                               (or (t/assumption initial) (t/assumption child-elements)))))))))

(def ^:private iteration-type
  (assoc (t/class-type "clojure.lang.Seqable") :interfaces ["clojure.lang.IReduceInit"]))

(defn- literal-iteration-options [args]
  (let [tail (when (odd? (count args)) (peek args))
        pairs (partition 2 (if tail (pop args) args))
        entries (if tail (concat pairs (partition 2 (:children tail))) pairs)]
    (when (and (or (nil? tail) (and (= :map (:op tail)) (empty? (:directives tail)) (not (env/tag-node tail))))
               (every? (fn [[key]] (and (= :kw (:op key)) (empty? (:directives key)) (not (env/tag-node key)))) entries)
               (or (not (next entries)) (apply distinct? (map (comp :val first) entries))))
      (into {} (map (fn [[key value]] [(:val key) value])) entries))))

(defn- iteration-page [ctx step somef kf token]
  (let [env (:env ctx)
        page (tree-callback-result ctx step token)
        emitted (cond
                  (= t/never page) t/never
                  somef (tree-branches ctx somef page)
                  :else (t/remove-nil env page))
        continuation (cond
                       (= t/never emitted) t/never
                       kf (tree-callback-result ctx kf emitted)
                       :else emitted)]
    {:emitted emitted :continuation (t/remove-nil env continuation)
     :empty? (and (nil? somef) (= t/nil-t (t/resolve-t env page)) (not (t/assumption page)))
     :assumption (or (t/assumption page) (t/assumption emitted) (t/assumption continuation))}))

(defmethod special 'iteration [ctx node _]
  (let [args (args-of node)]
    (if-let [step (first args)]
      (let [{:keys [initk somef vf kf] :as options} (literal-iteration-options (subvec args 1))
            never-arg? (some #(= t/never (probe ctx (fn [c] (infer c %)))) args)]
        (cond
          never-arg? (do (run! #(infer ctx %) args) t/never)
          (or (nil? options)
              (some #(or (seq (:directives %)) (env/tag-node %)) [step somef vf kf])
              (and (nil? somef) (not (proofs/stable-collection-callable? ctx 'clojure.core/some?)))
              (and (or (nil? vf) (nil? kf)) (not (proofs/stable-collection-callable? ctx 'clojure.core/identity))))
          (do (run! #(infer ctx %) args) iteration-type)
          :else
          (let [initial (if initk (infer ctx initk) t/nil-t)
                _ (run! #(infer ctx (val %)) (dissoc options :initk :somef :vf :kf))
                page #(iteration-page %1 step somef kf %2)
                [tokens closed?] (iteration-element ctx (widen (dissoc initial :fresh))
                                                      #(:continuation (page %1 %2)) widen)
                {:keys [emitted assumption empty?]} (page ctx tokens)
                value (if (and vf (not= t/never emitted)) (tree-callback-result ctx vf emitted) emitted)
                result (cond
                         (and closed? empty?) (length/with-bounds (assoc iteration-type :seqable-element t/never) 0 0)
                         (and closed? (not= t/never value)) (assoc iteration-type :seqable-element value)
                         :else iteration-type)]
            (t/with-assumption result (or (t/assumption initial) assumption (t/assumption value))))))
      (do (report! ctx node "TSP2554" "iteration expects a step function") t/unknown))))
