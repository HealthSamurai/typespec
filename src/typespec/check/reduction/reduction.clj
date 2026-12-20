(in-ns 'typespec.check)

(defn- map-entry-sequence [member]
  (let [source (or (:entry-map member) member)
        content-entry (java-map-content-entry source)
        java-fields (java-map-entry-fields source)
        row? (= :map (:t source))
        index (:map-index source)]
    (cond
      content-entry
      (apply length/with-bounds {:t :coll :kind :seq :of content-entry} (length/bounds source))

      java-fields
      {:t :coll :kind :seq
       :of (assoc (t/class-type "java.util.Map$Entry") :java-entry-fields java-fields)}

      (or (and row? (or (:complete-keys? source) index)) (= :map-of (:t source)))
      (let [[lo hi] (length/bounds (if (= :map (:t member)) (t/map-length source) member))
            element (if row?
                      (apply t/union
                             (concat (for [[key value] (concat (:req source) (:opt source))
                                           :when (not= t/never value)]
                                       (found-map-entry source (t/lit key) value false))
                                     (when (and index (not= 0 (:max-count index)) (not= t/never (:v index)))
                                       [(found-map-entry source (:k index) (:v index) false)])))
                      (found-map-entry source (:k source) (:v source) false))]
        (length/with-bounds {:t :coll :kind :seq :of element} lo hi)))))


(defn- ordered-inline-branches [ctx f arity]
  (when (and (empty? (:directives f)) (not (env/tag-node f))
             (or (= :fn-lit (:op f))
                 (and (#{'fn 'fn*} (proofs/builtin-head ctx f))
                      (not= :sym (:op (second (:children f)))))))
    (let [[{:keys [fixed rest]} :as branches] (fn-bodies f)]
      (when (and (= 1 (count branches)) (= arity (count fixed)) (nil? rest)
                 (not (source-contains? #(#{'recur 'clojure.core/recur} (:val %)) f)))
        branches))))

(defn- ordered-inline-reducer? [ctx f arity]
  (some? (ordered-inline-branches ctx f arity)))

(defn- failed-reduction-result [ctx f failure step callable base stopped]
  (if (= failure :analysis-budget)
    (unknown-at ctx f t/unknown :reduction-analysis-budget nil)
    ;; The probe can omit source metadata. Prefer the checked step and
    ;; reject competing origins from empty inputs and early termination.
    (let [probe-source (unknown-leaf-origin failure)
          source (or (unknown-leaf-origin step) probe-source (unknown-leaf-origin callable))]
      (if (and source (or (nil? probe-source) (= source probe-source))
               (every? #(or (not= :unknown (:t %)) (= source (unknown-leaf-origin %)))
                       [base stopped]))
        (t/with-unknown-source t/unknown source)
        t/unknown))))

(defn- unchecked-reduce-accumulator! [ctx f operator failure step callable]
  (cond
    (:quiet ctx) nil
    (noncallable-scalar? callable)
    (report! ctx f "TSP2345" (str (name operator) " expects a callable value, got " (t/show callable)))
    :else
    (let [message (if (= 'clojure.core/reduce-kv operator)
                    "reduce-kv accumulator is not checked (accumulator)"
                    "reduce accumulator is not checked")
          budget? (= failure :analysis-budget)
          unknown? (or (= :unknown (:t failure)) (= :unknown (:t step)))
          site (or (when (and unknown? (not budget?))
                     (or (unknown-leaf-origin failure) (unknown-leaf-origin step) (unknown-leaf-origin callable)))
                   {:file (get-in ctx [:file :file]) :pos (:pos f)})
          explanation (cond
                        budget? "the accumulator type could not be proved stable within the analysis budget"
                        unknown? "the reducer's return type could not be established")]
      (apply report! ctx f "TSP210-01" message
             :severity (if (:strict (:opts ctx)) :error :warning)
             :reasons #{:accumulator}
             (when (and explanation (:pos site))
               [:related [(assoc (select-keys site [:file :pos]) :message explanation)]])))))

(defn- ordered-reduction-parts [ctx type]
  (let [[step stopped] (split-reduced ctx type)
        ;; A nominal supertype such as IDeref can also contain Reduced.
        opaque-stop? (some #(not= t/never (first (reduced-value-parts ctx %)))
                           (t/members (:env ctx) step))]
    [step (if opaque-stop?
            (t/union stopped (t/with-assumption (if (= :unknown (:t step)) (located-unknown-result step) t/unknown)
                                               (t/assumption step)))
            stopped)]))

(defn- ordered-reduction-step [ctx f acc inputs]
  (let [args (into [(dissoc acc :fresh)] inputs)
        type (reduction-function ctx f [args])]
    (ordered-reduction-parts ctx (reduction-result ctx f type args))))

(defn- reduce-ordered-inputs [ctx operator f seed inputs]
  (loop [acc seed, remaining (seq inputs), stopped t/never]
    (if (or (= t/never acc) (nil? remaining))
      (t/union acc stopped)
      (let [[step early] (ordered-reduction-step ctx f acc (first remaining))]
        (when (and (#{'clojure.core/reduce 'clojure.core/reduce-kv} operator)
                   (= :unknown (:t step)))
          (unchecked-reduce-accumulator! ctx f operator nil step nil))
        (recur step (next remaining) (t/union stopped early))))))

(defn- join-reduction-observations [observations]
  (vals
   (reduce (fn [entries {:keys [file pos type context refinements] :as observation}]
             (update entries [file pos]
                     (fn [before]
                       (if before
                         (cond-> (update before :type t/union type)
                           (and context (:context before))
                           (update-in [:context :type] t/union (:type context))
                           (not= (:refinements before) refinements)
                           (dissoc :refinements))
                         observation))))
           {} observations)))

(defn- observe-ordered-reduction [analysis]
  (let [observations (when *types* (atom []))
        ;; Join all iterations in their usual order before selecting the report's observations.
        result (binding [*ordered-reduction* true *types* observations *observed-position* nil]
                 (analysis))]
    (when observations
      (swap! *types* into (join-reduction-observations @observations)))
    result))

(defn- ordered-reduction-context? [ctx operator]
  (and (not *ordered-reduction*)
       (not (:guards-disabled? ctx))
       (proofs/stable-collection-callable? ctx operator)))

(defn- ordered-reduction-eligible? [ctx operator members]
  (and (not (next members)) (ordered-reduction-context? ctx operator)))

(defn- positional-inline-reduction [ctx f initial members]
  (when (ordered-reduction-eligible? ctx 'clojure.core/reduce members)
    (let [items (ordered-reduction-items (first members))
          remaining (if initial (seq items) (next items))]
      (when (and (next remaining) (<= (count items) 8)
                 (next (distinct (map widen remaining)))
                 (ordered-inline-reducer? ctx f 2))
        (observe-ordered-reduction
         #(reduce-ordered-inputs ctx 'clojure.core/reduce f
                                 (or initial (first items)) (map vector remaining)))))))

(defn- reduce-vector-items [ctx f type seed items]
  (reduce (fn [acc item]
            (let [step (if (= t/never item) t/never (reduction-result ctx f type [acc item]))]
              (if (= t/never step) (reduced step) step)))
          (dissoc seed :fresh) items))

(defn- positional-arithmetic-reduction [ctx f initial members]
  (when (and (= :sym (:op f)) (ordered-reduction-eligible? ctx 'clojure.core/reduce members))
    (let [local (get-in ctx [:locals (:val f)])
          operator (if local (::arithmetic-operator (first (:arities local))) (reducer-var ctx f))
          items (ordered-reduction-items (first members))
          seed (or initial (first items))
          remaining (if initial (seq items) (next items))]
      (when (and (builtins/arithmetic-operators operator) remaining (<= (count items) 16)
                 (proofs/stable-collection-callable? ctx operator)
                 (exact-rational-input? seed) (every? exact-rational-input? remaining))
        (let [type (reduction-function ctx f [[seed (first remaining)]])]
          (when (and (= type (builtins/arithmetic-operator-types operator)) (seq (matching-arities type 2)))
            (reduce-vector-items ctx f type seed remaining)))))))

(defn- positional-vector-reducer [ctx operator f initial members]
  (let [env (:env ctx)
        reducer (reducer-var ctx f)
        items (when (and (#{'clojure.core/conj 'clojure.core/into} reducer)
                         (not (:guards-disabled? ctx))
                         (proofs/stable-proof-var? env operator)
                         (proofs/stable-proof-var? env reducer)
                         (not (next members)))
                (ordered-reduction-items (first members)))
        seed (or initial (first items))
        remaining (if initial (seq items) (next items))]
    (when (and remaining (<= (count items) 8))
      (let [target (t/resolve-t env (eff ctx seed))]
        (when (and (vector-member? target) (not (:platform target))
                   (or (= 'clojure.core/conj reducer)
                       (every? (fn [chunk]
                                 (let [member (t/resolve-t env (eff ctx chunk))]
                                   (or (= t/nil-t member) (= t/never member) (ordered-reduction-items member))))
                               remaining)))
          (let [type (reduction-function ctx f [[seed (first remaining)]])]
            (when (= (symbol (name reducer)) (::collection-reducer (meta type)))
              [type seed remaining])))))))

(defn- positional-vector-reduction [ctx f initial members]
  (when-let [[type seed remaining] (positional-vector-reducer ctx 'clojure.core/reduce f initial members)]
    (reduce-vector-items ctx f type seed remaining)))

(defn- descending-vector-update [ctx f seed collection]
  (when (and (not (:guards-disabled? ctx))
             (= :list (:op collection)) (= 4 (count (:children collection)))
             (empty? (:directives collection)) (not (env/tag-node collection))
             (= 'range (proofs/builtin-head ctx collection)))
    (let [[start end step] (args-of collection)
          [size] (args-of start)
          local (plain-local ctx size)
          minus-one? #(and (= :num (:op %)) (literal-node? %) (int? (:val %)) (= -1 (:val %)))]
      (when (and local (not (env/tag-node size))
                 (= :list (:op start)) (= 2 (count (:children start)))
                 (empty? (:directives start)) (not (env/tag-node start))
                 (= 'dec (proofs/builtin-head ctx start)) (minus-one? end) (minus-one? step)
                 (every? #(proofs/stable-collection-callable? ctx %)
                         '[clojure.core/reduce clojure.core.protocols/coll-reduce
                           clojure.core/range clojure.core/assoc clojure.core/inc clojure.core/dec]))
        (when-let [[lower _] (local-size-bounds ctx size local)]
          (when (and (< Long/MIN_VALUE lower)
                     (= [(get-in ctx [:binding-ids local]) 1] (repeated-vector-count-id ctx seed)))
            (when-let [[{:keys [fixed body]}] (ordered-inline-branches ctx f 2)]
              (let [[write] body
                    [head target index value & more] (:children write)
                    parameters (mapv :val fixed)
                    plain-symbol? #(and (= :sym (:op %)) (simple-symbol? (:val %))
                                        (empty? (:directives %)) (not (env/tag-node %)))]
                ;; Replacing the current slot preserves the padded vector's length on every step.
                (when (and (= 1 (count body)) value (empty? more)
                           (= 'assoc (proofs/builtin-head ctx write))
                           (not (some #{(:val head)} parameters))
                           (every? plain-symbol? (into fixed [target index]))
                           (= parameters (mapv :val [target index])))
                  {:size (get-in ctx [:binding-ids local]) :parameters fixed :value value})))))))))

(defn- padded-vector-size [ctx node]
  (let [[size padding] (repeated-vector-count-id ctx node)]
    (when (= 1 padding) size)))

(defn- padded-vector-result-size [ctx node]
  (or (padded-vector-size ctx node)
      (when (and (= 'reduce (proofs/builtin-head ctx node))
                 (= 3 (count (args-of node)))
                 (empty? (:directives node)) (not (env/tag-node node)))
        (let [[f seed collection] (args-of node)]
          (:size (descending-vector-update ctx f seed collection))))))

(defn- padded-reduction-plan [ctx f seed collection]
  (when-let [{:keys [size parameters value]} (descending-vector-update ctx f seed collection)]
    (let [[repeat-form] (args-of seed)
          [_ seed-row] (args-of repeat-form)
          width (padded-vector-size ctx seed-row)]
      (cond-> {:size size}
        (and width
             ;; The replacement must use the same captured size as the seed rows.
             (let [body-ctx (reduce #(bind %1 (:val %2) t/unknown) ctx parameters)]
               (= width (padded-vector-result-size body-ctx value))))
        (assoc :row-width width)))))

(defn- padded-vector-axes [ctx init count-id]
  (let [[size padding] count-id]
    (cond
      (= 1 padding)
      (let [[repeat-form] (args-of init)
            [_ seed-row] (args-of repeat-form)]
        (when-let [width (padded-vector-size ctx seed-row)]
          [size width]))

      (and (= 4 (count (:children init))) (= 'reduce (proofs/builtin-head ctx init))
           (empty? (:directives init)) (not (env/tag-node init)))
      (let [[f seed collection] (args-of init)
            {:keys [size row-width]} (padded-reduction-plan ctx f seed collection)]
        (when row-width [size row-width])))))

(defn- unused-reducer [ctx f operator members]
  ;; Some collections cast to IFn before the first step. nil passes that cast.
  (let [ty (infer-unused-callback ctx f)]
    (when (and (noncallable-scalar? ty) (not (t/nilable? (:env ctx) ty))
               (some #(or (= "clojure.lang.PersistentVector" (:jvm-class %))
                          (and (= operator 'reduce-kv) (= :map (:t %)))) members))
      (report! ctx f "TSP2345" (str operator " expects a callable value, got " (t/show ty))))
    ty))

(defn- reduce-over-sequence [ctx f initial collection source padded-plan]
  (let [members (t/members (:env ctx) source)]
    (if-let [exact (or (positional-arithmetic-reduction ctx f initial members)
                       (positional-vector-reduction ctx f initial members)
                       (positional-inline-reduction ctx f initial members))]
      (t/with-assumption exact (or (t/assumption source) (t/assumption exact)))
      (let [ctx (cond-> ctx padded-plan (assoc ::padded-reducer [f padded-plan]))
            seq-source (t/with-assumption (apply t/union (map #(or (map-entry-sequence %) %) members))
                                          (t/assumption source))
            {:keys [lower upper element]} (sequence-summary ctx seq-source)
            element (if (and padded-plan (not= t/never element))
                      (let [bounds (fixed-integer-bounds ctx element)
                            [lo hi] (or bounds [0 (dec Integer/MAX_VALUE)])]
                        ;; The completed seed has at most Integer/MAX_VALUE elements.
                        (if (and bounds (<= 0 lo hi (dec Integer/MAX_VALUE)))
                          element
                          (t/with-assumption (t/fixed-int-range (max 0 lo) (min Integer/MAX_VALUE (inc' hi)))
                                             (t/assumption element))))
                      element)
            [lower upper] (if-some [n (literal-collection-count collection)] [n n] [lower upper])
            maximum-steps (when upper (- upper (if initial 0 1)))
            may-be-empty? (zero? lower)
            may-be-singleton? (and (<= lower 1) (not= 0 upper))
            step? (or (nil? maximum-steps) (pos? maximum-steps))
            repeat? (or (nil? maximum-steps) (> maximum-steps 1))
            seed (if initial (dissoc initial :fresh) element)
            start (reduction-start ctx f (if (or (nil? initial) (finite-keyword-state? seed)) seed (widen seed)))
            empty-call? (and (not initial) may-be-empty?)
            [invariant failure] (if repeat? (reduction-accumulator ctx f start [element] empty-call?) [start])
            step-args [(or invariant start) element]
            calls (cond-> [] empty-call? (conj []) step? (conj step-args))
            ty (if (seq calls) (reduction-function ctx f calls) (unused-reducer ctx f 'reduce members))
            [step stopped] (when step? (reduction-step ctx f ty step-args))
            base (if initial
                   (if may-be-empty? initial t/never)
                   (t/union (if empty-call?
                              (reduction-result (assoc ctx ::empty-reduce [collection (= 0 upper)]) f ty [])
                              t/never)
                            (if may-be-singleton? element t/never)))]
        (when (or (and step? (or (nil? invariant) (= :unknown (:t step)))
                       (or (empty? (:arities ty)) (seq (matching-arities ty 2))))
                  (and empty-call? (not (or (= :all (:t ty)) (seq (:arities ty))))))
          (unchecked-reduce-accumulator! ctx f 'clojure.core/reduce failure step ty))
        (t/with-assumption
         (cond
           (= t/never ty) t/never
           (not step?) base
           (nil? invariant) (failed-reduction-result ctx f failure step ty base stopped)
           :else (t/union base step stopped))
         (t/assumption source))))))

(defmethod special 'reduce [ctx node _]
  (let [[f a b & more :as args] (args-of node)]
    (if (or (< (count args) 2) (seq more))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "reduce expects 2 or 3 arguments")
          t/unknown)
      (let [[init c] (if b [a b] [nil a])
            initial (when init (infer ctx init))
            source (eff ctx (infer ctx c))]
        (cond
          (some #{t/never} [initial source]) (do (infer ctx f) t/never)
          (report-invalid-sequence-args! ctx 'reduce [c] [source]) (do (infer ctx f) t/unknown)
          :else (reduce-over-sequence ctx f initial c source
                                      (when (and (= :coll (:t initial)) (= :vector (:kind initial)))
                                        (padded-reduction-plan ctx f init c))))))))

(defn- ordered-result-sequence [items]
  (t/with-assumption (assoc (t/tuple (mapv #(dissoc % :fresh) items)) :kind :seq)
                     (some t/assumption items)))

(defn- reductions-ordered-items [ctx f seed items]
  (let [[start stopped] (ordered-reduction-parts ctx seed)]
    (when (= t/never start) (infer-unused-callback ctx f))
    (loop [prefix (if (= t/never start) [] [start])
           remaining (seq items)
           results (cond-> [] (not= t/never stopped) (conj (ordered-result-sequence [stopped])))]
      (cond
        (empty? prefix) (apply t/union results)
        (empty? remaining) (apply t/union (ordered-result-sequence prefix) results)
        :else
        (let [[step early] (ordered-reduction-step ctx f (peek prefix) [(first remaining)])
              results (cond-> results
                        (not= t/never early) (conj (ordered-result-sequence (conj prefix early))))]
          (cond
            (not= t/never step) (recur (conj prefix step) (next remaining) results)
            (not= t/never early) (apply t/union results)
            ;; The prefix can be read even if forcing the next step throws.
            :else (apply t/union
                         (length/with-bounds (coll-of :seq (apply t/union prefix)) (count prefix) nil)
                         results)))))))

(defn- positional-reductions [ctx f initial source]
  (let [members (t/members (:env ctx) source)]
    (when (ordered-reduction-eligible? ctx 'clojure.core/reductions members)
      (let [items (ordered-reduction-items (first members))
            remaining (if initial (seq items) (next items))]
        (when (and remaining (<= (count items) 8)
                   (or (ordered-inline-reducer? ctx f 2)
                       (positional-vector-reducer ctx 'clojure.core/reductions f initial members)))
          (observe-ordered-reduction
           #(reductions-ordered-items ctx f (or initial (first items)) remaining)))))))

(defn- reductions-sequence [ctx f initial coll source]
  (let [env (:env ctx)
        source (apply t/union (map #(or (map-entry-sequence %) %) (t/members env source)))
        {:keys [element lower upper]} (sequence-summary ctx source)
        [seed initial-stop] (split-reduced ctx (or initial element))
        start (reduction-start ctx f (widen (dissoc seed :fresh)))
        max-steps (when upper (max 0 (- upper (if initial 0 1))))
        step? (and (not= t/never seed) (not= 0 max-steps))
        empty-call? (and (not initial) (zero? lower))
        invariant (when step?
                    (if (and max-steps (<= max-steps 1)) start
                        (first (reduction-accumulator ctx f start [element] empty-call?))))
        step-args [(or invariant start) element]
        calls (cond-> [] empty-call? (conj []) step? (conj step-args))
        ty (if (seq calls) (reduction-function ctx f calls) (infer-unused-callback ctx f))
        empty-value (if empty-call?
                      (reduction-result (assoc ctx ::empty-reduce [coll (= 0 upper) true]) f ty [])
                      t/never)
        [next-value stopped] (if step? (reduction-step ctx f ty step-args) [t/never t/never])
        complete? (and (= t/never initial-stop) (= t/never stopped)
                       (not= :unknown (:t seed))
                       (or (not step?) (and invariant (not (#{:unknown :any :never} (:t next-value))))))
        value (if (and step? (nil? invariant)) t/unknown
                  (t/union seed initial-stop empty-value next-value stopped))
        lo (if complete? (max 1 (if initial (inc' lower) lower)) 1)
        hi (cond
             (not step?) 1
             (and (= t/never next-value) (not= t/never stopped)) 2
             upper (max 1 (if initial (inc' upper) upper)))]
    (when (and (seq calls) (noncallable-scalar? ty))
      (report! ctx f "TSP2345" (str "reductions expects a callable value, got " (t/show ty))))
    (if (= t/never ty) t/never (length/with-bounds (coll-of :seq value) lo hi))))

(defn- reductions-result [ctx f initial coll source]
  (cond
    (some #{t/never} [initial source]) (do (infer ctx f) t/never)
    (and initial (every? reduced-type? (t/members (:env ctx) initial)))
    (if (= t/never (infer-unused-callback ctx f))
      t/never
      (length/with-bounds (coll-of :seq (second (split-reduced ctx initial))) 1 1))
    (report-invalid-sequence-args! ctx 'reductions [coll] [source])
    (do (infer ctx f) t/unknown)
    :else
    (t/with-assumption (or (positional-reductions ctx f initial source)
                           (reductions-sequence ctx f initial coll source))
                       (or (t/assumption initial) (t/assumption source)))))

(defmethod special 'reductions [ctx node _]
  (let [[f a b :as args] (args-of node)]
    (if-not (#{2 3} (count args))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "reductions expects 2 or 3 arguments")
          t/unknown)
      (reductions-result ctx f (when b (eff ctx (infer ctx a))) (or b a) (eff ctx (infer ctx (or b a)))))))

(defn- kv-reduction-input [member]
  (let [opaque {:bounds [0 nil] :key t/unknown :value t/unknown}]
    (case (:t member)
      (:nil :never) {:bounds [0 0]}
      :map-of {:bounds (length/bounds member) :key (:k member) :value (:v member)}
      :map (if (:complete-keys? member)
             (let [entries (concat (:req member) (:opt member))]
               {:bounds [(count (:req member)) (count entries)]
                :key (apply t/union (map (comp t/lit key) entries))
                :value (apply t/union (map val entries))})
             (let [domain (map-index-domain member)]
               {:bounds [(count (:req member)) nil]
                :key (get domain :k t/unknown)
                :value (get domain :v t/unknown)}))
      :coll (if (= :vector (:kind member))
              {:bounds (length/bounds member) :key (t/prim :int) :value (:of member)}
              opaque)
      :class (let [key (java-map-entry-type member 0)
                   value (java-map-value-type member)]
               (cond-> opaque
                 (:java-map-content member) (assoc :bounds (length/bounds member))
                 key (assoc :key key)
                 value (assoc :value value)))
      :prim (cond-> opaque (= :vector (:name member)) (assoc :key (t/prim :int)))
      opaque)))

(defn- kv-rewrite-input [member]
  (let [{:keys [bounds key value]} (kv-reduction-input member)]
    {:source member :bounds bounds
     :key (if (= :map (:t member))
            (let [known (concat (map t/lit (concat (keys (:req member)) (keys (:opt member))))
                                (when-let [index (:map-index member)] [(:k index)]))]
              (if (seq known) (apply t/union known) key))
            key)
     :value (if (= :map (:t member))
              (let [known (concat (vals (:req member)) (vals (:opt member))
                                  (when-let [index (:map-index member)] [(:v index)]))]
                (if (seq known) (apply t/union known) value))
              value)}))
