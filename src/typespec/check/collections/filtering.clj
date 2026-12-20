(in-ns 'typespec.check)

(defn- keyword-predicate-parts [ctx key input]
  (let [env (assoc (:env ctx) :strict-nil true)
        ctx (assoc ctx :env env)
        members (vec (take (inc map-path-budget) (t/members env input)))]
    (if-let [alternatives (when (and (<= (count members) map-path-budget)
                                     (every? #(or (= :nil (:t %))
                                                  (and (#{:map :map-of} (:t %))
                                                       (not (:platform %))
                                                       (not (:java-map-classes %))
                                                       (not (:java-map-content %))))
                                             members))
                            (path-alternatives ctx input [key] true))]
      (mapv (fn [truthy?]
              (t/with-assumption
               (apply t/union
                      (keep (fn [[leaf rebuild]]
                              (let [part (truth-part env leaf truthy?)]
                                (when-not (= t/never part) (rebuild part))))
                            alternatives))
               (t/assumption input)))
            [true false])
      [input input])))

(defmethod guards/split-collection-spec :key-truth [[_ key] env member _]
  ;; Inline predicates such as #(and (:id %) ...) share the same field
  ;; semantics as passing :id directly to filter.
  (keyword-predicate-parts {:env env} key member))

(defn- predicate-conjunction-parts [splits input]
  (reduce (fn [[passing rejected] split]
            (if (= t/never passing)
              (reduced [passing rejected])
              (let [[yes no] (if split (split passing) [passing passing])]
                [yes (t/union rejected no)])))
          [input t/never]
          splits))

(defn- entry-projection-parts [env index split input]
  (let [members (t/members env input)]
    (if (<= (bounded-count (inc map-path-budget) members) map-path-budget)
      (let [parts (map (fn [member]
                         (if (:map-entry? member)
                           (split-map-entry-position split index member)
                           [member member]))
                       members)]
        (mapv (fn [position]
                (t/with-assumption (apply t/union (map position parts)) (t/assumption input)))
              [first second]))
      [input input])))

(defn- filter-splitter [ctx f]
  (let [env (:env ctx)
        sym (proofs/guard-symbol ctx f)
        combination (first (:children f))
        saved (or (bound-predicate-plan ctx f)
                  (when (= :list (:op f)) (partial-validation-plan ctx f)))]
    (cond
      (or (:guards-disabled? ctx) (seq (:directives f)) (env/tag-node f)
          (and sym (not (proofs/stable-proof-var? env sym)))) nil

      saved #(guards/split env saved %)

      (= :kw (:op f))
      (partial keyword-predicate-parts ctx (:val f))

      (and (= :list (:op f)) (= 2 (count (:children f)))
           (= 'clojure.core/complement (proofs/guard-symbol ctx combination))
           (empty? (:directives combination)) (not (env/tag-node combination))
           (every? #(proofs/stable-collection-callable? ctx %) '[clojure.core/complement clojure.core/not])
           (<= (bounded-count (inc map-path-budget) (tree-seq (comp seq :children) :children f))
               map-path-budget))
      (when-let [split (filter-splitter ctx (second (:children f)))]
        (fn [input] (let [[yes no] (split input)] [no yes])))

      (and (= :list (:op f)) (<= 3 (count (:children f)))
           (= 'clojure.core/comp (proofs/guard-symbol ctx combination))
           (empty? (:directives combination)) (not (env/tag-node combination))
           (proofs/stable-collection-callable? ctx 'clojure.core/comp)
           (<= (bounded-count (inc map-path-budget) (tree-seq (comp seq :children) :children f))
               map-path-budget))
      (let [stages (args-of f)
            wrappers (mapv #(when (and (= :sym (:op %)) (empty? (:directives %)) (not (env/tag-node %)))
                              (proofs/guard-symbol ctx %))
                           (butlast stages))]
        (cond
          (every? #(and (#{'clojure.core/not 'clojure.core/boolean} %)
                        (proofs/stable-collection-callable? ctx %)) wrappers)
          (when-let [split (filter-splitter ctx (last stages))]
            (if (odd? (count (filter #{'clojure.core/not} wrappers)))
              (fn [input] (let [[yes no] (split input)] [no yes]))
              split))

          (= 2 (count stages))
          (when-some [index (entry-callback-index ctx (second stages))]
            (when-let [split (filter-splitter ctx (first stages))]
              (partial entry-projection-parts env index split)))))

      (and (= :list (:op f))
           (= 'clojure.core/every-pred (proofs/guard-symbol ctx combination))
           (empty? (:directives combination)) (not (env/tag-node combination))
           (proofs/stable-proof-var? env 'clojure.core/every-pred)
           (<= (bounded-count (inc map-path-budget) (tree-seq (comp seq :children) :children f))
               map-path-budget))
      (let [predicates (args-of f)]
        (when (or (<= (count predicates) 3)
                  (every? #(proofs/stable-proof-var? env %) '[clojure.core/list* clojure.core/every?]))
          (let [splits (mapv #(filter-splitter ctx %) predicates)]
            (when (some some? splits)
              (partial predicate-conjunction-parts splits)))))

      :else
      (if-let [summary (guards/summary env sym)]
        (when-not (:projections summary)
          #(guards/apply-summary env summary %))
        (let [[plan truthy-only?] (callback-guard-plan ctx f)]
          (when (guards/useful? plan)
            (if truthy-only?
              ;; Independent projections are necessary for acceptance. Their
              ;; conjunction does not determine which entries are rejected.
              (fn [type] [(first (guards/split env plan type)) type])
              #(guards/split env plan %))))))))

(defn- keys-source-binding [ctx node]
  (when (and (= :list (:op node)) (= 2 (count (:children node)))
             (not (:guards-disabled? ctx)) (empty? (:directives node)) (not (env/tag-node node)))
    (let [[head source] (:children node)]
      (when (and (= 'clojure.core/keys (proofs/guard-symbol ctx head))
                 (empty? (:directives head)) (not (env/tag-node head)) (not (env/tag-node source))
                 (proofs/stable-collection-callable? ctx 'clojure.core/keys))
        (when-let [map-local (plain-local ctx source)]
          (when (persistent-lookup-maps? (t/members (:env ctx) (get-in ctx [:locals map-local])))
            (get-in ctx [:binding-ids map-local])))))))

(defn- apply-predicate
  ([ctx f el narrow?] (apply-predicate ctx f el narrow? nil))
  ([ctx f el narrow? prepared-split] (apply-predicate ctx f el narrow? prepared-split nil))
  ([ctx f el narrow? prepared-split callback]
   (let [before (when *diags* (count @*diags*))
         ret (if callback (invoke-spread-callback ctx f callback [el]) (apply-fn-node ctx f [el]))
         split (when (and narrow? (not (:guards-disabled? ctx))
                          (or (nil? before) (= before (count @*diags*))))
                 (or prepared-split (filter-splitter ctx f)))
         [yes no] (if split (split el) [el el])]
     [ret yes no split])))

(defn- fixed-source-layouts [members]
  (when (some :items members)
    (let [layouts (mapv (fn [member]
                          (or (:items member)
                              (when (= 0 (second (sequence-member-bounds member))) [])))
                        members)]
      (when (and (every? some? layouts) (<= (reduce + (map count layouts)) map-path-budget))
        layouts))))

(defn- filtered-collection [kind element lower upper]
  (assoc (length/with-bounds {:t :coll :kind kind :of (dissoc element :fresh)} lower upper)
         :jvm-class (if (= :vector kind) "clojure.lang.PersistentVector" "clojure.lang.LazySeq")))

(defn- filtered-layout [kind items]
  (let [size (count items)]
    (assoc (filtered-collection kind (apply t/union items) size size) :items items)))

(defn- predicate-position-parts [split keep-truthy? item]
  (let [[yes no] (split (t/allow-platform-nil item))]
    (if keep-truthy? [yes no] [no yes])))

(defn- filtered-position-summary [select items budget]
  (let [parts (mapv select items)]
    (when-not (or (some t/assumption items) (some t/assumption (mapcat identity parts)))
      (let [possible (filter #(not= t/never (first %)) parts)
            required (filter #(= t/never (second %)) possible)
            lower (count required)
            upper (count possible)
            optional (- upper lower)]
        (cond-> {:lower lower :upper upper :possible possible}
          (and (<= optional 3) (<= (bit-shift-left 1 optional) budget))
          (assoc :layouts (selection-layouts possible)))))))

(defn- filtered-position-types [kind split keep-truthy? budget items]
  (when-let [{:keys [lower upper possible layouts]}
             (filtered-position-summary (partial predicate-position-parts split keep-truthy?) items budget)]
    (if layouts
      (apply t/union (map (partial filtered-layout kind) layouts))
      (filtered-collection kind (apply t/union (map first possible)) lower upper))))

(defn- filtered-result [ctx kind source keep-truthy? members {:keys [element lower upper]} predicate]
  (let [before (when *diags* (count @*diags*))
        [ret yes no split] (predicate element)
        ret (t/allow-platform-nil ret)
        [kept rejected] (if keep-truthy? [yes no] [no yes])
        checked-result? (and (not (:guards-disabled? ctx)) (not= t/never ret) (not (t/assumption ret))
                             (or (nil? before) (= before (count @*diags*))))
        empty? (or (= t/never kept)
                   (and checked-result? (= t/never (truth-part (:env ctx) ret keep-truthy?))))
        all? (and checked-result? (not (t/assumption rejected))
                  (or (= t/never rejected) (= t/never (truth-part (:env ctx) ret (not keep-truthy?)))))
        layouts (when (and (not empty?) (or all? split) (not-any? :platform members))
                  (fixed-source-layouts members))
        positioned (when (and (seq layouts) (<= (count layouts) 8))
                     (if all?
                       (mapv (partial filtered-layout kind) layouts)
                       (mapv (partial filtered-position-types kind split keep-truthy? (quot 8 (count layouts))) layouts)))]
    (t/with-assumption
     (cond
       empty? (filtered-collection kind t/never 0 0)
       (and positioned (every? some? positioned)) (apply t/union positioned)
       :else (filtered-collection kind kept (if all? lower 0) upper))
     (or (t/assumption source) (t/assumption ret)))))

(defn- filter-source-shape [ctx source]
  (let [normalize (if (:guards-disabled? ctx) identity #(or (map-entry-sequence %) %))]
    [(map normalize (t/members (:env ctx) source))
     (sequence-summary ctx source (fn [context member] (elem-type context (normalize member))))]))

(defn- filter-collection-result [ctx node operator [callback source]]
  (let [source (eff ctx source)
        kind (if (= 'clojure.core/filterv operator) :vector :seq)
        keep-truthy? (not= 'clojure.core/remove operator)]
    (cond
      (some #{t/never} [callback source]) t/never
      (report-invalid-sequence-args! ctx (symbol (name operator)) [node] [source]) t/unknown
      :else (let [[members summary] (filter-source-shape ctx source)]
              (if (= 0 (:upper summary))
                (t/with-assumption (filtered-collection kind t/never 0 0) (t/assumption source))
                (filtered-result ctx kind source keep-truthy? members summary
                                 (fn [element] [(invoke-spread-callback ctx node callback [element]) element element])))))))

(doseq [[head kind] {'filter :seq 'remove :seq 'filterv :vector}]
  (defmethod special head [ctx node _]
    (let [[f coll :as args] (args-of node)
          arity (count args)]
      (cond
        (and (= arity 1) (= kind :seq))
        (if (= t/never (infer ctx f)) t/never builtins/transducer-type)

        (not= arity 2)
        (do (run! #(infer ctx %) args)
            (report! ctx node "TSP2554" (str head (if (= kind :seq) " expects 1 or 2 arguments" " expects 2 arguments")))
            t/unknown)

        :else
        (let [source (eff ctx (infer ctx coll))]
          (if (= t/never source)
            (do (infer ctx f) t/never)
            (if-let [invalid (unsupported-sequence-member ctx source (when (= kind :seq) guards/non-seqable-input?))]
              (do (infer ctx f)
                  (report! ctx coll "TSP2345" (str head " cannot sequence " (t/show invalid)))
                  t/unknown)
              (let [[members summary] (filter-source-shape ctx source)
                    ctx (invoked-on-element ctx f (callback-source-id ctx coll))
                    map-key-origin (when (#{'filter 'filterv} head) (keys-source-binding ctx coll))
                    ctx (cond-> ctx
                          (and map-key-origin (proofs/stable-collection-callable? ctx (symbol "clojure.core" (name head))))
                          (assoc ::callback-lookup-input [f map-key-origin]))]
                (if (= 0 (:upper summary))
                  (if (= t/never (infer ctx f)) t/never (filtered-collection kind t/never 0 0))
                  (filtered-result ctx kind source (not= 'remove head) members summary
                                   (fn [element] (apply-predicate ctx f element true))))))))))))

(defmethod special 'clojure.set/select [ctx node _]
  (let [[f coll :as args] (args-of node)]
    (if (not= 2 (count args))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "select expects two arguments")
          t/unknown)
      (let [source (eff ctx (infer ctx coll))
            env (:env ctx)
            {:keys [element upper]} (sequence-summary ctx source)]
        (cond
          (= t/never source) (do (infer ctx f) t/never)
          (report-invalid-sequence-args! ctx 'select [coll] [source]) (do (infer ctx f) t/unknown)
          (= 0 upper) (if (= t/never (infer ctx f)) t/never source)
          :else
          (let [[ret yes no] (apply-predicate ctx f element true)
                ret (t/allow-platform-nil ret)
                all? (or (= t/never no) (= t/never (truth-part env ret false)))
                none? (or (= t/never yes) (= t/never (truth-part env ret true)))]
            (t/with-assumption
             (apply t/union
                    (for [member (t/members env source)
                          :let [[lo hi] (sequence-member-bounds member)]]
                      (cond
                        (or (= 0 hi) (= t/never member)) member
                        (= t/never ret) (cond
                                          (pos? lo) t/never
                                          (spread-set-target? [member]) (length/with-bounds (coll-of :set t/never) 0 0)
                                          :else t/unknown)
                        all? member
                        (spread-set-target? [member])
                        (length/with-bounds (coll-of :set (if none? t/never yes)) 0 (if none? 0 hi))
                        :else t/unknown)))
             (or (t/assumption source) (t/assumption ret)))))))))

(defn- sequence-with-kind [ctx source kind order]
  (t/with-assumption
   (apply t/union
          (for [member (t/members (:env ctx) source)
                :let [reorder-items (case order :forward identity :reverse (comp vec rseq) nil)
                      element (elem-type ctx member)
                      [lo hi] (if (= t/never element) [0 0] (sequence-member-bounds member))
                      result (length/with-bounds (coll-of kind (if (= 0 hi) t/never element)) lo hi)
                      prefix (when (and reorder-items (not (:items member)))
                               (or (string-prefix member 0 lo (= order :reverse))
                                   (when-let [items (sequence-prefix-items member)]
                                     (when (or (= order :forward) (= hi (count items)))
                                       (reorder-items items)))))]]
            (cond-> result
              prefix (assoc :prefix-items prefix)
              (and reorder-items (:items member)) (assoc :items (reorder-items (:items member)))
              (= kind :vector) (edited-vector member)
              (and (= kind :vector)
                   (or (literal-string-size member) (literal-list? member) (= :nil (:t member))
                       (#{"clojure.lang.LongRange" "clojure.lang.PersistentVector$ChunkedSeq"}
                        (:jvm-class member))))
              (assoc :jvm-class "clojure.lang.PersistentVector"))))
   (t/assumption source)))

(defn- shuffle-result [ctx arg source]
  (let [env (:env ctx)
        expected (t/class-type "java.util.Collection")
        bad (some (fn [member]
                    (when (and (not (and (= :prim (:t member)) (= :coll (:name member))))
                               (not (and (= :coll (:t member)) (nil? (:kind member))))
                               (= :mismatch (:status (t/sub-result env member expected))))
                      member))
                  (t/members env source))]
    (if bad
      (do (report! ctx arg "TSP2345" (str "shuffle needs a java.util.Collection, got " (t/show bad)))
          t/unknown)
      (sequence-with-kind ctx source :vector nil))))

(defmethod special 'shuffle [ctx node _]
  (let [[arg :as args] (args-of node)
        [source :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (not= 1 (count types))
      (do (report! ctx node "TSP2554" "shuffle expects one argument") t/unknown)

      (= t/never source) t/never

      :else (shuffle-result ctx arg source))))

(defn- vec-result [ctx arg source]
  (cond
    (= t/never source) t/never
    (report-invalid-sequence-args! ctx 'vec [arg] [source]) t/unknown
    :else (sequence-with-kind ctx (sequence-source ctx source) :vector :forward)))

(defmethod special 'vec [ctx node _]
  (let [args (args-of node)
        [source :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (if (= 1 (count types))
      (vec-result ctx (first args) source)
      (do (report! ctx node "TSP2554" "vec expects 1 argument") t/unknown))))

(defn- reversed-type [ctx source]
  ;; reverse builds a list. Preserve the explicit bounds even for empty input.
  (let [result (sequence-with-kind ctx source :seq :reverse)]
    (t/with-assumption
     (apply t/union
            (for [member (t/members (:env ctx) result)
                  :let [[lo hi] (length/bounds member)]]
              (cond
                (= 0 hi) (assoc member :items [] :jvm-class "clojure.lang.PersistentList$EmptyList")
                (pos? lo) (assoc member :jvm-class "clojure.lang.PersistentList")
                :else member)))
     (t/assumption source))))

(defn- reverse-result [ctx node args types]
  (let [source (first types)]
    (cond
      (not= 1 (count types))
      (do (report! ctx node "TSP2554" "reverse expects 1 argument") t/unknown)

      (= t/never source) t/never

      :else
      (if-let [invalid (unsupported-sequence-member ctx source)]
        (do (report! ctx (first args) "TSP2345" (str "reverse cannot sequence " (t/show invalid))) t/unknown)
        (reversed-type ctx source)))))

(defmethod special 'reverse [ctx node _]
  (let [args (args-of node)]
    (reverse-result ctx node args (mapv #(eff ctx (infer ctx %)) args))))

(defn- rseq-member [ctx member]
  (let [vector? (vector-member? member)
        tree-map? (= "clojure.lang.PersistentTreeMap" (:jvm-class member))
        tree-set? (= "clojure.lang.PersistentTreeSet" (:jvm-class member))]
    (if (or vector? tree-map? tree-set?)
      (let [source (if tree-map? (or (map-entry-sequence member) member) member)
            sequence (sequence-with-kind ctx source :seq (when vector? :reverse))
            [lo hi] (length/bounds sequence)]
        (if (= 0 hi)
          t/nil-t
          (let [nonempty (cond-> (length/with-bounds sequence (max 1 lo) hi)
                           (#{"clojure.lang.PersistentVector" "clojure.lang.APersistentVector$SubVector"}
                            (:jvm-class member))
                           (assoc :jvm-class "clojure.lang.APersistentVector$RSeq"))]
            (cond-> nonempty (zero? lo) (t/union t/nil-t)))))
      (t/union (t/prim :seq) t/nil-t))))

(defmethod special 'rseq [ctx node _]
  (let [[arg :as args] (args-of node)
        [source :as types] (mapv #(eff ctx (infer ctx %)) args)]
    (cond
      (not= 1 (count types))
      (do (report! ctx node "TSP2554" "rseq expects one argument") t/unknown)

      (= t/never source) t/never

      :else
      (let [env (:env ctx)
            expected (t/class-type "clojure.lang.Reversible")]
        (assignable! ctx arg source expected)
        (if (= :mismatch (:status (t/sub-result env source expected)))
          t/unknown
          (t/with-assumption (apply t/union (map #(rseq-member ctx %) (t/members env source)))
                             (t/assumption source)))))))
