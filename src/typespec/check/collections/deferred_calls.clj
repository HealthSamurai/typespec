(in-ns 'typespec.check)

(defn- deferred-function-call [ctx node {:keys [op stages spread target defaults operator] :as descriptor} args arg-nodes]
  (case op
    :unary-identity (if (or (:guards-disabled? ctx)
                            (get-in ctx [:env :var-declarations operator :root-may-change?]))
                      t/unknown
                      (first args))
    :truthy-return (let [{:keys [positive negative fallback]} descriptor
                         env (assoc (:env ctx) :strict-nil true)
                         input (first args)]
                     (if (and (not (:guards-disabled? ctx))
                              (not (and (:hinted? descriptor) (::opaque-root-redefs? ctx)))
                              (or (::t/truthy? input) (boolean-cast-preserves-truth? env input)))
                       (t/with-assumption
                        (t/union (if (= t/never (truth-part env input true)) t/never positive)
                                 (if (= t/never (truth-part env input false)) t/never negative))
                        (t/assumption input))
                       fallback))
    :runtime-cast
    (if (proofs/stable-collection-callable? ctx 'clojure.core/cast)
      (runtime-cast-result ctx (last (deferred-argument-nodes node args arg-nodes))
                           (class-object-target ctx (first args)) (second args))
      t/unknown)
    :instance-return (let [{:keys [class-name positive negative fallback]} descriptor]
                       (if-let [target (when-not (:guards-disabled? ctx) (t/load-class class-name))]
                         (let [input (first args)
                               members (t/read-members (assoc (:env ctx) :strict-nil true) input)
                               parts (map #(class-instance-parts ctx target nil %) members)]
                           (t/with-assumption (t/union (if (some first parts) positive t/never)
                                                       (if (some second parts) negative t/never))
                                              (t/assumption input)))
                         fallback))
    :completion-stage (let [{:keys [type label collection-reducer]} target]
                        (cond
                          (noncallable-scalar? type)
                          (do (report! ctx node "TSP2345" (str "completing: " label " is not callable")) t/unknown)
                          collection-reducer
                          (reduction-result ctx node (with-meta type {::collection-reducer collection-reducer}) args)
                          :else (call-inferred-target ctx node target args)))
    :memfn
    (let [[receiver & sites] (deferred-argument-nodes node args arg-nodes)
          actual (first args)
          owner (or (:owner descriptor) (class-of ctx actual))]
      (check-nil-receiver! ctx receiver actual)
      (if owner
        (java-call (assoc ctx :java-direct? (some? (:owner descriptor)))
                   node node owner (:method descriptor) false (vec sites) nil
                   {:receiver actual :argument-types (vec (rest args))})
        t/unknown))
    :trampoline (trampoline-result ctx (deferred-argument-nodes node args arg-nodes) args)
    :memoize
    (if (proofs/stable-collection-callable? ctx 'clojure.core/memoize)
      (function-result (memoized-callable ctx (first (deferred-argument-nodes node args arg-nodes)) (first args)))
      t/unknown)
    :memoized-identity (memoized-identity-result ctx (first args))
    :memoized-call
    (let [arity (:arity descriptor)
          result (specialize-call-return ctx node arity args arg-nodes)]
      (t/with-assumption (or (:ret arity) t/unknown) (t/assumption result)))
    :complement-constructor
    (if (proofs/stable-collection-callable? ctx 'clojure.core/complement)
      (let [site (first (deferred-argument-nodes node args arg-nodes))
            predicate (predicate-target ctx 'complement site (first args))]
        (t/with-assumption
         ^{::t/fn-instance true} {:t :fn :arities [{:params [] :rest t/any :ret (t/prim :boolean)
                            :deferred-call {:op :complement :target predicate}}]}
         (t/assumption (:type predicate))))
      t/unknown)
    :complement
    (if (and (proofs/stable-collection-callable? ctx 'clojure.core/not)
             (or (< (count args) 3) (proofs/stable-collection-callable? ctx 'clojure.core/apply)))
      (let [result (call-inferred-target ctx node target args arg-nodes)
            [yes no] (when (and (= 1 (count args)) (:guard-plan target) (not (:guards-disabled? ctx)))
                       (guards/split (:env ctx) (:guard-plan target) (first args)))]
        (t/with-assumption
         (condp = (possible-truth-values result)
           #{} t/never
           #{false} (t/lit true)
           #{true} (t/lit false)
           (cond (= t/never yes) (t/lit true)
                 (= t/never no) (t/lit false)
                 :else (t/prim :boolean)))
         (t/assumption result)))
      t/unknown)
    :every-pred-constructor
    (cond
      (not (proofs/stable-collection-callable? ctx 'clojure.core/every-pred)) t/unknown
      (and (> (count args) 3) (not (proofs/stable-collection-callable? ctx 'clojure.core/list*))) t/unknown
      (::representative-spread? ctx) (t/prim :fn)
      :else
      (let [predicates (mapv #(predicate-target ctx 'every-pred %1 %2)
                             (deferred-argument-nodes node args arg-nodes) args)]
        (t/with-assumption
         ^{::t/fn-instance true} {:t :fn :arities [{:params [] :rest t/any :ret (t/prim :boolean)
                            :deferred-call {:op :every-pred :stages predicates}}]}
         (some t/assumption args))))
    :every-pred (every-pred-result ctx node stages args arg-nodes)
    :function-constructor
    (cond
      (not (proofs/stable-collection-callable? ctx operator)) t/unknown
      (::representative-spread? ctx) (t/prim :fn)
      :else
      (let [site {:op :spread :synthetic true :pos (:pos node) :display "captured function"}]
        (indirect-function-constructor ctx node (symbol (name operator))
                                       (vec (deferred-argument-nodes site args arg-nodes)) (vec args))))
    :some-fn-constructor
    (cond
      (not (proofs/stable-collection-callable? ctx 'clojure.core/some-fn)) t/unknown
      ;; The number of predicates changes both evaluation order and the
      ;; all-false return value, so a representative spread cannot stand in.
      (::representative-spread? ctx) (t/prim :fn)
      :else (some-fn-type
             (mapv #(checked-call-target ctx 'some-fn %1 %2)
                   (deferred-argument-nodes node args arg-nodes) args)))
    :some-fn (some-fn-result ctx node stages args)
    :juxt (let [prefix (constructed-vector ctx (mapv #(call-inferred-target ctx node % args) stages))]
            (if (or (nil? spread) (= t/never prefix))
              prefix
              (let [{:keys [callback lower upper]} spread
                    value (call-inferred-target ctx node callback args)]
                (if (= t/never value)
                  (if (pos? lower) t/never prefix)
                  (let [suffix (length/with-bounds (coll-of :vector value) lower upper)]
                    (append-to-vectors ctx prefix [prefix] suffix))))))
    :fnil (let [env (:env ctx)
                inputs (mapv (fn [i argument]
                               (if-let [default (get defaults i)]
                                 (if (t/nilable? env argument)
                                   (t/with-assumption (t/union (t/remove-nil env argument) default)
                                                      (or (t/assumption argument) (t/assumption default)))
                                   argument)
                                 argument))
                             (range) args)
                ;; A default can come from another file. Do not blame the
                ;; caller's nil expression for an incompatible substitution.
                sites (when (seq arg-nodes)
                        (mapv (fn [before after site] (if (identical? before after) site node))
                              args inputs (deferred-argument-nodes node args arg-nodes)))]
            (call-inferred-target ctx node target inputs sites))))

(defn- deferred-collection-call [ctx node {:keys [op operator] :as descriptor} args arg-nodes]
  (case op
    :sort (if (proofs/stable-collection-callable? ctx operator)
            (sort-result ctx (symbol (name operator)) (vec (deferred-argument-nodes node args arg-nodes)) args)
            t/unknown)
    :realize (realization-result ctx node operator (deferred-argument-nodes node args arg-nodes)
                                 (mapv #(eff ctx %) args))
    :composed-sequence (composed-sequence-result ctx (or (first arg-nodes) node) operator (first args))
    :sequence-position (let [index (:index descriptor)]
                         (or (checked-sequence-position ctx node (name (sequence-position-var index)) (first args) index)
                             t/unknown))
    :shuffle (if (proofs/stable-collection-callable? ctx 'clojure.core/shuffle)
               (shuffle-result ctx (or (first arg-nodes) node) (eff ctx (first args)))
               t/unknown)
    :flatten (if (proofs/stable-collection-callable? ctx 'clojure.core/flatten)
               (lazy-seq-shape (flattened-sequence ctx (eff ctx (first args))))
               t/unknown)
    :distinct-predicate (cond
                          (not (proofs/stable-collection-callable? ctx 'clojure.core/distinct?)) t/unknown
                          (::representative-spread? ctx) (t/prim :boolean)
                          :else (distinct-predicate-result ctx node (mapv #(eff ctx %) args)))
    (:hash-set :sorted-set :sorted-map :sorted-map-by :sorted-set-by)
    (if (and (not (::representative-spread? ctx))
             (proofs/stable-collection-callable? ctx (symbol "clojure.core" (name op))))
      (indirect-constructor ctx node (symbol (name op))
                            (vec (deferred-argument-nodes node args arg-nodes)) (vec args))
      t/unknown)
    :array-call
    (if (and (not (::representative-spread? ctx)) (proofs/stable-collection-callable? ctx operator))
      (indirect-array-call ctx node (symbol (name operator))
                           (vec (deferred-argument-nodes {:op :spread :synthetic true :pos (:pos node)}
                                                         args arg-nodes)) (vec args))
      t/unknown)
    :sequence-call (indirect-sequence-call ctx node operator (deferred-argument-nodes node args arg-nodes) args)
    :replace (if (and (not (:guards-disabled? ctx)) (proofs/stable-collection-callable? ctx 'clojure.core/replace))
               (replacement-result ctx (first (deferred-argument-nodes node args arg-nodes)) (first args) (second args))
               t/unknown)
    :dedupe (if (proofs/stable-collection-callable? ctx 'clojure.core/dedupe)
              (dedupe-result ctx (first args))
              t/unknown)
    :distinct (if (proofs/stable-collection-callable? ctx 'clojure.core/distinct)
                (distinct-result ctx (or (first arg-nodes) node) (first args))
                t/unknown)
    :set (if (proofs/stable-collection-callable? ctx 'clojure.core/set)
           (set-result ctx (first args))
           t/unknown)
    :concat (if (proofs/stable-collection-callable? ctx 'clojure.core/concat)
              (let [result (checked-concat ctx (repeat node) args)
                    result (if (= :unknown (:t result)) (lazy-seq-shape (coll-of :seq t/unknown)) result)]
                (cond-> result
                  (::representative-spread? ctx) (dissoc :min-count :max-count)))
              t/unknown)
    :merge-with (if (and (not (::representative-spread? ctx))
                         (proofs/stable-collection-callable? ctx 'clojure.core/merge-with))
                  (apply-merge-with ctx node "merge-with" [node] args false)
                  t/unknown)
    :assoc (if (and (not (::representative-spread? ctx))
                    (proofs/stable-collection-callable? ctx 'clojure.core/assoc))
             (assoc-call ctx node "assoc" (deferred-argument-nodes node args arg-nodes) args)
             t/unknown)
    :assoc-in (if (and (not (::representative-spread? ctx))
                       (proofs/stable-collection-callable? ctx 'clojure.core/assoc-in))
                (apply-assoc-in ctx node "assoc-in" (deferred-argument-nodes node args arg-nodes) args)
                t/unknown)
    :construct-map (if (and (not (::representative-spread? ctx))
                            (proofs/stable-collection-callable? ctx operator))
                     (constructed-map ctx node (name operator) args (deferred-argument-nodes node args arg-nodes))
                     t/unknown)
    :dissoc (if (and (not (::representative-spread? ctx))
                     (proofs/stable-collection-callable? ctx 'clojure.core/dissoc))
              (dissoc-call ctx node "dissoc" (deferred-argument-nodes node args arg-nodes) args)
              t/unknown)
    :update (if (and (not (::representative-spread? ctx))
                     (proofs/stable-collection-callable? ctx operator)
                     (every? #(proofs/stable-collection-callable? ctx %)
                             '[clojure.core/get clojure.core/assoc clojure.core/apply]))
              (let [source (first args)
                    callback {:op :sym :val 'callback :pos (:pos node) :synthetic true}
                    result (apply-update ctx node (name operator) [node node callback] args
                                         (= operator 'clojure.core/update-in) false)]
                (if (and (identical? t/unknown result)
                         (every? map-assoc-source? (t/members (:env ctx) (eff ctx source))))
                  (t/with-assumption (t/prim :map) (t/assumption source))
                  result))
              t/unknown)
    :into-binary (if (and (not (::representative-spread? ctx))
                          (every? #(proofs/stable-collection-callable? ctx %)
                                  '[clojure.core/into clojure.core/reduce clojure.core.protocols/coll-reduce
                                    clojure.core/conj clojure.core/conj! clojure.core/transient
                                    clojure.core/persistent! clojure.core/with-meta clojure.core/meta]))
                   (into-binary-result ctx nil node (first args) (second args))
                   t/unknown)
    :into-transducer (if (proofs/stable-collection-callable? ctx 'clojure.core/into)
                       (if-let [origin (t/unknown-source (second args))]
                         (t/with-unknown-source t/unknown origin)
                         (unknown-at ctx node t/unknown :unchecked-transducer-invocation 'clojure.core/into))
                       t/unknown)
    :disj (if (and (not (::representative-spread? ctx))
                   (proofs/stable-collection-callable? ctx 'clojure.core/disj)
                   (invalid-sorted-edit? ctx "disj" (first args)
                                          (rest (deferred-argument-nodes node args arg-nodes)) (rest args)))
            t/never
            (disj-result ctx node args))
    :set-union (if (and (not (::representative-spread? ctx))
                        (proofs/stable-collection-callable? ctx 'clojure.set/union))
                 (set-union-result ctx (repeat node) (mapv #(eff ctx %) args))
                 t/unknown)
    :range (if (proofs/stable-collection-callable? ctx 'clojure.core/range)
             (t/with-assumption (or (fixed-range-shape ctx args)
                                    (literal-bounded-range-result ctx args (:fallback descriptor)))
                                (some t/assumption args))
             t/unknown)
    :count (if (proofs/stable-collection-callable? ctx 'clojure.core/count)
             (if (and (= 1 (count arg-nodes)) (finished-builder? ctx (first arg-nodes)))
               t/never
               (or (checked-count ctx (first args)) (:fallback descriptor)))
             t/unknown)
    :partition (if (proofs/stable-collection-callable? ctx operator)
                 (partition-call ctx node (symbol (name operator)) (vec (repeat (count args) node)) args)
                 t/unknown)
    (deferred-function-call ctx node descriptor args arg-nodes)))

;; Grouped case labels duplicate the branch bytecode for every label.
;; Keep the shared stability check and argument preparation out of those branches.
(defn- deferred-core-call [ctx node op args arg-nodes]
  (let [operator (symbol (name op))]
    (if (and (not (::representative-spread? ctx))
             (proofs/stable-collection-callable? ctx (symbol "clojure.core" (name op))))
      (let [sites (deferred-argument-nodes {:op :spread :synthetic true :pos (:pos node)} args arg-nodes)]
        (case op
          (:atom :set-validator! :reset! :reset-vals! :compare-and-set! :swap! :swap-vals!)
          (atom-operation ctx node operator (vec sites) (vec args))
          (:reduce :reductions :reduce-kv :update-keys :update-vals)
          (indirect-reduction ctx operator (vec sites) args)
          :empty (empty-result ctx (first sites) (first args))
          :select-keys (if (stable-map-selection? ctx)
                         (select-keys-result ctx sites (mapv #(eff ctx %) args))
                         t/unknown)
          :nth (checked-nth ctx sites args false)
          :find (checked-find ctx node sites args)
          :contains? (checked-contains ctx node sites (mapv #(eff ctx %) args))
          :get-in (apply-get-in ctx node "get-in" sites args)))
      t/unknown)))

(defn- deferred-access-call [ctx node {:keys [op operator] :as descriptor} args arg-nodes]
  (case op
    (:atom :set-validator! :reset! :reset-vals! :compare-and-set! :swap! :swap-vals!
     :reduce :reductions :reduce-kv :update-keys :update-vals
     :nth :find :get-in :empty :select-keys :contains?)
    (deferred-core-call ctx node op args arg-nodes)
    :get (if (proofs/stable-collection-callable? ctx 'clojure.core/get)
           (let [[source key not-found] args
                 [site key-site] (deferred-argument-nodes {:op :spread :synthetic true :pos (:pos node)}
                                                          args arg-nodes)]
             (checked-get ctx site key-site source (eff ctx key) (or not-found t/nil-t)))
           t/unknown)
    :seq (if (proofs/stable-collection-callable? ctx 'clojure.core/seq)
           (let [source (first args)]
             (if (report-invalid-sequence-args! ctx 'seq [node] [(eff ctx source)])
               t/unknown
               (sequence-tail ctx source 0 true)))
           t/unknown)
    :sequence-tail (if (proofs/stable-collection-callable? ctx operator)
                     (let [source (eff ctx (first args))]
                       (if (report-invalid-sequence-args! ctx (symbol (name operator)) [node] [source])
                         t/unknown
                         (sequence-tail ctx source 1 (:nullable? descriptor) (not (:nullable? descriptor)))))
                     t/unknown)
    :pop-stack (if (proofs/stable-collection-callable? ctx 'clojure.core/pop)
                 (pop-result ctx (or (first arg-nodes) node) (first args))
                 t/unknown)
    :sequence-last (if (proofs/stable-collection-callable? ctx 'clojure.core/last)
                     (last-sequence-result ctx node (first args))
                     t/unknown)
    :metadata (metadata-result ctx operator (deferred-argument-nodes node args arg-nodes) args false)
    :parameter-result (cond
                        (or (:guards-disabled? ctx) (::opaque-root-redefs? ctx)
                            (::representative-spread? ctx)
                            (not (proofs/stable-proof-var? (:env ctx) operator)))
                        (:fallback descriptor)
                        (= :mapped-vector (:guard descriptor)) (mapped-vector-return ctx descriptor args)
                        (= :mapped-sum (:guard descriptor)) (mapped-sum-return ctx node descriptor args arg-nodes)
                        (= :choice (:guard descriptor)) (parameter-choice-return ctx descriptor args)
                        (= :logical (:guard descriptor)) (parameter-logical-return ctx descriptor args)
                        (= :literal (:guard descriptor)) (parameter-literal-return ctx descriptor args)
                        :else
                        (if-let [arg (nth args (:index descriptor) nil)]
                          (let [input (eff ctx arg)
                                env (assoc (:env ctx) :strict-nil true)]
                            (case (:guard descriptor)
                              :identity arg
                              :map-binding
                              ;; A sequence of key/value arguments is converted to a map
                              ;; before destructuring. A direct get would be wrong there.
                              (if (and (proofs/stable-collection-callable? ctx 'clojure.core/get)
                                       (every? #(#{:map :map-of :nil} (:t %)) (t/members env input)))
                                (checked-get ctx nil nil arg (:selector descriptor) (:default descriptor))
                                (:fallback descriptor))
                              :vector-binding
                              (if (and (proofs/stable-collection-callable? ctx 'clojure.core/nth)
                                       (every? #(or (= :nil (:t %)) (#{:vector :seq} (:kind %)))
                                               (t/members env input)))
                                (positional-type ctx input (:position descriptor))
                                (:fallback descriptor))
                              :lookup (if (= (:arity descriptor) (count args))
                                        (lookup-return ctx descriptor arg args)
                                        (:fallback descriptor))
                              :truthy (if (boolean-cast-preserves-truth? env input)
                                        (t/with-assumption
                                         (t/union (truth-part env input true)
                                                  (if (= t/never (truth-part env input false)) t/never t/nil-t))
                                         (t/assumption arg))
                                        (:fallback descriptor))
                              :counted (if (every? #(or (#{:nil :coll :map :map-of} (:t %))
                                                        (string? (:val %)))
                                                   (t/members env input))
                                         (not-empty-result ctx node arg operator)
                                         (:fallback descriptor))
                              :nonempty (not-empty-result ctx (or (nth arg-nodes (:index descriptor) nil) node)
                                                          arg operator)))
                          (:fallback descriptor)))
    :literal-case (select-case-return ctx descriptor (nth args (:index descriptor) nil) arg-nodes)
    :apply (if (and (not (::representative-spread? ctx))
                    (proofs/stable-collection-callable? ctx 'clojure.core/apply)
                    (< (::apply-depth ctx 0) 16))
             ;; Missing sites are captured values, not the enclosing call's syntax.
             (let [site {:op :spread :synthetic true :pos (:pos node) :display "captured argument"}]
               (apply-result (update ctx ::apply-depth (fnil inc 0)) node
                             (deferred-argument-nodes site args arg-nodes) args))
             t/unknown)
    (deferred-collection-call ctx node descriptor args arg-nodes)))

(defn- run-deferred-call [ctx node {:keys [op target operator] :as descriptor} args arg-nodes]
  (case op
    :arithmetic (specialize-call-return ctx node {::arithmetic-operator operator :ret (:fallback descriptor)}
                                         args arg-nodes)
    :conj (if (and (not (::representative-spread? ctx))
                   (proofs/stable-collection-callable? ctx 'clojure.core/conj))
            (let [[target & items] (deferred-argument-nodes node args arg-nodes)]
              (conj-input-types ctx target (first args) items (next args)))
            t/unknown)
    :unary-predicate (unary-predicate-result ctx operator (first args) (:fallback descriptor))
    :validation (guard-result ctx (:guard-plan descriptor) (first args) (t/prim :boolean))
    :rand-int (random-integer-result ctx (first args))
    :naming (if (proofs/stable-collection-callable? ctx operator)
              (naming-call-result ctx operator args (:fallback descriptor))
              t/unknown)
    :string-search (if (proofs/stable-collection-callable? ctx operator)
                     (guarded-string-search-result ctx node operator args (:fallback descriptor))
                     t/unknown)
    :deref (if (proofs/stable-collection-callable? ctx 'clojure.core/deref)
             (deref-result ctx node nil (first args) nil (vec (rest args)))
             t/unknown)
    :transient-collection (if (and (proofs/stable-collection-callable? ctx operator)
                                   (not (::representative-spread? ctx)))
                            (let [sites (deferred-argument-nodes node args arg-nodes)
                                  identity? (and (= 1 (count args))
                                                 (#{'clojure.core/conj! 'clojure.core/disj!} operator))]
                              (if (and (not identity?) (finished-builder? ctx (first sites)))
                                t/never
                                (transient-call-result ctx operator sites args (:fallback descriptor))))
                            t/unknown)
    :reduced (if (and (proofs/stable-collection-callable? ctx operator)
                      (case operator
                        clojure.core/ensure-reduced (proofs/stable-collection-callable? ctx 'clojure.core/reduced)
                        clojure.core/unreduced (proofs/stable-collection-callable? ctx 'clojure.core/deref)
                        true))
               (reduced-call-result ctx operator (first args) (:fallback descriptor))
               t/unknown)
    :vec (if (every? #(proofs/stable-collection-callable? ctx %)
                     '[clojure.core/vec clojure.core/vector? clojure.core/with-meta])
           (vec-result ctx node (eff ctx (first args)))
           t/unknown)
    :list-constructor (cond
                        (not (proofs/stable-collection-callable? ctx operator)) t/unknown
                        (::representative-spread? ctx) (:fallback descriptor)
                        :else (constructed-list ctx args))
    :vector-constructor (if (proofs/stable-collection-callable? ctx 'clojure.core/vector)
                          (if (or (<= (count args) 6) (proofs/stable-collection-callable? ctx 'clojure.core/cons))
                            (constructed-vector ctx args)
                            (t/prim :vector))
                          t/unknown)
    :vector-slice (subvec-result ctx node args)
    :entry-position (if (proofs/stable-collection-callable? ctx operator)
                      (checked-entry-position ctx node (name operator) (first args) (entry-reader-indices operator))
                      t/unknown)
    :empty-test (empty-test-result ctx (or (first arg-nodes) node) (first args) (:fallback descriptor))
    :not-empty (if (proofs/stable-collection-callable? ctx 'clojure.core/not-empty)
                 (not-empty-result ctx node (first args) 'not-empty)
                 t/unknown)
    :zipmap (if (proofs/stable-collection-callable? ctx 'clojure.core/zipmap)
              (zipmap-result ctx (repeat node) args)
              t/unknown)
    :partition-by (if (and (proofs/stable-collection-callable? ctx operator) (not (::representative-spread? ctx)))
                    (if (= 1 (count args))
                      builtins/transducer-type
                      (partition-by-result ctx (deferred-argument-nodes {:op :spread :synthetic true :pos (:pos node)}
                                                                       args arg-nodes) args))
                    t/unknown)
    :sequence-slice (if (and (proofs/stable-collection-callable? ctx operator) (not (::representative-spread? ctx)))
                      (let [nodes (vec (deferred-argument-nodes node args arg-nodes))
                            inputs (mapv #(eff ctx %) args)]
                        (if (= operator 'clojure.core/drop-last)
                          (drop-last-result ctx node nodes inputs)
                          (sequence-slice-result ctx node (symbol (name operator)) nodes inputs)))
                      t/unknown)
    :while-sequence (if (and (proofs/stable-collection-callable? ctx operator) (not (::representative-spread? ctx)))
                      (if (= 1 (count args))
                        builtins/transducer-type
                        (while-sequence-result ctx node (symbol (name operator))
                                               (deferred-argument-nodes {:op :spread :synthetic true :pos (:pos node)}
                                                                        args arg-nodes)
                                               args))
                      t/unknown)
    :indexed-or-keep (if (and (proofs/stable-collection-callable? ctx operator) (not (::representative-spread? ctx)))
                       (if (= 1 (count args))
                         builtins/transducer-type
                         (indexed-or-keep-result ctx operator (deferred-argument-nodes node args arg-nodes) args))
                       t/unknown)
    :scan (if (proofs/stable-collection-callable? ctx operator)
            (scan-collection ctx node (symbol (name operator))
                             (deferred-argument-nodes {:op :spread :synthetic true :pos (:pos node)}
                                                      args arg-nodes) args)
            t/unknown)
    (:map :pmap :mapcat)
    (if (and (proofs/stable-mapping? ctx op) (not (and (= op :mapcat) (::representative-spread? ctx))))
      (apply-map-sequences ctx node (symbol (name op)) (name op)
                           (deferred-argument-nodes node args arg-nodes) args
                           (::contextual-operation (meta (first args))))
      t/unknown)
    :filter-collection (if (proofs/stable-collection-callable? ctx operator)
                         (filter-collection-result ctx node operator args)
                         t/unknown)
    :mapv (if (proofs/stable-mapv? ctx)
            (mapv-result ctx node (first args) (rest args))
            t/unknown)
    :comparator (comparator-call-result ctx node target args)
    :frequencies (if (stable-frequencies? ctx)
                   (frequencies-result ctx node (first args))
                   t/unknown)
    (deferred-access-call ctx node descriptor args arg-nodes)))
