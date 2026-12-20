(in-ns 'typespec.check)

(defn- ordered-transduce-vector-step? [ctx step initial]
  (let [sym (reducer-var ctx step)]
    (and (#{'clojure.core/conj 'clojure.core/into} sym)
         (proofs/stable-collection-callable? ctx sym)
         (or (= 'clojure.core/conj sym)
             (every? #(proofs/stable-collection-callable? ctx %)
                     '[clojure.core/reduce clojure.core/conj clojure.core/conj! clojure.core/transient
                       clojure.core/persistent! clojure.core/meta clojure.core/with-meta]))
         (or (nil? initial)
             (let [target (t/resolve-t (:env ctx) (eff ctx initial))]
               (and (vector-member? target) (not (:platform target)) (not (t/assumption initial)))))
         (= (get collection-reducers sym)
            (::collection-reducer (meta (probe ctx #(reduction-function % step []))))))))

(defn- ordered-transduce-source [source members]
  (if (next members)
    (when-let [layouts (transducer-source-layouts source members)]
      {:layouts layouts})
    (when-let [items (ordered-reduction-items (first members))]
      (when (<= (count items) transducer-position-limit)
        {:items (vec items)}))))

(defn- ordered-transduce-plan [ctx f initial source]
  (when (and (= 'completing (proofs/builtin-head ctx f))
             (proofs/stable-collection-callable? ctx 'clojure.core/completing))
    (let [[step finish :as args] (args-of f)
          members (t/members (:env ctx) source)]
      (when (and (<= 1 (count args) 2)
                 (ordered-reduction-context? ctx 'clojure.core/transduce)
                 (if finish
                   (or (not (callback-node? ctx finish)) (ordered-inline-reducer? ctx finish 1))
                   (stable-transducer-root? ctx 'clojure.core/identity)))
        (when-let [ordered-source (ordered-transduce-source source members)]
          (let [branch (when initial (first (ordered-inline-branches ctx step 2)))
                vector-step? (and (nil? branch) (ordered-transduce-vector-step? ctx step initial))]
            (when (or branch vector-step?)
              (assoc ordered-source :seed (or initial (t/tuple [])) :branch branch :vector-step? vector-step?))))))))

(defn- ordered-transducing-result [ctx f {:keys [seed branch vector-step?]} {:keys [items layouts upper]}]
  (let [[step finish] (args-of f)
        contextual-finish? (and finish (callback-node? ctx finish))
        eager-finish (when (and finish (not contextual-finish?))
                       (reduction-function ctx finish []))
        vector-step-type (when vector-step? (reduction-function ctx step []))
        reduce-items (if vector-step?
                       (partial reduce-vector-items ctx step vector-step-type seed)
                       #(reduce-ordered-inputs ctx 'clojure.core/transduce step seed (map vector %)))
        acc (cond
              (= t/never eager-finish) t/never
              layouts (observe-ordered-cases #(apply t/union (map reduce-items layouts)))
              :else (observe-ordered-reduction #(reduce-items items)))
        step-type (cond
                    vector-step? vector-step-type
                    (or (= t/never eager-finish) (= 0 upper)) (infer-unused-callback ctx step)
                    :else {:t :fn :arities [(callback-branch-shape ctx branch)]})
        finish-type (if contextual-finish?
                      (if (= t/never acc)
                        (infer-unused-callback ctx finish)
                        (reduction-function ctx finish [[acc]]))
                      eager-finish)
        reducer (record! ctx f (completed-reducer-type step step-type finish finish-type))]
    (if (some #{t/never} [acc reducer])
      t/never
      (reduction-result ctx f reducer [acc]))))

(defn- transduce-step-plan [ctx f seed {:keys [element lower upper]} init-calls]
  (let [start (reduction-start ctx f (widen (dissoc seed :fresh)))
        repeat? (or (nil? upper) (> upper 1))
        invariant (if repeat? (first (reduction-accumulator ctx f start [element] (seq init-calls))) start)
        args [(or invariant start) element]
        [step stopped] (probe ctx #(reduction-step % f (reduction-function % f (conj init-calls args)) args))]
    {:args args
     :completion (if invariant (t/union (if (zero? lower) seed t/never) step stopped) t/unknown)}))

(defn- missing-reduction-initializer? [type]
  (let [arities (:arities (call-shape type))
        zero (first (matching-arities type 0))
        deferred (:deferred-call zero)]
    (cond
      (= :completion-stage (:op deferred)) (recur (get-in deferred [:target :type]))
      (seq arities) (nil? zero)
      :else false)))

(defn- transducing-result [ctx f initial output stopped-initial]
  (let [init-calls (if initial [] [[]])
        init-type (when-not initial (probe ctx #(reduction-function % f init-calls)))
        output (when-not (missing-reduction-initializer? init-type) output)
        seed (or initial (probe ctx #(reduction-result % f init-type [])))
        step-plan (when (and output (not= t/never seed) (not= 0 (:upper output)))
                    (transduce-step-plan ctx f seed output init-calls))
        completion (when output
                     (cond-> (or (:completion step-plan) seed)
                       (not= t/never stopped-initial) (t/union stopped-initial)))
        call-completion? (and completion (not= t/never completion))
        calls (cond-> init-calls
                step-plan (conj (:args step-plan))
                call-completion? (conj [completion]))
        reducer (reduction-function ctx f calls)]
    (cond
      (= t/never reducer) t/never
      (noncallable-scalar? reducer)
      (do (report! ctx f "TSP2345" (str "transduce expects a reducing function, got " (t/show reducer)))
          t/unknown)
      :else
      (let [seed (or initial (reduction-result ctx f reducer []))]
        (when (and step-plan (not= t/never seed))
          (reduction-step ctx f reducer (:args step-plan)))
        (cond
          (= t/never seed) t/never
          (nil? completion) t/unknown
          call-completion? (reduction-result ctx f reducer [completion])
          :else t/never)))))

(defn- sequence-coercion [ctx source]
  (let [env (assoc (:env ctx) :strict-nil true)
        seq-class (t/class-type "clojure.lang.ISeq")]
    (t/with-assumption
     (apply t/union
            (for [member (t/read-members env source)]
              (cond
                (= t/never member) t/never
                (= t/nil-t member) (list-value-type ctx [])
                (or (= :seq (:kind member))
                    (and (= :prim (:t member)) (= :seq (:name member)))
                    (and (= :class (:t member)) (t/sub? env member seq-class))) member
                :else (sequence-tail ctx member 0 false))))
     (t/assumption source))))

(defn- transduced-sequence [ctx source {:keys [element lower upper items source-items layouts] :or {lower 0}}]
  (t/with-assumption
   (cond
     (= 0 upper) (list-value-type ctx [])
     layouts (apply t/union (map #(if (seq %) (filtered-layout :seq %) (list-value-type ctx [])) layouts))
     :else (cond-> (length/with-bounds (coll-of :seq (or element t/unknown)) lower upper)
             (or items source-items) (assoc :items (or items source-items))
             (pos? lower) lazy-seq-shape))
   (or (t/assumption source) (t/assumption element))))

(defn- sequence-map-plan [ctx xf multiple-sources?]
  (when (or (not multiple-sources?)
            (every? #(stable-transducer-root? ctx %) '[clojure.core/apply clojure.core/cons]))
    (let [budget (or (:transducer-alias-budget ctx) (volatile! map-path-budget))
          context (assoc ctx :transducer-consumer 'sequence :transducer-unwrapped-initial? true
                             :transducer-alias-budget budget)]
      (loop [analysis context, stage xf, following [], wrappers [], aliases [], identities []]
        (let [captured (local-transducer analysis stage)
              head (transducer-head analysis stage)
              [first-arg & remaining :as args] (args-of stage)
              flatten? (and multiple-sources? (= 'mapcat head))]
          (cond
            (and captured (< (count aliases) @budget))
            (recur (transducer-capture-context analysis captured) (:node captured) following wrappers
                   (conj aliases [analysis stage (:used? captured)]) identities)

            (and (= 1 (count args)) (or (= 'map head) flatten?))
            {:ctx analysis :stage stage :callback first-arg :following following
             :wrappers wrappers :aliases aliases :identities identities :flatten? flatten?}

            (and multiple-sources? (= 'comp head) first-arg (< (count wrappers) map-path-budget))
            (recur analysis first-arg (concat (map #(vector analysis %) remaining) following)
                   (conj wrappers [analysis stage]) aliases identities)

            (and multiple-sources?
                 (or (identity-transducer? analysis stage)
                     (and (= 'comp head) (empty? args) (stable-transducer-root? analysis 'clojure.core/identity))))
            (if-let [[site next-stage] (first following)]
              (recur site next-stage (next following) wrappers aliases (conj identities [analysis stage]))
              {:ctx analysis :stage stage :following following :wrappers wrappers :single-source-head 'identity})

            (and multiple-sources?
                 (or (and head (not= 'comp head) (known-transducer-form? analysis stage))
                     (cat-transducer? analysis stage)))
            {:ctx analysis :stage stage :following following :wrappers wrappers
             :single-source-head (or head 'cat)}))))))

(defn- sequence-source-combinations [sources]
  (when (and (some :layouts sources) (every? some? sources))
    (let [choices (mapv (fn [{:keys [source-items layouts]}] (or layouts [source-items])) sources)]
      (when (<= (reduce *' 1 (map count choices)) transducer-position-limit)
        (bounded-combinations [choices])))))

(defn- sequence-argument-slot [arguments row]
  (let [size (count arguments)]
    (loop [slot 0]
      (if (or (= slot size) (same-transducer-layout? row (nth arguments slot)))
        slot
        (recur (inc slot))))))

(defn- sequence-row-mapping-plan [combinations]
  (let [limit (* 2 transducer-position-limit)
        arguments (volatile! [])
        assign-slot (fn [slots row]
                      (let [known @arguments
                            slot (sequence-argument-slot known row)]
                        (if (< slot limit)
                          (do (when (= slot (count known))
                                (vswap! arguments conj row))
                              (conj slots slot))
                          (reduced nil))))
        slots (reduce (fn [slots sources]
                        (if-let [row-slots (reduce assign-slot [] (apply mapv vector sources))]
                          (conj slots row-slots)
                          (reduced nil)))
                      [] combinations)]
    (when slots {:arguments @arguments :slots slots})))

(defn- sequence-map-output [ctx callback sources inputs lower upper]
  (let [vector-constructor? (core-callback-head ctx callback #{'vector})
        invoke (cond
                 vector-constructor?
                 (fn [analysis args] (infer analysis callback) (constructed-vector analysis args))
                 (#{:kw :set} (:op callback))
                 (fn [analysis args]
                   (invoke-spread-callback analysis callback (infer analysis callback) args))
                 :else (fn [analysis args] (apply-fn-node analysis callback args)))
        callable (proofs/guard-symbol ctx callback)
        positional-ctx (when (and upper (<= 1 upper transducer-position-limit) (not *ordered-reduction*)
                                  (or (nil? callable) (stable-transducer-root? ctx callable)))
                         (if (callback-node? ctx callback)
                           (when-let [branches (ordered-inline-branches ctx callback (count sources))]
                             (assoc ctx ::callback-bodies [callback branches]))
                           ctx))
        positions (when positional-ctx
                    (mapv (partial transducer-source-positions ctx) sources))
        plan (some-> (sequence-source-combinations positions) sequence-row-mapping-plan)
        rows (if plan
               (:arguments plan)
               (when (and positions (every? :source-items positions))
                 (apply mapv vector (map :source-items positions))))
        arguments (when (seq rows) (mapcat identity rows))
        usable-rows? (and arguments (not-any? t/assumption arguments))
        direct-map (when (and plan usable-rows?)
                     (cond
                       (and vector-constructor? (not-any? #{t/never} arguments)) (partial constructed-vector ctx)
                       (and (= 1 (count sources)) (identity-transducer? ctx callback)
                            (proofs/stable-collection-callable? ctx 'clojure.core/identity)
                            (every? exact-runtime-literal? arguments)) first))
        precise? (when (and usable-rows? (nil? direct-map))
                   (binding [*ordered-reduction* true]
                     (probe positional-ctx
                            (fn [analysis]
                              (let [mapped (mapv #(invoke analysis %) rows)]
                                (and (not (probe-used-escape?))
                                     (not-any? #(or (t/assumption %) (#{:never :unknown :any} (:t %)))
                                               mapped)))))))
        mapped (cond
                 direct-map (do (infer ctx callback) (mapv direct-map rows))
                 precise? ((if plan observe-ordered-cases observe-ordered-reduction)
                           #(mapv (partial invoke positional-ctx) rows)))]
    (cond
      (and mapped plan) (transducer-layout-output (mapv #(mapv mapped %) (:slots plan)) nil)
      mapped (positional-transducer-output mapped nil)
      :else (transducer-output (invoke ctx inputs) lower upper))))

(defn- sequence-mapped-sources [ctx {analysis :ctx :keys [stage callback following wrappers aliases identities flatten?]} types]
  (let [parts (mapv #(mapping-source-summary ctx %) types)
        [lower upper] (shortest-sequence-bounds parts)
        _ (doseq [[site alias used?] aliases]
            (infer site alias)
            (vswap! (:transducer-alias-budget site) dec)
            (when-not (:quiet site) (vreset! used? true)))
        _ (doseq [[site identity] identities] (infer site identity))
        mapped (if (= 0 upper)
                 (do (infer-unused-callback analysis callback) (transducer-output t/never 0))
                 (sequence-map-output analysis callback types (mapv :element parts) lower upper))
        input (if flatten?
                (flatten-transducer-output analysis callback "mapcat cannot reduce callback result " mapped)
                mapped)
        output (apply-transducer-stages following input)]
    (record! analysis stage (t/prim :fn))
    (doseq [[site wrapper] wrappers] (record! site wrapper (t/prim :fn)))
    (if (and output (pos? lower) (= t/never (:element mapped)))
      t/never
      (t/with-assumption (transduced-sequence ctx nil output)
                         (or (some t/assumption types) (t/assumption (:element mapped)))))))

(defn- sequence-transformed-input [ctx xf plan sources types]
  (if plan
    (let [{analysis :ctx :keys [stage callback following wrappers single-source-head]} plan]
      (cond
        (or (and (not (callback-node? analysis callback)) (nonreturning-transducer-construction? analysis stage))
            (some (fn [[site node]] (nonreturning-transducer-construction? site node)) following))
        (do (doseq [[site wrapper] wrappers] (record! site wrapper t/never)) t/never)

        (report-invalid-sequence-args! ctx 'sequence sources types)
        (do (transducer-construction ctx xf) t/unknown)

        single-source-head
        (do
          (transducer-construction ctx xf)
          (if (some #(= 0 (:upper (mapping-source-summary ctx %))) types)
            (if (every? (fn [[site node]] (known-transducer-form? site node)) following)
              (list-value-type ctx [])
              (coll-of :seq t/unknown))
            (do (report! ctx (second sources) "TSP2554"
                         (str "sequence passes " (count sources) " inputs, but " single-source-head " accepts one")
                         :related [{:file (:file (:file analysis)) :pos (:pos stage)
                                    :message "leading transducer"}])
                (coll-of :seq t/unknown))))

        :else (sequence-mapped-sources ctx plan types)))
    (let [xf-type (if (known-transducer-form? ctx xf)
                    (transducer-construction ctx xf)
                    (infer ctx xf))]
      (cond
        (= t/never xf-type) t/never
        (report-invalid-sequence-args! ctx 'sequence sources types) t/unknown
        :else (coll-of :seq t/unknown)))))

(defmethod special 'sequence [ctx node _]
  (let [[first-arg & sources :as args] (args-of node)]
    (case (count args)
      0 (apply-arity! ctx node "sequence" ["1+"] 0)
      1 (let [source (eff ctx (infer ctx first-arg))]
          (if (report-invalid-sequence-args! ctx 'sequence args [source])
            t/unknown
            (sequence-coercion ctx source)))
      (let [types (mapv #(t/allow-platform-nil (infer ctx %)) sources)
            plan (sequence-map-plan ctx first-arg (next sources))]
        (cond
          (some #{t/never} types) (do (infer ctx first-arg) t/never)
          (or plan (next sources)) (sequence-transformed-input ctx first-arg plan sources types)
          (nonreturning-transducer-construction? ctx first-arg) t/never
          (report-invalid-sequence-args! ctx 'sequence sources types)
          (do (infer ctx first-arg) t/unknown)
          :else
          (let [source (first types)
                input (transducer-source ctx (first sources) source true)
                output (apply-transducer (assoc ctx :transducer-consumer 'sequence :transducer-unwrapped-initial? true)
                                         first-arg input)]
            (transduced-sequence ctx source output)))))))

(defn- filtered-map-reducer-context [ctx xf reducer]
  ;; A map used as the filter predicate emits its key only when the lookup
  ;; returns a truthy value. Keep the receiver and reducer parameter identities.
  (if (and (= :list (:op xf)) (empty? (:directives xf)) (not (env/tag-node xf))
           (= 'filter (transducer-head ctx xf)) (= 2 (count (:children xf)))
           (= 'completing (proofs/builtin-head ctx reducer))
           (proofs/stable-collection-callable? ctx 'clojure.core/transduce)
           (proofs/stable-collection-callable? ctx 'clojure.core/completing))
    (let [predicate (second (:children xf))
          [step :as reducer-args] (args-of reducer)
          map-local (when-not (env/tag-node predicate) (plain-local ctx predicate))
          map-binding (get-in ctx [:binding-ids map-local])]
      (if (and map-binding (<= 1 (count reducer-args) 2) (inline-callback? ctx step)
               (empty? (:directives step)) (not (env/tag-node step)))
        (assoc ctx ::callback-lookup-input [step map-binding 1 ::truthy-map-keys])
        ctx))
    ctx))

(defmethod special 'transduce [ctx node _]
  (let [[xf f a b :as args] (args-of node)]
    (cond
      (not (<= 3 (count args) 4))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "transduce expects 3 or 4 arguments")
          t/unknown)
      (nonreturning-transducer-construction? ctx xf) t/never
      :else
      (let [initial (when b (infer ctx a))
            source-node (or b a)
            source (eff ctx (infer ctx source-node))]
        (cond
          (some #{t/never} [initial source]) (do (infer ctx xf) (infer ctx f) t/never)
          (report-invalid-sequence-args! ctx 'transduce [source-node] [source])
          (do (infer ctx xf) (infer ctx f) t/unknown)
          :else (let [{:keys [items seed] source-layouts :layouts :as plan} (ordered-transduce-plan ctx f initial source)
                      seed (or seed initial)
                      initial-stop (when seed (second (ordered-reduction-parts ctx seed)))
                      unwrapped-initial? (and (= t/never initial-stop) (not (t/assumption initial)))
                      source-layouts (when unwrapped-initial? source-layouts)
                      ;; A reducer without an ordered plan can still use the
                      ;; exact element union emitted by a positional stage.
                      input (cond-> (transducer-source ctx source-node source (nil? plan))
                              items (assoc :items items)
                              source-layouts (assoc :layouts source-layouts))
                      output (apply-transducer (assoc ctx :transducer-consumer 'transduce
                                                         :transducer-unwrapped-initial? unwrapped-initial?)
                                               xf input)
                      {:keys [layouts] emitted :items} output
                      ;; A skipped step can return an already wrapped init unchanged to the source.
                      stopped-initial (if (and items emitted (< (count emitted) (count items)))
                                        initial-stop
                                        t/never)
                      ordered-layouts? (and unwrapped-initial? layouts
                                            (not (t/assumption (:element output)))
                                            (transducer-layouts-within-budget? layouts))
                      result (if (and (or items source-layouts)
                                      (or (and emitted (= t/never stopped-initial)) ordered-layouts?))
                               (ordered-transducing-result ctx f plan output)
                               (transducing-result (if (and b output) (filtered-map-reducer-context ctx xf f) ctx)
                                                   f initial output stopped-initial))]
                  (t/with-assumption result
                                     (or (t/assumption source) (t/assumption (:element output))))))))))

(defn- finite-transduced-map [ctx target element]
  (when (and (= :map (:t target)) (:complete-keys? target) (not (:record target))
             (empty? (:req target)) (empty? (:opt target)) (nil? (:map-index target)))
    (let [env (:env ctx)
          members (t/members env (eff ctx element))]
      (when (<= (bounded-count 33 members) 32)
        (let [entries (mapv (fn [member]
                              (cond
                                (= :nil (:t member)) []
                                (and (vector-member? member) (= 2 (count (:items member))))
                                (let [[key value] (:items member)
                                      keys (finite-map-keys env key)]
                                  (when (and (seq keys) (<= (count keys) 32) (every? keyword? keys))
                                    (mapv #(vector % value) keys)))))
                            members)]
          (when (every? some? entries)
            (let [fields (reduce (fn [fields [key value]] (update fields key (fnil t/union t/never) value))
                                 {} (mapcat identity entries))]
              (when (<= (count fields) 32)
                ;; Any emitted entry can be omitted, but each key retains its own value type.
                (-> target
                    (dissoc :fresh :min-count :max-count :checked-map-count?)
                    (assoc :opt fields))))))))))

(defn- into-transformed-map [ctx target {:keys [node element lower items source-items]}]
  (if-let [positions (or items source-items)]
    (t/with-assumption (conj-map-values ctx target (repeat node) (map #(eff ctx %) positions) "into")
                       (or (t/assumption target) (t/assumption element)))
    (if (:record target)
      (into-record-elements ctx node target element lower)
      (let [assumption (or (t/assumption target) (t/assumption element))]
        (if-let [shape (finite-transduced-map ctx target element)]
          (t/with-assumption shape assumption)
          (let [domain (map-conj-domain target)
                result (conj-map-step ctx node domain [(eff ctx element)] "into")]
            (cond
              (= t/never result) (if (pos? lower) t/never (dissoc target :fresh))
              (and (= :map-of (:t result)) (or (= :map-of (:t target)) (= t/never (:k domain))))
              (t/with-assumption result assumption)
              :else (t/prim :map))))))))

(defn- into-transformed [ctx target out & [{:keys [node lower upper items source-items] :or {lower 0} :as output}]]
  (if (= t/never out)
    (dissoc target :fresh)
    (let [assumption (or (t/assumption out) (t/assumption target))
          out (dissoc out :fresh)
          positions (or items source-items)]
      (apply t/union
             (for [member (t/members (:env ctx) target)
                   :let [m (source-record-shape (:env ctx) member)]]
               (case (:t m)
                 :coll (let [element (if (= :set (:kind m)) (set-element-type out) (widen out))
                             result (update (dissoc (forget-list-kind m) :fresh :items :prefix-items :seqable-element
                                                    :min-count :max-count :entry-map :iterate-seed)
                                            :of t/union element)]
                         (if output
                           (let [[target-min target-max] (length/bounds m)
                                 minimum (case (:kind m)
                                           :vector (+' target-min lower)
                                           :set (max target-min (min 1 lower))
                                           target-min)]
                             (cond-> (length/with-bounds result minimum
                                                        (when (and target-max upper) (+' target-max upper)))
                               (and (= :vector (:kind m)) (:items m) positions)
                               (-> (assoc :items (into (:items m) positions))
                                   (t/with-assumption assumption))))
                           result))
                 (:map :map-of) (if node (into-transformed-map ctx m output) (t/prim :map))
                 :nil (let [result (cond-> (coll-of :seq out)
                                     output (length/with-bounds (max 1 lower) upper)
                                     (seq positions) (-> (assoc :items (vec (rseq positions)))
                                                         (t/with-assumption assumption)))]
                        (cond-> result (zero? lower) (t/union t/nil-t)))
                 :prim (cond
                         (and node (= :map (:name m))) (into-transformed-map ctx m output)
                         (#{:vector :set :seq :map :coll} (:name m)) m
                         :else t/unknown)
                 :never t/never
                 :any t/any
                 t/unknown))))))

(defn- map-into-member [ctx node target source]
  (cond
    (= t/never source) t/never
    (or (= t/nil-t source) (= (t/lit "") source) (= 0 (:max-count source))) target
    (#{:map :map-of} (:t source)) (conj-map-value ctx node target source)
    (and (#{:seq :vector} (:kind source)) (:items source))
    (let [items (:items source)
          nodes (if (and (= :vector (:op node)) (= (count items) (count (:children node))))
                  (:children node)
                  (repeat node))]
      (conj-map-values ctx target nodes items))
    (= :coll (:t source))
    (let [lower (first (length/bounds source))]
      (if (record-member? (:env ctx) target)
        (into-record-elements ctx node (source-record-shape (:env ctx) target) (:of source) lower)
        (let [result (conj-map-step ctx node (map-conj-domain target) [(:of source)])]
          (if (and (= t/never result) (zero? lower)) target result))))
    (or (and (= :lit (:t source)) (string? (:val source)))
        (unsupported-sequence-member ctx source))
    (do (report! ctx node "TSP2345" (str "into cannot add entries from " (t/show source) " to a map")) t/never)
    :else t/unknown))

(defn- checked-map-into [ctx node target targets source]
  (if-let [pairs (bounded-combinations [[targets (t/members (:env ctx) source)]])]
    (t/with-assumption (apply t/union (map (fn [[to from]] (map-into-member ctx node to from)) pairs))
                       (or (t/assumption target) (t/assumption source)))
    t/unknown))

(defn- into-nil-result [ctx node target source]
  (if (every? #(proofs/stable-collection-callable? ctx %)
              '[clojure.core/into clojure.core/reduce clojure.core/conj clojure.core.protocols/coll-reduce])
    (t/with-assumption
     (apply t/union
            (for [member (t/members (:env ctx) source)]
              (if (unsupported-sequence-member ctx member)
                (do (report! ctx node "TSP2345" (str "into cannot reduce " (t/show member))) t/never)
                (let [sequence (or (map-entry-sequence member) member)
                      [lower upper] (sequence-member-bounds sequence)
                      element (if (= 0 upper) t/never (elem-type ctx sequence))]
                  (into-transformed ctx target element
                                    {:lower lower :upper upper
                                     :items (or (ordered-reduction-items sequence) (:java-list-items sequence))})))))
     (or (t/assumption target) (t/assumption source)))
    t/unknown))

(defn- into-binary-result [ctx to from target source]
  (let [source (eff ctx source)
        members (t/members (:env ctx) target)]
    (cond
      (some #{t/never} [target source]) t/never
      (= t/nil-t target) (into-nil-result ctx from target source)
      (every? vector-member? members) (checked-vector-into ctx from target members source)
      (every? #(or (#{:map :map-of} (:t %)) (source-record-member? (:env ctx) %)) members)
      (checked-map-into ctx from target members source)
      (and (= :vector (:op to)) (empty? (:children to))) (coll-of :vector (elem-type ctx source))
      (or (and (= :set (:op to)) (empty? (:children to)))
          (and (every? set-type? members) (every? #(= 0 (second (length/bounds %))) members)))
      (let [result (set-coll-of (elem-type ctx source))]
        (apply t/union (map #(preserve-set-implementation result %) members)))
      (some #(or (:items %) (length/constrained? %) (:map-index %)) members)
      (into-transformed ctx target (elem-type ctx source))
      :else (dissoc target :fresh))))

(defmethod special 'into [ctx node _]
  (let [[to second-arg from :as args] (args-of node)]
    (case (count args)
      0 (coll-of :vector t/never)
      1 (infer ctx to)
      2 (into-binary-result ctx to second-arg (infer ctx to) (infer ctx second-arg))
      3 (let [target (infer ctx to)]
          (cond
            (= t/never target) t/never
            (nonreturning-transducer-construction? ctx second-arg) t/never
            :else
            (let [source (infer ctx from)]
              (if (= t/never source)
                (do (infer-transducer-construction ctx second-arg) t/never)
                (let [unwrapped-initial? (and (not (t/assumption target))
                                              (= t/never (second (ordered-reduction-parts ctx target))))
                      map-key-origin (keys-source-binding ctx from)
                      transformer (transducer-head ctx second-arg)
                      context (cond-> (assoc ctx :transducer-consumer 'into :transducer-unwrapped-initial? unwrapped-initial?)
                                (and unwrapped-initial? (= 'map transformer) (= :map (:t target))
                                     (:complete-keys? target) (empty? (:req target)) (empty? (:opt target))
                                     (not (:map-index target)) (not (:record target)))
                                (assoc ::map-source-entry-positions true)
                                (and map-key-origin (= 'filter transformer)
                                     (proofs/stable-collection-callable? ctx 'clojure.core/into)
                                     (proofs/stable-collection-callable? ctx 'clojure.core/transduce))
                                (assoc ::callback-lookup-input [(second (:children second-arg)) map-key-origin]))
                      input (transducer-source ctx from (eff ctx source) unwrapped-initial?)
                      output (some-> (apply-transducer context second-arg input)
                                     (assoc :node second-arg))
                      out (get output :element t/unknown)]
                  (when-let [bad (unsupported-sequence-member ctx source)]
                    (report! ctx from "TSP2345" (str "into cannot reduce " (t/show bad))))
                  (if-let [layouts (:layouts output)]
                    (apply t/union
                           (map (fn [items]
                                  (let [branch (positional-transducer-output items (t/assumption out))]
                                    (into-transformed ctx target (:element branch) (assoc branch :node second-arg))))
                                layouts))
                    (into-transformed ctx target out output)))))))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "into expects zero to three arguments")
          t/unknown))))

(defn- eduction-source [ctx node source]
  (let [{:keys [source-items layouts]} (transducer-source-positions ctx source)]
    (cond
      layouts (transducer-layout-output layouts nil)
      (and source-items (<= (count source-items) transducer-position-limit))
      (positional-transducer-output source-items nil)
      (every? #(or (#{:coll :map :map-of :nil} (:t %))
                   (= :string (:name %)) (some? (literal-string-size %)) (array-component %)
                   (= "clojure.core.Eduction" (:name %)) (:seqable-element %))
              (t/members (:env ctx) source))
      (transducer-source ctx node source)
      :else (transducer-output t/unknown nil))))

(defn- eduction-type [source {:keys [element lower upper items layouts]
                              :or {element t/unknown lower 0}}]
  (let [base (t/class-type "clojure.core.Eduction")]
    (t/with-assumption
     (cond
       layouts (apply t/union (map #(assoc base :items % :java-element-value (apply t/union %)) layouts))
       items (assoc base :items items :java-element-value element)
       :else (length/with-bounds (assoc base :java-element-value element) lower upper))
     (or (t/assumption source) (t/assumption element)))))

(defmethod special 'eduction [ctx node _]
  (let [args (args-of node)
        source-node (peek args)
        stages (if source-node (pop args) [])
        source (if source-node (eff ctx (infer ctx source-node)) t/nil-t)]
    (if (or (some #(nonreturning-transducer-construction? ctx %) stages) (= t/never source))
      t/never
      (let [context (assoc ctx :transducer-consumer 'eduction :transducer-unwrapped-initial? false
                               :transducer-alias-budget (volatile! map-path-budget))
            operators (cond-> '[clojure.core/comp clojure.core/apply clojure.core/last clojure.core/butlast]
                        (empty? stages) (conj 'clojure.core/identity))
            output (if (every? #(proofs/stable-collection-callable? ctx %) operators)
                     (apply-transducer-stages context stages (eduction-source ctx source-node source))
                     (do (run! #(infer ctx %) stages) nil))]
        (eduction-type source output)))))
