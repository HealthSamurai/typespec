(in-ns 'typespec.check)

(def ^:private comp-identity
  (function-result
   (t/parse-type {:fail #(throw (ex-info "Invalid comp identity signature" {:form %}))}
                 '(t/all [a] [a :-> a]))))

(defn- checked-call-target [ctx head function inferred-type]
  (let [type (t/resolve-t (:env ctx) (eff ctx inferred-type))
        index (positional-callback-index ctx function)
        entry-index (when-not (:guards-disabled? ctx) (entry-callback-index ctx function))]
    (when (noncallable-scalar? type)
      (report! ctx function "TSP2345" (str head " expects a callable value, got " (t/show type))))
    (cond-> {:type type :label (or (:display function) (parse/unparse function))}
      (some? index) (assoc :projection [:sequence index])
      (some? entry-index) (assoc :projection [:entry entry-index]))))

(defn- inferred-call-target [ctx head function]
  (checked-call-target ctx head function (infer ctx function)))

(defn- comparator-parameter [ctx type]
  (let [arities (when (= :fn (:t type)) (matching-arities type 2))
        {:keys [params rest kwargs]} (first arities)]
    (when (and (= 1 (count arities)) (not kwargs))
      (let [[left right] (take 2 (concat params (repeat rest)))
            domain (t/resolve-t (:env ctx) left)]
        (when (and left (= left right) (not (unresolved-type? domain)))
          left)))))

(defn- comparator-result [ctx predicate input]
  (let [env (:env ctx)
        type (t/resolve-t env (eff ctx input))]
    (cond
      (= t/never type) t/never
      (or (:guards-disabled? ctx) (not (proofs/stable-proof-var? env 'clojure.core/comparator))) t/unknown
      :else (if-let [parameter (comparator-parameter ctx type)]
              (t/with-assumption
               (with-meta
                 {:t :fn :arities [{:params [parameter parameter] :ret (t/fixed-int-range -1 2)
                                   :deferred-call {:op :comparator
                                                   :target {:type type :label (or (:display predicate) (parse/unparse predicate))}}}]}
                 {::t/native-closure true})
               (t/assumption type))
              t/unknown))))

(defmethod special 'comparator [ctx node _]
  (let [[predicate :as args] (args-of node)]
    (if (not= 1 (count args))
      (do (run! #(infer ctx %) args)
          (apply-arity! ctx node "comparator" [1] (count args)))
      (comparator-result ctx predicate (infer ctx predicate)))))

(defn- juxt-stages [stages]
  ;; Repeated functions occupy distinct result positions. Without the
  ;; index, diagnostics at their shared invocation site collapse together.
  (let [counts (frequencies (map :label stages))]
    (if (some #(< 1 %) (vals counts))
      (mapv (fn [i stage]
              (if (< 1 (counts (:label stage)))
                (update stage :label #(str % " at juxt index " i))
                stage))
            (range) stages)
      stages)))

(defn- juxt-type
  ([stages] (juxt-type stages nil))
  ([stages spread]
   (if (some #(= t/never (:type %)) stages)
     t/never
     (t/with-assumption
      ^{::t/fn-instance true} {:t :fn :arities [{:params [] :rest t/any :ret t/unknown
                        :deferred-call (cond-> {:op :juxt :stages (juxt-stages stages)} spread (assoc :spread spread))}]}
      (or (some (comp t/assumption :type) stages) (t/assumption (get-in spread [:callback :type])))))))

(defn- spread-juxt-type [ctx prefix inputs tail source]
  (let [{:keys [element lower upper]} (sequence-summary ctx (eff ctx source))]
    (if (or (seq prefix) (pos? lower))
      (let [stages (mapv #(checked-call-target ctx 'juxt %1 %2) prefix inputs)
            spread (when-not (= 0 upper)
                     {:callback (checked-call-target ctx 'juxt tail element) :lower lower :upper upper})]
        (t/with-assumption (juxt-type stages spread) (t/assumption source)))
      t/unknown)))

(defmethod special 'juxt [ctx node head]
  (if-let [functions (seq (args-of node))]
    (juxt-type (mapv #(inferred-call-target ctx head %) functions))
    (do (report! ctx node "TSP2554" "juxt expects at least one function") t/unknown)))

(defmethod special 'some-fn [ctx node head]
  (if-let [functions (seq (args-of node))]
    (some-fn-type (mapv #(inferred-call-target ctx head %) functions))
    (do (report! ctx node "TSP2554" "some-fn expects at least one function")
        t/unknown)))

(defn- fnil-result [target values]
  (let [inputs (conj values (:type target))]
    (if (some #{t/never} inputs)
      t/never
      (t/with-assumption
       ^{::t/fn-instance true} {:t :fn :arities [{:params (vec (repeat (min 2 (count values)) t/any))
                          :rest t/any :ret t/unknown
                          :deferred-call {:op :fnil :target target :defaults values}}]}
       (some t/assumption inputs)))))

(defmethod special 'fnil [ctx node head]
  (let [[function & defaults :as args] (args-of node)]
    (if (<= 1 (count defaults) 3)
      (fnil-result (inferred-call-target ctx head function) (mapv #(infer ctx %) defaults))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "fnil expects a function and one to three defaults")
          t/unknown))))

(defmethod special 'comp [ctx node _]
  (let [stages (args-of node)]
    (if (seq stages)
      (or (compose-functions ctx stages nil) t/unknown)
      comp-identity)))

(defmethod special 'partial [ctx node _]
  (let [[f & args] (args-of node)]
    (cond
      (nil? f) (do (report! ctx node "TSP2554" "partial expects at least one argument") t/unknown)
      (empty? args) (infer ctx f)
      :else (or (partial-function ctx node f args nil) t/unknown))))

(defn- sequence-source [ctx source]
  (let [members (t/members (:env ctx) source)
        normalized (apply t/union (map #(or (map-entry-sequence %) %) members))]
    (t/with-assumption normalized (t/assumption source))))

(defn- mapping-source-summary [ctx source]
  (sequence-summary ctx (sequence-source ctx source)))

(defmethod special 'mapcat [ctx node _]
  (let [[f & colls :as args] (args-of node)
        types (into [(when f (t/prim :fn))] (map #(infer ctx %)) colls)]
    (apply-map-sequences ctx node 'mapcat "mapcat" args types true)))

(defn- positional-constructor [ctx callback]
  (when-not (or (:guards-disabled? ctx) (::opaque-root-redefs? ctx))
    (case (core-callback-head ctx callback #{'list 'vector})
      list constructed-list
      vector constructed-vector
      nil)))

(def ^:private transducer-position-limit 8)

(defn- mapped-ordered-positions [ctx f items]
  ;; Keep the ordinary callback check for diagnostics, uses and escapes.
  ;; A bounded probe only refines the output slots of an ordered input.
  (when (and (not *ordered-reduction*) (seq items) (<= (count items) transducer-position-limit)
             (not (or (:guards-disabled? ctx) (::opaque-root-redefs? ctx) (::mapped-lookup ctx)))
             (every? #(and (#{:map :nil :lit} (:t %)) (not (:platform %)) (not (t/assumption %))) items)
             (empty? (:directives f)) (not (env/tag-node f))
             (or (= :kw (:op f)) (callback-node? ctx f)
                 (and (= 'comp (proofs/builtin-head ctx f)) (proofs/stable-collection-callable? ctx 'clojure.core/comp))
                 (when-let [sym (proofs/guard-symbol ctx f)] (proofs/stable-proof-var? (:env ctx) sym))))
    (let [positions (mapped-transducer-items ctx 'map f items)]
      (when (not-any? t/assumption positions) positions))))

(defn- mapped-constructor-positions [ctx head callback sources maximum]
  (when (and maximum (<= 1 maximum 8) (<= (count sources) 6))
    (when-let [construct (positional-constructor ctx callback)]
      (when (and (not-any? t/assumption sources)
                 (case head map (proofs/stable-map? ctx) mapv (proofs/stable-mapv? ctx) false))
        (let [columns (mapv #(ordered-reduction-items (single-member ctx %)) sources)]
          (when (every? some? columns)
            (infer ctx callback)
            (apply mapv (fn [& row] (construct ctx row)) columns)))))))

(defn- map-lookup-positions [ctx callback sources maximum]
  (when (and maximum (<= 1 maximum 64) (not (callback-node? ctx callback)))
    (let [positions (mapv #(:items (single-member ctx %)) sources)]
      (when (every? some? positions)
        (let [env (:env ctx)
              members (t/members env (quietly ctx callback))]
          (when (or (spread-map-target? members) (every? vector-member? members))
            (let [lookup (infer ctx callback)
                  label (parse/unparse callback)]
              (apply mapv (fn [& inputs]
                            (callable-data-result ctx callback callback label lookup
                                                  (repeat (count inputs) callback) inputs))
                     positions))))))))

(defn- shortest-sequence-bounds [parts]
  [(apply min (map :lower parts))
   (when-let [maxima (seq (keep :upper parts))] (apply min maxima))])

(defn- mapcat-shape [ctx f result minimum maximum]
  (let [ret (eff ctx result)]
    (if-let [invalid (invalid-seq-source ctx ret)]
      (do (report! ctx f "TSP2345" (str "mapcat cannot sequence callback result " (t/show invalid)))
          (coll-of :seq t/unknown))
      (let [{:keys [element lower upper]} (mapping-source-summary ctx ret)]
        ;; Each row up to the shortest input contributes one callback sequence.
        (length/with-bounds (coll-of :seq element) (*' minimum lower)
                            (cond
                              (or (= 0 maximum) (= 0 upper)) 0
                              (and maximum upper) (*' maximum upper)))))))

(defn- apply-map-sequences [ctx node head label [f & colls] [callback & inputs] contextual?]
  (let [sources (mapv #(eff ctx %) inputs)
        uninvoked (fn [type]
                    (when contextual? (infer ctx f))
                    type)]
    (cond
      (and (= 'pmap head) (empty? sources))
      (do (uninvoked nil) (apply-arity! ctx node label ["2+"] (if callback 1 0)))
      (nil? callback) (apply-arity! ctx node label ["1+"] 0)
      (and (= 'mapcat head) (not (proofs/stable-mapcat? ctx))) (uninvoked t/unknown)
      (empty? sources) (if (= t/never (if contextual? (infer ctx f) callback)) t/never builtins/transducer-type)
      (some #{t/never} sources) (uninvoked t/never)
      (report-invalid-sequence-args! ctx head colls sources) (uninvoked t/unknown)
      :else
      (let [parts (mapv #(mapping-source-summary ctx %) sources)
            [minimum maximum] (shortest-sequence-bounds parts)
            arguments (mapv :element parts)
            element (cond
                      (= 0 maximum) (uninvoked t/never)
                      (core-callback-head ctx f #{'vector}) (uninvoked (constructed-vector ctx arguments))
                      contextual? (apply-fn-node ctx f arguments)
                      :else (invoke-spread-callback ctx f callback arguments))]
        (t/with-assumption
         (lazy-seq-shape
          (if (= 'mapcat head)
            (mapcat-shape ctx f element minimum maximum)
            (length/with-bounds (coll-of :seq element) minimum maximum)))
         (or (some t/assumption sources) (t/assumption element)))))))

(declare ^:private filter-source-shape ^:private bounded-callback-index)

(defn- partial-collection-callback-context [ctx {:keys [op operator]} inputs]
  (when (case op
          (:map :pmap :mapcat :mapv) (proofs/stable-mapping? ctx op)
          (:scan :filter-collection :indexed-or-keep :while-sequence :partition-by) (proofs/stable-collection-callable? ctx operator)
          false)
    (let [sources (mapv #(eff ctx %) inputs)]
      (when-not (some #(or (= t/never %) (unsupported-sequence-member ctx %)) sources)
        (let [parts (if (= :filter-collection op)
                      [(second (filter-source-shape ctx (first sources)))]
                      (mapv #(mapping-source-summary ctx %) sources))]
          (when-not (some #(= 0 (:upper %)) parts)
            (direct-callback-context
             (if (and (= :indexed-or-keep op) (not= operator 'clojure.core/keep))
               [(bounded-callback-index ctx (first sources) (:upper (first parts)) false)
                (:element (first parts))]
               (mapv :element parts))
             false)))))))

(defn- mapv-result [ctx node callback inputs]
  (let [sources (mapv #(eff ctx %) inputs)]
    (cond
      (some #{t/never} (cons callback sources)) t/never
      (report-invalid-sequence-args! ctx 'mapv (repeat node) sources) t/unknown
      :else
      (let [parts (mapv #(mapping-source-summary ctx %) sources)
            [minimum maximum] (shortest-sequence-bounds parts)
            element (if (= 0 maximum) t/never
                        (invoke-spread-callback ctx node callback (mapv :element parts)))]
        (t/with-assumption
         (assoc (length/with-bounds (coll-of :vector element) minimum maximum)
                :jvm-class "clojure.lang.PersistentVector")
         (or (some t/assumption sources) (t/assumption element)))))))

(defn- callback-source-id [ctx coll]
  (when (and (::seq-callbacks ctx) (not (env/tag-node coll)))
    (get (:binding-ids ctx) (plain-local ctx coll))))

(defn- invoked-on-element [ctx callback source-id]
  ;; (when (seq xs) f) can only be invoked by map/keep/filter on xs
  ;; after an element exists. The value outside this call remains nullable.
  (if-let [local (when (and source-id (not (:guards-disabled? ctx))
                            (not (::opaque-root-redefs? ctx)) (not (env/tag-node callback)))
                   (plain-local ctx callback))]
    (if (identical? source-id (get (::seq-callbacks ctx) (get (:binding-ids ctx) local)))
      (update-in ctx [:locals local] #(t/remove-nil (:env ctx) %))
      ctx)
    ctx))

(defn- mapped-lookup-context [ctx head callback colls source]
  (or (when (and (::truthy-map-inputs ctx) (not (next colls)) (not (:guards-disabled? ctx)))
        (let [composed? (= 'comp (proofs/builtin-head ctx callback))
              lookup (if composed? (last (args-of callback)) callback)]
          (when (and (contains? (::truthy-map-inputs ctx) (local-index-pair ctx lookup (first colls)))
                     (or (not composed?) (proofs/stable-collection-callable? ctx 'clojure.core/comp))
                     (case head map (proofs/stable-map? ctx) mapv (proofs/stable-mapv? ctx) false))
            (let [env (:env ctx)
                  proof (cond
                          ;; A direct lookup already carries the complete value
                          ;; type, including nil. Only mark an unproved link
                          ;; when forwarding its result to another stage.
                          (and composed? (next (args-of callback)) (= :unknown (:t source))) source
                          (every? #(and (= :coll (:t %)) (#{:vector :set} (:kind %))
                                        (not (:platform %))
                                        (every? stable-dictionary-key? (t/members env (:of %))))
                                  (t/members env source)) :truthy)]
              (when proof (assoc ctx ::mapped-lookup lookup ::lookup-proof proof))))))
      ctx))

(doseq [[head kind] {'map :seq 'mapv :vector 'pmap :seq}]
  (defmethod special head [ctx node _]
    (let [[f & colls] (args-of node)
          sources (mapv #(eff ctx (infer ctx %)) colls)]
      (cond
        (and f (= 'map head) (empty? colls))
        (if (= t/never (infer ctx f)) t/never builtins/transducer-type)

        (empty? colls)
        (do (when f (infer ctx f))
            (report! ctx node "TSP2554" (if (= 'map head)
                                         "map expects at least one argument"
                                         (str (name head) " expects a function and at least one collection")))
            t/unknown)

        (some #{t/never} sources)
        (do (infer ctx f) t/never)

        (report-invalid-sequence-args! ctx head colls sources)
        (do (infer ctx f) t/unknown)

        :else
        (let [parts (mapv #(mapping-source-summary ctx %) sources)
              [minimum maximum] (shortest-sequence-bounds parts)
              ctx (invoked-on-element ctx f (callback-source-id ctx (first colls)))
              ctx (mapped-lookup-context ctx head f colls (first sources))
              positions (or (mapped-constructor-positions ctx head f sources maximum)
                            (map-lookup-positions ctx f sources maximum))
              element (cond
                        (= 0 maximum) (do (infer ctx f) t/never)
                        positions (apply t/union positions)
                        :else (apply-fn-node ctx f (mapv :element parts)))
              positions (or positions
                            (when (and maximum (<= 1 maximum transducer-position-limit)
                                       (= 1 (count sources)) (not (t/assumption (first sources)))
                                       (not (t/assumption element)) (not= t/never element)
                                       (case head map (proofs/stable-map? ctx) mapv (proofs/stable-mapv? ctx) false))
                              (mapped-ordered-positions ctx f (ordered-reduction-items (single-member ctx (first sources))))))
              element (if (identical? f (::mapped-lookup ctx))
                        (guarded-lookup-result ctx (::lookup-proof ctx) element)
                        element)]
          (if (and (= :vector kind) (some #{t/never} positions))
            t/never
            (t/with-assumption
             (cond-> (length/with-bounds (coll-of kind element) minimum maximum)
               positions (assoc :items positions)
               (= :vector kind) (assoc :jvm-class "clojure.lang.PersistentVector")
               (= :seq kind) (assoc :jvm-class "clojure.lang.LazySeq")
               ;; The lazy wrapper and the sequence it produces have different classes.
               (and (= 'map head) (= 1 (count sources))
                    (or (literal-list? (first sources))
                        (#{"clojure.lang.PersistentVector" "clojure.lang.LongRange"}
                         (:jvm-class (first sources))))
                    (proofs/stable-map? ctx))
               (assoc :seq-class (if (literal-list? (first sources))
                                   "clojure.lang.Cons" "clojure.lang.ChunkedCons")))
             (or (some t/assumption sources) (t/assumption element)))))))))

(defn- apply-indexed-callback
  ([ctx callback element] (apply-indexed-callback ctx callback (t/prim :int) element))
  ([ctx callback index element]
   (case (:op callback)
     ;; A keyword lookup on the integer index returns its default argument.
     :kw (do (infer ctx callback) element)
     (:set :vector) (do (infer ctx callback)
                         (report! ctx callback "TSP2554" (str (parse/unparse callback) " is called with 2 argument(s)"))
                         t/unknown)
     (apply-fn-node ctx callback [index element]))))

(defn- bounded-callback-index [ctx source upper vector-source?]
  (let [upper (if vector-source? (min (or upper Integer/MAX_VALUE) Integer/MAX_VALUE) upper)]
    (if (or vector-source?
            (and (not (:guards-disabled? ctx)) (integer? upper) (<= 1 upper Long/MAX_VALUE)
                 (every? #(proofs/stable-collection-callable? ctx %)
                         '[clojure.core/seq clojure.core/rest clojure.core/count clojure.core/int
                           clojure.core/inc clojure.core/+ clojure.core/chunked-seq?
                           clojure.core/chunk-first clojure.core/chunk-rest])))
      (t/with-assumption (t/fixed-int-range 0 upper) (t/assumption source))
      (t/prim :int))))

(defn- vector-index-callback [ctx operator callback coll]
  (when (and (not (:guards-disabled? ctx)) (inline-callback? ctx callback))
    (when-let [receiver (stable-counted-vector ctx coll)]
      (when (and (proofs/stable-collection-callable? ctx operator)
                 (every? #(proofs/stable-collection-callable? ctx %)
                         '[clojure.core/seq clojure.core/first clojure.core/rest clojure.core/count clojure.core/int
                           clojure.core/inc clojure.core/+ clojure.core/< clojure.core/long clojure.core/unchecked-inc
                           clojure.core/chunked-seq? clojure.core/chunk-first clojure.core/chunk-rest
                           clojure.core/chunk-buffer clojure.core/chunk-append clojure.core/chunk-cons
                           clojure.core/chunk clojure.core/cons])
                 (not (source-contains? #(and (= :sym (:op %)) (= 'recur (:val %))) callback)))
        (assoc (counted-vector-body ctx coll) ::callback-lookup-input [callback receiver 0 ::index-below-count])))))

(declare ^:private positional-mapping)

(defmethod special 'map-indexed [ctx node _]
  (let [[f coll :as args] (args-of node)]
    (case (count args)
      1 (if (= t/never (infer ctx f)) t/never builtins/transducer-type)
      2 (let [source (eff ctx (infer ctx coll))
              invalid (invalid-seq-source ctx source)]
          (cond
            (= t/never source) (do (infer ctx f) t/never)
            invalid (do (infer ctx f)
                        (report! ctx coll "TSP2345" (str "map-indexed cannot sequence " (t/show invalid)))
                        t/unknown)
            :else (let [{:keys [lower upper element]} (mapping-source-summary ctx source)
                        vector-ctx (when-not (= 0 upper) (vector-index-callback ctx 'clojure.core/map-indexed f coll))
                        analysis (or vector-ctx ctx)
                        {:keys [result positions]}
                        (when-not (= 0 upper) (positional-mapping analysis f source true))
                        result (or result (if (= 0 upper) (infer ctx f)
                                               (apply-indexed-callback analysis f
                                                                       (bounded-callback-index ctx source upper (some? vector-ctx))
                                                                       element)))]
                    (if (and (= 0 upper) (= t/never result))
                      t/never
                      (t/with-assumption
                       (cond-> (lazy-seq-shape (length/with-bounds (coll-of :seq (if (= 0 upper) t/never result))
                                                                 lower upper))
                         positions (assoc :items positions))
                       (or (t/assumption source) (t/assumption result)))))))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "map-indexed expects 1 or 2 arguments")
          t/unknown))))

(defmethod special 'medley.core/distinct-by [ctx node head]
  (if (or (get-in ctx [:env :vars head])
          (contains? (get-in ctx [:env :ns-defs 'medley.core]) 'distinct-by))
    ::none
    (let [[key-fn coll :as args] (args-of node)]
      (case (count args)
        1 (do (infer ctx key-fn) t/unknown)
        2 (let [source (eff ctx (infer ctx coll))]
            (cond
              (= t/never source) (do (infer ctx key-fn) t/never)
              (report-invalid-sequence-args! ctx head [coll] [source])
              (do (infer ctx key-fn) t/unknown)
              :else
              (let [members (t/members (:env ctx) source)
                    sequence-type (apply t/union (map #(or (map-entry-sequence %) %) members))
                    {:keys [element lower upper]} (sequence-summary ctx sequence-type)]
                (if (= 0 upper) (infer ctx key-fn) (apply-fn-node ctx key-fn [element]))
                (t/with-assumption
                 (assoc (length/with-bounds (coll-of :seq element) (min 1 lower) upper)
                        :jvm-class "clojure.lang.LazySeq")
                 (t/assumption source)))))
        (do (run! #(infer ctx %) args)
            (report! ctx node "TSP2554" "medley.core/distinct-by expects 1 or 2 arguments")
            t/unknown)))))

(defn- keep-always-emits? [ctx result]
  (case (:t result)
    :lit (and (some? (:val result)) (not (:platform result)))
    (:nil :any :never) false
    (if (and (= :union (:t result)) (some #(= :nil (:t %)) (:types result)))
      false
      (let [env (assoc (:env ctx) :strict-nil true)
            result (t/resolve-t env result)]
        (and (not (#{:any :never} (:t result)))
             (= :proved (:status (t/sub-result env result t/some-t))))))))

(defn- keep-first-element? [ctx callback element]
  (and (callback-node? ctx callback)
       (probe ctx #(keep-always-emits? % (apply-indexed-callback % callback (t/lit 0) element)))))

(defn- known-kept-items [ctx items]
  (when (and items (every? #(or (= t/nil-t %) (keep-always-emits? ctx %)) items))
    (into [] (remove #{t/nil-t}) items)))

(declare ^:private filtered-layout)

(defn- selection-layouts [possible]
  (reduce (fn [layouts [kept rejected]]
            (let [with-item (mapv #(conj % kept) layouts)]
              (if (= t/never rejected) with-item (into layouts with-item))))
          [[]] possible))

(defn- optional-kept-items [ctx items]
  (let [env (assoc (:env ctx) :strict-nil true)
        parts (keep (fn [item]
                      (if (keep-always-emits? ctx item)
                        [item t/never]
                        (let [kept (t/non-nil-leaf (t/remove-nil env item))]
                          (when-not (= t/never kept) [kept t/nil-t]))))
                    items)]
    (selection-layouts parts)))

(defn- keep-position-summary
  ([ctx items] (keep-position-summary ctx items transducer-position-limit))
  ([ctx items layout-budget]
   (let [possible (filterv #(not= t/nil-t %) items)
         lower (count (filter #(keep-always-emits? ctx %) possible))
         upper (count possible)
         optional (- upper lower)]
     (cond-> {:lower lower :upper upper}
       (zero? optional) (assoc :items possible)
       (and (<= upper transducer-position-limit) (<= 1 optional 3)
            (<= (bit-shift-left 1 optional) layout-budget) (not-any? t/assumption possible))
       (assoc :layouts (optional-kept-items ctx possible))))))

(defn- keep-result-type [ctx {:keys [lower upper]} result items]
  (let [element (t/remove-nil (:env ctx) result)
        positioned (when items (keep-position-summary ctx items))
        lo (cond positioned (:lower positioned)
                 (= t/never element) 0
                 (keep-always-emits? ctx result) lower
                 :else 0)
        hi (cond positioned (:upper positioned) (= t/never element) 0 :else upper)]
    (if-let [layouts (:layouts positioned)]
      (apply t/union (map (partial filtered-layout :seq) layouts))
      (cond-> (lazy-seq-shape (length/with-bounds (coll-of :seq element) lo hi))
        (:items positioned) (assoc :items (:items positioned))))))

(defn- indexed-or-keep-result [ctx operator [f coll] [callback input]]
  (let [source (eff ctx input)
        head (symbol (name operator))]
    (cond
      (some #{t/never} [source callback]) t/never
      (report-invalid-sequence-args! ctx head [coll] [source]) t/unknown
      :else
      (let [indexed? (not= head 'keep)
            identity? (and (not indexed?) (= callback (get builtins/collection-callable-types 'clojure.core/identity))
                           (proofs/stable-collection-callable? ctx 'clojure.core/identity))
            {:keys [lower upper element] :as shape} (mapping-source-summary ctx source)
            result (cond
                     (= 0 upper) t/never
                     identity? element
                     :else (invoke-spread-callback
                            ctx f callback (if indexed?
                                             [(bounded-callback-index ctx source upper false) element]
                                             [element])))]
        (t/with-assumption
         (if (= head 'map-indexed)
           (lazy-seq-shape (length/with-bounds (coll-of :seq result) lower upper))
           (keep-result-type ctx shape (if (= 0 upper) t/nil-t (eff ctx result))
                             (when (and identity? (not (:platform source))) (:items source))))
         (or (t/assumption source) (t/assumption result)))))))

(defn- check-keep [ctx node head indexed?]
  (let [[f coll :as args] (args-of node)]
    (case (count args)
      1 (if (= t/never (infer ctx f)) t/never builtins/transducer-type)
      2 (let [source (eff ctx (infer ctx coll))]
          (cond
            (= t/never source) (do (infer ctx f) t/never)
            (report-invalid-sequence-args! ctx head [coll] [source]) (do (infer ctx f) t/unknown)

            :else
            (let [normalized (apply t/union (map #(or (map-entry-sequence %) %) (t/members (:env ctx) source)))
                  {:keys [element upper] :as shape} (sequence-summary ctx normalized)
                  identity? (and (not indexed?) (= 'clojure.core/identity (proofs/guard-symbol ctx f))
                                 (proofs/stable-collection-callable? ctx 'clojure.core/identity)
                                 (empty? (:directives f)) (not (env/tag-node f)))
                  vector-ctx (when (and indexed? (not= 0 upper))
                               (vector-index-callback ctx 'clojure.core/keep-indexed f coll))
                  analysis (invoked-on-element (or vector-ctx ctx) f (callback-source-id ctx coll))
                  {:keys [result positions]}
                  (when-not (or identity? (= 0 upper)) (positional-mapping analysis f source indexed?))
                  result (or result (cond
                                      (= 0 upper) (infer ctx f)
                                      identity? (do (infer ctx f) element)
                                      indexed? (apply-indexed-callback analysis f
                                                                       (bounded-callback-index ctx source upper (some? vector-ctx))
                                                                       element)
                                      :else (apply-fn-node analysis f [element])))]
              (if (and (= 0 upper) (= t/never result))
                t/never
                (t/with-assumption (keep-result-type ctx shape (if (= 0 upper) t/nil-t (eff ctx result))
                                                     (if identity? (when-not (:platform normalized) (:items normalized))
                                                         positions))
                                   (or (t/assumption source) (t/assumption result)))))))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" (str head " expects 1 or 2 arguments"))
          t/unknown))))

(defmethod special 'keep [ctx node _]
  (check-keep ctx node 'keep false))

(defmethod special 'keep-indexed [ctx node _]
  (check-keep ctx node 'keep-indexed true))
