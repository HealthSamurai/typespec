(in-ns 'typespec.check)

(defn- check-sort-comparator! [ctx head node type inputs comparing?]
  (let [env (:env ctx)
        type (eff ctx type)
        contract (t/union (t/prim :fn) (t/class-type "java.util.Comparator"))
        contract (if (= 'sort head) (t/union contract t/nil-t) contract)]
    (assignable! ctx node type contract)
    (when comparing?
      (let [expected (functional-return-type ctx (java/functional-method "java.util.Comparator"))]
        (doseq [member (t/members env type) :when (#{:fn :all} (:t member))]
          (let [result (apply-type ctx member inputs node (str head " comparator"))]
            (when (or (= :all (:t member)) (seq (matching-arities member 2)))
              (assignable! ctx node result expected))))))))

(defn- sort-callback-type [ctx node supplied stable? called? inputs]
  ;; Higher-order calls already evaluated each argument, possibly at a
  ;; partial application site. Only direct calls have an inline body to type.
  (cond
    supplied supplied
    (and stable? (not called?)) (infer-unused-callback ctx node)
    :else (infer ctx node (when (and called? (callback-node? ctx node))
                            (direct-callback-context inputs false)))))

(defn- naturally-sorted-items [member size]
  ;; Only sort complete, bounded inputs with a known comparison. Never
  ;; invoke a user comparator or assume an unseen suffix sorts last.
  (when (and size (<= 2 size sequence-prefix-limit))
    (let [items (or (:items member) (sequence-prefix-items member)
                    (string-prefix member 0 size false))]
      (when (= size (count items))
        (cond
          (every? t/character-value items) (vec (sort-by t/character-value items))
          (or (every? #(and (= :lit (:t %)) (int? (:val %))) items)
              (every? #(and (= :lit (:t %)) (string? (:val %))) items))
          (vec (sort-by :val items)))))))

(defn- sorted-sequence [ctx member natural?]
  (let [[lo hi] (sequence-member-bounds member)
        result (sequence-with-kind ctx member :seq (when (and hi (<= hi 1)) :forward))
        items (when (and natural? (= lo hi)) (naturally-sorted-items member hi))]
    (cond-> result
      items (assoc :prefix-items items)
      (= 0 hi) (assoc :jvm-class "clojure.lang.PersistentList$EmptyList")
      (pos? lo) (assoc :jvm-class "clojure.lang.ArraySeq"))))

(defn- nonempty-string-buffer? [ctx node]
  ;; Only a fresh literal initializer proves the mutable buffer nonempty.
  (when (#{"java.lang.StringBuilder" "java.lang.StringBuffer"} (constructor-form-class ctx node))
    (let [value (:val (last (:children node)))]
      (and (string? value) (pos? (count value))))))

(defn- sort-result [ctx head args types]
  (let [source-node (peek args)
        source (eff ctx (if types (last types) (infer ctx source-node)))
        sort-by? (= 'sort-by head)
        key-node (when sort-by? (first args))
        comparator-node (when (= (count args) (if sort-by? 3 2)) (nth args (if sort-by? 1 0)))
        invalid (invalid-seq-source ctx source)
        stable? (and (not (:guards-disabled? ctx))
                     (proofs/stable-collection-callable? ctx (if sort-by? 'clojure.core/sort-by 'clojure.core/sort)))
        natural? (and (not sort-by?) (not comparator-node)
                      (proofs/stable-proof-var? (:env ctx) 'clojure.core/compare))
        members (when (and stable? (not invalid) (not= t/never source))
                  (mapv #(or (map-entry-sequence %) %) (t/members (:env ctx) source)))
        comparable (filter (fn [member]
                             (let [[_ upper] (sequence-member-bounds member)]
                               (or (nil? upper) (< 1 upper))))
                           members)
        comparing? (boolean (seq comparable))
        element (when comparing? (apply t/union (map #(elem-type ctx %) comparable)))
        key-type (when key-node
                   (sort-callback-type ctx key-node (first types) stable? comparing? [element]))
        compared (if (and key-node comparing? (not= t/never key-type))
                   (let [target (checked-call-target ctx head key-node key-type)]
                     (refine-callback-result ctx key-node [element]
                                             (call-inferred-target ctx key-node target [element])))
                   element)
        comparator-called? (and comparing? (not= t/never key-type) (not= t/never compared))
        comparison-inputs [compared compared]
        comparator-type (when comparator-node
                          (sort-callback-type ctx comparator-node (when types (nth types (if sort-by? 1 0)))
                                              stable? comparator-called? comparison-inputs))]
    (cond
      (some #{t/never} [source key-type comparator-type]) t/never
      (not stable?) t/unknown
      invalid (do (report! ctx source-node "TSP2345" (str head " cannot sequence " (t/show invalid))) t/unknown)
      (and (proofs/stable-proof-var? (:env ctx) 'clojure.core/to-array)
           (nonempty-string-buffer? ctx source-node))
      (do (report-array-conversion! ctx source-node head [{:bad source}]) t/never)
      :else
      (do
        ;; sort passes the comparator through Arrays.sort on any nonempty source.
        ;; sort-by captures it in a function and uses it only during a comparison.
        (when (and comparator-node
                   (if sort-by?
                     comparator-called?
                     (some #(not= 0 (second (sequence-member-bounds %))) members)))
          (check-sort-comparator! ctx head comparator-node comparator-type comparison-inputs comparator-called?))
        (t/with-assumption
         (apply t/union
                (for [member members]
                  (sorted-sequence ctx member natural?)))
         (or (t/assumption source) (t/assumption key-type) (t/assumption comparator-type)))))))

(doseq [[head minimum] {'sort 1 'sort-by 2}]
  (defmethod special head [ctx node _]
    (let [args (args-of node)
          arity (count args)]
      (if (<= minimum arity (inc minimum))
        (sort-result ctx head args nil)
        (do (run! #(infer ctx %) args)
            (apply-arity! ctx node (str head) [minimum (inc minimum)] arity))))))

(defn- leading-run-bounds [member {:keys [can-pass? can-fail? split]}]
  (let [[lo hi] (sequence-member-bounds member)]
    (cond
      (not can-pass?) [0 0]
      (not can-fail?) [lo hi]
      (and split (:items member))
      (let [splits (map split (:items member))]
        [(count (take-while #(= t/never (second %)) splits))
         (count (take-while #(not= t/never (first %)) splits))])
      (and split (iterate-seed member))
      (let [[accepted rejected] (split (t/allow-platform-nil (iterate-seed member)))]
        (cond
          (= t/never accepted) [0 0]
          (= t/never rejected) [1 hi]
          :else [0 hi]))
      :else [0 hi])))

(defn- positional-while-cuts [{:keys [items platform]} {:keys [split can-pass? can-fail?]}]
  (when (and (seq items) (not platform) split can-pass? can-fail? (<= (count items) map-path-budget))
    (loop [index 0, prefix [], cuts []]
      (when (< (count cuts) 8)
        (if-some [item (get items index)]
          (let [[accepted rejected] (split (t/allow-platform-nil item))
                cuts (if (= t/never rejected)
                       cuts
                       (conj cuts [prefix (assoc (subvec items index) 0 rejected)]))]
            (if (= t/never accepted)
              cuts
              (recur (inc index) (conj prefix accepted) cuts)))
          (conj cuts [prefix []]))))))

(defn- predicate-cutoff [split stop-on-truthy? items]
  (reduce-kv (fn [_ index item]
               (let [[yes no] (split (t/allow-platform-nil item))
                     [proceed stop] (if stop-on-truthy? [no yes] [yes no])]
                 (when (and (= t/never proceed) (not= t/never stop)
                            (not-any? t/assumption [item stop]))
                   ;; The predicate also sees the item that stops the scan.
                   (reduced (inc index)))))
             nil items))

(defn- short-circuit-predicate-input [ctx f members element stop-on-truthy? callback]
  (let [layouts (fixed-source-layouts members)
        identity-call? (and layouts (not (:guards-disabled? ctx))
                            (proofs/stable-collection-callable? ctx 'clojure.core/identity)
                            (if callback
                              (= callback (get builtins/collection-callable-types 'clojure.core/identity))
                              (core-callback-head ctx f #{'identity})))]
    (if-let [split (cond
                     identity-call? (fn [x] [(truth-part (:env ctx) x true) (truth-part (:env ctx) x false)])
                     (some #(> (count %) 1) layouts) (filter-splitter ctx f))]
      (let [cutoffs (mapv (partial predicate-cutoff split stop-on-truthy?) layouts)
            prefixes (mapv (fn [items end] (if end (subvec items 0 end) items)) layouts cutoffs)
            ;; The element summary widens false to boolean. Identity needs
            ;; the original positions even if every item is reachable.
            reachable (if (and (not identity-call?) (= layouts prefixes))
                        element
                        (t/with-assumption (apply t/union (mapcat identity prefixes)) (t/assumption element)))]
        {:reachable reachable :split split
         :stops? (and (not (t/assumption element)) (not-any? :platform members) (every? some? cutoffs))})
      {:reachable element})))

(defn- check-while-sequence [ctx node head args inputs transform]
  (let [[f source] args
        transducer? (not= head 'split-with)
        callback (fn [] (if inputs (first inputs) (infer ctx f)))]
    (cond
      (and transducer? (= 1 (count args))) (if (= t/never (callback)) t/never builtins/transducer-type)
      (= 2 (count args))
      (let [ty (eff ctx (if inputs (second inputs) (infer ctx source)))]
        (cond
          (= t/never ty) (do (callback) t/never)
          (report-invalid-sequence-args! ctx head [source] [ty]) (do (callback) t/unknown)
          :else
          (let [members (map #(or (map-entry-sequence %) %) (t/members (:env ctx) ty))
                normalized (apply t/union members)
                {:keys [element upper]} (sequence-summary ctx normalized)]
            (if (= 0 upper)
              (if (= t/never (callback)) t/never
                  (t/with-assumption (transform normalized {:can-pass? false :can-fail? false} nil)
                                     (t/assumption ty)))
              (let [{:keys [reachable split]} (short-circuit-predicate-input ctx f members element false (first inputs))
                    [ret yes no split] (apply-predicate ctx f reachable true split (first inputs))
                    ret (t/allow-platform-nil ret)
                    can-pass? (and (not= t/never yes) (not= t/never (truth-part (:env ctx) ret true)))
                    can-fail? (and (not= t/never no) (not= t/never (truth-part (:env ctx) ret false)))
                    predicate {:can-pass? can-pass? :can-fail? can-fail? :split split :yes yes}]
                (t/with-assumption
                 (apply t/union
                        (for [member members]
                          (transform member predicate (positional-while-cuts member predicate))))
                 (or (t/assumption ty) (t/assumption ret))))))))
      :else
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" (str head (if transducer? " expects 1 or 2 arguments" " expects two arguments")))
          t/unknown))))

(defn- while-prefix-type [items]
  (let [size (count items)]
    (cond-> (length/with-bounds (coll-of :seq (apply t/union items)) size size)
      (seq items) (assoc :items items))))

(defn- take-while-type [member {:keys [yes] :as predicate} cuts]
  (cond
    (= t/never member) t/never
    cuts (apply t/union (map (comp while-prefix-type first) cuts))
    :else
    (let [[lo hi] (leading-run-bounds member predicate)
          items (when (and (:items member) (= lo hi) (pos? hi)) (subvec (:items member) 0 (int lo)))
          element (cond (= 0 hi) t/never
                        items (apply t/union items)
                        :else yes)]
      (cond-> (length/with-bounds (coll-of :seq element) lo hi)
        items (assoc :items items)))))

(defn- drop-while-type [ctx member {:keys [can-fail?] :as predicate} cuts]
  (cond
    (= t/never member) t/never
    (not can-fail?) (length/with-bounds (coll-of :seq t/never) 0 0)
    cuts (apply t/union (map (fn [[_ tail]]
                              (if (seq tail)
                                (assoc (t/tuple tail) :kind :seq)
                                (length/with-bounds (coll-of :seq t/never) 0 0)))
                            cuts))
    :else
    (let [[skip-min skip-max] (leading-run-bounds member predicate)]
      (if (= skip-min skip-max)
        (sequence-tail ctx member skip-min false)
        (let [[lo hi] (sequence-member-bounds member)
              lower (if skip-max (max 0 (-' lo skip-max)) 0)
              upper (when hi (max 0 (-' hi skip-min)))]
          (length/with-bounds (coll-of :seq (if (= 0 upper) t/never (member-element member)))
                              lower upper))))))

(defn- while-sequence-result [ctx node head args inputs]
  (case head
    take-while (lazy-seq-shape (check-while-sequence ctx node head args inputs take-while-type))
    drop-while (lazy-seq-shape (check-while-sequence ctx node head args inputs (partial drop-while-type ctx)))
    split-with (check-while-sequence
                ctx node head args inputs
                (fn [member predicate cuts]
                  ;; Each lazy half calls the predicate independently.
                  (t/tuple [(lazy-seq-shape (take-while-type member predicate cuts))
                            (lazy-seq-shape (drop-while-type ctx member predicate cuts))])))))

(doseq [head '[take-while drop-while split-with]]
  (defmethod special head [ctx node _]
    (while-sequence-result ctx node head (args-of node) nil)))

(defn- some-result [env {:keys [lower ret yes no stops?]}]
  (let [value (if (= t/never yes) t/never (truth-part env ret true))]
    (if (or stops? (and (pos? lower)
                        (or (= t/never no) (= t/never (truth-part env ret false)))))
      value
      (t/union value t/nil-t))))

(defn- every-result [env {:keys [lower ret yes no stops?]}]
  (cond
    (= t/never ret) (if (pos? lower) t/never (t/lit true))
    stops? (t/lit false)
    (or (= t/never no) (= t/never (truth-part env ret false))) (t/lit true)
    (and (pos? lower) (or (= t/never yes) (= t/never (truth-part env ret true)))) (t/lit false)
    :else (t/prim :boolean)))

(defn- singleton-key-map [key value lower]
  (if (pos? lower)
    (t/assoc-map-field empty-map-shape key value)
    (assoc empty-map-shape :opt {key value})))

(defn- finite-map-key-count [types]
  (when (and (seq types)
             (every? #(and (not (:platform %))
                           (or (literal-map-key-type? %)
                               (boolean-type? %)
                               (= :nil (:t %))
                               (and (= :lit (:t %)) (boolean? (:val %)))))
                     types))
    (count (into #{} (map :val) (mapcat expand-boolean types)))))

(defn- group-by-result [ctx {:keys [element lower upper ret]}]
  (if (= t/never ret)
    (if (pos? lower) t/never empty-map-shape)
    (let [key-types (when-not (or (:guards-disabled? ctx) (:platform ret))
                      (t/members (:env ctx) ret))
          key-count (finite-map-key-count key-types)
          single-key (when (= 1 key-count) (first key-types))
          bucket (length/with-bounds (coll-of :vector element)
                                     (if single-key (max 1 lower) 1) upper)
          groups {:t :map-of :k (if key-count (apply t/union key-types) (widen ret)) :v bucket}]
      (cond
        (literal-map-key-type? single-key) (singleton-key-map (:val single-key) bucket lower)
        (:guards-disabled? ctx) groups
        :else (length/with-bounds groups (min 1 lower)
                                  (if key-count (min key-count (or upper key-count)) upper))))))

(defn- scan-result [ctx head {:keys [lower ret stops?] :as shape}]
  (let [env (:env ctx)]
    (case head
      some (some-result env shape)
      every? (every-result env shape)
      not-every? (let [result (every-result env shape)]
                   (if (= :lit (:t result)) (t/lit (not (:val result))) result))
      not-any? (let [found (some-result env shape)]
                 (cond
                   (= t/never found) t/never
                   stops? (t/lit false)
                   (= t/nil-t found) (t/lit true)
                   (or (#{:unknown :any} (:t found)) (t/nilable? env found)) (t/prim :boolean)
                   :else (t/lit false)))
      run! (if (and (pos? lower) (= t/never ret)) t/never t/nil-t)
      group-by (group-by-result ctx shape))))

(defn- scan-collection [ctx node head args inputs]
  (let [[f source] args
        stop-on-truthy? (case head (some not-any?) true (every? not-every?) false nil)
        callback (fn [] (if inputs (first inputs) (infer ctx f)))]
    (if (not= 2 (count args))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" (str head " expects two arguments"))
          t/unknown)
      (let [ty (eff ctx (if inputs (second inputs) (infer ctx source)))]
        (cond
          (= t/never ty) (do (callback) t/never)
          (report-invalid-sequence-args! ctx head [source] [ty]) (do (callback) t/unknown)
          :else
          (let [members (map #(or (map-entry-sequence %) %) (t/members (:env ctx) ty))
                normalized (apply t/union members)
                {:keys [upper element] :as shape} (sequence-summary ctx normalized)]
            (if (= 0 upper)
              (if (= t/never (callback)) t/never
                  (t/with-assumption (scan-result ctx head (assoc shape :ret t/never)) (t/assumption ty)))
              (let [short-circuit? (some? stop-on-truthy?)
                    {:keys [reachable split stops?] :or {reachable element}}
                    (when short-circuit?
                      (short-circuit-predicate-input ctx f members element stop-on-truthy? (first inputs)))
                    [ret yes no confirmed-split] (apply-predicate ctx f reachable short-circuit? split (first inputs))
                    result (scan-result ctx head
                                        (cond-> (assoc shape :ret (if short-circuit? (t/allow-platform-nil ret) (eff ctx ret))
                                                       :yes yes :no no)
                                          (and confirmed-split stops?) (assoc :stops? true)))]
                (t/with-assumption result (or (t/assumption ty) (t/assumption ret)))))))))))

(doseq [head '[some every? not-every? not-any? run! group-by]]
  (defmethod special head [ctx node _]
    (scan-collection ctx node head (args-of node) nil)))

(defn- frequencies-result [ctx node input]
  (let [source (eff ctx input)]
    (if (report-invalid-sequence-args! ctx 'frequencies [node] [source])
      t/unknown
      (t/with-assumption
       (apply t/union
              (for [member (t/members (:env ctx) source)
                    :let [member (or (map-entry-sequence member) member)
                          [lo hi] (sequence-member-bounds member)
                          items (:items member)]]
                (cond
                  (= t/never member) t/never
                  (= 0 hi) empty-map-shape
                  (and items (every? literal-map-key-type? items))
                  (reduce-kv (fn [shape k n] (t/assoc-map-field shape k (t/lit n)))
                             empty-map-shape (frequencies (map :val items)))
                  :else
                  (let [element (member-element member)
                        key-types (when-not (:platform element) (t/members (:env ctx) element))
                        key-count (finite-map-key-count key-types)
                        single-key (when (= 1 key-count) (first key-types))
                        count-upper (min Long/MAX_VALUE (or hi Long/MAX_VALUE))
                        count-lower (if single-key (min count-upper (max 1 lo)) 1)
                        counter (if (= count-lower count-upper)
                                  (t/lit count-lower)
                                  (t/fixed-int-range count-lower (inc' count-upper)))]
                    (if (literal-map-key-type? single-key)
                      (singleton-key-map (:val single-key) counter lo)
                      (length/with-bounds {:t :map-of :k element :v counter}
                                          (min 1 lo)
                                          (if key-count (min key-count (or hi key-count)) hi)))))))
       (t/assumption source)))))

(defmethod special 'frequencies [ctx node _]
  (let [[coll :as args] (args-of node)]
    (if (= 1 (count args))
      (frequencies-result ctx coll (infer ctx coll))
      (do (run! #(infer ctx %) args)
          (report! ctx node "TSP2554" "frequencies expects one argument")
          t/unknown))))

(defn- zipmap-known-keys [keys {:keys [element lower]} limit]
  (let [[certain possible] (split-at lower (take limit (map :val keys)))
        required (set certain)]
    (assoc empty-map-shape
           :req (zipmap required (repeat element))
           :opt (zipmap (remove #(contains? required %) possible) (repeat element)))))

(defn- zipmap-result [ctx args inputs]
  (let [[keys values :as types] (mapv #(eff ctx %) inputs)]
    (cond
      (some #{t/never} types) t/never
      (report-invalid-sequence-args! ctx 'zipmap args types) t/unknown

      :else
      (let [[key-source value-source] (mapv (fn [source]
                                             (apply t/union
                                                    (map #(or (map-entry-sequence %) %)
                                                         (t/members (:env ctx) source))))
                                           [keys values])
            key-shape (sequence-summary ctx key-source)
            value-shape (sequence-summary ctx value-source)
            key-items (:items key-source)
            value-items (:items value-source)
            limits (keep :upper [key-shape value-shape])
            upper (when (seq limits) (apply min limits))
            lower (min 1 (:lower key-shape) (:lower value-shape))
            base (assoc empty-map-shape :plain-map? true)]
        (t/with-assumption
         (cond
           (= 0 upper) base
           (and key-items (every? literal-map-key-type? key-items)
                (or value-items (>= (:lower value-shape) (count key-items))))
           (reduce (fn [shape [key value]] (t/assoc-map-field shape (:val key) (dissoc value :fresh)))
                   base (map vector key-items (or value-items (repeat (:element value-shape)))))
           (and key-items (not (:guards-disabled? ctx)) (<= (count key-items) map-path-budget)
                (every? literal-map-key-type? key-items))
           (zipmap-known-keys key-items value-shape upper)
           :else (length/with-bounds {:t :map-of :k (:element key-shape) :v (:element value-shape)}
                                     lower upper))
         (or (t/assumption keys) (t/assumption values)))))))

(defmethod special 'zipmap [ctx node _]
  (let [args (args-of node)
        types (mapv #(infer ctx %) args)]
    (if (= 2 (count types))
      (let [result (zipmap-result ctx args types)]
        (if (and (= :map-of (:t result)) (position-vector-id ctx node))
          (assoc result :v (t/fixed-int-range 0 Integer/MAX_VALUE))
          result))
      (do (report! ctx node "TSP2554" "zipmap expects two arguments") t/unknown))))
