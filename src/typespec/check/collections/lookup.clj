(in-ns 'typespec.check)

(defn- unknown-lookup-result [source not-found]
  (if (and (= :unknown (:t source))
           (or (not= :unknown (:t not-found)) (= (t/unknown-source source) (t/unknown-source not-found))))
    (located-unknown-result source)
    t/unknown))

(defn- closed-clojure-map? [member]
  (and (= :map (:t member)) (:complete-keys? member)
       (not (or (:record member) (:jvm-class member)
                (:java-map-classes member) (:java-map-content member)))))

(defn- map-of-or-absent? [member]
  (#{:map-of :nil :never} (:t member)))

(defn- bounded-closed-map-lookup? [members key-members]
  (when (every? #(or (map-of-or-absent? %) (closed-clojure-map? %)) members)
    (let [keys (count (take (inc map-path-budget) key-members))
          fields (transduce (map #(+ (count (:req %)) (count (:opt %)))) + 0 members)]
      (<= (* keys (max 1 fields)) map-path-budget))))

(defn- overlapping-map-keys? [env keys domain]
  (not-every? #(disjoint-scalars? env % domain) keys))

(defn- indexed-map-values [env members key-members]
  (mapcat (fn [member]
            (let [fields (merge (:opt member) (:req member))
                  index (if (= :map-of (:t member)) member (:map-index member))
                  unlisted (remove #(and (= :lit (:t %)) (contains? fields (:val %))) key-members)]
              (cond-> (for [[k value] fields :when (overlapping-map-keys? env key-members (t/lit k))] value)
                (and index (not= 0 (:max-count index)) (overlapping-map-keys? env unlisted (:k index)))
                (conj (:v index)))))
          members))

(defn- numeric-tree-shape [entries]
  (if (empty? entries)
    (assoc empty-map-shape :jvm-class "clojure.lang.PersistentTreeMap")
    (length/with-bounds {:t :map-of :jvm-class "clojure.lang.PersistentTreeMap"
                         :k (apply t/union (map literal-type (keys entries)))
                         :v (apply t/union (vals entries))
                         :tree-entries (vec entries)}
                        (count entries) (count entries))))

(defn- numeric-tree-key? [key]
  (and (number? (:val key)) (not (:ambiguous-number-box? key))))

(defn- numeric-tree-map [inputs]
  (when (and (seq inputs) (even? (count inputs)) (<= (count inputs) (* 2 map-path-budget))
             (every? numeric-tree-key? (take-nth 2 inputs)))
    ;; Tree insertion retains the first key and replaces its value.
    (try
      (let [entries (into (sorted-map) (map (fn [[k v]] [(:val k) (dissoc v :fresh)]))
                          (partition 2 inputs))]
        (t/with-assumption (numeric-tree-shape entries) (some t/assumption inputs)))
      (catch ArithmeticException _ nil))))

(defn- fixed-tree-entries [member]
  (when-let [entries (:tree-entries member)]
    (when (and (= "clojure.lang.PersistentTreeMap" (:jvm-class member))
               (= (count entries) (:min-count member) (:max-count member)))
      entries)))

(defn- numeric-tree-entry [member key]
  (when (number? key)
    (some #(when (same-sorted-number? (first %) key) %) (fixed-tree-entries member))))

(defn- numeric-tree-map-presence [member key]
  (when (and (= "clojure.lang.PersistentTreeMap" (:jvm-class member))
             (= :map-of (:t member)) (number? key))
    (cond
      (fixed-tree-entries member) (boolean (numeric-tree-entry member key))
      (and (number? (get-in member [:k :val])) (pos? (first (length/bounds member))))
      (same-sorted-number? (get-in member [:k :val]) key))))

(defn- read-map-of [ctx source key-type not-found & [computed-key]]
  (let [env (:env ctx)
        members (t/members env source)
        key-members (t/members env key-type)
        values (cond
                 (every? map-of-or-absent? members)
                 (for [{:keys [k v] :as member} members
                       :when (and (= :map-of (:t member)) (not= 0 (:max-count member))
                                  (or (overlapping-map-keys? env key-members k)
                                      (and (= "clojure.lang.PersistentTreeMap" (:jvm-class member))
                                           (some (fn [probe]
                                                   (some #(same-sorted-number? (:val probe) (:val %))
                                                         (t/members env k)))
                                                 key-members))))]
                   (if (and (fixed-tree-entries member) (every? numeric-tree-key? key-members))
                     (apply t/union (keep #(second (numeric-tree-entry member (:val %))) key-members))
                     v))

                 (or (and (some :map-index members)
                          (every? #(or (map-of-or-absent? %) (:map-index %) (:complete-keys? %)) members))
                     (and computed-key (bounded-closed-map-lookup? members key-members)))
                 (indexed-map-values env members key-members))]
    (if values
      (t/with-assumption
       (if (and (= 1 (count members)) (seq key-members)
                (every? #(numeric-tree-map-presence (first members) (:val %)) key-members))
         (apply t/union values)
         (apply t/union not-found values))
       (or (t/assumption source) (t/assumption key-type)))
      (let [fallback (unknown-lookup-result source not-found)]
        (if (and computed-key
                 (case (:t source) :map true :prim (= :map (:name source)) false)
                 (not (#{:any :unknown} (:t (t/resolve-t env not-found)))))
          (unknown-at ctx computed-key fallback :unresolved-map-path-key
                      (when (= :sym (:op computed-key)) (:val computed-key)))
          fallback)))))

(defn- read-literal-map-key [ctx source k not-found site]
  (let [{:keys [status type]} (lookup-key ctx source k nil (when-not (#{:unknown :any} (:t not-found)) site))]
    (case status
      :req (if (t/nilable? (:env ctx) source) (t/union type not-found) type)
      :opt (t/union type not-found)
      (:nil :absent) not-found
      :unknown (located-unknown-result type)
      t/unknown)))

(defn- found-map-entry [source key-type value-type optional?]
  (if (= t/never value-type)
    t/nil-t
    ;; RT.find constructs a MapEntry for a java.util.Map outside Associative.
    (let [entry (if (:java-map-content source)
                  (constructed-entry "clojure.lang.MapEntry" [key-type value-type])
                  (t/map-entry-type source key-type value-type))]
      (if optional? (t/union entry t/nil-t) entry))))

(defn- find-map-entry [ctx source key-type]
  (case (:t source)
    :nil t/nil-t
    :map (if (finite-value? key-type)
           (let [{:keys [status type]} (lookup-key ctx source (:val key-type))]
             (case status
               (:nil :absent) t/nil-t
               (:req :opt :unknown) (found-map-entry source key-type type (not= :req status))
               t/unknown))
           (if-let [domain (map-index-domain source)]
             (recur ctx domain key-type)
             t/unknown))
    :map-of (if (and (fixed-tree-entries source) (numeric-tree-key? key-type))
              (if-let [[stored value] (numeric-tree-entry source (:val key-type))]
                (found-map-entry source (literal-type stored) value false)
                t/nil-t)
              (found-map-entry source key-type (read-map-of ctx source key-type t/never) true))
    :class (let [env (:env ctx)
                 field (when (= :lit (:t key-type)) (source-record-field env source (:val key-type)))]
             (cond
               field (found-map-entry source key-type (source-record-field-type field) false)
               (:java-map-content source)
               (let [{:keys [type optional?]} (java-map-content-lookup ctx source key-type)]
                 (found-map-entry source key-type type optional?))
               (t/sub? env source (t/class-type "java.util.Map"))
               (found-map-entry source key-type (or (java-map-value-type source) t/unknown) true)
               :else t/unknown))
    t/unknown))

(defn- vector-element-at [member index]
  (cond
    (= :absent (length/position member index)) t/never
    (:items member) (nth (:items member) (int index))
    :else (or (sequence-prefix-item member index) (:of member) t/unknown)))

(defn- indexed-get-source? [member]
  (or (vector-member? member)
      (= :string (:name member))
      (string? (:val member))
      (array-component member)))

(defn- indexed-nth-source? [member]
  (or (indexed-get-source? member)
      (ordered-reduction-items member)
      (sequence-prefix-items member)))

(defn- unsupported-vector-index-box? [ty]
  ;; APersistentVector checks Util.isInteger. nth, strings and JVM arrays
  ;; instead coerce numeric arguments, including boxed Byte and Short.
  (or (= :always (t/narrow-integer-box ty))
      (and (= :class (:t ty)) (#{Byte Short} (known-number-box ty)))))

(defn- vector-index-may-miss? [ty]
  (= :possible (:narrow-integer-box ty)))

(defn- indexed-get-index [member value]
  (when ((if (vector-member? member) integer? number?) value)
    (lookup-index value)))

(defn- indexed-get-position [[lower upper] index]
  (cond
    (or (nil? index) (neg? index) (and upper (>= index upper))) :absent
    (< index lower) :present
    :else :possible))

(defn- jvm-index-interval [ctx type]
  (when-not (:guards-disabled? ctx)
    (when-let [[lo hi :as bounds] (fixed-integer-bounds ctx type true)]
      (when (<= Integer/MIN_VALUE lo hi Integer/MAX_VALUE) bounds))))

(defn- indexed-interval-position [member [lo hi]]
  (let [[lower upper] (sequence-member-bounds member)]
    (cond
      (or (neg? hi) (and upper (<= upper (max 0 lo)))) :absent
      (<= 0 lo hi (dec lower)) :present
      :else :possible)))

(defn- indexed-interval-read [ctx member [lo hi] guarded? not-found]
  (if (= :nil (:t member))
    (or not-found t/nil-t)
    (let [[minimum maximum] (sequence-member-bounds member)
          start (max 0 lo)
          value (when (and (<= start hi) (or (nil? maximum) (< start maximum)))
                  (let [limit (inc' hi)
                        end (if maximum (min limit maximum) limit)
                        items (or (:items member) (sequence-prefix-items member))]
                    (cond
                      (array-component member) (array-read-type member)
                      (and items (<= end (count items))) (apply t/union (subvec items start end))
                      (and (literal-string-size member) (<= (- end start) sequence-prefix-limit))
                      (apply t/union (map #(string-character-at (:val member) %) (range start end)))
                      :else
                      (elem-type ctx member))))
          missed (when (and (not guarded?) (or (neg? lo) (>= hi minimum))) not-found)]
      (t/union (or value t/never) (or missed t/never)))))

(defn- indexed-interval-miss [member [lo hi]]
  (when (indexed-nth-source? member)
    (let [[_ maximum] (sequence-member-bounds member)]
      (cond
        (or (neg? hi) (and maximum (>= (max 0 lo) maximum))) :absent
        (or (neg? lo) (and maximum (>= hi maximum))) :possible))))

(defn- report-nth-range-miss! [ctx index accesses]
  (let [misses (keep (fn [[member interval]]
                       (when-let [status (indexed-interval-miss member interval)]
                         [member interval status]))
                     accesses)]
    (when-let [[member [lo hi]] (first misses)]
      (let [certain? (and (= (count misses) (count accesses))
                          (every? #(= :absent (nth % 2)) misses))
            bounds (apply length/with-bounds {} (sequence-member-bounds member))]
        (report! ctx index "TSP330-02"
                 (str "index range " lo " to " hi
                      (if certain? " is" " may be")
                      " out of bounds for length " (length/describe bounds)))))))

(defn- read-indexed-position-ranges [ctx operator source index index-type members not-found guard-required?]
  (when (and (not (:guards-disabled? ctx)) (proofs/stable-proof-var? (:env ctx) operator))
    (when (every? (if (= 'clojure.core/nth operator)
                    #(or (indexed-nth-source? %) (= :nil (:t %)))
                    #(or (indexed-get-source? %) (= :nil (:t %))))
                  members)
      (let [indices (vec (take (inc map-path-budget) (t/members (:env ctx) index-type)))
            intervals (when (some :int-range indices) (mapv fixed-integer-interval indices))
            guards (::index-below-count ctx)]
        (when (and (seq intervals) (<= (* (count intervals) (count members)) map-path-budget)
                   (every? #(and % (fixed-long-bounds? %)) intervals))
          (let [guarded? (and (seq guards) (contains? guards (count-index-pair ctx source index))
                              (every? #(<= 0 (first %)) intervals))
                readers (if guarded? (remove #(= :nil (:t %)) members) members)
                int-safe? (every? (fn [[lo hi]] (<= Integer/MIN_VALUE lo hi Integer/MAX_VALUE)) intervals)]
            (when (and (or (not guard-required?) guarded?)
                       (or int-safe? (and guarded? (every? vector-member? readers)))
                       (or guarded? (every? #(not (:platform %)) readers)))
              (let [accesses (for [member readers, interval intervals] [member interval])]
                (when (and (nil? not-found) (not guarded?))
                  (report-nth-range-miss! ctx index accesses))
                (apply t/union
                       (for [member readers
                             [key interval] (map vector indices intervals)]
                         (if (and (= 'clojure.core/get operator) (vector-member? member)
                                  (unsupported-vector-index-box? key))
                           not-found
                           (cond-> (indexed-interval-read ctx member interval guarded? not-found)
                             (and (= 'clojure.core/get operator) (vector-member? member)
                                  (vector-index-may-miss? key)) (t/union not-found)))))))))))))

(defn- read-indexed-get [ctx sources key-type not-found]
  (let [env (:env ctx)
        keys (t/members env key-type)]
    (apply t/union
           (for [member sources
                 :let [vector? (vector-member? member)
                       [_ upper :as bounds] (sequence-member-bounds member)
                       element (if (array-component member) (array-read-type member) (member-element member))]
                 key keys]
             (cond
               (= :nil (:t member)) not-found
               (or (= :never (:t member)) (= :never (:t key))) t/never
               (and vector? (unsupported-vector-index-box? key)) not-found
               (and vector? (:int-range key) (jvm-index-interval ctx key))
               (cond-> (indexed-interval-read ctx member (jvm-index-interval ctx key) false not-found)
                 (vector-index-may-miss? key) (t/union not-found))

               (= :lit (:t key))
               (let [index (indexed-get-index member (:val key))]
                 (case (indexed-get-position bounds index)
                   :absent not-found
                   :present (if vector?
                              (cond-> (vector-element-at member index)
                                (vector-index-may-miss? key) (t/union not-found))
                              (or (sequence-prefix-item member index) element))
                   :possible (t/union element not-found)))

               (or (= 0 upper)
                   (= "java.lang.Character" (:name key))
                   (and vector? (= :double (:name key)))
                   (disjoint-scalars? env key (t/prim :number))) not-found

               :else (t/union element not-found))))))

(defn- find-vector-entry [ctx source key-type]
  ;; entryAt uses the converted index to read the slot but returns the original key.
  (if-let [interval (when (and (not (unsupported-vector-index-box? key-type))
                               (proofs/stable-proof-var? (:env ctx) 'clojure.core/find))
                      (jvm-index-interval ctx key-type))]
    (found-map-entry source key-type (indexed-interval-read ctx source interval false t/never)
                     (or (vector-index-may-miss? key-type)
                         (not= :present (indexed-interval-position source interval))))
    (let [value (read-indexed-get ctx [source] key-type t/never)
          index (when (= :lit (:t key-type)) (indexed-get-index source (:val key-type)))
          position (indexed-get-position (sequence-member-bounds source) index)]
      (found-map-entry source key-type value (or (vector-index-may-miss? key-type) (not= :present position))))))

(def ^:private associative-lookup-classes [clojure.lang.Associative java.util.Map])
(def ^:private membership-lookup-classes (conj associative-lookup-classes clojure.lang.IPersistentSet java.util.Set))
(def ^:private get-lookup-classes (conj membership-lookup-classes clojure.lang.ILookup))

(defn- unsupported-lookup-member? [member supported-classes]
  (or (contains? #{:string :boolean :double :keyword :symbol :uuid}
                 (:name (if (= :lit (:t member)) (t/lit-prim (:val member)) member)))
      (when-let [^Class cls (if (= :class (:t member))
                             (t/load-class (:name member))
                             (t/literal-number-class member))]
        (and (Modifier/isFinal (.getModifiers cls))
             (not-any? #(.isAssignableFrom ^Class % cls) supported-classes)))))

(defn- constructed-list-node? [ctx node]
  (and (not (:guards-disabled? ctx)) (= 'list (proofs/builtin-head ctx node))))

(defn- unsupported-find-literal? [ctx source]
  (or (and (= :set (:op source)) (empty? (:directives source)) (not (env/tag-node source)))
      (constructed-list-node? ctx source)))

(defn- sorted-key-kind [type]
  (when (= :lit (:t type))
    (let [value (:val type)]
      (cond
        (number? value) :number
        (or (ident? value) (string? value) (boolean? value)) (:name (t/lit-prim value))))))

(defn- common-sorted-kind [ctx type]
  (let [kinds (set (map sorted-key-kind (t/members (:env ctx) type)))]
    (when (= 1 (count kinds)) (first kinds))))

(defn- sorted-lookup-key-kind [ctx member]
  ;; Direct comparisons avoid a sparse tableswitch on the two class names.
  (condp = (:jvm-class member)
    "clojure.lang.PersistentTreeSet"
    (when (and (not (:custom-comparator? member)) (pos? (first (length/bounds member))))
      (common-sorted-kind ctx (:of member)))
    "clojure.lang.PersistentTreeMap"
    (case (:t member)
      :map (some #(sorted-key-kind (t/lit %)) (keys (:req member)))
      :map-of (when (pos? (first (length/bounds member))) (common-sorted-kind ctx (:k member)))
      nil)
    nil))

(defn- sorted-kind-error [operation kind key]
  (when-let [probe (and kind (sorted-key-kind key))]
    (when (not= kind probe)
      (str operation " cannot compare " (t/show key) " with " (name kind) " keys"))))

(defn- sorted-probe-error [ctx operation source key]
  (sorted-kind-error operation (sorted-lookup-key-kind ctx source) key))

(defn- invalid-sorted-probe? [ctx operation source at key]
  (when (and at (:jvm-class source))
    (when-let [message (sorted-probe-error ctx operation source key)]
      (report! ctx at "TSP2345" message)
      true)))

(defn- checked-find [ctx node args inputs]
  (let [[source key-type :as types] (mapv #(eff ctx %) inputs)
        key-type (quoted-map-key-type (second args) key-type)]
    (capture-key-source! ctx source (second args))
    (cond
      (not= 2 (count args))
      (do (report! ctx node "TSP2554" "find expects two arguments") t/unknown)

      (some #{t/never} types) t/never
      (invalid-sorted-probe? ctx "find" source (second args) key-type) t/never

      :else
      (let [env (:env ctx)
            target (first args)
            unsupported? (unsupported-find-literal? ctx target)
            {supported false unsupported true}
            (group-by #(boolean (or unsupported? (unsupported-lookup-member? % associative-lookup-classes)))
                      (t/members env source))]
        (when-let [bad (first unsupported)]
          (report! ctx target "TSP2345" (str "find cannot look up an entry in " (t/show bad))))
        (t/with-assumption
         (apply t/union
                (for [member supported
                      key (t/members env key-type)]
                  (if (vector-member? member)
                    (find-vector-entry ctx member key)
                    (find-map-entry ctx member key))))
         (or (t/assumption source) (t/assumption key-type)))))))

(defn- infer-lookup-target [ctx target]
  ;; Mutable maps can change after binding. Only the constructor directly
  ;; consumed by this lookup can supply its initial contents.
  (infer (if (= :list (:op target)) (assoc ctx ::lookup-target target) ctx) target))

(defn- infer-lookup-args [ctx args]
  (if (seq args)
    (into [(infer-lookup-target ctx (first args))] (map #(infer ctx %)) (rest args))
    []))

(defmethod special 'find [ctx node _]
  (let [args (args-of node)]
    (checked-find ctx node args (infer-lookup-args ctx args))))

(defn- set-type? [member]
  (or (= :set (:kind member)) (= (t/prim :set) (t/strip member))))

(defn- fixed-set-values [env member]
  (let [[lower upper] (length/bounds member)]
    (when (and (= lower upper) (or (zero? upper) (not (:custom-comparator? member))))
      (if (zero? upper)
        []
        (let [elements (mapcat expand-boolean (t/members env (:of member)))
              values (mapv :val elements)]
          (when (and (every? #(and (finite-value? %) (not (:ambiguous-number-box? %))) elements)
                     (not-any? #(and (number? %) (Double/isNaN (double %))) values)
                     (= lower (count (distinct values))))
            values))))))

(defn- contains-known-value [ctx source key-type]
  (cond
    (= :nil (:t source)) false
    (:java-map-content source) (java-map-key-presence (java-map-content-lookup ctx source key-type))
    (and (vector-member? source) (unsupported-vector-index-box? key-type)) false
    (indexed-get-source? source)
    (case (cond
            (finite-value? key-type)
            (indexed-get-position (sequence-member-bounds source) (indexed-get-index source (:val key-type)))
            (proofs/stable-proof-var? (:env ctx) 'clojure.core/contains?)
            (when-let [interval (jvm-index-interval ctx key-type)]
              (indexed-interval-position source interval)))
      :absent false
      :present (when-not (and (vector-member? source) (vector-index-may-miss? key-type)) true)
      nil)
    (not (finite-value? key-type)) nil
    (set-type? source)
    (when-let [values (fixed-set-values (:env ctx) source)]
      (not= t/never (set-call-result ctx values key-type t/never source)))
    (= :map (:t source))
    (let [key (:val key-type)]
      (cond
        (contains? (:req source) key) true
        (= t/never (get (:opt source) key)) false
        (and (:complete-keys? source) (not (contains? (:opt source) key))) false))
    (= :map-of (:t source))
    (cond
      (= 0 (:max-count source)) false
      (and (= :nil (:t key-type)) (or (fixed-tree-entries source) (number? (get-in source [:k :val])))) false
      :else (numeric-tree-map-presence source (:val key-type)))
    (source-record-field (:env ctx) source (:val key-type)) true))

(defn- invalid-sorted-edit? [ctx operation source nodes inputs]
  (when (and (not (:custom-comparator? source))
             (case operation
               ("assoc" "dissoc") (and (= "clojure.lang.PersistentTreeMap" (:jvm-class source))
                                       (#{:map :map-of} (:t source)))
               "disj" (sorted-set-member? source)
               "conj" (or (sorted-set-member? source)
                          (and (= "clojure.lang.PersistentTreeMap" (:jvm-class source))
                               (#{:map :map-of} (:t source))))))
    (let [entries? (and (= "conj" operation) (not (sorted-set-member? source)))
          remove? (#{"dissoc" "disj"} operation)
          minimum (if (= :map (:t source)) (count (:req source)) (first (length/bounds source)))]
      ;; Each removal can empty the tree before the next comparison.
      (loop [kind (sorted-lookup-key-kind ctx source)
             pairs (seq (map vector nodes inputs))
             remaining minimum]
        (when (and pairs (or (not remove?) (pos? remaining)))
          (let [[at input] (first pairs)
                key (if entries? (when (= 2 (count (:items input))) (first (:items input))) input)]
            (if-let [message (and at (sorted-kind-error operation kind key))]
              (do (report! ctx at "TSP2345" message) true)
              (recur (if remove? kind (or kind (sorted-key-kind key))) (next pairs)
                     (if (and remove? (not (false? (contains-known-value ctx source key))))
                       (dec remaining)
                       remaining)))))))))

(defn- membership-key-error [ctx member key]
  (cond
    (and (not (vector-member? member)) (indexed-get-source? member)
         (or (= :nil (:t key))
             (= :mismatch (:status (t/sub-result (:env ctx) key (t/prim :number))))))
    (str "contains? requires a numeric index for a string or array, got " (t/show key))
    :else
    (sorted-probe-error ctx "contains?" member key)))

(defn- checked-contains [ctx node [target key-node] [source key-type :as types]]
  (capture-key-source! ctx source key-node)
  (cond
    (not= 2 (count types))
    (do (report! ctx node "TSP2554" "contains? expects two arguments") t/unknown)

    (some #{t/never} types) t/never
    (finished-builder? ctx target) t/never

    :else
    (let [env (:env ctx)
          key-type (quoted-map-key-type key-node key-type)
          keys (mapcat expand-boolean (t/members env key-type))
          list? (constructed-list-node? ctx target)
          unsupported? (fn [member]
                         (or list?
                             (#{"clojure.lang.PersistentList" "clojure.lang.PersistentList$EmptyList"
                                "clojure.lang.LazySeq" "clojure.lang.LongRange" "clojure.lang.Range"
                                "clojure.lang.Cons" "clojure.lang.PersistentVector$ChunkedSeq"}
                              (:jvm-class member))
                             (and (not (indexed-get-source? member))
                                  (unsupported-lookup-member? member membership-lookup-classes))))
          {supported false unsupported true} (group-by (comp boolean unsupported?) (t/members env source))
          pairs (for [member supported key keys] [member key (membership-key-error ctx member key)])]
      (when-let [bad (first unsupported)]
        (report! ctx target "TSP2345" (str "contains? cannot test membership in " (t/show bad))))
      (when-let [message (some #(nth % 2) pairs)]
        (report! ctx key-node "TSP2345" message))
      (t/with-assumption
       (apply t/union
              (for [[member key error] pairs :when (nil? error)]
                (if-some [present? (contains-known-value ctx member key)]
                  (t/lit present?)
                  (t/prim :boolean))))
       (or (t/assumption source) (t/assumption key-type))))))

(defmethod special 'contains? [ctx node _]
  (let [args (args-of node)]
    (checked-contains ctx node args (mapv #(eff ctx %) (infer-lookup-args ctx args)))))
